{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.API
Description : Entry point for the frontend pipeline (parse, typecheck, valuecheck)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Orchestrates the full frontend pipeline: parsing source files into a module
DAG, recursively resolving imports, and re-exporting the typechecker and
valuechecker entry points. This is the primary interface consumed by the
top-level compiler driver ('Morloc').
-}
module Morloc.Frontend.API
  ( parse
  , librarySpec
  , buildLangMap'
  , Parser.readType
  , Typecheck.typecheck
  , Typecheck.validate
  , Typecheck.resolveTypes
  , Valuecheck.valuecheck
  , Valuecheck.checkRecursion
  ) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Morloc.Config as Config
import qualified Morloc.Data.DAG as MDD
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import qualified Morloc.Data.Text as MT
import Morloc.Frontend.Namespace
import Morloc.Frontend.Parser (PState (..), emptyPState)
import qualified Morloc.Frontend.Parser as Parser
import qualified Morloc.Frontend.Lexer as Lexer
import Morloc.Frontend.Token (Located (..), Token (TokModule), posSrcLoc)
import qualified Morloc.Frontend.Typecheck as Typecheck
import qualified Morloc.Frontend.Valuecheck as Valuecheck
import qualified Morloc.LangRegistry as LR
import Control.Monad.Except (catchError, throwError)
import qualified Morloc.CodeGenerator.EnvSpec as ES
import Morloc.Frontend.AST (findSources)
import qualified Morloc.Version
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
import qualified Morloc.ProgramBuilder.Install as Install
import qualified Morloc.System as MS
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)

{- | Parse a morloc source file and all its imports into a module DAG.
Recursively discovers and parses imported modules.
-}
{- | DEP-14: the environment requirements of an installed library's own
package: the pool languages of what its modules source, through its local
imports, and its package.yaml's declared dependencies. A package it imports
holds its own record once installed, so no import outside the package is
read, and nothing is installed.
-}
librarySpec :: Path -> MorlocMonad ES.EnvSpec
librarySpec mainFile = do
  let root = MS.takeDirectory mainFile
  langMap <- buildLangMap'
  reg <- MM.gets stateLangRegistry
  -- An installed package's local-deps have no meaning (PKG-18); its
  -- morloc-version was judged by the install.
  hasYaml <- liftIO $ doesFileExist (root </> "package.yaml")
  meta <-
    if hasYaml
      then liftIO (Mod.readPackageYamlIO (root </> "package.yaml")) >>= either MM.throwRejected (\m -> return m {packageLocalDeps = Map.empty})
      else return defaultValue
  let readFile' seen [] = return (seen, [])
      readFile' seen (f : rest)
        | f `elem` seen = readFile' seen rest
        | otherwise = do
            code <- liftIO $ MT.readFile f
            moduleConfig <- Config.loadModuleConfig (Just f)
            let ps =
                  emptyPState
                    { psModuleConfig = moduleConfig
                    , psLangMap = langMap
                    , psTypeKinds = Map.map LR.lreTypeKinds (LR.lrEntries reg)
                    , psProjectRoot = Just root
                    }
            case Parser.readProgram Nothing (Just f) code ps mempty of
              Left (pos, e) -> MM.throwRejectedSource (posSrcLoc pos) (pretty e)
              Right (dag, _) -> do
                let locals = unique [i | (_, es) <- Map.elems dag, (i, _) <- es, Mod.isLocalImport i, Map.notMember i dag]
                files <- mapM (Mod.findLocalModuleAt (MV (T.pack f)) root) locals
                (seen', exprs) <- readFile' (f : seen) (files ++ rest)
                return (seen', map fst (Map.elems dag) ++ exprs)
  (_, exprs) <- readFile' [] [mainFile]
  let langs = unique [LR.poolOf reg (srcLang src) | e <- exprs, (_, src) <- findSources e]
  either (MM.throwRejected . pretty) return (ES.buildEnvSpec Morloc.Version.versionStr langs [meta])

parse ::
  -- | path to the current module (if we are reading from a file)
  Maybe Path ->
  -- | code of the current module
  Code ->
  MorlocMonad (DAG MVar Import ExprI)
parse f (Code code) = do
  moduleConfig <- Config.loadModuleConfig f
  langMap <- buildLangMap'

  -- Load the env's module-pin snapshot only when auto-install can actually run
  -- (a `morloc make` with --register or --install). Read-only commands (typecheck, dump) and
  -- eval never install, so they must neither pay the directory scan nor be
  -- aborted by a conflicting snapshot they will not consult. `morloc install`
  -- loads it separately (Subcommands.cmdInstall).
  Mod.requirePlaneLayout
  autoInstall <- MM.gets stateAutoInstall
  when autoInstall $ do
    snapshot <- Mod.loadSnapshot
    MM.modify' (\st -> st {stateSnapshot = snapshot})

  -- The main module's @log-template@ becomes the program-wide default
  -- log message template. Per-label overrides win over this; the
  -- built-in defaults in 'Morloc.CodeGenerator.LogTemplate' fill any
  -- subfield neither this nor the per-label config supplies.
  MM.modify' (\st -> st {stateLogTemplate = moduleConfigLogTemplate moduleConfig})

  -- Likewise the program-wide @benchmark-template@: one row shape for the
  -- end-of-run summary the nexus renders from every label's timings.
  MM.modify' (\st -> st {stateBenchTemplate = moduleConfigBenchTemplate moduleConfig})

  -- The main module's run-scope @prologue@ / @epilogue@ templates are
  -- rendered by the nexus at run boundaries. Sub-modules cannot
  -- contribute to these (a workflow has exactly one entry-point, so
  -- run-scope events have exactly one source of truth).
  MM.modify'
    ( \st -> st
        { stateRunLog =
            case (moduleConfigPrologue moduleConfig, moduleConfigEpilogue moduleConfig) of
              (Nothing, Nothing) -> Nothing
              (mp, me) ->
                Just
                  RunLogTemplate
                    { runLogPrologue = mp
                    , runLogEpilogue = me
                    }
        }
    )

  let entryDir = fmap MS.takeDirectory f

  reg <- MM.gets stateLangRegistry
  let parserState =
        emptyPState
          { psModuleConfig = moduleConfig
          , psLangMap = langMap
          , psTypeKinds = Map.map LR.lreTypeKinds (LR.lrEntries reg)
          , psProjectRoot = entryDir
          }

  -- The package that holds the entry file and the working trees this build
  -- reads (PKG-19, PKG-20).
  found <- case f of
    Just path -> do
      config <- MM.ask
      choice <- MM.gets stateWorkspaceChoice
      isInstall <- MM.gets stateInstall
      MM.modify' (\st -> st {stateSourceText = Map.insert path code (stateSourceText st)})
      MM.liftIO (Mod.discoverWorkingSet config choice isInstall path) >>= either MM.throwRejected return
    Nothing -> return (Mod.WorkingSet Nothing Nothing Map.empty Map.empty)
  let holder = Mod.wsHolder found
  MM.modify' (\st -> st {stateWorkingSet = Mod.wsTrees found, stateWorkspace = Mod.wsFile found})

  case Parser.readProgram Nothing f code parserState mempty of
    (Left (pos, e)) -> MM.throwRejectedSource (posSrcLoc pos) (pretty e)
    (Right (mainDag0, mainState)) -> do
      evalMode <- MM.gets stateEvalMode
      when (evalMode && Map.size mainDag0 > 1) . MM.throwRejected $
        "An eval input is one expression in one module, but this eval input declares"
          <+> hsep (punctuate "," (map pretty (Map.keys mainDag0)))
      rejectBareSiblingImports mainDag0
      mainDag1 <- either MM.throwRejected return (keyEntrySiblings mainDag0)
      identity <- entryIdentity holder f code mainDag1
      -- The program's root is the root of the package whose tree holds the
      -- entry, else the entry's directory (MOD-6).
      let projectRoot = case identity of
            PackageEntry _ root _ -> Just root
            StandaloneEntry _ -> entryDir
          program = case identity of
            PackageEntry k _ _ -> k
            StandaloneEntry k -> k
      MM.modify' (\st -> st {stateProjectRoot = projectRoot, stateProgramPackage = program, stateEntryFile = f})
      -- The program's package.yaml: its package's, or the one beside an
      -- entry that lies in no package.
      rootMeta <- case projectRoot of
        Just root | isJust f -> Just <$> Mod.loadPackageMetadata True root
        _ -> return Nothing
      MM.modify' (\st -> st {stateProgramVersion = mfilter (not . T.null) (packageVersion <$> rootMeta)})
      resolveHashIncludes moduleConfig entryDir
      -- A program that is a module of a package has its package's keys
      -- (MOD-5): the entry its position, the file's other modules and its
      -- local imports those of the package.
      (mainDag, pkgs0, rw0, entryKey) <- case identity of
        PackageEntry k root key -> do
          -- a header with no name gives the entry the file's local name
          let anonymous = fmap (\p -> MV ("." <> T.pack (MS.takeBaseName p))) f
              entryKeys0 = [x | x <- Map.keys mainDag1, not (Mod.isLocalImport x) || Just x == anonymous]
              rekey x
                | x `elem` entryKeys0 = key
                | Mod.isLocalImport x = siblingKey (Just (MV k)) x
                | otherwise = x
              keyed = Map.fromList [(rekey x, (renameModE (rekey x) e, edges)) | (x, (e, edges)) <- Map.toList mainDag1]
              (renamed, rws) =
                foldl
                  (\(dg, acc) x -> let (dg', r) = renameLocalImports (MV k) root x dg in (dg', acc <> r))
                  (keyed, [])
                  (Map.keys keyed)
          forM_ f $ \path -> MM.liftIO (Mod.nestedPackageFile root path) >>= mapM_ (nestedRefusal key path k root)
          return (renamed, Map.fromList [(x, (MV k, root)) | x <- Map.keys renamed], Map.fromList rws, Just key)
        StandaloneEntry _ -> do
          -- a header with no name, like no header, makes the entry the
          -- module main (MOD-23)
          let anonymous = fmap (\p -> MV ("." <> T.pack (MS.takeBaseName p))) f
              imported x = any (elem x . map fst . snd) (Map.elems mainDag1)
              rekeyed x = Just x == anonymous && Map.notMember (MV "main") mainDag1 && not (imported x)
              rekey x = if rekeyed x then MV "main" else x
              entry = if any rekeyed (Map.keys mainDag1) then Just (MV "main") else Nothing
          return (Map.fromList [(rekey x, (renameModE (rekey x) e, edges)) | (x, (e, edges)) <- Map.toList mainDag1], Map.empty, Map.empty, entry)
      forM_ [x | x <- Map.keys mainDag, Map.notMember x mainDag0, Just x /= entryKey] $ \x -> do
        clash <- Mod.bareLocalMatch projectRoot (MV (lastComponent (unMVar x)))
        forM_ clash $ \file -> MM.throwRejected $
          "Module" <+> squotes (pretty x) <+> "declared in the entry file has the name of the local module"
            <+> pretty file
      -- capture module-level docs from the main module before imports overwrite them
      MM.modify' (\st -> st
        { stateModuleDoc = psModuleDoc mainState
        , stateModuleEpilogues = psModuleEpilogues mainState
        })
      entryPath <- case f of
        Just path -> Just <$> MM.liftIO (canonicalizePath path)
        Nothing -> return Nothing
      let entryKeys = case identity of
            PackageEntry {} -> []
            StandaloneEntry _ -> [x | x <- Map.keys mainDag, not (Mod.isLocalImport x)]
          metas0 = case (identity, rootMeta) of
            (PackageEntry k _ _, Just m) -> Map.singleton k m
            _ -> Map.empty
          walk = Walk entryKeys entryPath (Mod.wsPassedOver found)
      joinTestDeps metas0 [] (Map.keys mainDag)
      parseImports walk mainDag mainState Map.empty pkgs0 rw0 metas0
  where
    -- Resolve an import to a file path. Local (.dot) imports are project
    -- files and are never downloaded. A missing bare/namespaced import is
    -- auto-downloaded only when stateAutoInstall is set (a make with
    -- --register or --install), we are not in eval mode, its package is not read from a
    -- working tree, and the importing module's package holds no local
    -- module of that name (MOD-7: findModule then names it rather than
    -- install a registry package in its place).
    resolveImport :: Maybe Path -> MVar -> MVar -> MorlocMonad Path
    resolveImport localRoot mainModule importedModule
      | Mod.isLocalImport importedModule =
          Mod.findModule localRoot mainModule importedModule
      | otherwise = do
          present <- Mod.findBareModuleMaybe importedModule
          case present of
            Just path -> return path
            Nothing -> do
              autoInstall <- MM.gets stateAutoInstall
              evalMode <- MM.gets stateEvalMode
              local <- Mod.bareLocalMatch localRoot importedModule
              -- a package read from its working tree is never installed (PKG-19)
              tree <- Mod.workingTreeFor <$> MM.gets stateWorkingSet <*> pure importedModule
              when (autoInstall && not evalMode && isNothing local && isNothing tree) $
                Mod.autoInstallDep (Just librarySpec) importedModule
              Mod.findModule localRoot mainModule importedModule

    -- descend recursively into imports
    --
    -- A module's local imports resolve from the root of its own package
    -- (MOD-6): the program's root for the program, the root of the package
    -- a dotless import names for that package. In such a package, a local
    -- import `.x` becomes the module `p.x` (p the package), so two
    -- packages' local modules of one name stay distinct. @pkgs@ holds each
    -- module's package and root, absent for the modules of a program that is
    -- no package's; @rw@ holds each renamed import's package root and
    -- written name; @metas@ holds each loaded package's package.yaml.
    parseImports ::
      Walk ->
      DAG MVar Import ExprI ->
      PState ->
      Map.Map Path MVar ->
      Map.Map MVar (MVar, Path) ->
      Map.Map MVar (Path, MVar) ->
      Map.Map Text PackageMeta ->
      MorlocMonad (DAG MVar Import ExprI)
    parseImports walk d s m pkgs rw metas = case unimported of
      [] -> do
        -- transfer source positions from parser state into MorlocState
        MM.modify' (\st -> st
          { stateSourceMap = psSourceMap s <> stateSourceMap st
          , stateTermDocs = psTermDocs s <> stateTermDocs st
          , stateDeclDocs = psDeclDocs s <> stateDeclDocs st
          , stateMethodLines = psMethodLines s <> stateMethodLines st
          , stateStreamElems = psStreamElems s <> stateStreamElems st
          , stateMatchSites = psMatchSites s <> stateMatchSites st
          })
        -- emit any docstring warnings accumulated during desugar
        case psWarnings s of
          [] -> return ()
          ws -> MM.tell ws
        -- MOD-5: the module of a program that is no package's keeps its
        -- header as its key, so no import may name a module of that name
        case [(a, v) | (a, v) <- MDD.edgelist d, v `elem` walkEntryKeys walk] of
          (a, v) : _ -> MM.throwRejected $
            "Module" <+> squotes (pretty a) <+> "imports" <+> squotes (pretty v)
              <> ", which names an installed module, but the program's own module has that name;"
              <+> "rename the program's module"
          [] -> return ()
        -- PKG-22: an install build names each workspace member it reads
        -- from the plane instead of its tree
        let imported = Set.fromList [Mod.moduleKey mid | MV key <- Map.keys d, Right (mid, _) <- [Mod.parseModuleKey key]]
        forM_ (Map.toList (walkPassedOver walk)) $ \(k, dir) ->
          when (Set.member k imported) . MM.say $
            "note:" <+> squotes (pretty k) <+> "is read from its installed copy, not its working tree" <+> pretty dir
              <> ": an installed program reads only its own package from a working tree"
        case MDD.findCycle d of
          Nothing -> return d
          Just cyc -> MM.throwRejected $
            "Import cycle:" <+> hsep (punctuate " ->" (map pretty cyc))
      ((mainModule, importedModule) : _) -> do
        importPath <- case Map.lookup importedModule rw of
          Just (root, written) -> Mod.findLocalModuleAt mainModule root written
          Nothing -> do
            localRoot <- case Map.lookup mainModule pkgs of
              Just (_, root) -> return (Just root)
              Nothing -> MM.gets stateProjectRoot
            resolveImport localRoot mainModule importedModule

        -- Every loaded module is reached from the entry file, so importing
        -- the entry file closes a cycle.
        canonPath <- MM.liftIO $ canonicalizePath importPath
        when (Just canonPath == walkEntryPath walk) . MM.throwRejected $
          "Import cycle: module" <+> pretty mainModule <+> "imports the entry file"
            <+> pretty importPath <+> "as" <+> pretty importedModule

        -- Load the <main>.yaml file associated with the main morloc package file
        moduleConfig <- Config.loadModuleConfig (Just importPath)
        -- the package this module belongs to: the one its key names (MOD-5),
        -- read from one place (PKG-18)
        pkg <- case Map.lookup importedModule rw of
          Just _ -> return (Map.lookup mainModule pkgs)
          Nothing
            | Mod.isLocalImport importedModule -> return (Map.lookup mainModule pkgs)
            | otherwise -> fmap (\(k, root) -> (MV k, root)) <$> Mod.packageRootFor importedModule
        workingSet <- MM.gets stateWorkingSet
        let fromTree = maybe True (\(MV k, _) -> Map.member k workingSet) pkg
            newState = s {psModuleConfig = moduleConfig, psOwnModule = fromTree}

        case Map.lookup canonPath m of
          Just other | other /= importedModule -> MM.throwRejected $
            "The file" <+> pretty importPath <+> "is reached as both" <+> squotes (pretty other)
              <+> "and" <+> squotes (pretty importedModule)
          _ -> return ()

        -- a module's file lies in its own package's tree (PKG-19)
        ownRoot <- case pkg of
          Just (_, root) -> return (Just root)
          Nothing -> MM.gets stateProjectRoot
        forM_ ownRoot $ \root ->
          MM.liftIO (Mod.nestedPackageFile root importPath)
            >>= mapM_ (nestedRefusal importedModule importPath (maybe "the program" (unMVar . fst) pkg) root)

        -- a package's metadata is read once, from its root
        metas' <- case pkg of
          Just (MV k, root) | Map.notMember k metas -> do
            meta <- Mod.loadPackageMetadata False root
            return (Map.insert k meta metas)
          _ -> return metas
        (childPath, code') <- openLocalModule importPath
        case Parser.readProgram (Just importedModule) childPath code' newState mempty of
          (Left (pos, e)) -> MM.throwRejectedSource (posSrcLoc pos) (pretty e)
          (Right (fileDag, s')) -> do
            keyed <- keyFileModules importPath code' importedModule (fst <$> pkg) ownRoot fileDag
            d3 <- foldM (insertKeyed importPath) d keyed
            let keys = map fst keyed
            joinTestDeps metas' (Map.keys d) keys
            let (d4, renamed) = case pkg of
                  Just (p, root) ->
                    foldl
                      (\(dg, acc) k -> let (dg', r) = renameLocalImports p root k dg in (dg', acc <> r))
                      (d3, [])
                      keys
                  Nothing -> (d3, [])
                pkgs' = maybe pkgs (\v -> foldl (\acc k -> Map.insert k v acc) pkgs keys) pkg
                rw' = Map.union rw (Map.fromList renamed)
            parseImports walk d4 s' (Map.insert canonPath importedModule m) pkgs' rw' metas'
      where
        -- all modules that have already been parsed
        parsed = Map.keysSet d
        -- find all (module to module) edges in the graph where the imported
        -- module has not yet been parsed
        unimported = filter (\(_, importMod) -> not (Set.member importMod parsed)) (MDD.edgelist d)

    -- PKG-21: a package's test dependencies join a build once it reaches the
    -- package's test suite, before the suite's imports are installed, so
    -- their pins and sources apply to those installs. They rank as an
    -- imported package's, below the program's own pins.
    joinTestDeps :: Map.Map Text PackageMeta -> [MVar] -> [MVar] -> MorlocMonad ()
    joinTestDeps metas before new =
      let joined =
            [ td
            | (k, meta) <- Map.toList metas
            , Just td <- [packageTestDeps meta]
            , any (isTestOf k) new
            , not (any (isTestOf k) before)
            ]
       in MM.modify' (\st -> st {statePackageMeta = joined <> statePackageMeta st})

    -- Whether a module key is package @k@'s test suite or a module below it.
    isTestOf :: Text -> MVar -> Bool
    isTestOf k (MV key) = case Mod.parseModuleKey key of
      Right (mid, "test" : _) -> Mod.moduleKey mid == k
      _ -> False

    nestedRefusal :: MVar -> Path -> Text -> Path -> Path -> MorlocMonad ()
    nestedRefusal key file owner root yaml =
      MM.throwRejected $
        "The module" <+> squotes (pretty key) <+> "of" <+> pretty owner <+> "is read from" <+> pretty file
          <> ", which lies below" <+> pretty yaml <+> "inside the tree rooted at" <+> pretty root
          <> "; a package's files do not lie below another package.yaml (a test suite's dependencies"
          <+> "go under test-deps in the package's own package.yaml)"

    resolveHashIncludes :: ModuleConfig -> Maybe Path -> MorlocMonad ()
    resolveHashIncludes moduleConfig configDir =
      -- Resolve the main module's @hash-include@ patterns, relative to the
      -- directory of the config file that lists them, into a concrete
      -- list of files. Their contents will be folded into every pool's
      -- cache hash so that editing a foreign source file (or a runtime
      -- data file the user explicitly lists) invalidates the cache. Scope
      -- validation rejects absolute paths and @..@ traversals; the same
      -- contract as @packageInclude@.
      case moduleConfigHashInclude moduleConfig of
        Just patterns | not (null patterns) -> do
          MM.liftIO $ Install.validateIncludeScope patterns
          case configDir of
            Just dir -> do
              paths <- MM.liftIO $ Install.resolveIncludePatterns dir patterns
              MM.modify' (\st -> st {stateHashIncludePaths = paths})
            Nothing -> return ()
        _ -> return ()

    -- Give a package module's local imports their package-qualified names,
    -- returning each new name's package root and written name.
    renameLocalImports ::
      MVar -> Path -> MVar -> DAG MVar Import ExprI -> (DAG MVar Import ExprI, [(MVar, (Path, MVar))])
    renameLocalImports (MV p) root k dag = case Map.lookup k dag of
      Nothing -> (dag, [])
      Just (ExprI i e, edges) ->
        let locals = [v | (v, _) <- edges, Mod.isLocalImport v]
            qualified v@(MV t) = if Mod.isLocalImport v then MV (p <> t) else v
            renameImport imp = imp {importModuleName = qualified (importModuleName imp)}
            renameExpr (ExprI j (ModE n es)) = ExprI j (ModE n (map renameExpr es))
            renameExpr (ExprI j (ImpE imp)) = ExprI j (ImpE (renameImport imp))
            renameExpr x = x
            edges' = [(qualified v, renameImport imp) | (v, imp) <- edges]
         in ( Map.insert k (renameExpr (ExprI i e), edges') dag
            , [(qualified v, (root, v)) | v <- locals]
            )

    -- MOD-1, MOD-5: the module the import reaches takes the import's key;
    -- every other module of the file is a local module of the file's
    -- package. The reached one is the module named by the import's last
    -- component, or the file's only module when it has no header of its own.
    keyFileModules ::
      Path -> Text -> MVar -> Maybe MVar -> Maybe Path -> DAG MVar Import ExprI -> MorlocMonad [(MVar, (ExprI, [(MVar, Import)]))]
    keyFileModules path source key pkgKey root fileDag = do
      rejectBareSiblingImports fileDag
      let entries = Map.toList fileDag
          lastPart (MV t) = lastComponent t
          -- the key's module path, e.g. `lib.math` for `.lib.math` or `l/p.lib.math`
          keyPath = T.dropWhile (== '.') (last (T.splitOn "/" (unMVar key)))
          names n = n == keyPath || ("." <> n) `T.isSuffixOf` keyPath
          named = [e | e@(MV n, _) <- entries, names n]
          -- a header-less file is read as `module main`
          headerless = not (declaresHeader source)
          anonymous = case entries of
            [e@(MV n, _)] | T.isPrefixOf "." n || (n == "main" && headerless) -> [e]
            _ -> []
      reached <- case named <> anonymous of
        (e : _) -> return e
        [] -> MM.throwRejected $
          "Loading" <+> pretty path <+> "for the import of" <+> pretty key
            <+> "found no module of that name; it declares"
            <+> hsep (punctuate "," (map (pretty . fst) entries))
      let others = filter ((/= fst reached) . fst) entries
          localName (MV n) = MV ("." <> lastComponent n)
          step seen = Set.union seen $ Set.fromList
            [ v | (n, (_, edges)) <- (fst reached, snd reached) : others
            , n == fst reached || Set.member (localName n) seen
            , (v, _) <- edges ]
          closure seen = let seen' = step seen in if seen' == seen then seen else closure seen'
          used = closure Set.empty
      siblings <- forM (filter (\(n, _) -> Set.member (localName n) used) others) $ \(n, e) -> do
        clash <- Mod.bareLocalMatch root (MV (lastPart n))
        case clash of
          Just file -> MM.throwRejected $
            "Module" <+> squotes (pretty n) <+> "declared in" <+> pretty path
              <+> "has the name of the local module" <+> pretty file
          Nothing -> return (siblingKey pkgKey n, e)
      return ((key, snd reached) : siblings)

    insertKeyed ::
      Path -> DAG MVar Import ExprI -> (MVar, (ExprI, [(MVar, Import)])) -> MorlocMonad (DAG MVar Import ExprI)
    insertKeyed path dag (k, (e, edges))
      | Map.member k dag = MM.throwRejected $
          "Loading" <+> pretty path <+> "declares the module" <+> squotes (pretty k)
            <> ", which is already loaded"
      | otherwise = return (Map.insert k (renameModE k e, edges) dag)

-- | Imports, by one module of a file, of another module of the file by its
-- bare name (MOD-1 has them imported as @.name@).
bareSiblingImports :: DAG MVar Import ExprI -> [(MVar, MVar)]
bareSiblingImports dag =
  [ (n, v)
  | (n, (_, edges)) <- Map.toList dag
  , (v, _) <- edges
  , v /= n
  , Map.member v dag
  ]

-- | A bare import of a sibling's name names an installed module (MOD-7);
-- when none is installed, the sibling was meant, and the error says how to
-- import it.
rejectBareSiblingImports :: DAG MVar Import ExprI -> MorlocMonad ()
rejectBareSiblingImports dag =
  forM_ (bareSiblingImports dag) $ \(n, v) -> do
    installed <- Mod.findBareModuleMaybe v
    when (isNothing installed) . MM.throwRejected $
      "Module" <+> squotes (pretty n) <+> "imports" <+> squotes (pretty v)
        <+> "by a bare name, which names an installed module, and none is installed;"
        <+> "a module of the same file is imported as" <+> squotes ("import ." <> pretty v)

-- | A sibling module's key: local to the program, or to package @p@.
siblingKey :: Maybe MVar -> MVar -> MVar
siblingKey pkgKey (MV n) = case pkgKey of
  Just (MV p) -> MV (p <> "." <> lastComponent n)
  Nothing -> MV ("." <> lastComponent n)

lastComponent :: Text -> Text
lastComponent t = case T.split (\c -> c == '.' || c == '/') t of
  [] -> t
  parts -> last parts

renameModE :: MVar -> ExprI -> ExprI
renameModE k (ExprI i (ModE _ es)) = ExprI i (ModE k es)
renameModE _ e = e

-- | What the import walk keeps of the entry: the keys of a program that is
-- no package's, the entry file, and the package whose tree holds an entry
-- that does not name its position there.
data Walk = Walk
  { walkEntryKeys :: [MVar]
  , walkEntryPath :: Maybe Path
  , walkPassedOver :: Map.Map Text Path
  }

-- | An entry file is a module of the package whose tree holds it, with the
-- package's key and root and its own key, or, in no package's tree, a
-- program of its own (PKG-1, MOD-5).
data EntryIdentity
  = PackageEntry Text Path MVar
  | StandaloneEntry Text

-- | The identity of the entry file (MOD-23). An entry in the tree of a
-- package is the module of its position there, and its header, if it names
-- one, names that position, as an import of the position would (MOD-5). An
-- entry in no package's tree is the package @local/<header>@, whose header
-- is one name: a dotted one names a submodule.
entryIdentity :: Maybe (Mod.ModuleId, Path) -> Maybe Path -> Text -> DAG MVar Import ExprI -> MorlocMonad EntryIdentity
entryIdentity holder f source dag = do
  let named = [n | MV n <- Map.keys dag, not ("." `T.isPrefixOf` n)]
      headerless = not (declaresHeader source)
      header = case named of
        [n] | not headerless -> Just n
        _ -> Nothing
  case (holder, f) of
    (Just (mid, root), Just path) -> do
      file <- MM.liftIO (canonicalizePath path)
      let name = Mod.midName mid
          rel = MS.splitDirectories (MS.makeRelative root file)
          position = case rel of
            [x] | T.pack x `elem` ["main.loc", name <> ".loc"] -> Just []
            xs@(_ : _) | Just stem <- T.stripSuffix ".loc" (T.pack (last xs)) ->
              let p = map T.pack (init xs) <> [stem]
               in Just (if last p == "main" then init p else p)
            _ -> Nothing
      case position of
        Just pos | all Mod.validModuleName pos -> do
          let keyPath = T.intercalate "." (name : pos)
              key = Mod.moduleKey mid <> T.concat (map ("." <>) pos)
          forM_ header $ \n ->
            unless (n == keyPath || ("." <> n) `T.isSuffixOf` keyPath) . MM.throwRejected $
              "The entry file" <+> pretty path <+> "lies in the tree of the package" <+> squotes (pretty (Mod.moduleKey mid))
                <+> parens (pretty root) <> ", so it is the module of its position," <+> squotes (pretty key)
                <> ", but its header names the module" <+> squotes (pretty n) <> ". Give it the header"
                <+> squotes (pretty (last (name : pos))) <> ", a header with no name, or none;"
                <+> "a program of its own lies outside every package's tree"
          return (PackageEntry (Mod.moduleKey mid) root (MV key))
        _ -> MM.throwRejected $
          "The entry file" <+> pretty path <+> "lies in the tree of the package" <+> squotes (pretty (Mod.moduleKey mid))
            <+> parens (pretty root) <> ", but its path there," <+> squotes (pretty (MS.joinPath rel))
            <> ", names no module: each directory and the file's name, without .loc, is a module name"
            <+> "(a lowercase letter, then lowercase letters, digits and dashes). Rename it,"
            <+> "or move it out of the package's tree"
    (_, path) -> case header of
      Just n | "." `T.isInfixOf` n -> MM.throwRejected $
        maybe "The entry" (\p -> "The entry file" <+> pretty p) path <+> "declares the module" <+> squotes (pretty n)
          <> ", which names a submodule of the package" <+> squotes (pretty (T.takeWhile (/= '.') n))
          <> ", but the file lies in no such package; give the program a name of its own without a dot"
      _ -> return (StandaloneEntry (programKey header))
  where
    programKey header = Mod.localLibraryName <> "/" <> fromMaybe "main" header

-- | Whether a file declares a module header; one without is read as
-- @module main (*)@. A file reaches this only after it parsed, so it lexes.
declaresHeader :: Text -> Bool
declaresHeader source = case Lexer.lexMorlocUnlaid "" source of
  Right (toks, _, _) -> any ((== TokModule) . locToken) toks
  Left _ -> False

-- | In the entry file, the module no sibling imports is the program; when
-- several are imported by none, the one named @main@ is. Every other module
-- is a local module, imported as @.name@ (MOD-1); one the program does not
-- reach is dropped, as in an imported file.
keyEntrySiblings :: DAG MVar Import ExprI -> Either MDoc (DAG MVar Import ExprI)
keyEntrySiblings dag
  | Map.size dag < 2 = Right dag
  | otherwise =
      let entries = Map.toList dag
          local (MV n) = MV ("." <> lastComponent n)
          imported = Set.fromList [v | (_, (_, edges)) <- entries, (v, _) <- edges]
          roots = [n | (n, _) <- entries, not (Set.member (local n) imported)]
          rootOf = case roots of
            [r] -> Just r
            _ | MV "main" `elem` roots -> Just (MV "main")
            _ -> Nothing
       in case rootOf of
            Just rootName ->
              let rekeyed =
                    Map.fromList
                      [ if n == rootName then (n, v) else (local n, (renameModE (local n) e, edges))
                      | (n, v@(e, edges)) <- entries
                      ]
                  reach seen [] = seen
                  reach seen (k : ks)
                    | Set.member k seen = reach seen ks
                    | otherwise = reach (Set.insert k seen) (ks <> maybe [] (map fst . snd) (Map.lookup k rekeyed))
                  reached = reach Set.empty [rootName]
               in Right (Map.filterWithKey (\k _ -> Set.member k reached) rekeyed)
            Nothing ->
              Left $
                "The entry file declares several modules that no other module of it imports;"
                  <+> "name the program's module" <+> squotes "main" <> ", and import the others as"
                  <+> squotes ".name" <> ":" <+> hsep (punctuate "," (map pretty roots))

-- | assume @t@ is a filename and open it, return file name and contents
openLocalModule :: Path -> MorlocMonad (Maybe Path, Text)
openLocalModule filename = do
  code <- liftIO $ MT.readFile filename
  MM.modify' (\st -> st {stateSourceText = Map.insert filename code (stateSourceText st)})
  return (Just filename, code)

{- | Build a map from language aliases to Lang values, combining the
registry (built-in languages) with filesystem-discovered plugins.
-}
buildLangMap' :: MorlocMonad (Map.Map T.Text Lang)
buildLangMap' = do
  -- Discover plugin languages on the filesystem
  home <- MM.asks configHome
  let langDir = home </> "lang"
  exists <- liftIO $ doesDirectoryExist langDir
  plugins <-
    if not exists
      then return []
      else do
        dirs <- liftIO $ sort <$> listDirectory langDir
        concat <$> mapM (scanLangDir langDir) dirs
  builtin <- either (MM.throwCompilerBug . pretty) return MM.builtinLangRegistry
  either (MM.throwRejected . pretty) return (pluginClaims builtin plugins)
  -- A name registered already is this plugin's, from an earlier scan.
  MM.modify' $ \s ->
    s {stateLangRegistry = foldl (\r (_, (n, e, as)) -> if Map.member n (LR.lrEntries r) then r else LR.extendRegistry n e as r) (stateLangRegistry s) plugins}
  LR.buildLangMap <$> MM.gets stateLangRegistry
  where
    -- Each name or alias, case folded, names one language.
    pluginClaims :: LR.LangRegistry -> [(FilePath, (T.Text, LR.LangRegistryEntry, [T.Text]))] -> Either String ()
    pluginClaims builtin = go (Map.map (\n -> "the built-in language " <> T.unpack n) (Map.mapKeys T.toLower (LR.lrAliases builtin)))
      where
        go _ [] = Right ()
        go owners ((path, (n, _, as)) : rest) =
          case [(k, o) | k <- Set.toList (Set.fromList (map T.toLower (n : as))), Just o <- [Map.lookup k owners]] of
            (k, o) : _ ->
              Left (path <> " claims the language name '" <> T.unpack k <> "', which " <> o <> " already uses")
            [] -> go (foldr (\k -> Map.insert (T.toLower k) path) owners (n : as)) rest

    scanLangDir :: FilePath -> String -> MorlocMonad [(FilePath, (T.Text, LR.LangRegistryEntry, [T.Text]))]
    scanLangDir langDir dirName = do
      let descPath = langDir </> dirName </> "lang.yaml"
      hasDesc <- liftIO $ doesFileExist descPath
      if not hasDesc
        then return []
        else do
          result <- liftIO $ LR.parseLangYamlEntry descPath
          case result of
            Left err -> MM.throwRejected (pretty err)
            Right x -> return [(descPath, x)]
