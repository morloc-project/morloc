{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.RustOnly
Description : Limit a standalone program to morloc and Rust code
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A standalone executable holds morloc and Rust code only (ALONE-4). The limit
is applied to the program before any placement is compared (ALONE-5): the
trees, instances, signatures and native types keep only what such an
executable can hold, so everything after this pass sees a program that has
nothing else. A command that cannot do without what was dropped is refused
(ALONE-6, ALONE-7, ALONE-15).
-}
module Morloc.CodeGenerator.RustOnly
  ( restrictToRust
  ) where

import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (rustLang)
import Morloc.CodeGenerator.Realize (instanceLanguages)
import qualified Morloc.Data.GMap as GMap
import Morloc.Data.Doc
import Morloc.Frontend.AST (findTypeTerms)
import qualified Morloc.Frontend.Instances as FI
import Morloc.Frontend.Namespace
import Morloc.Frontend.Rename (displayName)
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
import qualified System.Directory as SD
import System.FilePath (addTrailingPathSeparator)

type Typed = AnnoS (Indexed TypeU) Many Int

-- | Why a standalone executable cannot hold a term.
data Obstacle
  = -- | A term with implementations in these languages only.
    Foreign EVar [Lang]
  | -- | A bracket step whose instances run in these languages only.
    ForeignStep [Lang]
  | RemoteJob EVar
  | DataFile EVar
  | -- | A package that runs these programs.
    RunsPrograms Text [Text]
  | -- | A package whose setup built these libraries.
    SharedLibraries Text [Path]
  | -- | A package read from its working tree, where its setup has not run.
    SetupScript Text
  deriving (Eq, Ord)

-- | An obstacle and the index of the node that meets it.
type Found = (Obstacle, Int)

-- | Drop from a program what a standalone executable cannot hold, or refuse
-- it, naming everything that stands in the way of one of its commands.
restrictToRust :: [Typed] -> MorlocMonad [Typed]
restrictToRust es = do
  Specs specs <- MM.gets stateSpecs
  scope <- MM.getGeneralScope
  library <- MM.asks configLibrary
  env <- MM.gets stateInstances
  labels <- MM.gets stateManifoldConfig
  packageObstacle <- findPackageObstacles
  let rustEnv = onlyRustInstances env
      fitWith done =
        fit
          Checks
            { ckSpecs = done
            , ckSource = packageObstacle
            , ckRemote = \k -> isJust (Map.lookup k labels >>= manifoldConfigRemote)
            , ckStep = \t ev app -> stepObstacle library scope env rustEnv t ev app
            , ckInstance = \ev -> mapMaybe packageObstacle (filter isRust (instanceSources env ev))
            }
      -- a specialization's own shared references come before it
      implicit = implicitSources scope rustEnv packageObstacle
      fitTree done within t = do
        t' <- fitWith done within t
        tell (implicit t')
        return t'
      -- each obstacle once: a chain of specializations that each call the
      -- one before twice would otherwise double them at every link
      fitSpec done s@(AnnoS _ _ (VarS v _)) = Map.insert v (Set.toList . Set.fromList <$> runWriter (fitTree done (specName v) s)) done
      fitSpec done _ = done
      fitSpecs = List.foldl' fitSpec Map.empty specs
      fitted = [runWriter (fitTree fitSpecs Nothing e) | e <- es]
  found <- fmap concat . forM (zip es fitted) $ \(AnnoS (Idx i _) _ _, (_, obstacles)) -> do
    command <- commandOf i
    return [(o, (at, command)) | (o, at) <- obstacles]
  unless (null found) $ refuse found
  let trees = map fst fitted
      reached = reach (Map.map fst fitSpecs) Set.empty (concatMap calls trees)
  MM.modify' $ \s ->
    s
      { stateSpecs = Specs [t | AnnoS _ _ (VarS v _) <- specs, Set.member v reached, Just (t, _) <- [Map.lookup v fitSpecs]]
      , stateInstances = rustEnv
      , stateSignatures = GMap.mapVals onlyRustSignature (stateSignatures s)
      , stateSources = GMap.mapVals (filter isRust) (stateSources s)
      , stateConcreteTypedefs = Map.filterWithKey (\l _ -> l == rustLang) (stateConcreteTypedefs s)
      , statePackageMeta = map onlyRustPackage (statePackageMeta s)
      }
  return trees
  where
    specName = Just . displayName
    calls t = [v | AnnoS _ _ (CallS v) <- annoNodes t]
    reach _ seen [] = seen
    reach specs seen (v : vs)
      | Set.member v seen = reach specs seen vs
      | Just t <- Map.lookup v specs = reach specs (Set.insert v seen) (calls t <> vs)
      | otherwise = reach specs seen vs

isRust :: Source -> Bool
isRust = (== rustLang) . srcLang

data Checks = Checks
  { ckSpecs :: Map.Map EVar (Typed, [Found])
  , ckSource :: Source -> Maybe Obstacle
  , ckRemote :: Int -> Bool
  , ckStep :: Indexed TypeU -> PatEvidence -> PatApp Typed -> Maybe Obstacle
  , ckInstance :: PatEvidence -> [Obstacle]
  }

-- | A tree with only the implementations a standalone executable can hold,
-- and what stands in the way where a term is left with none. The name is
-- that of the enclosing term.
fit :: Checks -> Maybe EVar -> Typed -> Writer [Found] Typed
fit ck within tree@(AnnoS g@(Idx i _) c e) = case e of
  VarS v (Many ev alts@(_ : _)) -> do
    let tried = [(k, a, runWriter (fit ck (Just (displayName v)) a)) | (k, a) <- alts]
        foreignLangs = unique [srcLang src | (_, AnnoS _ _ (ExeS (SrcCall (Idx _ src))), _) <- tried, not (isRust src)]
        rest = concat [found | (_, a, (_, found)) <- tried, not (isForeign a)]
    case [(k, a) | (k, _, (a, [])) <- tried] of
      [] -> do
        tell (if null rest then [(Foreign (displayName v) foreignLangs, i)] else rest)
        return tree
      kept -> return (AnnoS g c (VarS v (Many ev kept)))
  ExeS (SrcCall (Idx _ src))
    | not (isRust src) -> tell [(Foreign (displayName (srcAlias src)) [srcLang src], i)] >> return tree
    | otherwise -> tell [(o, i) | Just o <- [ckSource ck src]] >> return tree
  CallS v -> tell (maybe [] snd (Map.lookup v (ckSpecs ck))) >> return tree
  PatS t _ ev app -> do
    tell [(o, i) | o <- maybeToList (ckStep ck t ev app) <> ckInstance ck ev]
    inside
  LabelS k (AnnoS _ _ inner) -> do
    when (ckRemote ck k) $ tell [(RemoteJob (nameOf inner), i)]
    inside
  IntrinsicS IntrDatafile _ -> tell [(DataFile here, i)] >> inside
  _ -> inside
  where
    inside = AnnoS g c <$> mapExprSM (fit ck within) e
    here = fromMaybe (EV "a command") within
    isForeign (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) = not (isRust src)
    isForeign _ = False
    nameOf (VarS v _) = displayName v
    nameOf (BndS v) = displayName v
    nameOf (LetBndS v) = displayName v
    nameOf _ = here

-- | A step the Rust instances alone would change. An instance left with no
-- source looks like one a list on the wire serves, so a step that some
-- language's source, or an error, answers under every instance must not be
-- answered with no language under the Rust ones.
stepObstacle :: Path -> Scope -> InstanceEnv -> InstanceEnv -> Indexed TypeU -> PatEvidence -> PatApp a -> Maybe Obstacle
stepObstacle library scope env rustEnv (Idx i t) ev app =
  case (languages env, languages rustEnv) of
    (Right [], _) -> Nothing
    (Right langs, Right []) -> Just (ForeignStep langs)
    (Right langs, Left _) -> Just (ForeignStep langs)
    (Left _, Right _) -> Just (ForeignStep (unique (map srcLang (instanceSources env ev))))
    _ -> Nothing
  where
    languages e = instanceLanguages library scope e (Idx i (typeOf t)) ev app

-- | Where a tree holds a type that Rust code converts through an instance
-- whose package an executable cannot hold: no call in the tree names such a
-- function, since code generation adds it.
implicitSources :: Scope -> InstanceEnv -> (Source -> Maybe Obstacle) -> Typed -> [Found]
implicitSources scope rustEnv packageObstacle tree
  | Map.null refused = []
  | otherwise =
      Set.toList . Set.fromList $
        [(o, i) | AnnoS (Idx i t) _ _ <- annoNodes tree, v <- Set.toList (within Set.empty (findTypeTerms t)), o <- Map.findWithDefault [] v refused]
  where
    refused =
      Map.fromListWith (<>)
        [ (extractKey h, [o])
        | cls <- [FI.packableClass, ClassName "Functor"]
        , d <- FI.instanceDecls rustEnv cls
        , h : _ <- [reverse (snd (ikHead (idKey d)))]
        , (_, impls) <- Map.elems (idMethods d)
        , ImplSource _ (Idx _ src) <- impls
        , Just o <- [packageObstacle src]
        ]
    -- the types a type is made of, through the declarations it names
    within seen [] = seen
    within seen (v : vs)
      | Set.member v seen = within seen vs
      | otherwise = within (Set.insert v seen) ([v' | (_, body, _, _, _) <- Map.findWithDefault [] v scope, v' <- findTypeTerms body] <> vs)

-- | The sources of the instances a step calls.
instanceSources :: InstanceEnv -> PatEvidence -> [Source]
instanceSources env ev =
  [ src
  | Just key <- map (>>= evidenceInstance) (patReceiver ev : patBounds ev)
  , d <- FI.instanceDecls env (ikClass key)
  , idKey d == key
  , (_, impls) <- Map.elems (idMethods d)
  , ImplSource _ (Idx _ src) <- impls
  ]

onlyRustInstances :: InstanceEnv -> InstanceEnv
onlyRustInstances env = env {ieByClass = Map.map (map decl) (ieByClass env)}
  where
    decl d = d {idMethods = Map.map (fmap (filter keep)) (idMethods d)}
    keep (ImplSource _ (Idx _ src)) = isRust src
    keep _ = True

onlyRustSignature :: SignatureSet -> SignatureSet
onlyRustSignature s = case s of
  Monomorphic t -> Monomorphic t {termConcrete = [x | x@(_, Idx _ src) <- termConcrete t, isRust src]}
  _ -> s

-- | A package's needs for its Rust code. A package that runs programs or has
-- built a library is refused where it is reached, so what is left of those
-- belongs to code the executable does not hold.
onlyRustPackage :: PackageMeta -> PackageMeta
onlyRustPackage m =
  m
    { packagePyDeps = Map.empty
    , packageRDeps = Map.empty
    , packageCppDeps = Map.empty
    , packageCppLibs = Map.empty
    , packageCxxFlags = []
    , packageToolDeps = Map.empty
    , packageToolBins = Map.empty
    , packageLocalDeps = Map.filterWithKey (\l _ -> l == langName rustLang) (packageLocalDeps m)
    , packageLangVersions = Map.filterWithKey (\l _ -> l == langName rustLang) (packageLangVersions m)
    }

-- | For each source, what keeps its package out of a standalone executable.
findPackageObstacles :: MorlocMonad (Source -> Maybe Obstacle)
findPackageObstacles = do
  config <- MM.ask
  program <- MM.gets stateProgramPackage
  root <- fromMaybe "." <$> MM.gets stateProjectRoot
  ws <- MM.gets stateWorkingSet
  keys <- unique . Map.elems <$> MM.gets stateModulePackages
  found <- fmap concat . forM keys $ \key -> case Mod.parseModuleKey key of
    Left _ -> return []
    Right (mid, _) -> do
      let installed = Mod.moduleInstallDir config mid
          dir
            | Just tree <- Map.lookup key ws = wtRoot tree
            | key == program = root
            | otherwise = installed
          libDir = Mod.exposeLibDir (Mod.exposeDirsFor config mid)
      path <- liftIO $ SD.canonicalizePath dir
      isInstalled <- liftIO $ (== path) <$> SD.canonicalizePath installed
      described <- liftIO $ SD.doesFileExist (dir </> "package.yaml")
      meta <- if described then Just <$> Mod.readPackageMeta dir else return Nothing
      built <- liftIO $ do
        exists <- SD.doesDirectoryExist libDir
        if exists && isInstalled then List.sort <$> SD.listDirectory libDir else return []
      let programs = concat (maybe [] (Map.elems . packageToolBins) meta)
          obstacle
            | not (null built) = Just (SharedLibraries key built)
            | not isInstalled && isJust (meta >>= packageSetup) = Just (SetupScript key)
            | not (null programs) = Just (RunsPrograms key programs)
            | otherwise = Nothing
      return [(addTrailingPathSeparator path, obstacle)]
  -- the innermost package directory that holds a file is its package
  let ordered = List.sortOn (negate . length . fst) found
  termSources <- MM.gets (concat . GMap.elems . stateSources)
  decls <- MM.gets (concat . Map.elems . ieByClass . stateInstances)
  let methodSources = [src | d <- decls, (_, impls) <- Map.elems (idMethods d), ImplSource _ (Idx _ src) <- impls]
      paths = unique (mapMaybe srcPath (filter isRust (termSources <> methodSources)))
  owners <- liftIO . forM paths $ \p -> do
    p' <- SD.canonicalizePath p
    return (p, listToMaybe [o | (dir, o) <- ordered, dir `List.isPrefixOf` p'])
  let byPath = Map.fromList [(p, o) | (p, Just (Just o)) <- owners]
  return (\src -> srcPath src >>= (`Map.lookup` byPath))

-- | The command an export is, or is a part of.
commandOf :: Int -> MorlocMonad EVar
commandOf i = do
  name <- fromMaybe (EV "?") <$> MM.metaName i
  companions <- MM.gets stateCompanionOf
  return $ maybe (displayName name) (displayName . fst) (Map.lookup name companions)

-- | Every obstacle once, with the places that meet it and the commands that
-- need each. A package is placed where it is first reached.
refuse :: [(Obstacle, (Int, EVar))] -> MorlocMonad a
refuse found = do
  srcMap <- MM.gets stateSourceMap
  let place at = maybe "<unknown location>" pretty (Map.lookup at srcMap)
      byPlace o uses
        | isPackage o = take 1 places
        | otherwise = places
        where
          places = Map.elems (Map.fromListWith joined [(Map.lookup at srcMap, (at, [c])) | (at, c) <- uses])
          joined (_, new) (at, old) = (at, old <> new)
      report (o, uses) =
        let shown = byPlace o uses
            allCommands = unique (map snd uses)
            row (at, cs) = place at <> ":" <+> commands (if isPackage o then allCommands else unique cs)
            more = length shown - maxPlaces
         in vsep $
              [describe o]
                <> map (indent 4 . row) (take maxPlaces shown)
                <> [indent 4 ("and" <+> pretty more <+> "more places") | more > 0]
      groups = List.sortOn (minimum . map ((`Map.lookup` srcMap) . fst) . snd) [(o, us) | (o, us) <- Map.toList (Map.fromListWith (flip (<>)) [(o, [u]) | (o, u) <- found])]
  MM.throwRejected . vsep $
    ["This program cannot be made a standalone executable, which holds morloc and Rust code only."]
      <> map report groups
      <> ["A library's Rust implementations are in its Rust module, such as root-rust for root." | any (isForeign . fst) found]
  where
    maxPlaces = 5
    isForeign o = case o of
      Foreign _ _ -> True
      ForeignStep _ -> True
      _ -> False
    isPackage o = case o of
      RunsPrograms _ _ -> True
      SharedLibraries _ _ -> True
      SetupScript _ -> True
      _ -> False
    commands [c] = "needed by the command" <+> name c
    commands cs = "needed by the commands" <+> hsep (punctuate "," (map name cs))
    name = squotes . pretty
    listed xs = hsep (punctuate "," (map pretty xs))
    describe o = case o of
      Foreign v langs -> name v <+> "has no morloc or Rust implementation, only" <+> listed langs
      ForeignStep langs -> "this bracket step calls an instance with no Rust implementation, only" <+> listed langs
      RemoteJob v -> "the label on" <+> name v <+> "sends its calls to a remote job"
      DataFile v -> name v <+> "uses @datafile, whose file is on the machine that builds the program"
      RunsPrograms p programs -> "the package" <+> squotes (pretty p) <+> "runs programs that must be installed:" <+> listed programs
      SharedLibraries p libs -> "the package" <+> squotes (pretty p) <+> "has shared libraries built by its setup script:" <+> listed libs
      SetupScript p -> "the package" <+> squotes (pretty p) <+> "has a setup script, which may build shared libraries"
