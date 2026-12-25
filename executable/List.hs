{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : List
Description : `morloc list`: installed modules and programs as rows
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Prints one tab-separated row per entry of every installed module and
program, the full detail of one entry, or either as JSON
(model/language/listing.md).
-}
module List
  ( cmdList
  , ModuleManifest (..)
  , ProgramManifest (..)
  , ProgramCommand (..)
  , readModuleManifests
  , visibleCommands
  , invocationOf
  ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, forM_, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as JK
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Morloc.Data.Zip (zipWithPrefix, zipWithSame)
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf, partition, sort, sortOn, tails, transpose)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, getCurrentTime)
import qualified Morloc.Config as Config
import Morloc.Data.Doc (render)
import Morloc.Listing (Entry (..), Interface (..), firstProse, moduleInterface, sanitize)
import Morloc.Module (findMainLocFile)
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
import qualified Morloc.ProgramBuilder.Build as Build
import Morloc.ProgramBuilder.Paths (installedManifestPath)
import Morloc.Version (versionStr)
import System.Directory
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hPutStrLn, openTempFile, stderr)
import UI (ListCommand (..))

data ModuleManifest = ModuleManifest
  { mmName :: T.Text
  , mmVersion :: T.Text
  , mmSynopsis :: T.Text
  , mmMorlocDeps :: [T.Text]
  , mmLibrary :: T.Text
  , mmHash :: T.Text
  , mmReason :: T.Text
  , mmTime :: Maybe Integer
  , mmRecord :: JSON.Value
  -- ^ the whole install record
  }

data ProgramManifest = ProgramManifest
  { pmName :: T.Text
  , pmCommands :: [ProgramCommand]
  , pmGroups :: [T.Text]
  , pmDesc :: [T.Text]
  , pmTime :: Maybe Integer
  -- ^ when it was built, in seconds since the epoch
  , pmRecord :: JSON.Value
  -- ^ the whole manifest
  }

data ProgramCommand = ProgramCommand
  { pcName :: T.Text
  , pcReturnType :: T.Text
  , pcArgTypes :: [T.Text]
  , pcInternal :: Bool
  , pcGroup :: Maybe T.Text
    -- ^ The group a command is nested under, if any. A grouped command is
    -- reached as @<group> <name>@, so the group belongs to how it is
    -- invoked and not just to how it is displayed.
  , pcDesc :: [T.Text]
  }

-- | The commands a user can actually invoke. The compiler synthesizes a
-- hidden entry point for every @--' with:@ / @--' render:@ directive and
-- marks it @internal@; the nexus hides those, and so must anything else
-- that reports a program's command surface.
visibleCommands :: ProgramManifest -> [ProgramCommand]
visibleCommands = filter (not . pcInternal) . pmCommands

-- | The visible commands in the order the program's help lists them: each
-- group's commands, the groups in declared order, then the ungrouped ones.
helpOrder :: ProgramManifest -> [ProgramCommand]
helpOrder pm =
  concat [[c | c <- cs, pcGroup c == Just g] | g <- pmGroups pm]
    <> [c | c <- cs, pcGroup c == Nothing]
    <> [c | c <- cs, maybe False (`notElem` pmGroups pm) (pcGroup c)]
  where
    cs = visibleCommands pm

-- | What the user types to reach a command. A grouped command is a nested
-- subcommand, so its group is part of the invocation.
invocationOf :: ProgramCommand -> T.Text
invocationOf c = maybe n (\g -> g <> " " <> n) (pcGroup c)
  where
    n = pcName c

instance JSON.FromJSON ModuleManifest where
  parseJSON = JSON.withObject "ModuleManifest" $ \o -> do
    key <- o JSON..:? "key"
    name <- o JSON..:? "name"
    named <- case maybe name Just key of
      Nothing -> fail "the record names no module"
      Just k -> either (const (fail ("the record names no module: " <> show k))) (const (return k)) (Mod.parseModuleKey k)
    ModuleManifest named
      <$> (fromMaybe "" <$> o JSON..:? "version")
      <*> (fromMaybe "" <$> o JSON..:? "synopsis")
      <*> (o JSON..:? "morloc_dependencies" JSON..!= [] >>= mapM (JSON.withObject "MorlocDep" (JSON..: "name")))
      <*> (fromMaybe "" <$> o JSON..:? "library")
      <*> (fromMaybe "" <$> o JSON..:? "installed_hash")
      <*> (fromMaybe "" <$> o JSON..:? "install_reason")
      <*> o JSON..:? "install_time"
      <*> pure (JSON.Object o)

instance JSON.FromJSON ProgramManifest where
  parseJSON = JSON.withObject "ProgramManifest" $ \o ->
    ProgramManifest
      <$> o JSON..:? "name" JSON..!= ""
      <*> o JSON..:? "commands" JSON..!= []
      <*> (o JSON..:? "groups" JSON..!= [] >>= mapM (JSON.withObject "group" (JSON..: "name")))
      <*> o JSON..:? "desc" JSON..!= []
      <*> (o JSON..:? "build" >>= maybe (return Nothing) (JSON.withObject "build" (JSON..:? "time")))
      <*> pure (JSON.Object o)

instance JSON.FromJSON ProgramCommand where
  parseJSON = JSON.withObject "ProgramCommand" $ \o ->
    ProgramCommand
      <$> o JSON..: "name"
      <*> parseReturnType o
      <*> (o JSON..:? "args" JSON..!= [] >>= mapM (JSON.withObject "arg" argType))
      <*> o JSON..:? "internal" JSON..!= False
      <*> o JSON..:? "group"
      <*> o JSON..:? "desc" JSON..!= []
    where
      -- a flag is a Bool parameter, and the manifest gives it no type
      argType a = do
        kind <- a JSON..:? "kind"
        if kind == Just ("flag" :: T.Text) then return "Bool" else a JSON..:? "type" JSON..!= ""

      -- What the command puts on standard output. A streaming command
      -- returns `()` and writes its data through a sink, so its `stream`
      -- object is the answer where it has one; otherwise the type lives
      -- inside the nested `return` object.
      parseReturnType o = do
        mstream <- o JSON..:? "stream"
        streamType <- case mstream of
          Nothing -> return ""
          Just st -> JSON.withObject "stream" (\r -> r JSON..:? "type" JSON..!= "") st
        if not (T.null streamType)
          then return streamType
          else do
            mret <- o JSON..:? "return"
            case mret of
              Nothing -> return ""
              Just ret -> JSON.withObject "return" (\r -> r JSON..:? "type" JSON..!= "") ret

-- | The fdb module records that decode, and the paths that cannot be read
-- (a record, or the fdb directory itself), with why. A missing fdb
-- directory holds no records.
readModuleManifests :: FilePath -> IO ([ModuleManifest], [(FilePath, String)])
readModuleManifests fdbDir = do
  exists <- doesDirectoryExist fdbDir
  listed <- if exists then try (listDirectory fdbDir) else return (Right [])
  case listed of
    Left (e :: SomeException) -> return ([], [(fdbDir, show e)])
    Right entries -> do
      results <- mapM readRecord (sort (filter (".module" `isSuffixOf`) entries))
      return ([m | Right m <- results], [b | Left b <- results])
  where
    readRecord f = do
      let path = fdbDir </> f
      r <- try (BL.readFile path) :: IO (Either SomeException BL.ByteString)
      return $ case r of
        Left e -> Left (path, show e)
        Right bs -> either (Left . (,) path) Right (JSON.eitherDecode bs)

-- | The installed programs, by name, each with its manifest or why it
-- cannot be read. A directory with no manifest holds no program.
readPrograms :: FilePath -> IO [(T.Text, Either String ProgramManifest)]
readPrograms exeDir = do
  exists <- doesDirectoryExist exeDir
  listed <- if exists then try (listDirectory exeDir) else return (Right [])
  case listed of
    Left (e :: SomeException) -> return [(T.pack exeDir, Left (show e))]
    Right names -> catMaybes <$> mapM readOne (sort names)
  where
    readOne name = do
      let dir = exeDir </> name
          manifestPath = installedManifestPath dir
      hasManifest <- doesFileExist manifestPath
      if not hasManifest
        then return Nothing
        else do
          r <- try (BL.readFile manifestPath) :: IO (Either SomeException BL.ByteString)
          return . Just . (,) (T.pack name) $ case r of
            Left e -> Left (manifestPath <> ": " <> show e)
            Right bs -> either (\e -> Left (manifestPath <> ": " <> e)) (\m -> Right m {pmName = T.pack name}) (JSON.eitherDecode bs)

-- | One row: module, kind, name, declaration, and the docstring whose first
-- line is the description.
data Row = Row
  { rowModule :: T.Text
  , rowKind :: T.Text
  , rowName :: T.Text
  , rowDecl :: T.Text
  , rowDoc :: [T.Text]
  , rowEntry :: Maybe Entry
  , rowExtra :: [(T.Text, JSON.Value)]
  }

type Program = (T.Text, Either String ProgramManifest)

-- | What one argument selects (LIST-20).
data Selection
  = Pages Bool [ModuleManifest] [Program]
  -- ^ modules and programs, and whether a glob chose them
  | Named T.Text (Maybe ([ModuleManifest], [Program])) T.Text
  -- ^ the argument, what its module part selects (Nothing: the modules
  -- that declare the name), and the name (LIST-24)

-- | A line of a page, an entry shown in detail, or the instances among the
-- entries a name selects, one line each (LIST-15).
data Out
  = OutLine T.Text Row
  | OutDetail Bool [Row] Row
  -- ^ whether to name the module that offers it, the fixities shown above
  -- it, and the entry
  | OutInstances [Row]

data Ctx = Ctx
  { cxModules :: [ModuleManifest]
  , cxPrograms :: [Program]
  , cxOk :: IORef Bool
  , cxIfaces :: IORef (Map.Map T.Text (Maybe Interface))
  , cxOwn :: IORef (Map.Map T.Text (Maybe Interface))
  }

cmdList :: ListCommand -> Config.Config -> IO Bool
cmdList args config = do
  Mod.checkPlaneLayout config
  (records, bad) <- readModuleManifests (Config.fdbDir config)
  forM_ bad $ \(f, e) ->
    hPutStrLn stderr $
      "error: cannot read " <> f <> " (" <> e <> ")"
        <> (if f == Config.fdbDir config then "" else "; reinstall the module it records")
  programs <- readPrograms (Config.exeDir config)
  okRef <- newIORef (null bad)
  ifaces <- newIORef Map.empty
  own <- newIORef Map.empty
  let cx = Ctx (sortOn mmName records) programs okRef ifaces own
  case map T.pack (listNames args) of
    _ | listRegistered args && (listAll args || not (null (listNames args))) ->
          complain cx "--registered adds to the inventory, which takes no names and no -a"
    [] | listAll args -> table cx (cxModules cx) (cxPrograms cx)
       | otherwise -> do
           registered <- if listRegistered args then Build.registeredPrograms else return (Right [])
           case registered of
             Left why -> complain cx why
             Right rs -> inventory cx rs
    names -> do
      sels <- catMaybes <$> mapM (select cx) names
      if listAll args
        then case [w | Named w _ _ <- sels] of
          (w : _) -> complain cx ("-a lists modules and programs, and '" <> T.unpack w <> "' names an entry")
          [] -> table cx (nubOn mmName (concat [ms | Pages _ ms _ <- sels])) (nubOn fst (concat [ps | Pages _ _ ps <- sels]))
        else views cx sels
  readIORef okRef
  where
    complain cx msg = hPutStrLn stderr ("error: " <> msg) >> writeIORef (cxOk cx) False

    nubOn f = go Set.empty
      where
        go _ [] = []
        go seen (x : xs)
          | Set.member (f x) seen = go seen xs
          | otherwise = x : go (Set.insert (f x) seen) xs

    -- LIST-2, LIST-24
    select cx w = case T.breakOn ":" w of
      (mp, rest)
        | not (T.null rest) ->
            let n = stripParens (T.drop 1 rest)
             in if T.null mp
                  then return (Just (Named w Nothing n))
                  else case pick mp of
                    ([], []) -> noMatch mp
                    sel -> return (Just (Named w (Just sel) n))
      _ -> case pick w of
        ([], [])
          | isGlob w -> noMatch w
          | otherwise -> return (Just (Named w Nothing (stripParens w)))
        (ms, ps) -> return (Just (Pages (isGlob w) ms ps))
      where
        pick p = ([m | m <- cxModules cx, matches p (mmName m)], [x | x@(n, _) <- cxPrograms cx, matches p n])
        matches p n = if isGlob p then globMatch (T.unpack p) (T.unpack n) else p == n
        noMatch p = do
          complain cx $ "no installed module or program " <> (if isGlob p then "matches '" else "is named '") <> T.unpack p <> "'"
          return Nothing

    stripParens t
      | Just inner <- T.stripPrefix "(" t >>= T.stripSuffix ")" = inner
      | otherwise = t

    -- the interface of a module, read once; a module that cannot be read
    -- is named once
    getIface cx m = do
      memo <- readIORef (cxIfaces cx)
      case Map.lookup (mmName m) memo of
        Just r -> return r
        Nothing -> do
          r <- interfaceOfModule m
          r' <- case r of
            Left e -> complain cx ("cannot read module " <> T.unpack (mmName m) <> ": " <> e) >> return Nothing
            Right i -> return (Just i)
          modifyIORef' (cxIfaces cx) (Map.insert (mmName m) r')
          return r'

    -- a module's entries without those it imports, read from their own
    -- small cache file; the full interface is read only when that file is
    -- missing or stale
    getOwn cx m = do
      memo <- readIORef (cxOwn cx)
      case Map.lookup (mmName m) memo of
        Just r -> return r
        Nothing -> do
          r <- ownOf cx m
          modifyIORef' (cxOwn cx) (Map.insert (mmName m) r)
          return r

    ownOf cx m = case Mod.parseModuleKey (mmName m) of
      Left _ -> fmap ownEntries <$> getIface cx m
      Right (mid, _) -> do
        compiler <- compilerStamp
        let ownPath = ownCacheDir </> Mod.moduleStem mid <> ".json"
        cached <- readCache ownPath compiler
        case cached of
          Just (_, i) -> return (Just (named (mmName m) i))
          Nothing -> do
            full <- readCache (cacheDir </> Mod.moduleStem mid <> ".json") compiler
            case full of
              Just (stamps, i) -> do
                writeCacheFile ownPath compiler stamps (ownEntries i)
                return (Just (named (mmName m) (ownEntries i)))
              Nothing -> fmap ownEntries <$> getIface cx m

    manifest cx (name, r) = case r of
      Left e -> complain cx ("cannot read the manifest of program " <> T.unpack name <> ": " <> e) >> return Nothing
      Right pm -> return (Just pm)

    -- LIST-26
    keep e = listReexports args || entryOrigin e /= "imported"

    desc = listDesc args

    descOf doc = case firstProse doc of
      d | desc && not (T.null d) -> " -- " <> d
      _ -> ""

    -- LIST-21
    inventory cx registered = do
      let items =
            sortOn (\(n, k, _) -> (n, k)) $
              [(mmName m, 0 :: Int, Left (Left m)) | m <- cxModules cx]
                <> [(n, 1, Left (Right p)) | p@(n, _) <- cxPrograms cx]
                <> [(n, 2, Right r) | r <- registered, let n = textField "name" r]
      if listJson args
        then do
          objs <- fmap catMaybes . forM items $ \(_, _, x) -> case x of
            Left (Left m) -> return (Just (withKind "module" (mmRecord m)))
            Left (Right p) -> fmap (withKind "program" . pmRecord) <$> manifest cx p
            Right r -> return (Just (withKind "registered" r))
          BL.putStr (JSON.encode objs) >> putStrLn ""
        else do
          rows <- forM items $ \(_, _, x) -> case x of
            Left (Left m) ->
              return $
                map word [mmName m, "module", mmVersion m, mmLibrary m, T.take 8 (mmHash m), mmReason m, maybe "" stamp (mmTime m)]
                  <> [dash (firstProse [mmSynopsis m]) | desc]
            Left (Right p@(n, _)) -> do
              pm <- manifest cx p
              return $
                map word [n, "program", "", "", "", "explicit", maybe "" stamp (pm >>= pmTime)]
                  <> [dash (maybe "" (firstProse . pmDesc) pm) | desc]
            Right r -> do
              -- LIST-28
              let source = textField "source" r
              present <- doesFileExist (T.unpack source)
              return $
                map word [textField "name" r, "registered", "", "", "", "explicit", ""]
                  <> [source <> (if present then "" else " (missing)")]
          mapM_ TIO.putStrLn (align rows)

    textField k (JSON.Object o) = case KM.lookup (JK.fromText k) o of
      Just (JSON.String t) -> t
      _ -> ""
    textField _ _ = ""

    withKind k (JSON.Object o) = JSON.Object (KM.insert "kind" (JSON.String k) o)
    withKind _ v = v

    dash t = if T.null t then "-" else t
    word = dash . T.map (\c -> if isSpace c then '_' else c) . T.strip
    stamp t = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (posixSecondsToUTCTime (fromInteger t)))

    -- LIST-1
    table cx ms ps = do
      mrows <- concat <$> mapM (moduleRows cx) (sortOn mmName ms)
      prows <- concat <$> mapM (programRows cx) (sortOn fst ps)
      let rows = mrows <> prows
      if listJson args
        then writeJson cx rows
        else mapM_ TIO.putStrLn (nubOrd (map rowLine rows))

    rowLine r =
      T.intercalate "\t" $
        map sanitize ([rowModule r, rowKind r, rowName r, rowDecl r] <> [firstProse (rowDoc r) | desc])

    moduleRows cx m = do
      r <- (if listReexports args then getIface else getOwn) cx m
      return (moduleRow m : [entryRowOf (mmName m) e | Just i <- [r], e <- ifaceEntries i, entryRow e, keep e])

    moduleRow m =
      Row
        { rowModule = mmName m
        , rowKind = "module"
        , rowName = mmName m
        , rowDecl = "module " <> mmName m <> (if T.null (mmVersion m) then "" else " " <> mmVersion m)
        , rowDoc = [mmSynopsis m]
        , rowEntry = Nothing
        , rowExtra = [("version", JSON.toJSON (mmVersion m)), ("synopsis", JSON.toJSON (mmSynopsis m))]
        }

    entryRowOf key e = Row key (entryKind e) (entryName e) (entryDecl e) (entryDoc e) (Just e) []

    programRows cx p@(name, _) = do
      r <- manifest cx p
      return $ case r of
        Nothing -> []
        Just pm -> Row name "program" name ("program " <> name) (pmDesc pm) Nothing [] : map (commandRow name) (helpOrder pm)

    commandRow name c = Row name "command" (invocationOf c) (commandDecl c) (pcDesc c) Nothing [("group", JSON.toJSON (pcGroup c))]

    commandDecl c = pcName c <> " :: " <> T.intercalate " -> " (pcArgTypes c <> [pcReturnType c])

    -- LIST-20: pages and details, in the order of the arguments
    views cx sels = do
      let prefixed = or [g | Pages g _ _ <- sels] || sum [length ms + length ps | Pages _ ms ps <- sels] > 1
      outs <- concat <$> mapM (selectionOuts cx prefixed) sels
      if listJson args
        then writeJson cx (concatMap outRows outs)
        else do
          impls <- if any isTermDetail outs then allImplementations cx else return []
          mapM_ (TIO.putStr . outText impls) (zip [0 :: Int ..] outs)

    outRows (OutLine _ r) = [r]
    outRows (OutDetail _ fs r) = fs <> [r]
    outRows (OutInstances rs) = rs

    isTermDetail (OutDetail _ _ r) = isTermLike r
    isTermDetail _ = False

    outText _ (_, OutLine l _) = l <> "\n"
    outText impls (k, OutDetail showMod fs r) = detailText impls k showMod fs r
    outText _ (k, OutInstances rs) =
      T.unlines $
        ["" | k > 0]
          <> map ("  " <>) (columns [[rowDecl r, maybe "" location (rowEntry r)] | r <- rs])

    selectionOuts cx prefixed sel = case sel of
      Pages _ ms ps -> (<>) <$> (concat <$> mapM (modulePage cx prefixed) ms) <*> (concat <$> mapM (programPage cx prefixed) ps)
      Named w Nothing n -> do
        rows <- fmap concat . forM (cxModules cx) $ \m -> do
          r <- getOwn cx m
          return
            [ entryRowOf (mmName m) e
            | Just i <- [r]
            , e <- ifaceEntries i
            , entryRow e
            , entryName e == n
            , entryOrigin e == "declared"
            , entryKind e `notElem` ["source", "native"]
            ]
        found cx True w (nubOn declKey rows)
      Named w (Just (ms, ps)) n -> do
        mrows <- fmap concat . forM ms $ \m -> do
          r <- getIface cx m
          return [entryRowOf (mmName m) e | Just i <- [r], e <- ifaceEntries i, entryRow e, entryName e == n]
        prows <- concat <$> mapM (programRows cx) ps
        found cx (isGlob (fst (T.breakOn ":" w))) w (mrows <> [r | r <- prows, rowKind r == "command", rowName r == n])

    declKey r = (rowKind r, rowName r, entryFile <$> rowEntry r, entryLine <$> rowEntry r)

    found cx _ w [] = complain cx ("no installed entry is named by '" <> T.unpack w <> "'") >> return []
    found _ showMod _ rows =
      let (insts, others) = partition ((== "instance") . rowKind) rows
          sameName a b = rowModule a == rowModule b && rowName a == rowName b
          attached f = rowKind f == "fixity" && any (\r -> isTermLike r && sameName f r) others
          fixitiesOf r = if isTermLike r then [f | f <- others, attached f, sameName f r] else []
       in return
            ( [OutDetail showMod (fixitiesOf r) r | r <- others, not (attached r)]
                <> [OutInstances insts | not (null insts)]
            )

    -- LIST-22
    modulePage cx prefixed m = do
      r <- getIface cx m
      let es = [e | Just i <- [r], e <- ifaceEntries i, entryRow e, keep e, isJust (entryPage e)]
          pre = if prefixed then mmName m <> ": " else ""
      return
        ( map (uncurry OutLine) . nubOn fst $
            [(pre <> sanitize p <> descOf (entryDoc e), entryRowOf (mmName m) e) | e <- es, Just p <- [entryPage e]]
        )

    -- LIST-23
    programPage cx prefixed p@(name, _) = do
      r <- manifest cx p
      let pre = if prefixed then name <> ": " else ""
      return [OutLine (pre <> sanitize (commandDecl c) <> descOf (pcDesc c)) (commandRow name c) | Just pm <- [r], c <- helpOrder pm]

    writeJson cx rows = do
      impls <- if any isTermLike rows then allImplementations cx else return []
      BL.putStr (JSON.encode (map (rowJson impls) rows))
      putStrLn ""

    isTermLike r = rowKind r `elem` ["term", "method"]

    -- every implementation an installed module's package gives, with the
    -- module that lists it
    allImplementations cx = do
      results <- forM (cxModules cx) $ \m -> do
        r <- getOwn cx m
        return [(mmName m, e) | Just i <- [r], e <- ifaceEntries i, entryKind e `elem` ["source", "definition"]]
      return (concat results)

    implementationsOf impls e = case entryTarget e of
      Nothing -> []
      Just t -> [x | x@(_, i) <- impls, entryTarget i == Just t]

    rowJson impls r =
      JSON.object $
        [ "module" .= rowModule r
        , "kind" .= rowKind r
        , "name" .= rowName r
        , "decl" .= rowDecl r
        , "desc" .= firstProse (rowDoc r)
        , "doc" .= rowDoc r
        ]
          <> [JK.fromText k .= v | (k, v) <- rowExtra r]
          <> maybe [] (entryJson impls) (rowEntry r)

    entryJson impls e =
      [ "declared_in" .= entryModule e
      , "file" .= entryFile e
      , "line" .= entryLine e
      , "code" .= entryCode e
      , "origin" .= entryOrigin e
      , "page" .= entryPage e
      ]
        <> catMaybes
          [ ("lang" .=) <$> entryLang e
          , ("path" .=) <$> entryPath e
          , ("foreign" .=) <$> entryForeign e
          ]
        <> [ "implementations" .= map implJson (implementationsOf impls e)
           | entryKind e `elem` ["term", "method"]
           ]

    implJson (key, i) =
      JSON.object
        [ "module" .= key
        , "lang" .= entryLang i
        , "decl" .= entryDecl i
        , "foreign" .= entryForeign i
        , "path" .= entryPath i
        , "file" .= entryFile i
        , "line" .= entryLine i
        , "code" .= entryCode i
        ]

    -- LIST-15
    detailText impls k showMod fs r =
      T.unlines . map T.stripEnd $
        ["" | k > 0]
          <> map rowDecl fs
          <> body
          <> concatMap (dedent . entryCode . snd) inlined
          <> ["  in " <> rowModule r | showMod]
          <> maybe [] atLine (rowEntry r)
          <> implementationLines rest
      where
        impls' = if isTermLike r then maybe [] (implementationsOf impls) (rowEntry r) else []
        (inlined, rest) = case (rowEntry r, impls') of
          (Just e, [x@(_, i)])
            | entryKind e == "term"
            , entryLang i == Just "morloc"
            , isNothing (instanceHeadOf i)
            , entryFile i == entryFile e ->
                ([x], [])
          _ -> ([], impls')
        body = case rowEntry r of
          Nothing -> map docLine (rowDoc r) <> [rowDecl r]
          Just e -> entryBody e

    docLine l = if T.null l then "--'" else "--' " <> l

    entryBody e
      | entryKind e == "fixity" = [entryDecl e]
      | entryKind e == "method" =
          (fst (T.breakOn ": " (entryDecl e)) <> " where") : map ("  " <>) (orDecl (entryCode e))
      | not (null (entryParts e)) && not ("data " `T.isPrefixOf` entryDecl e) =
          takeWhile isDocText (entryCode e)
            <> [fromMaybe (entryDecl e) (entryPage e)]
            <> map (\l -> T.stripEnd ("  " <> l)) (columns [[n, t, d] | (n, t, d) <- entryParts e])
      | otherwise = orDecl (entryCode e)
      where
        orDecl [] = [entryDecl e]
        orDecl ls = ls

    isDocText = T.isPrefixOf "--'" . T.stripStart

    atLine e = case entryFile e of
      Just _ -> ["  at " <> location e]
      Nothing -> []

    -- fields separated by two spaces, each column but the last padded,
    -- and a column empty on every line left out
    columns rows =
      let cols = filter (any (not . T.null)) (transpose rows)
          widths = map (maximum . map T.length) (init' cols)
          init' xs = if null xs then [] else init xs
          lines' = transpose cols
       in [T.stripEnd (T.intercalate "  " (zipWithSame (\w t -> T.justifyLeft w ' ' t) widths (init' r) <> lastOf r)) | r <- lines']
      where
        lastOf r = if null r then [] else [last r]

    dedent ls =
      let indents = [T.length (T.takeWhile (== ' ') l) | l <- ls, not (T.null (T.strip l))]
          n = if null indents then 0 else minimum indents
       in map (T.drop n) ls

    implementationLines [] = []
    implementationLines xs =
      "" : case [h | Just h <- map (instanceHeadOf . snd) xs] of
        [] -> concatMap (implLine "  ") xs
        _ ->
          concat
            [ ("  " <> h) : concatMap (implLine "    ") [x | x <- xs, instanceHeadOf (snd x) == Just h]
            | h <- nubOn id [h' | Just h' <- map (instanceHeadOf . snd) xs]
            ]
            <> concatMap (implLine "  ") [x | x <- xs, isNothing (instanceHeadOf (snd x))]
      where
        langOf i = fromMaybe "" (entryLang i)
        quoted i = maybe "" (\f -> "\"" <> f <> "\"") (entryForeign i)
        langW = maximum (map (T.length . langOf . snd) xs)
        foreignW = maximum (0 : [T.length (quoted i) | (_, i) <- xs, entryLang i /= Just "morloc"])
        implLine ind (_, i) = case entryLang i of
          Just "morloc" ->
            T.stripEnd (ind <> T.justifyLeft langW ' ' "morloc" <> "  " <> location i)
              : map (\l -> T.stripEnd (ind <> "  " <> l)) (dedent (entryCode i))
          _ ->
            [ T.stripEnd $
                ind <> T.justifyLeft langW ' ' (langOf i) <> "  " <> T.justifyLeft foreignW ' ' (quoted i)
                  <> maybe "" (\p -> "  " <> T.pack p) (entryPath i)
            ]

    instanceHeadOf i = case T.breakOn ": " (entryDecl i) of
      (h, rest) | "instance " `T.isPrefixOf` h && not (T.null rest) -> Just h
      _ -> Nothing

    location i = maybe "" (\f -> T.pack f <> maybe "" (\l -> ":" <> T.pack (show l)) (entryLine i)) (entryFile i)

    -- the interface of an installed module, from the cache when the
    -- module, every file it was read from, and the compiler are unchanged
    -- (LIST-17)
    interfaceOfModule :: ModuleManifest -> IO (Either String Interface)
    interfaceOfModule m = case Mod.parseModuleKey (mmName m) of
      Left e -> return (Left (T.unpack (render e)))
      Right (mid, _) -> do
        let dir = Mod.moduleInstallDir config mid
            cachePath = cacheDir </> Mod.moduleStem mid <> ".json"
        compiler <- compilerStamp
        cached <- readCache cachePath compiler
        case cached of
          Just (_, iface) -> return (Right (named (mmName m) iface))
          Nothing -> do
            t0 <- getCurrentTime
            either (Left . show) id <$> (try (fresh m mid dir cachePath t0 compiler) :: IO (Either SomeException (Either String Interface)))

    -- the interface parsed from the installed source; an IO failure reading
    -- it is caught by the caller
    fresh m mid dir cachePath t0 compiler = do
      mainFile <- findMainLocFile dir (T.unpack (Mod.midName mid))
      case mainFile of
        Nothing -> return (Left ("its installed directory " <> dir <> " holds no entry file; reinstall it"))
        Just f -> do
          buildConfig <- Config.loadBuildConfig config
          ((r, _), st) <- MM.runMorlocMonad Nothing 0 config buildConfig (moduleInterface f)
          case r of
            Left e -> return (Left (T.unpack (render (MM.makeMorlocError st e))))
            Right iface -> do
              _ <- evaluate (BL.length (JSON.encode iface))
              writeCache cachePath (ownCacheDir </> Mod.moduleStem mid <> ".json") (Config.fdbDir config) t0 compiler iface
              return (Right (named (mmName m) iface))

    cacheDir = takeDirectory (Config.fdbDir config) </> "list-cache"
    ownCacheDir = cacheDir </> "own"

    -- the module's own entries are declared in it under the name it is
    -- installed as, not the name it has while being read
    named key iface = iface {ifaceEntries = [e {entryModule = rename (entryModule e)} | e <- ifaceEntries iface]}
      where
        rename n = if n == ifaceRoot iface then key else n

-- | Whether a glob (@*@, @?@, @[...]@) matches the whole of a name.
globMatch :: String -> String -> Bool
globMatch [] s = null s
globMatch ('*' : p) s = any (globMatch p) (tails s)
globMatch ('?' : p) (_ : s) = globMatch p s
globMatch ('[' : p) (c : s) = case bracket p of
  Just (ok, rest) -> ok c && globMatch rest s
  Nothing -> c == '[' && globMatch p s
globMatch (x : p) (c : s) = x == c && globMatch p s
globMatch _ [] = False

-- | A bracket expression after its @[@: what it matches, and the rest of
-- the glob after its @]@.
bracket :: String -> Maybe (Char -> Bool, String)
bracket p0 = go [] body0
  where
    (negated, body0) = case p0 of
      ('!' : r) -> (True, r)
      ('^' : r) -> (True, r)
      _ -> (False, p0)
    go acc (']' : r) | not (null acc) = Just (\c -> negated /= any ($ c) acc, r)
    go acc (a : '-' : b : r) | b /= ']' = go ((\c -> a <= c && c <= b) : acc) r
    go acc (a : r) = go ((== a) : acc) r
    go _ [] = Nothing

isGlob :: T.Text -> Bool
isGlob = T.any (`elem` ("*?[" :: String))

-- | Rows of fields, each field but a row's last padded to its column's
-- widest. Rows may differ in length: a row ends where its fields do.
align :: [[T.Text]] -> [T.Text]
align rows = [T.intercalate " " (zipWithPrefix (\w t -> T.justifyLeft w ' ' t) widths (init r) <> [last r]) | r <- rows, not (null r)]
  where
    widths = map (maximum . map T.length) (transpose [init r | r <- rows, not (null r)])

compilerStamp :: IO T.Text
compilerStamp = do
  exe <- getExecutablePath
  t <- try (getModificationTime exe) :: IO (Either SomeException UTCTime)
  return $ T.pack versionStr <> " " <> either (const "") (T.pack . show) t

fileStamp :: FilePath -> IO (Maybe (FilePath, T.Text))
fileStamp p = do
  r <- try ((,) <$> getModificationTime p <*> getFileSize p) :: IO (Either SomeException (UTCTime, Integer))
  return $ either (const Nothing) (\(t, s) -> Just (p, T.pack (show t <> " " <> show s))) r

-- | A module's entries without the ones it imports (LIST-26), which are
-- most of an interface and are needed only for a page or table with -r.
ownEntries :: Interface -> Interface
ownEntries i = i {ifaceEntries = [e | e <- ifaceEntries i, entryOrigin e /= "imported"]}

-- | A cached interface and the file stamps it was kept with, if every
-- stamp still holds.
readCache :: FilePath -> T.Text -> IO (Maybe ([(FilePath, T.Text)], Interface))
readCache path compiler = do
  r <- try (BL.readFile path) :: IO (Either SomeException BL.ByteString)
  case either (const Nothing) (either (const Nothing) Just . JSON.eitherDecode) r of
    Just (CacheFile c stamps iface) | c == compiler -> do
      now <- mapM (fileStamp . fst) stamps
      return $ if map Just stamps == now && not (null stamps) then Just (stamps, iface) else Nothing
    _ -> return Nothing

-- | Keep an interface parsed from files read no earlier than @t0@, stamped
-- with those files and the record directory, whose entries decide how
-- imports resolve. A file changed since @t0@ may have changed under the
-- parse, so nothing is kept then.
-- Its own entries alone are kept at @ownPath@ with the same stamps.
writeCache :: FilePath -> FilePath -> FilePath -> UTCTime -> T.Text -> Interface -> IO ()
writeCache path ownPath fdb t0 compiler iface = do
  stamps <- mapM fileStamp (fdb : ifaceFiles iface)
  times <- mapM (\f -> try (getModificationTime f) :: IO (Either SomeException UTCTime)) (fdb : ifaceFiles iface)
  when (all isJust stamps && all (either (const False) (< t0)) times) $ do
    writeCacheFile path compiler (catMaybes stamps) iface
    writeCacheFile ownPath compiler (catMaybes stamps) (ownEntries iface)

writeCacheFile :: FilePath -> T.Text -> [(FilePath, T.Text)] -> Interface -> IO ()
writeCacheFile path compiler stamps iface = do
  r <- try $ do
    createDirectoryIfMissing True (takeDirectory path)
    (tmp, h) <- openTempFile (takeDirectory path) "list.tmp"
    BL.hPut h (JSON.encode (CacheFile compiler stamps iface))
    hClose h
    renameFile tmp path
  case r of
    Left (_ :: SomeException) -> return ()
    Right () -> return ()

data CacheFile = CacheFile T.Text [(FilePath, T.Text)] Interface

instance JSON.ToJSON CacheFile where
  toJSON (CacheFile c s i) = JSON.object ["compiler" .= c, "files" .= s, "interface" .= i]

instance JSON.FromJSON CacheFile where
  parseJSON = JSON.withObject "CacheFile" $ \o ->
    CacheFile <$> o JSON..: "compiler" <*> o JSON..: "files" <*> o JSON..: "interface"
