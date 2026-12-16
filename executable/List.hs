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
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as JK
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf, sort, sortOn)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, getCurrentTime)
import qualified Morloc.Config as Config
import Morloc.Data.Doc (render)
import Morloc.Listing (Entry (..), Interface (..), firstProse, moduleInterface, sanitize)
import Morloc.Module (findMainLocFile)
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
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
  }

data ProgramManifest = ProgramManifest
  { pmName :: T.Text
  , pmCommands :: [ProgramCommand]
  , pmGroups :: [T.Text]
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
      <$> o JSON..:? "version" JSON..!= ""
      <*> o JSON..:? "synopsis" JSON..!= ""
      <*> (o JSON..:? "morloc_dependencies" JSON..!= [] >>= mapM (JSON.withObject "MorlocDep" (JSON..: "name")))

instance JSON.FromJSON ProgramManifest where
  parseJSON = JSON.withObject "ProgramManifest" $ \o ->
    ProgramManifest
      <$> o JSON..:? "name" JSON..!= ""
      <*> o JSON..:? "commands" JSON..!= []
      <*> (o JSON..:? "groups" JSON..!= [] >>= mapM (JSON.withObject "group" (JSON..: "name")))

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

cmdList :: ListCommand -> Config.Config -> IO Bool
cmdList args config = do
  Mod.checkPlaneLayout config
  (records, bad) <- readModuleManifests (Config.fdbDir config)
  forM_ bad $ \(f, e) ->
    hPutStrLn stderr $
      "error: cannot read " <> f <> " (" <> e <> ")"
        <> (if f == Config.fdbDir config then "" else "; reinstall the module it records")
  programs <- readPrograms (Config.exeDir config)
  let modules = sortOn mmName records
  case listNames args of
    [] -> listing (null bad) modules programs
    [name] -> select modules programs name (\ms ps -> listing (null bad) ms ps)
    [name, term] -> select modules programs name (\ms ps -> detail (null bad) ms ps (stripParens (T.pack term)))
    _ -> do
      hPutStrLn stderr "error: morloc list takes at most a NAME and a TERM"
      return False
  where
    select records programs name k = do
      let n = T.pack name
          ms = [m | m <- records, mmName m == n]
          ps = [p | p@(pn, _) <- programs, pn == n]
          others = [mmName m | m <- records, not ("/" `T.isInfixOf` n), ("/" <> n) `T.isSuffixOf` mmName m]
      unless (null others) . hPutStrLn stderr $
        "note: other libraries also install a module named " <> name <> ": " <> T.unpack (T.intercalate ", " others)
      if null ms && null ps
        then do
          hPutStrLn stderr $ "error: no installed module or program is named '" <> name <> "'"
          return False
        else k ms ps

    stripParens t
      | Just inner <- T.stripPrefix "(" t >>= T.stripSuffix ")" = inner
      | otherwise = t

    verbose = listVerbose args > 0

    listing ok0 ms ps = do
      (mrows, mok) <- moduleRows ms
      (prows, pok) <- programRows ps
      let rows = mrows <> prows
      if listJson args
        then do
          (impls, iok) <- if any isTermLike rows then allImplementations (map mmName ms) else return ([], True)
          BL.putStr (JSON.encode (map (rowJson impls) rows))
          putStrLn ""
          return (ok0 && mok && pok && iok)
        else do
          mapM_ TIO.putStrLn (nubOrd (map rowLine rows))
          return (ok0 && mok && pok)

    isTermLike r = rowKind r `elem` ["term", "method"]

    rowLine r =
      T.intercalate "\t" $
        map sanitize ([rowModule r, rowKind r, rowName r, rowDecl r] <> [firstProse (rowDoc r) | verbose])

    moduleRows ms = do
      results <- forM ms $ \m -> do
        r <- interfaceOfModule m
        case r of
          Left e -> do
            hPutStrLn stderr $ "error: cannot list module " <> T.unpack (mmName m) <> ": " <> e
            return ([moduleRow m Nothing], False)
          Right iface -> return (moduleRow m (Just iface) : entryRows (mmName m) iface, True)
      return (concatMap fst results, all snd results)

    moduleRow m iface =
      Row
        { rowModule = mmName m
        , rowKind = "module"
        , rowName = mmName m
        , rowDecl = "module " <> mmName m <> (if T.null (mmVersion m) then "" else " " <> mmVersion m)
        , rowDoc = case maybe [] ifaceDoc iface of
            [] -> [mmSynopsis m]
            d -> d
        , rowEntry = Nothing
        , rowExtra = [("version", JSON.toJSON (mmVersion m)), ("synopsis", JSON.toJSON (mmSynopsis m))]
        }

    entryRows key iface =
      [ Row key (entryKind e) (entryName e) (entryDecl e) (entryDoc e) (Just e) []
      | e <- ifaceEntries iface
      , entryRow e
      ]

    programRows ps = do
      results <- forM ps $ \(name, r) -> case r of
        Left e -> do
          hPutStrLn stderr $ "error: cannot read the manifest of program " <> T.unpack name <> ": " <> e
          return ([], False)
        Right pm ->
          return
            ( Row name "program" name ("program " <> name) [] Nothing []
                : [ Row name "command" (invocationOf c) (commandDecl c) (pcDesc c) Nothing [("group", JSON.toJSON (pcGroup c))]
                  | c <- helpOrder pm
                  ]
            , True
            )
      return (concatMap fst results, all snd results)

    commandDecl c = pcName c <> " :: " <> T.intercalate " -> " (pcArgTypes c <> [pcReturnType c])

    -- every implementation an installed module's package gives, with the
    -- module that lists it, and whether every module could be read; a
    -- module in `reported` has had its error written already
    allImplementations reported = do
      (records, _) <- readModuleManifests (Config.fdbDir config)
      results <- forM (sortOn mmName records) $ \m -> do
        r <- interfaceOfModule m
        case r of
          Right iface -> return ([(mmName m, e) | e <- ifaceEntries iface, entryKind e `elem` ["source", "definition"]], True)
          Left err -> do
            unless (mmName m `elem` reported) $
              hPutStrLn stderr $ "error: cannot read module " <> T.unpack (mmName m) <> ", so its implementations are not shown: " <> err
            return ([], False)
      return (concatMap fst results, all snd results)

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

    detail ok0 ms ps term = do
      (mrows, mok) <- moduleRows ms
      (prows, pok) <- programRows ps
      let found = [r | r <- mrows <> prows, rowName r == term, rowKind r /= "module"]
      if null found
        then do
          hPutStrLn stderr $
            "error: " <> T.unpack (T.intercalate " or " (map mmName ms <> map fst ps)) <> " has no entry named '" <> T.unpack term <> "'"
          return False
        else do
          (impls, iok) <- if any isTermLike found then allImplementations (map mmName ms) else return ([], True)
          if listJson args
            then BL.putStr (JSON.encode (map (rowJson impls) found)) >> putStrLn ""
            else mapM_ (TIO.putStr . detailText impls) (zip [0 :: Int ..] found)
          return (ok0 && mok && pok && iok)

    detailText impls (k, r) =
      T.unlines $
        ["" | k > 0]
          <> [rowDecl r]
          <> field "kind" (rowKind r)
          <> field "module" (rowModule r)
          <> maybe [] declaredAt (rowEntry r)
          <> (case rowEntry r of
                Just e | not (null (entryCode e)) -> block (entryCode e)
                _ -> block (rowDoc r))
          <> maybe [] (implementationLines impls) (rowEntry r)

    field k v = ["  " <> T.justifyLeft 10 ' ' k <> v]

    declaredAt e =
      field "declared" (entryModule e <> maybe "" (\f -> "  " <> T.pack f <> maybe "" (\l -> ":" <> T.pack (show l)) (entryLine e)) (entryFile e))
        <> maybe [] (field "lang") (entryLang e)
        <> maybe [] (field "foreign") (entryForeign e)
        <> maybe [] (field "path" . T.pack) (entryPath e)

    block [] = []
    block ls = "" : map ("  " <>) ls

    implementationLines impls e = case implementationsOf impls e of
      [] -> []
      xs -> ["", "  implementations"] <> concatMap implLine xs

    implLine (key, i) = case entryLang i of
      Just "morloc" ->
        ("    " <> key <> "  morloc  " <> location i <> instancePart i) : map ("      " <>) (entryCode i)
      lang ->
        [ "    " <> key <> "  " <> fromMaybe "" lang <> "  " <> instancePart i
            <> maybe "" (\f -> "\"" <> f <> "\"") (entryForeign i)
            <> maybe "" (\p -> "  " <> T.pack p) (entryPath i)
        ]

    instancePart i = case T.breakOn ": " (entryDecl i) of
      (h, rest) | "instance " `T.isPrefixOf` h && not (T.null rest) -> h <> "  "
      _ -> ""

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
          Just iface -> return (Right (named (mmName m) iface))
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
              writeCache cachePath (Config.fdbDir config) t0 compiler iface
              return (Right (named (mmName m) iface))

    cacheDir = takeDirectory (Config.fdbDir config) </> "list-cache"

    -- the module's own entries are declared in it under the name it is
    -- installed as, not the name it has while being read
    named key iface = iface {ifaceEntries = [e {entryModule = rename (entryModule e)} | e <- ifaceEntries iface]}
      where
        rename n = if n == ifaceRoot iface then key else n

compilerStamp :: IO T.Text
compilerStamp = do
  exe <- getExecutablePath
  t <- try (getModificationTime exe) :: IO (Either SomeException UTCTime)
  return $ T.pack versionStr <> " " <> either (const "") (T.pack . show) t

fileStamp :: FilePath -> IO (Maybe (FilePath, T.Text))
fileStamp p = do
  r <- try ((,) <$> getModificationTime p <*> getFileSize p) :: IO (Either SomeException (UTCTime, Integer))
  return $ either (const Nothing) (\(t, s) -> Just (p, T.pack (show t <> " " <> show s))) r

readCache :: FilePath -> T.Text -> IO (Maybe Interface)
readCache path compiler = do
  r <- try (BL.readFile path) :: IO (Either SomeException BL.ByteString)
  case either (const Nothing) (either (const Nothing) Just . JSON.eitherDecode) r of
    Just (CacheFile c stamps iface) | c == compiler -> do
      now <- mapM (fileStamp . fst) stamps
      return $ if map Just stamps == now && not (null stamps) then Just iface else Nothing
    _ -> return Nothing

-- | Keep an interface parsed from files read no earlier than @t0@, stamped
-- with those files and the record directory, whose entries decide how
-- imports resolve. A file changed since @t0@ may have changed under the
-- parse, so nothing is kept then.
writeCache :: FilePath -> FilePath -> UTCTime -> T.Text -> Interface -> IO ()
writeCache path fdb t0 compiler iface = do
  stamps <- mapM fileStamp (fdb : ifaceFiles iface)
  times <- mapM (\f -> try (getModificationTime f) :: IO (Either SomeException UTCTime)) (fdb : ifaceFiles iface)
  when (all isJust stamps && all (either (const False) (< t0)) times) $ do
    r <- try $ do
      createDirectoryIfMissing True (takeDirectory path)
      (tmp, h) <- openTempFile (takeDirectory path) "list.tmp"
      BL.hPut h (JSON.encode (CacheFile compiler (catMaybes stamps) iface))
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
