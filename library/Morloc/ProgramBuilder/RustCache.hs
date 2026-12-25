{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.RustCache
Description : Which cargo cache a Rust build uses, and what may enter a shared one
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

ART-9. Programs share the compiled crates of the runtime and of library
modules. A crate another project will link must not depend on this one, and
cargo cannot tell: it goes by names and file times. So a build that a project
can steer uses a cache of the project's own, and a shared build runs in a
fixed directory and environment and is checked afterwards.
-}
module Morloc.ProgramBuilder.RustCache
  ( Place (..)
  , sharedPlace
  , recordSettings
  , archiveTools
  , privateReason
  , auditShared
  , ownReports
  , sharedTarget
  , sharedLock
  , hasRecord
  , openPrivate

    -- * Exposed for testing
  , Passed (..)
  , classify
  , foreignPaths
  , Bounds (..)
  , trusted
  , recordLines
  , reportedBy
  , Report (..)
  , parseDirectives
  , parseDepInfo
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_, unless)
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.List (intercalate, isPrefixOf, nub, sort)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Morloc.Build.CargoOutput (Unit (..))
import Morloc.ProgramBuilder.Atomic (LockMode (..), withPolledFlock)
import Morloc.Data.PoolHash (hashText)
import qualified System.Directory as SD
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO (IOMode (ReadMode), hPutStrLn, stderr, withBinaryFile)
import System.Process (proc, readCreateProcessWithExitCode)

-- | Where cargo runs: the directory and the whole environment.
data Place = Place
  { placeDir :: FilePath
  , placeEnv :: [(String, String)]
  , placeWithheld :: Set.Set String
  -- ^ variables the caller has set that cargo is not given
  }
  deriving (Show, Eq)

-- | How a shared build treats a variable of the caller's.
data Passed
  = -- | given to cargo; it does not change what is compiled
    PassedOn
  | -- | given to cargo, and has the value it had when init ran
    Compared
  | -- | not given to cargo
    Withheld
  deriving (Show, Eq)

classify :: String -> Passed
classify v
  | v == "CARGO_TARGET_DIR" = Withheld
  | v `elem` steering || any (`isPrefixOf` v) steeringPrefixes = Compared
  | v `elem` harmless || any (`isPrefixOf` v) harmlessPrefixes = PassedOn
  | otherwise = Withheld
  where
    harmless =
      [ "PATH", "HOME", "USER", "LOGNAME", "LANG", "TERM", "COLORTERM", "NO_COLOR", "TMPDIR", "TMP", "TEMP", "TZ"
      , "CARGO_HOME", "CARGO_BUILD_JOBS", "RUST_BACKTRACE", "RUST_MIN_STACK"
      , "http_proxy", "https_proxy", "no_proxy", "all_proxy", "HTTP_PROXY", "HTTPS_PROXY", "NO_PROXY", "ALL_PROXY"
      , "NIX_SSL_CERT_FILE", "MORLOC_HOME", "RUSTC_BOOTSTRAP"
      -- without it, bash may take itself for a remote login and read .bashrc
      , "SHLVL"
      ]
    harmlessPrefixes = ["LC_", "XDG_", "SSL_CERT_", "SSH_", "GIT_", "CARGO_NET_", "CARGO_HTTP_", "CARGO_TERM_", "CARGO_REGISTR", "RUSTUP_"]
    steering =
      [ "CC", "CXX", "AR", "LD", "NM", "RANLIB", "STRIP", "CFLAGS", "CXXFLAGS", "CPPFLAGS", "LDFLAGS", "ARFLAGS"
      , "CPATH", "C_INCLUDE_PATH", "CPLUS_INCLUDE_PATH", "OBJC_INCLUDE_PATH", "LIBRARY_PATH", "LD_LIBRARY_PATH"
      , "LD_RUN_PATH", "LD_PRELOAD", "COMPILER_PATH", "GCC_EXEC_PREFIX", "SDKROOT", "DEVELOPER_DIR", "CONDA_PREFIX"
      , "RUSTC", "RUSTC_WRAPPER", "RUSTC_WORKSPACE_WRAPPER", "RUSTC_LINKER", "RUSTFLAGS", "CARGO_INCREMENTAL"
      , "CARGO_BUILD_RUSTC", "CARGO_BUILD_RUSTFLAGS", "CARGO_BUILD_TARGET", "CARGO_BUILD_RUSTC_WRAPPER"
      , "CARGO_BUILD_RUSTC_WORKSPACE_WRAPPER", "CARGO_BUILD_INCREMENTAL"
      ]
    steeringPrefixes =
      [ "CARGO_PROFILE_", "CARGO_TARGET_", "CARGO_UNSTABLE_", "CARGO_ENCODED_", "CARGO_RESOLVER_", "CARGO_SOURCE_"
      , "CC_", "CXX_", "AR_", "ARFLAGS_", "CFLAGS_", "CXXFLAGS_", "HOST_", "TARGET_", "CMAKE_"
      , "PKG_CONFIG", "CONDA_BUILD", "CONDA_TOOLCHAIN", "DYLD_", "MACOSX_", "NIX_CFLAGS", "NIX_LDFLAGS", "NIX_CC", "NIX_BINTOOLS"
      ]

-- | Variables cargo sets for rustc, whatever the caller's are.
setForRustc :: String -> Bool
setForRustc v =
  v `elem` ["OUT_DIR", "CARGO", "CARGO_CRATE_NAME", "CARGO_PRIMARY_PACKAGE"]
    || any (`isPrefixOf` v) ["CARGO_PKG_", "CARGO_MANIFEST_", "CARGO_BIN_"]

-- | Variables cargo sets for a build script, whatever the caller's are.
setForScripts :: String -> Bool
setForScripts v =
  v `elem` ["OUT_DIR", "HOST", "TARGET", "NUM_JOBS", "OPT_LEVEL", "PROFILE", "DEBUG", "CARGO", "RUSTDOC"]
    || any (`isPrefixOf` v) ["DEP_", "CARGO_CFG_", "CARGO_FEATURE_", "CARGO_PKG_", "CARGO_MANIFEST_"]

-- | The paths in a text that lie outside the given directories. A path
-- begins a word or follows an option's letters (@-I/x@, @--sysroot=/x@).
-- The locations in URLs are not paths.
foreignPaths :: Bounds -> String -> [FilePath]
foreignPaths bounds text =
  filter (not . inside) . mapMaybe (path . dropWhile (`elem` ("([{" :: String)))
    . concatMap (wordsBy (`elem` (":;," :: String)))
    . filter (not . isUrl)
    . wordsBy (\c -> isSpace c || c `elem` ("=\"'" :: String))
    $ foldr hide text (filter (any separates) roots)
  where
    roots = environment bounds
    plain = fromMaybe "/" (listToMaybe [r | r <- roots, not (any separates r)])
    separates c = isSpace c || c `elem` (":;,=\"'" :: String)
    -- A directory whose name would be split is found before the text is.
    hide root = T.unpack . T.replace (T.pack (dropTrailingPathSeparator root)) (T.pack plain) . T.pack
    isUrl w = "://" `T.isInfixOf` T.pack w && not ("file://" `T.isInfixOf` T.pack w)
    path w@('/' : _) = Just (collapse w)
    path ('-' : w) | (flag, p@('/' : _)) <- break (== '/') w =
      Just $ case takeWhile (== '.') (reverse flag) of
        "" -> collapse p
        dots -> dots <> p
    path w | "../" `isPrefixOf` w || "./" `isPrefixOf` w = Just w
    path _ = Nothing
    inside p = isAbsolute p && (p == "/" || trusted bounds p)

-- | The directories whose contents are the environment's, and those that are
-- a project's, which may lie within each other.
data Bounds = Bounds
  { environment :: [FilePath]
  , projects :: [FilePath]
  }
  deriving (Show, Eq)

-- | Whether a path is the environment's: the innermost directory of either
-- kind that holds it decides.
trusted :: Bounds -> FilePath -> Bool
trusted bounds p = innermost (environment bounds) > innermost (projects bounds)
  where
    innermost dirs = maximum (0 : [length (dropTrailingPathSeparator d) | d <- dirs, d `contains` p])

contains :: FilePath -> FilePath -> Bool
contains dir p = p == dir' || (dir' <> "/") `isPrefixOf` p
  where
    dir' = dropTrailingPathSeparator dir

-- | A path with its @.@ and @..@ steps taken, as text.
collapse :: FilePath -> FilePath
collapse p = (if isAbsolute p then "/" else "") <> intercalate "/" (reverse (foldl step [] (wordsBy (== '/') p)))
  where
    step done "." = done
    step (d : done) ".." | d /= ".." = done
    step [] ".." | isAbsolute p = []
    step done s = s : done

wordsBy :: (Char -> Bool) -> String -> [String]
wordsBy sep s = case dropWhile sep s of
  "" -> []
  s' -> let (w, rest) = break sep s' in w : wordsBy sep rest

-- | What a unit read besides its own package, as cargo and rustc report it.
data Report = Report
  { reportVars :: [String]
  , reportPaths :: [FilePath]
  -- ^ relative ones are to the package
  , reportOther :: [String]
  -- ^ text that may name more paths
  }
  deriving (Show, Eq)

instance Semigroup Report where
  Report a b c <> Report x y z = Report (a <> x) (b <> y) (c <> z)

instance Monoid Report where
  mempty = Report [] [] []

-- | The report in what a build script printed.
parseDirectives :: T.Text -> Report
parseDirectives = foldMap directive . T.lines
  where
    directive l = case T.stripPrefix "cargo::" l of
      Just d -> known d
      Nothing -> maybe mempty known (T.stripPrefix "cargo:" l)
    known d =
      let (key, v) = T.drop 1 <$> T.breakOn "=" d
          value = T.unpack v
       in case key of
            "rerun-if-env-changed" -> Report [value | not (setForScripts value)] [] []
            "warning" -> mempty
            "error" -> mempty
            "rerun-if-changed" -> Report [] [value] []
            "rustc-link-search" -> Report [] [T.unpack (snd (kind v))] []
            _ -> Report [] [] [value]
    kind v = case T.breakOn "=" v of
      (k, rest) | not (T.null rest), k `elem` ["dependency", "crate", "native", "framework", "all"] -> (k, T.drop 1 rest)
      _ -> ("", v)

-- | The report in the dependency file rustc writes for a crate.
parseDepInfo :: T.Text -> Report
parseDepInfo text =
  Report
    [v | l <- T.lines text, Just d <- [T.stripPrefix "# env-dep:" l], let v = T.unpack (T.takeWhile (/= '=') d), not (setForRustc v)]
    [T.unpack (unescape f) | l <- T.lines text, Just f <- [T.stripSuffix ":" l], not ("#" `T.isPrefixOf` l)]
    []
  where
    unescape = T.replace "\\ " " "

-- | What a unit read, from the files cargo keeps beside its outputs, or
-- 'Nothing' if they are not where they are looked for.
reportedBy :: Unit -> IO (Maybe Report)
reportedBy u = case unitOutDir u of
  Just out -> do
    found <- filterM SD.doesFileExist [takeDirectory out </> "run" </> "stdout", takeDirectory out </> "output"]
    fmap parseDirectives <$> mapM readText (listToMaybe found)
  Nothing -> do
    found <- fmap concat . forM (unique (map takeDirectory (unitFiles u))) $ \dir -> do
      names <- either (const [] :: IOException -> [FilePath]) id <$> try (SD.listDirectory dir)
      return [dir </> n | n <- names, takeExtension n == ".d", any (`describes` dropExtension n) (stems dir)]
    if null found then return Nothing else Just . foldMap parseDepInfo <$> mapM readText found
  where
    unique = Set.toList . Set.fromList
    -- The names rustc may have been given for this unit's crate.
    stems dir = unique (concat [stem f | f <- unitFiles u, takeDirectory f == dir])
    stem f = let b = takeWhile (/= '.') (takeFileName f) in [b] <> [drop 3 b | "lib" `isPrefixOf` b]
    -- A build script's program is named for the script, without the hash that
    -- rustc's name for it has.
    describes s d = d == s || takeWhile (/= '-') d == map (\c -> if c == '-' then '_' else c) s
    readText f = TE.decodeUtf8With TE.lenientDecode <$> BS.readFile f

-- | Why a shared build may not be used, from what its crates read: the first
-- list are the units of crates that later builds may take from the cache,
-- each with its package's directory; the second the program's own crate,
-- whose files are its own to choose.
auditShared :: Bounds -> Place -> [(T.Text, Maybe FilePath, Unit)] -> Maybe [Report] -> IO (Maybe String)
auditShared bounds place units own = do
  found <- forM units $ \(name, dir, u) -> do
    r <- reportedBy u
    return $ case r of
      Nothing -> Just ("cargo's record of what the crate " <> T.unpack name <> " read was not found")
      Just report -> listToMaybe $
        [ "the crate " <> T.unpack name <> " reads " <> v <> ", which is set"
        | v <- reportVars report, v `Set.member` placeWithheld place ]
        <> [ "the crate " <> T.unpack name <> " reads " <> p
           | p <- foreignOf dir report ]
  let ownVars = ["what the program's own code read was not found" | null own]
        <> [v <> " is set, and the program's Rust code reads it" | rs <- maybe [] pure own, r <- rs, v <- reportVars r, v `Set.member` placeWithheld place]
  return (listToMaybe (catMaybes found <> ownVars))
  where
    foreignOf dir report =
      [ q
      | p <- reportPaths report
      , let q = collapse (maybe p (</> p) dir)
      , isAbsolute q && not (trusted bounds q) || ".." `isPrefixOf` q
      ] <> [p | t <- reportOther report, p <- foreignPaths bounds t, isAbsolute p]

-- | What rustc says the program's own crate read, if that is found.
ownReports :: FilePath -> String -> IO (Maybe [Report])
ownReports release own = do
  hashed <- entries (release </> "build" </> own)
  files <- concat <$> mapM entries ((release </> "deps") : [d </> "out" | d <- hashed])
  let infos = [f | f <- files, own `isPrefixOf` takeFileName f, takeExtension f == ".d"]
  reports <- mapM (fmap (parseDepInfo . TE.decodeUtf8With TE.lenientDecode) . BS.readFile) infos
  return (if null reports then Nothing else Just reports)
  where
    entries d = either (const [] :: IOException -> [FilePath]) (map (d </>)) <$> try (SD.listDirectory d)

-- | The directories whose contents are the environment's, not a project's.
boundsOf :: FilePath -> FilePath -> [(String, String)] -> FilePath -> [FilePath] -> IO Bounds
boundsOf home state vars sysroot own = do
  user <- SD.getHomeDirectory
  let var v = lookup v vars
      dirs =
        [home, state </> "cache", fromMaybe (user </> ".cargo") (var "CARGO_HOME"), fromMaybe (user </> ".rustup") (var "RUSTUP_HOME")]
          <> [p | Just p <- [var "CONDA_PREFIX"], isAbsolute p]
          <> [sysroot | not (null sysroot)]
          <> ["/usr", "/run/current-system", "/lib", "/lib32", "/lib64", "/bin", "/sbin", "/etc", "/dev", "/nix", "/System", "/Library", "/opt/homebrew", "/Applications/Xcode.app"]
  real <- mapM SD.canonicalizePath dirs
  realOwn <- mapM SD.canonicalizePath own
  return (Bounds (nub (dirs <> real)) (nub (own <> realOwn)))

-- | The part of the record that is not a variable.
data Tools = Tools
  { toolRustc :: String
  , toolSysroot :: FilePath
  , toolPrograms :: [(String, FilePath, String)]
  -- ^ the C compilers and the archiver: name, path and version
  , toolConfig :: String
  -- ^ the configuration in cargo's home, which every build reads
  }

findTools :: [(String, String)] -> IO Tools
findTools vars = do
  version <- ask "rustc" ["-vV"]
  sysroot <- ask "rustc" ["--print", "sysroot"]
  programs <- forM [("CC", "cc"), ("CXX", "c++"), ("AR", "ar")] $ \(v, d) -> do
    let tool = fromMaybe d (listToMaybe . words =<< lookup v vars)
    path <- maybe (return tool) SD.canonicalizePath =<< SD.findExecutable tool
    told <- ask tool ["--version"]
    return (v, path, takeWhile (/= '\n') told)
  user <- SD.getHomeDirectory
  let cargoHome = fromMaybe (user </> ".cargo") (lookup "CARGO_HOME" vars)
  configs <- filterM SD.doesFileExist [cargoHome </> "config.toml", cargoHome </> "config"]
  config <- mapM (fmap (T.unpack . TE.decodeUtf8With TE.lenientDecode) . BS.readFile) configs
  return (Tools version (takeWhile (/= '\n') sysroot) programs (concat config))
  where
    ask tool args = do
      r' <- try (readCreateProcessWithExitCode (proc tool args) "") :: IO (Either IOException (ExitCode, String, String))
      return $ case r' of
        Right (ExitSuccess, out, _) -> out
        _ -> ""

-- | The lines of a record of settings. The values may hold credentials and
-- are only compared, so it has their hashes.
recordLines :: [(String, String)] -> [String]
recordLines now = [show (k, T.unpack (hashText (T.pack v))) | (k, v) <- now]

-- | The settings that must be as they were when init ran.
settings :: [(String, String)] -> Tools -> [(String, String)]
settings vars tools =
  sort [(k, v) | (k, v) <- vars, classify k == Compared]
    <> concat [[("the program " <> k, p), ("the version of " <> k, v)] | (k, p, v) <- toolPrograms tools]
    <> [("the Rust compiler", toolRustc tools), ("cargo's configuration", toolConfig tools)]

-- | The directory of the shared caches. Each kind of crate has its own
-- below it: they compile the same crates with other features.
sharedTarget :: FilePath -> FilePath
sharedTarget state = state </> "cache" </> "rust-base"

recordFile :: FilePath -> FilePath
recordFile state = sharedTarget state </> "settings"

-- | Held by init while it builds, and shared by the builds that use the
-- caches it fills.
sharedLock :: FilePath -> FilePath
sharedLock state = sharedTarget state </> ".lock"

hasRecord :: FilePath -> IO Bool
hasRecord = SD.doesFileExist . recordFile

-- | Names the shared caches' contents: two that were made apart, or emptied
-- in between, have different ones.
identityFile :: FilePath -> FilePath
identityFile state = sharedTarget state </> "id"

-- | Record what init builds with, and return the place it builds in. The
-- caller holds 'sharedLock'. Crates compiled under other settings are
-- removed first, since cargo knows only some of these settings.
recordSettings :: FilePath -> FilePath -> IO Place
recordSettings home state = do
  vars <- callerVars
  tools <- findTools vars
  toolchain <- rustupChoice vars
  let shared = sharedTarget state
      record = recordFile state
      now = unlines (recordLines (settings vars tools))
  SD.createDirectoryIfMissing True shared
  before <- readIfThere record
  unless (before == Just now) $ do
    SD.removePathForcibly record
    kinds <- filterM SD.doesDirectoryExist . map (shared </>) =<< SD.listDirectory shared
    profiles <- concat <$> mapM directories kinds
    deeper <- concat <$> mapM directories profiles
    -- Cargo holds these for as long as it runs, also when a build it was
    -- started by was killed.
    locks <- filterM SD.doesFileExist [d </> l | d <- profiles <> deeper, l <- [".cargo-lock", ".cargo-build-lock", ".cargo-artifact-lock"]]
    foldr holding (mapM_ SD.removePathForcibly kinds) locks
    random <- withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 16)
    writeFile (identityFile state) (show (BS.unpack random))
    writeFile (record <> ".tmp") now
    SD.renameFile (record <> ".tmp") record
  return (placeOf Nothing toolchain vars)
  where
    directories d = filterM SD.doesDirectoryExist . map (d </>) =<< SD.listDirectory d
    holding f act = withPolledFlock Exclusive (hPutStrLn stderr ("Waiting for a running cargo to finish; it holds " <> f)) f (const act)

readIfThere :: FilePath -> IO (Maybe String)
readIfThere f = either (const Nothing :: IOException -> Maybe String) Just <$> try (readFile f >>= \t -> length t `seq` return t)

-- | The caller's variables, with those init derives and tools' paths
-- absolute, so that init and a build see the same ones.
callerVars :: IO [(String, String)]
callerVars = do
  vars <- getEnvironment
  derived <- archiveTools vars
  absoluteTools (derived <> [kv | kv@(k, _) <- vars, k `notElem` map fst derived])

-- | The archiver and stripper the C compiler names, for the variables that do
-- not name one. Conda ships these tools only under a prefixed name.
archiveTools :: [(String, String)] -> IO [(String, String)]
archiveTools vars = fmap concat . forM [("AR", "ar"), ("STRIP", "strip")] $ \(var, tool) ->
  if maybe False (not . null) (lookup var vars)
    then return []
    else do
      told <- try (readCreateProcessWithExitCode (proc (fromMaybe "gcc" (lookup "CC" vars)) ["-print-prog-name=" <> tool]) "") :: IO (Either IOException (ExitCode, String, String))
      -- a compiler that does not know the tool answers with its bare name
      return [(var, path) | Right (ExitSuccess, out, _) <- [told], path <- take 1 (lines out), '/' `elem` path]

-- | A relative path to a tool names it from the caller's directory.
absoluteTools :: [(String, String)] -> IO [(String, String)]
absoluteTools vars = forM vars $ \(name, value) -> (,) name <$> case name of
  "PATH" -> intercalate ":" <$> mapM SD.makeAbsolute (splitSearchPath value)
  _ | name `elem` ["CARGO_HOME", "RUSTUP_HOME"] -> SD.makeAbsolute value
    | classify name == Compared, '/' `elem` value, not (isAbsolute value) -> do
        there <- SD.doesPathExist value
        if there then SD.makeAbsolute value else return value
  _ -> return value

-- | The caller's search path without the directories that are not the
-- environment's, except those of tools that a build needs or the settings
-- name.
searchPath :: Bounds -> [(String, String)] -> String -> IO String
searchPath bounds vars config = do
  let named = concatMap (wordsBy (\c -> isSpace c || c `elem` ("=\"',[]" :: String))) (config : [v | (k, v) <- vars, classify k == Compared])
      tools = ["cargo", "rustc", "sh", "bash", "make", "cc", "gcc", "c++", "g++", "ar", "ld", "strip", "ranlib"] <> named <> map ("ld." <>) named
  needed <- map takeDirectory . catMaybes <$> mapM SD.findExecutable (Set.toList (Set.fromList tools))
  return (intercalate ":" [d | d <- maybe [] splitSearchPath (lookup "PATH" vars), trusted bounds d || d `elem` needed])

-- | The place of a build that is given these variables, with another search
-- path if one is named.
placeOf :: Maybe String -> [(String, String)] -> [(String, String)] -> Place
placeOf search toolchain vars =
  Place "/" (toolchain <> [(k, if k == "PATH" then fromMaybe v search else v) | (k, v) <- vars, classify k /= Withheld]) $
    Set.fromList ([k | (k, _) <- vars, classify k == Withheld] <> ["PATH" | Just p <- [search], Just p /= lookup "PATH" vars])

-- | What rustup chooses in the calling directory, unless a variable says.
rustupChoice :: [(String, String)] -> IO [(String, String)]
rustupChoice vars = do
  rustup <- SD.findExecutable "rustup"
  case (rustup, lookup "RUSTUP_TOOLCHAIN" vars) of
    (Just exe, Nothing) -> do
      asked <- try (readCreateProcessWithExitCode (proc exe ["show", "active-toolchain"]) "") :: IO (Either IOException (ExitCode, String, String))
      return [("RUSTUP_TOOLCHAIN", t) | Right (ExitSuccess, out, _) <- [asked], t : _ <- [words out]]
    _ -> return []

-- | The place of a shared build and the directories it may read, or why this
-- project's build may not share: @dirs@ are the directories cargo would run
-- in and the project's.
sharedPlace :: FilePath -> FilePath -> [FilePath] -> IO (Either String (Place, Bounds))
sharedPlace home state dirs = do
  vars <- callerVars
  steered <- steeringFile vars dirs
  recorded <- try (readFile (recordFile state)) :: IO (Either IOException String)
  case (steered, recorded) of
    (Just f, _) -> return (Left (f <> " configures cargo"))
    (_, Left _) -> return (Left "`morloc init` has recorded no settings to share builds under")
    (_, Right text) -> do
      tools <- findTools vars
      bounds <- boundsOf home state vars (toolSysroot tools) dirs
      let now = settings vars tools
      case privateReason bounds (lines text) now of
        Just why -> return (Left why)
        Nothing -> do
          search <- searchPath bounds vars (toolConfig tools)
          toolchain <- rustupChoice vars
          return (Right (placeOf (Just search) toolchain vars, bounds))

-- | Why these settings rule out a shared build, given the lines of init's
-- record.
privateReason :: Bounds -> [String] -> [(String, String)] -> Maybe String
privateReason bounds recorded now = listToMaybe (changed <> outside)
  where
    changed =
      [k <> " is not what it was when `morloc init` ran" | (l, (k, _)) <- zip (recordLines now) now, l `Set.notMember` before]
        <> [ k <> " was set when `morloc init` ran and is not now"
           | l <- recorded, (k, _) <- take 1 (map fst (reads l :: [((String, String), String)])), k `Map.notMember` Map.fromList now ]
    before = Set.fromList recorded
    outside =
      [ k <> " names " <> p <> ", which is outside the environment"
      | (k, v) <- now, p : _ <- [named k v] ]
    named k v
      | "the program " `isPrefixOf` k = [v | isAbsolute v, not (trusted bounds v)]
      | "the version " `isPrefixOf` k || k == "the Rust compiler" = []
      | otherwise = foreignPaths bounds v

-- | A file at or above the directories that configures cargo or picks its
-- compiler. Cargo's own home is read by every build and is not one.
steeringFile :: [(String, String)] -> [FilePath] -> IO (Maybe FilePath)
steeringFile vars dirs = do
  user <- SD.getHomeDirectory
  cargoHome <- SD.canonicalizePath (fromMaybe (user </> ".cargo") (lookup "CARGO_HOME" vars))
  real <- mapM SD.canonicalizePath dirs
  let above d = d : if takeDirectory d == d then [] else above (takeDirectory d)
      places = nub (concatMap above (dirs <> real))
      files = [d </> f | d <- places, f <- [".cargo/config.toml", ".cargo/config", "rust-toolchain.toml", "rust-toolchain"]]
  found <- filterM SD.doesFileExist files
  others <- filterM (fmap (/= cargoHome) . SD.canonicalizePath . takeDirectory) found
  return (listToMaybe others)

-- | Prepare a project's own cache. One made by another compiler of Rust or
-- of morloc, under other settings or in another environment, is emptied. The
-- caller holds the directory's lock.
openPrivate :: FilePath -> FilePath -> String -> IO ()
openPrivate state dir maker = do
  vars <- callerVars
  tools <- findTools vars
  identity <- readIfThere (identityFile state)
  let stamp = dir </> "made-by"
      now = unlines (maker : fromMaybe "" identity : recordLines (settings vars tools))
  SD.createDirectoryIfMissing True dir
  before <- readIfThere stamp
  unless (before == Just now) $ do
    entries <- SD.listDirectory dir
    forM_ [e | e <- entries, e `notElem` [".lock", "Cargo.lock"]] $ \e -> SD.removePathForcibly (dir </> e)
    writeFile (dir </> ".gitignore") "*\n"
    writeFile (dir </> "CACHEDIR.TAG") "Signature: 8a477f597d28d172789f06886806bc55\n"
    writeFile stamp now
