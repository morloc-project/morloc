{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.Module
Description : Module discovery, metadata loading, and installation
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Handles all aspects of the morloc module system:

 * finding modules on the local filesystem (by name or path)
 * loading package YAML metadata
 * finding headers and shared libraries required by modules
 * installing modules from GitHub via @morloc install@
-}
module Morloc.Module
  ( findModule
  , newPackageYaml
  , readPackageYamlIO
  , localLibraryName
  , importNeedsSource
  , findLocalModuleAt
  , registrationMark
  , findBareModuleMaybe
  , discoverWorkingSet
  , WorkingSet (..)
  , parseWorkspaceChoice
  , globMatch
  , packageRootFor
  , nestedPackageFile
  , treeReason
  , workspaceFileName
  , workingTreeFor
  , bareLocalMatch
  , isLocalImport
  , autoInstallDep
  , loadSnapshot
  , parseSnapshotLine
  , loadPackageMetadata
  , findMainLocFile

    -- * Module installation
  , OverwriteProtocol (..)
  , withModuleLock
  , GitProtocol (..)
  , InstallReason (..)
  , TypecheckFn
  , installModule
  , LibrarySpecFn
  , installStringModule
  , parseInstallString
  , InstallRequest (..)
  , InstallFrom (..)
  , extractMorlocDeps

    -- * Module identity, origins and the plane layout
  , ModuleId (..)
  , stdlibLibrary
  , moduleKey
  , parseModuleKey
  , validModuleName
  , moduleInstallDir
  , moduleStem
  , Origin (..)
  , RemoteSource (..)
  , GitRemote (..)
  , shippedOrigins
  , renderOrigin
  , parseOrigin
  , loadOrigins
  , addOrigin
  , planeLayoutVersion
  , layoutFile
  , checkPlaneLayout
  , requirePlaneLayout
  , initPlaneLayout

    -- * Exposed resources
  , wipeExposed
  , ExposeDirs (..)
  , exposeLayout
  , exposeDirsFor
  , exposedFiles
  , readPackageMeta

    -- * Dependency-pin resolver (exported for testing)
  , PinEntry (..)
  , PinMap
  , addPin
  , hashEq
  , Pin (..)
  , PinnedBy (..)
  , Installed (..)
  , InstallAction (..)
  , decideInstall
  , readInstalled
  , recordedHash
  , installLocalIO
  , GitSnapshotSelector (..)

    -- * Case-insensitive filesystems (exported for testing)
  , caseClash
  , setupScriptEnv
  ) where

import Control.Applicative (optional)
import Control.Exception (IOException, SomeException, catch, finally, onException, throwIO)
import qualified Control.Exception as Exc
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ask)
import Control.Monad.State (get, put)
import Control.Monad.Writer (tell)
import GHC.IO.Handle.Lock (LockMode(ExclusiveLock), hLock, hTryLock)
import Text.Parsec (Parsec, try, parse, many, many1, eof)
import Text.Parsec.Char (char, string, alphaNum, digit, satisfy)
import Text.Parsec.Text ()

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Char as DC
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import qualified Data.Time.Clock.POSIX as Time
import qualified Data.Yaml as Yaml
import qualified Data.Yaml.Config as YC
import qualified Morloc.Config as Config
import qualified Morloc.Env as Env
import Morloc.Data.Doc
import Morloc.Data.Json
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import qualified Morloc.CodeGenerator.EnvSpec as ES
import Morloc.ProgramBuilder.Hook (Hook, findHook, heldEnvLock, hookLocked, isManaged, runLocked, writeLangSupport)
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import qualified Morloc.ProgramBuilder.Install as Install
import qualified Morloc.System as MS
import qualified Morloc.Version as Version
import qualified Morloc.Version.Constraint as VC
import System.Directory
import System.Environment (getEnvironment, lookupEnv)
import System.IO.Error (ioeGetErrorString, isAlreadyExistsError, isUserError)
import System.Posix.Files (createLink)
import System.Posix.Process (getProcessID)
import System.Posix.Types (ProcessID)
import System.Exit (ExitCode(..))
import System.IO (hClose, stderr)
import System.Process
  ( createProcess
  , proc
  , readCreateProcessWithExitCode
  , readProcess
  , waitForProcess
  , CreateProcess(..)
  , StdStream(..)
  )

data InstallReason = ExplicitInstall | AutoDependency
  deriving (Show, Eq)

-- | A pinned dependency: git commit hash, the depth at which it was declared
-- (smaller = closer to the install root), and the package that declared it
-- (used in conflict diagnostics).
data PinEntry = PinEntry
  { pinHash :: !Text
  , pinDepth :: !Int
  , pinDeclaredBy :: !Text
  , pinFrom :: !(Maybe Text)
  } deriving (Show, Eq, Ord)

-- | Resolver state: module name -> pinned entry. Built up during the
-- recursive install walk per the closer-to-install-root-wins rule.
type PinMap = Map.Map Text PinEntry

-- | An installed module (PKG-1): module 'midName' of library 'midLibrary'.
data ModuleId = ModuleId {midLibrary :: !Text, midName :: !Text}
  deriving (Show, Eq, Ord)

stdlibLibrary :: Text
stdlibLibrary = "std"

-- | The library of a package that gives none, or says so (PKG-1). It has no
-- origin (PKG-5): its packages are installed only from a directory.
localLibraryName :: Text
localLibraryName = "local"

-- | The module key: @name@ for a stdlib module, else @library/name@ (MOD-5).
moduleKey :: ModuleId -> Text
moduleKey (ModuleId l n)
  | l == stdlibLibrary = n
  | otherwise = l <> "/" <> n

-- | A library or installed module name (PKG-2).
validModuleName :: Text -> Bool
validModuleName t = case MT.uncons t of
  Just (c, rest) ->
    DC.isAsciiLower c
      && MT.all (\x -> DC.isAsciiLower x || DC.isDigit x || x == '-') rest
      && not ("-" `MT.isSuffixOf` t)
  Nothing -> False

-- | Read a module key with an optional submodule path: @x@, @x.s@, @l/x@ or
-- @l/x.s@ (MOD-5, MOD-7).
parseModuleKey :: Text -> Either MDoc (ModuleId, [Text])
parseModuleKey key = do
  (lib, rest) <- case MT.splitOn "/" key of
    [r] -> Right (stdlibLibrary, r)
    [l, r]
      | l == stdlibLibrary ->
          Left $
            "a standard library module is named without its library: write"
              <+> squotes (pretty r) <+> "for" <+> squotes (pretty key)
      | otherwise -> Right (l, r)
    _ -> Left $ squotes (pretty key) <+> "is not a module name (expected name or library/name)"
  (name, sub) <- case MT.splitOn "." rest of
    (n : s) | all (not . MT.null) s -> Right (n, s)
    _ -> Left $ squotes (pretty key) <+> "is not a module name"
  unless (validModuleName lib) . Left $
    "library name" <+> squotes (pretty lib) <+> "is not of the form [a-z][a-z0-9-]*"
  unless (validModuleName name) . Left $
    "module name" <+> squotes (pretty name) <+> "is not of the form [a-z][a-z0-9-]*"
  return (ModuleId lib name, sub)

-- | Where a module is installed (PKG-3).
moduleInstallDir :: Config.Config -> ModuleId -> Path
moduleInstallDir config (ModuleId l n) = Config.configLibrary config </> MT.unpack l </> MT.unpack n

-- | The stem of a module's record and lock files under fdb.
moduleStem :: ModuleId -> String
moduleStem (ModuleId l n) = MT.unpack l <> "." <> MT.unpack n

-- | The fdb stem of a key; a key that names no module keeps its text.
keyStem :: Text -> String
keyStem key = case parseModuleKey key of
  Right (mid, _) -> moduleStem mid
  Left _ -> map (\c -> if c == '/' then '.' else c) (MT.unpack key)

-- | A library's origin (PKG-5): its modules live at @host:owner/name@.
data Origin = Origin {originHost :: !RemoteSource, originOwner :: !Text}
  deriving (Show, Eq, Ord)

-- | The libraries whose origins ship with every environment (PKG-5).
shippedOrigins :: Map.Map Text Origin
shippedOrigins =
  Map.fromList
    [ (stdlibLibrary, Origin RemoteGithub "morloclib")
    , ("bio", Origin RemoteGithub "morloc-bio")
    ]

hostName :: RemoteSource -> Text
hostName RemoteGithub = "github"
hostName RemoteGitlab = "gitlab"
hostName RemoteBitbucket = "bitbucket"
hostName RemoteCodeberg = "codeberg"
hostName RemoteAzure = "azure"

renderOrigin :: Origin -> Text
renderOrigin (Origin h o) = hostName h <> ":" <> o

parseOrigin :: Text -> Maybe Origin
parseOrigin t = case parse ((Origin <$> parseSrcForm <*> parseModuleSegment) <* eof) "" t of
  Right o -> Just o
  Left _ -> Nothing

-- | Two origins are one when the host matches and the owner matches without
-- case, as hosts compare owners (PKG-5).
sameOrigin :: Origin -> Origin -> Bool
sameOrigin a b = originHost a == originHost b && MT.toLower (originOwner a) == MT.toLower (originOwner b)

originsFile :: Config.Config -> Path
originsFile config = Config.configState config </> "origins.yaml"

-- | The environment's origins: the shipped ones and those recorded in its
-- origins file, which may not name a shipped library.
loadOrigins :: MorlocMonad (Map.Map Text Origin)
loadOrigins = do
  config <- MM.ask
  let f = originsFile config
  exists <- liftIO $ doesFileExist f
  recorded <-
    if not exists
      then return []
      else do
        decoded <- liftIO (Yaml.decodeFileEither f :: IO (Either Yaml.ParseException (Maybe (Map.Map Text Text))))
        entries <- case decoded of
          Left e -> MM.throwRejected $ "Cannot read" <+> pretty f <> ":" <+> pretty (Yaml.prettyPrintParseException e)
          Right m -> return (fromMaybe Map.empty m)
        flip mapM (Map.toList (entries :: Map.Map Text Text)) $ \(lib, o) -> do
          unless (validModuleName lib) . MM.throwRejected $
            pretty f <+> "names the library" <+> squotes (pretty lib) <> ", which is not of the form [a-z][a-z0-9-]*"
          when (Map.member lib shippedOrigins) . MM.throwRejected $
            pretty f <+> "names the library" <+> squotes (pretty lib)
              <> ", whose origin ships with every environment and cannot be changed"
          when (lib == localLibraryName) . MM.throwRejected $
            pretty f <+> "names the library" <+> squotes (pretty lib) <> "," <+> localHasNoOrigin
          case parseOrigin o of
            Just origin -> return (lib, origin)
            Nothing -> MM.throwRejected $
              pretty f <+> "gives" <+> squotes (pretty o) <+> "for" <+> squotes (pretty lib)
                <> "; an origin is host:owner, e.g. github:weena"
  return (Map.union shippedOrigins (Map.fromList recorded))

-- | Whether others could not fetch an import of a locally installed package,
-- given the package's morloc-deps entries (PKG-8): its library does not ship
-- with the environment, is not @local@, and the entry gives no source.
importNeedsSource :: Map.Map Text MorlocDep -> Text -> Bool
importNeedsSource depEntries dep = case parseModuleKey dep of
  Right (dmid, _) ->
    Map.notMember (midLibrary dmid) shippedOrigins
      && midLibrary dmid /= localLibraryName
      && maybe True (isNothing . mdepSource) (Map.lookup dep depEntries)
  Left _ -> False

-- | A missing @local@ module, which nothing can fetch (MOD-7).
localModuleMissing :: ModuleId -> MDoc
localModuleMissing mid =
  squotes (pretty (moduleKey mid)) <+> "is of the library" <+> squotes (pretty localLibraryName)
    <> ", whose modules cannot be fetched; install it from its directory (morloc install ./<dir>)"

-- | Why the library @local@ is refused wherever an origin is given (PKG-5).
localHasNoOrigin :: MDoc
localHasNoOrigin =
  "which has no origin; its packages are installed only from a directory (morloc install ./<dir>)"

-- | Record a library's origin (PKG-5), as `morloc library add` does: under
-- the install lock, so no install records one at the same time.
addOrigin :: Text -> Origin -> MorlocMonad ()
addOrigin lib origin = do
  config <- MM.ask
  withInstallLock config $ do
    liftIO $ initPlaneLayout config
    writeOrigin lib origin

-- | Write a library's origin to the origins file (inside 'withInstallLock').
-- A shipped library, or one recorded with another origin, is refused.
writeOrigin :: Text -> Origin -> MorlocMonad ()
writeOrigin lib origin = do
  config <- MM.ask
  unless (validModuleName lib) . MM.throwRejected $
    "library name" <+> squotes (pretty lib) <+> "is not of the form [a-z][a-z0-9-]*"
  when (lib == localLibraryName) . MM.throwRejected $
    "Library" <+> squotes (pretty lib) <+> "cannot be recorded:" <+> localHasNoOrigin
  origins <- loadOrigins
  case Map.lookup lib origins of
    Just o
      | sameOrigin o origin -> return ()
      | otherwise -> MM.throwRejected $
          "Library" <+> squotes (pretty lib) <+> "already comes from" <+> pretty (renderOrigin o)
    Nothing -> do
      let recorded = Map.insert lib origin (Map.difference origins shippedOrigins)
          body = MT.unlines [l <> ": \"" <> renderOrigin o <> "\"" | (l, o) <- Map.toList recorded]
          f = originsFile config
      liftIO $ do
        createDirectoryIfMissing True (MS.takeDirectory f)
        TIO.writeFile (f <> ".tmp") body
        renameFile (f <> ".tmp") f
      MM.say $ "Recorded library" <+> squotes (pretty lib) <+> "from" <+> pretty (renderOrigin origin)

-- | Run an action holding the environment's install lock: one install, or
-- one origin change, at a time.
withInstallLock :: Config.Config -> MorlocMonad a -> MorlocMonad a
withInstallLock config = withModuleLock (Config.fdbDir config) "_install"

-- | The plane layout this compiler reads and writes (PLANE-1).
planeLayoutVersion :: Int
planeLayoutVersion = 2

-- | The state's layout file (PLANE-1). It lives at the state root, beside
-- the stores it describes, and is created once, never rewritten.
layoutFile :: Config.Config -> Path
layoutFile config = Config.configState config </> "LAYOUT"

-- | Check that the state was written with this compiler's layout (PLANE-1).
-- A state with no layout file passes only while it holds no modules.
checkPlaneLayout :: Config.Config -> IO ()
checkPlaneLayout config = do
  let f = layoutFile config
  present <- doesFileExist f
  if present
    then do
      txt <- TIO.readFile f
      case MT.words txt of
        ["layout", n] | [(v, "")] <- reads (MT.unpack n) ->
          if v == planeLayoutVersion
            then return ()
            else
              if v > planeLayoutVersion
                then
                  ioError . userError $
                    "The morloc state at " <> Config.configState config <> " was written by a newer morloc (layout "
                      <> show v <> "; this morloc reads layout " <> show planeLayoutVersion <> "). Use that version of morloc with it."
                else older (Just v)
        _ -> older Nothing
    else do
      planeEntries <- listIfDir (Config.configLibrary config)
      records <- filter (".module" `MS.isExtensionOf`) <$> listIfDir (Config.fdbDir config)
      unless (null planeEntries && null records) (older Nothing)
  where
    listIfDir d = do
      e <- doesDirectoryExist d
      if e then listDirectory d else return []
    older :: Maybe Int -> IO ()
    older v =
      ioError . userError $
        "The morloc state at " <> Config.configState config <> " was written by an older morloc ("
          <> maybe "no layout file" (\x -> "layout " <> show x) v <> "; this morloc reads layout "
          <> show planeLayoutVersion <> "). Rebuild the environment ('mim new'), or remove its"
          <> " src/morloc/plane, fdb, modules, origins.yaml, snapshots and LAYOUT, run 'morloc init' and"
          <> " reinstall your modules."

-- | 'checkPlaneLayout' as a rejection.
requirePlaneLayout :: MorlocMonad ()
requirePlaneLayout = do
  config <- MM.ask
  r <- liftIO $ Exc.try (checkPlaneLayout config)
  case r of
    Left (e :: IOException) -> MM.throwRejected (pretty (ioeGetErrorString e))
    Right () -> return ()

-- | Check the layout, and create the layout file of a new state (PLANE-1).
-- The file is linked into place, so it appears whole or not at all, and an
-- existing one is never changed.
initPlaneLayout :: Config.Config -> IO ()
initPlaneLayout config = do
  checkPlaneLayout config
  let f = layoutFile config
  present <- doesFileExist f
  unless present $ do
    createDirectoryIfMissing True (Config.configState config)
    t <- Time.getPOSIXTime
    pid <- show <$> (getProcessID :: IO ProcessID)
    let tmp = f <> "." <> pid <> "." <> show (floor (t * 1000000) :: Integer) <> ".tmp"
    TIO.writeFile tmp layoutText
    createLink tmp f `catch` \(e :: IOException) -> unless (isAlreadyExistsError e) (ioError e)
    removeFile tmp
  checkPlaneLayout config

layoutText :: Text
layoutText = "layout " <> MT.pack (show planeLayoutVersion) <> "\n"

-- | Case-insensitive hash equality. Git is mid-transition between SHA-1
-- (40 hex chars) and SHA-256 (64 hex chars); compare lowercased so
-- copy-paste from different tools doesn't spuriously conflict.
hashEq :: Text -> Text -> Bool
hashEq a b = MT.toLower a == MT.toLower b

-- | Add a pin to the map per closer-wins. Equal-depth disagreement throws.
addPin :: PinMap -> Int -> Text -> Text -> Text -> Maybe Text -> MorlocMonad PinMap
addPin pinMap depth declaredBy depName depHash depFrom =
  case Map.lookup depName pinMap of
    Nothing ->
      return $ Map.insert depName (PinEntry depHash depth declaredBy depFrom) pinMap
    Just existing
      | pinDepth existing < depth ->
          -- existing entry is closer to root, keep it
          return pinMap
      | pinDepth existing == depth ->
          if hashEq (pinHash existing) depHash
            then return pinMap
            else MM.throwRejected $
                   "Conflicting pins for module" <+> squotes (pretty depName)
                   <+> "at depth" <+> pretty depth <> ":"
                   <+> "hash" <+> squotes (pretty (pinHash existing))
                   <+> "from" <+> squotes (pretty (pinDeclaredBy existing))
                   <+> "vs hash" <+> squotes (pretty depHash)
                   <+> "from" <+> squotes (pretty declaredBy)
      | otherwise ->
          -- existing is deeper, we're closer, replace
          return $ Map.insert depName (PinEntry depHash depth declaredBy depFrom) pinMap

-- | A commit required of a module, and what requires it.
data Pin = Pin {pinnedHash :: !Text, pinnedBy :: !PinnedBy}
  deriving (Show, Eq)

data PinnedBy
  = -- | the environment's snapshot (PKG-7)
    BySnapshot
  | -- | the package of this key
    ByPackage !Text
  deriving (Show, Eq)

-- | What is installed for a module, by its record.
data Installed
  = NotInstalled
  | InstalledCommit !Text
  | -- | a copy of a working tree, with the text it was asked for by
    InstalledTree !Text
  deriving (Show, Eq)

data InstallAction
  = InstallNew
  | KeepInstalled
  | -- | keep a working-tree copy that a pin disagrees with
    KeepTree !Pin
  | ReplaceInstalled
  | RefusePin !Pin
  deriving (Show, Eq)

-- | What an install does with what is there (PKG-24).
decideInstall ::
  -- | whether the command gave @--force@
  OverwriteProtocol ->
  -- | whether this module is itself to be overwritten
  OverwriteProtocol ->
  -- | whether the request is for a working tree
  Bool ->
  Maybe Pin ->
  Installed ->
  InstallAction
decideInstall _ _ _ _ NotInstalled = InstallNew
decideInstall _ ForceOverwrite _ _ _ = ReplaceInstalled
decideInstall _ _ _ (Just pin) (InstalledCommit h)
  | not (hashEq (pinnedHash pin) h) = RefusePin pin
decideInstall force _ fromTree (Just pin) (InstalledTree _)
  | fromTree || pinnedBy pin == BySnapshot = KeepTree pin
  | force == ForceOverwrite = ReplaceInstalled
  | otherwise = RefusePin pin
decideInstall _ _ _ _ _ = KeepInstalled

-- | Read what is installed for a module. A record whose module was asked
-- for by a bare directory is a working-tree copy whatever hash it gives.
readInstalled :: Config.Config -> ModuleId -> IO Installed
readInstalled config mid = do
  there <- isInstalled config mid
  if not there
    then return NotInstalled
    else do
      record <- Aeson.decode <$> BL.readFile (moduleRecord config mid)
      return $ case record of
        Just (Aeson.Object obj) ->
          let field k = case KM.lookup k obj of
                Just (Aeson.String x) -> Just x
                _ -> Nothing
              source = fromMaybe "an unknown source" (field "install_source")
           in case field "installed_hash" of
                Just h | not (namesTree source) -> InstalledCommit h
                _ -> InstalledTree source
        _ -> InstalledTree "an unknown source"
  where
    namesTree t = case parseInstallString t of
      Right (InstallRequest _ (FromLocal _) Nothing _) -> True
      _ -> False

-- | Apply an authoritative pin to a module source: when a hash is resolved (env
-- snapshot, else a closer-wins package pin) and the install string gave no
-- explicit git ref, fetch that exact commit -- so the fetched hash matches what
-- gets recorded and coherence-checked. An explicit ref in the install string
-- (@\@branch:@/@\@version:@/@\@hash:@) is left untouched; a genuine disagreement
-- is then surfaced by the coherence check rather than silently overridden.
pinSource :: Maybe Text -> ModuleSource -> ModuleSource
pinSource (Just h) (ModuleSourceRemoteGit r)
  | gitReference r == LatestDefaultBranch =
      ModuleSourceRemoteGit r {gitReference = CommitHash h}
pinSource _ src = src

moduleInstallError :: MDoc -> MorlocMonad a
moduleInstallError msg = MM.throwFailed $ "Failed to install module:" <+> msg

-- | Recursively remove the install target if it exists. Used both as the
-- onException handler on the initial fetch IO and to roll back when a
-- later validation step fails.
runCleanup :: FilePath -> IO ()
runCleanup targetDir = do
  exists <- doesDirectoryExist targetDir
  when exists $ removeDirectoryRecursive targetDir

-- | Run an action holding an advisory @flock@ on the lockfile @<name>.lock@
-- under fdb, released when the action ends however it ends. A message is
-- printed only when the lock is contended.
withModuleLock :: FilePath -> Text -> MorlocMonad a -> MorlocMonad a
withModuleLock fdbDir name action = do
  let lockPath = fdbDir </> (keyStem name ++ ".lock")
  liftIO $ createDirectoryIfMissing True fdbDir
  h <- liftIO $ MS.openLockFile lockPath
  gotImmediately <- liftIO $ hTryLock h ExclusiveLock `onException` hClose h
  unless gotImmediately $ do
    MM.say "Waiting for another morloc process to finish installing..."
    liftIO $ hLock h ExclusiveLock `onException` hClose h
  -- The action runs as plain IO so the lock is released however it ends: a
  -- MorlocError, or an IO exception that a caller may catch and go on from.
  cfg <- ask
  st <- get
  ((r, logs), st') <-
    liftIO $ MM.runMorlocStack cfg st action `finally` hClose h
  put st'
  tell logs
  either throwError return r

-- | The environment of a setup script: the inherited one with each variable
-- of @extra@ replacing any inherited value of the same name.
setupScriptEnv :: [(String, String)] -> [(String, String)] -> [(String, String)]
setupScriptEnv base extra = Map.toList (Map.fromList (base ++ extra))

-- | Spawn the module's setup script. Working directory is the module's
-- installed location, stdout and stderr stream to the morloc process's
-- stderr so the user sees pip/apt-get/etc. output live. The morloc
-- environment is exposed via MORLOC_* variables. Non-zero exit raises
-- an IOException; the caller is responsible for cleanup-on-exception.
runSetupScript ::
     Config.Config
  -> ModuleId
  -> PackageMeta
  -> FilePath   -- ^ targetDir (the module's installed dir)
  -> FilePath   -- ^ resolved absolute path to the setup script
  -> IO ()
runSetupScript config mid meta targetDir setupPath = do
  baseEnv <- getEnvironment
  let dirs = exposeDirsFor config mid
      name = moduleKey mid
      extraEnv =
        [ (Env.varName Env.home, Config.configHome config)
        , (Env.varName Env.moduleName, MT.unpack (midName mid))
        , (Env.varName Env.moduleLibrary, MT.unpack (midLibrary mid))
        , (Env.varName Env.moduleVersion, MT.unpack (packageVersion meta))
        , (Env.varName Env.moduleDir, targetDir)
        , (Env.varName Env.planeDir, Config.configLibrary config)
        , (Env.varName Env.exposeCppDir, exposeCppDir dirs)
        , (Env.varName Env.exposePyDir, exposePyDir dirs)
        , (Env.varName Env.exposeRDir, exposeRDir dirs)
        , (Env.varName Env.exposeLibDir, exposeLibDir dirs)
        ]
      mergedEnv = setupScriptEnv baseEnv extraEnv
      cp = (proc "bash" [setupPath])
        { std_out = UseHandle stderr
        , cwd     = Just targetDir
        , env     = Just mergedEnv
        }
  mapM_ (createDirectoryIfMissing True) [exposeCppDir dirs, exposePyDir dirs, exposeRDir dirs, exposeLibDir dirs]
  (_, _, _, ph) <- createProcess cp
  code <- waitForProcess ph
  case code of
    ExitSuccess -> return ()
    ExitFailure n ->
      ioError . userError
        $ "setup script for module '"
        <> MT.unpack name
        <> "' failed with exit code "
        <> show n

-- | A package's exposed-resource directories. Python's uses a
-- hyphen-to-underscore transform so the module name becomes a legal Python
-- identifier (e.g. `tensor-cpp` -> `tensor_cpp`). The library directory
-- holds only what a setup script builds there.
data ExposeDirs = ExposeDirs
  { exposeCppDir :: !FilePath
  , exposePyDir  :: !FilePath
  , exposeRDir   :: !FilePath
  , exposeLibDir :: !FilePath
  }

-- | The exposure directories of a package below a root: the environment's
-- @modules/@ directory for an installed package, a build's @expose/@
-- directory for the packages of one program (PKG-23).
exposeLayout :: FilePath -> ModuleId -> ExposeDirs
exposeLayout root (ModuleId lib name) =
  let modName = MT.unpack name
      libName = MT.unpack lib
  in ExposeDirs
       { exposeCppDir = root </> "include" </> libName </> modName
       , exposePyDir  = root </> "python" </> "mlc_lib" </> pythonizeName libName </> pythonizeName modName
       , exposeRDir   = root </> "R" </> libName </> modName
       , exposeLibDir = root </> "lib" </> libName </> modName
       }

-- | Installed module resources are state: they live under the state root
-- (MORLOC_STATE/modules), not in the immutable runtime's lib and include
-- trees, so a container can mount state without shadowing the runtime.
exposeDirsFor :: Config.Config -> ModuleId -> ExposeDirs
exposeDirsFor config = exposeLayout (Config.moduleDir config "")

-- | Convert a module name to a Python-legal identifier: hyphens become
-- underscores. Matches the documented downstream consumer pattern
-- (e.g. `import tensor_cpp.helpers`).
pythonizeName :: String -> String
pythonizeName = map (\c -> if c == '-' then '_' else c)

-- | Wipe all per-module exposed-resource subdirectories for a module.
-- Symmetric counterpart to the copy step in 'runExpose': used both at
-- install time (pre-copy, so stale files don't linger across reinstalls)
-- and at uninstall time (so removed modules don't leave header / Python /
-- R droppings on the system).
wipeExposed :: Config.Config -> ModuleId -> IO ()
wipeExposed config mid = mapM_ wipeDir (exposedDirList (exposeDirsFor config mid))

exposedDirList :: ExposeDirs -> [FilePath]
exposedDirList dirs = [exposeCppDir dirs, exposePyDir dirs, exposeRDir dirs, exposeLibDir dirs]

-- | Remove a directory, and its library directory when that is left empty.
wipeDir :: FilePath -> IO ()
wipeDir d = do
  removePathForcibly d
  let parent = MS.takeDirectory d
  parentExists <- doesDirectoryExist parent
  when parentExists $ do
    rest <- listDirectory parent
    when (null rest) $ removeDirectory parent

-- | Where a module's exposure directory is kept while it is reinstalled.
asideOf :: FilePath -> FilePath
asideOf d = d ++ ".old"

-- | Keep a module's exposure directories aside while it is reinstalled,
-- so a failed install puts back what its setup script built (PKG-11).
setAsideExposed :: Config.Config -> ModuleId -> IO ()
setAsideExposed config mid = forM_ (exposedDirList (exposeDirsFor config mid)) $ \d -> do
  removePathForcibly (asideOf d)
  e <- doesDirectoryExist d
  when e $ renameDirectory d (asideOf d)

-- | Replace a module's exposure directories with the ones set aside.
restoreExposed :: Config.Config -> ModuleId -> IO ()
restoreExposed config mid = forM_ (exposedDirList (exposeDirsFor config mid)) $ \d -> do
  removePathForcibly d
  e <- doesDirectoryExist (asideOf d)
  when e $ renameDirectory (asideOf d) d

-- | Drop the exposure directories set aside, once an install is committed.
dropAsideExposed :: Config.Config -> ModuleId -> IO ()
dropAsideExposed config mid = mapM_ (wipeDir . asideOf) (exposedDirList (exposeDirsFor config mid))

-- | Copy files declared in `expose` into per-language well-known
-- directories under $MORLOC_HOME, namespaced by module. Pre-wipes any
-- prior per-module exposure so stale files from earlier installs do not
-- linger. Patterns are routed through 'Install.resolveIncludePatterns',
-- so glob syntax matches `packageInclude`.
runExpose ::
     Config.Config
  -> ModuleId
  -> ExposeSet
  -> FilePath      -- ^ module's installed dir (source of the copy)
  -> IO ()
runExpose config mid es targetDir = do
  let dirs = exposeDirsFor config mid
  wipeExposed config mid
  files <- exposedFiles mid es targetDir
  forM_ [(exposeCpp es, exposeCppDir), (exposePy es, exposePyDir), (exposeR es, exposeRDir)] $ \(pats, dirOf) ->
    unless (null pats) $ createDirectoryIfMissing True (dirOf dirs)
  unless (null (exposeR es)) $ do
    -- R package names are global to a process (PKG-3)
    let rRoot = Config.moduleDir config "R"
    libs <- doesDirectoryExist rRoot >>= \e -> if e then listDirectory rRoot else return []
    others <- filterM (\l -> doesDirectoryExist (rRoot </> l </> MT.unpack (midName mid)))
      [l | l <- libs, l /= MT.unpack (midLibrary mid)]
    case others of
      l : _ -> ioError . userError $
        "module '" <> modName <> "' exposes the R package '" <> MT.unpack (midName mid)
          <> "', which library '" <> l <> "' already exposes; R loads one package of a name"
      [] -> return ()
  forM_ files $ \(dstOf, srcAbs, rel) -> do
    let dstAbs = dstOf dirs </> rel
    createDirectoryIfMissing True (MS.takeDirectory dstAbs)
    copyFile srcAbs dstAbs
  where
    modName = MT.unpack (moduleKey mid)

-- | The files a package's @expose@ patterns match in its directory: for
-- each, the exposure directory it goes to, its absolute path, and its path
-- relative to the package. Each pattern is resolved on its own so a literal
-- that matches nothing, a typo, is refused, while a glob or directory that
-- matches nothing is not, unlike package include patterns.
exposedFiles :: ModuleId -> ExposeSet -> FilePath -> IO [(ExposeDirs -> FilePath, FilePath, FilePath)]
exposedFiles mid es src =
  concat <$> sequence
    [ resolve exposeCppDir "cpp" (exposeCpp es)
    , resolve exposePyDir "py" (exposePy es)
    , resolve exposeRDir "r" (exposeR es)
    ]
  where
    -- a file two patterns match is exposed once
    resolve dstOf lang pats = do
      matched <- fmap concat . forM pats $ \pat -> do
        found <- Install.resolveIncludePatterns src [pat]
        let pStr = MT.unpack pat
            isGlob = '*' `elem` pStr || "/" `MT.isSuffixOf` pat
        case found of
          [] | not isGlob ->
            ioError . userError $
              "expose." <> lang <> " in module '" <> MT.unpack (moduleKey mid)
              <> "': listed path '" <> pStr <> "' matched no files"
          _ -> return found
      return [(dstOf, srcAbs, MS.makeRelative src srcAbs) | srcAbs <- Set.toList (Set.fromList matched)]

-- | Is this a local (.dot-prefixed) import?
isLocalImport :: MVar -> Bool
isLocalImport (MV x) = "." `MT.isPrefixOf` x

-- | Look for a morloc module: local (.dot-prefixed) or bare (system/plane).
-- @localRoot@ is the root of the importing module's package (MOD-6).
findModule :: Maybe Path -> MVar -> MVar -> MorlocMonad Path
findModule localRoot currentModule importModule
  | isLocalImport importModule = findLocalModule currentModule importModule
  | otherwise = findBareModule localRoot currentModule importModule

-- | Resolve a local import from the project root.
-- e.g., .foo.bar -> <root>/foo/bar.loc or <root>/foo/bar/main.loc
findLocalModule :: MVar -> MVar -> MorlocMonad Path
findLocalModule currentModule importModule = do
  allowLocal <- MM.gets stateAllowLocalModules
  if not allowLocal
    then MM.throwRejected $
      "Within module" <+> squotes (pretty currentModule)
        <> "," <+> "local import" <+> squotes (pretty importModule)
        <+> "is not permitted in eval mode."
        <+> "Use 'morloc make' to build with local modules."
    else return ()
  projectRoot <- MM.gets stateProjectRoot
  case projectRoot of
    Nothing -> MM.throwRejected $
      "Cannot resolve local import" <+> squotes (pretty importModule)
        <+> "without a project root (are you reading from stdin?)"
    Just root -> findLocalModuleAt currentModule root importModule

-- | Resolve a local import from the root of the package that contains it.
-- e.g., .foo.bar -> <root>/foo/bar.loc or <root>/foo/bar/main.loc
findLocalModuleAt :: MVar -> Path -> MVar -> MorlocMonad Path
findLocalModuleAt currentModule root importModule = do
      let MV importText = importModule
          nameParts = map MT.unpack $ MT.splitOn "." (MT.drop 1 importText)
          candidates =
            [ MS.joinPath (root : init nameParts ++ [last nameParts ++ ".loc"])
            , MS.joinPath (root : nameParts ++ ["main.loc"])
            ]
      existing <- oneForm candidates
      case existing of
        Just x -> return x
        Nothing -> MM.throwRejected $
          "Within module" <+> squotes (pretty currentModule)
            <> "," <+> "failed to import local module" <+> squotes (pretty importModule)
            <> "\nThe following paths were searched:\n"
            <+> indent 4 (vsep (map pretty candidates))

-- | The installed paths an import key names (MOD-7, PKG-3): exactly one
-- module directory, and within it the submodule's file.
systemModulePaths :: Config.Config -> MVar -> [Path]
systemModulePaths config (MV key) = case parseModuleKey key of
  Left _ -> []
  Right (mid, sub) -> packageFilePaths (moduleInstallDir config mid) mid sub

-- | The files a module of a package rooted at @dir@ may be: the package's
-- main module, or the submodule's file within it.
packageFilePaths :: Path -> ModuleId -> [Text] -> [Path]
packageFilePaths dir mid sub = case map MT.unpack sub of
  [] -> [dir </> "main.loc", dir </> (MT.unpack (midName mid) <> ".loc")]
  subPath ->
    [ MS.joinPath (dir : init subPath <> [last subPath <> ".loc"])
    , MS.joinPath (dir : subPath <> ["main.loc"])
    ]

-- | The working tree an import key's package is read from in this build
-- (PKG-19), with the files the key may name in it.
workingTreeFor :: Map.Map Text WorkingTree -> MVar -> Maybe (Text, WorkingTree, [Path])
workingTreeFor ws (MV key) = case parseModuleKey key of
  Right (mid, sub) | Just t <- Map.lookup (moduleKey mid) ws ->
    Just (moduleKey mid, t, packageFilePaths (wtRoot t) mid sub)
  _ -> Nothing

-- | The one file a module's candidate files name (MOD-8): its file form or
-- its directory form, and a load error when both exist.
oneForm :: [Path] -> MorlocMonad (Maybe Path)
oneForm candidates = do
  found <- liftIO (catMaybes <$> mapM getFile candidates)
  case found of
    a : b : _ -> MM.throwRejected $
      "Both" <+> pretty a <+> "and" <+> pretty b <+> "exist, and each would be the same module; remove one of them"
    xs -> return (listToMaybe xs)

-- | A package.yaml in a directory between a module's file and the root of
-- its package (PKG-19): the file then lies in another package's tree.
nestedPackageFile :: Path -> Path -> IO (Maybe Path)
nestedPackageFile root0 file = do
  root <- canonicalizePath root0
  start <- canonicalizePath (MS.takeDirectory file)
  let go dir
        | dir == root = return Nothing
        | not (MS.addTrailingPathSeparator root `isPrefixOf` MS.addTrailingPathSeparator dir) = return Nothing
        | otherwise = do
            let f = dir </> "package.yaml"
            exists <- doesFileExist f
            if exists then return (Just f) else go (MS.takeDirectory dir)
  go start

-- | Why a build reads a package from its working tree, for messages.
treeReason :: WorkingTree -> MDoc
treeReason t = case wtReason t of
  TreeHoldsEntry -> "it holds the entry file"
  TreeMemberOf ws -> "it is a member of the workspace" <+> pretty ws

-- | The package rooted at @dir@, if one is (PKG-19): its package.yaml gives
-- a name and the directory holds @main.loc@ or @<name>.loc@. Any other
-- package.yaml is not a morloc package's. An accepted one is read strictly.
packageRootAt :: Path -> IO (Either MDoc (Maybe ModuleId))
packageRootAt dir = do
  let f = dir </> "package.yaml"
  exists <- doesFileExist f
  if not exists
    then return (Right Nothing)
    else do
      decoded <- Yaml.decodeFileEither f :: IO (Either Yaml.ParseException Aeson.Value)
      case decoded of
        Right (Aeson.Object o) | Just (Aeson.String name) <- KM.lookup "name" o -> do
          hasMain <- or <$> mapM doesFileExist [dir </> "main.loc", dir </> (MT.unpack name <> ".loc")]
          if not hasMain
            then return (Right Nothing)
            else do
              strict <- readPackageYamlIO f
              return $ do
                meta <- strict
                let lib = fromMaybe localLibraryName (packageLibrary meta)
                unless (validModuleName name) . Left $
                  pretty f <> ": the package name" <+> squotes (pretty name) <+> "is not of the form [a-z][a-z0-9-]*"
                unless (validModuleName lib) . Left $
                  pretty f <> ": the library name" <+> squotes (pretty lib) <+> "is not of the form [a-z][a-z0-9-]*"
                return (Just (ModuleId lib name))
        _ -> return (Right Nothing)

-- | The innermost package whose tree holds @file@, with its root: the
-- nearest package root above it, searched up to the filesystem root, or to
-- the state root for a file under it.
containingPackage :: Path -> Path -> IO (Either MDoc (Maybe (ModuleId, Path)))
containingPackage stateRoot file = go (MS.takeDirectory file)
  where
    go dir
      | dir == stateRoot = return (Right Nothing)
      | otherwise = do
          found <- packageRootAt dir
          case found of
            Left e -> return (Left e)
            Right (Just mid) -> return (Right (Just (mid, dir)))
            Right Nothing
              | MS.takeDirectory dir == dir -> return (Right Nothing)
              | otherwise -> go (MS.takeDirectory dir)

-- | The file name of a workspace (PKG-20).
workspaceFileName :: String
workspaceFileName = "morloc-workspace.yaml"

-- | The nearest workspace file in @dir@ or above it.
findWorkspace :: Path -> IO (Maybe Path)
findWorkspace dir = do
  let f = dir </> workspaceFileName
  exists <- doesFileExist f
  if exists
    then return (Just f)
    else if MS.takeDirectory dir == dir then return Nothing else findWorkspace (MS.takeDirectory dir)

-- | The packages a workspace file names (PKG-20). Each @members@ entry is
-- a path relative to the file, whose components may be globs (@*@, @?@,
-- @[...]@); every entry names at least one package. A directory a glob
-- matches is a member when it holds a package.yaml, which must then be a
-- package's; one named literally must be a package root.
readWorkspace :: Path -> Path -> IO (Either MDoc [(ModuleId, Path)])
readWorkspace stateRoot file = do
  decoded <- Yaml.decodeFileEither file :: IO (Either Yaml.ParseException Aeson.Value)
  case decoded of
    Left e -> return (Left (pretty file <> ":" <+> pretty (Yaml.prettyPrintParseException e)))
    Right (Aeson.Object o) -> case [k | k <- map AK.toText (KM.keys o), k `notElem` ["members", "exclude"]] of
      k : _ -> return (refuse ("the key" <+> squotes (pretty k) <+> "is not known; a workspace has members and exclude"))
      [] -> case (patterns "members" o, patterns "exclude" o) of
        (Just (Just members), Just excludes) -> do
          excluded <- Set.fromList . concat <$> mapM (fmap (map snd) . expand) (fromMaybe [] excludes)
          results <- mapM (member excluded) members
          return $ do
            found <- concat <$> sequence results
            case [ (k, ds) | (k, ds) <- Map.toList (Map.fromListWith (flip (<>)) [(moduleKey m, [d]) | (m, d) <- found]), length ds > 1 ] of
              (k, ds) : _ -> refuse ("two members are the package" <+> squotes (pretty k) <> ":" <+> hsep (punctuate " and" (map pretty ds)))
              [] -> Right found
        (Just Nothing, _) -> return (refuse "members is required")
        _ -> return (refuse "members and exclude are lists of paths")
    Right _ -> return (refuse "a workspace file is a mapping with members and exclude")
  where
    base = MS.takeDirectory file
    refuse d = Left (pretty file <> ":" <+> d)
    patterns :: Text -> Aeson.Object -> Maybe (Maybe [Text])
    patterns k o = case KM.lookup (AK.fromText k) o of
      Nothing -> Just Nothing
      Just (Aeson.Array xs) -> Just <$> mapM asText (foldr (:) [] xs)
      Just _ -> Nothing
    asText (Aeson.String t) = Just t
    asText _ = Nothing
    isGlob = MT.any (`elem` ("*?[" :: String))
    -- the directories a pattern names, each with whether it was a literal
    expand :: Text -> IO [(Bool, Path)]
    expand pat = do
      let (start, rest) = case MS.splitDirectories (MT.unpack pat) of
            "/" : cs -> (["/"], cs)
            cs -> ([base], cs)
      dirs <- foldM step start rest
      fmap catMaybes . forM dirs $ \d -> do
        e <- doesDirectoryExist d
        if e then Just . (,) (not (isGlob pat)) <$> canonicalizePath d else return Nothing
      where
        step ds c
          | isGlob (MT.pack c) = fmap concat . forM ds $ \d -> do
              e <- doesDirectoryExist d
              entries <- if e then listDirectory d else return []
              map (d </>) <$> filterM (doesDirectoryExist . (d </>)) [n | n <- entries, globMatch c n]
          | otherwise = return (map (</> c) ds)
    member :: Set.Set Path -> Text -> IO (Either MDoc [(ModuleId, Path)])
    member excluded pat = do
      dirs <- filter ((`Set.notMember` excluded) . snd) <$> expand pat
      stateReal <- canonicalizePath stateRoot `catch` \(_ :: IOException) -> return stateRoot
      results <- forM dirs $ \(literal, d) -> do
        if MS.addTrailingPathSeparator stateReal `isPrefixOf` MS.addTrailingPathSeparator d
          then return (refuse (squotes (pretty pat) <+> "names" <+> pretty d <> ", which is under the state root"))
          else do
            hasYaml <- doesFileExist (d </> "package.yaml")
            root <- packageRootAt d
            return $ case root of
              Left e -> Left e
              Right (Just m) -> Right [(m, d)]
              Right Nothing
                | hasYaml -> refuse $
                    squotes (pretty pat) <+> "names" <+> pretty d <> ", whose package.yaml is not a morloc package's"
                      <+> "(it gives no name, or there is no main.loc or <name>.loc beside it); list it under exclude"
                | literal -> refuse (squotes (pretty pat) <+> "names" <+> pretty d <> ", which holds no package.yaml")
                | otherwise -> Right []
      return $ do
        found <- concat <$> sequence results
        when (null found) $ refuse ("the members entry" <+> squotes (pretty pat) <+> "names no package")
        return found

-- | Whether a glob component matches a directory entry: @*@ any run of
-- characters, @?@ one character, @[...]@ one of a set; @*@ and @?@ do not
-- match a leading dot.
globMatch :: String -> String -> Bool
globMatch pat name = not (hidden && not ("." `isPrefixOf` pat)) && go pat name
  where
    hidden = "." `isPrefixOf` name
    go [] [] = True
    go ('*' : ps) xs = any (go ps) (suffixes xs)
    go ('?' : ps) (_ : xs) = go ps xs
    go ('[' : ps) (x : xs) = case break (== ']') ps of
      ('!' : set@(_ : _), _ : rest) -> not (inSet set x) && go rest xs
      (set, _ : rest) | not (null set) -> inSet set x && go rest xs
      _ -> x == '[' && go ps xs
    go (p : ps) (x : xs) = p == x && go ps xs
    go _ _ = False
    suffixes xs = xs : case xs of
      [] -> []
      _ : rest -> suffixes rest
    inSet (a : '-' : b : rest) x = (x >= a && x <= b) || inSet rest x
    inSet (a : rest) x = x == a || inSet rest x
    inSet [] _ = False

-- | The workspace a value of --workspace or $MORLOC_WORKSPACE names:
-- @off@ for none, a path for that file; unset or empty, the nearest.
parseWorkspaceChoice :: Maybe String -> WorkspaceChoice
parseWorkspaceChoice v = case v of
  Nothing -> WorkspaceFound
  Just "" -> WorkspaceFound
  Just "off" -> WorkspaceOff
  Just p -> WorkspaceFile p

-- | What a build of an entry file reads (PKG-19, PKG-20).
data WorkingSet = WorkingSet
  { wsHolder :: Maybe (ModuleId, Path)
  -- ^ the innermost package whose tree holds the entry, with its root
  , wsFile :: Maybe Path
  -- ^ the workspace file whose members the build reads
  , wsTrees :: Map.Map Text WorkingTree
  -- ^ each package read from its working tree
  , wsPassedOver :: Map.Map Text Path
  -- ^ the members an install build reads from the plane instead
  }

-- | What a build of the entry file reads. An entry under the state root,
-- such as the installed copy a build of an installed package reads, has no
-- working trees; an install build reads only the package that holds its
-- entry from a tree.
discoverWorkingSet ::
  Config.Config -> Maybe WorkspaceChoice -> Bool -> Path ->
  IO (Either MDoc WorkingSet)
discoverWorkingSet config given isInstall entry = do
  choice <- maybe (parseWorkspaceChoice <$> lookupEnv (Env.varName Env.workspace)) return given
  file <- makeAbsolute entry >>= canonicalizePath
  stateAbs <- makeAbsolute (Config.configState config)
  stateRoot <- doesDirectoryExist stateAbs >>= \e -> if e then canonicalizePath stateAbs else return stateAbs
  let inState = MS.addTrailingPathSeparator stateRoot `isPrefixOf` file
  containing <- containingPackage stateRoot file
  case containing of
    Left e -> return (Left e)
    Right holder
      | inState -> return (Right (WorkingSet holder Nothing Map.empty Map.empty))
      | otherwise -> do
          let own = Map.fromList [(moduleKey m, WorkingTree d TreeHoldsEntry) | (m, d) <- maybeToList holder]
          wsFile <- case choice of
            WorkspaceOff -> return (Right Nothing)
            WorkspaceFound -> Right <$> findWorkspace (MS.takeDirectory file)
            WorkspaceFile p -> do
              exists <- doesFileExist p
              if exists
                then Right . Just <$> (makeAbsolute p >>= canonicalizePath)
                else return (Left ("the workspace file" <+> pretty p <+> "does not exist"))
          case wsFile of
            Left e -> return (Left e)
            Right Nothing -> return (Right (WorkingSet holder Nothing own Map.empty))
            Right (Just ws) -> do
              members <- readWorkspace stateRoot ws
              return $ do
                ms <- members
                let joined = Map.toList (Map.fromListWith (flip (<>)) ([(k, [t]) | (k, t) <- Map.toList own] <> [(moduleKey m, [WorkingTree d (TreeMemberOf ws)]) | (m, d) <- ms]))
                trees <- forM joined $ \(k, ts) -> case nubOrdOn wtRoot ts of
                  [_] -> Right (k, head ts)
                  ds -> Left $
                    "The package" <+> squotes (pretty k) <+> "has two working trees in this build,"
                      <+> hsep (punctuate " and" (map (pretty . wtRoot) ds)) <> "; a build reads each package from one place"
                -- an install build reads only the package that holds its
                -- entry from a tree (PKG-22)
                return $
                  if isInstall
                    then WorkingSet holder Nothing own (Map.fromList [(moduleKey m, d) | (m, d) <- ms, Map.notMember (moduleKey m) own])
                    else WorkingSet holder (Just ws) (Map.fromList trees) Map.empty
  where
    nubOrdOn g = go Set.empty
      where
        go _ [] = []
        go seen (x : xs)
          | Set.member (g x) seen = go seen xs
          | otherwise = x : go (Set.insert (g x) seen) xs

-- | The package a module's key names and the directory its package is read
-- from in this build: its working tree (PKG-19), else its place in the plane
-- (PKG-3). Nothing for a key of the program's own modules.
packageRootFor :: MVar -> MorlocMonad (Maybe (Text, Path))
packageRootFor (MV key)
  | "." `MT.isPrefixOf` key = return Nothing
  | otherwise = case parseModuleKey key of
      Left _ -> return Nothing
      Right (mid, _) -> do
        config <- MM.ask
        ws <- MM.gets stateWorkingSet
        let k = moduleKey mid
        return (Just (k, maybe (moduleInstallDir config mid) wtRoot (Map.lookup k ws)))

-- | The module an import key names, if present: in its package's working
-- tree when the build reads that package from one (PKG-19), else installed.
findBareModuleMaybe :: MVar -> MorlocMonad (Maybe Path)
findBareModuleMaybe importModule = do
  config <- MM.ask
  ws <- MM.gets stateWorkingSet
  case workingTreeFor ws importModule of
    Just (_, _, paths) -> oneForm paths
    Nothing -> do
      recorded <- liftIO $ hasRecord config importModule
      if recorded
        then oneForm (systemModulePaths config importModule)
        else return Nothing

-- | Whether the module an import key names has an fdb record: one without
-- is not installed, whatever its directory holds.
hasRecord :: Config.Config -> MVar -> IO Bool
hasRecord config (MV key) = case parseModuleKey key of
  Right (mid, _) -> doesFileExist (moduleRecord config mid)
  Left _ -> return False

-- | The local module a bare import's name would reach under @localRoot@,
-- where local imports are allowed.
bareLocalMatch :: Maybe Path -> MVar -> MorlocMonad (Maybe Path)
bareLocalMatch localRoot importModule@(MV importText) = do
  allowLocal <- MM.gets stateAllowLocalModules
  case localRoot of
    Just root | allowLocal, not ("/" `MT.isInfixOf` importText) -> do
      let namePath = splitModuleName importModule
      oneForm
        [ MS.joinPath (root : init namePath <> [last namePath <> ".loc"])
        , MS.joinPath (root : namePath <> ["main.loc"])
        ]
    _ -> return Nothing

-- | Resolve a dotless import: to its package's working tree when the build
-- reads the package from one (PKG-19), else to an installed module (MOD-7).
findBareModule :: Maybe Path -> MVar -> MVar -> MorlocMonad Path
findBareModule localRoot currentModule importModule = do
  ws <- MM.gets stateWorkingSet
  case workingTreeFor ws importModule of
    Just (key, tree, paths) -> do
      found <- oneForm paths
      case found of
        Just x -> return x
        Nothing -> MM.throwRejected $
          "Within module" <+> squotes (pretty currentModule) <> "," <+> "failed to import module"
            <+> squotes (pretty importModule) <> ": this build reads the package" <+> squotes (pretty key)
            <+> "from its working tree" <+> pretty (wtRoot tree) <+> "because" <+> treeReason tree
            <> ", and the tree holds none of" <+> hsep (punctuate "," (map pretty paths))
    Nothing -> findInstalledModule localRoot currentModule importModule

-- | Resolve a dotless import to an installed module (MOD-7). A local module
-- of the same name under @localRoot@ is never used; when no installed module
-- exists, it is named in the error.
findInstalledModule :: Maybe Path -> MVar -> MVar -> MorlocMonad Path
findInstalledModule localRoot currentModule importModule = do
  config <- MM.ask
  mid <- case parseModuleKey (unMVar importModule) of
    Left e -> MM.throwRejected $ "Within module" <+> squotes (pretty currentModule) <> ":" <+> e
    Right (m, _) -> return m
  let systemPaths = systemModulePaths config importModule
  recorded <- liftIO $ hasRecord config importModule
  existingSystem <-
    if recorded
      then maybeToList <$> oneForm systemPaths
      else return []
  local <- bareLocalMatch localRoot importModule
  case (existingSystem, local) of
    (x:_, _) -> return x
    ([], Just l) ->
      MM.throwRejected $
        "Within module" <+> squotes (pretty currentModule)
          <> "," <+> "no installed module" <+> squotes (pretty importModule)
          <+> "exists, and none is downloaded while the local module"
          <+> squotes (pretty l) <+> "has its name."
          <+> "A dotless import names an installed module: write"
          <+> squotes (pretty ("import ." <> unMVar importModule))
          <+> "for the local module, or run" <+> squotes ("morloc install" <+> pretty importModule)
          <+> "for the installed one"
    ([], Nothing) ->
      MM.throwRejected $
        "Within module" <+> squotes (pretty currentModule)
          <> ","
            <+> "failed to import module"
            <+> squotes (pretty importModule)
          <> "\n"
          <> "The following paths were searched:\n"
            <+> indent 4 (vsep (map pretty systemPaths))
          <> if midLibrary mid == localLibraryName
            then "\n" <> localModuleMissing mid
            else "\nInstall it with 'morloc install" <+> pretty (moduleKey mid) <> "', or build with --register or --install, which install what a build is missing."

{- | Install a missing module during a `morloc make` that changes the
environment (`--register`, `--install`). The environment's
snapshot pin wins (PKG-7), then a pin of the root project (PKG-6), else the
latest commit from the library's origin. Transitive dependencies are resolved
by the install itself. Installed modules are typechecked as part of the
build, so no typecheck callback is passed.
-}
autoInstallDep :: Maybe LibrarySpecFn -> MVar -> MorlocMonad ()
autoInstallDep specFn importModule = do
  mid <- case parseModuleKey (unMVar importModule) of
    Left e -> MM.throwRejected e
    Right (m, _) -> return m
  when (midLibrary mid == localLibraryName) . MM.throwRejected $ localModuleMissing mid
  ws <- MM.gets stateWorkingSet
  when (Map.member (moduleKey mid) ws) . MM.throwCompilerBug $
    "a package this build reads from its working tree was to be installed:" <+> pretty (moduleKey mid)
  metas <- MM.gets statePackageMeta
  snapshot <- MM.gets stateSnapshot
  -- the root project's package is loaded first, so it is last, and its pins
  -- win over those of the packages it imports
  let pins = Map.fromList [(mdepKey d, (mdepHash d, mdepSource d)) | meta <- metas, d <- packageMorlocDependencies meta]
  req <- either MM.throwRejected return (dependencyRequest snapshot Map.empty pins mid)
  MM.say $ "Auto-installing missing dependency:" <+> pretty (reqText req)
  ssh <- MM.gets stateAutoInstallSsh
  installTop DoNotOverwrite (if ssh then SshProtocol else HttpsProtocol) Nothing specFn Map.empty AutoDependency req

-- | A request for a module the snapshot pins to a source, giving no source
-- of its own, fetches from the snapshot's source (PKG-7).
snapshotRoute :: Map.Map Text (Text, Maybe Text) -> InstallRequest -> Either MDoc InstallRequest
snapshotRoute snapshot req = case (reqFrom req, reqId req) of
  (FromOrigin, Just mid)
    | Just (_, Just src) <- Map.lookup (moduleKey mid) snapshot ->
        case parse (parseRemoteSource <* eof) "" src of
          Right (host, owner, repo) -> Right req {reqFrom = FromRemote host owner repo}
          Left _ -> Left $ "the snapshot source" <+> squotes (pretty src) <+> "of"
            <+> squotes (pretty (moduleKey mid)) <+> "is not host:owner/name"
  _ -> Right req

-- | The pins of a resolver state, as (hash, source) by module key.
pinRequests :: PinMap -> Map.Map Text (Text, Maybe Text)
pinRequests = Map.map (\p -> (pinHash p, pinFrom p))

-- | How a dependency is installed: a directory given on the command line
-- wins (PKG-24), then the snapshot's pin and source, then any other request
-- given on the command line, then a package pin and its source, else the
-- library's origin at its latest commit.
dependencyRequest ::
  Map.Map Text (Text, Maybe Text) ->
  Map.Map Text InstallRequest ->
  Map.Map Text (Text, Maybe Text) ->
  ModuleId ->
  Either MDoc InstallRequest
dependencyRequest snapshot userRequests pins mid =
  case (Map.lookup key snapshot, Map.lookup key userRequests) of
    (_, Just r@(InstallRequest {reqFrom = FromLocal _})) -> Right r {reqId = Just mid}
    (Just (h, src), _) -> request src (Just h)
    (Nothing, userRequest) -> case userRequest of
      Just r -> Right r {reqId = Just mid}
      Nothing -> case Map.lookup key pins of
        Just (h, src) -> request src (Just h)
        Nothing -> request Nothing Nothing
  where
    key = moduleKey mid
    request src h = do
      from <- case src of
        Nothing -> Right FromOrigin
        Just s -> case parse (parseRemoteSource <* eof) "" s of
          Right (host, owner, repo) -> Right (FromRemote host owner repo)
          Left _ -> Left $ "the source" <+> squotes (pretty s) <+> "of" <+> squotes (pretty key)
            <+> "is not host:owner/name"
      let text = maybe key id src <> maybe "" ("@hash:" <>) h
      return (InstallRequest (Just mid) from (CommitHash <$> h) text)

{- | Load and merge the env's module-pin snapshot from 'Config.snapshotDir'
(PKG-7): one @name hash@ or @library/name hash [host:owner/name]@ per line,
blank lines and @#@ comments ignored. Two entries pinning one module to
different hashes, a malformed line, or a line of a library that does not
ship with the environment and gives no source, is a hard error. Returns an
empty map when the directory is absent.
-}
loadSnapshot :: MorlocMonad (Map.Map Text (Text, Maybe Text))
loadSnapshot = do
  config <- MM.ask
  let dir = Config.snapshotDir config
  exists <- liftIO $ doesDirectoryExist dir
  if not exists
    then return Map.empty
    else do
      entries <- liftIO $ listDirectory dir
      -- Skip dot-files: a snapshot writer's atomic temp (e.g. mim's
      -- `.stdlib.txt.tmp`) or an editor/OS artifact (`.swp`, `.DS_Store`) in
      -- this directory must not be parsed as pins -- an interrupted deposit
      -- would otherwise leave a temp with a conflicting hash and hard-fail
      -- every build.
      let realEntries = filter (\e -> take 1 e /= ".") entries
      foldM mergeSnapshotFile Map.empty (map (dir </>) realEntries)
  where
    mergeSnapshotFile :: Map.Map Text (Text, Maybe Text) -> Path -> MorlocMonad (Map.Map Text (Text, Maybe Text))
    mergeSnapshotFile acc path = do
      isFile <- liftIO $ doesFileExist path
      if not isFile
        then return acc
        else do
          content <- liftIO $ TIO.readFile path
          lineEntries <- forM (mapMaybe parseSnapshotLine (MT.lines content)) $
            either (\e -> MM.throwFailed $ "In snapshot" <+> pretty path <> ":" <+> pretty e) return
          foldM (addSnapshotEntry path) acc lineEntries
    addSnapshotEntry :: Path -> Map.Map Text (Text, Maybe Text) -> (Text, Text, Maybe Text) -> MorlocMonad (Map.Map Text (Text, Maybe Text))
    addSnapshotEntry path acc (key, hash, src) =
      case Map.lookup key acc of
        Just (h, _)
          | not (hashEq h hash) ->
              MM.throwFailed $
                "Conflicting snapshot pins for module" <+> squotes (pretty key)
                <> ":" <+> pretty h <+> "vs" <+> pretty hash
                <+> "(in" <+> pretty path <> ")"
        _ -> return (Map.insert key (hash, src) acc)

-- | Parse one snapshot line (PKG-7). Blank lines and @#@ comments give
-- 'Nothing'.
parseSnapshotLine :: Text -> Maybe (Either Text (Text, Text, Maybe Text))
parseSnapshotLine ln =
  case MT.words (MT.takeWhile (/= '#') ln) of
    [] -> Nothing
    [key, hash] -> Just (entry key hash Nothing)
    [key, hash, src] -> Just (entry key hash (Just src))
    _ -> Just (Left ("expected 'name hash' or 'library/name hash [host:owner/name]': " <> ln))
  where
    entry key hash src = case parseModuleKey key of
      Left e -> Left (render e)
      Right (_, _ : _) -> Left ("a snapshot pins modules, not submodules: " <> key)
      Right (mid, [])
        | midLibrary mid == stdlibLibrary, Just _ <- src ->
            Left ("a standard library line gives no source: " <> ln)
        | midLibrary mid == localLibraryName ->
            Left ("a snapshot holds no module of the library local, which cannot be fetched: " <> ln)
        | Map.notMember (midLibrary mid) shippedOrigins, Nothing <- src ->
            Left ("library " <> midLibrary mid <> " does not ship with the environment, so its line needs a source: " <> ln)
        | otherwise -> Right (moduleKey mid, hash, src)

-- | Load the package.yaml of the package rooted at @dir@, the program's
-- when @isRoot@, and return it; a directory without one has the default.
-- A package's metadata is read once, from its root (PKG-18).
loadPackageMetadata :: Bool -> Path -> MorlocMonad PackageMeta
loadPackageMetadata isRoot dir = do
  maybef <- liftIO $ getFile (dir </> "package.yaml")
  meta <-
    case maybef of
      (Just f) -> readPackageYaml f
      Nothing -> return defaultValue
  -- Reject include entries that escape the package directory. Absolute
  -- paths and `..` traversals are not allowed because they would break
  -- reproducibility and tie installs to ambient filesystem layout.
  case packageInclude meta of
    Just pats -> liftIO $ Install.validateIncludeScope pats
    Nothing -> return ()
  -- Reject dependencies whose declared source is illegal for their language
  -- (e.g. a Python dep with no source, or an R cran/bioconductor source).
  either (liftIO . ioError . userError . MT.unpack) return (checkPackageDeps meta)
  -- Local (filesystem-path) dependencies are honored ONLY from the top-level
  -- project: an imported/installed module's relative path has no meaning from the
  -- build root (and would break portability). Reject them with a precise error.
  when (not isRoot && not (Map.null (packageLocalDeps meta))) $
    liftIO . ioError . userError . MT.unpack $
      "module '" <> packageName meta <> "' declares local-deps, but local "
        <> "(filesystem-path) dependencies may only be declared by the top-level "
        <> "project being built, not by an imported module"
  -- Reject a module whose declared morloc-version excludes the running
  -- compiler: a fast, actionable failure instead of a cryptic downstream
  -- codegen error. A non-numeric compiler version (dev build) warns and passes.
  case VC.gateModuleVersion (packageName meta) (MT.pack Version.versionStr) (packageMorlocVersion meta) of
    Left err -> liftIO . ioError . userError $ MT.unpack err
    Right Nothing -> return ()
    Right (Just warning) -> MM.say (pretty warning)
  library <- MM.asks configLibrary >>= liftIO . MS.canonicalizePath
  real <- liftIO $ MS.canonicalizePath dir
  let declares m = not (Map.null (packageRustDeps m)) || maybe False (not . Map.null) (Map.lookup "rust" (packageLocalDeps m)) || maybe False declares (packageTestDeps m)
      installed = (library <> "/") `isPrefixOf` real
  state <- MM.get
  MM.put (appendMeta meta state) {stateOwnRustDeps = stateOwnRustDeps state || declares meta && not installed}
  return meta
  where
    appendMeta :: PackageMeta -> MorlocState -> MorlocState
    appendMeta m s = s {statePackageMeta = m : statePackageMeta s}

splitModuleName :: MVar -> [String]
splitModuleName (MV x) = map MT.unpack $ MT.splitOn "." x


-- | An entry beside @path@ whose name differs from its name only in case.
caseClash :: Path -> IO (Maybe String)
caseClash path = do
  let name = MS.takeFileName path
      folded = map DC.toLower name
  entries <- MS.listDirectory (MS.takeDirectory path) `catch` \(_ :: IOException) -> return []
  return . listToMaybe $ [e | e <- entries, e /= name, map DC.toLower e == folded]

-- | The path, if a file exists there spelled exactly so. A case-insensitive
-- filesystem (the macOS default) also finds @Foo.loc@ for @foo.loc@; taking
-- that would build a program there whose imports fail on Linux, and could
-- load one file as two modules. The last three components, those a module
-- name contributes, must match their directory entries.
getFile :: Path -> IO (Maybe Path)
getFile x = do
  exists <- MS.doesFileExist x
  exact <- if exists then spelledExactly (3 :: Int) x else return False
  return $ if exact then Just x else Nothing
  where
    spelledExactly 0 _ = return True
    spelledExactly n p = do
      let parent = MS.takeDirectory p
          name = MS.takeFileName p
      if null name || parent == p
        then return True
        else do
          entries <- MS.listDirectory parent `catch` \(_ :: IOException) -> return [name]
          if name `elem` entries then spelledExactly (n - 1) parent else return False

-- {{{ definitions

data GitProtocol = SshProtocol | HttpsProtocol
  deriving (Show, Eq, Ord)

data OverwriteProtocol
  = ForceOverwrite
  | DoNotOverwrite
  deriving (Show, Eq, Ord)

data RemoteSource
  = RemoteGithub
  | RemoteGitlab
  | RemoteBitbucket
  | RemoteCodeberg
  | RemoteAzure
  deriving (Show, Eq, Ord)

data GitSnapshotSelector
  = LatestDefaultBranch
  | LatestOnBranch Text
  | CommitHash Text
  | ReleaseTag Text
  deriving (Show, Eq, Ord)

data GitRemote = GitRemote
  { gitRemoteSource :: RemoteSource
  , gitReference :: GitSnapshotSelector
  , gitUsername :: Text
  , gitReponame :: Text
  }
  deriving (Show, Eq, Ord)

-- | Specify where a module is located
data ModuleSource
  = -- | Module in a local directory (may or may not be a git repo)
    ModuleSourceLocal Text (Maybe GitSnapshotSelector)
  | -- | A module stored in an arbitrary users github repo, e.g., (GithubRepo "weena" "math")
    ModuleSourceRemoteGit GitRemote
  deriving (Show, Eq, Ord)

-- }}}

-- | Where an install request fetches from.
data InstallFrom
  = -- | the origin of the request's library (PKG-5)
    FromOrigin
  | -- | an explicit remote: host, owner and repository
    FromRemote RemoteSource Text Text
  | -- | a local directory
    FromLocal Text
  deriving (Show, Eq, Ord)

-- | What to install: the module, when known before the fetch, where it comes
-- from, the commit, and the text it was asked for by.
data InstallRequest = InstallRequest
  { reqId :: Maybe ModuleId
  , reqFrom :: InstallFrom
  , reqRef :: Maybe GitSnapshotSelector
  , reqText :: Text
  }
  deriving (Show, Eq, Ord)

-- | Parse an install string: @name@, @library/name@, @host:owner/name@ or a
-- local path (starting with @.@, @/@ or @~@), each with an optional @\@ref@.
parseInstallString :: Text -> Either Text InstallRequest
parseInstallString modstr = case parse (installString <* eof) "" modstr of
  Left e -> Left (MT.pack (show e))
  Right r -> r
  where
    installString = do
      target <-
        try (Right <$> parseRemoteSource)
          <|> try (Left . Left <$> parseLocalPath)
          <|> (Left . Right <$> parseKeyText)
      ref <- optional (try parseRef)
      return $ case target of
        Right (host, owner, repo) -> Right (InstallRequest Nothing (FromRemote host owner repo) ref modstr)
        Left (Left path) -> Right (InstallRequest Nothing (FromLocal path) ref modstr)
        Left (Right key) -> case parseModuleKey key of
          Left e -> Left (render e)
          Right (_, _ : _) -> Left ("a submodule cannot be installed on its own: " <> key)
          Right (mid, []) -> Right (InstallRequest (Just mid) FromOrigin ref modstr)
    parseKeyText = MT.pack <$> many1 (satisfy (\c -> c /= '@'))
    parseLocalPath = do
      c <- char '.' <|> char '/' <|> char '~'
      rest <- many (satisfy (/= '@'))
      return (MT.pack (c : rest))

-- | @host:owner/name@
parseRemoteSource :: Parser (RemoteSource, Text, Text)
parseRemoteSource = do
  host <- parseSrcForm
  owner <- parseModuleSegment
  _ <- char '/'
  repo <- parseModuleSegment
  return (host, owner, repo)

-- | The module an install string names, without fetching it (for matching
-- command-line requests to dependencies).
installStringModule :: Text -> MorlocMonad ModuleId
installStringModule modstr = do
  req <- either (\e -> MM.throwRejected ("Failed to install module:" <+> pretty e)) return (parseInstallString modstr)
  origins <- loadOrigins
  snapshot <- MM.gets stateSnapshot
  req' <- either MM.throwRejected return (snapshotRoute snapshot req)
  fst <$> resolveRequest origins req'

-- | The module a request installs and the remote it is fetched from
-- ('Nothing' for a local directory). An explicit remote must be the
-- library's origin, when the library has one (PKG-5, PKG-6).
resolveRequest :: Map.Map Text Origin -> InstallRequest -> MorlocMonad (ModuleId, Either Text GitRemote)
resolveRequest origins req = case reqFrom req of
  FromOrigin -> case reqId req of
    Nothing -> MM.throwFailed "an install from an origin names no module"
    Just mid
      | midLibrary mid == localLibraryName -> MM.throwRejected (localModuleMissing mid)
    Just mid -> case Map.lookup (midLibrary mid) origins of
      Nothing -> MM.throwRejected $
        "Library" <+> squotes (pretty (midLibrary mid)) <+> "has no recorded origin, so"
          <+> squotes (pretty (moduleKey mid)) <+> "cannot be fetched. Install it from its repository"
          <+> "(morloc install github:<owner>/" <> pretty (midName mid) <> ")"
          <+> "or record the library with 'morloc library add" <+> pretty (midLibrary mid) <+> "github:<owner>'"
      Just o -> return (mid, Right (remote (originHost o) (originOwner o) (midName mid)))
  FromRemote host owner repo -> do
    let origin = Origin host owner
    lib <- case reqId req of
      Just mid -> return (midLibrary mid)
      Nothing -> case [l | (l, o) <- Map.toList origins, sameOrigin o origin] of
        [l] -> return l
        [] -> return (MT.toLower owner)
        ls -> MM.throwRejected $
          pretty (renderOrigin origin) <+> "is the origin of several libraries ("
            <> hsep (punctuate "," (map pretty ls)) <> "); install the module as library/name"
    let mid = ModuleId lib repo
    when (lib == localLibraryName) . MM.throwRejected $
      squotes (pretty (moduleKey mid)) <+> "cannot be installed from" <+> pretty (renderOrigin origin <> "/" <> repo)
        <> ": the library" <+> squotes (pretty lib) <> "," <+> localHasNoOrigin
    unless (validModuleName lib) . MM.throwRejected $
      "The library" <+> squotes (pretty lib) <+> "of" <+> pretty (renderOrigin origin <> "/" <> repo)
        <+> "is not of the form [a-z][a-z0-9-]*; record its library with 'morloc library add <library>"
        <+> pretty (renderOrigin origin) <> "' and install it as <library>/" <> pretty repo
    unless (validModuleName repo) . MM.throwRejected $
      "The repository" <+> squotes (pretty repo) <+> "cannot hold an installable module:"
        <+> "a module is named after its repository, and names are of the form [a-z][a-z0-9-]*"
    case Map.lookup lib origins of
      Just o
        | not (sameOrigin o origin) -> MM.throwRejected $
            "Library" <+> squotes (pretty lib) <+> "comes from" <+> pretty (renderOrigin o) <> ","
              <+> "so" <+> squotes (pretty (moduleKey mid)) <+> "cannot be installed from"
              <+> pretty (renderOrigin origin <> "/" <> repo)
      _ -> return ()
    return (mid, Right (remote host owner repo))
  FromLocal path -> do
    dir <- liftIO $ MS.makeAbsolute (MS.dropTrailingPathSeparator (MT.unpack path))
    meta <- readPackageMeta dir
    lib <- localLibrary meta
    when (MT.null (packageName meta)) . MM.throwRejected $
      pretty (dir </> "package.yaml") <+> "gives no name; an installed package needs one (PKG-1)"
    let mid = ModuleId lib (packageName meta)
    unless (validModuleName (midName mid)) . MM.throwRejected $
      "module name" <+> squotes (pretty (midName mid)) <+> "is not of the form [a-z][a-z0-9-]*"
    return (mid, Left path)
  where
    remote host owner repo =
      GitRemote
        { gitRemoteSource = host
        , gitReference = fromMaybe LatestDefaultBranch (reqRef req)
        , gitUsername = owner
        , gitReponame = repo
        }

readPackageMeta :: Path -> MorlocMonad PackageMeta
readPackageMeta dir = do
  let f = dir </> "package.yaml"
  exists <- liftIO $ doesFileExist f
  unless exists . MM.throwRejected $
    pretty dir <+> "has no package.yaml; an installed package names its library and name there (PKG-1)"
  readPackageYaml f

-- | Read a package.yaml. A file that does not parse, or that its type
-- refuses, is a rejection naming the file.
readPackageYaml :: Aeson.FromJSON a => Path -> MorlocMonad a
readPackageYaml f = liftIO (readPackageYamlIO f) >>= either MM.throwRejected return

readPackageYamlIO :: Aeson.FromJSON a => Path -> IO (Either MDoc a)
readPackageYamlIO f =
  (Right <$> (YC.loadYamlSettings [f] [] YC.ignoreEnv >>= Exc.evaluate))
    `Exc.catches`
      [ Exc.Handler $ \e@(Exc.ErrorCall m) ->
          if convertPrefix `MT.isPrefixOf` MT.pack m
            then return (Left (refusal (MT.pack m)))
            else throwIO e
      , Exc.Handler $ \(Yaml.LoadSettingsException _ pe) -> return (Left (refusal (MT.pack (Yaml.prettyPrintParseException pe))))
      ]
  where
    refusal m = pretty f <> ":" <+> pretty (strip m)
    convertPrefix = "Could not convert to expected type: "
    strip m = foldl (\t pre -> maybe t id (MT.stripPrefix pre t)) m [convertPrefix, "Error in $: "]

-- | The library of a local package: the one it gives, else @local@ (PKG-1).
localLibrary :: PackageMeta -> MorlocMonad Text
localLibrary meta = case packageLibrary meta of
  Just l -> do
    unless (validModuleName l) . MM.throwRejected $
      "library name" <+> squotes (pretty l) <+> "is not of the form [a-z][a-z0-9-]*"
    return l
  Nothing -> return localLibraryName

{- | Typecheck callback: checks the module in a file.
Passed in from the executable layer to avoid circular imports.
-}
type TypecheckFn = FilePath -> MorlocMonad ()

{- | The environment requirements of an installed module and the modules it
imports, given its main file (DEP-14). Passed in from the frontend, which
reads modules.
-}
type LibrarySpecFn = FilePath -> MorlocMonad ES.EnvSpec

installModule ::
  -- | How should overwrites be handled
  OverwriteProtocol ->
  -- | Remote Git download protocol (HTTPS by default)
  GitProtocol ->
  -- | Optional typecheck callback (Nothing = skip typecheck)
  Maybe TypecheckFn ->
  -- | Reads a module's requirements, for a managed environment's world
  Maybe LibrarySpecFn ->
  -- | Requests given together on the command line, by module key
  Map.Map Text InstallRequest ->
  -- | Installation string, such as "github:weena/math@version:0.1.0"
  Text ->
  MorlocMonad ()
installModule overwrite gitprot mayTypecheck specFn userRequests modstr =
  case parseInstallString modstr of
    Left e -> MM.throwRejected $ "Failed to install module:" <+> pretty e
    Right req -> installTop overwrite gitprot mayTypecheck specFn userRequests ExplicitInstall req

-- | One install and the dependencies it pulls in, under the environment's
-- install lock. The layout is checked and the origins read once; the
-- origins the install records (PKG-5) are written only once it succeeds.
installTop ::
  OverwriteProtocol ->
  GitProtocol ->
  Maybe TypecheckFn ->
  Maybe LibrarySpecFn ->
  Map.Map Text InstallRequest ->
  InstallReason ->
  InstallRequest ->
  MorlocMonad ()
installTop overwrite gitprot mayTypecheck specFn userRequests reason req = do
  config <- MM.ask
  withInstallLock config $ do
    liftIO $ initPlaneLayout config
    origins <- loadOrigins
    recorded <- installRequest overwrite overwrite gitprot mayTypecheck specFn userRequests Set.empty Map.empty 0 reason origins req
    mapM_ (uncurry writeOrigin) (Map.toList recorded)

-- | Whether a module is installed: its fdb record is the commit point, and
-- a module directory without one is the debris of an install that did not
-- finish.
isInstalled :: Config.Config -> ModuleId -> IO Bool
isInstalled config mid = do
  record <- doesFileExist (moduleRecord config mid)
  dir <- doesDirectoryExist (moduleInstallDir config mid)
  return (record && dir)

moduleRecord :: Config.Config -> ModuleId -> Path
moduleRecord config mid = Config.fdbDir config </> moduleStem mid ++ ".module"

-- | Run an action; if it fails, by an error or an exception, run the
-- rollback and fail the same way.
withRollback :: MorlocMonad () -> MorlocMonad a -> MorlocMonad a
withRollback rollback action = do
  cfg <- ask
  st <- get
  r <- liftIO $ Exc.try (MM.runMorlocStack cfg st action)
  case r of
    Left (e :: SomeException) -> rollback >> liftIO (throwIO e)
    Right ((result, logs), st') -> do
      put st'
      tell logs
      case result of
        Left err -> rollback >> throwError err
        Right x -> return x

-- | Install a module and its dependencies (inside 'installTop'). Returns
-- the origins this install records, given the environment's origins with
-- those already recorded by the enclosing install.
installRequest ::
  -- | Whether the command gave @--force@
  OverwriteProtocol ->
  -- | Whether this module is itself to be overwritten
  OverwriteProtocol ->
  GitProtocol ->
  Maybe TypecheckFn ->
  Maybe LibrarySpecFn ->
  -- | Requests given together on the command line, by module key
  Map.Map Text InstallRequest ->
  -- | Modules currently being installed (cycle detection)
  Set.Set Text ->
  -- | Resolver state: pinned module versions discovered so far
  PinMap ->
  -- | Depth of this install in the dependency walk (0 = install root)
  Int ->
  InstallReason ->
  Map.Map Text Origin ->
  InstallRequest ->
  MorlocMonad (Map.Map Text Origin)
installRequest force overwrite gitprot mayTypecheck specFn userRequests inProgress pinMap depth reason origins req0 = do
  config <- MM.ask
  snapshot0 <- MM.gets stateSnapshot
  req <- either MM.throwRejected return (snapshotRoute snapshot0 req0)
  -- MOD-7: an installed `local` module is used as it is; nothing can fetch
  -- one that is missing. A dependency the build reads from its working tree
  -- is not installed (PKG-19).
  ws <- MM.gets stateWorkingSet
  skipped <- case (reqFrom req, reqId req) of
    (_, Just m) | depth > 0, Map.member (moduleKey m) ws -> return True
    (FromOrigin, Just m) | midLibrary m == localLibraryName -> liftIO (isInstalled config m)
    _ -> return False
  if skipped
    then return Map.empty
    else do
      (mid, from) <- resolveRequest origins req
      let key = moduleKey mid
          targetDir = moduleInstallDir config mid
      case reqId req of
        Just m | m /= mid -> MM.throwRejected $
          squotes (pretty (reqText req)) <+> "holds" <+> squotes (pretty key)
            <> ", not" <+> squotes (pretty (moduleKey m))
        _ -> return ()
      if Set.member key inProgress
        then return Map.empty
        else do
          snapshot <- MM.gets stateSnapshot
          -- Make the fetch honor the authoritative pin (snapshot, else package
          -- pin) when the request gives no commit.
          let pin = case Map.lookup key snapshot of
                Just (h, _) -> Just (Pin h BySnapshot)
                Nothing -> (\p -> Pin (pinHash p) (ByPackage (pinDeclaredBy p))) <$> Map.lookup key pinMap
              effHash = pinnedHash <$> pin
              source = either (\p -> ModuleSourceLocal p (reqRef req)) (pinSource effHash . ModuleSourceRemoteGit) from
              -- PKG-5: an explicit install from an unrecorded owner records the
              -- library; its dependencies, which may be in the same library,
              -- see it at once
              register = case reqFrom req of
                FromRemote host owner _
                  | reason == ExplicitInstall
                  , isNothing (reqId req)
                  , Map.notMember (midLibrary mid) origins ->
                      Map.singleton (midLibrary mid) (Origin host owner)
                _ -> Map.empty
          reconcileAndDispatch config source pin register mid targetDir
  where
    reconcileAndDispatch config source pin register mid targetDir = do
      let key = moduleKey mid
          fromTree = case source of
            ModuleSourceLocal _ Nothing -> True
            _ -> False
      installed <- liftIO $ readInstalled config mid
      let action = decideInstall force overwrite fromTree pin installed
      case action of
        RefusePin p -> MM.throwFailed (refusal key p installed)
        _ -> return ()
      -- A library or module whose name differs from an installed one's only
      -- in case shares its directory on a case-insensitive filesystem (the
      -- macOS default), so installing one replaces the other. Refused
      -- everywhere, so an environment means the same thing on every machine.
      clashes <- liftIO $ mapM caseClash [targetDir, MS.takeDirectory targetDir]
      case catMaybes clashes of
        other : _ -> MM.throwFailed $
          "Module" <+> squotes (pretty key) <+> "cannot be installed beside"
            <+> squotes (pretty other) <> ": their names differ only in case,"
            <+> "which a case-insensitive filesystem does not distinguish"
        [] -> return ()
      let alreadyInstalled = case reason of
            ExplicitInstall ->
              MM.say $ "Module" <+> pretty key <+> "is already installed, use --force to reinstall"
            AutoDependency ->
              MM.sayVVV $ "Module" <+> pretty key <+> "already installed, skipping"
      case action of
        InstallNew -> do
          -- the debris of an install that did not finish
          liftIO $ do
            removePathForcibly targetDir
            removePathForcibly (moduleRecord config mid)
            wipeExposed config mid
          announce key source pin installed
          doInstall config source register mid targetDir False
        ReplaceInstalled -> do
          announce key source pin installed
          doInstall config source register mid targetDir True
        KeepTree p -> do
          warnUnpinned key (installedText installed) p
          alreadyInstalled
          return Map.empty
        _ -> alreadyInstalled >> return Map.empty

    -- Say where the module comes from, and what it takes the place of when
    -- that is not what was there (PKG-25).
    announce key source pin installed = do
      here <- case source of
        ModuleSourceLocal path _ -> pretty <$> liftIO (localSourceDir path)
        ModuleSourceRemoteGit _ -> return mempty
      case (source, pin) of
        (ModuleSourceLocal _ Nothing, Just p) -> warnUnpinned key here p
        (ModuleSourceRemoteGit r, Just p) | gitReference r == CommitHash (pinnedHash p) ->
          case installed of
            InstalledTree _ -> MM.say $
              "Replacing the local install of" <+> squotes (pretty key) <+> parens ("from" <+> installedText installed)
                <+> "with" <+> pinText p
            InstalledCommit h | not (hashEq h (pinnedHash p)) -> MM.say $
              "Replacing" <+> squotes (pretty key) <+> "at commit" <+> pretty (shortHash h) <+> "with" <+> pinText p
            _ -> return ()
        _ -> return ()
      MM.say $ sourceMessage key here pin source <> "..."

    -- A pin that a working tree overrides is named once a command.
    warnUnpinned key from p = do
      warned <- MM.gets stateInstallWarned
      let mark = (key, MT.toLower (pinnedHash p))
      unless (Set.member mark warned) $ do
        MM.modify (\s -> s {stateInstallWarned = Set.insert mark warned})
        MM.say $ "warning: using" <+> from <+> "for" <+> squotes (pretty key) <> ", not" <+> pinText p

    refusal key p installed = case installed of
      InstalledTree _ ->
        "Module" <+> squotes (pretty key) <+> "is a local install from" <+> installedText installed
          <> ", but" <+> pinnedByText p <+> "pins commit" <+> pretty (pinnedHash p) <> "."
          <> "\nTo keep the local install, name the module's directory in the same install command."
          <> "\nTo replace it with the pinned commit, install with --force."
      _ ->
        "Environment coherence violation for module" <+> squotes (pretty key) <> "."
          <> "\n  installed:" <+> (case installed of InstalledCommit h -> pretty h; _ -> "?")
          <> "\n  required :" <+> pretty (pinnedHash p) <+> parens ("pinned by" <+> pinnedByText p)
          <> "\nAll programs in an environment must share one hash per module."
          <> "\nReconcile deliberately with 'morloc install --force"
            <+> pretty key <> "' or 'mim update'."

    installedText (InstalledTree t) = pretty t
    installedText _ = "its installed copy"

    doInstall :: Config.Config -> ModuleSource -> Map.Map Text Origin -> ModuleId -> FilePath -> Bool -> MorlocMonad (Map.Map Text Origin)
    doInstall config source register mid targetDir replacing = do
      let key = moduleKey mid
          name = midName mid
          fdbDir = Config.fdbDir config
          inProgress' = Set.insert key inProgress
          origins' = Map.union register origins
          recordPath = moduleRecord config mid
          oldDir = targetDir ++ ".old"

      -- Fetch into a temporary sibling dir, validate it there, and only then
      -- move it into place, so a rejected fetch never touches the installed
      -- module.
      liftIO $ createDirectoryIfMissing True (MS.takeDirectory targetDir)
      let tmpDir = targetDir ++ ".partial"
          ioAction = case source of
            ModuleSourceLocal path selector ->
              installLocalIO tmpDir selector path
            ModuleSourceRemoteGit remote ->
              installRemoteIO gitprot tmpDir remote
      fetchResult <- liftIO . Exc.try $ (removePathForcibly tmpDir >> ioAction) `onException` runCleanup tmpDir
      fetchedHash <- case fetchResult of
        Right h -> return h
        Left (e :: IOException) ->
          moduleInstallError $ squotes (pretty key) <> ":" <+> pretty (ioeGetErrorString e)

      metaOrErr <- liftIO $ do
        let pkgYaml = tmpDir </> "package.yaml"
        exists <- doesFileExist pkgYaml
        if exists
          then readPackageYamlIO pkgYaml `onException` runCleanup tmpDir
          else return (Right defaultValue)
      meta <- case metaOrErr of
        Right m -> return m
        Left d -> liftIO (runCleanup tmpDir) >> MM.throwRejected d
      let fetchedLibrary = fromMaybe localLibraryName (packageLibrary meta)
          fetched = if MT.null (packageName meta) then Nothing else Just (ModuleId fetchedLibrary (packageName meta))
      case source of
        ModuleSourceRemoteGit _
          | fetchedLibrary == localLibraryName -> do
              liftIO $ runCleanup tmpDir
              moduleInstallError $
                "the package fetched for" <+> squotes (pretty key) <+> "is of the library"
                  <+> squotes (pretty localLibraryName) <> "," <+> localHasNoOrigin
        _ -> return ()
      case fetched of
        Just f | f == mid -> return ()
        Just f -> do
          liftIO $ runCleanup tmpDir
          moduleInstallError $
            "the package fetched for" <+> squotes (pretty key) <+> "is"
              <+> squotes (pretty (moduleKey f)) <+> "(package.yaml library and name, PKG-3)"
              <> if midLibrary f /= midLibrary mid
                then "; a library other than its owner's name is recorded with 'morloc library add"
                  <+> pretty (midLibrary f) <+> "<host>:<owner>' before installing"
                else mempty
        Nothing -> do
          liftIO $ runCleanup tmpDir
          moduleInstallError $
            "the package.yaml of" <+> squotes (pretty key) <+> "gives no name (PKG-1)"
      liftIO $ validateModuleNameMatches name tmpDir `onException` runCleanup tmpDir

      -- Reject a module whose declared morloc-version excludes the running
      -- compiler, cleaning the temp fetch and leaving the old install intact.
      -- An explicit --force downgrades the rejection to a warning.
      case VC.gateModuleVersion key (MT.pack Version.versionStr) (packageMorlocVersion meta) of
        Right Nothing -> return ()
        Right (Just warning) -> MM.say (pretty warning)
        Left err
          | overwrite == ForceOverwrite -> MM.say ("warning:" <+> pretty err)
          | otherwise -> do
              liftIO $ runCleanup tmpDir
              moduleInstallError (pretty err)

      -- The fdb record is the commit point. A module being replaced loses
      -- its record first, and its old tree is kept aside, so a failure from
      -- here on can put it back, and a crash leaves no record naming the new
      -- tree.
      oldRecord <-
        if replacing
          then liftIO $ do
            r <- doesFileExist recordPath
            b <- if r then Just <$> BL.readFile recordPath else return Nothing
            maybe (return ()) (\x -> BL.length x `seq` return ()) b
            removePathForcibly recordPath
            removePathForcibly oldDir
            renameDirectory targetDir oldDir
            setAsideExposed config mid
            return b
          else return Nothing
      liftIO $ renameDirectory tmpDir targetDir `onException` runCleanup tmpDir

      let rollback = liftIO $ do
            removePathForcibly (hookWorkDir targetDir)
            removePathForcibly targetDir
            restored <- doesDirectoryExist oldDir
            if restored
              then do
                renameDirectory oldDir targetDir
                restoreExposed config mid
                forM_ oldRecord $ \b -> do
                  BL.writeFile (recordPath ++ ".tmp") b
                  renameFile (recordPath ++ ".tmp") recordPath
              else wipeExposed config mid

      (depRecorded, hooked) <- withRollback rollback $ do
        -- Fold this package's morloc-deps into the resolver state.
        -- Closer-wins: pins declared by this package (at depth `depth`) are
        -- shadowed by any already-present pin at a smaller depth, supersede
        -- any pin at a larger depth, and conflict with another pin at the
        -- same depth that names a different hash.
        pinMap' <- foldM
          (\pm d -> addPin pm depth key (mdepKey d) (mdepHash d) (mdepSource d))
          pinMap
          (packageMorlocDependencies meta)
        let depEntries = Map.fromList [(mdepKey d, d) | d <- packageMorlocDependencies meta]

        -- The installed modules this package's files import (PKG-8)
        morlocDeps <- do
          mainFile <- liftIO $ findMainLocFile targetDir (MT.unpack name)
          case mainFile of
            Nothing -> return []
            Just f -> liftIO $ extractMorlocDeps f

        -- Stale-entry warnings: pins declared by THIS package whose module
        -- does not appear among the discovered imports.
        let importedSet = Set.fromList morlocDeps
        forM_ (packageMorlocDependencies meta) $ \d ->
          unless (Set.member (mdepKey d) importedSet) $
            MM.say $ "warning: declared dependency" <+> squotes (pretty (mdepKey d))
                  <+> "is not imported anywhere in" <+> squotes (pretty key)
                  <+> "(possibly stale)"

        -- A local install warns of each import others could not fetch (PKG-8).
        case source of
          ModuleSourceLocal _ _ ->
            forM_ morlocDeps $ \dep -> case parseModuleKey dep of
              Right (dmid, _)
                | importNeedsSource depEntries dep ->
                    MM.say $
                      "warning:" <+> squotes (pretty key) <+> "imports" <+> squotes (pretty dep)
                        <> ", whose library does not ship with morloc and which has no morloc-deps source;"
                        <+> "others can install it only after recording its origin"
                        <> (if Map.member (midLibrary dmid) origins' then mempty else " (it has none here)")
              _ -> return ()
          _ -> return ()

        -- Recursively install dependencies, threading the updated resolver
        -- state and the origins recorded so far.
        snapshot <- MM.gets stateSnapshot
        recorded <- foldM
          ( \acc dep ->
              if Set.member dep inProgress'
                then return acc
                else do
                  dmid <- either MM.throwRejected (return . fst) (parseModuleKey dep)
                  depReq' <- either MM.throwRejected return $
                    dependencyRequest snapshot userRequests (pinRequests pinMap') dmid
                  when (Map.notMember dep pinMap' && Map.notMember dep snapshot) $
                    MM.sayV $ "warning: dependency" <+> squotes (pretty dep)
                           <+> "is not pinned in any morloc-deps entry along the install path"
                  MM.sayVVV $ "Auto-installing dependency:" <+> pretty (reqText depReq')
                  -- A forced install of several directories refreshes each
                  -- before the modules that import it are checked.
                  refreshed <- MM.gets (Set.member dep . stateInstalledNow)
                  let named = case (reqFrom depReq', Map.member dep userRequests) of
                        (FromLocal _, True) -> True
                        _ -> False
                  new <- installRequest
                    force
                    (if named && not refreshed then force else DoNotOverwrite)
                    gitprot
                    mayTypecheck
                    specFn
                    userRequests
                    inProgress'
                    pinMap'
                    (depth + 1)
                    AutoDependency
                    (Map.union acc origins')
                    depReq'
                  return (Map.union new acc)
          )
          Map.empty
          morlocDeps

        -- DEP-17: in a managed environment the module's requirements join
        -- the world before its setup script runs, and the record below is
        -- the proof that publishes them.
        library <- prepareLibrary specFn mid targetDir

        -- Copy `expose`d files to per-language well-known dirs, namespaced
        -- by library and module. Runs before the setup script so the script
        -- can rely on the exposed paths existing.
        let es = packageExpose meta
        liftIO $ Install.validateIncludeScope (exposeCpp es ++ exposePy es ++ exposeR es)
        liftIO $ runExpose config mid es targetDir

        -- Run the optional setup script, if one is declared in package.yaml.
        -- Runs after morloc deps are on disk (a setup script may rely on
        -- transitive resources) but before typecheck (so a script that
        -- builds C++/Python/R artifacts has a chance to lay them down).
        case packageSetup meta of
          Nothing -> return ()
          Just relPath -> do
            when (MS.isAbsolute relPath) . moduleInstallError $
              "setup path must be relative to the module directory, got" <+> squotes (pretty relPath)
            when (".." `elem` MS.splitDirectories relPath) . moduleInstallError $
              "setup path may not contain '..' segments, got" <+> squotes (pretty relPath)
            let setupPath = targetDir </> relPath
            setupExists <- liftIO $ doesFileExist setupPath
            unless setupExists . moduleInstallError $
              "setup script not found at" <+> squotes (pretty setupPath)
            MM.say $ "Running setup script for" <+> squotes (pretty key)
                  <> ":" <+> pretty relPath
            liftIO $ runSetupScript config mid meta targetDir setupPath

        -- Typecheck the module (if callback provided)
        case mayTypecheck of
          Nothing -> return ()
          Just typecheckFn -> do
            mainFile <- liftIO $ findMainLocFile targetDir (MT.unpack name)
            case mainFile of
              Nothing -> return ()
              Just f ->
                typecheckFn f `catchError` \e -> case e of
                  Rejected p d ->
                    throwError . Rejected p $
                      d <> line <> "module" <+> squotes (pretty key) <+> "was not installed: it fails to typecheck"
                        <+> "(morloc install --no-typecheck installs it unchecked)"
                  _ -> throwError e

        -- Write the record last: it commits the install.
        liftIO $ createDirectoryIfMissing True fdbDir
        installTime <- liftIO $ floor <$> Time.getPOSIXTime
        morlocDepsWithHash <- forM morlocDeps $ \dep -> do
          (dmid, _) <- either MM.throwRejected return (parseModuleKey dep)
          there <- liftIO $ readInstalled config dmid
          return . (,) dep $ case there of
            InstalledTree _ -> Nothing
            _ -> maybe (pinHash <$> Map.lookup dep pinMap') (Just . fst) (Map.lookup dep snapshot)
        let installedSelfHash = recordedHash expectedSelfHash fetchedHash
            expectedSelfHash = case Map.lookup key snapshot of
              Just (h, _) -> Just h
              Nothing -> pinHash <$> Map.lookup key pinMap
            manifestJson =
              buildModuleManifest
                meta
                mid
                morlocDepsWithHash
                installedSelfHash
                targetDir
                (reqText req0)
                reason
                installTime
        liftIO $ TIO.writeFile (recordPath ++ ".tmp") manifestJson
        forM_ library $ \(hook, work) -> do
          proof <- liftIO $ (</> MS.takeFileName recordPath) <$> canonicalizePath fdbDir
          _ <- hookLocked hook "publish-check" ["--registration", work </> "registration.json", "--proof", proof, "--proof-bytes", recordPath ++ ".tmp"]
          -- DEP-18: marks the module as one the environment records.
          liftIO $ copyFile (work </> "registration.json") (targetDir </> registrationMark)
          liftIO $ removePathForcibly work
        liftIO $ renameFile (recordPath ++ ".tmp") recordPath
        return (recorded, fst <$> library)
      liftIO $ removePathForcibly oldDir >> dropAsideExposed config mid
      forM_ hooked $ \hook -> do
        fd <- heldEnvLock
        committed <- liftIO (runLocked hook fd "publish-commit" ["--reason", "library", "--name", MT.unpack key] False)
        case committed of
          Right (ExitSuccess, _) -> return ()
          _ -> moduleInstallError $ "module" <+> squotes (pretty key) <+> "is installed, but recording it in the environment failed (see the output above)"
      MM.modify (\s -> s {stateInstalledNow = Set.insert key (stateInstalledNow s)})
      MM.say $ "Installed module" <+> squotes (pretty key)
      return (Map.union register depRecorded)

-- | Beside an installed module the environment records, its registration.
registrationMark :: FilePath
registrationMark = ".morloc-registration.json"

-- | Where a library install keeps what it hands the build hook.
hookWorkDir :: FilePath -> FilePath
hookWorkDir targetDir = targetDir ++ ".hook"

{- | DEP-17: in a managed environment, add an installed module's
requirements to the world under the lock this build holds, replacing its
earlier record. Returns the hook and the directory holding the
registration document; Nothing outside a managed environment.
-}
prepareLibrary :: Maybe LibrarySpecFn -> ModuleId -> FilePath -> MorlocMonad (Maybe (Hook, FilePath))
prepareLibrary specFn mid targetDir = do
  managed <- liftIO isManaged
  mainFile <- liftIO $ findMainLocFile targetDir (MT.unpack (midName mid))
  case (managed, mainFile) of
    (True, Just f) -> do
      fn <- maybe (MM.throwCompilerBug "a module was installed into a managed environment without a way to read its requirements") return specFn
      spec <- fn f
      hook <- findHook
      let work = hookWorkDir targetDir
      source <- liftIO $ do
        removePathForcibly work
        createDirectoryIfMissing True work
        TIO.writeFile (work </> "envspec.json") (ES.renderEnvSpec spec)
        canonicalizePath targetDir
      writeLangSupport (work </> "lang-support.json")
      _ <-
        hookLocked hook "prepare"
          [ "--name", MT.unpack (moduleKey mid), "--source", source, "--reason", "library"
          , "--spec", work </> "envspec.json", "--root", source, "--lang-support", work </> "lang-support.json"
          , "--out", work </> "registration.json", "--replace"
          ]
      return (Just (hook, work))
    _ -> return Nothing

-- | Find the main .loc file in a module directory
findMainLocFile :: FilePath -> String -> IO (Maybe FilePath)
findMainLocFile dir name = do
  dirExists <- doesDirectoryExist dir
  if not dirExists
    then return Nothing
    else do
      let mainLoc = dir </> "main.loc"
          nameLoc = dir </> name ++ ".loc"
      mainExists <- doesFileExist mainLoc
      if mainExists
        then return (Just mainLoc)
        else do
          nameExists <- doesFileExist nameLoc
          return $ if nameExists then Just nameLoc else Nothing

-- | Build a module manifest JSON string. @morlocDeps@ now carries each
-- dep's resolved hash alongside its name (Nothing = installed at latest);
-- @installedSelfHash@ is the hash this module itself was installed at, as
-- determined by the resolver (Nothing = installed at latest).
buildModuleManifest ::
  PackageMeta ->
  ModuleId ->
  [(Text, Maybe Text)] ->
  Maybe Text ->
  FilePath ->
  Text ->
  InstallReason ->
  Int ->
  Text
buildModuleManifest meta mid morlocDeps installedSelfHash installPath installSource reason installTime =
  jsonObj
    [ ("kind", jsonStr "module")
    , ("name", jsonStr (midName mid))
    , ("library", jsonStr (midLibrary mid))
    , ("key", jsonStr (moduleKey mid))
    , ("version", jsonStr (packageVersion meta))
    -- The module's declared compiler-version constraint (null = unconstrained)
    -- and the compiler that performed this install. Let the manager gate a
    -- morloc-version bump without invoking the compiler.
    , ("morloc_version", maybe jsonNull jsonStr (packageMorlocVersion meta))
    , ("built_with_morloc", jsonStr (MT.pack Version.versionStr))
    , ("synopsis", jsonStr (packageSynopsis meta))
    , ("author", jsonStr (packageAuthor meta))
    , ("license", jsonStr (packageLicense meta))
    , ("homepage", jsonStr (packageHomepage meta))
    ,
      ( "morloc_dependencies"
      , jsonArr
          [ jsonObj $
              [("name", jsonStr d)] ++
              maybe [] (\h -> [("git_hash", jsonStr h)]) mh
          | (d, mh) <- morlocDeps
          ]
      )
    , ("installed_hash", maybe jsonNull jsonStr installedSelfHash)
    , ("install_path", jsonStr (MT.pack installPath))
    , ("install_source", jsonStr installSource)
    , ("install_reason", jsonStr (reasonText reason))
    , ("install_time", jsonInt installTime)
    ]
  where
    reasonText ExplicitInstall = "explicit"
    reasonText AutoDependency = "auto"

{- | The installed modules a package imports (PKG-8), by module key: those
imported by its entry file and by every local module the entry file reaches,
found by a lightweight text scan, not the full parser. A local import @.a.b@
is the file @a/b.loc@ or @a/b/main.loc@ under the entry file's directory.
-}
extractMorlocDeps :: FilePath -> IO [Text]
extractMorlocDeps entry = go Set.empty [entry] []
  where
    root = MS.takeDirectory entry
    go _ [] acc = return (unique (reverse acc))
    go seen (f : fs) acc
      | Set.member f seen = go seen fs acc
      | otherwise = do
          exists <- doesFileExist f
          if not exists
            then go (Set.insert f seen) fs acc
            else do
              content <- TIO.readFile f
              let names = concatMap importName (stripLocComments (MT.lines content))
                  locals = [n | n <- names, "." `MT.isPrefixOf` n]
                  installed = [k | n <- names, not ("." `MT.isPrefixOf` n), Right (mid, _) <- [parseModuleKey n], let k = moduleKey mid]
              localFiles <- concat <$> mapM localFile locals
              go (Set.insert f seen) (fs <> localFiles) (reverse installed <> acc)
    localFile n = do
      let parts = map MT.unpack (MT.splitOn "." (MT.drop 1 n))
          candidates =
            [ MS.joinPath (root : init parts <> [last parts <> ".loc"])
            , MS.joinPath (root : parts <> ["main.loc"])
            ]
      if null parts then return [] else filterM doesFileExist candidates
    importName ln = case MT.stripPrefix "import " (MT.stripStart ln) of
      Nothing -> []
      Just rest ->
        let n = MT.strip (MT.takeWhile (\c -> c /= '(' && c /= ' ') rest)
         in [n | not (MT.null n)]

-- | Line-based comment stripper for .loc files. Drops `-- to EOL` and
-- `{- ... -}` block-comment lines. Lifted out of extractMorlocDeps so
-- the module-header scanner can reuse it.
stripLocComments :: [Text] -> [Text]
stripLocComments = go False
  where
    go _ [] = []
    go True (l : ls)
      | MT.isInfixOf "-}" l = go False ls
      | otherwise = go True ls
    go False (l : ls)
      | MT.isPrefixOf "--" (MT.stripStart l) = go False ls
      | MT.isPrefixOf "{-" (MT.stripStart l) = go True ls
      | otherwise = l : go False ls

-- | Scan a .loc file for every named `module <name> (...)` declaration.
-- Anonymous declarations (`module ( ... )`) are intentionally skipped --
-- they mark auxiliary files used via relative `import .foo` and are not
-- top-level installable modules. The scan is a lightweight line-based
-- pass (matching extractMorlocDeps's precedent); it is not a full
-- parser, so a multi-line `module` declaration would be missed --
-- which is fine, because such files are not idiomatic.
extractNamedModuleDecls :: FilePath -> IO [Text]
extractNamedModuleDecls path = do
  content <- TIO.readFile path
  let ls = MT.lines content
  return $ mapMaybe extractName (stripLocComments ls)
  where
    extractName :: Text -> Maybe Text
    extractName ln =
      let stripped = MT.stripStart ln
       in case MT.stripPrefix "module" stripped of
            Nothing -> Nothing
            Just rest ->
              -- The `module` token must be followed by whitespace,
              -- else it is the prefix of some longer identifier.
              case MT.uncons rest of
                Just (c, after) | DC.isSpace c ->
                  let nameStart = MT.stripStart after
                   in if MT.isPrefixOf "(" nameStart
                        then Nothing  -- anonymous: no name to harvest
                        else
                          let name = MT.takeWhile isModNameChar nameStart
                           in if MT.null name then Nothing else Just name
                _ -> Nothing
    isModNameChar :: Char -> Bool
    isModNameChar c = DC.isAlphaNum c || c == '-'

-- | Verify the installed module's declared module name (in its entry-point
-- .loc file) matches an explicitly-supplied expected name rather than the
-- directory's basename -- so the fetched content can be validated in a temp
-- dir (whose basename is @<name>.partial@) before it is swapped into place.
-- Throws IOError on mismatch / missing entry / no-named-module /
-- multiple-named-modules. Caller is responsible for cleanup-on-throw (use
-- within onException).
validateModuleNameMatches :: Text -> FilePath -> IO ()
validateModuleNameMatches dirName dir = do
  entryResult <- findMainLocFile dir (MT.unpack dirName)
  entryPath <- case entryResult of
    Just p -> return p
    Nothing -> ioError . userError $
      "no entry file: a module's entry is main.loc or " <> MT.unpack dirName <> ".loc"
  declared <- extractNamedModuleDecls entryPath
  let entryFile = MT.pack (MS.takeFileName entryPath)
  case declared of
    names | dirName `elem` names -> return ()
    [name] ->
          ioError . userError $
            "declared module name '" <> MT.unpack name <>
            "' in " <> MT.unpack entryFile <>
            " does not match the package name '" <>
            MT.unpack dirName <>
            "' in package.yaml; make them agree."
    [] ->
      ioError . userError $
        "no named morloc module found in " <> MT.unpack entryFile <>
        ": all declarations are anonymous. Add a name to the top-level " <>
        "`module` header (e.g. `module " <> MT.unpack dirName <> " (...)`)."
    multiple ->
      ioError . userError $
        "no module named '" <> MT.unpack dirName <> "' is declared in " <> MT.unpack entryFile <>
        " (it declares " <> MT.unpack (MT.intercalate ", " multiple) <> ")"

-- {{{ parse module source

type Parser = Parsec Text ()

decimal :: Parser Int
decimal = read <$> many1 digit

data RefForm = RefHash | RefBranch | RefVersion

-- codeberg:weena/calendar@version:1.0.0
-- --------
parseSrcForm :: Parser RemoteSource
parseSrcForm = do
  remote <-
    try (string "github" >> return RemoteGithub)
      <|> try (string "gitlab" >> return RemoteGitlab)
      <|> try (string "bitbucket" >> return RemoteBitbucket)
      <|> try (string "codeberg" >> return RemoteCodeberg)
      <|> (string "azure" >> return RemoteAzure)
  _ <- char ':'
  return remote

parseModuleSegment :: Parser Text
parseModuleSegment = do
  firstChar <- alphaNum
  rest <- many (alphaNum <|> char '-')
  case rest of
    [] -> return (MT.pack [firstChar])
    _ | last rest == '-' -> fail "Module name cannot end with a dash"
      | otherwise -> return (MT.pack (firstChar : rest))

-- codeberg:weena/calendar@version:1.0.0
--                         -------------
parseRef :: Parser GitSnapshotSelector
parseRef = do
  char '@'
  mayForm <- optional (try parseRefForm)
  parseRefStr mayForm

-- codeberg:weena/calendar@version:1.0.0
--                         -------
parseRefForm :: Parser RefForm
parseRefForm = do
  form <-
    try (string "hash" >> return RefHash)
      <|> try (string "branch" >> return RefBranch)
      <|> try (string "version" >> return RefVersion)
      <|> try (string "tag" >> return RefVersion) -- same diff
  char ':'
  return form

-- codeberg:weena/calendar@version:1.0.0
--                                 -----
parseRefStr :: Maybe RefForm -> Parser GitSnapshotSelector
parseRefStr Nothing =
  try parseHash
    <|> try parseVersion
    <|> try parseBranch
parseRefStr (Just RefHash) = parseHash
parseRefStr (Just RefVersion) = parseVersion
parseRefStr (Just RefBranch) = parseBranch

-- match hexadecimal characters of 7 characters or more
parseHash :: Parser GitSnapshotSelector
parseHash = do
  hash <- MT.pack <$> many1 (satisfy isHexDigit)
  if MT.length hash >= 7
    then return $ CommitHash hash
    else fail "Hash must be at least 7 characters"
  where
    isHexDigit c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- match semantic version (with option of omitting patch, so v1.0 is legal)
parseVersion :: Parser GitSnapshotSelector
parseVersion = do
  version <- versionParser
  return $ ReleaseTag version
  where
    versionParser = do
      -- Optional 'v' prefix
      v <- optional (MT.pack <$> string "v")

      -- Parse major.minor
      major <- MT.show' <$> decimal
      _ <- char '.'
      minor <- MT.show' <$> decimal

      -- Optional .patch
      patchMay <- optional . try $ do
        _ <- char '.'
        MT.show' <$> decimal

      -- Optional pre-release (after '-')
      preRelease <- optional . try $ do
        _ <- char '-'
        MT.pack <$> many1 (satisfy (\c -> DC.isAlphaNum c || c == '.'))

      -- Optional build metadata (after '+')
      buildMeta <- optional . try $ do
        _ <- char '+'
        MT.pack <$> many1 (satisfy (\c -> DC.isAlphaNum c || c == '.'))

      -- Reconstruct the full version string
      return $
        mconcat
          [ fromMaybe "" v
          , major
          , "."
          , minor
          , maybe "" ("." <>) patchMay
          , maybe "" ("-" <>) preRelease
          , maybe "" ("+" <>) buildMeta
          ]

{- | Parse a legal git branch name according to git-check-ref-format

Git reference naming rules (from git-check-ref-format man page):
1. Cannot begin or end with slash '/'
2. Cannot contain two consecutive dots '..'
3. Cannot contain ASCII control characters (< 0x20), space, ~, ^, :, ?, *, [
4. Cannot end with '.lock'
5. Cannot end with a dot '.'
6. Cannot contain a backslash '\'
7. Cannot contain '@{' sequence (reflog syntax)
8. Cannot be a single '@' character
9. Components between slashes cannot begin with a dot '.'
10. Cannot contain multiple consecutive slashes '//'

Current implementation deviations from spec:
- Missing: check for '@{' sequence (reflog syntax - rule 7)
- Missing: check for '@' as sole character (rule 8)
- Missing: check that components don't start with '.' (rule 9)
- Missing: check for consecutive slashes '//' (rule 10)
- Missing: check for ASCII control characters (< 0x20)
- Incomplete: allows '@' freely, but spec restricts it in certain contexts
-}
parseBranch :: Parser GitSnapshotSelector
parseBranch = do
  branch <- MT.pack <$> many1 (satisfy isBranchChar)

  if isValidBranchName branch
    then return $ LatestOnBranch branch
    else fail $ "Invalid git branch name: " ++ MT.unpack branch
  where
    -- Characters allowed in branch names
    -- Note: We're permissive in parsing, strict in validation
    isBranchChar c =
      c > '\x1F' -- No ASCII control characters (0x00-0x1F)
        && c /= ' '
        && c /= '~'
        && c /= '^'
        && c /= ':'
        && c /= '?'
        && c /= '*'
        && c /= '['
        && c /= '\\'
        && c /= '\DEL' -- Also exclude DEL (0x7F)

    -- Comprehensive validation according to git-check-ref-format
    isValidBranchName branchName =
      not (MT.null branchName) -- Must have content
        && branchName /= "@" -- Cannot be just '@'
        && not (MT.isPrefixOf "/" branchName) -- Cannot start with /
        && not (MT.isSuffixOf "/" branchName) -- Cannot end with /
        && not (MT.isSuffixOf "." branchName) -- Cannot end with .
        && not (MT.isSuffixOf ".lock" branchName) -- Cannot end with .lock
        && not (".." `MT.isInfixOf` branchName) -- No consecutive dots
        && not ("@{" `MT.isInfixOf` branchName) -- No reflog syntax
        && not ("//" `MT.isInfixOf` branchName) -- No consecutive slashes
        && not (hasComponentStartingWithDot branchName) -- Components can't start with .
        && not (MT.any isInvalidChar branchName) -- Final safety check

    -- Check if any path component starts with a dot
    hasComponentStartingWithDot txt =
      let components = MT.splitOn "/" txt
       in any (MT.isPrefixOf ".") components

    -- Characters that should never appear (belt-and-suspenders check)
    isInvalidChar c =
      c <= '\x1F' -- Control characters
        || c == '\DEL'
        || c `elem` (" ~^:?*[\\" :: String)

-- }}}

-- {{{ install from module source (IO-level helpers)

-- | The hash an install records: the commit fetched, written as the pin
-- when the pin abbreviates it. A copy of a working tree names no commit and
-- records none (PKG-24).
recordedHash :: Maybe Text -> Maybe Text -> Maybe Text
recordedHash (Just e) (Just f)
  | not (MT.null e) && MT.toLower e `MT.isPrefixOf` MT.toLower f = Just e
recordedHash _ f = f

shortHash :: Text -> Text
shortHash = MT.take 8

pinnedByText :: Pin -> MDoc
pinnedByText p = case pinnedBy p of
  BySnapshot -> "the environment's snapshot"
  ByPackage k -> pretty k

pinText :: Pin -> MDoc
pinText p = "commit" <+> pretty (shortHash (pinnedHash p)) <+> "pinned by" <+> pinnedByText p

-- | What an install is about to do, given the directory of a local source
-- (PKG-25).
sourceMessage :: Text -> MDoc -> Maybe Pin -> ModuleSource -> MDoc
sourceMessage key here pin source = case source of
  ModuleSourceLocal _ Nothing -> "Copying" <+> what <+> "from" <+> here <+> "(working tree)"
  ModuleSourceLocal _ (Just ref) -> "Cloning" <+> what <+> "from" <+> here <+> at ref
  ModuleSourceRemoteGit r ->
    "Fetching" <+> what <+> "from"
      <+> pretty (getBaseUrl (gitRemoteSource r)) <> "/" <> pretty (gitUsername r) <> "/" <> pretty (gitReponame r)
      <+> at (gitReference r)
  where
    what = "module" <+> squotes (pretty key)
    at LatestDefaultBranch = "(latest)"
    at (LatestOnBranch b) = "at branch" <+> pretty b
    at (ReleaseTag t) = "at version" <+> pretty t
    at (CommitHash h) =
      "at" <+> pretty (shortHash h) <> case pin of
        Just p | hashEq h (pinnedHash p) -> " " <> parens ("pinned by" <+> pinnedByText p)
        _ -> mempty

-- | The directory a local install string names.
localSourceDir :: Text -> IO FilePath
localSourceDir = MS.makeAbsolute . MS.dropTrailingPathSeparator . MT.unpack

-- | The commit checked out in a clone.
cloneHead :: FilePath -> IO Text
cloneHead dir = do
  (ec, out, err) <- readCreateProcessWithExitCode (proc "git" ["-C", dir, "rev-parse", "HEAD"]) ""
  case ec of
    ExitSuccess -> return (MT.strip (MT.pack out))
    ExitFailure _ -> ioError . userError $ "cannot read the commit of " ++ dir ++ ": " ++ err

-- | Install from a local source (pure IO, no MorlocMonad); returns the
-- commit installed, or Nothing for a copy of a working tree.
installLocalIO ::
  FilePath -> Maybe GitSnapshotSelector -> Text -> IO (Maybe Text)
installLocalIO targetDir maySelector modulePath = do
  sourceDir <- localSourceDir modulePath

  sourceExists <- doesDirectoryExist sourceDir
  unless sourceExists $
    ioError $ userError $
      "Source directory does not exist: " ++ sourceDir

  -- a directory in a clone, a file in a worktree or a submodule
  isGitRepo <- doesPathExist (sourceDir </> ".git")

  case maySelector of
    Just _ | not isGitRepo ->
      ioError $ userError $
        "a ref was given for " ++ sourceDir ++ ", which is not the root of a git repository;"
          ++ " install the directory without the ref to copy it as it is"
    _ -> installLocalGitRepoIO sourceDir targetDir (fromMaybe LatestDefaultBranch maySelector)

installLocalGitRepoIO :: FilePath -> FilePath -> GitSnapshotSelector -> IO (Maybe Text)
installLocalGitRepoIO sourceDir targetDir selector = case selector of
  LatestDefaultBranch ->
    -- Copy the working tree, filtering out .git and ignored files
    Install.copyAllFiltered sourceDir targetDir >> return Nothing
  LatestOnBranch branch ->
    cloneAt ["checkout", "-q", "-B", MT.unpack branch, "refs/remotes/origin/" ++ MT.unpack branch]
  CommitHash hash -> cloneAt ["checkout", "--detach", MT.unpack hash]
  ReleaseTag tag -> cloneAt ["checkout", "refs/tags/" ++ MT.unpack tag]
  where
    cloneAt checkout = do
      runGit ["clone", "-q", sourceDir, targetDir]
      runGit (["-C", targetDir] ++ checkout)
      h <- cloneHead targetDir
      Install.cleanIgnoredFiles targetDir
      return (Just h)

-- | Run git with its output captured and its credential prompts disabled, so
-- that a fetch either succeeds with what the environment's credential
-- helpers give or fails. A failure is an IOException holding git's stderr.
runGit :: [String] -> IO ()
runGit args = do
  baseEnv <- getEnvironment
  let quiet = [("GIT_TERMINAL_PROMPT", "0"), ("GCM_INTERACTIVE", "never")]
      env' = quiet ++ filter ((`notElem` map fst quiet) . fst) baseEnv
  (ec, _, err) <- readCreateProcessWithExitCode ((proc "git" args) {env = Just env'}) ""
  case ec of
    ExitSuccess -> return ()
    ExitFailure c ->
      ioError . userError $ unwords ("git" : args) ++ " (exit " ++ show c ++ "):\n" ++ MT.unpack (MT.strip (MT.pack err))

-- | Install from a remote git source (pure IO)
installRemoteIO :: GitProtocol -> FilePath -> GitRemote -> IO (Maybe Text)
installRemoteIO gitprot targetDir remote = do
  let gitUrl = buildGitUrl gitprot remote
  runGit ["clone", "-q", gitUrl, targetDir] `catch` \(e :: IOException) ->
    if isUserError e
      then ioError . userError $
        "no repository at " ++ gitUrl ++ " can be read without a password prompt: it may not exist,"
          ++ " or it may be private with no git credential helper for it\n" ++ ioeGetErrorString e
      else ioError e
  checkoutRefIO targetDir (gitReference remote)
  h <- cloneHead targetDir
  Install.cleanIgnoredFiles targetDir
  return (Just h)

-- | Build a git URL from protocol and remote info
buildGitUrl :: GitProtocol -> GitRemote -> String
buildGitUrl protocol remote =
  let username = MT.unpack $ gitUsername remote
      reponame = MT.unpack $ gitReponame remote
      source = gitRemoteSource remote
      baseUrl = getBaseUrl source
   in case protocol of
        HttpsProtocol -> "https://" ++ baseUrl ++ "/" ++ username ++ "/" ++ reponame
        SshProtocol -> "git@" ++ baseUrl ++ ":" ++ username ++ "/" ++ reponame ++ ".git"

-- | Get base URL for each remote source
getBaseUrl :: RemoteSource -> String
getBaseUrl RemoteGithub = "github.com"
getBaseUrl RemoteGitlab = "gitlab.com"
getBaseUrl RemoteBitbucket = "bitbucket.org"
getBaseUrl RemoteCodeberg = "codeberg.org"
getBaseUrl RemoteAzure = "dev.azure.com"

-- | Checkout a specific git reference (pure IO)
checkoutRefIO :: FilePath -> GitSnapshotSelector -> IO ()
checkoutRefIO targetDir selector =
  let gitQuiet args = runGit (["-c", "advice.detachedHead=false", "-C", targetDir] ++ args)
   in case selector of
        LatestDefaultBranch -> return ()
        LatestOnBranch branch -> do
          gitQuiet ["checkout", MT.unpack branch]
          gitQuiet ["pull"]
        CommitHash hash ->
          gitQuiet ["checkout", MT.unpack hash]
        ReleaseTag tag ->
          gitQuiet ["checkout", "tags/" ++ MT.unpack tag]

-- }}}

-- | The package.yaml that @morloc new@ writes for a module named @name@.
newPackageYaml :: String -> String
newPackageYaml name =
  unlines
    [ "name: " ++ name
    , "# A local package is installed only from its directory; give your GitHub"
    , "# name as the library to share it."
    , "library: local"
    , "version: 0.1.0"
    , "homepage: null"
    , "synopsis: null"
    , "description: null"
    , "category: null"
    , "license: MIT"
    , "author: null"
    , "maintainer: null"
    , "github: null"
    , "bug-reports: null"
    , "# Uncomment to restrict which files are copied during install."
    , "# By default, all files are included (filtered by .morlocignore)."
    , "# include:"
    , "#   - \"*.py\""
    , "#   - \"src/\""
    ]
