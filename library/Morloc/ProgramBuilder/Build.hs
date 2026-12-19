{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Build
Description : Compile pool source files and assemble the final executable
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Orchestrates the @morloc make@ build step: writes @manifest.json@ and the
per-language pool sources into a staging directory, compiles the pools with
the appropriate language toolchain, then atomically swaps the staging tree
into the final @<key>-build@ directory. Finally it writes the thin shell
launcher wrappers that point at the built @manifest.json@.
-}
module Morloc.ProgramBuilder.Build
  ( buildProgram
  , BuildDirs (..)
  , resolveBuildDirs
  , ensureStagingDir
  , stagingPoolsDir
  , stagedExposeDir
  , requireStrictToolchain
  , discardStagingDir
  , withStagingCleanup
  , swapIn
  , sweepStaging
  , registrationFile
  , removeFromEnvironment
  , registeredPrograms
  ) where

import qualified Morloc.Env as Env
import Control.Exception (IOException, SomeException, try)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified GHC.Foreign as GF
import GHC.IO.Encoding (getFileSystemEncoding)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Module as Mod
import qualified Morloc.ProgramBuilder.Install as Install
import Morloc.ProgramBuilder.Atomic (exchangeDirs, holdLock, lockIsFree, releaseLock, withInheritedFlock)
import System.Posix.Signals (signalProcess)
import Control.Monad.Except (catchError, throwError)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Morloc.Config as MC
import qualified Morloc.Language as ML
import Morloc.Data.Doc ((<+>), line, vsep, pretty, render, squotes)
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import qualified Morloc.Build.CargoLock as CL
import Morloc.CodeGenerator.SystemConfig (Mismatch (..), installedRuntimeMismatches, strictToolchainError)
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.Namespace.Expr (BuildConfig (..), Source (..))
import Morloc.ProgramBuilder.Install (matchGlob)
import Morloc.ProgramBuilder.Paths (buildDirName, buildMarker)
import qualified Morloc.System as MS
import qualified System.Directory as SD
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName)
import Foreign.C.Error (Errno (..), eINVAL, eNOSYS, eNOTSUP, eOPNOTSUPP, eXDEV)
import GHC.IO.Exception (IOException (ioe_errno))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError, ioeGetFileName, isDoesNotExistError)
import System.Process
  ( CreateProcess (env, std_out)
  , StdStream (CreatePipe, Inherit)
  , callProcess
  , createProcess
  , getCurrentPid
  , proc
  , readCreateProcessWithExitCode
  , waitForProcess
  )

-- | The build layout, resolved once by 'resolveBuildDirs'.
data BuildDirs = BuildDirs
  { bdKey :: String
  -- ^ directory identity: the launcher name and the @<key>@ of @<key>-build@
  , bdRoot :: Path
  -- ^ the source/install ROOT (see 'stateBuildRoot')
  , bdBuildDir :: Path
  -- ^ @root </> <key>-build@ (see 'stateInstallDir')
  }

-- | Resolve the build layout, caching it in 'stateBuildRoot' /
-- 'stateInstallDir' so every consumer (the nexus manifest, the staging tree,
-- guest-language artifacts) agrees on one location.
--
-- Directory identity: for @make@ it is the build key (--name / -o / source
-- basename), so several sources built in one working directory get distinct
-- <key>-build dirs. For a real install it is the MODULE name: the source file
-- (conventionally main.loc) is not the program's identity, so exe/<module>,
-- its nested <module>-build, and the bin launcher share that one name. Eval is
-- the exception: its module is a synthetic "main" (an anonymous expression has
-- no declaration), so its identity is the build key -- the --save name, else
-- the ephemeral "eval" -- NOT the module, or every --save would collide on
-- exe/main. Both modes nest the build dir one level below its root, so a
-- pool's sources are always at ../../.. .
--
-- The root is the source/install ROOT: exe/<module> for install (a mirror of
-- the working directory), the working directory (or --build-dir) for make.
resolveBuildDirs :: MorlocMonad BuildDirs
resolveBuildDirs = do
  st <- MM.get
  config <- MM.ask
  programName <- MM.getModuleName
  programKey <- MM.getProgramKey
  let dirKey = if stateInstall st && not (stateEvalMode st) then programName else programKey
  case (stateBuildRoot st, stateInstallDir st) of
    (Just root, Just buildDir) -> return (BuildDirs dirKey root buildDir)
    _ -> do
      root <-
        if stateInstall st
          then return (MC.exeDir config </> dirKey)
          else do
            cwd <- liftIO SD.getCurrentDirectory
            liftIO $ SD.makeAbsolute (fromMaybe cwd (stateBuildParentDir st))
      let buildDir = root </> buildDirName dirKey
      MM.modify' (\s -> s {stateInstallDir = Just buildDir, stateBuildRoot = Just root})
      return (BuildDirs dirKey root buildDir)

-- | The unit 'buildProgram' atomically swaps into place. For install it is the
-- ROOT (exe/<key>): swapping it wholesale means a --force reinstall replaces
-- stale mirrored sources too, not just the nested build. @make@ owns only
-- <key>-build and must never swap the working directory.
swapTargetOf :: MorlocMonad Path
swapTargetOf = do
  dirs <- resolveBuildDirs
  isInstall <- MM.gets stateInstall
  return (if isInstall then bdRoot dirs else bdBuildDir dirs)

-- | The staging directory the build assembles in, created (with its marker) on
-- first call and cached in 'stateStagingDir'. Returns @(staging, dst)@: the
-- staging root, and the directory inside it where the manifest + pools tree
-- lands -- the staging root itself for make (= <key>-build), or the nested
-- <key>-build/ under it for install (whose root also holds the source mirror
-- that installProgram lands post-swap). Staging is a sibling of the swap
-- target (same parent) so the final rename is atomic; a crash mid-build leaves
-- the previous good build untouched.
--
-- A pass that runs before 'buildProgram' but must land artifacts in the build
-- tree (a guest language's compiled objects) calls this and writes under
-- @dst@; the build then finds the directory already prepared.
ensureStagingDir :: MorlocMonad (Path, Path)
ensureStagingDir = do
  swapTarget <- swapTargetOf
  mStaging <- MM.gets stateStagingDir
  staging <- case mStaging of
    Just s -> return s
    Nothing -> do
      pid <- liftIO getCurrentPid
      let staging = swapTarget <> ".tmp." <> show pid
      liftIO $ SD.createDirectoryIfMissing True (takeDirectory swapTarget)
      liftIO $ sweepStaging swapTarget
      lock <- liftIO $ holdLock (staging <> ".lock")
      MM.modify' (\s -> s {stateStagingLock = Just lock})
      liftIO $ removeDirIfExists staging
      liftIO $ SD.createDirectoryIfMissing True staging
      liftIO $ MT.writeFile (staging </> buildMarker) ""
      MM.modify' (\s -> s {stateStagingDir = Just staging})
      return staging
  dst <- stagingDst staging
  liftIO $ SD.createDirectoryIfMissing True dst
  return (staging, dst)

-- | Where the manifest + pools tree lands inside a staging root.
stagingDst :: Path -> MorlocMonad Path
stagingDst staging = do
  buildDir <- bdBuildDir <$> resolveBuildDirs
  isInstall <- MM.gets stateInstall
  return (if isInstall then staging </> takeFileName buildDir else staging)

-- | The @pools/@ directory of the staging tree, if one has been created.
-- Reads state only: nothing is created.
stagingPoolsDir :: MorlocMonad (Maybe Path)
stagingPoolsDir = do
  mStaging <- MM.gets stateStagingDir
  case mStaging of
    Nothing -> return Nothing
    Just staging -> Just . (</> "pools") <$> stagingDst staging

-- | The build's @expose/@ directory in the staging tree (PKG-23). Pools
-- compile with the staging tree as their working directory, so their
-- flags name it by the relative path @expose@.
stagedExposeDir :: MorlocMonad Path
stagedExposeDir = (</> "expose") . snd <$> ensureStagingDir

-- | Remove the staging directory, if one was created, and forget it. Called
-- on every failure path so an aborted build never leaves a @.tmp.<pid>@ tree
-- beside the program.
discardStagingDir :: MorlocMonad ()
discardStagingDir = do
  mStaging <- MM.gets stateStagingDir
  case mStaging of
    Nothing -> return ()
    Just staging -> do
      liftIO $ removeDirIfExists staging
      releaseStaging staging

-- | Forget the staging directory once it is published or removed, and
-- give up its lock.
releaseStaging :: Path -> MorlocMonad ()
releaseStaging staging = do
  mLock <- MM.gets stateStagingLock
  liftIO $ mapM_ releaseLock mLock
  liftIO $ SD.removePathForcibly (staging <> ".lock")
  MM.modify' (\s -> s {stateStagingDir = Nothing, stateStagingLock = Nothing})

-- | Remove the staging directories beside @swapTarget@ whose builds are
-- gone: their sibling lock is free, or, for one with no lock, its process
-- is not running. Only directories carrying the build marker are removed.
sweepStaging :: FilePath -> IO ()
sweepStaging swapTarget = do
  let parent = takeDirectory swapTarget
      prefix = takeFileName swapTarget <> ".tmp."
  entries <- SD.listDirectory parent `catchIOError` \_ -> return []
  forM_ [e | e <- entries, prefix `isPrefixOf` e] $ \e -> do
    let path = parent </> e
    (`catchIOError` \_ -> return ()) $
      if ".lock" `isSuffixOf` e
        then do
          let dir = take (length path - length (".lock" :: String)) path
          orphan <- not <$> SD.doesDirectoryExist dir
          free <- lockIsFree path
          when (orphan && free) $ SD.removeFile path
        else do
          marked <- SD.doesFileExist (path </> buildMarker)
          hasLock <- SD.doesFileExist (path <> ".lock")
          dead <-
            if hasLock
              then lockIsFree (path <> ".lock")
              else case reads (drop (length prefix) e) of
                [(pid, "")] -> not <$> processRunning pid
                _ -> return False
          when (marked && dead) $ do
            SD.removeDirectoryRecursive path
            SD.removePathForcibly (path <> ".lock")
  where
    processRunning :: Int -> IO Bool
    processRunning pid = (signalProcess 0 (fromIntegral pid) >> return True) `catchIOError` \e ->
      return (not (isDoesNotExistError e))

-- | Run an action, discarding the staging directory if it fails.
withStagingCleanup :: MorlocMonad a -> MorlocMonad a
withStagingCleanup action = action `catchError` \e -> discardStagingDir >> throwError e

buildProgram :: (Script, [WrapperFile], [Script]) -> MorlocMonad ()
buildProgram (manifest, wrappers, pools) = do
  isInstall <- MM.gets stateInstall
  force <- MM.gets stateInstallForce
  swapTarget <- swapTargetOf
  origDir <- liftIO SD.getCurrentDirectory

  forM_ wrappers $ \(WrapperFile path _) -> do
    isDir <- liftIO $ SD.doesDirectoryExist path
    when isDir . MM.throwRejected . pretty $
      "Cannot write the launcher '" <> path <> "': a directory of that name already exists. "
        <> "Choose a different output name with --cli-out/-o, or remove the directory."

  -- Resolve the project root while the working directory is still the one it was
  -- parsed relative to. 'stateProjectRoot' is the entry file's directory as typed,
  -- so `morloc make main.loc` makes it "."; resolved after the chdir below it would
  -- name the staging directory instead of the project.
  mProjectRoot <- MM.gets stateProjectRoot
  projectRoot <- liftIO $ SD.makeAbsolute (fromMaybe "." mProjectRoot)
  mEntry <- MM.gets stateEntryFile
  source <- liftIO $ maybe (return "<expression>") SD.canonicalizePath mEntry

  emitOnly <- liftIO (Env.lookupFlag Env.testEmitOnly False)
  when (isInstall && emitOnly) . MM.throwRejected $
    "MORLOC_TEST_EMIT_ONLY writes pool sources without compiling them, so it cannot install a program."

  ( do
      -- Install-mode guard: refuse to clobber a populated install root without
      -- --force, so a failed reinstall can never destroy an existing program
      -- before its bin/ entry is checked.
      when isInstall $ do
        dirExists <- liftIO $ SD.doesDirectoryExist swapTarget
        when dirExists $ do
          contents <- liftIO $ SD.listDirectory swapTarget
          when (not (null contents) && not force) $
            MM.throwFailed $ "Install directory already exists: " <> pretty swapTarget
              <> ". Use --force to overwrite."
        isEval <- MM.gets stateEvalMode
        config <- MM.ask
        let binPath = MC.configHome config </> "bin" </> takeFileName swapTarget
        binTaken <- liftIO $ SD.doesFileExist binPath
        when (binTaken && not force && not isEval) $
          MM.throwFailed $ "'" <> pretty (takeFileName swapTarget) <> "' is already installed at "
            <> pretty binPath <> ". Use --force to overwrite."
      (staging, dst) <- ensureStagingDir
      liftIO $ SD.setCurrentDirectory dst
      plan <- buildAll emitOnly projectRoot staging source (manifest : pools)
      liftIO $ SD.setCurrentDirectory origDir
      when isInstall $ mirrorInstall projectRoot staging
      publish plan staging swapTarget
      releaseStaging staging
    ) `catchError` \e -> do
      liftIO $ SD.setCurrentDirectory origDir
      discardStagingDir
      throwError e

  -- Launcher wrappers land at their absolute targets (the root: CWD for make,
  -- exe/<key> for install) and are made executable. Under
  -- MORLOC_TEST_EMIT_ONLY no pool is compiled and no launcher is written.
  unless emitOnly . liftIO $ mapM_ writeWrapper wrappers
  where
    -- Land every pool's source files on disk BEFORE running any make
    -- commands. If one pool's compile fails, the other pools' sources
    -- still exist on disk for inspection. Without this split, a make
    -- failure in an earlier pool aborts the mapM_ before later pools'
    -- files ever get written. Between the two, provision the program's
    -- declared dependencies (a no-op outside a managed environment), so the
    -- pool compiles find the required headers/libraries/interpreters.
    -- The toolchain checks run once each, before any pool compiles.
    buildAll emitOnly projectRoot staging source ss = do
      mapM_ writeScript ss
      if emitOnly then return HookNone else compileAll projectRoot staging source ss
    compileAll projectRoot staging source ss = do
      plan <- syncEnvDeps projectRoot staging source
      requireInstalledRuntime (Set.toList (Set.fromList (map scriptLang ss)))
      checkToolBins
      mapM_ requireStrictToolchain (Set.toList (Set.fromList [k | s <- ss, SysRequireToolchain k <- scriptMake s]))
      mapM_ runMakes ss
      verifyBuild plan
      return plan

-- | PKG-16: every executable a tool-deps entry names resolves, in the
-- environment's bin directory when managed and on PATH otherwise.
checkToolBins :: MorlocMonad ()
checkToolBins = do
  metas <- MM.gets statePackageMeta
  prefix <- MM.gets stateEnvPrefix
  let wanted = unique [(name, b) | m <- metas, (name, bs) <- Map.toList (packageToolBins m), b <- bs]
      found b = case prefix of
        Just p -> do
          let f = p </> "bin" </> b
          isFile <- SD.doesFileExist f
          if isFile then SD.executable <$> SD.getPermissions f else return False
        Nothing -> isJust <$> SD.findExecutable b
      place = maybe "on PATH" (\p -> "in " <> pretty (p </> "bin")) prefix
  missing <- liftIO $ filterM (fmap not . found . MT.unpack . snd) wanted
  case missing of
    [] -> return ()
    ws ->
      MM.throwFailed . vsep $
        [ "tool dependency '" <> pretty name <> "' names the executable '" <> pretty b <> "', which is not" <+> place
        | (name, b) <- ws
        ]

-- | The build hook (@_MORLOC_BUILD_HOOK@) and this compiler's path, which the
-- hook's reverse @morloc lang-support@ call runs (as @_MORLOC_BIN@).
data Hook = Hook FilePath FilePath

-- | What the build owes the hook once its pools are compiled (IFC-12).
data HookPlan
  = HookNone
  | HookVerify Hook String FilePath
  -- ^ an unregistered build: the program name and the snapshot to recheck
  | HookPublish Hook FilePath String String
  -- ^ a registering build: the lock file, the reason and the name

hookProtocol :: String
hookProtocol = "2"

-- | The registration document a registering build publishes as its proof
-- (IFC-12), at the root of what the swap publishes.
registrationFile :: FilePath
registrationFile = ".morloc-registration.json"

-- | Check a managed environment's world for a program's declared
-- dependencies before its pools are compiled, or add them to it for a
-- registering build (DEP-15, DEP-17). Runs only when BUILDING (not eval)
-- INSIDE a managed environment (@_MORLOC_ENV@ set) a program that declares
-- dependencies or has a pool; every other case is a no-op. CWD is the
-- staging build dir, so the freshly written @envspec.json@ is at a relative
-- path; @projectRoot@ is the absolute directory local dependencies resolve
-- against, and @source@ the canonical entry file the registration names.
syncEnvDeps :: FilePath -> FilePath -> String -> MorlocMonad HookPlan
syncEnvDeps projectRoot staging source = do
  metas <- MM.gets statePackageMeta
  mKey <- MM.gets stateProgramKey
  key <- bdKey <$> resolveBuildDirs
  isEval <- MM.gets stateEvalMode
  isInstall <- MM.gets stateInstall
  register <- MM.gets stateRegister
  replace <- MM.gets stateReplace
  usesLangs <- MM.gets stateEnvSpecLangs
  mEnv <- liftIO $ Env.lookupText Env.managedEnv
  let managed = maybe False (not . null) mEnv
      needsSync = any packageHasDeps metas || not (null usesLangs)
  when (register && not managed && not isEval) . MM.throwRejected $
    "--register adds a program's dependencies to a managed environment, and"
      <+> envName Env.managedEnv <+> "is not set. Build it inside a morloc environment (mim shell)."
  case mKey of
    Just _ | managed && needsSync && not isEval -> do
      hook <- findHook
      legacy <- liftIO (isLegacyHook hook)
      when (legacy && register && not isInstall) . MM.throwRejected $
        "--register needs a build hook that speaks protocol" <+> pretty hookProtocol
          <> ", and this environment's hook predates it. Upgrade mim."
      if legacy
        then runSync hook isInstall key >> return HookNone
        else do
          let common = ["--name", key, "--source", source, "--spec", "envspec.json", "--root", projectRoot]
              prepare reason = do
                out <- hookVerb hook "prepare" (common ++ ["--reason", reason, "--out", staging </> registrationFile] ++ ["--replace" | replace])
                lock <- liftIO (decodePath (lastLine out))
                return (HookPublish hook lock reason key)
              snapshot = staging </> ".morloc-snapshot.json"
          if isInstall
            then prepare "install"
            else
              if register
                then prepare "register"
                else do
                  answer <- hookVerb hook "check" (common ++ ["--snapshot-out", snapshot])
                  case BC.unpack (lastLine answer) of
                    "register" -> prepare "register"
                    "build" -> return (HookVerify hook key snapshot)
                    other -> MM.throwFailed $ "the build hook answered" <+> squotes (pretty other) <> ", which this compiler does not know."
    _ -> return HookNone
  where
    packageHasDeps pm =
      not (Map.null (packagePyDeps pm))
        || not (Map.null (packageRDeps pm))
        || not (Map.null (packageCppDeps pm))
        || not (Map.null (packageRustDeps pm))
        || not (Map.null (packageToolDeps pm))
        || not (Map.null (packageLocalDeps pm))


    -- A hook that predates the protocol runs the build's provisioning in one
    -- call; it is recorded as before.
    runSync :: Hook -> Bool -> String -> MorlocMonad ()
    runSync hook installed key = do
      let args = ["sync", "--name", key, "--spec", "envspec.json", "--root", projectRoot] ++ ["--installed" | installed]
      result <- liftIO (runHookProcess hook args False)
      case result of
        Left e -> MM.throwFailed $ "could not run the build hook: " <> pretty (show e)
        Right (ExitSuccess, _) -> return ()
        Right (ExitFailure _, _) -> MM.throwFailed "environment dependency provisioning failed (see the output above)."

-- | The build hook. A managed environment without one cannot check or add a
-- program's dependencies, so the build stops.
findHook :: MorlocMonad Hook
findHook = do
  mhook <- liftIO $ Env.lookupPath Env.buildHook
  self <- liftIO getExecutablePath
  case mhook of
    Just hook -> return (Hook hook self)
    Nothing ->
      MM.throwFailed . vsep $
        [ envName Env.managedEnv <+> "is set, but" <+> envName Env.buildHook <+> "names no build hook, so this"
        , "program's dependencies cannot be checked against the environment. Re-provision the"
        , "environment (e.g. 'mim update --env <env>')."
        ]

-- | Whether the hook predates the protocol: it has no @hook@ subcommand.
isLegacyHook :: Hook -> IO Bool
isLegacyHook (Hook hook self) = do
  baseEnv <- getEnvironment
  r <- try (readCreateProcessWithExitCode ((proc hook ["hook", "--protocol", hookProtocol]) {env = Just (withBin self baseEnv)}) "")
  return $ case r :: Either IOException (ExitCode, String, String) of
    Right (ExitFailure 2, _, err) -> "unrecognized subcommand 'hook'" `isInfixOf` err
    _ -> False

-- | Run one verb of the hook protocol; its output (one line, or nothing)
-- is returned, and a failure stops the build after the hook said why.
hookVerb :: Hook -> String -> [String] -> MorlocMonad BS.ByteString
hookVerb hook verb args = do
  result <- liftIO (runHookProcess hook (["hook", verb, "--protocol", hookProtocol] ++ args) True)
  case result of
    Left e -> MM.throwFailed $ "could not run the build hook: " <> pretty (show e)
    Right (ExitSuccess, out) -> return out
    Right (ExitFailure _, _) -> MM.throwFailed "the environment refused this build (see the output above)."

-- | Run the hook with the terminal as its stderr, so it and the pixi it
-- spawns stream progress live; stdout is captured when asked.
runHookProcess :: Hook -> [String] -> Bool -> IO (Either IOException (ExitCode, BS.ByteString))
runHookProcess (Hook hook self) args capture = try $ do
  baseEnv <- getEnvironment
  let spec = (proc hook args) {env = Just (withBin self baseEnv), std_out = if capture then CreatePipe else Inherit}
  (_, mout, _, ph) <- createProcess spec
  out <- maybe (return BS.empty) BS.hGetContents mout
  code <- waitForProcess ph
  return (code, out)

-- | The hook's answer is its last line; programs it runs may print first.
lastLine :: BS.ByteString -> BS.ByteString
lastLine out = case filter (not . BC.all (`elem` (" \r" :: String))) (BC.lines out) of
  [] -> BS.empty
  ls -> BC.dropWhileEnd (`elem` (" \r" :: String)) (last ls)

-- | A path the hook printed, read as the filesystem names it.
decodePath :: BS.ByteString -> IO FilePath
decodePath bytes = do
  enc <- getFileSystemEncoding
  BS.useAsCStringLen bytes (GF.peekCStringLen enc)

withBin :: FilePath -> [(String, String)] -> [(String, String)]
withBin self baseEnv = (Env.varName Env.bin, self) : filter ((/= Env.varName Env.bin) . fst) baseEnv

-- | A build hook that speaks the protocol, or why there is none.
protocolHook :: IO (Either String Hook)
protocolHook = do
  managed <- maybe False (not . null) <$> Env.lookupText Env.managedEnv
  mhook <- Env.lookupPath Env.buildHook
  self <- getExecutablePath
  case mhook of
    _ | not managed -> return (Left (Env.varName Env.managedEnv <> " is not set: this is not a morloc environment."))
    Nothing -> return (Left (Env.varName Env.buildHook <> " names no build hook, so the environment cannot be read or changed."))
    Just path -> do
      let hook = Hook path self
      legacy <- isLegacyHook hook
      return $
        if legacy
          then Left ("This environment's build hook predates protocol " <> hookProtocol <> ". Upgrade mim.")
          else Right hook

-- | DEP-18: take programs out of the managed environment's world through
-- the build hook's remove verb, given its flags and names. The hook says
-- why when it refuses, and so does this when there is no hook to ask;
-- False means nothing was removed.
removeFromEnvironment :: [String] -> [String] -> IO Bool
removeFromEnvironment flags names = do
  found <- protocolHook
  case found of
    Left why -> hPutStrLn stderr why >> return False
    Right hook -> do
      r <- runHookProcess hook (["hook", "remove", "--protocol", hookProtocol] ++ flags ++ names) False
      return (either (const False) ((== ExitSuccess) . fst) r)

-- | The records of the programs registered in the managed environment
-- (IFC-12), as the hook writes them.
registeredPrograms :: IO (Either String [JSON.Value])
registeredPrograms = do
  found <- protocolHook
  case found of
    Left why -> return (Left why)
    Right hook -> do
      r <- runHookProcess hook ["hook", "registered", "--protocol", hookProtocol] True
      return $ case r of
        Right (ExitSuccess, out) ->
          maybe (Left "the build hook's list of registered programs is not JSON") Right (JSON.decodeStrict out)
        Right (ExitFailure _, _) -> Left "the environment could not list its registered programs (see the output above)."
        Left e -> Left ("could not run the build hook: " <> show e)

-- | DEP-15: an unregistered build whose environment changed while it
-- compiled may not match it.
verifyBuild :: HookPlan -> MorlocMonad ()
verifyBuild (HookVerify hook key snapshot) = do
  _ <- hookVerb hook "verify" ["--name", key, "--snapshot", snapshot]
  liftIO $ SD.removePathForcibly snapshot
verifyBuild _ = return ()

-- | Swap the staged build into place. A registering build is published under
-- the environment's lock (DEP-17): the hook checks it, the swap publishes it
-- with its registration as proof, and the hook records it.
publish :: HookPlan -> FilePath -> FilePath -> MorlocMonad ()
publish (HookPublish hook lock reason key) staging swapTarget = do
  parent <- liftIO $ SD.canonicalizePath (takeDirectory swapTarget)
  let proof = parent </> takeFileName swapTarget </> registrationFile
  result <- liftIO . try . withInheritedFlock lock $ \fd -> do
    let lockArgs = ["--lock-fd", show fd]
    checked <- runHookProcess hook (["hook", "publish-check", "--protocol", hookProtocol] ++ lockArgs
      ++ ["--registration", staging </> registrationFile, "--proof", proof]) False
    case checked of
      Right (ExitSuccess, _) -> do
        swapIn staging swapTarget
        committed <- runHookProcess hook (["hook", "publish-commit", "--protocol", hookProtocol] ++ lockArgs
          ++ ["--reason", reason, "--name", key]) False
        return (either (const False) ((== ExitSuccess) . fst) committed, True)
      _ -> return (False, False)
  case result :: Either IOException (Bool, Bool) of
    Left e -> MM.throwFailed $ "could not publish the build of" <+> squotes (pretty key) <> ":" <+> pretty (show e)
    Right (True, _) -> return ()
    Right (False, False) -> MM.throwFailed "the environment refused this build (see the output above)."
    Right (False, True) ->
      MM.throwFailed $ "the build of" <+> squotes (pretty key) <+> "is in place, but the environment did not record it (see the output above). Build it again, with --force for an install."
publish _ staging swapTarget = do
  swapped <- liftIO (try (swapIn staging swapTarget))
  case swapped :: Either IOException () of
    Right () -> return ()
    Left e -> MM.throwFailed (pretty (show e))

-- | Mirror an install's package into its staging root, so the swap publishes
-- the sources with the build.
mirrorInstall :: FilePath -> FilePath -> MorlocMonad ()
mirrorInstall projectRoot staging = do
  isEval <- MM.gets stateEvalMode
  extra <- MM.gets stateInstallIncludes
  sources <- MM.gets (concat . GMap.elems . stateSources)
  let paths = [p | Source {srcPath = Just p} <- sources]
  ships <- liftIO $ SD.doesPathExist (projectRoot </> registrationFile)
  when ships . MM.throwRejected $
    "The package at" <+> pretty projectRoot <+> "holds" <+> pretty registrationFile
      <> ", a name morloc keeps for an installed program's registration. Rename it."
  result <- liftIO . try $ do
    own <- if isEval then return Nothing else ownPackageInclude projectRoot
    let includes
          | not (null extra) = Just (fromMaybe [] own ++ extra)
          | otherwise = own
    unless isEval $ do
      Install.validateSourcesInRoot projectRoot paths
      mapM_ (\pats -> Install.validateIncludeCoverage projectRoot pats paths) includes
    case includes of
      Nothing -> Install.copyAllFiltered projectRoot staging
      Just pats -> mapM_ (\pat -> Install.copyIncludePattern (MT.unpack pat) projectRoot staging) pats
  case result :: Either SomeException () of
    Left e -> MM.throwFailed (pretty (show e))
    Right () -> return ()

-- | The @include@ list of the package.yaml in a program's root, if any.
ownPackageInclude :: FilePath -> IO (Maybe [MT.Text])
ownPackageInclude root = do
  let f = root </> "package.yaml"
  exists <- SD.doesFileExist f
  if not exists
    then return Nothing
    else Mod.readPackageYamlIO f >>= either (ioError . userError . MT.unpack . render) (return . packageInclude)

-- | ART-3: replace @dest@ with @staging@ in one step, so a reader sees the
-- old build or the new one and a failure leaves the old one. A filesystem
-- that cannot exchange two directories gets the old one renamed aside
-- first, and put back if the new one cannot follow; one that cannot rename
-- it either (an overlayfs lower layer) gets it deleted first. Once the new
-- build is in place, the old one is removed if it can be.
swapIn :: FilePath -> FilePath -> IO ()
swapIn staging dest = do
  isSym <- SD.pathIsSymbolicLink dest `catchIOError` (\_ -> return False)
  destExists <- SD.doesDirectoryExist dest
  if destExists || isSym
    then do
      ok <- safeToDelete dest
      unless ok . ioError . userError $
        "Refusing to overwrite '" <> dest <> "': not a morloc build directory "
          <> "(missing " <> buildMarker <> " marker) or it is a symbolic link."
      exchanged <- try (exchangeDirs staging dest)
      case exchanged of
        Right () -> removeOld staging
        Left e
          | errnoIn [eINVAL, eNOSYS, eNOTSUP, eOPNOTSUPP, eXDEV] e -> do
              pid <- getCurrentPid
              let aside = dest <> ".old." <> show pid
              moved <- try (SD.renameDirectory dest aside)
              case moved of
                Right () -> do
                  placed <- try (SD.renameDirectory staging dest)
                  case placed of
                    Right () -> removeOld aside
                    Left e2 -> SD.renameDirectory aside dest >> ioError (e2 :: IOException)
                Left e2
                  -- An overlayfs directory in a lower layer cannot be renamed.
                  | errnoIn [eXDEV] e2 -> SD.removeDirectoryRecursive dest >> SD.renameDirectory staging dest
                  | otherwise -> ioError e2
          | otherwise -> ioError e
    else SD.renameDirectory staging dest
  where
    errnoIn es e = maybe False ((`elem` es) . Errno) (ioe_errno e)
    removeOld old =
      SD.removeDirectoryRecursive old `catchIOError` \e ->
        hPutStrLn stderr ("Warning: the previous build was replaced but could not be removed from " <> old <> ": " <> show e)

-- | A directory may be deleted on rebuild only if it is a real directory
-- (not a symlink) and carries the 'buildMarker'.
safeToDelete :: FilePath -> IO Bool
safeToDelete dir = do
  isDir <- SD.doesDirectoryExist dir
  isSym <- SD.pathIsSymbolicLink dir
  hasMarker <- SD.doesFileExist (dir </> buildMarker)
  return (isDir && not isSym && hasMarker)

removeDirIfExists :: FilePath -> IO ()
removeDirIfExists dir = do
  exists <- SD.doesDirectoryExist dir
  when exists $ SD.removeDirectoryRecursive dir

writeWrapper :: WrapperFile -> IO ()
writeWrapper (WrapperFile path body) = do
  SD.createDirectoryIfMissing True (takeDirectory path)
  MT.writeFile path body
  callProcess "chmod" ["755", path]

writeScript :: Script -> MorlocMonad ()
writeScript s = do
  (_ :/ tree) <- liftIO $ MS.writeDirectoryWith (\f c -> MT.writeFile f (unCode c)) (scriptCode s)
  case failures tree of
    [] -> return ()
    errs -> do
      msgs <- liftIO (mapM describeWriteFailure errs)
      MM.throwFailed (vsep msgs)

runMakes :: Script -> MorlocMonad ()
runMakes s = mapM_ runSysCommand [c | c <- scriptMake s, not (isToolchainCheck c)]
  where
    isToolchainCheck (SysRequireToolchain _) = True
    isToolchainCheck _ = False

-- | Turn a directory-tree write failure into an actionable message.
-- A directory occupying the output path is the common, recoverable
-- mistake (the chosen binary name collides with an existing
-- directory); name the conflict and point at @-o@ instead of leaking
-- the raw 'IOError' text to the user.
describeWriteFailure :: DirTree a -> IO MDoc
describeWriteFailure (Failed _ e) = do
  let mpath = ioeGetFileName e
  isDir <- maybe (return False) SD.doesDirectoryExist mpath
  return $
    if isDir
      then "Cannot write the output file" <+> maybe "(the output path)" pretty mpath
             <> ": a directory of that name already exists."
             <> line
             <> "Choose a different output name with -o, or remove the directory."
      else "Failed to write generated file:" <+> pretty (show e)
describeWriteFailure _ = return "Failed to write generated files."

-- | The installed header and the bindings of the program's languages are the
-- ones this compiler emits code for: a compiler installed over a home without
-- a fresh init would otherwise compile pools against another compiler's
-- bindings.
requireInstalledRuntime :: [Lang] -> MorlocMonad ()
requireInstalledRuntime langs = do
  config <- MM.ask
  buildConfig <- liftIO $ MC.loadBuildConfig config
  let sanitize = fromMaybe False (buildConfigSanitize buildConfig)
  problems <- liftIO $ installedRuntimeMismatches sanitize (map ML.langName langs) (MC.configHome config)
  mEnv <- liftIO $ Env.lookupText Env.managedEnv
  isImmutable <- liftIO $ Env.lookupFlag Env.immutable False
  let remedy :: String
      remedy = case (isImmutable, mEnv) of
          (True, _) -> "rebuild this read-only environment with `mim update --reinit`"
          (_, Just _) -> "run `morloc init -f`, or update the environment with `mim update --reinit`"
          _ -> "run `morloc init -f`"
      (byInit, byEnv) = partition mismatchInitRepairs problems
  unless (null problems) $
    MM.throwFailed . vsep $
      ["the morloc runtime or language bindings installed for this compiler cannot build this program:"]
        ++ map (("  " <>) . pretty . mismatchText) (byEnv ++ byInit)
        ++ ["To repair the installed runtime and bindings, " <> pretty remedy <> "." | not (null byInit)]

-- | In strict conda mode, fail if a build of this kind would run a program
-- from outside the environment.
requireStrictToolchain :: PoolToolchain -> MorlocMonad ()
requireStrictToolchain kind =
  liftIO (strictToolchainError kind) >>= maybe (return ()) (MM.throwFailed . pretty)

runSysCommand :: SysCommand -> MorlocMonad ()
runSysCommand (SysRun (Code cmd)) = MM.runCommand "runSysCommand" cmd
runSysCommand (SysRemoveMatching pattern) = removeMatching pattern
runSysCommand (SysMergeCargoLock base envLock pool) = liftIO $ CL.mergeLockFiles base envLock pool
runSysCommand (SysRequireToolchain kind) = requireStrictToolchain kind

removeMatching :: Path -> MorlocMonad ()
removeMatching pattern = do
  let dir = takeDirectory pattern
      namePat = takeFileName pattern
  exists <- liftIO $ SD.doesDirectoryExist dir
  when exists $ do
    names <- liftIO $ SD.listDirectory dir
    forM_ (filter (matchGlob namePat) names) $ \name -> do
      let path = dir </> name
      result <- liftIO $ try (SD.removeFile path)
      case result of
        Left e
          | not (isDoesNotExistError e) ->
              MM.throwFailed $ "Cannot remove" <+> pretty path <> ":" <+> pretty (show e)
        _ -> return ()

envName :: Env.Var -> MDoc
envName = pretty . Env.varName
