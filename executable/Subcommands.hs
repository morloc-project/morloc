{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Subcommands
Description : Dispatch CLI subcommands and inject the translator callback
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Implements each CLI subcommand (make, typecheck, install, init, dump) and
supplies the 'TranslateFn' callback by routing each language to its member via
'Morloc.CodeGenerator.Pools.CAbi.Pool.memberFor'.
-}
module Subcommands (runMorloc) where

import qualified Morloc.Env as Env
import Control.Exception (SomeException, bracket, finally, try)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSONT
import qualified Morloc.Data.PoolHash as PoolHash
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import Data.Int (Int64)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Morloc (generatePools)
import qualified Morloc.DataFiles as DF
import Morloc.LangSupport (parseRequirements, renderLangSupport)
import qualified Morloc as M
import Morloc.Build.Params (LangParams)
import qualified Morloc.Build.Params as BP
import Morloc.CodeGenerator.Emit (TranslateFn)
import Morloc.CodeGenerator.Grammars.Translator.PseudoCode (pseudocodeSerialManifold)
import Morloc.CodeGenerator.Pools.Pool (Member (..))
import Morloc.CodeGenerator.Pools.CAbi.Pool (memberFor)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (rustStandaloneLib)
import Morloc.CodeGenerator.Grammars.Common (poolPrivateNoteName, typesDependenciesName)
import Morloc.CodeGenerator.Namespace (SerialManifold (..))
import qualified Morloc.CodeGenerator.EnvSpec as ES
import qualified Morloc.CodeGenerator.SystemConfig as MSC
import qualified Morloc.LangRegistry as LR
import Morloc.Version (versionStr, envspecVersion, envVersion, langSupportSchemaVersion)
import Morloc.Abi (abiVersion)
import Morloc.Data.Json (jsonObj, jsonStr, jsonInt)
import qualified Morloc.Completion as Completion
import qualified Morloc.Config as Config
import Morloc.Data.Doc
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Data.Text as MT
import qualified Morloc.Frontend.API as F
import Morloc.Module (OverwriteProtocol (..), findMainLocFile)
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
import qualified Morloc.CodeGenerator.Stubs as Stubs
import qualified Morloc.Language as ML
import qualified Morloc.System as MS
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.Namespace.Type
import qualified Morloc.ProgramBuilder.Build as Build
import qualified Morloc.ProgramBuilder.Install as Install
import Morloc.ProgramBuilder.Paths (installedManifestPath, installedProgramDir, buildDirName)
import Morloc.Typecheck.Internal (prettySignature, prettyTypeU)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getCurrentDirectory
  , listDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  , setCurrentDirectory
  )
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (dropExtension, takeBaseName, takeDirectory, takeFileName)
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import qualified System.Process as SP
import UI


-- | Route each language to its member's emitter. The per-language dispatch now
-- lives in the CAbi pool's member registry.
translator :: TranslateFn
translator lang = memberEmit (memberFor lang)

runMorloc :: CliCommand -> IO ()
runMorloc args = do
  case args of
    CmdVersions _ -> return ()
    _ -> Env.checkEnvironment
  config <- getConfig args
  buildConfig <- Config.loadBuildConfig config
  let verbose = getVerbosity args
  runPassed <- case args of
    (CmdMake g) -> cmdMake g verbose config buildConfig
    (CmdInstall g) -> cmdInstall g verbose config buildConfig
    (CmdTypecheck g) -> cmdTypecheck g verbose config buildConfig
    (CmdDump g) -> cmdDump g verbose config buildConfig
    (CmdInit g) -> cmdInit g config
    (CmdList g) -> cmdList g config
    (CmdUninstall g) -> cmdUninstall g config
    (CmdNew g) -> cmdNew g
    (CmdEval g) -> cmdEval g verbose config buildConfig
    (CmdConfig g) -> cmdConfig g config buildConfig
    (CmdLangSupport g) -> cmdLangSupport g
    (CmdEnvspec g) -> cmdEnvspec g verbose config buildConfig
    (CmdVersions g) -> cmdVersions g
    (CmdLibrary g) -> cmdLibrary g config buildConfig
    (CmdTypes g) -> cmdTypes g config buildConfig
    (CmdStubs g) -> cmdStubs g config buildConfig
  case runPassed of
    True -> exitSuccess
    False -> exitFailure

-- | read the global morloc config file or return a default one
getConfig :: CliCommand -> IO Config.Config
getConfig (CmdMake g) = getConfig' (makeConfig g) (makeVanilla g)
getConfig (CmdInstall g) = getConfig' (installConfig g) (installVanilla g)
getConfig (CmdTypecheck g) = getConfig' (typecheckConfig g) (typecheckVanilla g)
getConfig (CmdDump g) = getConfig' (dumpConfig g) (dumpVanilla g)
getConfig (CmdInit g) = getConfig' (initConfig g) (initVanilla g)
getConfig (CmdList g) = getConfig' (listConfig g) (listVanilla g)
getConfig (CmdUninstall g) = getConfig' (uninstallConfig g) (uninstallVanilla g)
getConfig (CmdEval g) = getConfig' (evalConfig g) (evalVanilla g)
getConfig (CmdConfig g) = getConfig' (configCmdConfig g) (configCmdVanilla g)
getConfig (CmdNew _) = getConfig' "" False
getConfig (CmdLangSupport _) = getConfig' "" False
getConfig (CmdEnvspec g) = getConfig' (envspecConfig g) (envspecVanilla g)
getConfig (CmdVersions _) = getConfig' "" False
getConfig (CmdLibrary _) = getConfig' "" False
getConfig (CmdTypes g) = getConfig' (typesConfig g) (typesVanilla g)
getConfig (CmdStubs g) = getConfig' (stubsConfig g) (stubsVanilla g)

getConfig' :: String -> Bool -> IO Config.Config
getConfig' _ True = Config.loadMorlocConfig Nothing
getConfig' "" _ = Config.loadMorlocConfig Nothing
getConfig' filename _ = Config.loadMorlocConfig (Just filename)

getVerbosity :: CliCommand -> Int
getVerbosity (CmdMake g) = makeVerbose g
getVerbosity (CmdInstall g) = installVerbose g
getVerbosity (CmdTypecheck g) = typecheckVerbose g
getVerbosity (CmdDump g) = dumpVerbose g
getVerbosity (CmdInit g) = if initQuiet g then 0 else 1
getVerbosity (CmdList g) = listVerbose g
getVerbosity (CmdEval g) = evalVerbose g
getVerbosity (CmdUninstall _) = 0
getVerbosity (CmdNew _) = 0
getVerbosity (CmdConfig _) = 0
getVerbosity (CmdLangSupport _) = 0
getVerbosity (CmdEnvspec _) = 0
getVerbosity (CmdVersions _) = 0
getVerbosity (CmdLibrary _) = 0
getVerbosity (CmdTypes g) = typesVerbose g
getVerbosity (CmdStubs g) = stubsVerbose g

readScript :: Bool -> String -> IO (Maybe Path, Code)
readScript True code = return (Nothing, Code (MT.pack code))
readScript _ filename = do
  code <- MT.readFile filename
  return (Just filename, Code code)

-- | Install a module
cmdInstall :: InstallCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdInstall args verbosity conf buildConfig = do
  dirsRef <- newIORef []
  let cmdInstall' = do
        -- Load the env's module-pin snapshot so explicit installs honor it
        -- (and enforce env coherence) exactly as build-time auto-install does.
        snapshot <- Mod.loadSnapshot
        MM.modify (\s -> s {stateSnapshot = snapshot})
        requested <- mapM (\modstr -> do
          mid <- Mod.installStringModule modstr
          req <- either (MM.throwRejected . pretty) return (Mod.parseInstallString modstr)
          return (mid, req)) moduleTexts
        let userRequests = Map.fromList [(Mod.moduleKey mid, req) | (mid, req) <- requested]
        liftIO $ writeIORef dirsRef [(Mod.midName mid, Mod.moduleInstallDir conf mid) | (mid, _) <- requested]
        mapM
          ( \modstr ->
              Mod.installModule
                (installForce args)
                (installUseSSH args)
                mayTypecheck
                userRequests
                modstr
          )
          moduleTexts
  passed <- MM.runMorlocMonad Nothing verbosity conf buildConfig cmdInstall' >>= MM.writeMorlocReturn
  installed <- readIORef dirsRef
  built <-
    if passed && installBuild args
      then buildInstalledModules args verbosity conf buildConfig installed
      else return passed
  if built && installForce args == ForceOverwrite
    then rebuildStalePrograms (installNoRebuild args) (Config.exeDir conf)
    else return built
  where
    moduleTexts = map MT.pack (installModuleStrings args)

    mayTypecheck =
      if installNoTypecheck args
        then Nothing
        else Just M.typecheckModule

-- | Build and install executables for installed modules
buildInstalledModules ::
  InstallCommand -> Int -> Config.Config -> BuildConfig -> [(T.Text, FilePath)] -> IO Bool
buildInstalledModules args verbosity conf buildConfig installed = do
  results <- mapM buildOne installed
  return (and results)
  where
    force = installForce args == ForceOverwrite

    buildOne (nameT, moduleDir) = do
      let name = T.unpack nameT
      mainFile <- findMainLocFile moduleDir name
      case mainFile of
        Nothing -> do
          hPutStrLn stderr $
            "error: cannot build '" <> name <> "': its installed directory " <> moduleDir
              <> " holds no entry file (main.loc or " <> name <> ".loc); reinstall it with --force"
          return False
        Just locFile -> do
          origDir <- getCurrentDirectory
          configArgs <- case installConfig args of
            "" -> return []
            c -> (\c' -> ["--config", c']) <$> makeAbsolute c
          absModuleDir <- makeAbsolute moduleDir
          absLocFile <- makeAbsolute locFile
          envParams <- lookupEnv langParamsEnvVar
          let recipe =
                RebuildRecipe
                  { rebuildCwd = absModuleDir
                  , rebuildArgs =
                      ["make", "--install", "--force", "--name", name]
                        ++ configArgs
                        ++ ["--vanilla" | installVanilla args]
                        ++ [absLocFile]
                  , rebuildLangParamsEnv = envParams
                  }
          setCurrentDirectory moduleDir
          buildResult <-
            buildModuleExecutable locFile name verbosity conf buildConfig force recipe
              `finally` setCurrentDirectory origDir
          return buildResult

    buildModuleExecutable locFile name verbosity' config buildConfig' forceOverwrite recipe = do
      code <- MT.readFile locFile
      -- `morloc install --build` re-enters the make pipeline. The
      -- --unsafe-skip-null-check, --unsafe-skip-utf8-check,
      -- --unsafe-skip-enum-check, --inline-size,
      -- --no-shm, --tmpdir, and
      -- --debug flags are `morloc make` opt-ins only, so default them here
      -- (safer). Build parameters, however, still flow from the build
      -- config's `lang-params` and the environment (this path has no `-X`
      -- command line). The program identity is the module name (the source
      -- is always main.loc, so its basename is unhelpful).
      resolved <- resolveLangParams buildConfig' []
      case resolved of
        Left err -> do
          hPutStrLn stderr (T.unpack err)
          return False
        Right langParams -> do
          let mopts =
                defaultMakeOptions
                  { moLangParams = langParams
                  , moProgramKey = Just name
                  , moRebuild = Just recipe
                  }
          makeAndInstall (Just locFile) Nothing (Code code) [] verbosity' config buildConfig' forceOverwrite mopts

-- | The per-invocation @morloc make@ options that flow into 'MorlocState'.
-- Grouped into a record so the many-argument 'makeAndInstall' does not grow a
-- long, transposition-prone positional tail.
data MakeOptions = MakeOptions
  { moUnsafeSkipNullCheck :: Bool
  , moUnsafeSkipUtf8Check :: Bool
  , moUnsafeSkipEnumCheck :: Bool
  , moInlineSize :: Maybe Int64
  , moNoShm :: Bool
  , moTmpdir :: Maybe Path
  , moDebugTrace :: Bool
  , moLangParams :: LangParams
  , moProgramKey :: Maybe String
  , moWrapperSpecs :: Maybe [WrapperSpec]
  , moBuildParentDir :: Maybe Path
  , moOffline :: Bool
  , moRebuild :: Maybe RebuildRecipe
  , moWorkspace :: Maybe String
  }

-- | Safe defaults for paths that re-enter the make pipeline without the full
-- set of @morloc make@ flags (e.g. @morloc install --build@).
defaultMakeOptions :: MakeOptions
defaultMakeOptions =
  MakeOptions
    { moUnsafeSkipNullCheck = False
    , moUnsafeSkipUtf8Check = False
    , moUnsafeSkipEnumCheck = False
    , moInlineSize = Nothing
    , moNoShm = False
    , moTmpdir = Nothing
    , moDebugTrace = False
    , moLangParams = Map.empty
    , moProgramKey = Nothing
    , moWrapperSpecs = Nothing
    , moBuildParentDir = Nothing
    , moOffline = False
    , moRebuild = Nothing
    , moWorkspace = Nothing
    }

-- | Resolve build parameters by layering, lowest to highest: the build
-- config's @lang-params@, the @MORLOC_LANG_PARAMS@ environment variable (a
-- @;@-separated @LANG:KEY=VALUE@ list, the channel for a harness or shell
-- session that cannot edit every command line), and the @-X@ arguments.
-- Returns 'Left' with a user-facing message on a malformed entry.
resolveLangParams :: BuildConfig -> [String] -> IO (Either T.Text LangParams)
resolveLangParams buildConfig rawArgs = do
  envVar <- lookupEnv langParamsEnvVar
  return $ do
    envTriples <- maybe (Right []) (prefixErr . BP.parseLangParamList) envVar
    cliTriples <- mapM BP.parseLangParam rawArgs
    let base = fromMaybe Map.empty (buildConfigLangParams buildConfig)
    return (base `BP.mergeLangParams` BP.foldLangParams envTriples `BP.mergeLangParams` BP.foldLangParams cliTriples)
  where
    prefixErr = either (Left . (("in " <> T.pack langParamsEnvVar <> ": ") <>)) Right

langParamsEnvVar :: String
langParamsEnvVar = Env.varName Env.langParams

-- | Apply 'MakeOptions' to the compiler state.
applyMakeOptions :: MakeOptions -> MorlocState -> MorlocState
applyMakeOptions mopts s =
  s { stateUnsafeSkipNullCheck = moUnsafeSkipNullCheck mopts
    , stateUnsafeSkipUtf8Check = moUnsafeSkipUtf8Check mopts
    , stateUnsafeSkipEnumCheck = moUnsafeSkipEnumCheck mopts
    , stateInlineSize = moInlineSize mopts
    , stateNoShm = moNoShm mopts
    , stateTmpdir = moTmpdir mopts
    , stateDebugTrace = moDebugTrace mopts
    , stateLangParams = moLangParams mopts
    , stateProgramKey = moProgramKey mopts
    , stateWrapperSpecs = moWrapperSpecs mopts
    , stateBuildParentDir = moBuildParentDir mopts
    , stateRebuild = moRebuild mopts
    -- applyMakeOptions runs only on build paths (make / make --install /
    -- install --build); auto-install defaults on there unless --offline.
    , stateAutoInstall = not (moOffline mopts)
    , stateWorkspaceChoice = Mod.parseWorkspaceChoice . Just <$> moWorkspace mopts
    }

-- | Compile a morloc program and optionally install it.
-- Shared by `morloc make --install` and `morloc install --build`.
makeAndInstall ::
  Maybe Path -> Maybe String -> Code -> [T.Text] -> Int ->
  Config.Config -> BuildConfig -> Bool -> MakeOptions -> IO Bool
makeAndInstall path outfile code extraIncludes verbosity config buildConfig force mopts = do
  let action = do
        MM.modify $ \s -> (applyMakeOptions mopts s) {stateInstall = True, stateInstallForce = force}
        M.writeProgram translator path code
  result <- MM.runMorlocMonad outfile verbosity config buildConfig action
  passed <- MM.writeMorlocReturn result
  if passed
    then do
      let (_, finalState) = result
          allSources = concat (GMap.elems (stateSources finalState))
          directSourcePaths = [ p | Source{srcPath = Just p} <- allSources ]
      -- The install ROOT (exe/<key>): its basename is the program name, and
      -- installProgram mirrors sources + registers the launcher from here.
      case stateBuildRoot finalState of
        Nothing -> do
          putStrLn "Error: install directory was not set during compilation"
          return False
        Just installDir -> do
          -- The program's root: its package's root when the entry lies in a
          -- package (MOD-23), else the entry's directory.
          let installName = takeFileName installDir
              packageRoot = case stateProjectRoot finalState of
                Just d | not (null d) -> d
                _ -> "."
          -- Atomic install: clean up installDir on any failure so the user
          -- is not left with partial state requiring --force on retry.
          installResult <- try (do
            -- Only the program's own package.yaml names what of its root is
            -- mirrored; an imported package's patterns name its own files.
            -- Nothing = include everything; Just [...] = strict allowlist,
            -- which CLI --include flags force.
            ownInclude <- ownPackageInclude packageRoot
            let mergedIncludes
                  | not (null extraIncludes) = Just (fromMaybe [] ownInclude ++ extraIncludes)
                  | otherwise = ownInclude
            Install.validateSourcesInRoot packageRoot directSourcePaths
            -- Only validate coverage in strict mode (explicit include patterns)
            case mergedIncludes of
              Just pats -> do
                Install.validateIncludeCoverage packageRoot pats directSourcePaths
              Nothing -> return ()
            Install.installProgram (Config.configHome config) installDir installName packageRoot mergedIncludes force
            ) :: IO (Either SomeException ())
          case installResult of
            Right () -> return True
            Left e -> do
              dirExists <- doesDirectoryExist installDir
              if dirExists
                then do
                  removeDirectoryRecursive installDir
                  hPutStrLn stderr $ "Cleaned up partial install: " <> installDir
                else return ()
              hPutStrLn stderr $ show e
              return False
    else return False

-- | The @include@ list of the package.yaml in a program's root, if any.
ownPackageInclude :: FilePath -> IO (Maybe [T.Text])
ownPackageInclude root = do
  let f = root </> "package.yaml"
  exists <- doesFileExist f
  if not exists
    then return Nothing
    else Mod.readPackageYamlIO f >>= either (ioError . userError . MT.unpack . render) (return . packageInclude)

-- | build a Morloc program, generating the nexus and pool files
cmdMake :: MakeCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdMake args verbosity config buildConfig0 = do
  let buildConfig
        | makeSlurm args = buildConfig0 {buildConfigSlurmSupport = Just True}
        | otherwise = buildConfig0
  (path, code) <- readScript (makeExpression args) (makeScript args)
  -- Program identity for the build directory. Precedence: --name, then the
  -- explicit -o/--cli-out name (so the same source built twice with
  -- different output names gets its own build dir), then the source-file
  -- basename. Expression builds (-e) have no source file, so one of --name
  -- or -o is required there.
  let mProgKey = case (makeName args, makeCliOut args) of
        (Just n, _) -> Just n
        (Nothing, o) | not (null o) -> Just o
        (Nothing, _) -> takeBaseName <$> path
  case mProgKey of
    Nothing -> do
      hPutStrLn stderr "Error: expression builds (-e) require --name or -o to name the program"
      return False
    Just progKey -> cmdMakeWith args verbosity config buildConfig path code progKey

cmdMakeWith :: MakeCommand -> Int -> Config.Config -> BuildConfig -> Maybe Path -> Code -> String -> IO Bool
cmdMakeWith args verbosity config buildConfig path code progKey = do
  let cliName = case makeCliOut args of
        "" -> progKey
        x -> x
      wrapperSpecs =
        [WrapperSpec WCli cliName | not (makeNoCli args)]
          ++ [WrapperSpec WDaemon (makeDaemonOut args) | not (null (makeDaemonOut args))]
      outfile = case makeCliOut args of
        "" -> Nothing
        x -> Just x
  resolved <- resolveLangParams buildConfig (makeLangParams args)
  case resolved of
    Left err -> do
      hPutStrLn stderr (T.unpack err)
      return False
    Right langParams -> do
      recipe <-
        if makeInstall args
          then do
            argv <- getArgs
            cwd <- getCurrentDirectory
            envParams <- lookupEnv langParamsEnvVar
            return . Just $
              RebuildRecipe
                { rebuildCwd = cwd
                , rebuildArgs = argv ++ ["--force" | not (makeForce args)]
                , rebuildLangParamsEnv = envParams
                }
          else return Nothing
      let mopts =
            MakeOptions
              { moUnsafeSkipNullCheck = makeUnsafeSkipNullCheck args
              , moUnsafeSkipUtf8Check = makeUnsafeSkipUtf8Check args
              , moUnsafeSkipEnumCheck = makeUnsafeSkipEnumCheck args
              , moInlineSize = makeInlineSize args
              , moNoShm = makeNoShm args
              , moTmpdir = makeTmpdir args
              , moDebugTrace = makeDebugTrace args
              , moLangParams = langParams
              , moProgramKey = Just progKey
              , moWrapperSpecs = Just wrapperSpecs
              , moBuildParentDir = makeBuildDir args
              , moOffline = makeOffline args
              , moRebuild = recipe
              , moWorkspace = makeWorkspace args
              }
      if makeInstall args
        then
          makeAndInstall path outfile code
            (map T.pack (makeInclude args)) verbosity config buildConfig
            (makeForce args) mopts
        else do
          let action = do
                MM.modify $ \s -> (applyMakeOptions mopts s) {stateInstall = False}
                M.writeProgram translator path code
          result <- MM.runMorlocMonad outfile verbosity config buildConfig action
          MM.writeMorlocReturn result

-- | Manage the per-machine build config's @lang-params@ table. A lightweight
-- read-modify-write of the build config file that, unlike @morloc init@, does
-- not rebuild the toolchain.
cmdConfig :: ConfigCommand -> Config.Config -> BuildConfig -> IO Bool
cmdConfig args config buildConfig =
  case configCmdAction args of
    ConfigList -> do
      if Map.null current
        then putStrLn "No build parameters set."
        else mapM_ (putStrLn . renderEntry) (BP.paramEntries current)
      return True
    ConfigSet rawArgs ->
      withParams BP.parseLangParam (\b ts -> BP.mergeLangParams b (BP.foldLangParams ts)) rawArgs
    ConfigUnset rawArgs ->
      withParams BP.parseLangKey (foldl (\b (lang, key) -> BP.unsetParam lang key b)) rawArgs
  where
    current = fromMaybe Map.empty (buildConfigLangParams buildConfig)
    nonEmpty m = if Map.null m then Nothing else Just m
    renderEntry (lang, key, v) = T.unpack lang <> ":" <> T.unpack key <> "=" <> T.unpack v
    -- Parse each argument, then write the transformed lang-params back. Shared
    -- by set and unset; only the (parse, transform) pair differs.
    withParams parse transform rawArgs =
      case mapM parse rawArgs of
        Left err -> hPutStrLn stderr (T.unpack err) >> return False
        Right xs -> do
          Config.writeBuildConfig config buildConfig {buildConfigLangParams = nonEmpty (transform current xs)}
          return True

-- | Evaluate a morloc expression
cmdEval :: EvalCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdEval args verbosity config buildConfig = do
  -- An eval input is the same morloc expression whether it comes from
  -- -e or from a file; the file is just a text container. Preprocess
  -- and parse it identically in both cases so they are interchangeable.
  (_, rawCode) <- readScript (evalExpression args) (evalScript args)
  let rawExpr = MT.unpack (unCode rawCode)
      code = MT.pack (preprocessEvalInput rawExpr)
      tmpBase = Config.configTmpDir config
      saveName = evalSave args
      extraArgs = evalArgs args
      isSave = not (null saveName)
      exeName = if isSave then saveName else "eval"
      -- --eval-allowed-modules implies --eval-sandbox, so an operator who
      -- supplies an allow-list can never accidentally leave the gates off.
      sandboxOn = evalSandbox args || not (null (evalAllowedModules args))
      allowedModules = Set.fromList
        [ MV m'
        | m <- MT.splitOn "," (MT.pack (evalAllowedModules args))
        , let m' = MT.strip m
        , not (MT.null m') ]
      evalSandboxState
        | sandboxOn = Just allowedModules
        | otherwise = Nothing
      -- Sandbox hard-pins local imports off, overriding --allow-local-modules.
      allowLocal = evalAllowLocalModules args && not sandboxOn
  createDirectoryIfMissing True tmpBase
  bracket
    (do
      origDir <- getCurrentDirectory
      tmpDir <- createTempDirectory tmpBase "morloc-eval-"
      setCurrentDirectory tmpDir
      return (origDir, tmpDir))
    (\(origDir, tmpDir) -> do
      setCurrentDirectory origDir
      cleanupTmpDir tmpDir)
    (\(_origDir, tmpDir) -> do
      let action = do
            MM.modify (\s -> s {stateEvalMode = True, stateAllowLocalModules = allowLocal, stateEvalSandbox = evalSandboxState})
            if isSave then MM.modify (\s -> s {stateInstall = True}) else return ()
            M.writeProgram translator Nothing (Code code)
      result <- MM.runMorlocMonad (Just exeName) verbosity config buildConfig action
      passed <- MM.writeMorlocReturn result
      if not passed
        then return False
        else
          if isSave
            then do
              -- An expression has no package of its own, so no package's
              -- include patterns apply to what is mirrored.
              let (_, finalState) = result
              case stateBuildRoot finalState of
                Nothing -> do
                  putStrLn "Error: install directory was not set during compilation"
                  return False
                Just installDir -> do
                  evalInstallResult <- try (do
                    Install.installProgram (Config.configHome config) installDir saveName tmpDir Nothing True
                    writeEvalMeta (Config.fdbDir config) saveName rawExpr
                    ) :: IO (Either SomeException ())
                  case evalInstallResult of
                    Right () -> return True
                    Left e -> do
                      dirExists <- doesDirectoryExist installDir
                      if dirExists
                        then do
                          removeDirectoryRecursive installDir
                          hPutStrLn stderr $ "Cleaned up partial install: " <> installDir
                        else return ()
                      hPutStrLn stderr $ show e
                      return False
            else do
              let (_, finalState) = result
                  exe = tmpDir </> exeName
                  manifestPath = case stateInstallDir finalState of
                    Just d -> d </> "manifest.json"
                    Nothing -> tmpDir </> buildDirName exeName </> "manifest.json"
              subcommand <- getFirstSubcommand manifestPath
              let cmdArgs = subcommand : extraArgs
              runResult <- try (SP.callProcess exe cmdArgs) :: IO (Either SomeException ())
              case runResult of
                Right () -> return True
                Left e -> do
                  putStrLn $ "Error running expression: " ++ show e
                  return False)
  where
    cleanupTmpDir dir = do
      exists <- doesDirectoryExist dir
      if exists then removeDirectoryRecursive dir else return ()

-- | Extract the first subcommand name from a program's @manifest.json@.
-- Falls back to "__expr__" if the manifest cannot be read or parsed.
getFirstSubcommand :: FilePath -> IO String
getFirstSubcommand manifestPath = do
  result <- try (BL.readFile manifestPath) :: IO (Either SomeException BL.ByteString)
  case result of
    Left _ -> return "__expr__"
    Right bs -> case JSON.eitherDecode bs of
      Right pm -> case visibleCommands pm of
        (cmd : _) -> return (T.unpack (pcName cmd))
        [] -> return "__expr__"
      Left _ -> return "__expr__"

-- | Write metadata about the saved eval expression. `fdbDir` is the module
-- database directory (state root), e.g. `Config.fdbDir config`.
writeEvalMeta :: FilePath -> String -> String -> IO ()
writeEvalMeta fdbDir name expr = do
  now <- getCurrentTime
  let metaPath = fdbDir </> name ++ ".eval-meta"
      timestamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
      json = jsonObj [("expression", jsonStr (T.pack expr)), ("timestamp", jsonStr (T.pack timestamp))]
  createDirectoryIfMissing True fdbDir
  BS.writeFile metaPath (TE.encodeUtf8 json)

-- | Preprocess eval input: replace top-level semicolons with newlines.
-- Semicolons inside explicit brace blocks (depth > 0) are preserved.
-- Leading whitespace after each replacement is stripped so the layout
-- rule treats each statement as a new top-level declaration.
preprocessEvalInput :: String -> String
preprocessEvalInput = go (0 :: Int)
  where
    go _ [] = []
    go depth ('{' : rest) = '{' : go (depth + 1) rest
    go depth ('}' : rest) = '}' : go (max 0 (depth - 1)) rest
    go 0 (';' : rest) = '\n' : go 0 (dropWhile (== ' ') rest)
    go depth ('"' : rest) = '"' : goString depth rest
    go depth (c : rest) = c : go depth rest

    goString depth [] = go depth []
    goString depth ('"' : rest) = '"' : go depth rest
    goString depth ('\\' : c : rest) = '\\' : c : goString depth rest
    goString depth (c : rest) = c : goString depth rest

cmdTypecheck :: TypecheckCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdTypecheck args _ config buildConfig = do
  (path, code) <- readScript (typecheckExpression args) (typecheckScript args)
  let verbosity = typecheckVerbose args
  if typecheckType args
    then case F.readType (unCode code) of
      (Left err') -> do
        putStrLn err'
        return False
      (Right x) -> do
        print x
        return True
    else
      if typecheckRealize args
        then do
          (passed, result) <-
            MM.runMorlocMonad
              Nothing
              verbosity
              config
              buildConfig
              -- Realization lowers guest sources into the build's staging
              -- tree; a typecheck never builds, so the tree is discarded
              -- whether or not the check passed.
              ( do
                  chooseWorkspace (typecheckWorkspace args)
                  MM.modify (\st -> st {statePlacement = Just []})
                  pools <- Build.withStagingCleanup (M.typecheck path code >>= (generatePools . snd))
                  Build.discardStagingDir
                  return pools
              )
              >>= reportWarnings
              |>> writeTypecheckOutput verbosity
          putDoc (result <> "\n")
          return passed
        else do
          (passed, result) <-
            MM.runMorlocMonad
              Nothing
              verbosity
              config
              buildConfig
              (chooseWorkspace (typecheckWorkspace args) >> M.typecheckFrontend path code)
              >>= reportWarnings
              |>> writeFrontendTypecheckOutput verbosity
          putDoc (result <> "\n")
          return passed

-- | The workspace a --workspace value chooses (PKG-20).
chooseWorkspace :: Maybe String -> MorlocMonad ()
chooseWorkspace w = MM.modify (\st -> st {stateWorkspaceChoice = Mod.parseWorkspaceChoice . Just <$> w})

reportWarnings :: ((a, [MT.Text]), MorlocState) -> IO ((a, [MT.Text]), MorlocState)
reportWarnings r@((_, msgs), _) = MM.printWarnings msgs >> return r

writeFrontendTypecheckOutput ::
  Int ->
  ((Either MorlocError [AnnoS (Indexed TypeU) Many Int], [MT.Text]), MorlocState) ->
  (Bool, MDoc)
writeFrontendTypecheckOutput _ ((Left e, _), st) = (False, MM.makeMorlocError st e)
writeFrontendTypecheckOutput 0 ((Right xs, _), st) = (True, vsep (map (writeFrontendTypes st) xs))
writeFrontendTypecheckOutput 1 x = writeFrontendTypecheckOutput 0 x -- no difference in verbosity
writeFrontendTypecheckOutput _ _ = (False, "I don't know how to be that verbose")

-- | A signed export prints its signature, constraints included; an unsigned
-- one the type it is exported at.
writeFrontendTypes :: MorlocState -> AnnoS (Indexed TypeU) Many Int -> MDoc
writeFrontendTypes st (AnnoS (Idx i t) _ _) =
  maybe "?" pretty name <+> "::" <+> maybe (prettyTypeU t) signatureDoc declared
  where
    name = Map.lookup i (stateName st)
    unsigned = maybe False (`Set.member` stateRootUnsigned st) name
    declared = case GMap.lookup i (stateSignatures st) of
      GMapJust (Monomorphic (TermTypes (Just et) _ _)) | not unsigned -> Just et
      _ -> Nothing

    signatureDoc et = prettySignature (Set.toList (econs et)) (enatLabels et) (etype et)

writeTypecheckOutput ::
  Int -> ((Either MorlocError [(Lang, [SerialManifold])], [MT.Text]), MorlocState) -> (Bool, MDoc)
writeTypecheckOutput _ ((Left e, _), st) = (False, MM.makeMorlocError st e)
writeTypecheckOutput _ ((Right pools, _), st) =
  (True, vsep $ writePlacement (fromMaybe [] (statePlacement st)) : map (uncurry writePool) pools)

writePlacement :: [MT.Text] -> MDoc
writePlacement ls = vsep ("placement:" : map (("  " <>) . pretty) ls) <> "\n"

writePool :: Lang -> [SerialManifold] -> MDoc
writePool lang manifolds = pretty lang <+> "pool:" <> "\n" <> vsep (map pseudocodeSerialManifold manifolds) <> "\n"

cmdDump :: DumpCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdDump args _ config buildConfig = do
  (path, code) <- readScript (dumpExpression args) (dumpScript args)
  let verbosity = dumpVerbose args
  ((x, msgs), st) <- MM.runMorlocMonad Nothing verbosity config buildConfig (chooseWorkspace (dumpWorkspace args) >> F.parse path code)
  MM.printWarnings msgs
  case x of
    (Left e) -> do
      putDoc $ MM.makeMorlocError st e
      return False
    (Right e) -> do
      putDoc $ prettyDAG e
      return True

cmdInit :: InitCommand -> Config.Config -> IO Bool
cmdInit ic config
  | initCheck ic && (initForce ic == ForceOverwrite || initSlurmSupport ic || initSanitize ic) = do
      hPutStrLn stderr "morloc init --check builds nothing, so it takes no -f, --slurm or --sanitize"
      return False
  | initCheck ic, bad@(_ : _) <- filter (`notElem` MSC.bindingLanguages) (map MT.pack (initCheckLangs ic)) = do
      hPutStrLn stderr $
        "morloc init --check: no language binding is named " <> MT.unpack (MT.intercalate ", " bad)
          <> "; the bindings are " <> MT.unpack (MT.intercalate ", " MSC.bindingLanguages)
      return False
  | initCheck ic = do
      report <- MSC.checkBindings config (map MT.pack (initCheckLangs ic))
      BS.putStr (TE.encodeUtf8 (report <> "\n"))
      return True
  | not (null (initCheckLangs ic)) = do
      hPutStrLn stderr "morloc init: --lang is used only with --check"
      return False
  | otherwise = MSC.configureAll (not (initQuiet ic)) (initForce ic) (initSlurmSupport ic) (initSanitize ic) config

-- | Print the language-support table as JSON, parsed from the embedded
-- requirements.yaml files. Consumed by the native backend (pixi solve-clamp +
-- package injection, bare-@new@ defaults) and the CI matrix.
cmdLangSupport :: LangSupportCommand -> IO Bool
cmdLangSupport _ =
  case parseRequirements langReqs installScripts coreReq of
    Left err -> do
      hPutStrLn stderr ("Failed to build the language-support table: " <> err)
      return False
    Right table -> do
      TIO.putStrLn (renderLangSupport table)
      return True
  where
    coreReq = DF.embededFileText DF.requirementsCore
    langReqs = [(name, DF.embededFileText ef) | (name, ef) <- DF.requirementsFiles]
    installScripts = [(name, DF.embededFileText ef) | (name, ef) <- DF.installScriptFiles]

-- | Write a program's generated type definitions under a directory, one
-- subdirectory per language, for programs outside morloc (GEN-13). The Rust
-- subdirectory is a crate of its own.
-- | Write a stub for each source file the program's build would require and
-- that does not exist (SRC-10). A file is never overwritten, and only files
-- under the program's directory or a workspace working tree are written.
cmdStubs :: StubsCommand -> Config.Config -> BuildConfig -> IO Bool
cmdStubs args config buildConfig = do
  (path, code) <- readScript False (stubsScript args)
  printTarget <- traverse MS.canonicalizePath (stubsPrint args)
  progRoot <- MS.canonicalizePath (maybe "." MS.takeDirectory path)
  r@((result, _), st) <-
    MM.runMorlocMonad Nothing (stubsVerbose args) config buildConfig $ do
      chooseWorkspace (stubsWorkspace args)
      MM.modify (\s -> s {stateStubs = Just defaultValue {stubForce = printTarget, stubForceAll = isJust (stubsOut args), stubRoots = [progRoot]}})
      _ <- M.emitPoolScripts translator path code
      unusedMissingSources
  case (result, stateStubs st) of
    (Right unused, Just stubs) -> do
      progDir <- MS.canonicalizePath (maybe "." MS.takeDirectory path)
      let langOk f = maybe True (== MT.unpack (ML.langName (stubLang f))) (stubsLang args)
          files = [(p, f) | (p, f) <- Map.toList (stubFiles stubs), langOk f]
      absFiles <- mapM (\(p, f) -> (\a -> (a, f)) <$> MS.canonicalizePath p) files
      ok <- case printTarget of
        Just target -> case lookup target absFiles of
          Just f -> TIO.putStr (stubText f) >> return True
          Nothing -> do
            hPutStrLn stderr $ "Error: '" <> maybe "" id (stubsPrint args) <> "' is not a source file of this program in a language morloc writes stubs for"
            return False
        Nothing -> writeStubFiles args progDir (stateWorkspace st) (map wtRoot (Map.elems (stateWorkingSet st))) absFiles
      when (printTarget == Nothing) $ do
        mapM_ (\n -> TIO.hPutStrLn stderr ("note: " <> n)) (stubNotes stubs)
        mapM_ (\n -> TIO.hPutStrLn stderr ("note: " <> n)) unused
        let written = Set.fromList (Map.keys (stubFiles stubs))
        let unstubbed = [p | p <- Set.toList (stubMissing stubs), Set.notMember p written]
        mapM_
          (\p -> hPutStrLn stderr ("note: " <> p <> ": missing, but no source in it has a signature, or its language has no stubs; no stub"))
          unstubbed
        when (null files && null unstubbed && null unused) $
          hPutStrLn stderr "No stubs to write: every source file this program's build uses exists."
      (&&) ok <$> MM.writeMorlocReturn r
    _ -> MM.writeMorlocReturn r

-- | The missing source files of the program that its build does not use,
-- which get no stub.
unusedMissingSources :: MorlocMonad [MT.Text]
unusedMissingSources = do
  sigs <- Stubs.sourceSignatures
  recorded <- maybe Set.empty stubMissing <$> MM.gets stateStubs
  let paths = Set.toList . Set.fromList $
        [ p
        | s <- sigs
        , let src = Stubs.ssSource s
        , Just p <- [MS.normalise <$> srcPath src]
        , not (null (MS.takeExtension p))
        , Set.notMember p recorded
        ]
  missing <- filterM (fmap not . liftIO . MS.doesPathExist) paths
  return [MT.pack p <> ": missing, but not used by this program; no stub" | p <- missing]

-- | Write the stubs, or list them under --dry-run, never over a file.
writeStubFiles :: StubsCommand -> FilePath -> Maybe FilePath -> [FilePath] -> [(FilePath, StubFile)] -> IO Bool
writeStubFiles args progDir workspace trees files = do
  let root = maybe progDir id workspace
      under dir p = MS.makeRelative dir p /= p || dir == p
      writable p = any (`under` p) (progDir : trees)
      dest p = case stubsOut args of
        Nothing -> Right p
        Just out
          | under root p -> Right (out MS.</> MS.makeRelative root p)
          | otherwise -> Left ("lies outside the program's root " <> root)
      planned = [(p, f, if writable p then dest p else Left "lies outside the program's directory and its workspace") | (p, f) <- files]
      counts = Map.fromListWith (+) [(d, 1 :: Int) | (_, _, Right d) <- planned]
  results <- forM planned $ \(p, f, d) -> case d of
    Left why -> hPutStrLn stderr ("skipped " <> p <> ": " <> why) >> return False
    Right d'
      | Map.findWithDefault 0 d' counts > 1 -> hPutStrLn stderr ("skipped " <> p <> ": another stub would be written to " <> d') >> return False
      | otherwise -> do
          exists <- MS.doesPathExist d'
          if exists
            then hPutStrLn stderr ("skipped " <> d' <> ": the file exists") >> return True
            else
              if stubsDryRun args
                then putStrLn ("would write " <> d') >> return True
                else do
                  MS.createDirectoryIfMissing True (MS.takeDirectory d')
                  TIO.writeFile d' (stubText f)
                  putStrLn ("wrote " <> d')
                  return True
  return (and results)

cmdTypes :: TypesCommand -> Config.Config -> BuildConfig -> IO Bool
cmdTypes args config buildConfig = do
  (path, code) <- readScript False (typesScript args)
  r@((result, _), _) <-
    MM.runMorlocMonad Nothing (typesVerbose args) config buildConfig (chooseWorkspace (typesWorkspace args) >> M.emitPoolScripts translator path code)
  case result of
    Left _ -> MM.writeMorlocReturn r
    Right pools -> do
      let allTrees = [(l, ts) | s' <- pools, (l, ts) <- typeTrees (scriptCode s')]
          trees = [(l, ts) | (l, ts) <- allTrees, maybe True (== l) (typesLang args)]
      case typesLang args of
        Just l | null trees -> do
          hPutStrLn stderr $
            "Error: the program generates no types in language '" <> l <> "'"
              <> (if null allTrees then "" else "; it generates types in " <> intercalate ", " (map fst allTrees))
          return False
        _ -> do
          oks <- mapM (writeTypes (typesOut args)) trees
          (&&) (and oks) <$> MM.writeMorlocReturn r
  where
    typeTrees (_ MS.:/ MS.Dir "pools" cs) = [(l, ts) | MS.Dir "types" langs <- cs, MS.Dir l ts <- langs]
    typeTrees _ = []
    -- Each language's directory is replaced whole, so no file of an earlier
    -- run is left to import.
    writeTypes out (l, ts0) = do
      let dir = out MS.</> l
          isNote (MS.File n _) = n == poolPrivateNoteName
          isNote _ = False
          isDeps (MS.File n _) = n == typesDependenciesName
          isDeps _ = False
          (notes, ts1) = partition isNote ts0
          (depFiles, ts) = partition isDeps ts1
          depLines = concat [MT.lines (unCode c) | MS.File _ c <- depFiles]
      sequence_
        [ hPutStrLn stderr $
            "Note: these generated " <> l <> " types are defined only inside the pool and are not written"
              <> " (a field names a type no generated file can import, or the type has no module): "
              <> intercalate ", " (map MT.unpack (MT.lines (unCode c)))
        | MS.File _ c <- notes ]
      exists <- MS.doesDirectoryExist dir
      when exists (MS.removeDirectoryRecursive dir)
      let paths = concatMap (filesUnder []) [cs | MS.Dir "mlc" ms <- ts, MS.Dir "types" cs <- ms]
          crate =
            [ MS.File "Cargo.toml" (Code (cargoToml <> (if null depLines then "" else MT.unlines ("" : "[dependencies]" : depLines))))
            , MS.Dir "src" [MS.File "lib.rs" (Code (rustStandaloneLib paths))]
            ]
      (_ MS.:/ tree) <- MS.writeDirectoryWith (\f c -> MT.writeFile f (unCode c)) (out MS.:/ MS.Dir l (ts <> (if l == "rust" then crate else [])))
      case MS.failures tree of
        [] -> return True
        errs -> do
          mapM_ (\e -> hPutStrLn stderr ("Error: cannot write " <> show e)) errs
          return False
    filesUnder prefix = concatMap (filesAt prefix)
    filesAt prefix (MS.Dir n cs) = filesUnder (prefix <> [MT.pack n]) cs
    filesAt prefix (MS.File n _) = [prefix <> [MT.pack (MS.dropExtension n)]]
    filesAt _ _ = []
    cargoToml =
      MT.unlines
        [ "[package]"
        , "name = \"mlc_types\""
        , "version = \"0.0.0\""
        , "edition = \"2021\""
        , ""
        , "[lib]"
        , "path = \"src/lib.rs\""
        , ""
        , "[workspace]"
        ]

-- | Record or list library origins (PKG-5).
cmdLibrary :: LibraryCommand -> Config.Config -> BuildConfig -> IO Bool
cmdLibrary (LibraryAdd lib origin) config buildConfig =
  MM.runMorlocMonad Nothing 0 config buildConfig action >>= MM.writeMorlocReturn
  where
    action = case Mod.parseOrigin (T.pack origin) of
      Nothing -> MM.throwRejected $
        squotes (pretty origin) <+> "is not an origin; write host:owner, e.g. github:weena"
      Just o -> Mod.addOrigin (T.pack lib) o
cmdLibrary LibraryList config buildConfig =
  MM.runMorlocMonad Nothing 0 config buildConfig action >>= MM.writeMorlocReturn
  where
    action = do
      origins <- Mod.loadOrigins
      liftIO . forM_ (Map.toList origins) $ \(lib, o) ->
        putStrLn (T.unpack lib <> "  " <> T.unpack (Mod.renderOrigin o)
          <> if Map.member lib Mod.shippedOrigins then "  (shipped)" else "")

-- | Print, as JSON, the contract versions this compiler emits: the ABI version,
-- the envspec_version, and the lang-support schema_version. The environment
-- manager reads this (CI inlines it into the release manifest) to gate on
-- compatibility before installing a release, and runs it on an installed compiler
-- for doctor checks. Every value comes from the central definitions
-- (Morloc.Version / Morloc.Abi), so it can never drift from what the compiler
-- actually writes.
cmdVersions :: VersionsCommand -> IO Bool
cmdVersions _ = do
  TIO.putStrLn $
    jsonObj
      [ ("morloc_version", jsonStr (MT.pack versionStr))
      , ("abi_version", jsonInt abiVersion)
      , ("envspec_version", jsonInt envspecVersion)
      , ("lang_support_schema", jsonStr langSupportSchemaVersion)
      , ("env_version", jsonStr envVersion)
      , ("plane_layout_version", jsonInt Mod.planeLayoutVersion)
      ]
  return True

-- | Emit the program's environment requirement spec (envspec.json) using only
-- the frontend -- parse + typecheck, no realization or codegen -- so a build
-- system can resolve declared dependencies BEFORE building. The package
-- dependencies come from statePackageMeta (populated by the frontend over the
-- whole module DAG); the language set is derived from the sourced languages
-- mapped through 'LR.poolOf' so guest languages fold into their host pool
-- exactly as realization would (e.g. Futhark -> C++), without realizing.
cmdEnvspec :: EnvspecCommand -> Int -> Config.Config -> BuildConfig -> IO Bool
cmdEnvspec args _ config buildConfig = do
  (path, code) <- readScript False (envspecScript args)
  ((eresult, _), st) <-
    MM.runMorlocMonad Nothing 0 config buildConfig (M.typecheckFrontend path code)
  case eresult of
    Left e -> do
      -- Errors go to stderr: a caller (mim) captures stdout for the
      -- envspec JSON, so a diagnostic on stdout would be swallowed, not shown.
      hPutDoc stderr (MM.makeMorlocError st e <> "\n")
      return False
    Right _ -> do
      let registry = stateLangRegistry st
          srcs = concat (GMap.elems (stateSources st))
          langs = unique (map (LR.poolOf registry . srcLang) srcs)
      case ES.buildEnvSpec versionStr langs (statePackageMeta st) of
        Left e -> do
          -- A cross-module conda channel conflict; diagnostics go to stderr so a
          -- caller capturing stdout for the JSON is not fed an error.
          hPutStrLn stderr (MT.unpack e)
          return False
        Right spec -> do
          TIO.putStr (ES.renderEnvSpec spec)
          return True

cmdNew :: NewCommand -> IO Bool
cmdNew args = do
  let pkgFile = "package.yaml"
  exists <- doesFileExist pkgFile
  if exists
    then do
      hPutStrLn stderr "Error: package.yaml already exists. Remove it first or use a different directory."
      return False
    else do
      name <-
        if null (newName args)
          then takeFileName <$> getCurrentDirectory
          else return (newName args)
      writeFile pkgFile (Mod.newPackageYaml name)
      hPutStrLn stderr $ "Created package.yaml for '" ++ name ++ "'"
      return True

prettyDAG :: DAG MVar e ExprI -> MDoc
prettyDAG m0 = vsep (map prettyEntry (Map.toList m0))
  where
    prettyEntry :: (MVar, (ExprI, [(MVar, e)])) -> MDoc
    prettyEntry (k, (n, _)) = block 4 (pretty k) (vsep [pretty n])

-- ======================================================================
-- List command
-- ======================================================================

-- Lightweight JSON types for reading manifests

data ModuleManifest = ModuleManifest
  { mmName :: T.Text
  , mmVersion :: T.Text
  , mmSynopsis :: T.Text
  , mmExports :: [(T.Text, T.Text)]
  , mmMorlocDeps :: [T.Text]
  }

data ProgramManifest = ProgramManifest
  { pmName :: T.Text
  , pmCommands :: [ProgramCommand]
  }

data ProgramCommand = ProgramCommand
  { pcName :: T.Text
  , pcReturnType :: T.Text
  , _pcArgSchemas :: [T.Text]
  , pcInternal :: Bool
  , pcGroup :: Maybe T.Text
    -- ^ The group a command is nested under, if any. A grouped command is
    -- reached as @<group> <name>@, so the group belongs to how it is
    -- invoked and not just to how it is displayed.
  }

-- | The commands a user can actually invoke. The compiler synthesizes a
-- hidden entry point for every @--' with:@ / @--' render:@ directive and
-- marks it @internal@; the nexus hides those, and so must anything else
-- that reports a program's command surface.
visibleCommands :: ProgramManifest -> [ProgramCommand]
visibleCommands = filter (not . pcInternal) . pmCommands

-- | What the user types to reach a command. A grouped command is a nested
-- subcommand, so its group is part of the invocation.
invocationOf :: ProgramCommand -> T.Text
invocationOf c = maybe n (\g -> g <> " " <> n) (pcGroup c)
  where n = pcName c

instance JSON.FromJSON ModuleManifest where
  parseJSON = JSON.withObject "ModuleManifest" $ \o ->
    ModuleManifest
      <$> (fromMaybe "" <$> ((<|>) <$> o JSON..:? "key" <*> o JSON..:? "name"))
      <*> o JSON..:? "version" JSON..!= ""
      <*> o JSON..:? "synopsis" JSON..!= ""
      <*> (o JSON..:? "exports" JSON..!= [] >>= mapM parseExport)
      <*> (o JSON..:? "morloc_dependencies" JSON..!= [] >>= mapM parseDepName)
    where
      parseExport = JSON.withObject "Export" $ \o ->
        (,) <$> o JSON..: "name" <*> o JSON..: "type"
      -- Only the name is needed for `morloc list`'s reverse-dep view.
      parseDepName = JSON.withObject "MorlocDep" (\o -> o JSON..: "name")

instance JSON.FromJSON ProgramManifest where
  parseJSON = JSON.withObject "ProgramManifest" $ \o ->
    ProgramManifest
      <$> o JSON..:? "name" JSON..!= ""
      <*> o JSON..:? "commands" JSON..!= []

instance JSON.FromJSON ProgramCommand where
  parseJSON = JSON.withObject "ProgramCommand" $ \o ->
    ProgramCommand
      <$> o JSON..: "name"
      <*> parseReturnType o
      <*> o JSON..:? "arg_schemas" JSON..!= []
      <*> o JSON..:? "internal" JSON..!= False
      <*> o JSON..:? "group"
    where
      -- What the command puts on standard output. A streaming command
      -- returns `()` and writes its data through a sink, so its `stream`
      -- object is the answer where it has one; otherwise the type lives
      -- inside the nested `return` object, beside the schema and
      -- description. A missing or malformed slot yields "", which the
      -- caller renders as a bare command name.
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

-- | Check if pattern is a subsequence of the target string (case-insensitive)
subsequenceMatch :: String -> String -> Bool
subsequenceMatch [] _ = True
subsequenceMatch _ [] = False
subsequenceMatch (p : ps) (t : ts)
  | toLower p == toLower t = subsequenceMatch ps ts
  | otherwise = subsequenceMatch (p : ps) ts

cmdList :: ListCommand -> Config.Config -> IO Bool
cmdList args config = do
  Mod.checkPlaneLayout config
  let fdbDir = Config.fdbDir config
      exeDir = Config.exeDir config
      libDir = Config.configLibrary config
      verbose = listVerbose args
      kind = listKind args
      pat = listPattern args

  -- Load module manifests
  allModules <-
    if kind /= Just ListPrograms
      then do
        loadModuleManifests fdbDir
      else return []

  -- Load program manifests
  allPrograms <-
    if kind /= Just ListModules
      then loadProgramManifests exeDir
      else return []

  -- Filter by pattern
  let modules = case pat of
        Nothing -> allModules
        Just p -> filter (\m -> subsequenceMatch p (T.unpack (mmName m))) allModules
      programs = case pat of
        Nothing -> allPrograms
        Just p -> filter (\m -> subsequenceMatch p (T.unpack (pmName m))) allPrograms

  -- For verbose mode, fill in exports from .loc files when manifest has none
  modules' <-
    if verbose > 0
      then mapM (fillModuleExports config) modules
      else return modules

  -- Print results
  if null modules' && null programs
    then putStrLn "No installed modules or programs found."
    else do
      if not (null modules')
        then do
          putStrLn "Modules:"
          mapM_ (printModule verbose) modules'
        else return ()
      if not (null programs)
        then do
          if not (null modules') then putStrLn "" else return ()
          putStrLn "Programs:"
          mapM_ (printProgram verbose) programs
        else return ()

  return True

-- | If a module has no exports in its manifest, scan its .loc file for type signatures
fillModuleExports :: Config.Config -> ModuleManifest -> IO ModuleManifest
fillModuleExports config m
  | not (null (mmExports m)) = return m
  | otherwise = case Mod.parseModuleKey (mmName m) of
     Left _ -> return m
     Right (mid, _) -> do
      let modDir = Mod.moduleInstallDir config mid
          modName = T.unpack (Mod.midName mid)
      mainFile <- findMainLocFile modDir modName
      case mainFile of
        Nothing -> return m
        Just f -> do
          sigs <- extractTypeSignatures f
          return m {mmExports = sigs}

-- | Extract top-level type signatures from a .loc file
extractTypeSignatures :: FilePath -> IO [(T.Text, T.Text)]
extractTypeSignatures path = do
  result <- try (TIO.readFile path) :: IO (Either SomeException T.Text)
  case result of
    Left _ -> return []
    Right content ->
      return
        . map parseSig
        . filter isTypeSig
        . T.lines
        $ content
  where
    isTypeSig ln =
      let stripped = T.stripStart ln
       in not (T.null stripped)
            && T.head stripped /= '-' -- not a comment
            && T.head stripped /= '{' -- not a block comment
            && T.isInfixOf " :: " stripped
            && not (T.isPrefixOf "type " stripped)
            && not (T.isPrefixOf "source " stripped)
            && not (T.isPrefixOf "import " stripped)
            && not (T.isPrefixOf "module " stripped)
            && not (T.isPrefixOf "class " stripped)
            && not (T.isPrefixOf "instance " stripped)

    parseSig ln =
      let (sigName, rest) = T.breakOn " :: " (T.stripStart ln)
          typ = T.strip (T.drop 4 rest) -- drop " :: "
       in (T.strip sigName, typ)

loadModuleManifests :: FilePath -> IO [ModuleManifest]
loadModuleManifests fdbDir = do
  (ms, bad) <- readModuleManifests fdbDir
  forM_ bad $ \(f, e) -> hPutStrLn stderr $ "warning: cannot read " <> f <> " (" <> e <> "); the modules it records are not listed"
  return ms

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

-- | After a forced install, rebuild every installed program whose sourced
-- files no longer hold what it was built from, since such a program refuses
-- to run (SRC-8). With @listOnly@, name them instead. False when a program is
-- left unable to run.
rebuildStalePrograms :: Bool -> FilePath -> IO Bool
rebuildStalePrograms listOnly exeDir = do
  stale <- findStalePrograms exeDir
  and <$> mapM (either unreadable rebuildOne) stale
  where
    unreadable what = do
      hPutStrLn stderr $
        "warning: cannot read " <> what
          <> ", so it cannot be checked for changed sources; rebuild it with `morloc make --install --force`"
      return True

    rebuildOne (name, changed, recipe) = do
      let what = "Installed program '" <> name <> "' sources files that changed (" <> intercalate ", " changed <> ")"
      case (listOnly, recipe) of
        (True, _) -> do
          hPutStrLn stderr $ what <> "; it will not run until it is rebuilt"
          return True
        (False, Nothing) -> do
          hPutStrLn stderr $ what <> ", and its build records no way to repeat it; rebuild it with `morloc make --install --force`"
          return False
        (False, Just r) -> do
          hPutStrLn stderr $ what <> "; rebuilding it"
          ok <- runRebuild r
          unless ok . hPutStrLn stderr $
            "Failed to rebuild '" <> name <> "'; it will not run until it is rebuilt"
          return ok

    runRebuild r = do
      exe <- getExecutablePath
      env0 <- getEnvironment
      let env' =
            [kv | kv@(k, _) <- env0, k /= langParamsEnvVar]
              ++ maybe [] (\v -> [(langParamsEnvVar, v)]) (rebuildLangParamsEnv r)
      result <- try (do
        (_, _, _, ph) <- SP.createProcess (SP.proc exe (rebuildArgs r)) {SP.cwd = Just (rebuildCwd r), SP.env = Just env'}
        SP.waitForProcess ph) :: IO (Either SomeException ExitCode)
      case result of
        Right ExitSuccess -> return True
        Right _ -> return False
        Left e -> do
          hPutStrLn stderr (show e)
          return False

-- | Installed programs, by name, whose recorded sourced files are missing or
-- changed, with those files and the recipe that repeats their build; and,
-- as Left, what cannot be read (a manifest, or the exe directory), with why.
findStalePrograms :: FilePath -> IO [Either String (String, [FilePath], Maybe RebuildRecipe)]
findStalePrograms exeDir = do
  exists <- doesDirectoryExist exeDir
  listed <- if exists then try (listDirectory exeDir) else return (Right [])
  case listed of
    Left (e :: SomeException) -> return [Left ("the installed program directory " <> exeDir <> " (" <> show e <> ")")]
    Right names -> catMaybes <$> mapM check (sort names)
  where
    check name = do
      let manifestPath = installedManifestPath (exeDir </> name)
      exists <- doesFileExist manifestPath
      if not exists
        then return Nothing
        else do
          bytes <- try (BL.readFile manifestPath) :: IO (Either SomeException BL.ByteString)
          case either (Left . show) Right bytes >>= JSON.eitherDecode >>= JSONT.parseEither (\v -> (,) v <$> manifestSources v) of
            Left e -> return (Just (Left ("the manifest of installed program '" <> name <> "' (" <> manifestPath <> ": " <> e <> ")")))
            Right (v, sources) -> do
              changed <- filterM isChanged sources
              return $
                if null changed
                  then Nothing
                  else Just (Right (name, map fst changed, JSONT.parseMaybe manifestRebuild v))

    isChanged (path, hash) = do
      exists <- doesFileExist path
      if exists
        then (/= hash) . PoolHash.poolHashHex <$> PoolHash.hashFiles [path]
        else return True

    manifestSources :: JSON.Value -> JSONT.Parser [(FilePath, T.Text)]
    manifestSources = JSON.withObject "manifest" $ \o -> do
      pools <- o JSON..:? "pools" JSON..!= []
      concat <$> mapM poolSources pools

    poolSources :: JSON.Value -> JSONT.Parser [(FilePath, T.Text)]
    poolSources = JSON.withObject "pool" $ \p -> do
      srcs <- p JSON..:? "sources" JSON..!= []
      mapM (JSON.withObject "source" (\s -> (,) <$> s JSON..: "path" <*> s JSON..: "hash")) srcs

    manifestRebuild :: JSON.Value -> JSONT.Parser RebuildRecipe
    manifestRebuild = JSON.withObject "manifest" $ \o -> do
      build <- o JSON..: "build"
      r <- build JSON..: "rebuild"
      RebuildRecipe <$> r JSON..: "cwd" <*> r JSON..: "args" <*> r JSON..:? "lang_params_env"

-- | Load program manifests by scanning the exe directory. Each installed
-- program lives in @exe/<name>/@ with a @manifest.json@ written in place by
-- the build; the program's identity for listing is the subdirectory name.
loadProgramManifests :: FilePath -> IO [ProgramManifest]
loadProgramManifests exeDir = do
  result <- try (listDirectory exeDir) :: IO (Either SomeException [FilePath])
  case result of
    Left _ -> return []
    Right entries -> catMaybes <$> mapM loadOne entries
  where
    loadOne name = do
      let dir = exeDir </> name
          manifestPath = installedManifestPath dir
      isDir <- doesDirectoryExist dir
      hasManifest <- doesFileExist manifestPath
      if not (isDir && hasManifest)
        then return Nothing
        else do
          r <- try (BL.readFile manifestPath) :: IO (Either SomeException BL.ByteString)
          case r of
            Left _ -> return Nothing
            Right bs -> case JSON.eitherDecode bs of
              Right m -> return (Just m {pmName = T.pack name})
              Left _ -> return Nothing

printModule :: Int -> ModuleManifest -> IO ()
printModule verbose m = do
  let name = mmName m
      ver = if T.null (mmVersion m) then "" else " " <> T.unpack (mmVersion m)
      syn = if T.null (mmSynopsis m) then "" else "  " <> T.unpack (mmSynopsis m)
  putStrLn $ "  " <> T.unpack name <> ver <> syn
  if verbose > 0
    then mapM_ (\(n, t) -> putStrLn $ "    " <> T.unpack n <> " :: " <> T.unpack t) (mmExports m)
    else return ()

printProgram :: Int -> ProgramManifest -> IO ()
printProgram verbose p = do
  let name = pmName p
      cmds = visibleCommands p
      cmdCount = length cmds
      summary = show cmdCount <> " command" <> (if cmdCount /= 1 then "s" else "")
  putStrLn $ "  " <> T.unpack name <> "  " <> summary
  if verbose > 0
    then
      mapM_ (\c -> putStrLn $ "    " <> T.unpack (invocationOf c) <> " :: " <> T.unpack (pcReturnType c)) cmds
    else return ()

-- ======================================================================
-- Uninstall command
-- ======================================================================

cmdUninstall :: UninstallCommand -> Config.Config -> IO Bool
cmdUninstall args config = do
  Mod.checkPlaneLayout config
  let fdbDir = Config.fdbDir config
      libDir = Config.configLibrary config
      binDir = Config.configHome config </> "bin"
      exeDir = Config.exeDir config
      dryRun = uninstallDryRun args
      kind = uninstallKind args

  names <- if uninstallAll args
    then do
      fdbExists <- doesDirectoryExist fdbDir
      if not fdbExists
        then return []
        else do
          entries <- listDirectory fdbDir
          let stemKey stem = case break (== '.') stem of
                (lib, '.' : name) -> T.unpack (Mod.moduleKey (Mod.ModuleId (T.pack lib) (T.pack name)))
                _ -> stem
              moduleNames = [stemKey (dropExtension f) | f <- entries, ".module" `isSuffixOf` f]
          return moduleNames
    else return (uninstallNames args)

  if null names
    then do
      if uninstallAll args
        then putStrLn "No modules installed"
        else putStrLn "No module names specified. Use --all to uninstall all modules."
      return True
    else do
      let skipDepCheck = uninstallAll args
      allPassed <- mapM (\name -> uninstallOne config fdbDir libDir binDir exeDir dryRun skipDepCheck kind name) names
      let anyRemoved = or allPassed

      -- Regenerate completions if anything was actually removed
      if anyRemoved && not dryRun
        then Completion.regenerateCompletions False (Config.exeDir config) (Config.configHome config </> "completions")
        else return ()

      return True

uninstallOne ::
  Config.Config -> FilePath -> FilePath -> FilePath -> FilePath -> Bool -> Bool -> Maybe ListKind -> String -> IO Bool
uninstallOne config fdbDir _ binDir exeDir dryRun skipDepCheck kind name = do
  let mayMid = either (const Nothing) (Just . fst) (Mod.parseModuleKey (T.pack name))
      moduleManifest = maybe (fdbDir </> name ++ ".module") (\m -> fdbDir </> Mod.moduleStem m ++ ".module") mayMid

  hasModule <- doesFileExist moduleManifest
  hasModuleDir <- maybe (return False) (doesDirectoryExist . Mod.moduleInstallDir config) mayMid
  let moduleDir = maybe "" (Mod.moduleInstallDir config) mayMid
  -- A program is identified by its exe/<name>/ build directory (which
  -- holds manifest.json), not an fdb entry.
  exeDirPath <- installedProgramDir exeDir name
  let hasProgram = maybe False (const True) exeDirPath

  let removeModule = (hasModule || hasModuleDir) && kind /= Just ListPrograms
      removeProgram = hasProgram && kind /= Just ListModules

  if not removeModule && not removeProgram
    then do
      putStrLn $ "Nothing found for '" <> name <> "'"
      return False
    else do
      -- Reverse dependency check for modules (skip when uninstalling all)
      if removeModule
        then do
          if not skipDepCheck then checkReverseDeps fdbDir name else return ()
          if dryRun
            then do
              putStrLn $ "Would uninstall module '" <> name <> "'"
              if hasModuleDir
                then putStrLn $ "  Remove: " <> moduleDir
                else return ()
              if hasModule
                then putStrLn $ "  Remove: " <> moduleManifest
                else return ()
            else do
              if hasModuleDir
                then do
                  removeDirectoryRecursive moduleDir
                  rest <- listDirectory (takeDirectory moduleDir)
                  if null rest then MS.removeDirectory (takeDirectory moduleDir) else return ()
                else return ()
              if hasModule then removeFile moduleManifest else return ()
              -- Symmetric with install: wipe per-language exposed copies so
              -- headers / Python pkgs / R scripts don't outlive the module.
              forM_ mayMid (Mod.wipeExposed config)
              hPutStrLn stderr $ "Uninstalled module '" <> name <> "'"
        else return ()

      if removeProgram
        then do
          let binPath = binDir </> name
          binExists <- doesFileExist binPath
          if dryRun
            then do
              putStrLn $ "Would uninstall program '" <> name <> "'"
              if binExists then putStrLn $ "  Remove: " <> binPath else return ()
              case exeDirPath of
                Just d -> putStrLn $ "  Remove: " <> d
                Nothing -> return ()
            else do
              if binExists then removeFile binPath else return ()
              case exeDirPath of
                Just d -> removeDirectoryRecursive d
                Nothing -> return ()
              hPutStrLn stderr $ "Uninstalled program '" <> name <> "'"
        else return ()

      return (removeModule || removeProgram)

-- | Check if any other modules depend on the one being uninstalled
checkReverseDeps :: FilePath -> String -> IO ()
checkReverseDeps fdbDir name = do
  (ms, bad) <- readModuleManifests fdbDir
  let nameT = T.pack name
  forM_ ms $ \m ->
    when (nameT `elem` mmMorlocDeps m && mmName m /= nameT) $
      putStrLn $ "Warning: module '" <> T.unpack (mmName m) <> "' depends on '" <> name <> "'"
  forM_ bad $ \(f, e) ->
    hPutStrLn stderr $ "warning: cannot read " <> f <> " (" <> e <> "); cannot tell whether what it records depends on '" <> name <> "'"
