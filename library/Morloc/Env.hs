{- |
Module      : Morloc.Env
Description : Every environment variable the compiler reads or sets
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0

The names and kinds here are checked against @model/runtime/env.tsv@, which
the runtime's table generates (model/runtime/env.md ENV-2).
-}
module Morloc.Env
  ( Kind (..)
  , Var (..)
  , allVars
  , parseFlag
  , lookupPath
  , lookupText
  , lookupFlag
  , retired
  , environmentProblem
  , checkEnvironment
  -- * Variables
  , home
  , state
  , runtimeDir
  , langParams
  , binLink
  , binLinkDir
  , workspace
  , managedEnv
  , immutable
  , buildHook
  , bin
  , strictConda
  , initIncremental
  , initVerbose
  , envContract
  , progName
  , poolHash
  , moduleName
  , moduleLibrary
  , moduleVersion
  , moduleDir
  , planeDir
  , exposeCppDir
  , exposePyDir
  , exposeRDir
  , exposeLibDir
  , testShadowElaborate
  , testMoves
  , testEmitOnly
  , testStandalone
  , testStandaloneMusl
  , testCppCheapCheck
  , testCppFormProbe
  , testSelect
  , testShard
  , testGoldenSnapshot
  , testWriteSchemaCorpus
  ) where

import Data.Char (isDigit, toLower)
import qualified Morloc.Data.Text as MT
import Morloc.Version (envVersion)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

data Kind = KBool | KPath | KText | KEnum | KInt
  deriving (Eq, Show)

data Var = Var {varName :: String, varKind :: Kind}
  deriving (Eq, Show)

home, state, runtimeDir, langParams, binLink, binLinkDir, workspace :: Var
home = Var "MORLOC_HOME" KPath
state = Var "MORLOC_STATE" KPath
runtimeDir = Var "MORLOC_RUNTIME_DIR" KPath
langParams = Var "MORLOC_LANG_PARAMS" KText
binLink = Var "MORLOC_BIN_LINK" KBool
binLinkDir = Var "MORLOC_BIN_LINK_DIR" KPath
workspace = Var "MORLOC_WORKSPACE" KPath

managedEnv, immutable, buildHook, bin, strictConda, initIncremental, initVerbose, envContract, progName, poolHash :: Var
managedEnv = Var "_MORLOC_ENV" KText
immutable = Var "_MORLOC_IMMUTABLE" KBool
buildHook = Var "_MORLOC_BUILD_HOOK" KPath
bin = Var "_MORLOC_BIN" KPath
strictConda = Var "_MORLOC_STRICT_CONDA" KBool
initIncremental = Var "_MORLOC_INIT_INCREMENTAL" KBool
initVerbose = Var "_MORLOC_INIT_VERBOSE" KBool
envContract = Var "_MORLOC_ENV_CONTRACT" KInt
progName = Var "_MORLOC_PROG_NAME" KText
poolHash = Var "_MORLOC_POOL_HASH" KText

moduleName, moduleLibrary, moduleVersion, moduleDir, planeDir, exposeCppDir, exposePyDir, exposeRDir, exposeLibDir :: Var
moduleName = Var "MORLOC_MODULE_NAME" KText
moduleLibrary = Var "MORLOC_MODULE_LIBRARY" KText
moduleVersion = Var "MORLOC_MODULE_VERSION" KText
moduleDir = Var "MORLOC_MODULE_DIR" KPath
planeDir = Var "MORLOC_PLANE_DIR" KPath
exposeCppDir = Var "MORLOC_EXPOSE_CPP_DIR" KPath
exposePyDir = Var "MORLOC_EXPOSE_PY_DIR" KPath
exposeRDir = Var "MORLOC_EXPOSE_R_DIR" KPath
exposeLibDir = Var "MORLOC_EXPOSE_LIB_DIR" KPath

testShadowElaborate, testMoves, testEmitOnly, testStandalone, testStandaloneMusl, testCppCheapCheck, testCppFormProbe, testSelect, testShard, testGoldenSnapshot, testWriteSchemaCorpus :: Var
testShadowElaborate = Var "MORLOC_TEST_SHADOW_ELABORATE" KBool
testMoves = Var "MORLOC_TEST_MOVES" KBool
testEmitOnly = Var "MORLOC_TEST_EMIT_ONLY" KBool
testStandalone = Var "MORLOC_TEST_STANDALONE" KPath
testStandaloneMusl = Var "MORLOC_TEST_STANDALONE_MUSL" KBool
testCppCheapCheck = Var "MORLOC_TEST_CPP_CHEAP_CHECK" KBool
testCppFormProbe = Var "MORLOC_TEST_CPP_FORM_PROBE" KBool
testSelect = Var "MORLOC_TEST_SELECT" KEnum
testShard = Var "MORLOC_TEST_SHARD" KText
testGoldenSnapshot = Var "MORLOC_TEST_GOLDEN_SNAPSHOT" KPath
testWriteSchemaCorpus = Var "MORLOC_TEST_WRITE_SCHEMA_CORPUS" KBool

allVars :: [Var]
allVars =
  [ home, state, runtimeDir, langParams, binLink, binLinkDir, workspace
  , managedEnv, immutable, buildHook, bin, strictConda, initIncremental, initVerbose, envContract, progName, poolHash
  , moduleName, moduleLibrary, moduleVersion, moduleDir, planeDir, exposeCppDir, exposePyDir, exposeRDir, exposeLibDir
  , testShadowElaborate, testMoves, testEmitOnly, testStandalone, testStandaloneMusl, testCppCheapCheck, testCppFormProbe, testSelect, testShard, testGoldenSnapshot
  , testWriteSchemaCorpus
  ]

-- | ENV-11: names morloc no longer reads, with what replaced each; the
-- @retired@ rows of env.tsv.
retired :: [(String, String)]
retired =
  [ ("MORLOC_NO_SHM", "Use MORLOC_SHM=off")
  , ("MORLOC_SKIP_NULL_CHECK", "Use MORLOC_NULL_CHECK=off")
  , ("MORLOC_SKIP_UTF8_CHECK", "Use MORLOC_UTF8_CHECK=off")
  , ("MORLOC_EVAL_ALLOW_NO_AUTH", "Use MORLOC_EVAL_AUTH=off")
  , ("MORLOC_INLINE_SIZE", "Use MORLOC_INLINE_BYTES")
  , ("MORLOC_DEBUG_CACHE_MAX", "Use MORLOC_DEBUG_CACHE_MAX_BYTES")
  , ("MORLOC_R_GC_BUDGET", "Use MORLOC_R_GC_BUDGET_BYTES")
  , ("MORLOC_FORK_HEAP_PAD", "Use MORLOC_FORK_HEAP_PAD_BYTES")
  , ("MORLOC_SHM_STATS", "Use MORLOC_SHM_STATS_PATH")
  , ("MORLOC_TRACE_CLOSE", "Use MORLOC_TRACE=ipc")
  , ("MORLOC_ARROW_STATS", "Use MORLOC_TRACE=arrow")
  , ("MORLOC_RUST_DIR", "Use MORLOC_RUNTIME_DIR")
  , ("MORLOC_PAR_POOL", "Removed, with no replacement")
  , ("MORLOC_PY_POOL", "Removed, with no replacement")
  , ("MORLOC_RUN_BASE", "Removed, with no replacement")
  , ("MORLOC_ENV", "Use _MORLOC_ENV and _MORLOC_ENV_CONTRACT; upgrade mim")
  , ("MORLOC_IMMUTABLE", "Use _MORLOC_IMMUTABLE; upgrade mim")
  , ("MORLOC_BUILD_HOOK", "Use _MORLOC_BUILD_HOOK; upgrade mim")
  , ("MORLOC_BIN", "Use _MORLOC_BIN; upgrade mim")
  , ("MORLOC_STRICT_CONDA", "Use _MORLOC_STRICT_CONDA; upgrade mim")
  , ("MORLOC_INIT_INCREMENTAL", "Use _MORLOC_INIT_INCREMENTAL; upgrade mim")
  , ("MORLOC_ENV_STORE", "Use _MORLOC_ENV_STORE; upgrade mim")
  , ("MORLOC_PIXI", "Use _MORLOC_PIXI; upgrade mim")
  , ("MORLOC_PIXI_DIR", "Use _MORLOC_PIXI_DIR; upgrade mim")
  , ("MORLOC_INIT_VERBOSE", "Use _MORLOC_INIT_VERBOSE")
  , ("MORLOC_NEXUS_PATH", "Use _MORLOC_NEXUS_PATH")
  , ("MORLOC_MANIFEST_PATH", "Use _MORLOC_MANIFEST_PATH")
  , ("MORLOC_NEXUS_STDIO_SOCK", "Use _MORLOC_NEXUS_STDIO_SOCK")
  , ("MORLOC_STDOUT", "Use _MORLOC_STDOUT")
  , ("MORLOC_CODE_CHECKS", "Use _MORLOC_CODE_CHECKS")
  , ("MORLOC_PROGRAM_SKIPS_UTF8_CHECK", "Use _MORLOC_PROGRAM_UTF8_CHECK=off")
  , ("MORLOC_LIFELINE", "Use _MORLOC_LIFELINE")
  , ("MORLOC_BUILD_ID", "Use _MORLOC_BUILD_ID")
  , ("MORLOC_POOL_HASH", "Use _MORLOC_POOL_HASH")
  , ("MORLOC_BENCH_RECORDS", "Use _MORLOC_BENCH_RECORDS")
  , ("MORLOC_RUN_DIR", "Use _MORLOC_RUN_DIR")
  , ("MORLOC_RUN_PARENT_PID", "Use _MORLOC_RUN_PARENT_PID")
  , ("MORLOC_PROG_NAME", "Use _MORLOC_PROG_NAME")
  , ("MORLOC_CHECK_OWNERSHIP", "Removed, with no replacement")
  , ("MORLOC_TEST_CHECK_OWNERSHIP", "Removed, with no replacement")
  , ("MORLOC_NO_MOVES", "Use MORLOC_TEST_MOVES=off")
  , ("MORLOC_FORBID_SELF_CALL", "Use MORLOC_TEST_SELF_CALL=off")
  , ("MORLOC_ARROW_NO_BORROW", "Use MORLOC_TEST_ARROW_BORROW=off")
  , ("MORLOC_SHADOW_ELABORATE", "Use MORLOC_TEST_SHADOW_ELABORATE")
  , ("MORLOC_REQUIRE_NAMESPACES", "Use MORLOC_TEST_REQUIRE_NAMESPACES")
  , ("MORLOC_LAYOUT_PROP_CASES", "Use MORLOC_TEST_LAYOUT_PROP_CASES")
  , ("MORLOC_LAYOUT_PROP_SEED", "Use MORLOC_TEST_LAYOUT_PROP_SEED")
  , ("MORLOC_BENCH_SCALE", "Use MORLOC_TEST_BENCH_SCALE")
  , ("MORLOC_BENCH_ONLY", "Use MORLOC_TEST_BENCH_ONLY")
  , ("MORLOC_BENCH_STREAM", "Use MORLOC_TEST_BENCH_STREAM")
  , ("MORLOC_BENCH_SCHEMA", "Use MORLOC_TEST_BENCH_SCHEMA")
  , ("MORLOC_GOLDEN_SNAPSHOT", "Use MORLOC_TEST_GOLDEN_SNAPSHOT")
  , ("MORLOC_WRITE_SCHEMA_CORPUS", "Use MORLOC_TEST_WRITE_SCHEMA_CORPUS")
  , ("MORLOC_STRESS_LANGS", "Use MORLOC_TEST_STRESS_LANGS")
  , ("MORLOC_STRESS_WORKLOADS", "Use MORLOC_TEST_STRESS_WORKLOADS")
  , ("MORLOC_MANAGER", "Use MORLOC_TEST_MANAGER")
  , ("MORLOC_CLASSIFIER_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_FOLD_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_LEAF_PROPS_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_ORIGIN_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_PANIC_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_RAW_WRITE_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_RUNTIME_FAILURE_TEST_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_SHM17_CHILD", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_POOL_DEATH_SCENARIO", "Use MORLOC_TEST_CHILD")
  , ("MORLOC_REAP_WAITS_SCENARIO", "Use MORLOC_TEST_CHILD")
  ]

-- | ENV-11 and ENV-12 over an environment: the first retired name that is
-- set, else a contract the manager names that is not this one.
environmentProblem :: [(String, String)] -> Maybe String
environmentProblem env =
  case [(n, v, d) | (n, d) <- retired, Just v <- [get n]] of
    ((n, v, d) : _) -> Just (n <> "=" <> show v <> ": retired, and morloc no longer reads it. " <> d <> ".")
    [] -> contract (get (varName envContract))
  where
    get n = nonEmpty (lookup n env)
    ours = takeWhile (/= '.') (MT.unpack envVersion)
    contractName = varName envContract
    contract Nothing = case get (varName managedEnv) of
      Nothing -> Nothing
      Just _ ->
        Just
          ( contractName <> " is unset, but " <> varName managedEnv
              <> " is: the manager that started morloc does not speak env_version "
              <> MT.unpack envVersion <> "; upgrade the manager (mim)"
          )
    contract (Just theirs)
      | null theirs || not (all isDigit theirs) =
          Just (contractName <> "=" <> show theirs <> ": not a decimal integer")
      | strip theirs == strip ours = Nothing
      | otherwise =
          Just
            ( contractName <> "=" <> show theirs <> ": the manager speaks env_version " <> theirs
                <> ", but morloc speaks env_version " <> MT.unpack envVersion <> "; "
                <> (if newer theirs ours then "upgrade morloc" else "upgrade the manager (mim)")
            )
    strip x = case dropWhile (== '0') x of
      "" -> "0"
      y -> y
    newer a b = (length (strip a), strip a) > (length (strip b), strip b)

-- | End the compiler if the environment sets a retired name or a manager
-- contract this compiler does not speak.
checkEnvironment :: IO ()
checkEnvironment = do
  env <- getEnvironment
  case environmentProblem env of
    Nothing -> return ()
    Just why -> do
      hPutStrLn stderr ("Error: " <> why)
      exitWith (ExitFailure 2)

-- | ENV-3: the empty string is unset ('Right Nothing'); an unknown word is 'Left'.
parseFlag :: String -> Either String (Maybe Bool)
parseFlag "" = Right Nothing
parseFlag s
  | w `elem` ["1", "true", "yes", "on"] = Right (Just True)
  | w `elem` ["0", "false", "no", "off"] = Right (Just False)
  | otherwise = Left "not a boolean; use 1, true, yes or on, or 0, false, no or off"
  where
    w = map toLower s

-- | ENV-6: an empty value is unset.
lookupPath :: Var -> IO (Maybe FilePath)
lookupPath v = nonEmpty <$> lookupEnv (varName v)

lookupText :: Var -> IO (Maybe String)
lookupText = lookupPath

-- | The flag's value, or the default when unset; an invalid value ends the
-- compiler with an error naming the variable and the value.
lookupFlag :: Var -> Bool -> IO Bool
lookupFlag v def = do
  raw <- lookupEnv (varName v)
  case maybe (Right Nothing) parseFlag raw of
    Right x -> return (maybe def id x)
    Left why -> do
      hPutStrLn stderr ("Error: " <> varName v <> "=" <> show (maybe "" id raw) <> ": " <> why)
      exitWith (ExitFailure 2)

nonEmpty :: Maybe String -> Maybe String
nonEmpty (Just s) | not (null s) = Just s
nonEmpty _ = Nothing
