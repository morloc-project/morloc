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
  -- * Variables
  , home
  , state
  , runtimeDir
  , langParams
  , binLink
  , binLinkDir
  , managedEnv
  , immutable
  , buildHook
  , bin
  , strictConda
  , initIncremental
  , initVerbose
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
  , testShadowElaborate
  , testCheckOwnership
  , testMoves
  , testSelect
  , testShard
  , testGoldenSnapshot
  , testWriteSchemaCorpus
  ) where

import Data.Char (toLower)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

data Kind = KBool | KPath | KText | KEnum
  deriving (Eq, Show)

data Var = Var {varName :: String, varKind :: Kind}
  deriving (Eq, Show)

home, state, runtimeDir, langParams, binLink, binLinkDir :: Var
home = Var "MORLOC_HOME" KPath
state = Var "MORLOC_STATE" KPath
runtimeDir = Var "MORLOC_RUNTIME_DIR" KPath
langParams = Var "MORLOC_LANG_PARAMS" KText
binLink = Var "MORLOC_BIN_LINK" KBool
binLinkDir = Var "MORLOC_BIN_LINK_DIR" KPath

managedEnv, immutable, buildHook, bin, strictConda, initIncremental, initVerbose, progName, poolHash :: Var
managedEnv = Var "_MORLOC_ENV" KText
immutable = Var "_MORLOC_IMMUTABLE" KBool
buildHook = Var "_MORLOC_BUILD_HOOK" KPath
bin = Var "_MORLOC_BIN" KPath
strictConda = Var "_MORLOC_STRICT_CONDA" KBool
initIncremental = Var "_MORLOC_INIT_INCREMENTAL" KBool
initVerbose = Var "_MORLOC_INIT_VERBOSE" KBool
progName = Var "_MORLOC_PROG_NAME" KText
poolHash = Var "_MORLOC_POOL_HASH" KText

moduleName, moduleLibrary, moduleVersion, moduleDir, planeDir, exposeCppDir, exposePyDir, exposeRDir :: Var
moduleName = Var "MORLOC_MODULE_NAME" KText
moduleLibrary = Var "MORLOC_MODULE_LIBRARY" KText
moduleVersion = Var "MORLOC_MODULE_VERSION" KText
moduleDir = Var "MORLOC_MODULE_DIR" KPath
planeDir = Var "MORLOC_PLANE_DIR" KPath
exposeCppDir = Var "MORLOC_EXPOSE_CPP_DIR" KPath
exposePyDir = Var "MORLOC_EXPOSE_PY_DIR" KPath
exposeRDir = Var "MORLOC_EXPOSE_R_DIR" KPath

testShadowElaborate, testCheckOwnership, testMoves, testSelect, testShard, testGoldenSnapshot, testWriteSchemaCorpus :: Var
testShadowElaborate = Var "MORLOC_TEST_SHADOW_ELABORATE" KBool
testCheckOwnership = Var "MORLOC_TEST_CHECK_OWNERSHIP" KBool
testMoves = Var "MORLOC_TEST_MOVES" KBool
testSelect = Var "MORLOC_TEST_SELECT" KEnum
testShard = Var "MORLOC_TEST_SHARD" KText
testGoldenSnapshot = Var "MORLOC_TEST_GOLDEN_SNAPSHOT" KPath
testWriteSchemaCorpus = Var "MORLOC_TEST_WRITE_SCHEMA_CORPUS" KBool

allVars :: [Var]
allVars =
  [ home, state, runtimeDir, langParams, binLink, binLinkDir
  , managedEnv, immutable, buildHook, bin, strictConda, initIncremental, initVerbose, progName, poolHash
  , moduleName, moduleLibrary, moduleVersion, moduleDir, planeDir, exposeCppDir, exposePyDir, exposeRDir
  , testShadowElaborate, testCheckOwnership, testMoves, testSelect, testShard, testGoldenSnapshot
  , testWriteSchemaCorpus
  ]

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
