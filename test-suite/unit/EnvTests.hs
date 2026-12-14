{- |
Module      : EnvTests
Description : The compiler's environment variables against model/runtime/env.tsv
-}
module EnvTests (envTests) where

import Data.List (isInfixOf, isPrefixOf, sort)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import qualified Morloc.Data.Text as MT
import qualified Morloc.Env as Env
import Morloc.Module (setupScriptEnv)
import Morloc.Version (envVersion)

envTests :: TestTree
envTests = testGroup "environment variables"
  [ testCase "every variable the compiler names is declared with its kind in env.tsv" $ do
      rows <- map (splitOn '\t') . drop 1 . lines <$> readFile "model/runtime/env.tsv"
      let declared = [(n, k) | (n : k : _) <- rows]
      mapM_ (check declared) Env.allVars
  , testCase "the retired names are the retired rows of env.tsv" $ do
      rows <- map (splitOn '\t') . drop 1 . lines <$> readFile "model/runtime/env.tsv"
      sort Env.retired @?= sort [(n, d) | [n, _, _, "retired", d] <- rows]
  , testCase "a retired name is an error naming its replacement" $ do
      let says xs env = case Env.environmentProblem env of
            Nothing -> assertFailure ("no error for " <> show env)
            Just e -> mapM_ (\x -> assertBool (e <> " lacks " <> x) (x `isInfixOf` e)) xs
      says ["MORLOC_NO_SHM", "retired", "MORLOC_SHM=off"] [("MORLOC_NO_SHM", "1")]
      says ["MORLOC_BUILD_HOOK", "_MORLOC_BUILD_HOOK", "upgrade mim"] [("MORLOC_BUILD_HOOK", "/x/mim"), ("PATH", "/bin")]
      Env.environmentProblem [("MORLOC_NO_SHM", ""), ("MORLOC_SHM", "off")] @?= Nothing
  , testCase "the names a pre-table mim exports are each refused" $ do
      let exported =
            [ ("MORLOC_ENV", "container")
            , ("MORLOC_BUILD_HOOK", "/opt/morloc-runtime/mim")
            , ("MORLOC_BIN", "/opt/morloc-runtime/morloc")
            , ("MORLOC_PIXI", "/opt/pixi/bin/pixi")
            , ("MORLOC_PIXI_DIR", "/env")
            , ("MORLOC_ENV_STORE", "/opt/morloc-state")
            , ("MORLOC_BIN_LINK_DIR", "")
            ]
      assertBool "the whole set is refused" (Env.environmentProblem exported /= Nothing)
      mapM_
        ( \(n, v) -> case Env.environmentProblem [(n, v)] of
            Nothing -> assertBool (n <> " is not refused") (null v)
            Just e -> assertBool e (not (null v) && ("_" <> n) `isInfixOf` e && "upgrade mim" `isInfixOf` e)
        )
        exported
  , testCase "a manager must name this env_version" $ do
      let says xs env = case Env.environmentProblem env of
            Nothing -> assertFailure ("no error for " <> show env)
            Just e -> mapM_ (\x -> assertBool (e <> " lacks " <> x) (x `isInfixOf` e)) xs
      Env.environmentProblem [] @?= Nothing
      Env.environmentProblem [("_MORLOC_ENV", "e"), ("_MORLOC_ENV_CONTRACT", "1")] @?= Nothing
      Env.environmentProblem [("_MORLOC_ENV_CONTRACT", "01")] @?= Nothing
      Env.environmentProblem [("_MORLOC_ENV", "")] @?= Nothing
      says ["_MORLOC_ENV_CONTRACT", "unset", "upgrade the manager"] [("_MORLOC_ENV", "e")]
      says ["env_version 2", MT.unpack envVersion, "upgrade morloc"] [("_MORLOC_ENV", "e"), ("_MORLOC_ENV_CONTRACT", "2")]
      says ["env_version 0", "upgrade the manager"] [("_MORLOC_ENV_CONTRACT", "0")]
      says ["not a decimal integer"] [("_MORLOC_ENV_CONTRACT", "1.0")]
  , testCase "a boolean takes four words each way in any case, and empty is unset" $ do
      mapM_ (\w -> Env.parseFlag w @?= Right (Just True)) ["1", "true", "TRUE", "yes", "On"]
      mapM_ (\w -> Env.parseFlag w @?= Right (Just False)) ["0", "false", "No", "OFF"]
      Env.parseFlag "" @?= Right Nothing
      mapM_ (\w -> assertBool w (isLeft (Env.parseFlag w))) ["2", " 1", "1 ", "y", "enable", "truee"]
  , testCase "a setup script's variable replaces an inherited one of the same name" $ do
      let merged = setupScriptEnv [("MORLOC_HOME", "/old"), ("PATH", "/bin")] [("MORLOC_HOME", "/new")]
      sort merged @?= [("MORLOC_HOME", "/new"), ("PATH", "/bin")]
  ]
  where
    check declared v = case lookup (Env.varName v) declared of
      Nothing -> assertFailure (Env.varName v <> " is not in model/runtime/env.tsv")
      Just k -> assertBool (Env.varName v <> " is " <> k <> " in env.tsv") (kindMatches (Env.varKind v) k)
    kindMatches Env.KBool k = k == "bool"
    kindMatches Env.KPath k = k == "path"
    kindMatches Env.KText k = k == "text"
    kindMatches Env.KEnum k = "enum(" `isPrefixOf` k
    kindMatches Env.KInt k = k == "int"
    isLeft = either (const True) (const False)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn c rest
