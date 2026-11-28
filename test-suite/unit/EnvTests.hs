{- |
Module      : EnvTests
Description : The compiler's environment variables against model/runtime/env.tsv
-}
module EnvTests (envTests) where

import Data.List (isPrefixOf, sort)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import qualified Morloc.Env as Env
import Morloc.Module (setupScriptEnv)

envTests :: TestTree
envTests = testGroup "environment variables"
  [ testCase "every variable the compiler names is declared with its kind in env.tsv" $ do
      rows <- map (splitOn '\t') . drop 1 . lines <$> readFile "model/runtime/env.tsv"
      let declared = [(n, k) | (n : k : _) <- rows]
      mapM_ (check declared) Env.allVars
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
    isLeft = either (const True) (const False)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn c rest
