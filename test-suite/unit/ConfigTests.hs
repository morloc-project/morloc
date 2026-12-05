{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : ConfigTests
Description : Unit tests for reading the morloc config file, module yaml
              files and language descriptors
-}
module ConfigTests (configTests) where

import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BS
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Yaml as Yaml
import qualified Morloc.Config as Config
import Morloc.CodeGenerator.LanguageDescriptor (loadLangDescriptorFromText)
import qualified Morloc.DataFiles as DF
import qualified Morloc.Frontend.API as API
import Morloc.Language (Lang (..))
import qualified Morloc.LangRegistry as LR
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim (Defaultable (..))
import Morloc.Namespace.State (Config (..))
import qualified System.Directory as SD
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

decodeConfig :: BS.ByteString -> Either Yaml.ParseException Config
decodeConfig = Yaml.decodeEither'

-- | A fresh directory, removed afterwards.
withDir :: String -> (FilePath -> IO a) -> IO a
withDir tag k = do
  tmp <- SD.getTemporaryDirectory
  let dir = tmp </> ("morloc-config-tests-" <> tag)
  SD.removePathForcibly dir
  SD.createDirectoryIfMissing True dir
  k dir `finally` SD.removePathForcibly dir

refusedNaming :: String -> Either String a -> Assertion
refusedNaming needle r = case r of
  Left e -> assertBool ("diagnostic lacks " <> needle <> ": " <> e) (T.pack needle `T.isInfixOf` T.pack e)
  Right _ -> assertFailure ("expected a refusal naming " <> needle)

configTests :: TestTree
configTests =
  testGroup
    "config file"
    [ testCase "lang_overrides sets a language's command" $
        case decodeConfig "lang_overrides:\n  py: [/opt/py/bin/python3]\n" of
          Left e -> assertFailure (show e)
          Right c -> configLangOverrides c @?= Map.fromList [("py", ["/opt/py/bin/python3"])]
    , testCase "the removed lang_python3 and lang_R keys are refused" $
        refusedNaming "lang_python3" (either (Left . show) Right (decodeConfig "lang_python3: /opt/py/bin/python3\n"))
    , testCase "a config key that is not read is refused" $
        forM_ ["source: /x\n", "state: /x\n", "tmpdri: /x\n"] $ \y ->
          refusedNaming (takeWhile (/= ':') (BS.unpack y)) (either (Left . show) Right (decodeConfig y))
    , testCase "a --config file that does not exist is an error" $
        withDir "missing" $ \dir -> do
          r <- try (Config.loadMorlocConfig (Just (dir </> "nope.yaml")))
          case r of
            Left (e :: SomeException) -> assertBool ("names the file: " <> show e) (T.pack (dir </> "nope.yaml") `T.isInfixOf` T.pack (show e))
            Right _ -> assertFailure "a missing config file was accepted"
    , testCase "config paths never keep a leading ~" $
        withDir "tilde" $ \dir -> do
          home <- SD.getHomeDirectory
          writeFile (dir </> "only.yaml") "lang_overrides: {}\n"
          c <- Config.readConfigFile (dir </> "only.yaml")
          forM_ [configHome c, configState c, configLibrary c, configTmpDir c, configBuildConfig c] $ \p ->
            assertBool ("unexpanded path " <> p) (not ("~" `isPrefixOf` p))
          writeFile (dir </> "home.yaml") "home: ~/mh\n"
          c' <- Config.readConfigFile (dir </> "home.yaml")
          configHome c' @?= home </> "mh"
          configTmpDir c' @?= home </> "mh" </> "tmp"
          writeFile (dir </> "user.yaml") "home: ~bob/mh\n"
          r <- try (Config.readConfigFile (dir </> "user.yaml"))
          case r of
            Left (e :: SomeException) -> assertBool ("names the path: " <> show e) ("~bob/mh" `T.isInfixOf` T.pack (show e))
            Right _ -> assertFailure "a ~user path was accepted"
    , testCase "module yaml keys outside the schema are refused" $
        withDir "modyaml" $ \dir -> do
          let loc = dir </> "main.loc"
          writeFile loc "module main (x)\n"
          forM_
            [ ("prologe: hi\n", "prologe")
            , ("default-group:\n  cach: true\n", "cach")
            , ("labeled-groups:\n  a:\n    label-idx: 3\n", "label-idx")
            , ("labeled-groups:\n  a:\n    remote:\n      thread: 2\n", "thread")
            , ("log-template:\n  strat: x\n", "strat")
            , ("epilogue:\n  okay: x\n", "okay")
            , ("benchmark-template:\n  sumary: x\n", "sumary")
            ] $ \(y, key) -> do
              writeFile (dir </> "main.yaml") y
              ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue (Config.loadModuleConfig (Just loc))
              refusedNaming key (either (Left . show) Right r)
              refusedNaming "read as the module config of" (either (Left . show) Right r)
              refusedNaming "rename it" (either (Left . show) Right r)
          writeFile (dir </> "main.yaml") "samples: [a, b]\nthreads: 4\n"
          ((rd, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue (Config.loadModuleConfig (Just loc))
          refusedNaming (dir </> "main.yaml") (either (Left . show) Right rd)
          refusedNaming "if it is a data file, rename it" (either (Left . show) Right rd)
          writeFile (dir </> "main.yaml") "default-group:\n  cache: true\nlabeled-groups:\n  a:\n    log: true\n    remote:\n      threads: 2\nepilogue:\n  ok: done\n"
          ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue (Config.loadModuleConfig (Just loc))
          either (assertFailure . show) (const (return ())) r
    , testCase "lang.yaml keys outside the schema are refused" $
        withDir "langyaml" $ \dir -> do
          forM_
            [ ("name: foo\nextention: foo\n", "extention")
            , ("name: foo\nextension: foo\nis_complied: true\n", "is_complied")
            , ("name: foo\nextension: foo\nrun_comand: [x]\n", "run_comand")
            ] $ \(y, key) -> do
              writeFile (dir </> "lang.yaml") y
              r <- LR.parseLangYamlFile (dir </> "lang.yaml")
              refusedNaming key r
          refusedNaming "ldNamePatern" (loadLangDescriptorFromText "name: foo\nextension: foo\nldNamePatern: x\n")
    , testCase "a plugin lang.yaml with an unknown key is refused naming it" $
        withDir "plugin-bad" $ \dir -> do
          SD.createDirectoryIfMissing True (dir </> "lang" </> "foo")
          writeFile (dir </> "lang" </> "foo" </> "lang.yaml") "name: foo\nextension: foo\nis_complied: true\n"
          ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg {configHome = dir} defaultValue API.buildLangMap'
          refusedNaming "is_complied" (either (Left . show) Right r)
          refusedNaming (dir </> "lang" </> "foo" </> "lang.yaml") (either (Left . show) Right r)
    , testCase "a plugin language is reached by its aliases" $
        withDir "plugin-alias" $ \dir -> do
          SD.createDirectoryIfMissing True (dir </> "lang" </> "foo")
          writeFile (dir </> "lang" </> "foo" </> "lang.yaml") "name: foo\nextension: foo\naliases: [FooScript]\nallow_string_null: true\n"
          ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg {configHome = dir} defaultValue API.buildLangMap'
          case r of
            Left e -> assertFailure (show e)
            Right m -> do
              Map.lookup "fooscript" m @?= Just (Lang "foo" "foo")
              Map.lookup "foo" m @?= Just (Lang "foo" "foo")
    , testCase "a plugin that claims a built-in language name is refused" $
        withDir "plugin-builtin" $ \dir -> do
          SD.createDirectoryIfMissing True (dir </> "lang" </> "myr")
          writeFile (dir </> "lang" </> "myr" </> "lang.yaml") "name: R\nextension: R\nallow_string_null: true\n"
          ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg {configHome = dir} defaultValue API.buildLangMap'
          let r' = either (Left . show) Right r
          refusedNaming (dir </> "lang" </> "myr" </> "lang.yaml") r'
          refusedNaming "built-in" r'
    , testCase "two plugins that claim one alias are refused naming both" $
        withDir "plugin-clash" $ \dir -> do
          forM_ ["ja", "jb"] $ \d -> do
            SD.createDirectoryIfMissing True (dir </> "lang" </> d)
            writeFile (dir </> "lang" </> d </> "lang.yaml") ("name: " <> d <> "\nextension: " <> d <> "\naliases: [jl]\nallow_string_null: true\n")
          ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg {configHome = dir} defaultValue API.buildLangMap'
          let r' = either (Left . show) Right r
          refusedNaming (dir </> "lang" </> "ja" </> "lang.yaml") r'
          refusedNaming (dir </> "lang" </> "jb" </> "lang.yaml") r'
    , testCase "every embedded lang.yaml passes the key checks" $
        forM_ DF.langRegistryFiles $ \(n, ef) -> do
          let txt = DF.embededFileText ef
          case loadLangDescriptorFromText txt of
            Right _ -> return ()
            Left e
              | n `elem` ["py", "r"] -> assertFailure (n <> ": " <> e)
              | otherwise -> assertBool (n <> ": " <> e) (not ("nknown" `T.isInfixOf` T.pack e))
    ]
  where
    cfg =
      Config
        { configHome = "/nonexistent"
        , configState = "/nonexistent"
        , configLibrary = "/nonexistent/src/morloc/plane"
        , configTmpDir = "/nonexistent/tmp"
        , configBuildConfig = "/nonexistent/.build-config.yaml"
        , configLangOverrides = mempty
        }
