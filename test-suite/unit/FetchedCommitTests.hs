{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : FetchedCommitTests
Description : Which commit a module install records as fetched
-}
module FetchedCommitTests (fetchedCommitTests) where

import qualified Data.Text as T
import Morloc.Module (GitSnapshotSelector (..), installLocalIO, recordedHash)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import System.Process (readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

git :: FilePath -> [String] -> IO String
git dir args = readProcess "git" (["-C", dir, "-c", "user.name=t", "-c", "user.email=t@t"] ++ args) ""

commit :: FilePath -> String -> IO T.Text
commit dir msg = do
  writeFile (dir </> "main.loc") msg
  _ <- git dir ["add", "main.loc"]
  _ <- git dir ["commit", "-q", "-m", msg]
  T.strip . T.pack <$> git dir ["rev-parse", "HEAD"]

withRepo :: String -> (FilePath -> FilePath -> IO a) -> IO a
withRepo tag act = do
  tmp <- getTemporaryDirectory
  let root = tmp </> ("morloc-fetched-" <> tag)
      src = root </> "src"
  removePathForcibly root
  createDirectoryIfMissing True src
  _ <- git src ["init", "-q"]
  r <- act src (root </> "dst")
  removePathForcibly root
  return r

fetchedCommitTests :: TestTree
fetchedCommitTests =
  testGroup
    "Fetched commit"
    [ testCase "a clone at an older commit reports that commit" $
        withRepo "older" $ \src dst -> do
          a <- commit src "a"
          _ <- commit src "b"
          installLocalIO dst (Just (CommitHash a)) (T.pack src) >>= (@?= Just a)
    , testCase "a working-tree copy reports no commit" $
        withRepo "tree" $ \src dst -> do
          _ <- commit src "a"
          installLocalIO dst Nothing (T.pack src) >>= (@?= Nothing)
    , testCase "the record names the fetched commit, not the pin" $
        recordedHash (Just "aaaa") (Just "bbbbbbbb") @?= Just "bbbbbbbb"
    , testCase "a pin that abbreviates the fetched commit is kept" $
        recordedHash (Just "ABcd") (Just "abcdef12") @?= Just "ABcd"
    , testCase "a working-tree copy records no commit, pinned or not" $
        recordedHash (Just "aaaa") Nothing @?= Nothing
    ]
