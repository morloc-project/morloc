{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : FetchedCommitTests
Description : Which commit a module install records as fetched
-}
module FetchedCommitTests (fetchedCommitTests) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import qualified Data.Text as T
import Morloc.Module (GitSnapshotSelector (..), installLocalIO, recordedHash)
import System.Directory (createDirectoryIfMissing, doesPathExist, getTemporaryDirectory, removePathForcibly)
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
    , testCase "spec-pkg-4-1" $
        withRepo "worktree" $ \src dst -> do
          a <- commit src "a"
          _ <- commit src "b"
          let tree = src <> "-worktree"
          _ <- git src ["worktree", "add", "-q", "--detach", tree]
          installLocalIO dst (Just (CommitHash a)) (T.pack tree) >>= (@?= Just a)
          readFile (dst </> "main.loc") >>= (@?= "a")
    , testCase "spec-pkg-4-2" $
        withRepo "norepo" $ \src dst -> do
          let plain = src <> "-plain"
          createDirectoryIfMissing True plain
          writeFile (plain </> "main.loc") "a"
          forM_ [CommitHash "abcdef12", LatestOnBranch "dev", ReleaseTag "v1"] $ \ref -> do
            r <- try (installLocalIO dst (Just ref) (T.pack plain))
            case r of
              Left (e :: IOException) -> assertBool ("names the directory: " <> show e) (T.pack plain `T.isInfixOf` T.pack (show e))
              Right h -> assertFailure ("the ref was ignored, installing " <> show h)
            doesPathExist dst >>= assertBool "nothing is copied" . not
    , testCase "a copy of a git worktree holds none of its git data" $
        withRepo "gitfile" $ \src dst -> do
          _ <- commit src "a"
          let tree = src <> "-worktree"
          _ <- git src ["worktree", "add", "-q", "--detach", tree]
          installLocalIO dst Nothing (T.pack tree) >>= (@?= Nothing)
          doesPathExist (dst </> "main.loc") >>= assertBool "the tree is copied"
          doesPathExist (dst </> ".git") >>= assertBool "no .git" . not
    , testCase "the record names the fetched commit, not the pin" $
        recordedHash (Just "aaaa") (Just "bbbbbbbb") @?= Just "bbbbbbbb"
    , testCase "a pin that abbreviates the fetched commit is kept" $
        recordedHash (Just "ABcd") (Just "abcdef12") @?= Just "ABcd"
    , testCase "a working-tree copy records no commit, pinned or not" $
        recordedHash (Just "aaaa") Nothing @?= Nothing
    ]
