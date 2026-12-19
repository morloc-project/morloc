{- |
Module      : SwapTests
Description : A build is swapped into place in one step, under the hook's lock
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module SwapTests (swapTests) where

import Control.Exception (SomeException, bracket, try)
import Foreign.C.Types (CInt (..))
import Morloc.ProgramBuilder.Atomic (withInheritedFlock)
import Morloc.ProgramBuilder.Build (swapIn)
import Morloc.ProgramBuilder.Paths (buildMarker)
import System.Directory
import System.FilePath ((</>))
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

foreign import ccall unsafe "sys/file.h flock"
  c_flock :: CInt -> CInt -> IO CInt

swapTests :: TestTree
swapTests =
  testGroup
    "build swap"
    [ testCase "a rebuild replaces the old build and removes it" $
        withScratch "rebuild" $ \dir -> do
          build (dir </> "p-build") "old"
          build (dir </> "p-build.tmp.1") "new"
          swapIn (dir </> "p-build.tmp.1") (dir </> "p-build")
          readFile (dir </> "p-build" </> "which") >>= (@?= "new")
          gone <- not <$> doesPathExist (dir </> "p-build.tmp.1")
          assertBool "the old build is left beside the new one" gone
    , testCase "a first build is renamed into place" $
        withScratch "first" $ \dir -> do
          build (dir </> "p-build.tmp.1") "new"
          swapIn (dir </> "p-build.tmp.1") (dir </> "p-build")
          readFile (dir </> "p-build" </> "which") >>= (@?= "new")
    , testCase "a directory that is not a build is never replaced" $
        withScratch "foreign" $ \dir -> do
          createDirectoryIfMissing True (dir </> "p-build")
          writeFile (dir </> "p-build" </> "which") "mine"
          build (dir </> "p-build.tmp.1") "new"
          r <- try (swapIn (dir </> "p-build.tmp.1") (dir </> "p-build")) :: IO (Either SomeException ())
          assertBool "the swap went ahead" (either (const True) (const False) r)
          readFile (dir </> "p-build" </> "which") >>= (@?= "mine")
    , testCase "the publish lock is exclusive and released after its action" $
        withScratch "lock" $ \dir -> do
          let lock = dir </> ".solve.lock"
          held <- withInheritedFlock lock $ \_ -> tryLock lock
          assertBool "a second holder took the lock while it was held" (not held)
          free <- tryLock lock
          assertBool "the lock was not released" free
    ]

build :: FilePath -> String -> IO ()
build dir which = do
  createDirectoryIfMissing True dir
  writeFile (dir </> buildMarker) ""
  writeFile (dir </> "which") which

tryLock :: FilePath -> IO Bool
tryLock path =
  bracket (openFd path ReadOnly defaultFileFlags) closeFd $ \(Fd n) ->
    (== 0) <$> c_flock n 6

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch name action = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("morloc-swap-test-" <> name)
  removePathForcibly dir
  createDirectoryIfMissing True dir
  bracket (return dir) removePathForcibly action
