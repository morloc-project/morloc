{- |
Module      : LockFileTests
Description : Install locks are released when their scope ends
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module LockFileTests (lockFileTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import qualified Morloc.Monad as MM
import Morloc.CodeGenerator.SystemConfig (runHolding, withInitLock)
import Morloc.Module (withModuleLock)
import Morloc.ProgramBuilder.Atomic (lockIsFree)
import Morloc.Namespace.Prim (Defaultable (..))
import Morloc.Namespace.State (Config (..), MorlocError, MorlocMonad)
import Morloc.System (openLockFile)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO (hClose)
import System.Process (ProcessHandle, callProcess, spawnProcess, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

lockFileTests :: TestTree
lockFileTests =
  testGroup
    "install locks"
    [ testCase "a process started under the init lock does not hold it" $
        withScratch "init" $ \dir ->
          assertChildLeavesLockFree lockIsFree (dir </> ".init.lock") (withInitLock dir . const)
    , testCase "spec-shim-10-1" $
        withScratch "holding" $ \dir -> do
          let lock = dir </> ".init.lock"
              script = "sleep 60 >/dev/null 2>&1 & echo $! > '" <> dir <> "/pid'; touch '" <> dir <> "/up'; while [ ! -e '" <> dir <> "/go' ]; do sleep 0.05; done"
          done <- newEmptyMVar
          -- the lock's own descriptor is closed while the script runs
          withInitLock dir $ \held -> do
            _ <- forkIO (runHolding [held] Nothing False "bash" ["-c", script] >> putMVar done ())
            up <- untilTrue (doesFileExist (dir </> "up"))
            assertBool "the script did not start" up
          lockIsFree lock >>= assertBool "the script does not hold the lock" . not
          writeFile (dir </> "go") ""
          takeMVar done
          free <- untilTrue (lockIsFree lock)
          pid <- readFile (dir </> "pid")
          callProcess "kill" [filter (/= '\n') pid]
          assertBool "the lock is still held after the script" free
    , testCase "a process started under a module lock does not hold it" $
        withScratch "module" $ \dir ->
          assertChildLeavesLockFree handleLockIsFree (dir </> "inherit.lock") $ \start -> do
            r <- runMM dir (withModuleLock dir (T.pack "inherit") (liftIO start))
            either (\e -> assertFailure ("the locked action failed: " <> show e)) return r
    , testCase "a module lock is released when an exception escapes it" $
        withScratch "escape" $ \dir -> do
          _ <- try (runMM dir (withModuleLock dir (T.pack "mod") (liftIO (ioError (userError "boom"))))) ::
                 IO (Either SomeException (Either MorlocError ()))
          again <- timeout 5000000 (runMM dir (withModuleLock dir (T.pack "mod") (return ())))
          assertBool "the module lock was still held after the exception" (maybe False (const True) again)
    ]

-- | Start a child under the lock, leave the lock's scope while the child still
-- runs, and check that the lock can be taken again well before the child
-- exits. Any process forked concurrently holds every descriptor until it
-- execs, so the lock may be briefly busy; only a holder that outlives that
-- window is a failure.
assertChildLeavesLockFree :: (FilePath -> IO Bool) -> FilePath -> (IO ProcessHandle -> IO ProcessHandle) -> Assertion
assertChildLeavesLockFree isFree lockPath underLock =
  bracket (underLock (spawnProcess "sleep" ["60"])) stop $ \_ ->
    untilTrue (isFree lockPath) >>= assertBool "the child still holds the lock"
  where
    stop p = terminateProcess p >> waitForProcess p

handleLockIsFree :: FilePath -> IO Bool
handleLockIsFree path = bracket (openLockFile path) hClose (`hTryLock` ExclusiveLock)

-- | Whether a condition holds within ten seconds.
untilTrue :: IO Bool -> IO Bool
untilTrue check = poll (1000 :: Int)
  where
    poll k = do
      ok <- check
      if ok || k <= 0 then return ok else threadDelay 10000 >> poll (k - 1)

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch tag act = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("morloc-lockfile-" <> tag)
  createDirectoryIfMissing True dir
  r <- act dir
  removeDirectoryRecursive dir
  return r

runMM :: FilePath -> MorlocMonad a -> IO (Either MorlocError a)
runMM home action = do
  let cfg =
        Config
          { configHome = home
          , configState = home
          , configLibrary = home
          , configTmpDir = home </> "tmp"
          , configBuildConfig = home </> ".build-config.yaml"
          , configLangOverrides = mempty
          }
  ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue action
  return r
