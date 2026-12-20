{-# LANGUAGE CPP #-}

{- |
Module      : Morloc.ProgramBuilder.Atomic
Description : Exchange two directories atomically; take an flock a child may inherit
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module Morloc.ProgramBuilder.Atomic
  ( exchangeDirs
  , withInheritedFlock
  , holdLock
  , holdCurrentLock
  , releaseLock
  , lockIsFree
  ) where

import Control.Exception (bracket, onException)
import Foreign.C.Error (throwErrnoPathIfMinus1_, throwErrnoIfMinus1Retry_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import System.Posix.Files (deviceID, fileID, getFdStatus, getFileStatus)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))

foreign import ccall safe "sys/file.h flock"
  c_flock :: CInt -> CInt -> IO CInt

#if defined(darwin_HOST_OS)
foreign import ccall unsafe "stdio.h renamex_np"
  c_renamex_np :: CString -> CString -> CInt -> IO CInt

-- | Swap the directories at two paths in one step, so a reader sees one or
-- the other, never neither.
exchangeDirs :: FilePath -> FilePath -> IO ()
exchangeDirs a b =
  withCString a $ \ca -> withCString b $ \cb ->
    throwErrnoPathIfMinus1_ "exchangeDirs" b (c_renamex_np ca cb 2)
#else
foreign import ccall unsafe "stdio.h renameat2"
  c_renameat2 :: CInt -> CString -> CInt -> CString -> CInt -> IO CInt

-- | Swap the directories at two paths in one step, so a reader sees one or
-- the other, never neither.
exchangeDirs :: FilePath -> FilePath -> IO ()
exchangeDirs a b =
  withCString a $ \ca -> withCString b $ \cb ->
    throwErrnoPathIfMinus1_ "exchangeDirs" b (c_renameat2 atFdCwd ca atFdCwd cb 2)
  where
    atFdCwd = -100
#endif

-- | Run an action holding an exclusive flock on @path@ (created if absent).
-- The descriptor is not close-on-exec, so a program the action runs can be
-- handed it; the action receives its number.
withInheritedFlock :: FilePath -> (Int -> IO a) -> IO a
withInheritedFlock path action =
  bracket
    (openFd path ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = False})
    closeFd
    $ \(Fd n) -> do
      throwErrnoIfMinus1Retry_ "flock" (c_flock n 2)
      action (fromIntegral n)

-- | Take an exclusive flock on @path@ (created if absent) and keep it until
-- 'releaseLock'; programs this process starts do not inherit it.
holdLock :: FilePath -> IO Int
holdLock path = do
  fd@(Fd n) <- openFd path ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = True}
  throwErrnoIfMinus1Retry_ "flock" (c_flock n 2) `onException` closeFd fd
  return (fromIntegral n)

-- | 'holdLock' on the file at @path@ once the lock is had: a file replaced
-- while this process waited is let go and the new one locked instead.
holdCurrentLock :: FilePath -> IO Int
holdCurrentLock path = do
  n <- holdLock path
  held <- getFdStatus (Fd (fromIntegral n))
  now <- getFileStatus path
  if deviceID held == deviceID now && fileID held == fileID now
    then return n
    else releaseLock n >> holdCurrentLock path

releaseLock :: Int -> IO ()
releaseLock n = closeFd (Fd (fromIntegral n))

-- | Whether no process holds a flock on @path@. The probe's own lock is
-- released before this returns.
lockIsFree :: FilePath -> IO Bool
lockIsFree path =
  bracket
    (openFd path ReadOnly defaultFileFlags {cloexec = True})
    closeFd
    $ \(Fd n) -> (== 0) <$> c_flock n 6
