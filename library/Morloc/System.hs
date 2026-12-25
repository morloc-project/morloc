{- |
Module      : Morloc.System
Description : Filesystem re-exports and YAML config loading
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Re-exports "System.Directory", "System.Directory.Tree", and
"System.FilePath.Posix" so that other modules can import a single module
for all filesystem operations. Also provides 'loadYamlConfig' for loading
YAML configuration with defaults, 'shellQuote' for paths placed in shell
command lines, 'openLockFile' for locks held while other programs run, and
'spawnDir' for the directory a program is started in.
-}
module Morloc.System
  ( module System.Directory.Tree
  , module System.Directory
  , module System.FilePath.Posix
  , loadYamlConfig
  , shellQuote
  , openLockFile
  , spawnDir
  ) where

import Morloc.Namespace.Prim

import Data.Aeson (FromJSON (..))
import System.IO (Handle)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), defaultFileFlags, fdToHandle, openFd)
import qualified Data.Yaml.Config as YC
import System.Directory
import System.Directory.Tree
import System.FilePath.Posix

loadYamlConfig ::
  (FromJSON a) =>
  -- | possible locations of the config file
  Maybe [String] ->
  -- | default values taken from the environment (or a hashmap)
  YC.EnvUsage ->
  -- | default configuration
  IO a ->
  IO a
loadYamlConfig (Just fs) e _ = YC.loadYamlSettings fs [] e
loadYamlConfig Nothing _ d = d

-- | POSIX single-quote a path so spaces and shell metacharacters survive a
-- shell command line. Embedded single quotes are escaped with the standard
-- @'\\''@ idiom.
shellQuote :: FilePath -> String
shellQuote p = "'" <> concatMap esc p <> "'"
  where
    esc '\'' = "'\\''"
    esc c = [c]

-- | Open a file to hold an advisory lock on. The descriptor is close-on-exec
-- from the moment it exists: programs started while the lock is held, by this
-- thread or any other, would otherwise inherit it, and one that outlives this
-- process (a daemon a setup script starts) would hold the lock after it exits,
-- leaving the next waiter blocked for good. Its mode is left to the umask, so
-- that users who share a directory can share its locks.
openLockFile :: FilePath -> IO Handle
openLockFile path =
  openFd path ReadWrite defaultFileFlags {creat = Just 0o666, cloexec = True} >>= fdToHandle

-- | A directory in the form to give 'System.Process.cwd'. Where the system
-- has no @execvpe@ (macOS), the process library drops a trailing slash from
-- the directory of a program that is also given an environment, which leaves
-- nothing of the root.
spawnDir :: FilePath -> FilePath
spawnDir dir
  | not (null dir) && all (== '/') dir = "/."
  | otherwise = dir
