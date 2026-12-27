{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Data.PoolHash
Description : Deterministic 64-bit pool fingerprint for cache discrimination
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Source fingerprint plumbing for the runtime cache. The hash covers the
emitted source text of every pool of the program, the contents of every
file the program sources, and the contents of any files listed under the
program YAML's @hash-include@ field (ANN-5). The result is
stored as a 16-character lowercase hex string in the manifest's
@pool_hash@ slot and then exported to the running pool via
@_MORLOC_POOL_HASH@ so it can be mixed into every cache key.

XXH64 is the hash used both here and in the runtime; any correct
implementation produces identical output for identical input. This
module uses @xxhash-ffi@; the runtime uses @twox-hash@.
-}
module Morloc.Data.PoolHash
  ( poolHash
  , poolHashHex
  , hashText
  , hashFiles
  , computePoolHashes
  , computeSourceHashes
  , patchManifestPoolHashes
  ) where


import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Control.Monad (filterM)
import System.Directory (doesDirectoryExist, doesFileExist, makeAbsolute)
import System.Directory.Tree (AnchoredDirTree ((:/)), DirTree (Dir, File))
import Text.Printf (printf)

import qualified Data.Digest.XXHash.FFI as XXH

import qualified Morloc.Language as ML
import Morloc.Namespace.Prim (Code (..), Lang)
import Morloc.Namespace.State (Script (..))
import Morloc.ProgramBuilder.SourceTree (filesUnder)

-- | Hash one pool's emitted source, then chain in the contents of every
-- declared @hash-include@ file (in the order given -- callers are
-- expected to have pre-sorted the list for reproducibility). The seed
-- chain (output of one hash becomes the seed of the next) makes the
-- result order-sensitive and avoids materializing every file in memory
-- at once.
poolHash :: T.Text -> [FilePath] -> IO Word64
poolHash poolSrc = foldFilesFrom (XXH.xxh64 (TE.encodeUtf8 poolSrc) 0)

-- | Content-hash a list of files, chaining seeds so the result is
-- order-sensitive. Used to fold build inputs (e.g. compiled guest objects)
-- into a cache key exactly once.
hashFiles :: [FilePath] -> IO Word64
hashFiles = foldFilesFrom 0

-- Fold file contents into a running hash, seeded by @h@.
foldFilesFrom :: Word64 -> [FilePath] -> IO Word64
foldFilesFrom h [] = return h
foldFilesFrom h (fp : rest) = do
  -- Strict read so xxh64 (which takes a strict ByteString) can consume the
  -- file in one shot. Hashed files are typically modest; if very large files
  -- become common, swap to a streaming approach.
  contents <- BS.readFile fp
  foldFilesFrom (XXH.xxh64 contents h) rest

-- | XXH64 of a text, hex-encoded (16 lowercase chars). For deriving a stable,
-- collision-resistant identifier from emitted source (e.g. a per-program pool
-- crate name).
hashText :: T.Text -> T.Text
hashText t = poolHashHex (XXH.xxh64 (TE.encodeUtf8 t) 0)

-- | Hex-encode a 64-bit pool hash as a 16-character lowercase string.
-- This is the form embedded into each pool's manifest entry and later
-- exported via @_MORLOC_POOL_HASH@.
poolHashHex :: Word64 -> T.Text
poolHashHex = T.pack . printf "%016x"

-- | The hash of each pool's language. Every pool gets the same one, over all
-- the pools: a cached call may run code of any of them, through a call into
-- another pool or a function value it is given (ANN-5). The @salt@
-- (a fingerprint of the resolved build parameters) and the supplied
-- @hash-include@ paths are folded into every pool's hash. The salt makes a
-- build-parameter change (e.g. a different Futhark backend or extra compiler
-- flags) invalidate the cache even when the emitted pool source is unchanged,
-- so a pool built one way never serves results cached from a build built
-- another way.
computePoolHashes :: T.Text -> [FilePath] -> (Lang -> [FilePath]) -> [Script] -> IO (Either String (Map Lang Word64))
computePoolHashes salt includes sourcedFiles pools =
  fmap (program . Map.fromList) . sequence <$> mapM go pools
  where
    program hs =
      let text = T.concat [ML.showLangName l <> poolHashHex h | (l, h) <- Map.toAscList hs]
       in Map.map (const (XXH.xxh64 (TE.encodeUtf8 text) 0)) hs

    go p = do
      sourced <- fmap concat . sequence <$> mapM filesUnder (sourcedFiles (scriptLang p))
      case sourced of
        Left e -> return (Left e)
        Right fs -> do
          h <- poolHash (salt <> extractSource p) (fs <> includes)
          return (Right (scriptLang p, h))

    -- A 'Script' may emit a directory tree with files at any depth.
    -- Concatenating every 'Code' text in traversal order makes the
    -- fingerprint stable as long as the file contents are unchanged.
    extractSource :: Script -> T.Text
    extractSource Script {scriptCode = _ :/ tree} = T.concat (walk tree)
      where
        walk (File _ (Code t)) = [t]
        walk (Dir _ children) = concatMap walk children
        walk _ = []

-- | The absolute path and content hash of each of the given sourced files
-- (SRC-8), or why one cannot be hashed.
computeSourceHashes :: [FilePath] -> IO (Either String [(FilePath, Word64)])
computeSourceHashes paths = do
  missing <- filterM (\p -> not <$> ((||) <$> doesFileExist p <*> doesDirectoryExist p)) paths
  case missing of
    p : _ -> return (Left ("the sourced path " <> p <> " names no file or directory"))
    [] -> do
      files <- fmap concat . sequence <$> mapM filesUnder paths
      case files of
        Left e -> return (Left e)
        Right fs -> Right <$> mapM (\f -> (,) <$> makeAbsolute f <*> foldFilesFrom 0 [f]) fs

-- | Replace the @<_MORLOC_POOL_HASH:lang>@ placeholders that
-- 'Morloc.CodeGenerator.Nexus.buildManifest' wrote into the manifest's
-- per-pool @pool_hash@ slots with the real hex hashes. One substring
-- pass per language; placeholders are distinct so the order of
-- replacements doesn't matter.
patchManifestPoolHashes :: Map Lang Word64 -> Script -> Script
patchManifestPoolHashes hashes s = s {scriptCode = patchTree (scriptCode s)}
  where
    patchTree (anchor :/ tree) = anchor :/ patchNode tree
    patchNode (File n (Code t)) = File n (Code (Map.foldlWithKey applyOne t hashes))
    patchNode (Dir n xs) = Dir n (map patchNode xs)
    patchNode other = other

    applyOne :: T.Text -> Lang -> Word64 -> T.Text
    applyOne t lang h =
      let key = "<_MORLOC_POOL_HASH:" <> ML.showLangName lang <> ">"
       in T.replace key (poolHashHex h) t
