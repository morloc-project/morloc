{- |
Module      : Morloc.ProgramBuilder.SourceTree
Description : The files of a program's source tree
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

The one walk over a source tree, shared by the pool hash, the SRC-8 source
record and the install mirror, so that what is hashed and what is installed
are the same files.
-}
module Morloc.ProgramBuilder.SourceTree
  ( filesUnder
  , treeFiles
  , isRegularPath
  ) where

import Control.Exception (IOException, try)
import Data.List (isPrefixOf, sort)
import qualified Data.Set as Set
import Morloc.ProgramBuilder.Paths (isMorlocBuildDir)
import System.Directory (canonicalizePath, listDirectory, pathIsSymbolicLink)
import System.FilePath (addTrailingPathSeparator, takeFileName, (</>))
import System.Posix.Files (FileStatus, getFileStatus, isDirectory, isRegularFile)

data Kind = Regular | Directory | Special

-- | What a path leads to, following links; Nothing for a dangling link or a
-- missing path.
targetKind :: FilePath -> IO (Maybe Kind)
targetKind p = do
  r <- try (getFileStatus p) :: IO (Either IOException FileStatus)
  return $ case r of
    Left _ -> Nothing
    Right st
      | isRegularFile st -> Just Regular
      | isDirectory st -> Just Directory
      | otherwise -> Just Special

-- | True if the path leads to a regular file.
isRegularPath :: FilePath -> IO Bool
isRegularPath p = maybe False isReg <$> targetKind p
  where
    isReg Regular = True
    isReg _ = False

-- | A file, or every file under a directory, as 'treeFiles' bounded by the
-- directory itself. A path named directly may be a link to anywhere, but must
-- lead to a regular file or a directory; a missing path gives no files.
filesUnder :: FilePath -> IO (Either String [FilePath])
filesUnder path0 = do
  kind <- targetKind path0
  case kind of
    Nothing -> return (Right [])
    Just Regular -> return (Right [path0])
    Just Directory -> treeFiles path0 path0
    Just Special -> return (Left (special path0))

-- | Every file under the directory @start@, in a fixed order, as paths
-- beneath @start@. Morloc build directories and Rust caches are skipped, each real directory
-- is walked once, a link is followed only when its target lies inside
-- @bound@, and anything that is not a regular file or a directory is refused.
treeFiles :: FilePath -> FilePath -> IO (Either String [FilePath])
treeFiles bound start = do
  root <- canonicalizePath bound
  real0 <- canonicalizePath start
  fmap snd <$> walk root (Set.singleton real0) start
  where
    walk root seen dir = do
      entries <- sort <$> listDirectory dir
      foldEntries (Right (seen, [])) (map (dir </>) entries) $ \(seen', acc) p ->
        fmap (fmap (acc <>)) <$> entry root seen' p

    entry root seen p = do
      isLink <- pathIsSymbolicLink p
      kind <- targetKind p
      real <- canonicalizePath p
      let inside = addTrailingPathSeparator root `isPrefixOf` addTrailingPathSeparator real
      case kind of
        Nothing -> return (Right (seen, []))
        Just _
          | isLink && not inside ->
              return (Left ("the link " <> p <> " leads to " <> real <> ", outside " <> root))
        Just Special -> return (Left (special p))
        Just Regular -> return (Right (seen, [p]))
        Just Directory -> do
          built <- isMorlocBuildDir real
          if built || takeFileName real == ".morloc-rust" || Set.member real seen
            then return (Right (seen, []))
            else walk root (Set.insert real seen) p

    foldEntries acc [] _ = return acc
    foldEntries (Left e) _ _ = return (Left e)
    foldEntries (Right x) (y : ys) f = f x y >>= \r -> foldEntries r ys f

special :: FilePath -> String
special p = "the path " <> p <> " is not a regular file or a directory"
