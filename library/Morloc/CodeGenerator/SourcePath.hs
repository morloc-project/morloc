{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.SourcePath
Description : Where a built program finds the files it sources (SRC-12)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : GPL-3
Maintainer  : zbwrnz@gmail.com
Stability   : experimental
-}
module Morloc.CodeGenerator.SourcePath
  ( SourcePaths (..)
  , sourcePaths
  , moduleNameOf
  , quotePath
  ) where

import qualified Data.Text as T
import qualified Morloc.Config as MC
import Morloc.Monad (asks, gets)
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.ProgramBuilder.Build (BuildDirs (..), resolveBuildDirs)
import qualified System.Directory as SD
import System.FilePath (addTrailingPathSeparator, dropExtension, normalise, splitDirectories)

data SourcePaths = SourcePaths
  { spFinal :: Path -> Path
  -- ^ The file a program loads for an absolute path: the installed copy of a
  -- file of an installed program's own project, else the file itself.
  , spProgramRoots :: [Path]
  -- ^ The directories the program's own files are named from.
  , spPlane :: Path
  }

sourcePaths :: MorlocMonad SourcePaths
sourcePaths = do
  isInstall <- gets stateInstall
  project <- gets stateProjectRoot >>= liftIO . SD.makeAbsolute . fromMaybe "."
  cwd <- liftIO SD.getCurrentDirectory
  plane <- asks MC.configLibrary >>= liftIO . SD.makeAbsolute
  buildRoot <- bdRoot <$> resolveBuildDirs
  return SourcePaths
    { spFinal = \p -> if isInstall then maybe p (buildRoot </>) (under project p) else p
    , spProgramRoots = if isInstall then [buildRoot] else nub (map normalise [cwd, project])
    , spPlane = plane
    }

-- | A path below a directory, relative to it.
under :: Path -> Path -> Maybe Path
under dir p = case stripPrefix (addTrailingPathSeparator (normalise dir)) (normalise p) of
  Just rel | ".." `notElem` splitDirectories rel -> Just rel
  _ -> Nothing

-- | The dotted module name of a file, from the program root or the module
-- plane that holds it, so that package-relative imports work in it. A file
-- outside them, or in a directory with a dot in its name, has none.
moduleNameOf :: SourcePaths -> Path -> Maybe T.Text
moduleNameOf sp p = do
  rel <- listToMaybe [r | Just r <- map (`under` p) roots]
  let parts = splitDirectories (dropExtension rel)
  if any ('.' `elem`) parts then Nothing else Just (T.intercalate "." (map T.pack parts))
  where
    -- A root inside the plane, or the plane inside a root, is the closer one.
    roots
      | any (\r -> under r (spPlane sp </> "x") /= Nothing) (spProgramRoots sp) = sortOn (negate . length) (spPlane sp : spProgramRoots sp)
      | otherwise = spProgramRoots sp <> [spPlane sp]

-- | A path as the body of a double-quoted Python or R string.
quotePath :: Path -> T.Text
quotePath = T.concatMap escape . T.pack
  where
    escape c
      | c `elem` ("\"\\" :: String) = T.pack ['\\', c]
      | otherwise = T.singleton c
