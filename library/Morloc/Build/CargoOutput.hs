{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Build.CargoOutput
Description : What cargo says about the crates of a build
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module Morloc.Build.CargoOutput
  ( LocalPackage (..)
  , localPackages
  , packageSpec
  , Unit (..)
  , builtUnits
  , localUnits
  ) where

import Control.Monad ((>=>))
import Data.Aeson (withObject, (.!=), (.:), (.:?))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON (parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isAscii, isHexDigit)
import Data.Maybe (fromMaybe)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories)

-- | A crate that is read from a path.
data LocalPackage = LocalPackage
  { lpName :: Text
  , lpVersion :: Text
  , lpPath :: FilePath
  }
  deriving (Show, Eq, Ord)

-- | The crates that @cargo tree@ shows with a path: a line is
-- @name v1.2.3 (/path)@, with @(proc-macro)@ before the path or @(*)@ after
-- it for some.
localPackages :: Text -> [LocalPackage]
localPackages out =
  [ LocalPackage name (T.drop 1 version) (T.unpack (T.dropEnd 1 (T.drop 2 (dropRepeat path))))
  | l <- T.lines out
  , (name : version : _) <- [T.words l]
  , let (_, path) = T.breakOn " (/" l
  , not (T.null path)
  ]
  where
    dropRepeat t = fromMaybe t (T.stripSuffix " (*)" t)

-- | How a cargo profile names the package. Its name alone also stands for a
-- crate of that name from a registry, and is used only when the path holds
-- a character that cargo may write another way in a URL.
packageSpec :: LocalPackage -> Text
packageSpec p
  | plainPath p = "path+file://" <> T.pack (lpPath p) <> "#" <> lpName p <> "@" <> lpVersion p
  | otherwise = lpName p

plainPath :: LocalPackage -> Bool
plainPath = all (\c -> isAscii c && (isAlphaNum c || c `elem` ("/._-" :: String))) . lpPath

-- | A unit of a package that a build made or took from the cache.
data Unit = Unit
  { unitPackage :: Text
  -- ^ cargo's package id
  , unitHashes :: [String]
  -- ^ what sets the unit apart in the cache; none for some library kinds
  , unitFiles :: [FilePath]
  , unitOutDir :: Maybe FilePath
  -- ^ where a build script that ran wrote its files
  , unitFresh :: Bool
  -- ^ taken from the cache
  , unitManifest :: Maybe FilePath
  -- ^ the package's Cargo.toml; not given for the run of a build script
  }
  deriving (Show, Eq)

-- | The units in cargo's JSON messages. Cargo puts the hash of a unit in the
-- path of what it builds, as a directory or at the end of a name.
builtUnits :: BS.ByteString -> [Unit]
builtUnits messages = [u | Just u <- map (JSON.decodeStrict >=> JSON.parseMaybe unit) (BC.lines messages)]
  where
    unit = withObject "message" $ \m -> do
      pkg <- m .: "package_id"
      files <- m .:? "filenames" .!= []
      out <- m .:? "out_dir"
      fresh <- m .:? "fresh" .!= False
      manifest <- m .:? "manifest_path"
      let paths = files <> maybe [] pure out
      return (Unit pkg (Set.toList (Set.fromList (concatMap (concatMap hashes . splitDirectories) paths))) files out fresh manifest)
    hashes part =
      [ h
      | let h = reverse (takeWhile (/= '-') (reverse (takeWhile (/= '.') part)))
      , length h == 16
      , all isHexDigit h
      ]

-- | The units of packages that are read from a path, each with its package's
-- name and, when some message gives it, the path of its Cargo.toml. A package
-- id is @path+file:///a/name#1.2.3@, @path+file:///a/dir#name\@1.2.3@, or,
-- from an older cargo, @name 1.2.3 (path+file:///a/dir)@.
localUnits :: [Unit] -> [(Text, Maybe FilePath, Unit)]
localUnits units =
  [ (name, Map.lookup (unitPackage u) manifests, u)
  | u <- units
  , let (name, source) = package (unitPackage u)
  , "path+file://" `T.isPrefixOf` source
  ]
  where
    manifests = Map.fromList [(unitPackage u, m) | u <- units, Just m <- [unitManifest u]]
    package i = case T.breakOn " " i of
      (n, rest) | not (T.null rest) -> (n, T.dropEnd 1 (T.drop 1 (T.dropWhile (/= '(') rest)))
      _ ->
        let (hashed, version) = T.breakOnEnd "#" i
            source = T.dropEnd 1 hashed
            (named, _) = T.breakOnEnd "@" version
         in (if T.null named then T.takeWhileEnd (/= '/') source else T.dropEnd 1 named, source)
