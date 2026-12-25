{- |
Module      : Morloc.CodeGenerator.SourceTimes
Description : Modification times that follow a source tree's contents
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Cargo takes a crate as built when none of its files is newer than the build,
and never looks at what they hold. A tree that was copied or unpacked carries
times that say nothing about the last build, so its times are set here from a
record of the contents last given to the same cargo cache (SHIM-8).
-}
module Morloc.CodeGenerator.SourceTimes
  ( stampTree
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_)
import qualified Data.ByteString as BS
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import System.Directory
import System.FilePath (takeDirectory, (</>))
import System.Posix.Process (getProcessID)
import Text.Read (readMaybe)

import Morloc.Data.PoolHash (hashFiles, hashText, poolHashHex)

-- | Set the times of everything in @trees@, copies of one source. A file (or
-- a directory's list of names) that @record@ holds with the same contents
-- keeps its recorded time; any other gets a time later than all recorded.
-- @owner@ is what the record is for: another owner's record counts as none,
-- since its times say nothing about builds made for this one.
stampTree :: FilePath -> String -> [FilePath] -> IO ()
stampTree _ _ [] = return ()
stampTree record owner trees@(source : _) = do
  old <- readRecord record owner
  contents <- fingerprint source
  clock <- floor . (* 1000000) <$> getPOSIXTime
  lastTime <- newestRecorded record
  let new = max clock (lastTime + 1)
      time path hash = case Map.lookup path old of
        Just (h, t) | h == hash -> t
        _ -> new
      stamped = [(path, hash, time path hash) | (path, hash) <- contents]
  forM_ trees $ \tree -> forM_ stamped $ \(path, _, t) ->
    setModificationTime (tree </> path) (posixSecondsToUTCTime (fromInteger t / 1000000))
  pid <- getProcessID
  let fresh = record <> "." <> show pid
  createDirectoryIfMissing True (takeDirectory record)
  BS.writeFile fresh . TE.encodeUtf8 . T.pack . unlines $
    show owner : [unwords [T.unpack hash, show t, show path] | (path, hash, t) <- stamped]
  renameFile fresh record

type Entry = (FilePath, (T.Text, Integer))

readRecord :: FilePath -> String -> IO (Map.Map FilePath (T.Text, Integer))
readRecord record owner = maybe Map.empty keep <$> parseRecord record
  where
    keep (o, entries) = if o == owner then Map.fromList entries else Map.empty

newestRecorded :: FilePath -> IO Integer
newestRecorded record = maybe 0 (\(_, es) -> maximum (0 : [t | (_, (_, t)) <- es])) <$> parseRecord record

-- | Nothing for a record that is absent or damaged in any line.
parseRecord :: FilePath -> IO (Maybe (String, [Entry]))
parseRecord record = do
  bytes <- try (BS.readFile record) :: IO (Either IOException BS.ByteString)
  return $ do
    text <- either (const Nothing) Just bytes >>= either (const Nothing) Just . TE.decodeUtf8'
    (ownerLine, rest) <- DL.uncons (lines (T.unpack text))
    (,) <$> readMaybe ownerLine <*> mapM entry rest
  where
    entry l = case break (== ' ') l of
      (hash, ' ' : more) | (t, ' ' : path) <- break (== ' ') more ->
        (\t' p -> (p, (T.pack hash, t'))) <$> readMaybe t <*> readMaybe path
      _ -> Nothing

-- | Every file with a hash of its bytes, and every directory with a hash of
-- its names, by path from the root.
fingerprint :: FilePath -> IO [(FilePath, T.Text)]
fingerprint root = go "."
  where
    go dir = do
      names <- DL.sort <$> listDirectory (root </> dir)
      real <- filterM (fmap not . pathIsSymbolicLink . (root </>) . (dir </>)) names
      below <- forM real $ \name -> do
        let path = dir </> name
        isDir <- doesDirectoryExist (root </> path)
        if isDir then go path else (\h -> [(path, poolHashHex h)]) <$> hashFiles [root </> path]
      return ((dir, hashText (T.pack (show names))) : concat below)
