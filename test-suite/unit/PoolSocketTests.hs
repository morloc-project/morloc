{-# LANGUAGE OverloadedStrings #-}

-- | The pool socket prefix: every runtime and binder spells it as the compiler does.
module PoolSocketTests (poolSocketTests) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (sort)
import qualified Data.Text.Encoding as TE
import Morloc.Language (poolSocketPrefix)
import qualified System.Directory as SD
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

prefix :: BS.ByteString
prefix = TE.encodeUtf8 poolSocketPrefix

quoted :: BS.ByteString
quoted = "\"" <> prefix <> "\""

-- The one declaration in each language that spells the prefix.
definers :: [(FilePath, BS.ByteString)]
definers =
  [ ("library/Morloc/Language.hs", "poolSocketPrefix = " <> quoted)
  , ("runtime/morloc-runtime-types/src/lib.rs", "pub const POOL_SOCKET_PREFIX: &str = " <> quoted <> ";")
  , ("binders/cpp/pool.cpp", "static constexpr const char* MLC_POOL_SOCKET_PREFIX = " <> quoted <> ";")
  , ("binders/py/pool.py", "_MLC_POOL_SOCKET_PREFIX = " <> quoted)
  , ("binders/r/pool.R", "paste0(global_state$tmpdir, \"/\", " <> quoted <> ", lang)")
  ]

-- Test fixtures that spell whole socket names, with how many each holds.
fixtures :: [(FilePath, Int)]
fixtures =
  [ ("runtime/morloc-manifest/src/lib.rs", 1)
  , ("runtime/morloc-nexus/src/mcp.rs", 1)
  , ("runtime/morloc-nexus/src/phase2.rs", 3)
  , ("runtime/morloc-runtime-types/src/stdio_proto.rs", 2)
  , ("runtime/morloc-runtime/src/ipc_ffi.rs", 8)
  ]

scanned :: [String]
scanned = [".hs", ".rs", ".c", ".h", ".cpp", ".hpp", ".py", ".R", ".r", ".yaml", ".yml", ".sh", ".toml", ".loc"]

sources :: FilePath -> IO [FilePath]
sources dir = do
  names <- SD.listDirectory dir
  fmap concat . forM names $ \n -> do
    let path = dir </> n
    isDir <- SD.doesDirectoryExist path
    if isDir
      then if n `elem` ["target", "nanoarrow", ".claude"] then return [] else sources path
      else return [path | takeExtension n `elem` scanned]

-- Occurrences of the prefix, not counting the unrelated word "pipe-closed".
mentions :: BS.ByteString -> Int
mentions hay = case BS.breakSubstring prefix hay of
  (_, rest)
    | BS.null rest -> 0
    | otherwise ->
        let after = BS.drop (BS.length prefix) rest
         in (if "closed" `BS.isPrefixOf` after then 0 else 1) + mentions after

poolSocketTests :: TestTree
poolSocketTests =
  testGroup
    "pool socket name"
    [ testCase "each definer declares the compiler's prefix" $
        mapM_
          ( \(f, decl) -> do
              src <- BS.readFile f
              assertBool (f <> " lacks " <> BC.unpack decl) (decl `BS.isInfixOf` src)
          )
          definers
    , testCase "no other source spells the prefix" $ do
        files <- concat <$> mapM sources ["library", "binders", "runtime", "executable"]
        found <- fmap concat . forM files $ \f -> do
          n <- mentions <$> BS.readFile f
          return [(f, n) | n > 0]
        sort found @?= sort ([(f, 1) | (f, _) <- definers] <> fixtures)
    ]
