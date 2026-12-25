{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Standalone
Description : Build a program as one executable
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A standalone executable (model/runtime/standalone.md) is one Cargo crate: the
nexus, the runtime and, for a program with Rust code, its pool crate with
another @main@ and the binding. A program with no foreign code has no pool, so
its crate is written here.
-}
module Morloc.ProgramBuilder.Standalone
  ( standaloneScripts
  , publishStandalone
  , checkOneRuntime
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Control.Exception (onException)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust
  ( CrateKind (..)
  , makeCargoDocs
  , makeTheMaker
  , resolveRustProfile
  , rustCrateLocks
  , rustLang
  )
import qualified Morloc.Data.PoolHash as PH
import Morloc.Data.Doc (dquotes, hsep, pretty, punctuate, render, squotes, (<+>))
import qualified Morloc.Language as ML
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import qualified Morloc.ProgramBuilder.Musl as Musl
import qualified System.Directory as SD
import System.FilePath (takeDirectory, takeFileName)
import System.Process (getCurrentPid)

-- | The scripts of a standalone build, given those of its pools: the Rust
-- pool, which was emitted as the executable's crate, or a crate of the
-- runtime alone.
standaloneScripts :: [Script] -> MorlocMonad [Script]
standaloneScripts pools =
  case [ML.langName (scriptLang p) | p <- pools, scriptLang p /= rustLang] of
    [] | null pools -> pure <$> pureCrate
       | otherwise -> return pools
    langs ->
      MM.throwRejected $
        "a standalone executable holds only Rust code, and this program also needs"
          <+> hsep (punctuate "," (map (squotes . pretty) langs))

pureCrate :: MorlocMonad Script
pureCrate = do
  home <- MM.asks configHome
  installDir <- MM.gets stateInstallDir
  profile <- MM.gets stateLangParams >>= either (MM.throwRejected . pretty) return . resolveRustProfile
  (locks, lockText) <- rustCrateLocks StandalonePure
  let crateName = "pool_" <> PH.hashText (maybe "" T.pack installDir)
      (cargoToml, buildRs) = makeCargoDocs StandalonePure crateName Map.empty Map.empty home Nothing profile
  maker <- makeTheMaker StandalonePure crateName locks
  return
    Script
      { scriptBase = "pool"
      , scriptLang = rustLang
      , scriptCode =
          "." :/ Dir "pools"
            [ Dir (ML.poolDirKey rustLang)
                [ File "Cargo.toml" (Code (render cargoToml))
                , File "Cargo.lock" (Code lockText)
                , File "build.rs" (Code (render buildRs))
                , Dir "src" [File "main.rs" (Code pureMain)]
                ]
            ]
      , scriptMake = maker
      }

pureMain :: T.Text
pureMain =
  T.unlines
    [ "extern crate morloc_runtime as _;"
    , ""
    , "fn main() {"
    , "    morloc_nexus::program::embed(include_str!(\"../../../manifest.json\"), None);"
    , "    morloc_nexus::nexus_main();"
    , "}"
    ]

-- | SOLO-9: the lock of the crate that was built names one copy of each
-- morloc crate.
checkOneRuntime :: T.Text -> Either T.Text ()
checkOneRuntime lock =
  case [c | c <- crates, count c > 1] of
    [] -> Right ()
    cs -> Left ("the executable would hold more than one copy of " <> T.intercalate ", " cs)
  where
    crates = ["morloc-runtime-static", "morloc-runtime-types", "morloc-manifest", "morloc-nexus", "rustmorloc"]
    count c = length [() | l <- T.lines lock, l == "name = \"" <> c <> "\""]

-- | Put the executable built in the staging directory @dst@ at its
-- destination in one step (ALONE-8).
publishStandalone :: FilePath -> Standalone -> MorlocMonad ()
publishStandalone dst standalone = do
  let out = standaloneOut standalone
      poolDir = dst </> "pools" </> ML.poolDirKey rustLang
  lock <- liftIO $ TIO.readFile (poolDir </> "Cargo.lock")
  either (MM.throwCompilerBug . pretty) return (checkOneRuntime lock)
  when (standaloneLibc standalone == MuslLibc) $ do
    chosen <- Musl.loadTimeChoices <$> liftIO (BS.readFile (poolDir </> ML.makeExecutablePoolName rustLang))
    when (chosen > 0) . MM.throwRejected $
      "The C code of a crate has" <+> pretty chosen
        <+> "functions chosen when a program is loaded (ifunc or target_clones), which a static executable cannot do."
  isDir <- liftIO $ SD.doesDirectoryExist out
  when isDir . MM.throwRejected $
    "Cannot write" <+> dquotes (pretty out) <> ": a directory of that name already exists."
  liftIO $ do
    pid <- getCurrentPid
    let beside = takeDirectory out </> ("." <> takeFileName out <> ".tmp." <> show pid)
    ( SD.copyFileWithMetadata (poolDir </> ML.makeExecutablePoolName rustLang) beside
        >> SD.renameFile beside out
      )
      `onException` SD.removePathForcibly beside
