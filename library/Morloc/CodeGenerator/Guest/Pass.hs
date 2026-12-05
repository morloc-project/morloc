{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Guest.Pass
Description : Lower guest-language sources into host-language glue
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A pre-realization pass that lowers sourced guest functions into the host pool.
For each guest source it builds the guest library, validates the morloc
signatures against it, generates host glue, and rewrites the 'Source' so that
downstream code sees an ordinary host source. Build products (objects, link
flags) are injected into the package metadata so the host pool links them.

Currently the only guest is Futhark and the only host is C++. Artifacts are
written under @<key>-build/pools/<host>/<host>-guests/<guest>/@ (alongside the
host pool, via the program builder's staging tree), one directory per guest
language, with absolute paths.
-}
module Morloc.CodeGenerator.Guest.Pass
  ( lowerGuests
  ) where

import Control.Monad.Writer (execWriter, tell)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (canonicalizePath, createDirectoryIfMissing)

import Morloc.CodeGenerator.Guest
import Morloc.CodeGenerator.Guest.Futhark (FutharkEntry, futharkGuest, hostEntryTypes, resolveFutharkBuild)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc (pretty, render, (<+>))
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Monad as MM
import Morloc.ProgramBuilder.Build (ensureStagingDir)

-- | Lower every guest source in the typed AST to host glue. A no-op when there
-- are no guest sources.
lowerGuests :: [AnnoS (Indexed TypeU) Many Int] -> MorlocMonad [AnnoS (Indexed TypeU) Many Int]
lowerGuests asts = do
  let futSrcs = concatMap (collectLang futharkLangName) asts
  if null futSrcs
    then return asts
    else lowerFuthark asts futSrcs

-- the guest we currently lower; its Lang drives source collection and rewrite
futharkLangName :: Text
futharkLangName = langName (guestLang futharkGuest)

-- ---------------------------------------------------------------------------
-- Futhark lowering
-- ---------------------------------------------------------------------------

lowerFuthark ::
  [AnnoS (Indexed TypeU) Many Int] ->
  [(Source, TypeU)] ->
  MorlocMonad [AnnoS (Indexed TypeU) Many Int]
lowerFuthark asts futSrcs = do
  outDir <- setupBuildDir (langName (guestLang futharkGuest))
  guestSources <- dedupSources futSrcs
  langParams <- MM.gets stateLangParams
  (backend, device) <- case resolveFutharkBuild langParams of
    Left msg -> MM.throwRejected (pretty msg)
    Right bd -> return bd
  products <- guestBuild futharkGuest guestSources (BuildOpts backend device outDir)
  let sigs = [SourcedSig src t | (src, t) <- futSrcs]
  checked <- guestCheck futharkGuest sigs products
  let glueEntries = map toGlueEntry checked
      hg = guestGlue futharkGuest products glueEntries
  MM.liftIO $ writeFile (hgHeader hg) (T.unpack (render (hgCode hg)))
  injectBuild products
  let bindings = Map.fromList [(guestKey src, (hgHeader hg, fn)) | (src, fn) <- hgBindings hg]
  -- Rewrite the source table too, so downstream include-collection
  -- (metaSources / lookupConstructors) sees the C++ glue header rather than
  -- the raw .fut (which is compiled separately to kernels.o, not #included).
  MM.modify' $ \s -> s {stateSources = GMap.mapVals (map (rewriteFutSource bindings)) (stateSources s)}
  mapM (rewriteSrc bindings) asts

-- Point a futhark Source at its generated glue (header path + function name),
-- keeping srcLang = futhark. Since the lang is not flipped to cpp, the Source
-- is internally inconsistent (lang says futhark, path points at a C++ header),
-- so every store that holds futhark Sources must apply this rewrite or it will
-- try to #include the raw .fut. Currently applied to both the call-site ASTs
-- and stateSources.
rewriteFutSource :: Map (Maybe Path, SrcName) (Path, SrcName) -> Source -> Source
rewriteFutSource bindings src
  | langName (srcLang src) == futharkLangName =
      case Map.lookup (guestKey src) bindings of
        Just (gluePath, glueFn) -> src {srcPath = Just gluePath, srcName = glueFn}
        Nothing -> src
  | otherwise = src

-- | What identifies a guest function: its file and its name there. The
-- alias is local to the module that sources it.
guestKey :: Source -> (Maybe Path, SrcName)
guestKey src = (srcPath src, srcName src)

toGlueEntry :: (SourcedSig, FutharkEntry) -> GlueEntry FutharkEntry
toGlueEntry (sig, entry) =
  let (argTs, retT) = hostEntryTypes entry
   in GlueEntry sig entry argTs retT

-- ---------------------------------------------------------------------------
-- AST helpers
-- ---------------------------------------------------------------------------

-- collect (source, node type) for every SrcCall of the given language
collectLang :: Text -> AnnoS (Indexed TypeU) Many Int -> [(Source, TypeU)]
collectLang lang = go
  where
    go :: AnnoS (Indexed TypeU) Many Int -> [(Source, TypeU)]
    go (AnnoS (Idx _ t) _ e) = case e of
      ExeS (SrcCall (Idx _ src))
        | langName (srcLang src) == lang -> [(src, t)]
      _ -> execWriter (mapExprSM (\c -> tell (go c) >> pure c) e)

-- Point each futhark SrcCall at the generated C++ glue function, but KEEP
-- srcLang = futhark. The call then realizes as its own (futhark) language and
-- co-locates into the host (cpp) pool via 'poolOf' (see Emit.pool /
-- decideRemoteness), rather than being rewritten to a cpp source. The glue is
-- C++, so the cpp translator emits an ordinary in-process call to it.
rewriteSrc ::
  Map (Maybe Path, SrcName) (Path, SrcName) ->
  AnnoS (Indexed TypeU) Many Int ->
  MorlocMonad (AnnoS (Indexed TypeU) Many Int)
rewriteSrc bindings = go
  where
    go :: AnnoS (Indexed TypeU) Many Int -> MorlocMonad (AnnoS (Indexed TypeU) Many Int)
    go (AnnoS g c e) = do
      e' <- case e of
        ExeS (SrcCall (Idx si src))
          | langName (srcLang src) == futharkLangName -> case Map.lookup (guestKey src) bindings of
              Just _ -> pure $ ExeS (SrcCall (Idx si (rewriteFutSource bindings src)))
              Nothing -> MM.throwCompilerBug $
                "the Futhark call to" <+> pretty (srcName src) <+> "has no generated glue"
        _ -> mapExprSM go e
      pure (AnnoS g c e')

-- ---------------------------------------------------------------------------
-- build environment + product injection
-- ---------------------------------------------------------------------------

-- Guest artifacts live alongside the host pool inside the build tree, under
-- <key>-build/pools/<host>/<host>-guests/<guest>/ -- one directory per guest
-- language so multiple guests never collide. Guests always attach to the C++
-- host pool, whose subdir is the "cpp" language key. This pass runs before the
-- program builder, so it lands the files in the builder's staging tree
-- ('ensureStagingDir'), which is later swapped into <key>-build. Absolute paths
-- are used downstream so the source-rewrite and link resolve regardless of
-- build cwd.
setupBuildDir :: Text -> MorlocMonad Path
setupBuildDir guestName = do
  (_, dst) <- ensureStagingDir
  let poolSubdir = "cpp"
  let dir = dst </> "pools" </> poolSubdir </> "cpp-guests" </> T.unpack guestName
  MM.liftIO (createDirectoryIfMissing True dir)
  return dir

dedupSources :: [(Source, TypeU)] -> MorlocMonad [GuestSource]
dedupSources futSrcs = do
  paths <- MM.liftIO (mapM canonicalizePath [p | (src, _) <- futSrcs, Just p <- [srcPath src]])
  return [GuestSource p (guestLang futharkGuest) | p <- nub paths]

-- record the guest objects and link flags so the host pool build links them
injectBuild :: BuildProducts -> MorlocMonad ()
injectBuild products =
  MM.modify' $ \s ->
    s
      { stateGuestObjects = stateGuestObjects s ++ bpObjects products
      , stateGuestLinkFlags = stateGuestLinkFlags s ++ bpLinkFlags products
      }
