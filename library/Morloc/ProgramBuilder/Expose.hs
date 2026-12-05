{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Expose
Description : Stage the exposed files of a program's packages (PKG-23)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A build sees the exposed files (headers, Python modules, R packages, shared
libraries) of exactly the packages in its closure, each from the one copy
the build reads (PKG-18): a working tree's files as its @expose@ patterns
match them, an installed package's from the environment. They are staged in
the build's @expose/@ directory, which every pool searches instead of the
environment's shared @modules/@ directory.
-}
module Morloc.ProgramBuilder.Expose
  ( stageExposures
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.List (sort)
import qualified Data.Map as Map
import Data.Text (Text)
import Morloc.Data.Doc
import qualified Morloc.Module as Mod
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.ProgramBuilder.Build (stagedExposeDir)
import qualified System.Directory as SD
import System.FilePath (takeDirectory, (</>))

data Copy = Tree !Path | Installed

-- | Fill the build's @expose/@ directory from the packages in the closure.
stageExposures :: MorlocMonad ()
stageExposures = do
  config <- MM.ask
  overlay <- stagedExposeDir
  packages <- MM.gets (Map.elems . stateModulePackages)
  ws <- MM.gets stateWorkingSet
  program <- MM.gets stateProgramPackage
  isInstall <- MM.gets stateInstall
  programIsPackage <- installedProgramPackage program
  liftIO $ mapM_ (SD.createDirectoryIfMissing True . (overlay </>)) ["include", "python", "R", "lib"]
  libs <- fmap concat . forM (unique packages) $ \key -> case Mod.parseModuleKey key of
    Left _ -> return []
    Right (mid, _) -> do
      let ownCopy = isInstall && key == program
      case Map.lookup key ws of
        Just tree -> stageTree overlay mid tree ownCopy >> return []
        Nothing
          | key /= program || programIsPackage ->
              stageInstalled (Mod.exposeDirsFor config mid) (Mod.exposeLayout overlay mid) ownCopy
                >> installedLibs key (Mod.exposeLibDir (Mod.exposeDirsFor config mid)) ownCopy
          | otherwise -> return []
  stageLibs overlay libs
  refuseSharedRPackages overlay
  where
    -- The program is an installed package when it is built from its
    -- installed copy (`morloc install --build`), not a standalone program
    -- that happens to share an installed package's name.
    installedProgramPackage :: Text -> MorlocMonad Bool
    installedProgramPackage program = do
      config <- MM.ask
      root <- MM.gets stateProjectRoot
      case (Mod.parseModuleKey program, root) of
        (Right (mid, _), Just r) -> liftIO $ do
          a <- SD.canonicalizePath r
          b <- SD.canonicalizePath (Mod.moduleInstallDir config mid)
          return (a == b)
        _ -> return False

-- | A working tree's exposed files, each linked (or, for the program an
-- install builds, copied) where an install would put it. A tree package's
-- setup script never runs, so one that declares one is refused.
stageTree :: Path -> Mod.ModuleId -> WorkingTree -> Bool -> MorlocMonad ()
stageTree overlay mid tree ownCopy = do
  let root = wtRoot tree
  meta <- Mod.readPackageMeta root
  forM_ (packageSetup meta) $ \_ ->
    MM.throwRejected $
      "The package" <+> squotes (pretty (Mod.moduleKey mid)) <+> "declares a setup script, and this build reads it from its working tree"
        <+> pretty root <+> "because" <+> Mod.treeReason tree <> ". A setup script runs only when a package is installed,"
        <+> "so a build can read such a package only from its installed copy."
  files <- liftIO (try (Mod.exposedFiles mid (packageExpose meta) root))
    >>= either (\e -> MM.throwRejected (pretty (show (e :: IOException)))) return
  let dirs = Mod.exposeLayout overlay mid
  liftIO . forM_ files $ \(dirOf, src, rel) -> do
    let dst = dirOf dirs </> rel
    SD.createDirectoryIfMissing True (takeDirectory dst)
    if ownCopy then SD.copyFile src dst else SD.createFileLink src dst

-- | An installed package's exposure directories, each linked (or copied)
-- whole.
stageInstalled :: Mod.ExposeDirs -> Mod.ExposeDirs -> Bool -> MorlocMonad ()
stageInstalled from to ownCopy =
  forM_ [Mod.exposeCppDir, Mod.exposePyDir, Mod.exposeRDir] $ \dirOf -> liftIO $ do
    exists <- SD.doesDirectoryExist (dirOf from)
    when exists $ do
      SD.createDirectoryIfMissing True (takeDirectory (dirOf to))
      if ownCopy then copyTree (dirOf from) (dirOf to) else SD.createDirectoryLink (dirOf from) (dirOf to)

-- | The entries of an installed package's library directory, which its
-- setup script built: for each, its name, the package, its path, and
-- whether it is copied.
installedLibs :: Text -> Path -> Bool -> MorlocMonad [(Path, Text, Path, Bool)]
installedLibs key dir ownCopy = liftIO $ do
  exists <- SD.doesDirectoryExist dir
  entries <- if exists then SD.listDirectory dir else return []
  return [(e, key, dir </> e, ownCopy) | e <- entries]

-- | Put the packages' shared libraries in the build's one library
-- directory, refusing two packages that provide one name.
stageLibs :: Path -> [(Path, Text, Path, Bool)] -> MorlocMonad ()
stageLibs overlay libs = do
  let owners = Map.fromListWith (flip (++)) [(e, [k]) | (e, k, _, _) <- libs]
  forM_ (Map.toList owners) $ \(e, ks) -> case ks of
    (a : b : _) ->
      MM.throwRejected $
        "The packages" <+> squotes (pretty a) <+> "and" <+> squotes (pretty b)
          <+> "both provide the shared library" <+> squotes (pretty e) <> ", and a program loads one library of a name"
    _ -> return ()
  liftIO . forM_ libs $ \(e, _, src, ownCopy) -> do
    let dst = overlay </> "lib" </> e
    isDir <- SD.doesDirectoryExist src
    case (ownCopy, isDir) of
      (True, True) -> copyTree src dst
      (True, False) -> SD.copyFile src dst
      (False, True) -> SD.createDirectoryLink src dst
      (False, False) -> SD.createFileLink src dst

-- | R loads one package of a name per process (PKG-3), so two packages of
-- the closure may not expose R packages of one name.
refuseSharedRPackages :: Path -> MorlocMonad ()
refuseSharedRPackages overlay = do
  let rRoot = overlay </> "R"
  libs <- liftIO $ SD.listDirectory rRoot
  named <- fmap concat . forM libs $ \l -> do
    names <- liftIO $ SD.listDirectory (rRoot </> l)
    return [(n, [l]) | n <- names]
  let shared = Map.toList (Map.map sort (Map.filter ((> 1) . length) (Map.fromListWith (++) named)))
  unless (null shared) . MM.throwRejected . vsep $
    [ "The libraries" <+> hsep (punctuate "," (map (squotes . pretty) ls)) <+> "each expose an R package named"
        <+> squotes (pretty n) <> ", and R loads one package of a name"
    | (n, ls) <- shared
    ]

copyTree :: Path -> Path -> IO ()
copyTree from to = do
  SD.createDirectoryIfMissing True to
  entries <- SD.listDirectory from
  dirs <- filterM (SD.doesDirectoryExist . (from </>)) entries
  forM_ entries $ \e ->
    if e `elem` dirs then copyTree (from </> e) (to </> e) else SD.copyFile (from </> e) (to </> e)
