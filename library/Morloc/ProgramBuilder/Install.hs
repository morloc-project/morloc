{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Install
Description : Install compiled morloc programs system-wide
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module Morloc.ProgramBuilder.Install
  ( listDirectoryRecursive
  , installProgram
  , validateIncludeScope
  , validateIncludeCoverage
  , validateSourcesInRoot
  , copyIncludePattern
  , copyAllFiltered
  , cleanIgnoredFiles
  , resolveIncludePatterns
  , matchGlob
  ) where

import Control.Exception (throwIO)
import Control.Monad (filterM, forM_, when, unless)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Morloc.Completion as Completion
import Morloc.ProgramBuilder.SourceTree (isRegularPath, treeFiles)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv)
import System.Process (callProcess)
import System.FilePath
  ( isAbsolute
  , makeRelative
  , normalise
  , splitDirectories
  , takeDirectory
  , takeFileName
  , (</>)
  )
import System.IO (hPutStrLn, stderr)

-- | Finalize an installed program. The build step has already written
-- @manifest.json@, the pools, and the launcher wrapper(s) into installDir.
-- This function mirrors the package's files from its root into installDir
-- and copies the CLI wrapper to bin/.
installProgram ::
  -- | configHome (e.g. ~/.local/share/morloc)
  String ->
  -- | installDir (e.g. <configHome>/exe/<name>)
  String ->
  -- | installName
  String ->
  -- | package root: the entry module's directory, whose contents are mirrored
  FilePath ->
  -- | include patterns (Nothing = copy everything, Just [] = copy nothing)
  Maybe [Text] ->
  -- | force overwrite
  Bool ->
  IO ()
installProgram configHome installDir installName packageRoot includes force = do
  let binDir = configHome </> "bin"
      binPath = binDir </> installName
      installedWrapper = installDir </> installName

  -- Check for existing bin entry (installDir is already populated by build)
  binExists <- doesFileExist binPath
  when (binExists && not force) $
    throwIO . userError $ "'" <> installName <> "' is already installed. Use --force to overwrite."
  when (binExists && force) $
    removeFile binPath

  -- Mirror the package into installDir
  case includes of
    Nothing -> copyAllFiltered packageRoot installDir
    Just pats -> mapM_ (\pat -> copyIncludePattern (T.unpack pat) packageRoot installDir) pats

  -- Copy the CLI wrapper from installDir to bin/. When the build emitted no
  -- CLI wrapper named after the install (e.g. --no-cli), there is nothing to
  -- place on PATH; the program is still installed and discoverable via its
  -- exe/<name>/ dir, so report that honestly rather than claiming a bin entry.
  wrapperExists <- doesFileExist installedWrapper
  if wrapperExists
    then do
      createDirectoryIfMissing True binDir
      copyFile installedWrapper binPath
      makeExecutable binPath
      -- Check if bin dir is on PATH and print hint if not
      pathEnv <- lookupEnv "PATH"
      let pathStr = fromMaybe "" pathEnv
      when (not (binDir `isInfixOf` pathStr)) $
        hPutStrLn stderr $ "Note: add " <> binDir <> " to your PATH"
      hPutStrLn stderr $ "Installed '" <> installName <> "' to " <> binPath
    else
      hPutStrLn stderr $
        "Installed '" <> installName <> "' (no CLI executable on PATH; build directory at " <> installDir <> ")"

  -- Regenerate shell completions. The exe dir is the parent of installDir
  -- (`<exeDir>/<name>`); completions live under the runtime home.
  Completion.regenerateCompletions False (takeDirectory installDir) (configHome </> "completions")

-- ======================================================================
-- Copy-everything mode (default)
-- ======================================================================

-- | Always-excluded patterns, applied even without a .morlocignore file.
defaultIgnorePatterns :: [String]
defaultIgnorePatterns =
  [ ".git/"
  , ".morlocignore"
  ]

-- | Copy all files from srcRoot to dstRoot, excluding files that match
-- .morlocignore patterns and always-excluded patterns. Preserves
-- relative directory structure.
copyAllFiltered :: FilePath -> FilePath -> IO ()
copyAllFiltered srcRoot dstRoot = do
  userPatterns <- readMorlocIgnore (srcRoot </> ".morlocignore")
  let allPatterns = defaultIgnorePatterns ++ userPatterns
  files <- listDirectoryRecursive srcRoot
  let relFiles = map (makeRelative srcRoot) files
      kept = filter (not . isIgnored allPatterns) relFiles
  forM_ kept $ \rel -> do
    let dst = dstRoot </> rel
    createDirectoryIfMissing True (takeDirectory dst)
    -- Skip if dst already exists (build artifacts placed by the compiler)
    dstExists <- doesFileExist dst
    unless dstExists $
      copyFile (srcRoot </> rel) dst

-- | Remove files matching .morlocignore and always-excluded patterns
-- from an already-populated directory. Used after git clone for module
-- install to clean up ignored files in-place.
cleanIgnoredFiles :: FilePath -> IO ()
cleanIgnoredFiles dir = do
  userPatterns <- readMorlocIgnore (dir </> ".morlocignore")
  let allPatterns = defaultIgnorePatterns ++ userPatterns
  files <- listDirectoryRecursive dir
  let relFiles = map (makeRelative dir) files
      ignored = filter (isIgnored allPatterns) relFiles
  forM_ ignored $ \rel ->
    removeFile (dir </> rel)
  -- Clean up empty directories left behind
  cleanEmptyDirs dir

-- | Remove empty directories recursively (bottom-up).
cleanEmptyDirs :: FilePath -> IO ()
cleanEmptyDirs dir = do
  entries <- listDirectory dir
  forM_ entries $ \entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    when isDir $ do
      cleanEmptyDirs path
      subEntries <- listDirectory path
      when (null subEntries) $
        removeDirectoryRecursive path

-- ======================================================================
-- .morlocignore parsing
-- ======================================================================

-- | Read and parse a .morlocignore file. Returns empty list if the file
-- does not exist.
readMorlocIgnore :: FilePath -> IO [String]
readMorlocIgnore path = do
  exists <- doesFileExist path
  if exists
    then do
      content <- readFile path
      return $ parseIgnorePatterns content
    else return []

-- | Parse .morlocignore content into a list of patterns.
-- Supports: blank lines, # comments, negation with !, trailing / for dirs.
parseIgnorePatterns :: String -> [String]
parseIgnorePatterns = filter (not . null) . map clean . lines
  where
    clean line =
      let trimmed = dropWhile (== ' ') line
      in if null trimmed || head trimmed == '#'
           then ""
           else trimmed

-- | Check if a relative path should be ignored based on ignore patterns.
-- Supports: glob patterns, directory patterns (trailing /), negation (!).
isIgnored :: [String] -> FilePath -> Bool
isIgnored patterns relPath = foldl apply False patterns
  where
    apply acc pat
      | "!" `isPrefixOf` pat =
          if matchIgnorePattern (drop 1 pat) relPath then False else acc
      | otherwise =
          if matchIgnorePattern pat relPath then True else acc

-- | Match a single ignore pattern against a relative path.
matchIgnorePattern :: String -> FilePath -> Bool
matchIgnorePattern pat relPath
  -- Directory pattern: "build/" matches any path under build/
  | "/" `isSuffixOf` pat =
      let dir = init pat
      in dir == relPath
           || (dir ++ "/") `isPrefixOf` relPath
           || ("/" ++ dir ++ "/") `isInfixOf` ("/" ++ relPath)
           || takeFileName (takeDirectory relPath) == dir
  -- Pattern contains / -> match against full relative path
  | '/' `elem` pat = matchGlob pat relPath
  -- Pattern without / -> match against filename only
  | otherwise = matchGlob pat (takeFileName relPath)

-- ======================================================================
-- Allowlist mode (explicit include patterns)
-- ======================================================================

-- | Copy the files of the directory @src@, walked within @bound@, to @dst@.
copyDirectoryRecursive :: FilePath -> FilePath -> FilePath -> IO ()
copyDirectoryRecursive bound src dst = do
  createDirectoryIfMissing True dst
  files <- either (throwIO . userError) return =<< treeFiles bound src
  forM_ files $ \f -> do
    let target = dst </> makeRelative src f
    createDirectoryIfMissing True (takeDirectory target)
    copyFile f target

{- | Copy files matching an include pattern, preserving relative paths.
Trailing "/" means copy a directory recursively.
"*" in a pattern means glob match.
Otherwise treated as an exact file/directory path.
A pattern that matches nothing is refused.
-}
copyIncludePattern :: String -> FilePath -> FilePath -> IO ()
copyIncludePattern pattern srcRoot dstRoot
  | "/" `isSuffixOf` pattern = do
      let dirName = init pattern
          srcDir = srcRoot </> dirName
      exists <- doesDirectoryExist srcDir
      if exists
        then copyDirectoryRecursive srcRoot srcDir (dstRoot </> dirName)
        else matchesNothing
  | '*' `elem` pattern = do
      files <- listDirectoryRecursive srcRoot
      let matching = filter (matchGlob pattern . makeRelative srcRoot) files
      when (null matching) matchesNothing
      mapM_
        ( \f -> do
            let rel = makeRelative srcRoot f
                dst = dstRoot </> rel
            createDirectoryIfMissing True (takeDirectory dst)
            copyFile f dst
        )
        matching
  | otherwise = do
      let srcPath = srcRoot </> pattern
      isFile <- doesFileExist srcPath
      isDir <- doesDirectoryExist srcPath
      regular <- isRegularPath srcPath
      when (isFile && not regular) $
        throwIO . userError $ "The include pattern " <> show pattern <> " names " <> srcPath <> ", which is not a regular file"
      if isFile
        then do
          let dst = dstRoot </> pattern
          createDirectoryIfMissing True (takeDirectory dst)
          copyFile srcPath dst
        else
          if isDir
            then
              copyDirectoryRecursive srcRoot srcPath (dstRoot </> pattern)
            else
              matchesNothing
  where
    matchesNothing =
      throwIO . userError $
        "The include pattern " <> show pattern <> " matches nothing under " <> srcRoot

-- | Every file under a directory, by the rules of 'treeFiles'; a missing
-- directory has none.
listDirectoryRecursive :: FilePath -> IO [FilePath]
listDirectoryRecursive dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then return []
    else either (throwIO . userError) return =<< treeFiles dir dir

{- | Simple glob pattern matching supporting * (any sequence within a segment)
and ** (any path segments). Matches against relative paths.
-}
matchGlob :: String -> FilePath -> Bool
matchGlob [] [] = True
matchGlob ('*' : '*' : '/' : rest) path =
  matchGlob rest path || case break (== '/') path of
    (_, '/' : remaining) -> matchGlob ('*' : '*' : '/' : rest) remaining
    _ -> False
matchGlob ('*' : rest) path = any (\i -> matchGlob rest (drop i path)) [0 .. length segment]
  where
    segment = takeWhile (/= '/') path
matchGlob (p : rest) (c : cs) | p == c = matchGlob rest cs
matchGlob _ _ = False

-- ======================================================================
-- Validation
-- ======================================================================

-- | Make a file executable (0755 so group/other can execute too)
makeExecutable :: FilePath -> IO ()
makeExecutable path = callProcess "chmod" ["755", path]

{- | Reject include patterns that escape the package root.

An include path is only valid if it resolves to a location inside the
directory that contains package.yaml (and the main .loc script). Absolute
paths are rejected outright; relative paths are rejected if normalising
them produces a leading @..@ segment.

This closes the obvious footgun of a package referencing files outside the
project directory, which would break reproducibility and make installs
depend on ambient filesystem layout.
-}
validateIncludeScope :: [Text] -> IO ()
validateIncludeScope patterns =
  case filter (not . inScope . T.unpack) patterns of
    [] -> return ()
    bad ->
      throwIO . userError $
        "Invalid `include` in package.yaml: the following entries escape the "
          <> "package directory (absolute paths and `..` are not allowed):\n"
          <> unlines (map (("  " <>) . T.unpack) bad)
  where
    inScope :: String -> Bool
    inScope pat
      | isAbsolute pat = False
      | otherwise =
          case splitDirectories (normalise pat) of
            (".." : _) -> False
            segs -> not (any (== "..") segs)

{- | Expand a list of include patterns against a root directory, returning
the resulting file paths (absolute, sorted lexicographically,
deduplicated).

Patterns follow the same syntax as @packageInclude@: literal paths,
@*@ within a path segment, @**@ across segments, trailing @/@ for a
directory. Patterns are interpreted relative to @root@. Directory
matches expand to every file beneath them.

The caller is expected to have already passed the patterns through
'validateIncludeScope'; this function does not re-validate.

A pattern that matches nothing contributes no paths; the caller decides
whether that is an error ('copyIncludePattern' refuses it).
-}
resolveIncludePatterns ::
  -- | project root (directory containing the main YAML / .loc script)
  FilePath ->
  -- | patterns as written in YAML
  [Text] ->
  IO [FilePath]
resolveIncludePatterns root patterns = do
  rootExists <- doesDirectoryExist root
  if not rootExists
    then return []
    else do
      allFiles <- listDirectoryRecursive root
      let matchesPattern :: String -> [FilePath]
          matchesPattern pat
            | "/" `isSuffixOf` pat =
                let dir = init pat
                    pfx = dir ++ "/"
                in [ f | f <- allFiles, let rel = makeRelative root f
                        , pfx `isPrefixOf` rel || rel == dir ]
            | '*' `elem` pat =
                [ f | f <- allFiles, matchGlob pat (makeRelative root f) ]
            | otherwise =
                let p = root </> pat
                in filter (== p) allFiles
      let matched = concatMap (matchesPattern . T.unpack) patterns
      return . dedupSorted $ matched
  where
    dedupSorted :: [FilePath] -> [FilePath]
    dedupSorted = uniq . sort
    uniq (x : y : rest) | x == y = uniq (y : rest)
    uniq (x : rest) = x : uniq rest
    uniq [] = []

{- | Verify that every directly-sourced file in the compiled program is
covered by at least one include pattern.

Only runs in strict mode (when include patterns are explicitly specified).
In default mode (include everything), this check is skipped since all
files are copied.

Note: we only check /directly/ sourced files, not files that those sources
in turn import (e.g., one R file calling @source()@ on another). Transitive
dependencies cannot be discovered without executing the source language.
-}
validateIncludeCoverage ::
  -- | package root (directory containing the main .loc script / package.yaml)
  FilePath ->
  -- | include patterns as written in package.yaml
  [Text] ->
  -- | absolute filesystem paths of every directly-sourced file
  [FilePath] ->
  IO ()
validateIncludeCoverage packageRoot patterns sourcePaths = do
  let patStrs = map T.unpack patterns
      relPaths = [ rel
                 | p <- sourcePaths
                 , let rel = makeRelative packageRoot (normalise p)
                 , not (isAbsolute rel)
                 , not ("../" `isPrefixOf` rel)
                 , rel /= ".."
                 ]
      uncovered = filter (not . isCovered patStrs) relPaths
  case uncovered of
    [] -> return ()
    missing ->
      throwIO . userError $
        "The following source files are referenced from your morloc program "
          <> "but not listed in `include` in package.yaml:\n"
          <> unlines (map ("  " <>) missing)
          <> "\nAdd them to `include` so they are copied into the install:\n"
          <> "  include:\n"
          <> unlines (map (("    - " <>)) missing)

-- | Refuse a sourced file whose path starts in the package root but leaves it
-- through @..@: the install mirrors only the package root, so the installed
-- program could not read it. A path that does not start in the root, such as
-- an installed module's file, is not the package's.
validateSourcesInRoot ::
  -- | package root (directory containing the main .loc script / package.yaml)
  FilePath ->
  -- | filesystem paths of every directly-sourced file
  [FilePath] ->
  IO ()
validateSourcesInRoot packageRoot sourcePaths = do
  rawRoot <- components packageRoot
  let root = collapse rawRoot
      startsInRoot cs = rawRoot `isPrefixOf` cs || root `isPrefixOf` cs
      leaves cs = startsInRoot cs && not (root `isPrefixOf` collapse cs)
  outside <- filterM (fmap leaves . components) sourcePaths
  case outside of
    [] -> return ()
    _ ->
      throwIO . userError $
        "These sourced files lie outside the package root " <> packageRoot
          <> " and would not be installed:\n"
          <> unlines (map ("  " <>) outside)
  where
    components p = splitDirectories <$> makeAbsolute p
    collapse = foldl step []
    step acc "." = acc
    step acc ".." = if length acc > 1 then init acc else acc
    step acc c = acc ++ [c]

-- | True if any include pattern matches the given relative path.
isCovered :: [String] -> FilePath -> Bool
isCovered patterns relPath = any (coversOne relPath) patterns
  where
    coversOne :: FilePath -> String -> Bool
    coversOne rel pat
      -- `src/` matches anything inside the src/ directory
      | "/" `isSuffixOf` pat =
          let dir = init pat
          in (dir ++ "/") `isPrefixOf` rel
      -- glob pattern
      | '*' `elem` pat = matchGlob pat rel
      -- exact path
      | otherwise = pat == rel

