{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Musl
Description : The tools that build a static Linux executable
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A static executable (SOLO) is linked against musl. That needs Rust's standard
library for the musl target, which comes with musl itself, and a C compiler for
the C code that crates hold (ALONE-14). Any gcc will do with musl's headers,
which morloc's runtime source holds (@musl/include@, as musl 1.2.5 installs
them for x86_64).
-}
module Morloc.ProgramBuilder.Musl
  ( muslTarget
  , MuslTools (..)
  , CCompiler (..)
  , chooseCompiler
  , stdInstallCommand
  , findMuslTools
  , probeMuslTools
  , gccWrapper
  , loadTimeChoices
  , muslEnvironment
  , underMusl
  ) where

import Control.Exception (SomeException, bracket, try)
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Text as T
import qualified Morloc.Data.PoolHash as PH
import qualified Morloc.System as MS
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removePathForcibly
  , renameFile
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.Process (getCurrentPid, readProcessWithExitCode)

muslTarget :: String
muslTarget = "x86_64-unknown-linux-musl"

-- | Where C code for musl is compiled.
data CCompiler
  = -- | a compiler that needs no arguments to do so
    Direct String
  | -- | a gcc for this system's C library, which must be given musl's headers
    Gcc FilePath
  deriving (Eq, Show)

data MuslTools = MuslTools
  { mtCompiler :: String
  , mtCxxCompiler :: String
  , mtArchiver :: Maybe String
  , mtHeaders :: Maybe Headers
  -- ^ set when morloc chose what the compiler reads
  }
  deriving (Eq, Show)

data Headers = Headers
  { headerDirs :: [FilePath]
  -- ^ the only directories the compiler may search
  , headerVersion :: String
  }
  deriving (Eq, Show)

-- | The user's own setting, under the name Cargo build scripts read, then the
-- names distributions give a musl gcc, then the environment's gcc, whose own
-- setting is @cc@.
chooseCompiler :: Monad m => Maybe String -> Maybe String -> (String -> m (Maybe FilePath)) -> m (Maybe CCompiler)
chooseCompiler (Just named) _ _ | not (null named) = return (Just (Direct named))
chooseCompiler _ cc find = go ([(n, Direct) | n <- muslGccs] ++ [(n, Gcc) | n <- maybe [] pure cc ++ ["gcc", "cc"], not (null n)])
  where
    muslGccs = ["x86_64-linux-musl-gcc", "musl-gcc"]
    go [] = return Nothing
    go ((name, made) : rest) = find name >>= maybe (go rest) (return . Just . made)

compilerVar, cxxCompilerVar, archiverVar :: String
compilerVar = "CC_x86_64_unknown_linux_musl"
cxxCompilerVar = "CXX_x86_64_unknown_linux_musl"
archiverVar = "AR_x86_64_unknown_linux_musl"

-- | The tools, or what is missing and how to install it. @muslDir@ holds musl's
-- headers, @toolDir@ the scripts that stand in for compilers.
findMuslTools :: FilePath -> FilePath -> IO (Either String MuslTools)
findMuslTools muslDir toolDir = do
  std <- findStd
  named <- lookupEnv compilerVar
  cc <- lookupEnv "CC"
  found <- chooseCompiler named cc findExecutable
  compiler <- case found of
    Nothing -> return (Left (compilerHelp "No C compiler was found."))
    Just (Direct path) -> return (Right (Direct path, Nothing))
    Just (Gcc path) -> fmap (\g -> (Gcc path, Just g)) <$> inspectGcc muslDir path
  case (std, compiler) of
    (Right rustLibs, Right (made, gcc)) -> do
      ownCxx <- lookupEnv cxxCompilerVar
      ownAr <- lookupEnv archiverVar
      cxx <- maybe (script "cxx" noCxx) return (nonEmpty ownCxx)
      case (made, gcc) of
        (Gcc path, Just g) -> do
          wrapped <- script "cc" . (("# musl " <> headerVersion (gccHeaders g)) :) $ gccWrapper path (gccSpecs g) (headerDirs (gccHeaders g)) (rustLibs </> "self-contained")
          return . Right $ MuslTools wrapped cxx (maybe (gccArchiver g) Just (nonEmpty ownAr)) (Just (gccHeaders g))
        _ -> return . Right $ MuslTools (compilerName made) cxx (nonEmpty ownAr) Nothing
    _ ->
      return . Left . unlines $
        ["A static executable needs tools that are not installed."]
          <> either id (const []) std
          <> either id (const []) compiler
  where
    nonEmpty = (>>= \v -> if null v then Nothing else Just v)
    compilerName (Direct p) = p
    compilerName (Gcc p) = p
    -- Cargo rebuilds C code when the compiler's path changes, not its content.
    script name body = do
      let text = unlines ("#!/bin/sh" : body)
          dir = toolDir </> T.unpack (PH.hashText (T.pack text))
          path = dir </> name
      createDirectoryIfMissing True dir
      pid <- getCurrentPid
      let fresh = path <> "." <> show pid
      writeFile fresh text
      getPermissions fresh >>= setPermissions fresh . setOwnerExecutable True
      renameFile fresh path
      return path

data GccFacts = GccFacts
  { gccSpecs :: Maybe FilePath
  , gccHeaders :: Headers
  , gccArchiver :: Maybe FilePath
  }

inspectGcc :: FilePath -> FilePath -> IO (Either [String] GccFacts)
inspectGcc muslDir gcc = do
  own <- ask "-print-file-name=include"
  usable <- maybe (return False) (\d -> doesFileExist (d </> "stddef.h")) own
  let include = muslDir </> "include"
      versionFile = muslDir </> "VERSION"
  shipped <- (&&) <$> doesFileExist (include </> "features.h") <*> doesFileExist versionFile
  case own of
    Just ownDir | usable, shipped -> do
      version <- strip <$> readFile versionFile
      -- conda's gcc adds the environment's headers through its specs; it keeps
      -- those it was built with in this file.
      specs <- ask "-print-file-name=builtin.specs"
      Right . GccFacts specs (Headers [include, ownDir] version) <$> ask "-print-prog-name=ar"
    _ | not usable -> return . Left $ compilerHelp (gcc <> " is not a gcc.")
      | otherwise -> return . Left $
          ["", "The runtime source has no musl headers at " <> include <> ". Run `morloc init -f`."]
  where
    -- gcc answers with the bare name when it has no such file.
    ask question = do
      (code, out, _) <- run gcc [question]
      let path = strip out
      there <- if isAbsolute path then (||) <$> doesFileExist path <*> doesDirectoryExist path else return False
      return (if code == ExitSuccess && there then Just path else Nothing)

-- | A script that runs a gcc as a compiler for musl. It links only static
-- executables, with the libc.a of Rust's musl library in @crtDir@: build
-- scripts link small programs to learn what the C library has.
gccWrapper :: FilePath -> Maybe FilePath -> [FilePath] -> FilePath -> [String]
gccWrapper gcc specs include crtDir =
  [ "link=1"
  , "[ $# -eq 0 ] && link="
  , "for arg do"
  , "  case \"$arg\" in"
  , "    -c|-S|-E|-M|-MM|-fsyntax-only|--version|--help*|-print*|--print*|-dump*|-\\#\\#\\#) link= ;;"
  , "  esac"
  , "done"
  , "[ -z \"$link\" ] && exec " <> compile <> " \"$@\""
  , "exec " <> compile <> " -static -no-pie -nostdlib " <> crt "crt1.o" <> " " <> crt "crti.o" <> " \"$@\""
      <> " -Wl,--start-group -lgcc -lgcc_eh " <> crt "libc.a" <> " -Wl,--end-group " <> crt "crtn.o"
  ]
  where
    compile = unwords $ [quote gcc] <> ["-specs=" <> quote s | Just s <- [specs]] <> ["-nostdinc"] <> ["-isystem " <> quote d | d <- include]
    crt f = quote (crtDir </> f)

noCxx :: [String]
noCxx =
  [ "echo 'morloc compile builds no C++: a crate of this program holds C++ code, and there is no C++ library for musl.' >&2"
  , "echo 'Use `morloc make`, or name a C++ compiler for musl in " <> cxxCompilerVar <> ".' >&2"
  , "exit 1"
  ]

compilerHelp :: String -> [String]
compilerHelp problem =
  [ ""
  , problem <> " The C code that crates hold needs gcc. Install one:"
  , "    conda install -c conda-forge gcc"
  , "    apt-get install gcc"
  , "or name a compiler for musl in " <> compilerVar <> "."
  ]

run :: String -> [String] -> IO (ExitCode, String, String)
run cmd args = do
  result <- try (readProcessWithExitCode cmd args "") :: IO (Either SomeException (ExitCode, String, String))
  return $ either (\e -> (ExitFailure 127, "", show e)) id result

-- | The directory of Rust's libraries for musl, or how to install them.
findStd :: IO (Either [String] FilePath)
findStd = do
  (code, out, err) <- run "rustc" ["--print", "target-libdir", "--target", muslTarget]
  let dir = strip out
  present <- if code == ExitSuccess then doesDirectoryExist dir else return False
  files <- if present then listDirectory dir else return []
  if any (\f -> "libstd-" `isPrefixOf` f && ".rlib" `isSuffixOf` f) files
    then return (Right dir)
    else do
      (_, root, _) <- run "rustc" ["--print", "sysroot"]
      (vcode, version, _) <- run "rustc" ["-vV"]
      let release = listToMaybe [drop 9 l | l <- lines version, "release: " `isPrefixOf` l]
      return . Left $ case release of
        Just v | vcode == ExitSuccess ->
          [ ""
          , "Rust " <> v <> " has no standard library for " <> muslTarget <> ". Install it:"
          , "    " <> stdInstallCommand (strip root) v
          ]
        _ -> ["", "rustc does not run: " <> strip err]

strip :: String -> String
strip = dropWhileEnd (`elem` ("\r\n " :: String))

-- | The command that adds the standard library to the Rust at @sysroot@.
stdInstallCommand :: FilePath -> String -> String
stdInstallCommand sysroot release
  | "/toolchains/" `isInfixOf` sysroot = "rustup target add " <> muslTarget
  | otherwise =
      "curl -fsSL https://static.rust-lang.org/dist/rust-std-" <> release <> "-" <> muslTarget
        <> ".tar.xz | tar -xJ -C " <> quote sysroot <> " --strip-components=2 --wildcards '*/lib/rustlib/"
        <> muslTarget <> "'"

quote :: String -> String
quote = MS.shellQuote

linkFlags :: [String]
linkFlags =
  [ "-Clinker=rust-lld"
  , "-Clinker-flavor=ld.lld"
  , "-Ctarget-feature=+crt-static"
  -- SOLO-10
  , "-Clink-arg=--compress-debug-sections=zlib"
  ]

-- | ALONE-14: build a small static program that holds C, and run it. The
-- reason it failed.
probeMuslTools :: MuslTools -> IO (Maybe String)
probeMuslTools tools = do
  tmp <- getTemporaryDirectory
  pid <- getCurrentPid
  let dir = tmp </> "morloc-musl." <> show pid
  bracket (createDirectoryIfMissing True dir) (\_ -> removePathForcibly dir) $ \_ -> do
    let c = dir </> "probe.c"
        o = dir </> "probe.o"
        rs = dir </> "probe.rs"
        exe = dir </> "probe"
    writeFile c probeC
    writeFile rs $ unlines
      [ "extern \"C\" { fn morloc_probe() -> *const std::ffi::c_char; }"
      , "fn main() { println!(\"{}\", unsafe { std::ffi::CStr::from_ptr(morloc_probe()) }.to_str().unwrap()) }"
      ]
    firstProblem
      [ maybe (return Nothing) (strayHeaders c) (mtHeaders tools)
      , step "The C compiler" (mtCompiler tools) ["-O2", "-fPIC", "-c", c, "-o", o]
      , step "Rust" "rustc" $
          ["--edition", "2021", "--target", muslTarget, rs, "-o", exe, "-Clink-arg=" <> o] <> linkFlags
      , do
          (code, out, err) <- run exe []
          return $ case (code, mtHeaders tools) of
            (ExitFailure n, _) ->
              Just ("A static program built for " <> muslTarget <> " does not run (status " <> show n <> "): " <> strip err)
            (_, Just h) | versionNumbers (strip out) < versionNumbers (headerVersion h) ->
              Just $ "Rust's library for " <> muslTarget <> " holds musl " <> strip out
                <> ", older than morloc's headers for musl " <> headerVersion h <> ". Use a newer Rust."
            _ -> Nothing
      ]
  where
    step what cmd args = do
      (code, out, err) <- run cmd args
      return $ case code of
        ExitSuccess -> Nothing
        _ -> Just . unlines $
          [what <> " cannot build a static program for " <> muslTarget <> ":", "$ " <> unwords (cmd : args)]
            <> lines (strip (out <> err))
    firstProblem [] = return Nothing
    firstProblem (check : rest) = check >>= maybe (firstProblem rest) (return . Just)
    strayHeaders c headers = do
      (_, _, err) <- run (mtCompiler tools) ["-E", "-v", "-o", "/dev/null", c]
      searched <- catMaybes <$> mapM existing [drop 1 l | l <- lines err, " /" `isPrefixOf` l]
      allowed <- mapM canonicalizePath (headerDirs headers)
      return $ case filter (`notElem` allowed) searched of
        [] | all (`elem` searched) allowed -> Nothing
           | otherwise -> Just (mtCompiler tools <> " does not search musl's headers.")
        stray -> Just . unlines $
          (mtCompiler tools <> " also searches the headers of this system:") : map ("    " <>) stray
    existing d = do
      there <- doesDirectoryExist d
      if there then Just <$> canonicalizePath d else return Nothing

versionNumbers :: String -> [Int]
versionNumbers v = [n | part <- T.splitOn "." (T.pack v), (n, _) <- reads (T.unpack part)]

-- | A crate's own C code may use any of this, and under another C library's
-- headers it would compile to something else without an error.
probeC :: String
probeC =
  unlines
    [ "#include <features.h>"
    , "#ifdef __GLIBC__"
    , "#error the C compiler reads the headers of another C library"
    , "#endif"
    , "#include <immintrin.h>"
    , "#include <limits.h>"
    , "#include <pthread.h>"
    , "#include <stdatomic.h>"
    , "#include <stdio.h>"
    , "extern const char __libc_version[];"
    , "static _Thread_local _Atomic int used;"
    , "const char *morloc_probe(void) { atomic_fetch_add(&used, 1); return __libc_version; }"
    ]

-- | Variables to set for Cargo, and those to remove: flags meant for the
-- machine's own C library would be passed to every C file of the target.
muslEnvironment :: MuslTools -> ([(String, String)], [String])
muslEnvironment tools =
  ( [ (compilerVar, mtCompiler tools)
    , (cxxCompilerVar, mtCxxCompiler tools)
    , ("CARGO_ENCODED_RUSTFLAGS", concatWithUnit linkFlags)
    ]
      <> [(archiverVar, ar) | Just ar <- [mtArchiver tools]]
  , [ "CFLAGS", "CXXFLAGS", "CPPFLAGS", "LDFLAGS", "RUSTFLAGS"
    , "CPATH", "C_INCLUDE_PATH", "CPLUS_INCLUDE_PATH", "PKG_CONFIG_ALLOW_CROSS"
    ]
  )
  where
    concatWithUnit = T.unpack . T.intercalate "\x1f" . map T.pack

-- | A shell command run in 'muslEnvironment'.
underMusl :: MuslTools -> T.Text -> T.Text
underMusl tools cmd =
  T.unwords $ ["env"] <> concat [["-u", T.pack v] | v <- gone] <> [T.pack (k <> "=" <> quote v) | (k, v) <- set] <> [cmd]
  where
    (set, gone) = muslEnvironment tools

-- | How many functions of an x86_64 executable are to be chosen when it is
-- loaded (IRELATIVE relocations). A gcc for glibc accepts code that asks for
-- this, and musl does not do it: a call would jump to an unset address.
loadTimeChoices :: BS.ByteString -> Int
loadTimeChoices elf = length . filter (== irelative) $ concatMap entries sections
  where
    irelative = 37 :: Int
    int width at = foldr (\i n -> n `shiftL` 8 .|. byte (at + i)) 0 [0 .. width - 1]
    byte i = maybe 0 fromIntegral (BS.indexMaybe elf i) :: Int
    table = int 8 0x28
    sections = [table + i * int 2 0x3A | i <- [0 .. int 2 0x3C - 1]]
    entries at
      | int 4 (at + 4) == 4 = [int 8 (int 8 (at + 24) + e + 8) .&. 0xffffffff | e <- [0, 24 .. int 8 (at + 32) - 24]]
      | otherwise = []
