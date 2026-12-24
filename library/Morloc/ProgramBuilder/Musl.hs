{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.ProgramBuilder.Musl
Description : The tools that build a static Linux executable
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A static executable (SOLO) is linked against musl. That needs Rust's standard
library for the musl target and a C compiler for the C code that crates hold.
Neither comes with Rust or with morloc (ALONE-14).
-}
module Morloc.ProgramBuilder.Musl
  ( muslTarget
  , MuslTools (..)
  , CCompiler (..)
  , chooseCompiler
  , stdInstallCommand
  , findMuslTools
  , probeMuslTools
  , muslEnvironment
  , underMusl
  ) where

import Control.Exception (SomeException, bracket, try)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Morloc.System as MS
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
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
import System.FilePath ((</>))
import System.Process (getCurrentPid, readProcessWithExitCode)

muslTarget :: String
muslTarget = "x86_64-unknown-linux-musl"

-- | A C compiler that makes objects for musl.
data CCompiler
  = -- | one that needs no arguments to do so
    Direct String
  | -- | zig, which must be told
    Zig FilePath
  deriving (Eq, Show)

data MuslTools = MuslTools
  { mtCompiler :: String
  , mtArchiver :: Maybe String
  }
  deriving (Eq, Show)

-- | The user's own setting, under the name Cargo build scripts read, then the
-- names distributions give a musl gcc, then zig.
chooseCompiler :: Monad m => Maybe String -> (String -> m (Maybe FilePath)) -> m (Maybe CCompiler)
chooseCompiler (Just cc) _ | not (null cc) = return (Just (Direct cc))
chooseCompiler _ find = go ([(n, Direct) | n <- gccs] ++ [(n, Zig) | n <- zigs])
  where
    gccs = ["x86_64-linux-musl-gcc", "musl-gcc"]
    zigs = ["zig", "x86_64-conda-linux-gnu-zig"]
    go [] = return Nothing
    go ((name, made) : rest) = find name >>= maybe (go rest) (return . Just . made)

compilerVar, archiverVar :: String
compilerVar = "CC_x86_64_unknown_linux_musl"
archiverVar = "AR_x86_64_unknown_linux_musl"

-- | The tools, or what is missing and how to install it. @toolDir@ holds the
-- scripts that make zig answer as a C compiler does.
findMuslTools :: FilePath -> IO (Either String MuslTools)
findMuslTools toolDir = do
  std <- missingStd
  found <- lookupEnv compilerVar >>= \own -> chooseCompiler own findExecutable
  case (std, found) of
    (Nothing, Just (Direct cc)) -> Right . MuslTools cc <$> lookupEnv archiverVar
    (Nothing, Just (Zig zig)) -> do
      cc <- script "cc" (zigCompiler zig)
      ar <- script "ar" ["exec " <> quote zig <> " ar \"$@\""]
      return (Right (MuslTools cc (Just ar)))
    (missing, compiler) -> return . Left . unlines $
      ["A static executable needs tools that are not installed."]
        <> maybe [] id missing
        <> [l | Nothing <- [compiler], l <- compilerHelp]
  where
    script name body = do
      createDirectoryIfMissing True toolDir
      pid <- getCurrentPid
      let path = toolDir </> name
          fresh = path <> "." <> show pid
      writeFile fresh (unlines ("#!/bin/sh" : body))
      getPermissions fresh >>= setPermissions fresh . setOwnerExecutable True
      renameFile fresh path
      return path

-- | zig knows the target by another name, and by default adds checks that call
-- into its own runtime library.
zigCompiler :: FilePath -> [String]
zigCompiler zig =
  [ "for arg do"
  , "  shift"
  , "  case \"$arg\" in"
  , "    --target=*) ;;"
  , "    *) set -- \"$@\" \"$arg\" ;;"
  , "  esac"
  , "done"
  , "exec " <> quote zig <> " cc -target x86_64-linux-musl -fno-sanitize=all \"$@\""
  ]

compilerHelp :: [String]
compilerHelp =
  [ ""
  , "No C compiler for musl was found (x86_64-linux-musl-gcc, musl-gcc or zig)."
  , "Install one of them:"
  , "    conda install -c conda-forge zig      # or list zig in the file that"
  , "                                          # mim modify --conda-packages-file takes"
  , "    apt-get install musl-tools"
  , "or name one in " <> compilerVar <> "."
  ]

run :: String -> [String] -> IO (ExitCode, String, String)
run cmd args = do
  result <- try (readProcessWithExitCode cmd args "") :: IO (Either SomeException (ExitCode, String, String))
  return $ either (\e -> (ExitFailure 127, "", show e)) id result

missingStd :: IO (Maybe [String])
missingStd = do
  (code, out, err) <- run "rustc" ["--print", "target-libdir", "--target", muslTarget]
  let dir = strip out
  present <- if code == ExitSuccess then doesDirectoryExist dir else return False
  files <- if present then listDirectory dir else return []
  if any (\f -> "libstd-" `isPrefixOf` f && ".rlib" `isSuffixOf` f) files
    then return Nothing
    else do
      (_, root, _) <- run "rustc" ["--print", "sysroot"]
      (vcode, version, _) <- run "rustc" ["-vV"]
      let release = listToMaybe [drop 9 l | l <- lines version, "release: " `isPrefixOf` l]
      return . Just $ case release of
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

-- | ALONE-14: build a small static program that calls C. The reason it failed.
probeMuslTools :: MuslTools -> IO (Maybe String)
probeMuslTools tools = do
  tmp <- getTemporaryDirectory
  pid <- getCurrentPid
  let dir = tmp </> "morloc-musl." <> show pid
  bracket (createDirectoryIfMissing True dir) (\_ -> removePathForcibly dir) $ \_ -> do
    let c = dir </> "probe.c"
        o = dir </> "probe.o"
        rs = dir </> "probe.rs"
    writeFile c "#include <string.h>\nint morloc_probe(const char *s) { return (int)strlen(s); }\n"
    writeFile rs $ unlines
      [ "extern \"C\" { fn morloc_probe(s: *const std::ffi::c_char) -> i32; }"
      , "fn main() { std::process::exit(unsafe { morloc_probe(c\"\".as_ptr()) }) }"
      ]
    compiled <- step "The C compiler" (mtCompiler tools) ["-O2", "-c", c, "-o", o]
    case compiled of
      Just e -> return (Just e)
      Nothing ->
        step "Rust" "rustc" $
          ["--edition", "2021", "--target", muslTarget, rs, "-o", dir </> "probe", "-Clink-arg=" <> o] <> linkFlags
  where
    step what cmd args = do
      (code, out, err) <- run cmd args
      return $ case code of
        ExitSuccess -> Nothing
        _ -> Just . unlines $
          [what <> " cannot build a static program for " <> muslTarget <> ":", "$ " <> unwords (cmd : args)]
            <> lines (strip (out <> err))

-- | Variables to set for Cargo, and those to remove: flags meant for the
-- machine's own C library would be passed to every C file of the target.
muslEnvironment :: MuslTools -> ([(String, String)], [String])
muslEnvironment tools =
  ( [ (compilerVar, mtCompiler tools)
    , ("CARGO_ENCODED_RUSTFLAGS", concatWithUnit linkFlags)
    ]
      <> [(archiverVar, ar) | Just ar <- [mtArchiver tools]]
  , ["CFLAGS", "CXXFLAGS", "CPPFLAGS", "LDFLAGS", "RUSTFLAGS"]
  )
  where
    concatWithUnit = T.unpack . T.intercalate "\x1f" . map T.pack

-- | A shell command run in 'muslEnvironment'.
underMusl :: MuslTools -> T.Text -> T.Text
underMusl tools cmd =
  T.unwords $ ["env"] <> concat [["-u", T.pack v] | v <- gone] <> [T.pack (k <> "=" <> quote v) | (k, v) <- set] <> [cmd]
  where
    (set, gone) = muslEnvironment tools
