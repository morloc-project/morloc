{- |
Module      : UI
Description : CLI argument parsing with optparse-applicative
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Defines the command-line interface for the @morloc@ executable using
optparse-applicative: subcommands (make, typecheck, install, init, dump,
completion), their options, and help text.
-}
module UI
  ( opts
  , CliCommand (..)
  , MakeCommand (..)
  , CompileCommand (..)
  , InitCommand (..)
  , InstallCommand (..)
  , TypecheckCommand (..)
  , TypesCommand (..)
  , StubsCommand (..)
  , DumpCommand (..)
  , ListCommand (..)
  , ListKind (..)
  , UninstallCommand (..)
  , UnregisterCommand (..)
  , NewCommand (..)
  , EvalCommand (..)
  , ConfigCommand (..)
  , ConfigAction (..)
  , LangSupportCommand (..)
  , EnvspecCommand (..)
  , VersionsCommand (..)
  , LibraryCommand (..)
  ) where

import Data.Int (Int64)
import Morloc.Data.Size (parseHumanSize)
import Morloc.Module (GitProtocol (..), OverwriteProtocol (..))
import Morloc.Version (versionStr)
import Options.Applicative
import qualified Options.Applicative.Extra as OAE
import Options.Applicative.Help.Pretty (Doc, pretty, vcat)

opts :: ParserInfo CliCommand
opts =
  info
    (cliParser <**> helper <**> OAE.simpleVersioner versionStr)
    ( fullDesc
        <> progDesc "Call 'morloc make -h', 'morloc install -h', etc for details"
        <> header ("morloc v" <> versionStr)
    )

data CliCommand
  = CmdMake MakeCommand
  | CmdCompile CompileCommand
  | CmdInstall InstallCommand
  | CmdUninstall UninstallCommand
  | CmdUnregister UnregisterCommand
  | CmdList ListCommand
  | CmdTypecheck TypecheckCommand
  | CmdDump DumpCommand
  | CmdInit InitCommand
  | CmdNew NewCommand
  | CmdEval EvalCommand
  | CmdConfig ConfigCommand
  | CmdLangSupport LangSupportCommand
  | CmdEnvspec EnvspecCommand
  | CmdVersions VersionsCommand
  | CmdLibrary LibraryCommand
  | CmdTypes TypesCommand
  | CmdStubs StubsCommand

cliParser :: Parser CliCommand
cliParser =
  hsubparser
    ( makeSubcommand
        <> compileSubcommand
        <> installSubcommand
        <> uninstallSubcommand
        <> unregisterSubcommand
        <> listSubcommand
        <> typecheckSubcommand
        <> dumpSubcommand
        <> initSubcommand
        <> newSubcommand
        <> evalSubcommand
        <> configSubcommand
        <> langSupportSubcommand
        <> envspecSubcommand
        <> versionsSubcommand
        <> librarySubcommand
        <> typesSubcommand
        <> stubsSubcommand
    )

data MakeCommand = MakeCommand
  { makeExpression :: Bool
  , makeConfig :: String
  , makeVerbose :: Int
  , makeVanilla :: Bool
  , makeCliOut :: String
  , makeDaemonOut :: String
  , makeNoCli :: Bool
  , makeBuildDir :: Maybe String
  , makeName :: Maybe String
  , makeInstall :: Bool
  , makeRegister :: Bool
  , makeReplace :: Bool
  , makeForce :: Bool
  , makeInclude :: [String]
  , makeUnsafeSkipNullCheck :: Bool
  , makeUnsafeSkipUtf8Check :: Bool
  , makeUnsafeSkipEnumCheck :: Bool
  , makeInlineSize :: Maybe Int64
  , makeNoShm :: Bool
  , makeTmpdir :: Maybe String
  , makeDebugTrace :: Bool
  , makeLangParams :: [String]
  , makeSsh :: Bool
  , makeWorkspace :: Maybe String
  , makeSlurm :: Bool
  , makeScript :: String
  }

makeCommandParser :: Parser MakeCommand
makeCommandParser =
  MakeCommand
    <$> optExpression
    <*> optConfig
    <*> optVerbose
    <*> optVanilla
    <*> optCliOut
    <*> optDaemonOut
    <*> optNoCli
    <*> optBuildDir
    <*> optName
    <*> optMakeInstall
    <*> optMakeRegister
    <*> optMakeReplace
    <*> optMakeForce
    <*> optMakeInclude
    <*> optUnsafeSkipNullCheck
    <*> optUnsafeSkipUtf8Check
    <*> optUnsafeSkipEnumCheck
    <*> optInlineSize
    <*> optNoShm
    <*> optTmpdir
    <*> optDebugTrace
    <*> optLangParams
    <*> optMakeSsh
    <*> optWorkspace
    <*> optMakeSlurm
    <*> optScript

makeSubcommand :: Mod CommandFields CliCommand
makeSubcommand = command "make" (info (CmdMake <$> makeCommandParser) (progDesc "Build a morloc script"))

data CompileCommand = CompileCommand
  { compileConfig :: String
  , compileVerbose :: Int
  , compileOut :: String
  , compileUnsafeSkipNullCheck :: Bool
  , compileUnsafeSkipUtf8Check :: Bool
  , compileUnsafeSkipEnumCheck :: Bool
  , compileLangParams :: [String]
  , compileWorkspace :: Maybe String
  , compileScript :: String
  }

compileCommandParser :: Parser CompileCommand
compileCommandParser =
  CompileCommand
    <$> optConfig
    <*> optVerbose
    <*> optCompileOut
    <*> optUnsafeSkipNullCheck
    <*> optUnsafeSkipUtf8Check
    <*> optUnsafeSkipEnumCheck
    <*> optLangParams
    <*> optWorkspace
    <* optTarget
    <*> optScript

compileSubcommand :: Mod CommandFields CliCommand
compileSubcommand =
  command "compile" $
    info
      (CmdCompile <$> compileCommandParser)
      (progDesc "Build a pure morloc or Rust program into one static executable that runs without morloc")

optCompileOut :: Parser String
optCompileOut =
  strOption
    ( long "out"
        <> short 'o'
        <> metavar "OUT"
        <> value ""
        <> help "The executable to write (default: program name)"
    )

-- | The platforms 'compile' builds for (ALONE-2). There is one, so the value
-- is checked and not kept.
optTarget :: Parser ()
optTarget =
  option
    (eitherReader check)
    ( long "target"
        <> metavar "PLATFORM"
        <> value ()
        <> help ("The platform the executable runs on: " ++ target ++ ", the default and the only one")
    )
  where
    target = "x86_64-linux"
    check t
      | t == target = Right ()
      | otherwise = Left ("cannot build for '" ++ t ++ "'; the accepted platforms are: " ++ target)

-- | @lang-support@ takes no options; it prints the language-support table as
-- JSON (the versions and packages morloc's shims build/run against).
data LangSupportCommand = LangSupportCommand

langSupportCommandParser :: Parser LangSupportCommand
langSupportCommandParser = pure LangSupportCommand

langSupportSubcommand :: Mod CommandFields CliCommand
langSupportSubcommand =
  command
    "lang-support"
    (info (CmdLangSupport <$> langSupportCommandParser) (progDesc "Print the language-support table (JSON)"))

-- | @versions@ takes no options; it prints, as JSON, the contract versions this
-- compiler emits (ABI, envspec, lang-support), so the environment manager can gate
-- on compatibility before installing a release.
data VersionsCommand = VersionsCommand

versionsCommandParser :: Parser VersionsCommand
versionsCommandParser = pure VersionsCommand

-- | @library add <library> <host:owner>@ records a library's origin (PKG-5);
-- @library list@ prints every recorded origin.
data LibraryCommand
  = LibraryAdd String String
  | LibraryList

librarySubcommand :: Mod CommandFields CliCommand
librarySubcommand =
  command
    "library"
    ( info
        ( CmdLibrary
            <$> hsubparser
              ( command
                  "add"
                  ( info
                      ( LibraryAdd
                          <$> argument str (metavar "LIBRARY" <> help "Library name, e.g. weena")
                          <*> argument str (metavar "ORIGIN" <> help "Where its modules live, e.g. github:weena")
                      )
                      (progDesc "Record where a library's modules come from")
                  )
                  <> command "list" (info (pure LibraryList) (progDesc "List the libraries and their origins"))
              )
        )
        (progDesc "Record and list library origins")
    )

versionsSubcommand :: Mod CommandFields CliCommand
versionsSubcommand =
  command
    "versions"
    (info (CmdVersions <$> versionsCommandParser) (progDesc "Print the contract/ABI versions (JSON)"))

-- | @envspec@ runs only the frontend (parse + typecheck, no codegen) and prints
-- the program's environment requirement spec (the same @envspec.json@ that
-- @make@ emits). This lets a build system resolve a program's declared
-- dependencies BEFORE building it.
data EnvspecCommand = EnvspecCommand
  { envspecConfig :: String
  , envspecVanilla :: Bool
  , envspecScript :: String
  }

makeEnvspecParser :: Parser EnvspecCommand
makeEnvspecParser =
  EnvspecCommand
    <$> optConfig
    <*> optVanilla
    <*> optScript

envspecSubcommand :: Mod CommandFields CliCommand
envspecSubcommand =
  command
    "envspec"
    (info (CmdEnvspec <$> makeEnvspecParser) (progDesc "Emit the environment requirement spec (envspec.json) without building"))

data InitCommand = InitCommand
  { initConfig :: String
  , initQuiet :: Bool
  , initVanilla :: Bool
  , initForce :: OverwriteProtocol
  , initSlurmSupport :: Bool
  , initSanitize :: Bool
  , initCheck :: Bool
  , initCheckLangs :: [String]
  }

initCommandParser :: Parser InitCommand
initCommandParser =
  InitCommand
    <$> optConfig
    <*> optQuiet
    <*> optVanilla
    <*> optForce
    <*> optSlurmSupport
    <*> optSanitize
    <*> switch
      ( long "check"
          <> help "Report, as JSON, whether the installed runtime and language bindings match this compiler; build nothing"
      )
    <*> many (strOption (long "lang" <> metavar "LANG" <> help "With --check, report only this language's binding (py, r or cpp); repeatable"))

initSubcommand :: Mod CommandFields CliCommand
initSubcommand = command "init" (info (CmdInit <$> initCommandParser) (progDesc "Initialize morloc environment"))

data ConfigCommand = ConfigCommand
  { configCmdConfig :: String
  , configCmdVanilla :: Bool
  , configCmdAction :: ConfigAction
  }

-- | An action over the per-machine build config's @lang-params@ table.
data ConfigAction
  = ConfigSet [String] -- ^ LANG:KEY=VALUE entries to set
  | ConfigUnset [String] -- ^ LANG:KEY entries to remove
  | ConfigList -- ^ print the current lang-params

configCommandParser :: Parser ConfigCommand
configCommandParser =
  ConfigCommand
    <$> optConfig
    <*> optVanilla
    <*> configActionParser

configActionParser :: Parser ConfigAction
configActionParser =
  hsubparser
    ( command
        "set"
        ( info
            (ConfigSet <$> some (strArgument (metavar "LANG:KEY=VALUE")))
            (progDesc "Set per-machine build parameter defaults")
        )
        <> command
          "unset"
          ( info
              (ConfigUnset <$> some (strArgument (metavar "LANG:KEY")))
              (progDesc "Remove per-machine build parameter defaults")
          )
        <> command
          "list"
          ( info
              (pure ConfigList)
              (progDesc "List per-machine build parameter defaults")
          )
    )

configSubcommand :: Mod CommandFields CliCommand
configSubcommand = command "config" (info (CmdConfig <$> configCommandParser) (progDesc "Manage the per-machine build configuration"))

data NewCommand = NewCommand
  { newName :: String
  }

newCommandParser :: Parser NewCommand
newCommandParser =
  NewCommand
    <$> strArgument
      ( metavar "NAME"
          <> value ""
          <> help "Package name (defaults to current directory name)"
      )

newSubcommand :: Mod CommandFields CliCommand
newSubcommand = command "new" (info (CmdNew <$> newCommandParser) (progDesc "Create a new morloc package"))

data InstallCommand = InstallCommand
  { installForce :: OverwriteProtocol
  , installBuild :: Bool
  , installNoTypecheck :: Bool
  , installUseSSH :: GitProtocol
  , installConfig :: String
  , installVanilla :: Bool
  , installVerbose :: Int
  , installNoRebuild :: Bool
  , installReplace :: Bool
  , installModuleStrings :: [String]
  }

makeInstallParser :: Parser InstallCommand
makeInstallParser =
  InstallCommand
    <$> optForce
    <*> optInstallBuild
    <*> optNoTypecheck
    <*> optUseSSH
    <*> optConfig
    <*> optVanilla
    <*> optVerbose
    <*> optNoRebuild
    <*> optMakeReplace
    <*> optModuleStrings

installSubcommand :: Mod CommandFields CliCommand
installSubcommand =
  command "install" $
    info
      (CmdInstall <$> makeInstallParser)
      (progDesc "Install one or more morloc modules" <> footerDoc (Just installExamplesDoc))

installExamplesDoc :: Doc
installExamplesDoc = vcat $ map pretty
  [ "Examples:"
  , "  # Remote install"
  , "  morloc install root root-py math   # one or more stdlib modules"
  , "  morloc install weena/calendar      # owner/repo on github"
  , "  morloc install codeberg:weena/foo  # specify the remote"
  , "  morloc install weena/calendar@1.0  # specific release tag"
  , "  morloc install weena/calendar@dev  # specific branch"
  , "  morloc install gitlab:weena/foo@version:1.0"
  , "  morloc install github:weena/foo@hash:0123abc"
  , ""
  , "  # Local install"
  , "  morloc install .                   # install working dir"
  , "  morloc install ./mymod ~/code/foo  # install by path"
  , "  morloc install ./mymod@branch:dev  # specific local branch"
  , "  morloc install ./mymod@v0.2.0      # specific local tag"
  ]

data TypecheckCommand = TypecheckCommand
  { typecheckConfig :: String
  , typecheckVanilla :: Bool
  , typecheckType :: Bool
  , typecheckRaw :: Bool
  , typecheckExpression :: Bool
  , typecheckVerbose :: Int
  , typecheckWorkspace :: Maybe String
  , typecheckScript :: String
  }

makeTypecheckParser :: Parser TypecheckCommand
makeTypecheckParser =
  TypecheckCommand
    <$> optConfig
    <*> optVanilla
    <*> optType
    <*> optRaw
    <*> optExpression
    <*> optVerbose
    <*> optWorkspace
    <*> optScript

typecheckSubcommand :: Mod CommandFields CliCommand
typecheckSubcommand =
  command
    "typecheck"
    (info (CmdTypecheck <$> makeTypecheckParser) (progDesc "Typecheck a morloc program"))

dumpSubcommand :: Mod CommandFields CliCommand
dumpSubcommand =
  command
    "dump"
    ( info
        (CmdDump <$> makeDumpParser)
        ( progDesc "Show a program as the compiler holds it at one stage"
            <> footerDoc (Just (vcat (map pretty dumpFooter)))
        )
    )

dumpFooter :: [String]
dumpFooter =
  [ "Stages, in compiler order (default: placement):"
  , "  parse      the main module as parsed, every application parenthesized"
  , "  types      each term's typed tree: the type of every call, and the"
  , "             languages that implement it"
  , "  placement  each command's calls after inlining, with the language each"
  , "             runs in and every crossing between languages"
  , "  pools      each pool's functions, as the generated code names them"
  , ""
  , "If the compiler stops before the stage asked for, the last stage it"
  , "reached is shown, then the error."
  ]

-- | @types@ writes the generated type definitions of a program (GEN-13).
data TypesCommand = TypesCommand
  { typesConfig :: String
  , typesVanilla :: Bool
  , typesVerbose :: Int
  , typesOut :: String
  , typesLang :: Maybe String
  , typesWorkspace :: Maybe String
  , typesScript :: String
  }

makeTypesParser :: Parser TypesCommand
makeTypesParser =
  TypesCommand
    <$> optConfig
    <*> optVanilla
    <*> optVerbose
    <*> strOption (long "out" <> short 'o' <> metavar "DIR" <> help "The directory to write the generated types under, one subdirectory per language")
    <*> optional (strOption (long "lang" <> metavar "LANG" <> help "Write only this language's types (cpp, rust or py)"))
    <*> optWorkspace
    <*> optScript

typesSubcommand :: Mod CommandFields CliCommand
typesSubcommand =
  command
    "types"
    (info (CmdTypes <$> makeTypesParser) (progDesc "Write a program's generated type definitions for use outside morloc"))

-- | @stubs@ writes the source files a program lacks (SRC-10).
data StubsCommand = StubsCommand
  { stubsConfig :: String
  , stubsVanilla :: Bool
  , stubsVerbose :: Int
  , stubsOut :: Maybe String
  , stubsLang :: Maybe String
  , stubsDryRun :: Bool
  , stubsPrint :: Maybe String
  , stubsWorkspace :: Maybe String
  , stubsScript :: String
  }

makeStubsParser :: Parser StubsCommand
makeStubsParser =
  StubsCommand
    <$> optConfig
    <*> optVanilla
    <*> optVerbose
    <*> optional (strOption (long "out" <> short 'o' <> metavar "DIR" <> help "Write the stubs under DIR, at their paths relative to the program's root"))
    <*> optional (strOption (long "lang" <> metavar "LANG" <> help "Write only this language's stubs (cpp, rust, py or r)"))
    <*> switch (long "dry-run" <> help "List the files that would be written and write nothing")
    <*> optional (strOption (long "print" <> metavar "PATH" <> help "Print the declarations expected of the source file PATH, whether or not it exists, and write nothing"))
    <*> optWorkspace
    <*> optScript

stubsSubcommand :: Mod CommandFields CliCommand
stubsSubcommand =
  command
    "stubs"
    (info (CmdStubs <$> makeStubsParser) (progDesc "Write stub files for the source files a program lacks"))

data DumpCommand = DumpCommand
  { dumpConfig :: String
  , dumpVanilla :: Bool
  , dumpVerbose :: Int
  , dumpExpression :: Bool
  , dumpWorkspace :: Maybe String
  , dumpTermNames :: [String]
  , dumpLangName :: Maybe String
  , dumpShowAst :: Bool
  , dumpPositional :: [String]
  -- ^ an optional stage, then an optional script
  }

makeDumpParser :: Parser DumpCommand
makeDumpParser =
  DumpCommand
    <$> optConfig
    <*> optVanilla
    <*> optVerbose
    <*> optExpression
    <*> optWorkspace
    <*> many (strOption (long "term" <> short 't' <> metavar "NAME" <> help "Show only this term and what it reaches (repeatable)"))
    <*> optional (strOption (long "lang" <> short 'l' <> metavar "LANG" <> help "Show only this language's pool (pools stage)"))
    <*> switch (long "ast" <> help "Name the compiler's constructors and node ids")
    <*> many (argument str (metavar "[STAGE] [SCRIPT]"))

data ListKind = ListModules | ListPrograms
  deriving (Show, Eq)

data ListCommand = ListCommand
  { listNames :: [String]
  , listConfig :: String
  , listVanilla :: Bool
  , listAll :: Bool
  , listReexports :: Bool
  , listDesc :: Bool
  , listJson :: Bool
  , listRegistered :: Bool
  }

makeListParser :: Parser ListCommand
makeListParser =
  ListCommand
    <$> optListNames
    <*> optConfig
    <*> optVanilla
    <*> switch (short 'a' <> long "all" <> help "Write every entry as one tab-separated row: MODULE, KIND, NAME, DECLARATION")
    <*> switch (short 'r' <> long "reexports" <> help "Add the entries a module re-exports from other packages")
    <*> switch (short 'd' <> long "desc" <> help "Add the first line of each entry's docstring")
    <*> switch (long "json" <> help "Write the output as JSON, with everything known of each entry")
    <*> switch (long "registered" <> help "Add the programs registered in this environment to the inventory")

listSubcommand :: Mod CommandFields CliCommand
listSubcommand =
  command "list" (info (CmdList <$> makeListParser) (progDesc "List installed modules and programs, and what each provides" <> footerDoc (Just listFooter)))

listFooter :: Doc
listFooter =
  vcat . map pretty $
    [ "With no argument, one line per installed module and program: NAME, KIND,"
    , "VERSION, LIBRARY, HASH, explicit or auto, and install TIME (- when unknown)."
    , "A module's page is one morloc declaration per line, of what its own package"
    , "declares or implements. With -a, each entry is a row of tab-separated fields:"
    , "MODULE, KIND, NAME, DECLARATION; KIND is one of module, term, class, method,"
    , "instance, fixity, type, constructor, effect, source, native, program, command."
    , ""
    , "Examples:"
    , "  morloc list                               what is installed"
    , "  morloc list root | grep fold              the signature of fold"
    , "  morloc list 'root-*'                      what each root implementation provides"
    , "  morloc list root:fold                     all of fold: docs, code, implementations"
    , "  morloc list :fold                         fold, wherever it is declared"
    , "  morloc list -a | awk -F'\\t' '$2 == \"instance\" && $4 ~ / Int$/'"
    , "                                            every instance for Int"
    , "  morloc list -a | awk -F'\\t' '$2 == \"source\"' | cut -f1,3"
    , "                                            which modules implement what"
    ]

data UninstallCommand = UninstallCommand
  { uninstallNames :: [String]
  , uninstallConfig :: String
  , uninstallVanilla :: Bool
  , uninstallKind :: Maybe ListKind
  , uninstallDryRun :: Bool
  , uninstallAll :: Bool
  , uninstallRecursive :: Bool
  }

makeUninstallParser :: Parser UninstallCommand
makeUninstallParser =
  UninstallCommand
    <$> optUninstallNamesOrNone
    <*> optConfig
    <*> optVanilla
    <*> optUninstallKind
    <*> optDryRun
    <*> optUninstallAll
    <*> switch (long "recursive" <> help "Also uninstall the installed modules that import a named module")

data UnregisterCommand = UnregisterCommand
  { unregisterAll :: Bool
  , unregisterNames :: [String]
  }

unregisterSubcommand :: Mod CommandFields CliCommand
unregisterSubcommand =
  command
    "unregister"
    ( info
        ( CmdUnregister
            <$> ( UnregisterCommand
                    <$> switch (long "all" <> help "Unregister every registered program")
                    <*> many (argument str (metavar "NAME..." <> help "Programs to unregister"))
                )
        )
        (progDesc "Remove registered programs' dependencies from the environment")
    )

uninstallSubcommand :: Mod CommandFields CliCommand
uninstallSubcommand =
  command
    "uninstall"
    (info (CmdUninstall <$> makeUninstallParser) (progDesc "Uninstall a module or program"))

optExpression :: Parser Bool
optExpression =
  switch
    ( long "expression"
        <> short 'e'
        <> help "Read script as string rather than file"
    )

optAllowLocalModules :: Parser Bool
optAllowLocalModules =
  switch
    ( long "allow-local-modules"
        <> help "Permit eval to import local-filesystem modules (development only; insecure for server use -- prefer 'morloc make')"
    )

optEvalSandbox :: Parser Bool
optEvalSandbox =
  switch
    ( long "eval-sandbox"
        <> help "Sandbox eval: forbid directly-written IO intrinsics and restrict imports to --eval-allowed-modules (implied when that flag is given)"
    )

optEvalAllowedModules :: Parser String
optEvalAllowedModules =
  strOption
    ( long "eval-allowed-modules"
        <> metavar "M,..."
        <> value ""
        <> help "Comma-separated modules an eval expression may import at top level (implies --eval-sandbox; an empty allow-list permits none)"
    )

optVanilla :: Parser Bool
optVanilla =
  switch
    ( long "vanilla"
        <> help "Ignore local configuration files"
    )

optForce :: Parser OverwriteProtocol
optForce =
  flag
    DoNotOverwrite
    ForceOverwrite
    ( long "force"
        <> short 'f'
        <> help "Overwrite files if they already exist"
    )

optUseSSH :: Parser GitProtocol
optUseSSH =
  flag
    HttpsProtocol
    SshProtocol
    ( long "ssh"
        <> help "Use SSH protocol for remote git access"
    )

optNoTypecheck :: Parser Bool
optNoTypecheck =
  switch
    ( long "no-typecheck"
        <> help "Skip typechecking during install"
    )

optNoRebuild :: Parser Bool
optNoRebuild =
  switch
    ( long "no-rebuild"
        <> help "With --force, list the installed programs whose sourced files changed instead of rebuilding them"
    )

optInstallBuild :: Parser Bool
optInstallBuild =
  switch
    ( long "build"
        <> short 'b'
        <> help "Build and install executable after module install"
    )

optModuleStrings :: Parser [String]
optModuleStrings =
  some -- one or more
    . strArgument
    $ ( metavar "INSTALL"
          <> help "One or more morloc module install strings"
      )

optRaw :: Parser Bool
optRaw =
  switch
    ( long "raw"
        <> help "Print raw objects"
    )

optSlurmSupport :: Parser Bool
optSlurmSupport =
  switch
    ( long "slurm"
        <> help "Allow use of SLURM for remote jobs"
    )

optSanitize :: Parser Bool
optSanitize =
  switch
    ( long "sanitize"
        <> help "Enable alignment sanitizer for debugging memory layout issues"
    )

optVerbose :: Parser Int
optVerbose = length <$> many (flag' () (short 'v'))

optQuiet :: Parser Bool
optQuiet =
  switch
    ( long "quiet"
        <> short 'q'
        <> help "Print minimal output to STDERR"
    )

optConfig :: Parser String
optConfig =
  strOption
    ( long "config"
        <> metavar "CONFIG"
        <> value ""
        <> help "Use this config rather than the one in morloc home"
    )

optCliOut :: Parser String
optCliOut =
  strOption
    ( long "cli-out"
        <> short 'o'
        <> metavar "OUT"
        <> value ""
        <> showDefault
        <> help "The name of the generated CLI executable (default: program name)"
    )

optDaemonOut :: Parser String
optDaemonOut =
  strOption
    ( long "daemon-out"
        <> metavar "OUT"
        <> value ""
        <> help "Also emit a wrapper that runs the program as a daemon"
    )

optNoCli :: Parser Bool
optNoCli =
  switch
    ( long "no-cli"
        <> help "Suppress the default CLI executable"
    )

optBuildDir :: Parser (Maybe String)
optBuildDir =
  optional
    ( strOption
        ( long "build-dir"
            <> metavar "DIR"
            <> help "Parent directory in which the <name>-build/ folder is created (default: CWD)"
        )
    )

optName :: Parser (Maybe String)
optName =
  optional
    ( strOption
        ( long "name"
            <> metavar "NAME"
            <> help "Program identity for the build directory (required for -e expression builds)"
        )
    )

optMakeInstall :: Parser Bool
optMakeInstall =
  switch
    ( long "install"
        <> help "Install module to PATH"
    )

optMakeSlurm :: Parser Bool
optMakeSlurm =
  switch
    ( long "slurm"
        <> help "Dispatch remote-labeled calls as SLURM jobs in this build, whatever 'morloc init' set"
    )

optWorkspace :: Parser (Maybe String)
optWorkspace =
  optional . strOption $
    long "workspace"
      <> metavar "FILE|off"
      <> help "The workspace file whose members are read from their working trees, or off for none (default: $MORLOC_WORKSPACE, else the nearest morloc-workspace.yaml above the entry file)"

optMakeSsh :: Parser Bool
optMakeSsh =
  switch
    ( long "ssh"
        <> help "Fetch modules a --register or --install build installs over SSH"
    )

optMakeRegister :: Parser Bool
optMakeRegister =
  switch
    ( long "register"
        <> help "Add the program's dependencies to the environment and keep them there"
    )

optMakeReplace :: Parser Bool
optMakeReplace =
  switch
    ( long "replace"
        <> help "Let a registration or install take a name another source holds"
    )

optMakeForce :: Parser Bool
optMakeForce =
  switch
    ( long "force"
        <> short 'f'
        <> help "Overwrite existing install"
    )

optMakeInclude :: Parser [String]
optMakeInclude =
  many
    ( strOption
        ( long "include"
            <> metavar "PATTERN"
            <> help "File pattern to include in install"
        )
    )

optLangParams :: Parser [String]
optLangParams =
  many
    ( strOption
        ( short 'X'
            <> long "lang-param"
            <> metavar "LANG:KEY=VALUE"
            <> help
                ( "Pass a build parameter to a language's builder, e.g. "
                    ++ "-X futhark:backend=cuda, -X cpp:flags=-march=native or "
                    ++ "-X rust:lto=off. Repeatable. The value is taken verbatim; "
                    ++ "morloc does not interpret it -- the language's builder does. "
                    ++ "The reserved key 'flags' accumulates in order as raw compiler "
                    ++ "flags. Overrides the build config and MORLOC_LANG_PARAMS "
                    ++ "(a ;-separated list of the same entries)."
                )
        )
    )

optDebugTrace :: Parser Bool
optDebugTrace =
  switch
    ( long "debug"
        <> help
            ( "Wrap every foreign-call manifold with an exception-path "
                ++ "trace recorder. On any thrown exception, each active "
                ++ "frame's args are content-addressed and dumped to "
                ++ "$MORLOC_DEBUG_DIR (or $_MORLOC_RUN_DIR/debug if --log-dir "
                ++ "is set). Zero cost on the happy path; opt-in only for "
                ++ "diagnostic builds."
            )
    )

optUnsafeSkipUtf8Check :: Parser Bool
optUnsafeSkipUtf8Check =
  switch
    ( long "unsafe-skip-utf8-check"
        <> help
            ( "Disable the check that a Str leaving a C++, R or Python pool "
                ++ "is valid UTF-8. Unsafe: bytes that are not text then "
                ++ "pass through raw output unchanged, and fail later, far "
                ++ "from where they were made, in JSON output or in a "
                ++ "language that decodes text."
            )
    )

optUnsafeSkipEnumCheck :: Parser Bool
optUnsafeSkipEnumCheck =
  switch
    ( long "unsafe-skip-enum-check"
        <> help
            ( "Let a C++ match over an enum take its last clause without "
                ++ "testing it, so a loop over enum values can be vectorized. "
                ++ "Unsafe: an enum value sourced C++ made out of range then "
                ++ "takes the last clause instead of failing with no clause "
                ++ "matched."
            )
    )

optUnsafeSkipNullCheck :: Parser Bool
optUnsafeSkipNullCheck =
  switch
    ( long "unsafe-skip-null-check"
        <> help
            ( "Disable the runtime scan that rejects Str values with "
                ++ "embedded NUL bytes at boundaries into languages that "
                ++ "cannot represent them (e.g. R). Unsafe: a NUL passing "
                ++ "into R may crash inside user code instead of being "
                ++ "diagnosed cleanly at the FFI boundary."
            )
    )

optInlineSize :: Parser (Maybe Int64)
optInlineSize =
  optional $ option (eitherReader parseHumanSize)
    ( long "inline-size"
        <> metavar "BYTES"
        <> help
            ( "Threshold (in bytes) under which data is inlined into "
                ++ "packets instead of routed through shared memory or "
                ++ "files. Accepts k/m/g suffixes (binary, 1024-based). "
                ++ "0 = never inline. Default: 64k."
            )
    )

optNoShm :: Parser Bool
optNoShm =
  switch
    ( long "no-shm"
        <> help
            ( "Disable shared memory. Data above the inline threshold "
                ++ "is written to a temp file and passed by path."
            )
    )

optTmpdir :: Parser (Maybe String)
optTmpdir =
  optional $ strOption
    ( long "tmpdir"
        <> metavar "PATH"
        <> help
            ( "Directory for data files emitted by --no-shm "
                ++ "(named `morloc-pkt-<pid>-<seq>.bin`). When this "
                ++ "flag is set, files are NOT auto-deleted at end of "
                ++ "eval (useful for testing/inspection). Default "
                ++ "(unset): files go to $TMPDIR or /tmp and are "
                ++ "unlinked when the eval that produced them ends."
            )
    )

optScript :: Parser String
optScript = argument str (metavar "<script>" <> value "main.loc")

optType :: Parser Bool
optType =
  switch
    ( long "type"
        <> short 't'
        <> help "Parse a typestring instead of an expression"
    )

optListNames :: Parser [String]
optListNames =
  many
    ( strArgument
        ( metavar "MODULE|MODULE:NAME|:NAME..."
            <> help "A module or program (a quoted glob selects several), or the entry NAME of one; :NAME looks in every module"
        )
    )

optUninstallNamesOrNone :: Parser [String]
optUninstallNamesOrNone =
  many
    . strArgument
    $ ( metavar "NAME"
          <> help "Names of modules or programs to uninstall"
      )

optUninstallAll :: Parser Bool
optUninstallAll =
  switch
    ( long "all"
        <> help "Uninstall all installed modules"
    )

optUninstallKind :: Parser (Maybe ListKind)
optUninstallKind =
  flag' (Just ListModules) (long "module" <> help "Uninstall only the module")
    <|> flag' (Just ListPrograms) (long "program" <> help "Uninstall only the program")
    <|> pure Nothing

optDryRun :: Parser Bool
optDryRun =
  switch
    ( long "dry-run"
        <> help "Show what would be removed without removing"
    )

data EvalCommand = EvalCommand
  { evalConfig :: String
  , evalVanilla :: Bool
  , evalVerbose :: Int
  , evalSave :: String
  , evalExpression :: Bool
  , evalAllowLocalModules :: Bool
  , evalSandbox :: Bool
  , evalAllowedModules :: String
  , evalScript :: String
  , evalArgs :: [String]
  }

evalCommandParser :: Parser EvalCommand
evalCommandParser =
  EvalCommand
    <$> optConfig
    <*> optVanilla
    <*> optVerbose
    <*> optSave
    <*> optExpression
    <*> optAllowLocalModules
    <*> optEvalSandbox
    <*> optEvalAllowedModules
    <*> optScript
    <*> many (strArgument (metavar "ARGS..." <> help "Extra arguments passed to the compiled program"))

evalSubcommand :: Mod CommandFields CliCommand
evalSubcommand =
  command
    "eval"
    (info (CmdEval <$> evalCommandParser) (progDesc "Evaluate a morloc expression"))

optSave :: Parser String
optSave =
  strOption
    ( long "save"
        <> metavar "NAME"
        <> value ""
        <> help "Save as a named command instead of running"
    )
