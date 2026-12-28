{-# LANGUAGE StrictData #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Namespace.State
Description : Compiler state, monad stack, config, errors
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

The compiler monad ('MorlocMonad') and its components:

* 'Config' -- read-only configuration loaded from @~\/.local\/share\/morloc\/config@
* 'MorlocError' -- all compiler error types
* 'MorlocState' -- mutable state threading type info, sources, and metadata
  through the pipeline
* 'Gamma' \/ 'GammaIndex' -- typechecking context (ordered list of assumptions)
* 'Script' -- a generated pool file with its build commands
-}
module Morloc.Namespace.State
  ( -- * Morloc monad
    MorlocMonadGen
  , MorlocMonad
  , MorlocM
  , MorlocReturn
  , MorlocState (..)
  , TypeHome (..)
  , ModuleCommands (..)
  , WrapperSpec (..)
  , WrapperMode (..)
  , WrapperFile (..)
  , SignatureSet (..)
  , TermTypes (..)
  , Specs (..)

    -- * Error handling
  , MorlocError (..)
  , Location (..)

    -- * Configuration
  , Config (..)

    -- * Package metadata
  , PackageMeta (..)
  , WorkingTree (..)
  , TreeReason (..)
  , WorkspaceChoice (..)
  , MorlocDep (..)
  , mdepKey
  , defaultCppVersion
  , DepSpec (..)
  , DepImport (..)
  , RegDep (..)
  , LocalDep (..)
  , DepSource (..)
  , LangDepPolicy (..)
  , depPolicy
  , knownDepLangs
  , renderDepCapabilities
  , depSourceText
  , dsChannel
  , dsSource
  , regOfSource
  , defaultDepSource
  , effectiveDepSource
  , condaForgeChannel
  , checkPackageDeps
  , ExposeSet (..)

    -- * Typechecking
  , Gamma (..)
  , Wanted (..)
  , GammaIndex (..)
  , ConstVal (..)
  , PendingSlice (..)
  , SliceBound (..)
  , NumLitKind (..)
  , PendingCtor (..)

    -- * Data files
  , NexusSource (..)

    -- * Sockets
  , Socket (..)

    -- * System
  , SysCommand (..)
  , RebuildRecipe (..)
  , StubState (..)
  , StubFile (..)
  , OwnCrate (..)
  , PoolToolchain (..)
  , Standalone (..)
  , Libc (..)
  , Script (..)

    -- * Language registry
  , LangRegistry (..)
  , LangRegistryEntry (..)
  ) where

import Control.Monad.Except (ExceptT)
import Control.Monad.Reader (ReaderT)
import Control.Monad.State.Strict (StateT)
import Control.Monad.Writer.CPS (WriterT)
import Data.Aeson (FromJSON (..), (.!=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as AesonTypes
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Char (isAlpha, isAlphaNum)
import Morloc.Namespace.TypeF (TypeF)
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.Data.Doc
import Morloc.LangRegistry (LangRegistry (..), LangRegistryEntry (..))
import qualified Morloc.LangRegistry as LR
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.Type

---- Monad types

{- | The general monad transformer stack: Reader for config, Except for errors,
Writer for log messages, State for mutable compiler state, over IO.
-}
type MorlocMonadGen c e l s a =
  ReaderT c (ExceptT e (WriterT l (StateT s IO))) a

-- | The full result of running a MorlocMonad computation
type MorlocReturn a = ((Either MorlocError a, [Text]), MorlocState)

-- | The concrete compiler monad used throughout the pipeline
type MorlocMonad a = MorlocM a

-- | 'MorlocMonad' as a type constructor.
type MorlocM = ReaderT Config (ExceptT MorlocError (WriterT [Text] (StateT MorlocState IO)))

---- State

-- | The morloc-nexus run mode a generated launcher wrapper selects.
-- (MCP is served from the compiled program directly via `morloc-nexus mcp
-- <manifest>` and needs no dedicated launcher; see `morloc mcp`.)
data WrapperMode = WCli | WDaemon
  deriving (Show, Eq, Ord)

-- | A launcher wrapper to emit: which nexus mode and the executable name.
data WrapperSpec = WrapperSpec
  { wsMode :: WrapperMode
  , wsName :: String
  }
  deriving (Show, Eq, Ord)

-- | A launcher wrapper file ready to write to disk: the absolute target
-- path and the shell-script body.
data WrapperFile = WrapperFile
  { wfPath :: FilePath
  , wfBody :: Text
  }
  deriving (Show, Eq)

-- | Where a type is declared (GEN-4): the declaring package as a path below
-- the generated-type prefix, its library then its name (@["bio",
-- "convert"]@, @["std", "time"]@, @["local", "main"]@), and the name the
-- type is declared under.
data TypeHome = TypeHome
  { typeHomePath :: [Text]
  , typeHomeName :: Text
  }
  deriving (Show, Eq, Ord)

{- | Mutable compiler state threaded through the entire pipeline.
Accumulates type signatures, source bindings, typedefs, and metadata
as modules are parsed, linked, and typechecked.
-}
data MorlocState = MorlocState
  { statePackageMeta :: [PackageMeta]
  , stateVerbosity :: Int
  , stateCounter :: Int
  , stateManifoldCounter :: Int
    -- ^ The next free manifold index. Manifold indices come from the
    -- frontend's expression indices; a manifold that code generation
    -- creates after the counter is reused for variables takes its index
    -- from here, seeded above every index the frontend allotted.
  , stateDepth :: Int
  , stateSignatures :: GMap Int Int SignatureSet
  , stateInstances :: InstanceEnv
  -- ^ One entry per instance, merged across its declarations.
  , stateConcreteTypedefs :: Map Lang Scope
  , stateGeneralTypedefs :: Scope
  , stateNewtypeHeaders :: Map.Map TVar [(TVar, [Int])]
  -- ^ Each newtype's header labels (DIM-9): the parameter and the tuple
  -- fields that reach its integer in the representation.
  , stateTypeHomes :: Map.Map TVar TypeHome
  -- ^ For each declared type, by its program-wide name, the module that
  -- declares it and the name it is declared under (GEN-4).
  , stateModulePackages :: Map.Map MVar Text
  -- ^ The package each module belongs to (PKG-1, GEN-4).
  , stateWorkingSet :: Map.Map Text WorkingTree
  -- ^ The packages this build reads from their working trees, by key
  -- (PKG-19).
  , stateProgramPackage :: Text
  -- ^ The package the program's own modules belong to (PKG-1).
  , stateProgramVersion :: Maybe Text
  -- ^ The version its package.yaml gives the program, if any.
  , stateWorkspace :: Maybe Path
  -- ^ The workspace file whose members this build reads (PKG-20).
  , stateWorkspaceChoice :: Maybe WorkspaceChoice
  -- ^ The workspace a command line chose; without one, $MORLOC_WORKSPACE
  -- chooses, else the nearest file above the entry (PKG-20).
  , stateGeneratedClasses :: Map.Map Text (LR.ClassKind, TVar)
  -- ^ Each generated class (GEN-11), by its qualified name, which is also
  -- its record's concrete name: the class kind and the record.
  , stateGeneratedData :: Map.Map Text TVar
  -- ^ The generated class of each `data` type in a language whose records
  -- may be classes (GEN-12), by qualified name.
  , stateExportTypes :: Map.Map Int TypeU
  -- ^ Each export's inferred general type, by its index, with its Nat
  -- variables: the contract of an export without a signature (DIM-3).
  , stateSources :: GMap Int MVar [Source]
  , stateAnnotations :: Map Int TypeU
  , stateOutfile :: Maybe Path
  , stateExports :: [Int]
  , stateName :: Map Int EVar
  , stateTermDocs :: Map.Map EVar [Text]
  -- ^ Declaration-level docstrings keyed by term name. Takes precedence over
  -- signature docstrings for the command-level description.
  , stateDeclDocs :: Map Int [Text]
  -- ^ The prose of each class, instance and effect docstring, by node.
  , stateMethodLines :: Map Int [(EVar, Int)]
  -- ^ The line of each method signature of a class, by the class's node.
  , stateErrorNotes :: Map Int MDoc
  -- ^ A line prefixed to an error raised at the indexed expression: for a
  -- synthesized expression, the directive it was synthesized from.
  , stateModuleCommands :: Map.Map MVar ModuleCommands
  -- ^ What terminal-action synthesis made in each module, under the names
  -- of that module's definitions. Treeify moves it to the names the root
  -- module exports ('stateReplayPlans', 'stateStreamElems').
  , stateReplayPlans :: Map.Map EVar ReplayPlan
  -- ^ For each terminal action of a program command, keyed by its replay
  -- entry's name ('mangleReplayName'): the kind of entry synthesized to run
  -- it on its command's saved output, or why there is none.
  , stateParseSlots :: Map.Map EVar [Int]
  -- ^ For each program command whose parse entry saves arguments in a run
  -- that saves the command's output: their positions (1-based), in the
  -- order of the entry's trailing (flag, path) slots.
  , stateStreamElems :: Map.Map EVar TypeU
  -- ^ For each streaming command, the batch type it writes to standard
  -- output: @[a]@ for its @Collect a@ result (STRM-7), recorded before the
  -- result is erased to @()@.
  , stateCompanionOf :: Map.Map EVar (EVar, CompanionRole)
  -- ^ Each companion of a program command, by its name: the command and
  -- what it does for it.
  , stateActionSigs :: Map.Map (EVar, Text) (EVar, EType)
  -- ^ Each action of a program command, by the command and its long flag:
  -- the handler and its signature as written.
  , stateManifoldConfig :: Map Int ManifoldConfig
  , stateLogTemplate :: Maybe LogTemplate
  -- ^ Program-wide log message template from the main module's YAML
  -- @log-template@ field. Per-label overrides live in 'ManifoldConfig';
  -- the resolution order is per-label > this field > built-in default.
  , stateBenchTemplate :: Maybe BenchTemplate
  -- ^ Program-wide benchmark summary row from the main module's YAML
  -- @benchmark-template@ field. Program-wide only: the nexus renders every
  -- benchmarked label's aggregate through this one row shape.
  , stateRunLog :: Maybe RunLogTemplate
  -- ^ Run-scope log templates from the main module's YAML @prologue@
  -- and @epilogue@ fields. The nexus renders @prologue@ at run start
  -- and the matching @epilogue.ok@ / @epilogue.fail@ at run end.
  , stateHashIncludePaths :: [Path]
  -- ^ Resolved (glob-expanded, scope-validated) list of files whose
  -- contents are folded into every pool's cache hash. Sourced from the
  -- main YAML's top-level @hash-include@ list. Paths are
  -- lexicographically sorted for deterministic hashing across runs.
  -- Empty (default) when no @hash-include@ is set.
  , stateSourceMap :: Map Int SrcLoc
  , stateSourceText :: Map Path Text
  , stateSourceSites :: Map Path Int
  -- ^ The first `source` statement naming each file
  , stateOwnFiles :: Set.Set Path
  -- ^ The files of the program's own modules (PKG-1)
  , stateBuildConfig :: BuildConfig
  , stateLangParams :: Map Text (Map Text Text)
  -- ^ Resolved per-language build parameters, keyed lang -> key -> value,
  -- from @-X lang:key=value@ overlaid on the build config's @lang-params@.
  -- The morloc UI does not interpret keys/values; each language's builder
  -- reads the entries it understands. See "Morloc.Build.Params".
  , stateModuleName :: Maybe MVar
  , stateInstall :: Bool
  , stateInstallForce :: Bool
  , stateRegister :: Bool
  -- ^ The build adds its dependencies to the managed environment's world
  -- (DEP-17); an install implies it
  , stateReplace :: Bool
  -- ^ A registration or install may take a name another source holds (DEP-19)
  , stateInstallIncludes :: [Text]
  -- ^ @--include@ patterns an install adds to its package's own
  , stateInstallDir :: Maybe Path
  -- ^ The build dir @<root>/<key>-build@ (where manifest.json + pools land),
  -- for both make and install. See 'stateBuildRoot' for the root.
  , stateCompiledAt :: Maybe Text
  -- ^ The value of every @compiled in the program: when compilation started.
  , stateBuildRoot :: Maybe Path
  -- ^ The source/install ROOT: the working directory for make, or
  -- @exe/<key>@ (a mirror of the working directory) for install. Sources
  -- live here and a pool resolves them at @../../..@. For install this is
  -- the atomically-swapped, marker-owned unit; @stateInstallDir@ nests
  -- inside it. @buildDir = root </> (key <> "-build")@.
  , stateEnvLock :: Maybe Int
  -- ^ The descriptor holding the managed environment's lock, held by a
  -- build that installs or registers from before its first change to the
  -- world until its last (DEP-17)
  , stateStagingLock :: Maybe Int
  -- ^ The descriptor holding the staging directory's sibling lock, which
  -- marks the staging directory as in use (see 'sweepStaging')
  , stateStagingDir :: Maybe Path
  -- ^ The staging directory a build assembles in before it is swapped into
  -- @stateInstallDir@ (make) or @stateBuildRoot@ (install). Created on first
  -- use by the build or by a pre-build pass that must land artifacts in the
  -- build tree (guest-language objects); the build swaps it in, and any
  -- failure discards it.
  , stateProgramKey :: Maybe String
  -- ^ Program identity for the build directory (@<key>-build@ / @exe/<key>@).
  -- Set to @--name@ if given, else the source-file basename. @Nothing@ falls
  -- back to the outfile/module name (this is how eval reuses its @--save@ name).
  , stateWrapperSpecs :: Maybe [WrapperSpec]
  , stateStubs :: Maybe StubState
  -- ^ Set by @morloc stubs@ (SRC-10): missing source files are recorded
  -- instead of refused, and each pool adds the stubs it spells
  , stateRebuild :: Maybe RebuildRecipe
    -- ^ How to repeat this build, recorded in an installed program's manifest
    -- so a reinstall that changes its sources can rebuild it
  -- ^ Exact set of launcher wrappers to emit. @Nothing@ = default (a single
  -- CLI wrapper named after the program); @Just []@ = emit none (@--no-cli@
  -- with no other output flags).
  , stateBuildParentDir :: Maybe Path
  -- ^ Parent directory for the @<key>-build@ folder (@--build-dir@).
  -- @Nothing@ = current working directory.
  , stateStandalone :: Maybe Standalone
  -- ^ Build one executable that holds the whole run (SOLO-1), instead of a
  -- build directory and launchers.
  , stateEffects :: Map.Map EffectLabel Bool
  -- ^ Declared effects: label -> isEscapable (True = escapable). The
  -- compiler hardcodes none; all entries come from `effect` /
  -- `escapable effect` declarations.
  , stateLangRegistry :: LangRegistry
  , stateExportGroups :: Map Text ([Text], [Int])
  -- ^ Map from group name to (description lines, member export indices)
  , stateManifoldLang :: Map Int Lang
  -- ^ Map from export manifold ID to its pool language
  , stateWireChecked :: Set.Set (Text, Either Type TypeF)
  -- ^ The types whose wire schemas passed the FMT-13 check, each with the
  -- language whose serializers built its tree ("" for a general type).
  , stateNativeRecEntries :: Map Int Int
  -- ^ A recursive manifold that also has a native entry point, mapped to
  -- that entry's ID. The manifold itself is the pool's serial entry: it
  -- takes and returns packets, which a caller in another pool needs and a
  -- caller in the same pool pays for on every level of the recursion. A
  -- caller in the same pool calls the native entry instead.
  -- | The index of the term a recursion token names ('CallS' target).
  -- Recursive exports keep their command name in 'stateName', so their
  -- back-edges are resolved through this map.
  , stateRecursionTargets :: Map EVar Int
  -- | The term that owns each where-bound term (both by term identity, the
  -- inner key of 'stateSignatures').
  , stateWhereOwner :: Map Int Int
  -- | A use of a constructor name several types share (SUM-2): the index
  -- the use was written at, and the terms it may be. A copy of the use
  -- keeps the written index, where the choice is also recorded.
  , stateCtorChoices :: Map Int (Int, [Int])
  -- | The clauses of each pattern match, by the name its receiver is bound
  -- to ('Morloc.Frontend.PatternCheck')
  , stateMatchSites :: Map Text MatchSite
  -- | The constant each expression is a copy of, by index
  -- ('Restructure.markConstants'): copies of one constant are bound once per
  -- command ('Share').
  , stateConstantOrigin :: Map Int Int
  -- | Answers of 'Infer.canHoldType', by (records must be declared, language,
  -- index, type).
  , stateHoldCache :: Map (Bool, Text, Int, Type) Bool
  -- | The outermost term at which each undetermined type variable occurs,
  -- where POLY-6 reports it.
  , stateUndeterminedSites :: Map TVar Int
  -- | Each tree left out of code generation because its type is not
  -- concrete, by name: its index and type. A call that needs one reports
  -- its undetermined variables (POLY-6).
  , stateSkippedGeneric :: Map EVar (Int, Type)
  -- | The names of the root module's definitions that have no signature
  -- (POLY-9).
  , stateRootUnsigned :: Set.Set EVar
  -- | Each staged closure value (by the index of its flat entry): its first
  -- stage point and the index of its stage entry.
  , stateStageEntries :: Map Int (Int, Int)
  -- | The number of context arguments of each staged closure's flat entry,
  -- once its manifold is built.
  , stateStageContext :: Map Int Int
  -- | Each staged recursive function (by the name its back-edges use): its
  -- first stage point, the name of its stage entry, and the number of values
  -- it captures (passed before its parameters, to both entries).
  , stateRecStages :: Map EVar (Int, EVar, Int)
  -- | The shared specializations: a definition elaborated at one type and
  -- used at several places, as a root of its own that each use calls.
  , stateSpecs :: Specs
  -- | The names the uses of shared specializations call them by.
  , stateSpecNames :: Set.Set EVar
  -- | COST-11: when @Just@ before realization and verbosity is above zero,
  -- the realizer scores each placed tree again and records here every tree
  -- whose built placement costs more than the least it found.
  , stateCostCheck :: Maybe [Text]
  -- | The copies of shared specializations the nexus calls by name, by the
  -- index of their root.
  , stateNamedGasts :: Map Int EVar
  , stateHostFunctionVars :: Set.Set EVar
  -- ^ Binders of a function made by host code (renamed apart by
  -- 'Morloc.CodeGenerator.HostProvenance.planHostFunctions').
  , stateHostFunctionArgs :: Set.Set Int
  -- ^ The argument ids of those parameters ('Morloc.CodeGenerator.Parameterize').
  , stateHostOriginClosures :: Set.Set Int
  -- ^ Manifolds that wrap a function value a HOST created (the adapter at
  -- a sourced call's result). Such a value has no identity of its own, so
  -- the wrapper cannot be reified and the closure cannot cross a pool
  -- boundary; reaching a serialize site is a build error rather than a
  -- runtime one.
  , stateArgTypes :: Map Int (Indexed Type)
  -- ^ The declared type of every manifold argument, by argument index, with
  -- the index of the lambda that binds it (for scope lookups). Recorded when
  -- the argument is minted; a use that forwards the argument as a packet
  -- records no type of its own, and a closure capturing it still has to
  -- know what it holds.
  , stateManifoldEffects :: Map Int (Set.Set EffectLabel)
  , stateDefinitionSite :: Map Int Int
  -- ^ Signature index of a named term -> index of the declaration that
  -- defines it, whose source position a failure's trace reports (DIAG-5).
  , stateDeclOf :: Map Int Int
  -- ^ Index of a definition's body -> index of its declaration.
  , stateRealizedDecl :: Map (Int, Lang) Int
  -- ^ A use of a term and the language it is realized in -> the declaration
  -- of the definition chosen there, which its trace frame names (DIAG-5).
  , stateDebugCallee :: Map Int EVar
  -- ^ Under @--debug@, a manifold that applies a sourced function -> that
  -- function's name, which labels its trace frame. Only the debug trace
  -- lookup reads it.
  , stateNameSource :: Map Int Int
  -- ^ An index minted during code generation and given a term's name ->
  -- the index it took the name from.
  -- ^ Map from export manifold ID to its original return effect labels
  , stateProjectRoot :: Maybe Path
  , stateEntryFile :: Maybe Path
  -- ^ The entry module's file as given, Nothing for an expression
  -- ^ Project root directory (directory of the entry-point file)
  , stateEnvSpecLangs :: [Text]
  -- ^ The languages the built program's pools use (from the emitted
  -- envspec.json). Set during nexus generation; read by the build's
  -- environment-provisioning hook so a program that USES a language triggers
  -- on-demand provisioning even when it declares no package dependencies.
  , stateOwnRustDeps :: Bool
  -- ^ a package read from a working tree declares Rust crates
  , stateRustCacheDir :: Maybe Path
  -- ^ where the program may keep a Rust cache of its own
  , stateEvalMode :: Bool
  -- ^ True when running in eval mode (restricts source/class/instance)
  , stateEnvPrefix :: Maybe FilePath
  -- ^ The prefix of a managed build's environment (PKG-13), Nothing outside one
  , stateGuestObjects :: [FilePath]
  -- ^ Objects a guest build produced, linked into the C++ pool
  , stateGuestLinkFlags :: [Text]
  -- ^ Link arguments those objects need, one argument each
  , stateAllowLocalModules :: Bool
  -- ^ When False, import resolution ignores local/project-relative
  -- modules and resolves only installed (system) modules. False in
  -- eval mode (the API sandbox boundary) unless --allow-local-modules.
  , stateAutoInstall :: Bool
  -- ^ When True, a missing bare/namespaced module dependency is auto-downloaded
  -- during import resolution. Enabled only by a build that changes the
  -- environment (`--register`, `--install`); a plain build, the read-only
  -- commands and eval never install.
  , stateAutoInstallSsh :: Bool
  -- ^ Auto-installs fetch over SSH rather than HTTPS
  , stateSnapshot :: Map.Map Text (Text, Maybe Text)
  -- ^ The environment's snapshot pins (PKG-7), module key to hash and source.
  -- Consulted authoritatively during module resolution: a snapshot pin
  -- overrides package pins. Loaded lazily on the make/install path; empty
  -- otherwise (read-only commands, no env).
  , stateInstalledNow :: Set.Set Text
  -- ^ The keys of the modules this command has installed
  , stateInstallWarned :: Set.Set (Text, Text)
  -- ^ The overridden pins this command has warned of, module key and hash
  , stateEvalSandbox :: Maybe (Set.Set MVar)
  -- ^ Nothing = trusted eval (dev CLI): no extra gates. Just mods =
  -- sandboxed eval (served): only these modules may be imported at the
  -- top level of the eval expression, and IO intrinsics may not be
  -- written directly. Set only at the single arbitrary-source entry
  -- (cmdEval) from an explicit value -- never a defaulted flag a new
  -- eval call site could silently skip.
  , stateUnsafeSkipNullCheck :: Bool
  -- ^ True when @morloc make --unsafe-skip-null-check@ was given. The
  -- emitted manifest's top-level @unsafe_skip_null_check@ flag is set
  -- from this; the runtime then skips the boundary NUL scan.
  , stateUnsafeSkipUtf8Check :: Bool
  -- ^ True when @morloc make --unsafe-skip-utf8-check@ was given; sets the
  -- manifest's @unsafe_skip_utf8_check@ flag.
  , stateUnsafeSkipEnumCheck :: Bool
  -- ^ True when @morloc make --unsafe-skip-enum-check@ was given: a C++
  -- match over an enum takes its last clause untested (CPP-9).
  , stateInlineSize :: Maybe Int64
  -- ^ Inline-vs-route threshold, in bytes, from @morloc make
  -- --inline-size@. @Nothing@ = use the libmorloc default; emitted as
  -- the manifest @inline_size@ field, which the nexus forwards to
  -- libmorloc via env var and FFI setter.
  , stateNoShm :: Bool
  -- ^ True when @morloc make --no-shm@ was given. Disables shared
  -- memory at the runtime; data over the inline threshold is written
  -- to a temp file and passed by path.
  , stateTmpdir :: Maybe Path
  -- ^ Directory for transient data files written by the @--no-shm@
  -- routing path, from @morloc make --tmpdir@. @Nothing@ = use the
  -- libmorloc default (@$TMPDIR@ or @/tmp@); emitted as the manifest
  -- @tmpdir@ field, forwarded by the nexus via @MORLOC_TMPDIR@.
  , stateDebugTrace :: Bool
  -- ^ True when @morloc make --debug@ was given. Causes Express to
  -- wrap every foreign-call manifold body with a 'PolyDebugWrap'
  -- node, which codegen lowers to per-language try/catch that dumps
  -- the manifold's args via @morloc_debug_record_frame@ on
  -- exception. Zero cost on the happy path.
  , stateModuleDoc :: [Text]
  -- ^ Module-level description lines (from docstrings before module declaration)
  , stateModuleEpilogues :: [[Text]]
  -- ^ Epilogue blocks for the top-level help output
  , stateRecordAncestors :: Map.Map (TVar, [TypeU]) TypeF
  -- ^ The records, by name and general arguments, whose fields are being
  -- resolved to a target language: a reference to one of them is tied to
  -- it (CodeGenerator.Infer 'Knot').
  , stateVariantAncestors :: Set.Set (TVar, [TypeU])
  -- ^ `data` type INSTANTIATIONS whose arms are currently being resolved
  -- to a target language: the type's name paired with its applied type
  -- arguments, empty for a type that takes none. A field naming one of
  -- these is left opaque instead of expanded, which is what terminates
  -- recursion THROUGH a container (@data Rose = Rose [Rose]@) as well as
  -- a bare self-reference.
  --
  -- The arguments are part of the key because a name alone does not
  -- identify a type: the inner @Box Int@ of a @Box (Box Int)@ is not the
  -- outer one, and leaving it opaque would say the value contains
  -- itself.
  , stateVariantArgsResolving :: Set.Set (TVar, [TypeU])
  -- ^ `data` type instantiations whose applied arguments are being resolved.
  -- An argument that contains the instantiation itself, as in
  -- @type X = Rose ?X@, meets it here.
  }
  deriving (Show)

-- | What terminal-action synthesis made in one module, keyed by the
-- names of that module's own definitions.
data ModuleCommands = ModuleCommands
  { mcCompanions :: Map.Map EVar [CompanionRole]
  -- ^ each command's synthesized companions
  , mcReplayPlans :: Map.Map (EVar, Text) ReplayPlan
  -- ^ keyed by command and action long flag
  , mcStreamElems :: Map.Map EVar TypeU
  -- ^ keyed by command or companion name: the batch type it streams
  , mcParseSlots :: Map.Map EVar [Int]
  -- ^ keyed by command: the arguments its parse entry saves (see
  -- 'stateParseSlots')
  , mcActionSigs :: Map.Map (EVar, Text) (EVar, EType)
  -- ^ keyed by command and action long flag: the handler and its signature
  -- as written
  }
  deriving (Show)

data SignatureSet
  = Monomorphic TermTypes
  | Polymorphic
      ClassName
      EVar
      EType
  deriving (Show)

-- | The roots of the shared specializations ('stateSpecs').
newtype Specs = Specs [AnnoS (Indexed TypeU) Many Int]

instance Show Specs where
  show (Specs xs) = "<" <> show (length xs) <> " shared specializations>"

data TermTypes = TermTypes
  { termGeneral :: Maybe EType
  , termConcrete :: [(MVar, Indexed Source)]
  , termDecl :: [ExprI]
  }
  deriving (Show, Ord, Eq)

---- Error types

-- | Why a compilation stopped: the program is wrong, the environment failed,
-- or the compiler is wrong (DIAG-1: a 'Fault' is a defect).
data MorlocError
  = Rejected Location MDoc
  | EnvFailed MDoc
  | Fault (Maybe Location) MDoc
  deriving (Show)

-- | Where in the program an error is. 'Unplaced' marks a rejection that does
-- not yet name its source (DIAG-2).
data Location
  = AtNode Int
  | AtSource SrcLoc
  | AtUnification Int Int Int
  | Unplaced
  deriving (Show)

---- Configuration

-- | Read-only configuration loaded from the morloc config file
data Config
  = Config
  { configHome :: !Path
  -- | Root for MUTABLE per-environment STATE (built programs, module db,
  -- installed module code, plane source) -- distinct from the immutable
  -- runtime under 'configHome' (bin/lib/include). Set from $MORLOC_STATE;
  -- defaults to 'configHome' so a plain host install stays single-directory.
  -- The split lets a container mount only the state root without shadowing the
  -- image-baked runtime.
  , configState :: !Path
  -- | The plane's module directory: module @n@ of library @l@ is installed
  -- at @<configLibrary>/l/n@ (PKG-3, PLANE-1).
  , configLibrary :: !Path
  , configTmpDir :: !Path
  , configBuildConfig :: !Path
  , configLangOverrides :: !(Map Text [Text])
  }
  deriving (Show, Ord, Eq)

---- Package metadata

-- | The ecosystem (package database / index) a dependency is drawn from. This
-- names WHERE a package comes from, never the tool that fetches it: 'SrcConda'
-- (the conda package database), 'SrcPypi' (PyPI), 'SrcCran'/'SrcBioconductor'
-- (R registries), 'SrcCrates' (crates.io).
-- A module declaring its sources is self-describing: the meaning of a name does
-- not depend on which channels the builder happens to provide.
data DepSource
  = SrcConda
  | SrcPypi
  | SrcCran
  | SrcBioconductor
  | SrcCrates
  deriving (Show, Eq, Ord)

-- | Which registry a dependency is drawn from, carrying only the fields that are
-- valid for that registry so illegal combinations are unrepresentable. A channel
-- (the package DATABASE within conda, e.g. bioconda) lives ONLY in 'RegConda', so
-- a channel can never accompany a non-conda source. 'RegDefault' is the
-- source-omitted form (a bare version string): it resolves to the per-language
-- default ('defaultDepSource') later, when the language is known.
data RegDep
  = RegConda !(Maybe Text)   -- optional channel; Nothing means conda-forge
  | RegPypi
  | RegCrates
  | RegCran
  | RegBioconductor
  | RegDefault
  deriving (Show, Eq, Ord)

-- | One declared registry dependency: which registry (with its conda channel, if
-- any) and a version constraint. Local (filesystem-path) dependencies are NOT
-- registry deps; they are declared separately (see 'LocalDep',
-- 'packageLocalDeps') so this type stays a tight registry-only sum.
data DepSpec = DepSpec
  { dsReg :: !RegDep
  , dsVersion :: !Text
  }
  deriving (Show, Eq, Ord)

-- | The conda channel of a dependency (conda-only; 'Nothing' for any other
-- registry). Derived from 'dsReg' so channel-without-conda is unrepresentable.
dsChannel :: DepSpec -> Maybe Text
dsChannel ds = case dsReg ds of
  RegConda mch -> mch
  _ -> Nothing

-- | The declared source of a dependency, or 'Nothing' when omitted ('RegDefault',
-- resolved to the language default by 'effectiveDepSource').
dsSource :: DepSpec -> Maybe DepSource
dsSource ds = case dsReg ds of
  RegConda _ -> Just SrcConda
  RegPypi -> Just SrcPypi
  RegCrates -> Just SrcCrates
  RegCran -> Just SrcCran
  RegBioconductor -> Just SrcBioconductor
  RegDefault -> Nothing

-- | One declared local (filesystem-path) dependency. 'ldPath' is relative to the
-- module root (no @..@, no absolute; an in-project symlink is the escape hatch to
-- an external source). 'ldEditable' is an INTENT: editable in interactive
-- contexts (native, dev run), a plain snapshot when serving or frozen.
data LocalDep = LocalDep
  { ldPath :: !Text
  , ldEditable :: !Bool
  }
  deriving (Show, Eq, Ord)

-- | Parse a source name. The vocabulary is the set of package databases morloc
-- understands; anything else is a hard parse error.
parseDepSource :: Text -> Maybe DepSource
parseDepSource "conda" = Just SrcConda
parseDepSource "pypi" = Just SrcPypi
parseDepSource "cran" = Just SrcCran
parseDepSource "bioconductor" = Just SrcBioconductor
parseDepSource "crates" = Just SrcCrates
parseDepSource _ = Nothing

-- | Canonical name for a source (the inverse of 'parseDepSource'): the string
-- written in @package.yaml@ and emitted on the envspec wire.
depSourceText :: DepSource -> Text
depSourceText SrcConda = "conda"
depSourceText SrcPypi = "pypi"
depSourceText SrcCran = "cran"
depSourceText SrcBioconductor = "bioconductor"
depSourceText SrcCrates = "crates"

-- | A language's dependency-source policy: the sources honored today, sources
-- recognized but not yet wired up, and the source assumed when the author omits
-- one ('Nothing' means a source is mandatory). One table drives validation and
-- defaulting so the two cannot drift; by construction 'ldpDefault' is either
-- 'Nothing' or one of 'ldpHonored'.
data LangDepPolicy = LangDepPolicy
  { ldpHonored :: ![DepSource]
  , ldpUnsupported :: ![DepSource]
  , ldpDefault :: !(Maybe DepSource)
  -- | Whether this language supports tracked local (filesystem-path)
  -- dependencies. The single source of truth: both 'checkPackageDeps' (the gate)
  -- and any advertised capability table read this, so they cannot drift.
  , ldpLocalInstall :: !Bool
  }

depPolicy :: Text -> LangDepPolicy
depPolicy "py" = LangDepPolicy [SrcConda, SrcPypi] [] Nothing True
depPolicy "r" = LangDepPolicy [SrcConda] [SrcCran, SrcBioconductor] (Just SrcConda) False
depPolicy "cpp" = LangDepPolicy [SrcConda] [] (Just SrcConda) False
depPolicy "rust" = LangDepPolicy [SrcCrates] [] (Just SrcCrates) True
depPolicy _ = LangDepPolicy [SrcConda] [] (Just SrcConda) False

-- | The source assumed for a language's dependency when none is declared.
defaultDepSource :: Text -> Maybe DepSource
defaultDepSource = ldpDefault . depPolicy

-- | The languages with an explicit dependency policy, in display order. The
-- capability table ('renderDepCapabilities') iterates these.
knownDepLangs :: [Text]
knownDepLangs = ["py", "r", "cpp", "rust"]

-- | Render the per-language dependency-capability table as plain lines, DERIVED
-- entirely from 'depPolicy' (the single source of truth) so an advertised table
-- can never disagree with the actual validation gate. Each row lists the honored
-- registry sources and whether local (filesystem-path) deps are supported.
renderDepCapabilities :: Text
renderDepCapabilities = T.unlines (header : map row knownDepLangs)
  where
    header = "language | registries | local-path"
    row lang =
      let pol = depPolicy lang
          regs = case map depSourceText (ldpHonored pol) of
                   [] -> "-"
                   ss -> T.intercalate ", " ss
          local = if ldpLocalInstall pol then "yes" else "no"
       in lang <> " | " <> regs <> " | " <> local

-- | The source a dependency resolves to: its declared source, else the language
-- default. (A bare @{channel: ...}@ already parses to 'RegConda', so channels no
-- longer need to imply conda here.) 'Nothing' means unresolvable (a Python dep
-- with no source), which 'checkPackageDeps' rejects. This is the single source of
-- truth shared by validation and envspec emission so the two cannot drift.
effectiveDepSource :: Text -> DepSpec -> Maybe DepSource
effectiveDepSource lang ds = dsSource ds <|> defaultDepSource lang

-- | The universal default conda channel and highest strict-priority base. An
-- omitted channel means this; it is stripped from the envspec wire so a
-- channel-less program stays byte-identical to the pre-channel schema.
condaForgeChannel :: Text
condaForgeChannel = "conda-forge"

instance FromJSON DepSource where
  parseJSON = Aeson.withText "source" $ \t ->
    case parseDepSource t of
      Just s -> return s
      Nothing ->
        fail $
          "unknown dependency source (expected one of: conda, pypi, cran, \
          \bioconductor, crates, pkg)"

-- A registry dependency value is either a bare version string (source defaulted)
-- or an object {version, source, channel}. The bare form keeps the common case
-- terse. Illegal combinations are rejected here so they are unrepresentable
-- downstream: a channel may accompany only conda (or an omitted source, which a
-- channel pins to conda).
instance FromJSON DepSpec where
  parseJSON (Aeson.String s) = return (DepSpec RegDefault s)
  parseJSON (Aeson.Object o) = do
    version <- o .:? "version" .!= "*"
    msrc <- o .:? "source"
    mchan <- o .:? "channel"
    reg <- case (msrc, mchan) of
      (Nothing, Nothing) -> return RegDefault
      (Nothing, Just ch) -> return (RegConda (Just ch)) -- a channel pins conda
      (Just SrcConda, mch) -> return (RegConda mch)
      (Just s, Nothing) -> return (regOfSource s)
      (Just s, Just _) ->
        fail $
          "dependency declares channel with source '" <> T.unpack (depSourceText s)
            <> "', but channels apply only to conda dependencies"
    return (DepSpec reg version)
  parseJSON _ =
    fail "dependency must be a version string or an object {version, source, channel}"

-- | The 'RegDep' for a non-conda source (conda is handled separately so its
-- channel is captured). Total over the non-conda 'DepSource' constructors.
regOfSource :: DepSource -> RegDep
regOfSource SrcConda = RegConda Nothing
regOfSource SrcPypi = RegPypi
regOfSource SrcCrates = RegCrates
regOfSource SrcCran = RegCran
regOfSource SrcBioconductor = RegBioconductor

-- A local dependency value is an object {path, editable?}. 'path' is required;
-- 'editable' defaults to False.
instance FromJSON LocalDep where
  parseJSON = Aeson.withObject "local dependency" $ \o ->
    LocalDep <$> o .: "path" <*> o .:? "editable" .!= False

-- | Validate a module's declared dependencies against the per-language source
-- policy. Returns a human-readable error on the first violation. This is the
-- authoritative gate; it is language-aware (each @*-deps@ block knows its
-- language) in a way the source-agnostic 'FromJSON DepSpec' cannot be.
--
--   * Python: @source@ is mandatory and must be @conda@ or @pypi@.
--   * R: defaults to conda (the @r-@ feedstock); @cran@/@bioconductor@ are not
--     yet supported (the R pool installs only through conda).
--   * C++: conda only.
--   * Rust: crates.io only.
--   * @channel@ is conda-only: it may not accompany a non-conda source, and a
--     conda-forge R name must be a bare CRAN name (no @r-@ prefix).
checkPackageDeps :: PackageMeta -> Either Text ()
checkPackageDeps pm =
  mapM_ checkGroup groups
    >> mapM_ checkTool (Map.toList (packageToolDeps pm))
    >> mapM_ checkLocalGroup (Map.toList (packageLocalDeps pm))
  where
    groups =
      [ ("py", packagePyDeps pm)
      , ("r", packageRDeps pm)
      , ("cpp", packageCppDeps pm)
      , ("rust", packageRustDeps pm)
      ]

    checkGroup (lang, m) = mapM_ (checkDep lang) (Map.toList m)

    -- A tool is a conda package, whatever source the language groups allow.
    checkTool (name, ds) = case dsReg ds of
      RegDefault -> Right ()
      RegConda _ -> Right ()
      _ ->
        Left $
          "tool dependency '" <> name <> "' must be a conda package (tool-deps "
            <> "take a version and optionally a conda channel)"

    checkDep lang (name, ds) = do
      _ <- resolveSource lang name ds
      -- A channel-on-non-conda contradiction is now unrepresentable (parsed into
      -- 'RegConda' or rejected in 'FromJSON DepSpec'); only the R feedstock naming
      -- rule remains a semantic check.
      checkRName lang name ds

    -- Validate the dependency's resolved source (see 'effectiveDepSource', the
    -- shared resolution rule). Returns the validated source or an error.
    resolveSource lang name ds =
      let pol = depPolicy lang
       in case effectiveDepSource lang ds of
            Nothing ->
              Left $
                "dependency '" <> name <> "' must declare a source for " <> lang
                  <> " (one of: " <> validList pol <> ")"
            Just s
              | s `elem` ldpHonored pol -> Right s
              | s `elem` ldpUnsupported pol ->
                  Left $
                    depSourceText s <> " dependencies are not yet supported for " <> lang
                      <> " (package '" <> name <> "'); use conda"
              | otherwise ->
                  Left $
                    "dependency '" <> name <> "' declares source " <> depSourceText s
                      <> ", which is not valid for " <> lang
                      <> " (expected: " <> validList pol <> ")"

    checkRName lang name ds
      | lang == "r"
      , channelIsCondaForge (dsChannel ds)
      , T.isPrefixOf "r-" (T.toLower name) =
          Left $
            "dependency '" <> name <> "' names a conda-forge R feedstock; r-deps "
              <> "names are bare CRAN names (drop the 'r-' prefix)"
      | otherwise = Right ()

    channelIsCondaForge = maybe True (== condaForgeChannel)

    validList pol = T.intercalate ", " (map depSourceText (ldpHonored pol))

    -- Local (filesystem-path) deps: the language must support tracked local
    -- installs, and each path must be module-relative (no absolute, no '..'; an
    -- in-project symlink is the escape hatch to an external source).
    checkLocalGroup (lang, m)
      | ldpLocalInstall (depPolicy lang) = mapM_ (checkLocalDep lang) (Map.toList m)
      | otherwise = Left (localUnsupportedMsg lang (Map.keys m))

    checkLocalDep lang (name, ld) = checkLocalPath lang name (ldPath ld)

    checkLocalPath lang name p
      | "/" `T.isPrefixOf` p =
          Left $ localPathErr lang name p "must be relative to the module root (not absolute)"
      | any (== "..") (T.splitOn "/" p) =
          Left $ localPathErr lang name p "must not contain '..' (use an in-project symlink for an external source)"
      | T.null p = Left $ localPathErr lang name p "must not be empty"
      | otherwise = Right ()

    localPathErr lang name p why =
      "local dependency '" <> name <> "' for " <> lang <> " has path '" <> p <> "' that " <> why

    localUnsupportedMsg lang names =
      let pkgs = T.intercalate ", " names
       in case lang of
            "cpp" ->
              "local dependencies are not supported for cpp (packages: " <> pkgs
                <> "); C++ has no package-manager-tracked local deps. Use cxx-flags "
                <> "for ad-hoc (untracked) linkage of a locally built library."
            _ ->
              "local dependencies are not supported for " <> lang
                <> " (packages: " <> pkgs <> "); supported for: py, rust."

-- | The C++ standard assumed when a package does not name one. Both the
-- 'Defaultable' instance (no @package.yaml@ at all) and the 'FromJSON' instance
-- (a @package.yaml@ that omits @cpp-version@) read it, so the two cannot
-- diverge: creating a @package.yaml@ must not change the standard a project
-- builds against.
defaultCppVersion :: Int
defaultCppVersion = 20

-- | A pinned dependency (PKG-6): module @mdepName@ of library @mdepLibrary@
-- at commit @mdepHash@, fetched from @mdepSource@ (@host:owner/name@) when
-- given, else from the library's origin.
data MorlocDep = MorlocDep
  { mdepName :: !Text
  , mdepLibrary :: !Text
  , mdepSource :: !(Maybe Text)
  , mdepHash :: !Text
  }
  deriving (Show, Eq, Ord)

-- | The dependency's module key: @name@ for stdlib, else @library/name@.
mdepKey :: MorlocDep -> Text
mdepKey d
  | mdepLibrary d == "std" = mdepName d
  | otherwise = mdepLibrary d <> "/" <> mdepName d

-- | A package's working tree in one build (PKG-19): its root, and why the
-- build reads it.
data WorkingTree = WorkingTree
  { wtRoot :: !Path
  , wtReason :: !TreeReason
  }
  deriving (Show, Eq)

data TreeReason
  = TreeHoldsEntry
  | TreeMemberOf !Path
  deriving (Show, Eq)

-- | How a build chooses its workspace (PKG-20): the nearest file above the
-- entry, none, or the file given.
data WorkspaceChoice
  = WorkspaceFound
  | WorkspaceOff
  | WorkspaceFile !Path
  deriving (Show, Eq)

data PackageMeta
  = PackageMeta
  { packageName :: !Text
  -- | The library the package belongs to (PKG-1); required to install.
  , packageLibrary :: !(Maybe Text)
  , packageVersion :: !Text
  , packageHomepage :: !Text
  , packageSynopsis :: !Text
  , packageDescription :: !Text
  , packageCategory :: !Text
  , packageLicense :: !Text
  , packageAuthor :: !Text
  , packageMaintainer :: !Text
  , packageGithub :: !Text
  , packageBugReports :: !Text
  -- | The C++ standard the package's pool is built against, as a bare year
  -- (20, 23, ...). Defaults to 'defaultCppVersion' whether or not the package
  -- declares one.
  , packageCppVersion :: !Int
  -- | Extra flags appended to the C++ pool compile line (e.g. -O3,
  -- -march=native, -DXYZ). Propagates transitively through dependencies.
  , packageCxxFlags :: [Text]
  -- | External Rust crates (crate name -> 'DepSpec') a module needs available
  -- to the Rust pool. The DAG-wide union is written into the generated pool
  -- @Cargo.toml@ dependencies. Propagates transitively.
  , packageRustDeps :: Map Text DepSpec
  -- | External Python packages (name -> 'DepSpec') needed by the Python pool.
  -- The DAG-wide union flows into the generated EnvSpec. Propagates
  -- transitively.
  , packagePyDeps :: Map Text DepSpec
  -- | External R packages (name -> 'DepSpec') needed by the R pool.
  , packageRDeps :: Map Text DepSpec
  -- | External C++ libraries (name -> 'DepSpec') needed by the C++ pool.
  , packageCppDeps :: Map Text DepSpec
  -- | Conda packages (name -> 'DepSpec') whose executables the module runs as
  -- programs, whatever its pools' languages. Propagates transitively.
  , packageToolDeps :: Map Text DepSpec
  -- | Local (filesystem-path) dependencies, grouped by language
  -- (lang -> name -> 'LocalDep'). Non-portable until frozen; honored only from
  -- the root/entry module. Supported languages: py, rust (see 'ldpLocalInstall').
  , packageLocalDeps :: Map Text (Map Text LocalDep)
  -- | Optional per-language toolchain version constraints
  -- (lang name -> constraint, e.g. "python" -> ">=3.10"), merged into the
  -- EnvSpec language list.
  , packageLangVersions :: Map Text Text
  , packageInclude :: Maybe [Text]
  -- | Optional constraint on the morloc COMPILER version this module supports,
  -- in the same conda match-spec grammar as language/package versions: e.g.
  -- ">=0.98, <0.99" (an interval), "0.98" (the 0.98.x series), or "*". 'Nothing'
  -- means unconstrained. Checked at install and make.
  , packageMorlocVersion :: !(Maybe Text)
  -- | Pinned morloc module dependencies (PKG-6). Optional; empty = unpinned,
  -- install latest. Closer-to-install-root wins.
  , packageMorlocDependencies :: [MorlocDep]
  -- | Optional path (relative to the module root) to a shell script that
  -- runs once during `morloc install`, after the source is on disk and
  -- after morloc deps are installed. Non-zero exit fails the install.
  , packageSetup :: !(Maybe FilePath)
  -- | Per-language lists of paths (relative to module root, glob patterns
  -- allowed) to copy on install.
  , packageExpose :: !ExposeSet
  -- | The namespaces of the module's dependencies, by language name and
  -- dependency name (GEN-7): a generated file naming a type under one
  -- imports what it lists.
  , packageDepImports :: Map Text (Map Text DepImport)
  -- | The link names of each cpp-deps entry (PKG-12): each becomes
  -- @-l<name>@ on a C++ pool's link line.
  , packageCppLibs :: Map Text [Text]
  -- | The executables of each tool-deps entry (PKG-16), checked at build.
  , packageToolBins :: Map Text [Text]
  -- | Dependencies of the package's test suite, its module @k.test@ and
  -- those below it (PKG-21).
  , packageTestDeps :: Maybe PackageMeta
  }
  deriving (Show, Ord, Eq)

-- | A dependency's namespace root (@Eigen@, @numpy@, @ndarray@), if it has
-- one, and the files it imports: headers in C++ (checked by PKG-14, and
-- imported by a generated file naming a type under the namespace), nothing
-- in Rust, whose crates are dependencies of the crate.
data DepImport = DepImport
  { diNamespace :: !(Maybe Text)
  , diImports :: ![Text]
  }
  deriving (Show, Ord, Eq)

-- | Per-language exposure lists. Each list holds paths or glob patterns
-- relative to the module root.
data ExposeSet
  = ExposeSet
  { exposeCpp :: ![Text]
  , exposePy  :: ![Text]
  , exposeR   :: ![Text]
  }
  deriving (Show, Ord, Eq)

---- Typechecking context

{- | Entries in the typechecking context (an ordered list of assumptions).
The context is manipulated as a stack during bidirectional typechecking.
-}
data GammaIndex
  = VarG TVar
  | AnnG EVar TypeU
  | ExistG
      TVar
      ([TypeU], OpenOrClosed)
      ([(Key, TypeU)], OpenOrClosed)
  | SolvedG TVar TypeU
  | MarkG TVar
  | SrcG Source
  deriving (Ord, Eq, Show)

-- | A class constraint a use owes, at the term it arose at.
data Wanted = Wanted
  { wSite :: Int
  , wPred :: Constraint
  , wIntrinsic :: Bool
  -- ^ owed by a bracket chain's map, which the intrinsic map serves where no
  -- instance does (CLS-16)
  }
  deriving (Show, Eq, Ord)

{- | Typechecking context using IntMap for O(log N) operations.
Entries are keyed by monotonically increasing slot numbers (higher = newer).
Side-indexes provide O(log N) lookup of ExistG entries by TVar.
-}
data Gamma = Gamma
  { gammaCounter :: !Int
  -- | Next available slot number (always increasing)
  , gammaSlot :: !Int
  -- | Ordered context: higher slot = newer entry
  , gammaContext :: IntMap.IntMap GammaIndex
  -- | Index: ExistG TVar -> slot number (for O(log N) access1)
  , gammaExist :: Map TVar Int
  -- | Index: AnnG EVar -> its slots, newest first. A slot is checked
  -- against the context before it is used (see 'lookupE').
  , gammaAnn :: Map EVar [Int]
  -- | Cache of solved existential types
  , gammaSolved :: Map TVar TypeU
  -- | Nat constraints that could not be solved (deferred)
  , gammaDeferred :: [(TypeU, TypeU)]
  -- | The term at which each deferred constraint arose, for its report.
  , gammaDeferredAt :: Map (TypeU, TypeU) Int
  -- | Solutions for kind-tagged variables (KVarU / NatVarU / StrVarU /
  -- RecVarU / ListVarU / SetVarU) from the per-kind constraint solvers.
  -- Keyed on (TVar, Kind) so all five previously-parallel gammaXSubs
  -- maps share a single storage. Str-solver semantics are literals-only
  -- (see plans/tables/04-str-solver-scope.md); Rec-solver decidability
  -- notes in plans/tables/10-rec-solver-decidability.md.
  , gammaKindSubs :: Map (TVar, Kind) TypeU
  -- | Solutions for effect-row tail variables ('EffectVar') from
  -- effect-row unification. A separate namespace for the implicitly
  -- universally-quantified effect variables (values are 'EffectSet'
  -- rather than 'TypeU', so cannot share 'gammaKindSubs').
  , gammaEffSubs :: Map TVar EffectSet
  -- | The conditions on sets of names (Member, Subset, Disjoint) the body's
  -- uses need (TAB-7), each at the term it arose at.
  , gammaConstraints :: [(Int, Constraint)]
  -- | The class constraints the body's uses owe, newest first, each at the
  -- term it arose at.
  , gammaWanteds :: [Wanted]
  -- | For each nested signed definition checked against its signature, each
  -- variable of that check with the variable of the definition's use.
  , gammaNestedUses :: [(TypeU, TypeU)]
  -- | Constraints declared on the *current* function's signature, taken as
  -- assumptions during this function's body typecheck.
  --
  -- @Nothing@ means "no signature has been claimed yet"; the next
  -- @VarS (MonomorphicExpr (Just _) _)@ handled by 'synthE' will lock
  -- in its declared @econs@ as the assumption set. @Just@ (even @Just
  -- []@) means the slot is taken - subsequent inner VarS calls add
  -- only to @gammaConstraints@, never to assumptions. The Maybe
  -- distinguishes "outermost-not-seen-yet" from "outermost-seen-with-
  -- empty-econs", which a plain list cannot.
  , gammaAssumedConstraints :: Maybe [Constraint]
  -- | Pairs assumed while their alias unfoldings are compared; see
  -- 'Morloc.Typecheck.Internal.viaUnfold'.
  , gammaUnfolded :: Set.Set (TypeU, TypeU)
  -- | Known constant values for let-bound variables (for nat label resolution).
  -- Tracks integers, tuples, and records so accessors like .0 can be evaluated.
  , gammaIntVals :: Map EVar ConstVal
  -- | Numeric literals whose type-checking was deferred because they were
  -- checked against an unsolved existential. Each entry is (caret index,
  -- existential TVar, default kind). At end-of-typecheck the queue is
  -- drained: if the existential is now solved to a compatible base type,
  -- accept; otherwise apply the default (@Int@ for @IntDefault@, @Real@
  -- for @RealDefault@). This is the @gammaDeferred@ pattern lifted to
  -- numeric-literal polymorphism in argument positions like
  -- @fold (+) 0 (xs :: Vector n Int8)@.
  , gammaPendingNumLits :: [(Int, TVar, NumLitKind)]
  -- | What a use of a constructor name several types share (SUM-2) leaves
  -- until the type it needs is known, newest first.
  , gammaPendingCtors :: [PendingCtor]
  -- | Reverse index of receiver existentials that carry positional
  -- (tuple) field-slot constraints through a solved structural alias
  -- (a @_pattern_@ getter or @set_slot_@ setter). Populated at the
  -- single 'cacheSolved' choke point. Grow-only and over-approximating:
  -- membership gates the O(|gammaSolved|) scan in
  -- 'accumulatedPositionalSets' so the common ground-solve, which has no
  -- positional constraint, pays only an O(log n) lookup. Mirrors the
  -- cheap own-entry pre-check that 'accumulatedRecords' uses for records.
  , gammaPositionalReceivers :: Set.Set TVar
  -- | 'Just' when checking definitions against their signatures as
  -- contracts: a signature's type variables are then rigid (skolems), and
  -- the set holds those introduced so far. 'Nothing' in ordinary inference.
  , gammaRigid :: Maybe (Set.Set TVar)
  -- | The Nat and Int variables of the signatures being checked as
  -- contracts, at every depth (POLY-7).
  , gammaRigidNats :: Set.Set TVar
  -- | The Str, Rec and List variables of those signatures, which their
  -- bodies may not fix (POLY-1); a size over such rows is rigid.
  , gammaRigidSlots :: Set.Set TVar
  -- | The Nat positions of those signatures, whose non-negativity their
  -- bodies may assume (KIND-4).
  , gammaRigidDomain :: [(Int, TypeU)]
  -- | The value of each parameter and @let@ name in scope, as a label
  -- argument gives it (DIM-10): a literal, the variable a signature's label
  -- names it by (POLY-3), or a variable of its own, a 'VarU' whatever its
  -- kind.
  , gammaLabelVars :: Map.Map EVar TypeU
  -- | The signatures of the definitions being checked, as renamed for their
  -- bodies, which a recursive call instantiates.
  , gammaRecursive :: Map.Map EVar EType
  -- | The references standing at the head of a call or the root of a
  -- definition around this point, by node, each with the values its label
  -- arguments are known to have there.
  , gammaLabelArgs :: Map.Map Int [Maybe TypeU]
  -- | The variables of the name labels of each reference's signature, and of
  -- the definition being checked, by node: each with its argument's position
  -- and whether the signature's type uses it.
  , gammaNameLabels :: Map.Map Int [(Int, Bool, TypeU)]
  -- | The names given to the definition being checked, by position.
  , gammaGivenNames :: [(Int, TypeU)]
  -- | The values known only at run time (DIM-10), of every kind: never
  -- solved by an equation, and every condition over one must hold for each
  -- of its values.
  , gammaObserved :: Set.Set TVar
  -- | While a type is inferred, the observed values that stand for omitted
  -- lengths (DIM-5). Nothing where types are only matched, and an omitted
  -- length matches any.
  , gammaOmitted :: Maybe (Set.Set TVar)
  -- | Slices of a value whose type was not known where they were typed
  -- (DIM-11).
  , gammaSlices :: [PendingSlice]
  -- | The observed values that each run of a suspension chooses again.
  , gammaPerRun :: Set.Set TVar
  -- | The variables of the signatures used here that stand for one value
  -- over every run of a suspension argument, each with its use.
  , gammaPromised :: Map.Map TVar Int
  -- | Each run of a suspension whose result type was not yet known, with
  -- that type.
  , gammaForced :: [(Int, TypeU)]
  -- | The definition whose own lambda comes next: it runs once per call of
  -- the definition, so its type may hold lengths its body observes (DIM-10).
  , gammaDefinitionLambda :: Maybe EVar
  -- | The type variables of the signatures being checked around this point,
  -- by the name the signature wrote to the name the check gave it. An
  -- annotation writing one of these names means that variable; a local
  -- signature's are its own (POLY-4).
  , gammaScoped :: Map TVar TVar
  }

-- | Compile-time constant values tracked during typechecking for nat / str
-- label resolution. Only pure literal expressions are tracked.
data ConstVal
  = ConstInt Integer
  | ConstStr Text
  | ConstTup [ConstVal]
  | ConstList [ConstVal]
  deriving (Show, Eq, Ord)

-- | Distinguishes integer-like literals (no decimal point, default @Int@)
-- from float-like literals (with decimal point, default @Real@). Used by
-- @gammaPendingNumLits@ so that an unresolved existential gets the
-- right default at end-of-typecheck.
-- | A use of a shared constructor name (SUM-2) waiting for its type: a
-- reference, typed as the existential; a pattern's tag test on a subject
-- of the type, with the types the name may denote; or a pattern's read of
-- a field, typed as the last type.
data PendingCtor
  = PendingChoice Int TypeU
  | PendingTag Int [TVar] TypeU Text
  | PendingField Int TypeU Text Int TypeU
  | PendingConvert Int Intrinsic TypeU TypeU
  -- ^ a @widen or @narrow from the first type to the second (INTR-10, INTR-11)
  deriving (Show)

-- | A slice waiting for its receiver's type: the term, the receiver's type,
-- the start, stop and step, and the result's type.
data PendingSlice = PendingSlice Int TypeU (SliceBound, SliceBound, SliceBound) TypeU
  deriving (Show)

-- | A bound of a slice as far as the compiler knows it.
data SliceBound
  = BoundAbsent
  | BoundKnown Integer
  | BoundUnknown
  deriving (Show, Eq)

data NumLitKind
  = IntDefault
  | RealDefault
  deriving (Show, Eq, Ord)

---- Data files and system

data NexusSource = NexusSource
  { nexusSourceUtility :: MDoc
  , nexusSourceMain :: MDoc
  }

data Socket = Socket
  { socketLang :: Lang
  , socketPath :: MDoc
  }
  deriving (Show)

-- | A @morloc@ invocation that repeats a build: run with @rebuildArgs@ in
-- @rebuildCwd@, with @MORLOC_LANG_PARAMS@ set to @rebuildLangParamsEnv@ (unset
-- when 'Nothing').
data RebuildRecipe = RebuildRecipe
  { rebuildCwd :: FilePath
  , rebuildArgs :: [String]
  , rebuildLangParamsEnv :: Maybe String
  }
  deriving (Show, Eq)

-- | What @morloc stubs@ gathers while the program is emitted (SRC-10).
data StubState = StubState
  { stubMissing :: Set.Set Path
  -- ^ source files a build would require that do not exist
  , stubFiles :: Map Path StubFile
  -- ^ the stub written for each missing file, by its path as sourced
  , stubNotes :: [Text]
  -- ^ sources left without a stub, each with the reason
  , stubForce :: Maybe Path
  -- ^ a source file, by its canonical path, stubbed even though it exists
  , stubForceAll :: Bool
  -- ^ stub every source file the build requires below 'stubRoots' or a
  -- working tree, whether or not it exists
  , stubRoots :: [Path]
  -- ^ canonical directories whose source files may be stubbed
  }
  deriving (Show, Eq)

instance Defaultable StubState where
  defaultValue = StubState Set.empty Map.empty [] Nothing False []

-- | A stub file: its language and its declarations, in order.
data StubFile = StubFile
  { stubLang :: Lang
  , stubText :: Text
  }
  deriving (Show, Eq)

data Standalone = Standalone
  { standaloneOut :: Path
  -- ^ the executable's absolute path
  , standaloneLibc :: Libc
  }
  deriving (Show, Eq)

data Libc
  = -- | this system's, linked dynamically
    SystemLibc
  | -- | musl, linked into a static executable
    MuslLibc
  deriving (Show, Eq)

data SysCommand
  = SysRun Code
  | -- | Delete every file matching a path whose last component may hold @*@
    -- wildcards (a language's @remove@ build hook, see SRC-7).
    SysRemoveMatching Path
  | -- | In strict conda mode, refuse to go on if this build would run a
    -- program from outside the environment (see
    -- "Morloc.CodeGenerator.SystemConfig").
    SysRequireToolchain PoolToolchain
  | -- | Refuse to go on without tools that build for musl (ALONE-14).
    SysRequireMusl
  | -- | Build a Rust pool crate under a name no other build has.
    SysOwnCrate OwnCrate
  deriving (Show, Ord, Eq)

-- | The generated crate of a Rust program. Paths are below the build's
-- staging directory unless they are absolute.
data OwnCrate = OwnCrate
  { ownPlaceholder :: Text
  -- ^ the name in the emitted files, the same for every build of a program;
  -- the manifest gets the build's own name in its place
  , ownDir :: Path
  , ownKind :: Path
  -- ^ tells apart the caches of crates that build the runtime in other ways
  , ownMusl :: Bool
  , ownOut :: Path
  -- ^ where the executable goes
  , ownOurs :: [Path]
  -- ^ directories of Morloc's own crates, which are kept current otherwise
  , ownFlags :: [String]
  -- ^ the flags of the manifest's release profile
  , ownLocks :: (Path, Path)
  -- ^ the lock whose pins win, and the environment's, which gets the pins
  -- a shared build adds
  }
  deriving (Show, Ord, Eq)

-- | The builds that run a conda toolchain at @morloc make@ time: a C++ pool, a
-- Rust pool, and a C guest compile (Futhark's emitted C).
data PoolToolchain = CppPoolToolchain | RustPoolToolchain | CGuestToolchain
  deriving (Show, Ord, Eq)

data Script
  = Script
  { scriptBase :: !String
  , scriptLang :: !Lang
  , scriptCode :: !(AnchoredDirTree Code)
  , scriptMake :: ![SysCommand]
  }
  deriving (Show, Ord, Eq)

---- Instances

instance Defaultable MorlocState where
  defaultValue =
    MorlocState
      { statePackageMeta = []
      , stateVerbosity = 0
      , stateCounter = -1
      , stateManifoldCounter = 0
      , stateDepth = 0
      , stateSignatures = GMap Map.empty Map.empty
      , stateInstances = defaultValue
      , stateConcreteTypedefs = Map.empty
      , stateGeneralTypedefs = Map.empty
      , stateNewtypeHeaders = Map.empty
      , stateTypeHomes = Map.empty
      , stateGeneratedClasses = Map.empty
      , stateGeneratedData = Map.empty
      , stateModulePackages = Map.empty
      , stateWorkingSet = Map.empty
      , stateProgramPackage = "local/main"
      , stateProgramVersion = Nothing
      , stateWorkspace = Nothing
      , stateWorkspaceChoice = Nothing
      , stateExportTypes = Map.empty
      , stateSources = GMap Map.empty Map.empty
      , stateAnnotations = Map.empty
      , stateOutfile = Nothing
      , stateExports = []
      , stateName = Map.empty
      , stateTermDocs = Map.empty
      , stateDeclDocs = Map.empty
      , stateMethodLines = Map.empty
      , stateStreamElems = Map.empty
      , stateCompanionOf = Map.empty
      , stateActionSigs = Map.empty
      , stateModuleCommands = Map.empty
      , stateParseSlots = Map.empty
      , stateReplayPlans = Map.empty
      , stateErrorNotes = Map.empty
      , stateManifoldConfig = Map.empty
      , stateLogTemplate = Nothing
      , stateBenchTemplate = Nothing
      , stateRunLog = Nothing
      , stateHashIncludePaths = []
      , stateSourceMap = Map.empty
      , stateSourceText = Map.empty
      , stateSourceSites = Map.empty
      , stateOwnFiles = Set.empty
      , stateBuildConfig = defaultValue
      , stateLangParams = Map.empty
      , stateModuleName = Nothing
      , stateInstall = False
      , stateInstallForce = False
      , stateRegister = False
      , stateReplace = False
      , stateInstallIncludes = []
      , stateInstallDir = Nothing
      , stateCompiledAt = Nothing
      , stateBuildRoot = Nothing
      , stateStagingDir = Nothing
      , stateStagingLock = Nothing
      , stateEnvLock = Nothing
      , stateProgramKey = Nothing
      , stateWrapperSpecs = Nothing
      , stateStubs = Nothing
      , stateRebuild = Nothing
      , stateBuildParentDir = Nothing
      , stateStandalone = Nothing
      , stateEffects = Map.empty
      , stateLangRegistry = LR.emptyRegistry
      , stateExportGroups = Map.empty
      , stateManifoldLang = Map.empty
      , stateWireChecked = Set.empty
      , stateNativeRecEntries = Map.empty
      , stateRecursionTargets = Map.empty
      , stateWhereOwner = Map.empty
      , stateCtorChoices = Map.empty
      , stateMatchSites = Map.empty
      , stateConstantOrigin = Map.empty
      , stateHoldCache = Map.empty
      , stateUndeterminedSites = Map.empty
      , stateSkippedGeneric = Map.empty
      , stateRootUnsigned = Set.empty
      , stateStageEntries = Map.empty
      , stateStageContext = Map.empty
      , stateRecStages = Map.empty
      , stateSpecs = Specs []
      , stateSpecNames = Set.empty
      , stateCostCheck = Nothing
      , stateNamedGasts = Map.empty
      , stateHostFunctionVars = Set.empty
      , stateHostFunctionArgs = Set.empty
      , stateHostOriginClosures = Set.empty
      , stateArgTypes = Map.empty
      , stateManifoldEffects = Map.empty
      , stateDefinitionSite = Map.empty
      , stateDeclOf = Map.empty
      , stateRealizedDecl = Map.empty
      , stateNameSource = Map.empty
      , stateDebugCallee = Map.empty
      , stateProjectRoot = Nothing
      , stateEntryFile = Nothing
      , stateEnvSpecLangs = []
      , stateOwnRustDeps = False
      , stateRustCacheDir = Nothing
      , stateEvalMode = False
      , stateEnvPrefix = Nothing
      , stateGuestObjects = []
      , stateGuestLinkFlags = []
      , stateAllowLocalModules = True
      , stateAutoInstall = False
      , stateAutoInstallSsh = False
      , stateSnapshot = Map.empty
      , stateInstalledNow = Set.empty
      , stateInstallWarned = Set.empty
      , stateEvalSandbox = Nothing
      , stateUnsafeSkipNullCheck = False
      , stateUnsafeSkipUtf8Check = False
      , stateUnsafeSkipEnumCheck = False
      , stateInlineSize = Nothing
      , stateNoShm = False
      , stateTmpdir = Nothing
      , stateDebugTrace = False
      , stateModuleDoc = []
      , stateModuleEpilogues = []
      , stateRecordAncestors = Map.empty
      , stateVariantAncestors = Set.empty
      , stateVariantArgsResolving = Set.empty
      }

instance Defaultable PackageMeta where
  defaultValue =
    PackageMeta
      { packageName = ""
      , packageLibrary = Nothing
      , packageVersion = ""
      , packageHomepage = ""
      , packageSynopsis = ""
      , packageDescription = ""
      , packageCategory = ""
      , packageLicense = ""
      , packageAuthor = ""
      , packageMaintainer = ""
      , packageGithub = ""
      , packageBugReports = ""
      , packageCppVersion = defaultCppVersion
      , packageCxxFlags = []
      , packageRustDeps = Map.empty
      , packagePyDeps = Map.empty
      , packageRDeps = Map.empty
      , packageCppDeps = Map.empty
      , packageToolDeps = Map.empty
      , packageLocalDeps = Map.empty
      , packageLangVersions = Map.empty
      , packageInclude = Nothing
      , packageMorlocVersion = Nothing
      , packageMorlocDependencies = []
      , packageSetup = Nothing
      , packageExpose = defaultValue
      , packageDepImports = Map.empty
      , packageCppLibs = Map.empty
      , packageToolBins = Map.empty
      , packageTestDeps = Nothing
      }

instance Defaultable ExposeSet where
  defaultValue = ExposeSet [] [] []

instance FromJSON Config where
  parseJSON =
    Aeson.withObject "object" $ \o -> do
      forM_ ["source", "state"] $ \k ->
        when (AKM.member (AK.fromText k) o) . fail $
          "config key `" <> T.unpack k <> "` is not read: the module plane and state are under $MORLOC_STATE, else under home"
      LR.onlyKeys "the config file" ["home", "tmpdir", "build-config", "lang_overrides"] o
      home' <- o .:? "home" .!= "~/.local/share/morloc"
      tmpdir' <- o .:? "tmpdir" .!= (home' <> "/tmp")
      buildConfig' <- o .:? "build-config" .!= (home' <> "/.build-config.yaml")
      overrides <- o .:? "lang_overrides" .!= Map.empty
      -- configState defaults to home' here; the post-load resolver in
      -- Morloc.Config applies $MORLOC_STATE and re-derives configLibrary from it.
      return $ Config home' home' (home' <> "/src/morloc/plane") tmpdir' buildConfig' overrides

instance FromJSON PackageMeta where
  parseJSON = Aeson.withObject "object" $ \o -> do
    removedDependencies <- o .:? "dependencies" :: AesonTypes.Parser (Maybe Aeson.Value)
    case removedDependencies of
      Just _ ->
        fail
          "package.yaml key `dependencies` was removed: declare a package under cpp-deps \
          \(its link names under `libs`), a program under tool-deps, and a library the \
          \environment does not provide (a system or setup-built one) in cxx-flags"
      Nothing -> return ()
    when (AKM.member "morloc-dependencies" o) $
      fail "package.yaml key `morloc-dependencies` was renamed `morloc-deps`"
    LR.onlyKeys "package.yaml" packageKeys o
    forM_ [("py-deps", regKeys), ("r-deps", regKeys), ("rust-deps", rustKeys)] $ \(grp, known) -> do
      entries <- o .:? AK.fromText grp .!= (Map.empty :: Map Text Aeson.Value)
      forM_ (Map.toList entries) $ \(name, v) -> case v of
        Aeson.Object d -> LR.onlyKeys ("the " <> T.unpack grp <> " entry " <> T.unpack name) known d
        _ -> return ()
    localEntries <- o .:? "local-deps" .!= (Map.empty :: Map Text (Map Text Aeson.Value))
    forM_ (concatMap Map.toList (Map.elems localEntries)) $ \(name, v) -> case v of
      Aeson.Object d -> LR.onlyKeys ("the local-deps entry " <> T.unpack name) ["path", "editable"] d
      _ -> return ()
    cppEntries <- o .:? "cpp-deps" .!= Map.empty
    toolEntries <- o .:? "tool-deps" .!= Map.empty
    cppLibs <- Map.traverseWithKey (entryList "cpp-deps" cppKeys "libs" validLib) cppEntries
    toolBins <- Map.traverseWithKey (entryList "tool-deps" toolKeys "bin" validBin) toolEntries
    PackageMeta
      <$> o .:? "name" .!= ""
      <*> o .:? "library"
      <*> o .:? "version" .!= ""
      <*> o .:? "homepage" .!= ""
      <*> o .:? "synopsis" .!= ""
      <*> o .:? "description" .!= ""
      <*> o .:? "category" .!= ""
      <*> o .:? "license" .!= ""
      <*> o .:? "author" .!= ""
      <*> o .:? "maintainer" .!= ""
      <*> o .:? "github" .!= ""
      <*> o .:? "bug-reports" .!= ""
      <*> o .:? "cpp-version" .!= defaultCppVersion
      <*> o .:? "cxx-flags" .!= []
      <*> o .:? "rust-deps" .!= Map.empty
      <*> o .:? "py-deps" .!= Map.empty
      <*> o .:? "r-deps" .!= Map.empty
      <*> o .:? "cpp-deps" .!= Map.empty
      <*> o .:? "tool-deps" .!= Map.empty
      <*> o .:? "local-deps" .!= Map.empty
      <*> o .:? "lang-versions" .!= Map.empty
      <*> o .:? "include"
      <*> o .:? "morloc-version"
      <*> parseMorlocDeps o
      <*> o .:? "setup"
      <*> o .:? "expose" .!= defaultValue
      <*> parseDepImports o
      <*> pure (Map.filter (not . null) cppLibs)
      <*> pure (Map.filter (not . null) toolBins)
      <*> (o .:? "test-deps" >>= traverse testDeps)
    where
      packageKeys =
        [ "name", "library", "version", "homepage", "synopsis", "description", "category", "license"
        , "author", "maintainer", "github", "bug-reports", "cpp-version", "cxx-flags", "rust-deps"
        , "py-deps", "r-deps", "cpp-deps", "tool-deps", "local-deps", "lang-versions", "include"
        , "morloc-version", "morloc-deps", "setup", "expose", "test-deps"
        ]
      testDeps v = case v of
        Aeson.Object d -> do
          LR.onlyKeys "test-deps" ["morloc-deps", "py-deps", "r-deps", "cpp-deps", "rust-deps", "tool-deps"] d
          Aeson.parseJSON v
        _ -> fail "test-deps is a mapping of dependency groups"
      regKeys = ["version", "source", "channel"]
      rustKeys = ["version", "source", "channel", "namespace"]
      cppKeys = ["version", "source", "channel", "namespace", "import", "libs"]
      toolKeys = ["version", "source", "channel", "bin"]
      -- The list under `listKey` of one entry (PKG-12, PKG-16), refusing a key
      -- the group does not know and a value `valid` rejects.
      entryList :: String -> [Text] -> Aeson.Key -> (Text -> Bool) -> Text -> Aeson.Value -> AesonTypes.Parser [Text]
      entryList grp known listKey valid name v = case v of
        Aeson.Object d -> do
          case [k | k <- map AK.toText (AKM.keys d), k `notElem` known] of
            [] -> return ()
            ks ->
              fail ("the " <> grp <> " entry " <> T.unpack name <> " has unknown key " <> T.unpack (T.intercalate ", " ks) <> "; known keys: " <> T.unpack (T.intercalate ", " known))
          xs <- d .:? listKey .!= []
          case filter (not . valid) xs of
            [] -> return xs
            bad : _ ->
              fail ("the " <> grp <> " entry " <> T.unpack name <> " lists " <> show bad <> " under " <> T.unpack (AK.toText listKey) <> ", which is not a bare name")
        _ -> return []
      validLib l =
        not (T.null l)
          && not ("-" `T.isPrefixOf` l)
          && not ("lib" `T.isPrefixOf` l)
          && not (any (`T.isSuffixOf` l) [".so", ".a", ".dylib"])
          && not (".so." `T.isInfixOf` l)
          && T.all (\c -> c > ' ' && c < '\DEL') l
      validBin b = not (T.null b) && T.all (\c -> c > ' ' && c < '\DEL' && c /= '/') b
      validHeader h = not (T.null h) && T.all (\c -> c > ' ' && c < '\DEL' && c `notElem` ("<>\"" :: String)) h
      -- A dependency's `namespace` and `import` (GEN-7, PKG-14). A C++
      -- dependency's namespace needs at least one header, and its headers may
      -- stand alone; a Rust crate's namespace defaults to its name with `-` as
      -- `_`, and it imports nothing (the crate is a dependency of the crate).
      parseDepImports o' =
        Map.fromList
          <$> mapM
            (\(lang, key) -> (,) lang . Map.mapMaybe id <$> (traverse (uncurry (depImport lang)) . Map.mapWithKey (,) =<< (o' .:? key .!= Map.empty)))
            [("cpp", "cpp-deps"), ("rust", "rust-deps")]
      depImport :: Text -> Text -> Aeson.Value -> AesonTypes.Parser (Maybe DepImport)
      depImport lang name v = do
        (ns, imp) <- case v of
          Aeson.Object d -> (,) <$> d .:? "namespace" <*> (d .:? "import" >>= traverse importList)
          _ -> return (Nothing, Nothing)
        let checked n is
              | not (isRoot n) =
                  fail ("the " <> T.unpack lang <> "-deps entry " <> T.unpack name <> " has namespace " <> show n <> ", which is not one identifier")
              | Set.member n reservedRoots =
                  fail ("the " <> T.unpack lang <> "-deps entry " <> T.unpack name <> " claims the namespace " <> T.unpack n <> ", which the language or morloc owns")
              | otherwise = return (Just (DepImport (Just n) is))
            headers is = case filter (not . validHeader) is of
              [] -> return is
              bad : _ -> fail ("the cpp-deps entry " <> T.unpack name <> " imports " <> show bad <> ", which is not a header path")
        case lang of
          "cpp" -> case (ns, imp) of
            (Just n, Just is@(_ : _)) -> headers is >>= checked n
            (Nothing, Just is@(_ : _)) -> Just . DepImport Nothing <$> headers is
            (Nothing, Nothing) -> return Nothing
            (Nothing, Just []) -> fail ("the cpp-deps entry " <> T.unpack name <> " has an empty import list")
            (Just _, _) -> fail ("the cpp-deps entry " <> T.unpack name <> " has a namespace but no import header")
          _ -> checked (fromMaybe (T.replace "-" "_" name) ns) []
      isRoot n = case T.uncons n of
        Just (c, _) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x == '_') n
        Nothing -> False
      reservedRoots = Set.fromList ["std", "core", "alloc", "crate", "self", "super", "mlc", "rustmorloc"]
      importList (Aeson.String i) = return [i]
      importList x = Aeson.parseJSON x
      parseMorlocDep = Aeson.withObject "morloc-dependency" $ \od -> do
        LR.onlyKeys "a morloc-deps entry" ["name", "library", "source", "git-hash"] od
        name <- od Aeson..: "name"
        library <- od Aeson..:? "library"
        source <- od Aeson..:? "source"
        hash <- od Aeson..: "git-hash" >>= parseGitHash
        case (library, source) of
          (Nothing, Just _) ->
            fail $ "morloc-deps entry '" <> T.unpack name <> "' gives a source but no library"
          (Just "local", _) ->
            fail $
              "morloc-deps entry '" <> T.unpack name
                <> "' names the library local, which nothing can fetch; import local/"
                <> T.unpack name <> " needs no entry"
          _ -> return (MorlocDep name (fromMaybe "std" library) source hash)
      -- A git-hash must be a quoted string. An unquoted, all-numeric hash is
      -- read by YAML as a number; coercing it back to text would silently drop
      -- leading zeros, so we reject it with an actionable message instead.
      parseGitHash (Aeson.String t) = pure t
      parseGitHash _ =
        fail
          "git-hash must be a quoted string, e.g. git-hash: \"00a1b2...\" \
          \(an unquoted all-numeric hash is read as a number and would lose \
          \any leading zeros)"
      parseMorlocDeps obj = do
        deps <- obj .:? "morloc-deps" .!= []
        mapM parseMorlocDep deps

instance FromJSON ExposeSet where
  parseJSON = Aeson.withObject "expose" $ \o -> do
    LR.onlyKeys "expose" ["cpp", "py", "r"] o
    ExposeSet
      <$> o .:? "cpp" .!= []
      <*> o .:? "py"  .!= []
      <*> o .:? "r"   .!= []

----- Pretty instances -------------------------------------------------------

instance Pretty TermTypes where
  pretty (TermTypes (Just t) cs es) = "TermTypes" <+> (align . vsep $ (parens (pretty t) : map pretty cs <> map pretty es))
  pretty (TermTypes Nothing cs es) = "TermTypes" <+> "?" <> (align . vsep $ (map pretty cs <> map pretty es))

instance Pretty SignatureSet where
  pretty (Monomorphic t) = pretty t
  pretty (Polymorphic cls v t) = "class" <+> pretty cls <+> pretty v <+> "::" <+> parens (pretty t)

instance Pretty GammaIndex where
  pretty (VarG tv) = "VarG:" <+> pretty tv
  pretty (ExistG tv ([], _) ([], _)) = angles (pretty tv)
  pretty (ExistG tv (ts, _) (rs, _)) =
    "ExistG:"
      <+> pretty tv
      <+> list (map (parens . pretty) ts)
      <+> list (map ((\(x, y) -> tupled [x, y]) . bimap pretty pretty) rs)
  pretty (SolvedG tv t) = "SolvedG:" <+> pretty tv <+> "=" <+> pretty t
  pretty (MarkG tv) = "MarkG:" <+> pretty tv
  pretty (SrcG Source {srcName = ev1, srcLang = lang}) = "SrcG:" <+> pretty ev1 <+> viaShow lang
  pretty (AnnG v t) = pretty v <+> "::" <+> pretty t
