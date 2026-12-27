{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Rust
Description : Translate 'SerialManifold' trees into Rust pool source code
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

The Rust CAbi pool member: a full member with its own native marshaller
(@rustmorloc@) and dispatch, mirroring the C++ member but far simpler for v1.
Lowers each 'SerialManifold' through the shared 'LowerConfig'/'Imperative' IR,
then prints via 'RustPrinter'. Concrete Rust type names live in the morloc
stdlib as @type Rust => X = "..."@ declarations and reach the translator
pre-resolved in each 'TypeF' CVar slot, so 'rustTypeOf' mostly renders them
directly (mirroring 'cppTypeOf').

Scope: scalars, Str, Vector, tuples, @?T@, records (including recursive),
cross-pool foreign calls, closures/partial application (in-pool capture,
records of functions, and cross-pool defunctionalization -- reify and reflect).
Pattern evaluation is partial (struct getters and bracket index/slice). Remote
calls, manifold caching, the file/stream IO intrinsics, and records with
custom-packer fields crossing a boundary are not yet implemented.
-}
module Morloc.CodeGenerator.Pools.CAbi.Members.Rust
  ( translate
  , rustBindCaps
  , rustArgOwn
  , rustLang
  , RustProfile (..)
  , resolveRustProfile
  , rustStandaloneLib
  , CrateKind (..)
  , makeCargoDocs
  , makeTheMaker
  , rustCrateLocks
  ) where

import qualified Morloc.Env as Env
import Morloc.Data.Zip (zipWith3Same, indexed, indexedFrom, mapIndexed, mapIndexedM, zip3Same, zip4Same, zipExact, zipPrefix, zipSame, zipWithSame)
import Data.Foldable (toList)
import Control.Monad.Identity (Identity, runIdentity)
import Control.Monad.Reader (ReaderT, asks, local, runReaderT)
import qualified Control.Monad.State.Strict as CMS
import Data.Function (on)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import qualified System.Info as SI
import Data.Char (isAlpha, isAlphaNum, isDigit, isUpper)
import Morloc.CodeGenerator.Grammars.Common hiding (manNamer)
import Morloc.CodeGenerator.LogTemplate (RenderedTemplate (..), collectRenderedTemplates)
import Morloc.CodeGenerator.Grammars.Macro (expandMacro)
import Morloc.CodeGenerator.Grammars.Translator.Imperative
  (
  Low (..)
  , argBaseRead
  , nativeArgTypeF
  , usesIndex
  , expandDeserialize
  , IExpr (..)
  , LowArg (..)
  , LowN
  , LowS
  , loopBodyDocs
  , LoopResult (..)
  , LoopLocal (..)
  , infixOperator
  , plainSourcedCall
  , ArgSite (..)
  , IOwnership (..)
  , LowerConfig (..)
  , FoldFn (..)
  , buildProgramM
  , BorrowPart (..)
  , BorrowTest (..)
  , FieldRead (..)
  , isLastRead
  , projectionRead
  , borrowPartOf
  , IExpr (IStrLit)
  , papplySteps
  , defaultDeserialize
  , defaultFoldRules
  , defaultSerialize
  , toIType
  , WireUse (..)
  , nativeToWire
  , wireToNative
  )
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.RNode (RNode (..), rnodeChildren, rnodeLet)
import Morloc.CodeGenerator.Projection (Place (..), PStep (..), RootKind (..), placeOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Morloc.CodeGenerator.Stubs as Stubs
import Morloc.CodeGenerator.Infer (declaredDataNames)
import Morloc.CodeGenerator.Ownership
import Morloc.CodeGenerator.Forms (ArgOwnRules (..), FormCaps (..), callArgOwn, callForm, formResult, modesOf, resultModeOf)
import Morloc.CodeGenerator.LetBind (Enclosing (..), slotModes, boundMode)
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Sinks (Sink (..), SinkCaps, callSink, planSinkCaps)
import Morloc.CodeGenerator.ReadOwn (Holdings, captureTakes, holdingOf, localHoldings, transferOrFail)
import Morloc.CodeGenerator.SegmentShape (poolSegments, segmentBody)
import Morloc.CodeGenerator.CallOrder (orderSegments)
import Morloc.CodeGenerator.Prepare (BindStage (..), MemberCaps (..), SegmentLower (..), bindSegment, lowerSegment)
import Morloc.CodeGenerator.TakeGroups (TakeModel (..))
import Morloc.Build.CargoLock (mergeCargoLocks)
import qualified Morloc.Build.Params as BP
import qualified Morloc.Data.PoolHash as PH
import qualified Morloc.CodeGenerator.Pools.CAbi.Members.RustPrinter as RP
import Morloc.CodeGenerator.Serial (closeClosures, closedSubtrees, typeKey, containsFunF, generatedObject, isSerializable, wireSchemaOf, serialAstToNativeType, serialAstToType, serialSubtrees, shallowType, unpackedAsTypeF, wireSerialAstToType)
import Morloc.CodeGenerator.EffectBoundary (declaredFun, expandT)
import Morloc.Data.Doc
import qualified Morloc.BaseTypes as BT
import qualified Morloc.Data.Map as Map
import qualified Morloc.Data.Text as MT
import qualified Morloc.Language as ML
import qualified Morloc.Monad as MM
import qualified Morloc.System as MS
import qualified Morloc.CodeGenerator.Platform as P
import qualified Morloc.CodeGenerator.SystemConfig as SC
import Morloc.RustBinding (rustBindingDir)
import qualified Morloc.Version as MV
import Morloc.Quasi
import System.Directory (findExecutable)
import System.FilePath (takeDirectory)
import Morloc.CodeGenerator.GenDefs (DataDef (..), Disagreement (..), Extras (..), GenDef (..), extraDefs, noExtras, typeNamesIn, carriedTemplateArgs, armDataParams, dataDefs, dataNamesIn, nativeDataParams, RecordUse, disagreements, fieldDiffersText, inPoolSerialASTs, placeTypes, genDefs, nativeParam, nativeParams, paramOf, placeholders, recordUses, depNamespaces, nameRoot)

-- | Duplicated here (as in Cpp.hs) to match binders/rust/lang.yaml. The
-- second field is the source extension and must match lang.yaml's @extension@
-- so pool naming (@pool.rs@) and the registry's Lang agree.
rustLang :: ML.Lang
rustLang = ML.Lang "rust" "rs"

-- | A sourced function: its file as the program names it, and its name.
type SrcKey = (Maybe Path, SrcName)

srcKey :: Source -> SrcKey
srcKey src = (srcPath src, srcName src)

-- | What the pool knows of its sourced functions, each by its own file.
data SrcFacts = SrcFacts
  { sfModules :: Map.Map Path Int
  -- ^ The number of the module each sourced file is (SRC-13).
  , sfTypeVars :: Map.Map SrcKey [(Bool, Bool)]
  -- ^ Per sourced function, per parameter position: @(isBareTypeVar,
  -- isFunctionParam)@ from the declared morloc signature. @isBareTypeVar@: the
  -- parameter is a BARE type variable, so it is passed by reference (@&A@) even
  -- at a Copy instantiation (the sourced Rust fn is generic over @&A@).
  -- @isFunctionParam@: the parameter is itself function-typed (@F: Fn@), so a
  -- function-valued argument is handed over through @IntoCallbackN@ rather
  -- than borrowed.
  , sfLists :: Map.Map SrcKey [Bool]
  -- ^ Per sourced function, per parameter position: the declared morloc type
  -- is a list, so the argument is passed as a slice (RUST-5).
  , sfNums :: Map.Map SrcKey ([Bool], Bool)
  -- ^ RUST-6: which parameters of a sourced function, and whether its result,
  -- are declared as a U64 or an I64, or as a list of them (a result also as
  -- an optional one)
  , sfMakers :: Set.Set SrcKey
  -- ^ The sourced functions whose declared result, after its effect, is a
  -- function rather than a type variable: the host makes it ('impl Fn').
  , sfHelpers :: Map.Map Text Source
  -- ^ The functions of root-rust an index and a slice pattern call.
  }

-- | A function of root-rust that patterns call, by its path.
rustHelper :: SrcFacts -> Text -> MDoc
rustHelper facts name = pretty (maybe name (rustSrcRef facts) (Map.lookup name (sfHelpers facts)))

-- | The module a sourced file is in the pool crate.
rustSrcModule :: Int -> Text
rustSrcModule i = "__morloc_src_" <> MT.show' i

-- | A sourced function by its path from the crate root. One with no file is
-- written as the program names it.
rustSrcRef :: SrcFacts -> Source -> Text
rustSrcRef facts src = case srcPath src of
  Nothing -> unSrcName (srcName src)
  Just p -> maybe "__morloc_src_missing" rustSrcModule (Map.lookup p (sfModules facts)) <> "::" <> unSrcName (srcName src)

data RustState = RustState
  { rsCounter :: Int
  , rsSchemas :: Map.Map Text (Int, Text)
  , rsSchemaFaults :: [MorlocError]
  , rsOwnViolations :: [Text]
  , rsUndecided :: [Text]
  , rsShapeFaults :: [Text]
  , rsLocalSet :: Set.Set Int
  , rsRemoteSet :: Set.Set Int
  , rsDebugInfo :: Int -> Maybe (Text, Text)
  -- ^ A manifold's frame label @(name, srcloc)@, from which the trace
  -- line it pushes for error tracebacks is built: every manifold under @--debug@
  -- ('makeManifoldDebugInfoLookup'), otherwise only a call of a named
  -- function, labeled with its definition ('makeTraceLabelLookup', DIAG-5).
  , rsLeaves :: Set.Set Int
  -- ^ The leaves ('leafManifolds') outside @--debug@, STATE-5 and STATE-6.
  , rsLogTemplates :: Map.Map Int RenderedTemplate
  -- ^ Rendered @log:@ / @benchmark:@ templates per labeled manifold midx.
  -- Drives the '::rustmorloc::LogGuard' wrap in 'rustMakeFunction'.
  , rsCScope :: Scope
  -- ^ The merged Rust concrete typedef scope; resolves a recursive back-ref
  -- (@RecF@) to its concrete struct name (as C++'s translatorCScope does).
  , rsThinClosures :: Set.Set Text
  -- ^ Closure manifolds emitted as a plain closure: see 'thinClosures'.
  , rsSrcFacts :: SrcFacts
  -- ^ What the pool knows of its sourced functions.
  , rsReifyInfo :: Map.Map Int (Int, [(Int, SerialAST)], [(Int, SerialAST)])
  -- ^ Per crossing-closure body-manifold name: @(mid, capturedSchemaIds)@.
  -- Only closures that reach a serialize boundary appear here (the rest are
  -- built unregistered, with no reify cost). Drives 'rustClosureWrapper' to
  -- build the closure's @(home pool, mid, captured)@ origin lazily. The second
  -- list holds the bound arguments' schema ids, which a partial application
  -- of the closure appends to its origin.
  , rsStageTable :: Map.Map Int StageEntry
  , rsPapplyHeads :: Set.Set Text
  -- ^ The stored types of the function values this pool partially applies.
  , rsPool :: PoolPlan
  , rsNoMoves :: Bool
  -- ^ MORLOC_TEST_MOVES=off: no last reads are marked
  , rsErrors :: [Text]
  , rsTypeHomes :: Map.Map TVar TypeHome
  -- ^ The declaring module and name of every declared type (GEN-4).
  , rsPrivateData :: Map.Map TVar Text
  -- ^ The path of each generated `data` type the pool keeps to itself (GEN-10).
  , rsPublic :: Map.Map TVar Text
  -- ^ The generated types this pool declares in their package's file, each
  -- with its path from the crate root (GEN-6).
  , rsPublicDecls :: [(TVar, MDoc)]
  -- ^ The declarations of those types, to be written to their files.
  , rsHandles :: Set.Set TVar
  -- ^ The generated records that refer to themselves, each a handle to its
  -- shared fields (GEN-1).
  , rsNeedsNode :: Bool
  -- ^ Whether a generated `data` type of the pool has an arm, so the crate
  -- declares its node type (GEN-1).
  , rsUserArms :: Map.Map Text [(Text, [RP.UserField])]
  , rsUserRecords :: Map.Map Text [(Key, TypeF)]
  -- ^ the fields of each record whose struct the user wrote, by its
  -- rendered name
  -- ^ The arms of each user-written `data` type at each occurrence, by its
  -- rendered type: each constructor with morloc's types of its fields.
  , rsDataFailures :: Map.Map TVar Text
  -- ^ Why a generated parameterized `data` type has no definition.
  , rsDataDefs :: Map.Map TVar DataDef
  -- ^ Each generated parameterized `data` type's definition (GEN-9).
  , rsDataNames :: Set.Set TVar
  -- ^ The `data` types the program declares.
  , rsGenDefs :: Map.Map TVar GenDef
  -- ^ Each generated record's definition from its declaration (GEN-9).
  , rsExtras :: Extras
  -- ^ The closure's generated types the pool does not use (GEN-6).
  , rsRecordDerives :: Map.Map TVar [Text]
  -- ^ The traits each generated record derives besides Clone (GEN-8).
  , rsRecords :: Map.Map TVar GenDef
  -- ^ The generated records of the pool, each defined from its declaration
  -- (GEN-9).
  , rsRecordNames :: Map.Map TVar Text
  -- ^ The path of each from the crate root: in its package's file, or in
  -- the pool's private module (GEN-10).
  , rsGenFailures :: Map.Map TVar Text
  -- ^ Why a used record has no definition, for each that has none.
  , rsRecordUses :: [RecordUse]
  -- ^ Every occurrence of a generated record in the pool.
  , rsRecordObjects :: Map.Map TVar [[(Key, SerialAST)]]
  -- ^ The fields of each generated record at each instance the pool
  -- marshals.
  , rsPoolAsts :: [SerialAST]
  -- ^ every serial form the pool writes or reads, its intrinsics' included
  , rsDepNamespaces :: Map.Map Text (Text, [Text])
  -- ^ Dependency namespace roots, each with its crate (GEN-7).
  , rsConvHelpers :: [MDoc]
  -- ^ The functions converting packed fields of generated records to the
  -- form they are written in and back (GEN-14).
  , rsPrivateDecls :: [(Text, MDoc)]
  -- ^ The generated records the pool keeps to itself, each with its module
  -- path from the crate root (GEN-10).
  }

instance Defaultable RustState where
  defaultValue =
    RustState
      { rsCounter = 0
      , rsSchemas = Map.empty
      , rsSchemaFaults = []
      , rsOwnViolations = []
      , rsUndecided = []
      , rsShapeFaults = []
      , rsLocalSet = Set.empty
      , rsRemoteSet = Set.empty
      , rsDebugInfo = (\_ -> Nothing)
      , rsLeaves = Set.empty
      , rsLogTemplates = Map.empty
      , rsCScope = Map.empty
      , rsThinClosures = Set.empty
      , rsSrcFacts = SrcFacts Map.empty Map.empty Map.empty Map.empty Set.empty Map.empty
      , rsReifyInfo = Map.empty
      , rsStageTable = Map.empty
      , rsPapplyHeads = Set.empty
      , rsPool = emptyPoolPlan
      , rsNoMoves = False
      , rsErrors = []
      , rsTypeHomes = Map.empty
      , rsPublic = Map.empty
      , rsPrivateData = Map.empty
      , rsPublicDecls = []
      , rsHandles = Set.empty
      , rsNeedsNode = False
      , rsUserArms = Map.empty
      , rsUserRecords = Map.empty
      , rsGenDefs = Map.empty
      , rsExtras = noExtras
      , rsRecordDerives = Map.empty
      , rsDataDefs = Map.empty
      , rsDataNames = Set.empty
      , rsDataFailures = Map.empty
      , rsRecords = Map.empty
      , rsRecordNames = Map.empty
      , rsGenFailures = Map.empty
      , rsRecordUses = []
      , rsRecordObjects = Map.empty
      , rsPoolAsts = []
      , rsDepNamespaces = Map.empty
      , rsConvHelpers = []
      , rsPrivateDecls = []
      }

-- | The representation of locals where a manifold body is lowered, set by
-- 'local' at each manifold boundary. Ownership decisions are in the IR
-- ('Morloc.CodeGenerator.Prepare.prepareForm').
data OwnEnv = OwnEnv
  { oeLoopCarried :: Set.Set Int
  -- ^ The loop-carried variable indices of a native-loop manifold. Each is an
  -- owned native local deserialized once at entry (the carried slot is forced
  -- 'NativeContent' so 'letWrap' emits a deserialize let) and reassigned by the
  -- loop's continue, so its entry let is emitted @let mut@ ('rustMakeLet').
  , oeHoldings :: Holdings
  -- ^ How the manifold being lowered holds each of its locals (OWN-6,
  -- OWN-12)
  , oeParentHoldings :: Holdings
  -- ^ The same for its enclosing manifold, whose locals a closure captures
  , oeWireLets :: Set.Set Int
  -- ^ The lets that hold an argument undecoded ('wireLets')
  }

emptyOwnEnv :: OwnEnv
emptyOwnEnv = OwnEnv Set.empty Map.empty Map.empty Set.empty

type RustM = ReaderT OwnEnv (CMS.StateT RustState Identity)

getCounter :: RustM Int
getCounter = do
  s <- CMS.get
  CMS.put s {rsCounter = rsCounter s + 1}
  return (rsCounter s)

resetCounter :: RustM ()
resetCounter = CMS.modify $ \s -> s {rsCounter = 0}

rustRegisterSchema :: WireSchema -> RustM Int
rustRegisterSchema ws = do
  s <- CMS.get
  case Map.lookup (wsConcrete ws) (rsSchemas s) of
    Just (sid, _) -> return sid
    Nothing -> do
      let sid = Map.size (rsSchemas s)
      CMS.put s {rsSchemas = Map.insert (wsConcrete ws) (sid, wsGeneral ws) (rsSchemas s)}
      return sid

-- | A value built from a schema, or the default with the fault recorded for
-- 'translate' to raise.
rustFaulting :: a -> Either MorlocError a -> RustM a
rustFaulting dflt = either (\e -> CMS.modify (\s -> s {rsSchemaFaults = e : rsSchemaFaults s}) >> return dflt) return

rustSchemaId :: SerialAST -> RustM Int
rustSchemaId ast = case wireSchemaOf ast of
  Right ws -> rustRegisterSchema ws
  Left e -> rustFaulting 0 (Left e)

getRustSchemaTable :: RustM [(Text, Maybe Text)]
getRustSchemaTable = do
  m <- CMS.gets rsSchemas
  return [(c, if g == c then Nothing else Just g) | (c, (_, g)) <- sortBy (comparing (fst . snd)) (Map.toList m)]

-- | Render a native (non-serialized) 'TypeF' to a Rust type string. The
-- concrete name has already been resolved into the CVar slot by the Realize
-- pass against the Rust concrete scope, so terminal variables render directly;
-- parameterized types expand their @$N@ macro from the stdlib declaration.
rustTypeOf :: TypeF -> RustM MDoc
rustTypeOf = f
  where
    -- A nominal type's name is its template instantiated with this
    -- occurrence's arguments when the user gave it one (`MyBox<$1>`), and
    -- the name itself otherwise -- a generated type is monomorphic per
    -- instantiation and spells nothing of its arguments. The arguments are
    -- stored positions, so a function among them boxes ('rustFieldType').
    nominalTypeName x ps
      | T.any (== '$') x = do
          let typeTs = tyArgs ps
          ts' <- mapM rustFieldType typeTs
          return . pretty $ expandMacro x (map render ts')
      | otherwise = return (pretty (nativeTypeName x))

    -- A generated type goes by its path from the crate root, in its package's
    -- file (GEN-4) or in the pool's private module (GEN-10); any other by the
    -- name given.
    publicOr :: TVar -> MDoc -> RustM MDoc
    publicOr gv d = maybe d pretty <$> generatedPath gv

    generatedPath :: TVar -> RustM (Maybe Text)
    generatedPath gv = CMS.gets (\s -> maybe (Map.lookup gv (rsPrivateData s)) Just (Map.lookup gv (rsPublic s)))

    -- A `data` type's name: a generated template in its package's file
    -- goes by its path, spelled at the given arguments; a generated
    -- template's instance named by its arguments is its own type.
    dataName gv x ps
      | T.any (== '$') x = do
          path <- generatedPath gv
          let x' = maybe x (<> snd (T.breakOn "<" x)) path
          nominalTypeName x' ps
      | otherwise = do
          ddefs <- CMS.gets rsDataDefs
          if Map.member gv ddefs then nominalTypeName x ps else nominalTypeName x ps >>= publicOr gv
    f :: TypeF -> RustM MDoc
    f (UnkF (FV _ x)) = return (pretty (nativeTypeName (unCVar x)))
    f (VarF (FV gv x)) = publicOr gv (pretty (nativeTypeName (unCVar x)))
    -- An enum lowers to its concrete name; the `#[repr(u8)] enum` that
    -- name refers to is either generated for this pool or supplied by the
    -- user through a `data Rust => X = "..."` mapping.
    f (EnumF (FV gv (CV x)) ps _) = nominalTypeName x ps >>= publicOr gv
    -- A variant lowers to its concrete name; the `enum` carrying the arms
    -- is generated for this pool or supplied by a `data Rust => X = "..."`.
    f (VariantF (FV gv (CV x)) ps _) = dataName gv x ps
    f (AppF t ts) = do
      t' <- f t
      let typeTs = tyArgs ts
      -- Type arguments are STORED positions (a Vec element, a tuple slot): a
      -- function leaf among them must box to `Arc<dyn Fn>` (a bare
      -- `impl Fn` is illegal in a container), which is exactly 'rustFieldType'.
      ts' <- mapM rustFieldType typeTs
      return . pretty $ expandMacro (render t') (map render ts')
    -- A recursive optional (?T where T points back to a containing record)
    -- must break the cycle with Box (an Option<T> of an infinite-size T won't
    -- compile). None == absent matches the voidstar single-relptr Optional.
    f (OptionalF t@(RecF (FV gv _) _)) = do
      t' <- f t
      handles <- CMS.gets rsHandles
      dataNames <- CMS.gets rsDataNames
      -- A handle has a size of its own, so its optional needs no box; so
      -- does a `data` type, which is boxed at its arms.
      return $ if Set.member gv handles || Set.member gv dataNames
        then "::std::option::Option<" <> t' <> ">"
        else "::std::option::Option<::std::boxed::Box<" <> t' <> ">>"
    f (OptionalF t) = do
      -- The payload is a stored position; a function payload boxes ('rustFieldType').
      t' <- rustFieldType t
      return $ "::std::option::Option<" <> t' <> ">"
    -- A function value inside a type (a field, an element, a payload, the
    -- result of a function) is a trait object; only a manifold's own
    -- parameters and return are `impl` ('rustArgType', 'rustReturnType').
    f (FunF ts t) = rustFieldType (FunF ts t)
    -- Autogenerated record: resolve the concrete struct name from the recmap
    -- (keyed by the record FVar + field keys).
    -- A generated record is its definition at the arguments it carries,
    -- which are native at both levels: the unpacked view keeps a
    -- generated record native (GEN-14).
    f (NamF _ (FV gc (CV "struct")) ps _) = do
      records <- CMS.gets (\st -> rsRecords st <> exRecords (rsExtras st))
      names <- CMS.gets rsRecordNames
      defs <- CMS.gets rsGenDefs
      let q = pretty (Map.findWithDefault (unTVar gc) gc names)
          complain :: Text -> RustM ()
          complain msg = CMS.modify $ \st -> st {rsErrors = msg : rsErrors st}
      case Map.lookup gc records of
        Just gd
          | null (nativeParams gd) -> return q
          | otherwise -> case carriedTemplateArgs gd ps of
              Just args -> do
                as <- mapM rustFieldType args
                return (q <> "<" <> hcat (punctuate ", " as) <> ">")
              Nothing -> do
                complain ("a use of the record " <> unTVar gc <> " carries no arguments to spell it at")
                return q
        Nothing -> do
          -- A record refused in planning has said why.
          fails <- CMS.gets rsGenFailures
          unless (Map.member gc defs) $
            complain ("the record " <> unTVar gc <> " has no Rust definition: "
              <> Map.findWithDefault "its declaration could not be resolved in Rust" gc fails)
          return q
    -- User-mapped record: the concrete struct name is the CVar text, or the
    -- template it holds instantiated with this occurrence's arguments.
    f (NamF _ (FV _ (CV s)) ps _) = nominalTypeName s ps
    -- A reference to a record: a generated one names its definition at
    -- its arguments.
    f (RecF (FV gv (CV "struct")) ps) = do
      names <- CMS.gets rsRecordNames
      records <- CMS.gets (\st -> rsRecords st <> exRecords (rsExtras st))
      case Map.lookup gv names of
        Just name -> case Map.lookup gv records of
          Just gd | not (null (nativeParams gd)) -> case carriedTemplateArgs gd ps of
            Just args -> (pretty name <>) . RP.paramList <$> mapM rustFieldType args
            Nothing -> do
              CMS.modify $ \s -> s {rsErrors = ("a reference to the record " <> unTVar gv <> " carries no arguments to spell it at") : rsErrors s}
              return (pretty name)
          _ -> return (pretty name)
        Nothing -> do
          fails <- CMS.gets rsGenFailures
          CMS.modify $ \s -> s
            { rsErrors = ("the record " <> unTVar gv <> " has no Rust definition: "
                <> Map.findWithDefault "its declaration could not be resolved in Rust" gv fails) : rsErrors s }
          return (pretty (tvarIdentifier gv))
    -- A user-mapped record is spelled from its form at the reference's
    -- arguments, as an occurrence of it is.
    f (RecF (FV gv@(TV gvText) (CV cv)) ps) = do
      public <- CMS.gets rsPublic
      dataNames <- CMS.gets rsDataNames
      if Set.member gv dataNames then dataName gv cv ps else case Map.lookup gv public of
        Just name -> return (pretty name)
        Nothing
          | cv /= gvText, not (null ps) -> nominalTypeName cv ps
          | cv /= gvText -> return (pretty (nativeTypeName cv))
          | otherwise -> do
              cscope <- CMS.gets rsCScope
              case Map.lookup gv cscope of
                Just ((_, body, _, _, _) : _) | Just name <- bodyName body, name /= "struct" -> return (pretty name)
                _ -> do
                  CMS.modify $ \s -> s
                    { rsErrors = ("the recursive type " <> gvText <> " has no Rust form; give it one, `record Rust => "
                        <> gvText <> " = \"<struct-name>\"`") : rsErrors s }
                  return (pretty (tvarIdentifier gv))


-- | The bare struct name for a record-literal constructor: 'rustTypeOf' with any
-- generic `<..>` parameters stripped. A Rust struct literal takes no type
-- arguments -- they are inferred from the field values -- so a generic
-- (custom-packer) record still constructs as `Name { .. }`, not `Name<T> { .. }`.
rustStructCtor :: TypeF -> RustM MDoc
rustStructCtor recType = do
  full <- rustTypeOf recType
  return $ pretty (RP.stripTypeParams (render full))

-- | Whether a native type is Rust @Copy@ (freely duplicable, so a sourced-call
-- argument is passed by value rather than borrowed). @Copy@: scalar numerics,
-- @bool@, unit, and tuples/optionals whose leaves are all @Copy@. Not @Copy@:
-- @Str@ (String), lists (Vec), records. Must be EXACT: borrowing a @Copy@ value
-- (@&i64@ into an @i64@ parameter) is a type error, so @Copy@-ness is decided
-- from the resolved concrete type name, which is robust to type aliases.
rustIsCopy :: TypeF -> Bool
rustIsCopy (OptionalF t) = rustIsCopy t
-- A `data` type with argument-free constructors is one byte and holds
-- nothing, so it is Copy. A pool-owned enum derives Copy; a user-mapped
-- one (`data Rust => X = "..."`) must derive it too, which is the same
-- shape 'printRustEnum' emits.
rustIsCopy (EnumF _ _ _) = True
rustIsCopy (AppF (VarF (FV (TV gv) _)) ts)
  | isTupleName gv = all rustIsCopy (tyArgs ts)
-- An applied type whose Rust spelling is a Copy scalar: its arguments are
-- phantom (no `$n` in the mapping), so it is that scalar. The stream and
-- cell handles (`IFile a`, `IStream a`, `OStream a`, `Cell a`) are all `u64`
-- this way, and every handle intrinsic takes the handle by value.
rustIsCopy (AppF (VarF (FV _ (CV cv))) _) = cv `elem` copyScalars
rustIsCopy (VarF (FV _ (CV cv))) = cv `elem` copyScalars
rustIsCopy (UnkF (FV _ (CV cv))) = cv `elem` copyScalars
rustIsCopy _ = False

-- Concrete Rust @Copy@ scalar type names (from the root-rust @type Rust => ...@
-- mappings). A custom mapping to a non-standard @Copy@ type would be treated as
-- non-@Copy@ (borrowed) -- acceptable for the standard numeric/bool set.
copyScalars :: [Text]
copyScalars =
  [ "i8", "i16", "i32", "i64"
  , "u8", "u16", "u32", "u64"
  , "f32", "f64", "bool", "()"
  ]

-- | The Rust type of a manifold argument: a serial arg is an incoming packet
-- pointer; a native arg is its rendered native type.
rustArgType :: TypeM -> RustM MDoc
rustArgType (Serial _) = return "*const u8"
rustArgType Passthrough = return "*const u8"
rustArgType (Native t) = rustTypeOf (typeFof t)
-- A function-typed parameter is a function value like any other, so it has
-- the one spelling: a trait object, taken by reference ('rustArgIsRef').
rustArgType (Function ts t) = rustStoredType (Function ts t)

-- | A 'TypeM' as a stored (nested) type: a function value is a trait object.
rustStoredType :: TypeM -> RustM MDoc
rustStoredType (Function as r) = do
  argTs <- mapM rustStoredType as
  retT <- rustStoredType r
  return $ rustFnValueType argTs retT
rustStoredType (Native t) = rustTypeOf (typeFof t)
rustStoredType (Serial _) = return "*const u8"
rustStoredType Passthrough = return "*const u8"

-- | The one spelling of a function value (HOST-8):
-- @std::sync::Arc<dyn Fn(&A1, .., &An) -> R + Send + Sync>@.
rustFnValueType :: [MDoc] -> MDoc -> MDoc
rustFnValueType argTs retT =
  "::std::sync::Arc<dyn Fn(" <> hcat (punctuate ", " ["&" <> a | a <- argTs]) <> ") -> " <> retT <> " + Send + Sync>"

-- | The Rust return type of a manifold: a serial result is an owned packet;
-- a function value (a closure over its context, a suspension when it takes
-- no arguments) is the one function-value spelling, a trait object, which
-- the C++ member types @std::function<R(A..)>@. An opaque @impl@ return
-- would be a second spelling that nothing outside the manifold can name.
rustReturnType :: TypeM -> RustM MDoc
rustReturnType (Function ts o) = rustStoredType (Function ts o)
rustReturnType (Serial _) = return "*mut u8"
rustReturnType Passthrough = return "*mut u8"
rustReturnType (Native t) = case typeFof t of
  FunF ts inner -> rustReturnType (Function (map typeMof ts) (typeMof inner))
  tf -> rustTypeOf tf

-- | The Rust type of a record field. A function-typed field is stored as
-- @Arc<dyn Fn(&A1,..,&An) -> R + Send + Sync>@ (a bare @impl Fn@ is illegal in
-- a field). Everything else renders as its ordinary 'rustTypeOf'.
rustFieldType :: TypeF -> RustM MDoc
rustFieldType (FunF ts t) = rustStoredType (Function (map typeMof ts) (typeMof t))
rustFieldType t = rustTypeOf t

-- | The wire-tuple leaf type for a defunctionalized closure nested in an
-- aggregate being serialized/raw-deserialized: the reified
-- @(home_language, manifold_id, captured_packets)@ tuple. Its concrete type is
-- carried in the CVar so 'rustTypeOf' renders it verbatim (`VarF (FV _ (CV s)) ->
-- pretty s`), so a closure nested in a Vec/tuple/Option becomes a Vec/tuple/
-- Option OF this tuple. Mirrors the C++ 'cppClosureWireLeaf'. `ClosureOrigin` is
-- the rustmorloc alias for @(String, i64, Vec<Vec<u8>>)@.
rustClosureWireLeaf :: TypeF
rustClosureWireLeaf = VarF (FV (TV "Closure") (CV "::rustmorloc::ClosureOrigin"))

-- | Whether Rust routes this aggregate node through the shared structural
-- (reify/reflect-in-place) path: True iff it carries a closure leaf reachable
-- WITHOUT crossing a nominal record boundary. Recursion stops at a 'SerialObject'
-- (records are marshalled by their own nominal ToVoidstar impls), so a record
-- node returns False, and so does a list/optional OF records (@[R]@/@?R@) -- those
-- fall through to the generic @Vec@/@Option@ codec plus the record's impl.
rustDivertsClosure :: SerialAST -> Bool
rustDivertsClosure = maybe False pathHasClosure . openWirePath

-- | Whether a manifold parameter is passed as a shared reference. Mirrors the
-- by-reference cases in 'rustArgOf'.
rustArgIsRef :: TypeM -> Bool
rustArgIsRef (Native tf) = not (rustIsCopy tf)
rustArgIsRef (Function _ _) = True
rustArgIsRef _ = False

-- | Render a manifold parameter.
rustArgOf :: Arg TypeM -> RustM MDoc
rustArgOf a@(Arg _ t) = do
  ts <- rustArgType t
  -- Idiomatic asymmetric passing: a Copy scalar parameter is by value (`i64`);
  -- a non-Copy parameter (Str/Vec/record) is a shared reference (`&T`). Both
  -- are `Copy` at the manifold-param level (`&T` is Copy), so a value fans out
  -- to several callees with no move. Serial/passthrough args are Copy pointers.
  --
  -- A function value is taken by reference too (`&Arc<dyn Fn(..)>`), so
  -- the manifold stays re-callable across a HOF's per-element calls; a sink
  -- that wants it by value takes an `Arc` clone.
  let ts' = if rustArgIsRef t then "&" <> ts else ts
  return $ (argNamer rustLocals) a <> ":" <+> ts'

-- | Adapt a higher-order-function closure's by-reference argument to a
-- manifold parameter: a Copy scalar parameter is taken by value, so deref the
-- reference; a non-Copy parameter is taken by reference, so forward it
-- unchanged. Used to bridge a uniformly-by-reference HOF closure to a
-- manifold's asymmetric parameter convention.
rustBridgeArg :: TypeM -> MDoc -> MDoc
rustBridgeArg (Native tf) name | rustIsCopy tf = "*" <> name
rustBridgeArg _ name = name

-- | The Rust type of a HOF closure parameter: a shared reference to the
-- element/accumuland value type (a HOF passes every closure argument by ref).
closureParamType :: TypeM -> RustM MDoc
closureParamType (Native tf) = ("&" <>) <$> rustTypeOf tf
closureParamType t@(Function _ _) = ("&" <>) <$> rustStoredType t
closureParamType _ = return "_"

-- | Render a getter/bracket/interpolation pattern. A getter (@.0@/@.field@,
-- possibly chained, multi-sibling, or with bracket steps) becomes native field
-- access + @morloc_at@/@morloc_slice@; string interpolation interweaves
-- fragments and insertions.
rustEvalPattern :: TypeF -> [TypeF] -> PatApp MDoc -> RustM MDoc
-- String interpolation: interweave compile-time fragments with the rendered
-- insertion expressions (each forced to an owned String for a uniform slice).
rustEvalPattern _ _ (PatText s xs) =
  return $ "::rustmorloc::interweave_strings(&["
    <> hcat (punctuate ", " [dquotes (pretty (RP.rustEscape frag)) | frag <- s : map snd xs])
    <> "], &["
    <> hcat (punctuate ", " [parens x <> ".as_str()" | (x, _) <- xs])
    <> "])"
-- Field/index getter with NO bracket steps: plain `.field` / `.i` accessor(s).
-- Several fields are a new value, holding a copy of each.
rustEvalPattern _ ats (PatGet sel [] m) = do
  held <- heldFields
  return $ case map (writeSelectorRust held (receiverType ats) m) (ungroup sel) of
    [x] -> x
    xs -> tupled (map (<> ".clone()") xs)
-- Getter chain containing bracket steps (`.f.[i]`, `.[i:j].0`, ...). Args are
-- [bracket_bounds..., receiver]; walk the selector, threading the bracket args.
rustEvalPattern _ ats (PatGet s bracketArgs receiver) = do
  held <- heldFields
  facts <- CMS.gets rsSrcFacts
  return $ fst (walkRustSelectorBrackets facts held (receiverType ats) receiver bracketArgs s)
rustEvalPattern _ _ (PatIndex i m) = do
  facts <- CMS.gets rsSrcFacts
  return $ rustHelper facts "morloc_at" <> tupled [i, "&(" <> m <> ")"]
rustEvalPattern _ _ (PatSlice start stop step m) = do
  facts <- CMS.gets rsSrcFacts
  return $ rustHelper facts "morloc_slice" <> tupled [start, stop, step, "&(" <> m <> ")"]
-- Record/tuple SETTER: rebuild the aggregate with one leaf replaced. The shared
-- 'patternSetter' re-accesses every UNCHANGED field on the receiver; in Rust the
-- receiver must be bound once (`&__r`) and each accessed field cloned -- an owned
-- rebuild cannot move a field out of a borrowed/shared receiver (the setter
-- receiver is usually a `&T` param), and a `Copy` field's `.clone()` is a free
-- copy. This is the same per-field copy C++'s aggregate-init makes. The struct
-- name for a record literal is resolved by running 'rustTypeOf' with the
-- captured state (mirrors the C++ `evalState` name capture).
rustEvalPattern t0 _ (PatSet s0 m0 (toList -> xs0)) = do
      st <- CMS.get
      env <- asks id
      held <- heldFields
      let nameOf recType = CMS.evalState (runReaderT (rustStructCtor recType) env) st
          makeTuple _ xs = tupled xs
          makeRecord recType fields =
            RP.rustRecordValue (isHandleType (rsHandles st) recType) (nameOf recType) [(k, x) | ((k, _), x) <- fields]
          accessTuple _ d i = d <> "." <> pretty i
          accessRecord t d k = snd (fieldStep held (Just t) d k)
          -- An unchanged field is cloned into the owned rebuild as it is
          -- held, so one behind an Arc is shared (REC-8); a changed
          -- field's accessor is reused bare as a receiver (no clone), so a
          -- nested set does not clone the whole enclosing field.
          keep _ d at v = case last at of
            Right k -> d <> "." <> RP.rustFieldIdent (Key k) <> ".clone()"
            Left _ -> v <> ".clone()"
          store t k x = maybe x (`RP.userFieldFrom` x) (hfForm held t k)
          spine = patternSetter makeTuple makeRecord accessTuple accessRecord store keep "__morloc_rec" t0 s0 xs0
      return $ "{ let __morloc_rec = &(" <> m0 <> "); " <> spine <> " }"

-- | A setter on an owned local at its last read (OWN-2) updates it in place,
-- so its unchanged fields are neither copied nor rebuilt. It applies only
-- when the result has the receiver's type and no path repeats or extends
-- another, where the rebuild keeps one write per node.
rustTakeSetter :: NativeExpr -> TypeF -> Selector -> [MDoc] -> RustM (Maybe MDoc)
rustTakeSetter recv t sel (m : xs)
  | isLastRead recv
  , typeFof recv == t
  , not (null xs)
  , Just pxs <- zipExact paths xs
  , not (any overlaps (indexed paths)) = do
      own <- rustOwnership recv
      held <- heldFields
      handles <- CMS.gets rsHandles
      -- GEN-1: a handle is set through `Arc::make_mut`; a path through
      -- another handle is rebuilt instead.
      let root = if isHandleType handles t then "::std::sync::Arc::make_mut(&mut *__morloc_rec.0)" else "__morloc_rec"
          inPlace = not (any (throughHandle handles t) paths)
      return $
        if own == Owned && inPlace
          then Just ("{ let mut __morloc_rec = " <> m <> "; " <> hsep [assignSelectorRust held (Just t) root p x | (p, x) <- pxs] <+> "__morloc_rec }")
          else Nothing
  where
    paths = ungroup sel
    overlaps (i, p) = or [q `isPrefixOf` p | (j, q) <- indexed paths, j /= i]
rustTakeSetter _ _ _ _ = return Nothing

-- | Whether a getter on a value of this type takes its fields from the
-- handle's node: each path is one field of the handle.
takesFromHandle :: Set.Set TVar -> TypeF -> Selector -> Bool
takesFromHandle handles t sel = isHandleType handles t && all oneField (ungroup sel)
  where
    oneField [Right _] = True
    oneField _ = False

-- | Whether a type is a record that is a handle to its fields.
isHandleType :: Set.Set TVar -> TypeF -> Bool
isHandleType handles t = maybe False (`Set.member` handles) (recordNameOf t)

-- | Whether a path, past its first step, reaches into a handle.
throughHandle :: Set.Set TVar -> TypeF -> [Either Int Text] -> Bool
throughHandle handles = go
  where
    go _ [] = False
    go _ [_] = False
    go t (step : rest) = case next t step of
      Just t' -> isHandleType handles t' || go t' rest
      Nothing -> False
    next (NamF _ _ _ fs) (Right k) = lookup (Key k) fs
    next (AppF _ (tyArgs -> ts)) (Left i) | i >= 0 && i < length ts = Just (ts !! i)
    next _ _ = Nothing

-- | Walk a 'Selector' that may contain bracket steps, emitting Rust source per
-- step: @.field@ (record), @.i@ (tuple), @morloc_at(idx, &(rcv))@ (index),
-- @morloc_slice(..)@ (slice). Multi-sibling groups emit a Rust tuple. Threads
-- the bracket runtime args in DFS order; returns the expression and the
-- unconsumed bracket args. A field of the receiver in a group is copied.
-- Mirrors 'walkCppSelectorBrackets'.
walkRustSelectorBrackets :: SrcFacts -> HeldFields -> Maybe TypeF -> MDoc -> [MDoc] -> Selector -> (MDoc, [MDoc])
walkRustSelectorBrackets facts held t0 rcv0 args sel =
  let ((_, r, _), rest) = walk (t0, rcv0, True) args sel in (r, rest)
  where
    walk =
      walkSelectorBrackets
        (\(t, rcv, place) k -> let (t', d) = fieldStep held t rcv k in (t', d, place))
        (\(t, rcv, place) i -> (tupleStep t i, rcv <> "." <> pretty i, place))
        (\idx (t, rcv, _) -> (elemType =<< t, rustHelper facts "morloc_at" <> tupled [idx, "&(" <> rcv <> ")"], False))
        (\start stop step (t, rcv, _) -> (t, rustHelper facts "morloc_slice" <> tupled [start, stop, step, "&(" <> rcv <> ")"], False))
        (\rs -> (Nothing, tupled [if place then d <> ".clone()" else d | (_, d, place) <- rs], False))
    elemType (AppF _ ts) = case tyArgs ts of
      [] -> Nothing
      xs -> Just (last xs)
    elemType _ = Nothing

-- | The type of a pattern's receiver, its last argument.
receiverType :: [TypeF] -> Maybe TypeF
receiverType = foldl (\_ t -> Just t) Nothing

-- | What the reads and writes of a record's fields need to know.
data HeldFields = HeldFields
  { hfFields :: TypeF -> Maybe [(Key, TypeF)]
  -- ^ a record's fields and their types, a reference's from its definition
  , hfForm :: TypeF -> Text -> Maybe MDoc
  -- ^ morloc's type of a field, rendered, where the user wrote the struct
  -- and the field may hold it behind a pointer (REC-8)
  }

heldFields :: RustM HeldFields
heldFields = do
  st <- CMS.get
  env <- asks id
  let render' t = CMS.evalState (runReaderT t env) st
      fieldsOf t = case t of
        NamF _ _ _ rs -> Just rs
        RecF _ _ -> Map.lookup (render (render' (rustTypeOf t))) (rsUserRecords st)
        _ -> Nothing
      userWritten t = case t of
        NamF NamRecord (FV _ (CV cv)) _ _ -> cv /= "struct"
        RecF (FV _ (CV cv)) _ -> cv /= "struct"
        _ -> False
      form t k
        | userWritten t = render' . rustFieldType <$> (lookup (Key k) =<< fieldsOf t)
        | otherwise = Nothing
  return HeldFields {hfFields = fieldsOf, hfForm = form}

-- | The type at field @k@ of a record.
fieldTypeAt :: HeldFields -> Maybe TypeF -> Text -> Maybe TypeF
fieldTypeAt held t k = lookup (Key k) =<< hfFields held =<< t

-- | The type at position @i@ of a tuple.
tupleStep :: Maybe TypeF -> Int -> Maybe TypeF
tupleStep (Just (AppF _ (tyArgs -> ts))) i | i >= 0 && i < length ts = Just (ts !! i)
tupleStep _ _ = Nothing

-- | The place a field of a record is read at, and its type.
fieldStep :: HeldFields -> Maybe TypeF -> MDoc -> Text -> (Maybe TypeF, MDoc)
fieldStep held t d k = (fieldTypeAt held t k, place)
  where
    raw = d <> "." <> RP.rustFieldIdent (Key k)
    place = case (\t' -> hfForm held t' k) =<< t of
      Just ft -> "(*" <> RP.userFieldView ft ("&" <> raw) <> ")"
      Nothing -> raw

-- | Walk an (ungrouped) selector, emitting Rust field access: @.i@ for a tuple
-- index, and for a record key its field, read at morloc's type of it.
writeSelectorRust :: HeldFields -> Maybe TypeF -> MDoc -> [Either Int Text] -> MDoc
writeSelectorRust _ _ d [] = d
writeSelectorRust held t d (Right k : rs) = let (t', d') = fieldStep held t d k in writeSelectorRust held t' d' rs
writeSelectorRust held t d (Left i : rs) = writeSelectorRust held (tupleStep t i) (d <> "." <> pretty i) rs

-- | Set the field a path names in an owned record.
assignSelectorRust :: HeldFields -> Maybe TypeF -> MDoc -> [Either Int Text] -> MDoc -> MDoc
assignSelectorRust held = go
  where
    go _ d [] x = d <+> "=" <+> x <> ";"
    go t d (Left i : rs) x = go (tupleStep t i) (d <> "." <> pretty i) rs x
    go t d (Right k : rs) x =
      let raw = d <> "." <> RP.rustFieldIdent (Key k)
       in case (\t' -> hfForm held t' k) =<< t of
            Nothing -> go (fieldTypeAt held t k) raw rs x
            Just ft
              | null rs -> raw <+> "=" <+> RP.userFieldFrom ft x <> ";"
              | otherwise -> go (fieldTypeAt held t k) ("(*" <> RP.userFieldMut ft ("&mut " <> raw) <> ")") rs x

-- | A getter on an owned receiver (OWN-5): the leaf it names, or a tuple of
-- its leaves in order. A record is opened through a pattern naming every
-- field of the record and no others. A receiver that is not a record or a
-- tuple renders as 'lcEvalPattern' would.
rustTakeGetter :: TypeF -> Selector -> MDoc -> RustM (Maybe MDoc)
rustTakeGetter t0 sel0 subj0 = do
  handles <- CMS.gets rsHandles
  held <- heldFields
  rustTakeGetterWith held handles t0 sel0 subj0

-- | 'rustTakeGetter', given the records that are handles, which it never
-- opens (GEN-1).
rustTakeGetterWith :: HeldFields -> Set.Set TVar -> TypeF -> Selector -> MDoc -> RustM (Maybe MDoc)
rustTakeGetterWith held handles t0 sel0 subj0
  -- OWN-5: fields read at the last use of a handle are taken from its node
  -- when no other handle shares it, and copied otherwise.
  | takesFromHandle handles t0 sel0, Just ks <- mapM oneKey (ungroup sel0) =
      let field v k = v <> "." <> RP.rustFieldIdent (Key k)
          leaves v f = case ks of
            [k] -> f (field v k)
            _ -> tupled (map (f . field v) ks)
       in return . Just $
            "{ match (" <> subj0 <> ").into_parts() { Ok(__morloc_f) =>" <+> leaves "__morloc_f" id
              <> ", Err(__morloc_a) =>" <+> leaves "__morloc_a" (<> ".clone()") <+> "} }"
  | opens t0, not (any (readsHandle handles t0) (ungroup sel0)) = do
      (stmts, leaves) <- node t0 subj0 (indexed (ungroup sel0))
      let result = case map snd (sortOn fst leaves) of
            [x] -> x
            xs -> tupled xs
      return (Just ("{" <+> hsep stmts <+> result <+> "}"))
  | otherwise = return Nothing
  where
    opens (NamF NamRecord (FV g _) _ _) = not (Set.member g handles)
    opens t = isJust (tupleArgs t)
    oneKey [Right k] = Just k
    oneKey _ = Nothing

    tupleArgs (AppF (VarF (FV (TV gv) _)) ts)
      | isTupleName gv = Just (tyArgs ts)
    tupleArgs _ = Nothing

    -- The value @v@ is owned; each path is a result index and the steps
    -- left to it.
    node _ v [(k, [])] = return ([], [(k, v)])
    node t v paths
      | any (null . snd) paths = do
          n <- getCounter
          let whole = "__morloc_lv" <> pretty n
              (lastWhole, others) = case reverse [k | (k, []) <- paths] of
                (k : ks) -> (k, ks)
                [] -> error "rustTakeGetter: no whole leaf"
              copies =
                [ (k, "__morloc_lc" <> pretty n <> "_" <> pretty k, writeSelectorRust held (Just t) ("(&" <> whole <> ")") ss <> ".clone()")
                | (k, ss) <- paths
                , not (null ss) || k `elem` others
                ]
          tys <- rustTypeOf t
          return
            ( ("let" <+> whole <> ":" <+> tys <+> "=" <+> v <> ";") : ["let" <+> c <+> "=" <+> e <> ";" | (_, c, e) <- copies]
            , (lastWhole, whole) : [(k, c) | (k, c, _) <- copies]
            )
    node t@(NamF NamRecord (FV g _) _ rs) v paths
      | not (Set.member g handles)
      , all (isKey . snd) paths
      , Just _ <- mapM (\h -> lookup h rs') (heads paths) = do
          n <- getCounter
          tys <- rustTypeOf t
          ctor <- rustStructCtor t
          let shell = "__morloc_ls" <> pretty n
              fieldLocal j = "mlc_" <> pretty n <> "_" <> pretty j
              fieldLocals = [(key, fieldLocal j) | (j, (key, _)) <- indexed rs]
              locals = map snd fieldLocals
              open =
                [ "let" <+> shell <+> "= ::std::mem::ManuallyDrop::<" <> tys <> ">::new(" <> v <> ");"
                , "let" <+> ctor <+> "{" <+> RP.rustRecordFields fieldLocals <+> "} = &*" <> shell <> ";"
                , "let" <+> tupleOf locals <+> "= unsafe {" <+> tupleOf ["::std::ptr::read(" <> l <> ")" | l <- locals] <+> "};"
                ]
          subs <- mapM
            (\(j, (key, ft)) -> field t key ft (fieldLocal j) [(k, ss) | (k, Right h : ss) <- paths, h == unKey key])
            [x | x@(_, (key, _)) <- indexed rs, unKey key `elem` heads paths]
          return (open <> concatMap fst subs, concatMap snd subs)
      where
        rs' = [(unKey key, ft) | (key, ft) <- rs]
    node t v paths
      | Just ts <- tupleArgs t
      , all (isIdx . snd) paths
      , all (\j -> j >= 0 && j < length ts) [j | (_, Left j : _) <- paths] = do
          -- a place is taken from field by field, leaving the fields no
          -- path names in it (rustFieldsAfterTake)
          (bind, tup) <-
            if isPlaceDoc v
              then return ([], v)
              else do
                n <- getCounter
                let t' = "__morloc_lt" <> pretty n
                return (["let" <+> t' <+> "=" <+> v <> ";"], t')
          subs <- mapM
            (\j -> node (ts !! j) (tup <> "." <> pretty j) [(k, ss) | (k, Left i : ss) <- paths, i == j])
            (Set.toList (Set.fromList [j | (_, Left j : _) <- paths]))
          return (bind <> concatMap fst subs, concatMap snd subs)
    node t v paths = return ([], [(k, writeSelectorRust held (Just t) v ss) | (k, ss) <- paths])

    -- An owned field, which a user-written struct may hold behind a
    -- pointer: its value is taken when nothing else holds it, and otherwise
    -- only the parts named are copied.
    field t (unKey -> key) ft v paths = case hfForm held t key of
      Nothing -> node ft v paths
      Just form
        | [(k, [])] <- paths -> return ([], [(k, RP.userFieldTake form v)])
        | otherwise -> do
            n <- getCounter
            (stmts, leaves) <- node ft ("__morloc_lo" <> pretty n) paths
            let names = [(k, "__morloc_lp" <> pretty n <> "_" <> pretty k) | (k, _) <- leaves]
                shared = "(*" <> RP.userFieldView form ("&__morloc_lh" <> pretty n) <> ")"
                copyOf k = "::rustmorloc::mlc_copy!(" <> writeSelectorRust held (Just ft) shared (fromMaybe [] (lookup k paths)) <> ")"
            return
              ( [ "let" <+> tupleOf (map snd names) <+> "= match ::rustmorloc::MlcField::<" <> form <> ">::try_unfield(" <> v <> ") {"
                    <+> "Ok(__morloc_lo" <> pretty n <> ") => {" <+> hsep stmts <+> tupleOf (map snd leaves) <+> "},"
                    <+> "Err(__morloc_lh" <> pretty n <> ") =>" <+> tupleOf [copyOf k | (k, _) <- leaves] <+> "};"
                ]
              , names
              )

    isPlaceDoc d = case T.uncons (render d) of
      Just (c, rest) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x == '_' || x == '.') rest
      Nothing -> False
    heads paths = [h | (_, Right h : _) <- paths]
    isKey (Right _ : _) = True
    isKey _ = False
    isIdx (Left _ : _) = True
    isIdx _ = False
    tupleOf [x] = "(" <> x <> ",)"
    tupleOf xs = tupled xs

-- | Wrap a manifold body in an on-disk content-addressed cache lookup (`a@fn`
-- / @cache). Mirrors the C++ @cppCacheBody@: serialize native args to packets,
-- compute the key, look it up; on a hit return the cached packet, on a miss run
-- the body and store its packet. The result is a `*mut u8` packet either way.
rustCacheBody
  :: SerialAST
  -> Text
  -> Int
  -> [(Arg TypeM, SerialAST)]
  -> PoolDocs
  -> RustM PoolDocs
rustCacheBody resSa lbl midx args bodyPool = do
  wrapIdx <- getCounter
  resSid <- rustSchemaId resSa
  let suffix = pretty wrapIdx
      keyVar = "__morloc_ck_" <> suffix
      cachedVar = "__morloc_cd_" <> suffix
      resultVar = "__morloc_cr_" <> suffix
      bodyVar = "__morloc_cb_" <> suffix
      labelLit = dquotes (pretty lbl)
  preparedArgs <- mapM (prepareRustCacheArg wrapIdx) (indexed args)
  let argRefs = [r | (r, _, _) <- preparedArgs]
      argSchemas = [s | (_, s, _) <- preparedArgs]
      argSetupLines = concatMap (\(_, _, ss) -> ss) preparedArgs
      packetsArr = "&[" <> hcat (punctuate ", " argRefs) <> "]"
      schemasArr = "&[" <> hcat (punctuate ", " (map RP.schemaRef argSchemas)) <> "]"
      keyStmt = "let" <+> keyVar <> ": u64 = ::rustmorloc::cache_key("
                  <> pretty midx <> ", " <> packetsArr <> ", " <> schemasArr <> ");"
      lookupStmt = "let" <+> cachedVar <> ": *mut u8 = ::rustmorloc::cache_lookup("
                  <> keyVar <> ", " <> labelLit <> ");"
      missLines = poolPriorLines bodyPool
        ++ [ "let" <+> bodyVar <> ": *mut u8 =" <+> poolExpr bodyPool <> ";"
           , "::rustmorloc::cache_store(" <> keyVar <> ", " <> labelLit <> ", "
               <> bodyVar <> ", " <> RP.schemaRef resSid <> ");"
           , bodyVar
           ]
      ifStmt = vsep
        [ "let" <+> resultVar <> ": *mut u8 = if !" <> cachedVar <> ".is_null() {"
        , indent 4 cachedVar
        , "} else {"
        , indent 4 (vsep missLines)
        , "};"
        ]
  return $ PoolDocs
    { poolExpr = resultVar
    , poolPriorLines = argSetupLines ++ [keyStmt, lookupStmt, ifStmt]
    , poolCompleteManifolds = poolCompleteManifolds bodyPool
    , poolPriorExprs = poolPriorExprs bodyPool
    , poolReturnFlag = poolReturnFlag bodyPool
    , poolLent = Nothing
    , poolThunk = Nothing
    , poolChain = Nothing
    }

-- | Prepare one cache argument: a native arg is serialized to a packet via
-- @put_value@; an already-serial arg passes through by name. Returns the
-- packet-pointer expression, the arg's schema table id, and any setup lines.
prepareRustCacheArg :: Int -> (Int, (Arg TypeM, SerialAST)) -> RustM (MDoc, Int, [MDoc])
prepareRustCacheArg wrapIdx (j, (a@(Arg i tm), sa)) = do
  sid <- rustSchemaId sa
  case tm of
    Native _ -> do
      toWire <- reifyInPlace sa
      -- The cache-key value is only read, through a 'ToVoidstar' (&T)
      -- 'put_value' sink, so a borrowed arg is reborrowed ('rustReadPlace').
      own <- rustParamOwnership i
      -- The packet exists only to key and store the cache entry, so its
      -- owner releases it when the manifold's scope ends.
      let argVar = "__morloc_ca_" <> pretty wrapIdx <> "_" <> pretty j
          place = rustReadPlace own ((argNamer rustLocals) a)
          packed = RP.putValueFn <> "(&(" <> maybe place ($ place) toWire <> "), " <> RP.schemaRef sid <> ")"
          decl = "let" <+> argVar <> "_own = ::rustmorloc::Packet::new(" <> packed <> ");"
                   <+> "let" <+> argVar <> ": *const u8 =" <+> argVar <> "_own.as_ptr();"
      return (argVar, sid, [decl])
    _ -> return ((argNamer rustLocals) a, sid, [])

-- | Whether a manifold body places a function value in a container (a list,
-- tuple, record or optional whose type holds a function anywhere). A stored
-- closure is a trait object behind `Arc`, which must outlive every frame, so a
-- closure built in such a frame must own its captures ('capInit'). A
-- nested manifold's containers count too, which only over-clones.


-- | The closure manifolds whose value reaches a sourced function-typed
-- parameter DIRECTLY, and nothing else.
--
-- That position is the only consumer in generated Rust which accepts a plain
-- function: a record field, a list or tuple element, another closure's
-- capture, and a manifold's return are all rendered as the trait object, so a
-- function value reaching any of them must be able to BE one. A closure whose
-- value reaches only this position therefore needs no trait object, and a
-- stateless one needs no allocation either.
--
-- Occurrence is counted rather than assumed: a manifold reaching this position
-- once and a record field elsewhere must take the general form, so a name is
-- kept only if EVERY occurrence of it is such an argument.
thinSinkNames :: SrcFacts -> [SerialManifold] -> Set.Set Text
thinSinkNames facts es = Set.filter occursOnlyHere sites
  where
    sites = Set.unions (map (runIdentity . foldWithSerialManifoldM ops) es)

    -- A name is kept only if the whole pool builds that closure exactly once.
    -- Anything built more than once may reach a second consumer, and the two
    -- occurrences cannot take different forms.
    occursOnlyHere n = Map.findWithDefault (0 :: Int) n allCounts == 1
    allCounts =
      Map.fromListWith (+)
        [ (render (RP.rustManifoldName i), 1)
        | sm <- es
        , NativeManifoldM i _ _ form _ <- collectClosureManifolds sm
        , isClosureForm form
        ]

    ops :: FoldWithManifoldM Identity (Set.Set Text) (Set.Set Text) (Set.Set Text) (Set.Set Text) (Set.Set Text) (Set.Set Text)
    ops =
      FoldWithManifoldM
        { opFoldWithSerialManifoldM = \_ full -> return (foldlSM Set.union Set.empty full)
        , opFoldWithNativeManifoldM = \_ full -> return (foldlNM Set.union Set.empty full)
        , opFoldWithSerialExprM = \_ node -> return (foldlSE Set.union Set.empty node)
        , opFoldWithNativeExprM = \orig node -> return (Set.union (atSite orig) (foldlNE Set.union Set.empty node))
        , opFoldWithSerialArgM = \_ node -> return (foldlSA Set.union Set.empty node)
        , opFoldWithNativeArgM = \_ node -> return (foldlNA Set.union Set.empty node)
        }

    -- Only the first call group is passed to the sourced function itself;
    -- a later group is applied to the function value it returned.
    atSite (AppExeN _ (SrcCallP _ src) args) =
      let firstGroup = case provideClosure src (indexed args) of
            (g : _) -> g
            [] -> []
       in Set.fromList
            [ render (RP.rustManifoldName i)
            | (k, NativeArgManifold (NativeManifoldM i _ _ form _)) <- firstGroup
            , isClosureForm form
            , funParamAt src k
            ]
    atSite _ = Set.empty

    funParamAt src k = case Map.lookup (srcKey src) (sfTypeVars facts) of
      Just bs | k < length bs -> snd (bs !! k)
      _ -> False

-- | The closure manifolds emitted as a plain closure ('thinDoc', 'sinkDoc'):
-- those in @sinks@ ('thinSinkNames') that have no stage entry and are not
-- the function a partial application applies (both of those take the staged
-- form). One predicate decides the form and keeps the
-- closure out of the crossing table, so the two cannot disagree.
thinClosures ::
  Set.Set Text ->
  Map.Map Int StageEntry ->
  Set.Set Text ->
  [SerialManifold] ->
  RustM (Set.Set Text)
thinClosures sinks stageTable heads es =
  Set.fromList . catMaybes <$> mapM one (concatMap collectClosureManifolds es)
  where
    one nm@(NativeManifoldM i _ _ form _)
      | Set.member name sinks
      , not (Map.member i stageTable) = do
          let bnds = [t | Arg _ t <- manifoldBound form]
              out = case typeFof nm of
                FunF _ o -> o
                o -> o
          sig <- render <$> rustStoredType (typeMof (FunF bnds out))
          return (if Set.member sig heads then Nothing else Just name)
      | otherwise = return Nothing
      where
        name = render (RP.rustManifoldName i)

-- | The spec's @owner(e, Gamma)@ as a PURE function: the ownership of a
-- native expression given the handle types and which parts may be lent. A
-- read is held as its transfer says; a getter of a borrowed value is a
-- place; a constructor field or list element lent where it lies
-- ('projectionRead') is a reference (OWN-6); everything else is an owned
-- value.
ownerPure :: Set.Set TVar -> (NativeExpr -> Bool) -> NativeExpr -> IOwnership
ownerPure _ _ e | Just (t, o, _) <- argBaseRead e = rustReadOwnership (Native t) o
ownerPure h l (ReturnN e) = ownerPure h l e
ownerPure h l (NativeLetBN _ _ _ e) = ownerPure h l e
ownerPure h l (SerialLetN _ _ e) = ownerPure h l e
ownerPure h l (CoerceN (CoerceNewtype _ _) _ e) = ownerPure h l e
-- a getter of several fields builds a value ('Projection.placeOf')
ownerPure _ _ (PatN _ (PatGet sel [] _))
  | not (selectorHasBracket sel), (_ : _ : _) <- ungroup sel = Owned
-- GEN-1: a getter that reads into a handle is a place, unless it takes
-- fields at the handle's last use ('rustTakeGetterWith').
ownerPure h l (PatN _ (PatGet sel [] recv))
  | any (readsHandle h (nativeArgTypeF recv)) (ungroup sel) =
      if takesFromHandle h (nativeArgTypeF recv) sel && argOwnerPure h l recv == Owned
        then Owned
        else BorrowedPlace
ownerPure h l (PatN _ (PatGet _ [] recv)) =
  case argOwnerPure h l recv of
    Owned -> Owned
    _ -> BorrowedPlace
ownerPure _ l e@(IntrinsicN _ IntrCtorField _ _) | projectionRead l e == FieldBorrow = BorrowedRef
ownerPure _ l e@(IntrinsicN _ IntrListElem _ _) | projectionRead l e == FieldBorrow = BorrowedRef
ownerPure _ _ _ = Owned

-- | Ownership of an argument's value. An expression argument is read in the
-- current scope (@Gamma@, @Shared@); a manifold argument renders as a CALL that
-- materializes an owned value (a manifold's return type is always the owned @T@,
-- and the return sink clones a borrowed body -- see 'ReturnN_'), so it is 'Owned'
-- regardless of the sub-manifold body's internal ownership.
argOwnerPure :: Set.Set TVar -> (NativeExpr -> Bool) -> NativeArg -> IOwnership
argOwnerPure h l (NativeArgExpr e) = ownerPure h l e
argOwnerPure _ _ (NativeArgManifold _) = Owned

-- | How a read of a value of a type is printed, given its transfer: a
-- move gives an owned value; a lend reads a reference; a copy reads a
-- place, except that a copy of a 'Copy' value is the value itself.
rustReadOwnership :: HasCallStack => TypeM -> Transfer -> IOwnership
rustReadOwnership t o = case transferOrFail "Rust" o of
  TMove -> Owned
  TLend -> BorrowedRef
  _
    | Native tf <- t, rustIsCopy tf -> Owned
    | otherwise -> BorrowedPlace

-- | A read of parameter @i@ of the manifold being lowered that only reads
-- it, as the manifold holds it (OWN-12).
rustParamOwnership :: HasCallStack => Int -> RustM IOwnership
rustParamOwnership i = do
  hs <- asks oeHoldings
  return $ case holdingOf hs i of
    Just HRef -> BorrowedRef
    Just HValue -> BorrowedPlace
    Nothing -> error (T.unpack (render (MM.compilerBugMsg callStack ("Rust parameter n" <> pretty i <+> "is not held one way by the manifold that reads it"))))

rustOwnership :: NativeExpr -> RustM IOwnership
rustOwnership e = do
  h <- CMS.gets rsHandles
  cscope <- CMS.gets rsCScope
  return (ownerPure h (lendable (rustCaps cscope)) e)

-- | Whether a getter path, on a value of the given type, reads a field of a
-- handle.
readsHandle :: Set.Set TVar -> TypeF -> [Either Int Text] -> Bool
readsHandle handles t path = not (Set.null handles) && (isHandleType handles t || throughHandle handles t path)

-- | Adapt an expression to an owned value at an owned sink (a container element,
-- a return, a let RHS, a by-value parameter): clone a borrowed non-'Copy' value,
-- dereference a borrowed 'Copy' reference, read a 'Copy' place as-is.
rustOwn :: IOwnership -> TypeF -> MDoc -> MDoc
rustOwn Owned _ x = x
rustOwn BorrowedRef tf x
  | rustIsCopy tf = "*" <> x
  | otherwise = x <> ".clone()"
rustOwn BorrowedPlace tf x
  | rustIsCopy tf = x
  | otherwise = x <> ".clone()"

-- | The Ok and Err callbacks of a Try ('lcTryArms').
rustTryArms :: Maybe MDoc -> (MDoc -> MDoc) -> (MDoc -> MDoc) -> (MDoc, MDoc)
rustTryArms _ okWrap errWrap = ("|mlcTryV|" <+> okWrap "mlcTryV", "|mlcTryM|" <+> errWrap "mlcTryM")

-- | RUST-5: an argument of a sourced function, given when it is owned here
-- and lent otherwise, so the callee's parameter type picks a move, a borrow
-- or a copy.
rustPass :: IOwnership -> MDoc -> MDoc
rustPass Owned x = "::rustmorloc::give(&mut ::std::option::Option::Some(" <> x <> "))"
rustPass BorrowedRef x = "::rustmorloc::lend(" <> x <> ")"
rustPass BorrowedPlace x = "::rustmorloc::lend(&(" <> x <> "))"

-- | Whether a type is a 64-bit integer in Rust (False), or a list of one
-- (True).
wide64 :: TypeF -> Maybe Bool
wide64 t = case t of
  VarF (FV _ (CV cv)) | cv `elem` ["u64", "i64"] -> Just False
  AppF _ (tyArgs -> [a]) | wide64 a == Just False -> Just True
  _ -> Nothing

-- | RUST-6: 'rustPass' for a parameter declared as a list of 64-bit integers.
rustPassNumbers :: IOwnership -> MDoc -> MDoc
rustPassNumbers Owned x = "::rustmorloc::give_numbers(&mut ::std::option::Option::Some(" <> x <> "))"
rustPassNumbers BorrowedRef x = "::rustmorloc::lend_numbers(" <> x <> ")"
rustPassNumbers BorrowedPlace x = "::rustmorloc::lend_numbers(&(" <> x <> "))"

-- | What a source function returns, as morloc's type of it (RUST-6, RUST-7).
rustSourcedResult :: SrcFacts -> Source -> TypeF -> MDoc -> MDoc
rustSourcedResult facts src t x
  | maybe False snd (Map.lookup (srcKey src) (sfNums facts)), Just t' <- number = "::rustmorloc::returned::<" <> t' <> ", _>" <> parens x
  | isJust (triedOk t) = "crate::MlcTried::tried" <> parens x
  | otherwise = x
  where
    number = case t of
      OptionalF u | Just n <- scalar u -> Just ("::std::option::Option<" <> n <> ">")
      AppF _ (tyArgs -> [u]) | Just n <- scalar u -> Just ("::std::vec::Vec<" <> n <> ">")
      _ -> scalar t
    scalar u = case u of
      VarF (FV _ (CV cv)) | wide64 u == Just False -> Just (pretty cv)
      _ -> Nothing

-- | A source function called as a fold's step or combine, with the
-- accumulator given and the second argument held as told (OWN-7, RUST-5).
rustFoldCall :: SrcFacts -> MDoc -> Source -> [TypeF] -> TypeF -> (IOwnership, MDoc) -> (IOwnership, MDoc) -> MDoc
rustFoldCall facts f src ts t a b = rustSourcedResult facts src t (f <> tupled (zipWith3Same pass flags ts [a, b]))
  where
    flags = maybe (map (const False) ts) fst (Map.lookup (srcKey src) (sfNums facts))
    pass isNum tf (own, x)
      | isNum, Just False <- wide64 tf = "::rustmorloc::pass_number" <> parens (if own == Owned then x else "*" <> x)
      | isNum, Just True <- wide64 tf = rustPassNumbers own x
      | otherwise = rustPass own x

-- | The type of the value in a @Try Str a@.
triedOk :: TypeF -> Maybe TypeF
triedOk t = case t of
  VariantF (FV (TV v) _) _ arms
    | T.takeWhileEnd (/= '.') v == unTVar BT.tryVar
    , Just [VarF (FV e _)] <- lookup BT.tryErrCtor arms
    , e == BT.str
    , Just [a] <- lookup BT.tryOkCtor arms -> Just a
  _ -> Nothing

-- | RUST-7: how the results of source functions declared @Try Str a@ become
-- morloc's type, one conversion per type the pool's source calls return.
generateTried :: [SerialManifold] -> RustM [MDoc]
generateTried es = do
  impls <- concat <$> mapM conversions (nubOrd (concatMap (runIdentity . foldWithSerialManifoldM fm) es))
  return $
    [ vsep
        [ "trait MlcTried {"
        , indent 4 (vsep ["type Out;", "fn tried(self) -> Self::Out;"])
        , "}"
        ]
    | not (null impls)
    ] <> Map.elems (Map.fromList impls)
  where
    fm = defaultValue {opFoldWithNativeExprM = ne, opFoldWithSerialExprM = se}
    ne full e = return $ foldlNE (<>) (returnedBy full) e
    se _ e = return $ foldlSE (<>) [] e
    returnedBy full = [t | t <- [typeFof full, result (typeFof full)], isJust (triedOk t)]
    result t = case t of
      FunF _ r -> result r
      _ -> t

    conversions t = case triedOk t of
      Nothing -> return []
      Just a -> do
        ty <- rustTypeOf t
        ok <- rustFieldType a
        let sized = [(if n == "u64" then "usize" else "isize", n) | VarF (FV _ (CV n)) <- [a], wide64 a == Just False] :: [(Text, Text)]
        return $
          (render ty, impl ty ty "self")
            : [ (render held, impl held ty (vsep
                  [ "match self {"
                  , indent 4 (vsep
                      [ "::std::result::Result::Ok(v) => <" <> ty <> ">::Ok((" <> v <> ",).into()),"
                      , "::std::result::Result::Err(e) => <" <> ty <> ">::Err((e,).into()),"
                      ])
                  , "}"
                  ]))
              | (form, v) <- (ok, "v") : [(pretty n, "v as " <> pretty to) | (n, to) <- sized]
              , let held = "::std::result::Result<" <> form <> ", ::std::string::String>"
              ]

    impl self out body =
      vsep
        [ "impl MlcTried for" <+> self <+> "{"
        , indent 4 (vsep ["type Out =" <+> out <> ";", "#[inline]", "fn tried(self) -> Self::Out {", indent 4 body, "}"])
        , "}"
        ]

-- | RUST-5: 'rustPass' for a parameter declared as a list, which the callee
-- takes as a slice or a vector, never as a reference to a vector.
rustPassList :: IOwnership -> MDoc -> MDoc
rustPassList Owned x = "::rustmorloc::give_list(&mut ::std::option::Option::Some(" <> x <> "))"
rustPassList BorrowedRef x = "::rustmorloc::lend_list(" <> x <> ")"
rustPassList BorrowedPlace x = "::rustmorloc::lend_list(&(" <> x <> "))"

-- | Adapt an expression to a shared reference at a reference sink (a @&T@
-- parameter or a closure application): an owned value or a borrowed place is
-- borrowed; a value that is already a reference is forwarded unchanged.
rustRef :: IOwnership -> MDoc -> MDoc
rustRef BorrowedRef x = x
rustRef _ x = "&(" <> x <> ")"

-- | Adapt an expression to a place whose address a read-only sink takes
-- (@&(x)@): a borrowed reference is dereferenced, so the sink reborrows the
-- value instead of referencing the reference or cloning it.
rustReadPlace :: IOwnership -> MDoc -> MDoc
rustReadPlace BorrowedRef x = "(*" <> x <> ")"
rustReadPlace _ x = x


-- | A Rust tuple: the unit, a ONE-tuple (which needs the trailing comma --
-- @(x)@ is a parenthesized value, not a tuple, and its fields do not exist),
-- or the ordinary form. Used for both the capture tuple's type and its value.
rustTuple :: [MDoc] -> MDoc
rustTuple [] = "()"
rustTuple [x] = "(" <> x <> ",)"
rustTuple xs = tupled xs

-- | Build a function value: the one construction site, and the only place
-- that decides a function value's form.
--
-- The captured context is gathered into one tuple, held in an 'Arc' when a
-- staged closure's stage entry reads it too (OWN-3), so no generated
-- signature needs a lifetime. Both the call and the origin builder are
-- NON-CAPTURING closures over that tuple, so each is a plain function
-- pointer.
--
-- A closure that can cross is registered (STATE-4) and builds its origin on
-- first reify. A closure whose manifold has no dispatch entry cannot be
-- called back into, so it is built unregistered and reifying it fails by
-- name rather than by fabricating an identity.
rustClosureWrapper :: Int -> MDoc -> TypeM -> MDoc -> [(Arg TypeM, Transfer)] -> [Arg TypeM] -> RustM MDoc
rustClosureWrapper mid sig sigType mname ctxOwned boundArgs = do
  let ctxArgs = map fst ctxOwned
  -- the owned type of each capture, naming the tuple the fn pointers read
  capTypes <- mapM (\(Arg _ t) -> captureType t) ctxArgs
  boundTyped <- mapM (\a@(Arg _ t) -> do
                        base <- closureParamType t
                        return ((argNamer rustLocals) a <> ":" <+> base)) boundArgs
  capInits <- mapM (\(a, o) -> capInit o a) ctxOwned
  let n = length boundArgs
      capsT = rustTuple capTypes
      -- Whether the callee takes this capture by reference is the same
      -- question 'rustArgIsRef' answers for a manifold parameter, because
      -- that IS the parameter it is being passed to.
      capRef i (Arg _ t) = captureArg t ("__morloc_c." <> pretty (i :: Int))
      callArgs = mapIndexed capRef ctxArgs
                   <> [rustBridgeArg t ((argNamer rustLocals) a) | a@(Arg _ t) <- boundArgs]
      callFn ct =
        "|__morloc_c: &" <> ct <> hcat [", " <> b | b <- boundTyped] <> "|"
          <+> "unsafe {" <+> mname <> tupled callArgs <+> "}"
  reifyInfo <- CMS.gets rsReifyInfo
  (ctor, mkArgs) <- case Map.lookup mid reifyInfo of
    -- no dispatch entry: nothing can call back into this closure
    Nothing -> return ("::rustmorloc::local" <> pretty n, const [])
    Just (_, capWire, _)
      -- The capture list the dispatch wrapper decodes and the one the closure
      -- carries are built from different projections of the manifold form; a
      -- length disagreement would pair a capture's value with another's
      -- schema, so it is a compiler bug rather than something to truncate.
      | length capWire /= length ctxArgs ->
          error $
            "Rust: closure " <> show mid <> " captures " <> show (length ctxArgs)
              <> " values but " <> show (length capWire) <> " wire forms are registered"
      | otherwise -> do
          let capExpr i (sid, ast) = do
                reify <- reifyInPlace ast
                let fld = "__morloc_c." <> pretty i
                return ("unsafe { ::rustmorloc::reify_capture(&" <> maybe fld ($ fld) reify <> ", " <> RP.schemaRef sid <> ") }")
          capExprs <- mapIndexedM capExpr capWire
          let mkFn ct =
                "|__morloc_c: &" <> ct <> "|"
                  <+> "(\"rust\".to_string(), " <> pretty mid <> "i64, vec!["
                  <> hcat (punctuate ", " capExprs) <> "])"
          return ("::rustmorloc::crossing" <> pretty n, \ct -> [mkFn ct])
  let ctorArgsFor ct = ["__morloc_caps", callFn ct] <> mkArgs ct
      ctorArgs = ctorArgsFor capsT
      boxedDoc =
        vsep
          [ "{"
          , indent 4 $
              vsep
                [ "let __morloc_caps:" <+> capsT <+> "=" <+> rustTuple capInits <> ";"
                , ctor <> tupled ctorArgs
                ]
          , "}"
          ]
      -- A closure that captures nothing and is passed straight to a sourced
      -- function's callback parameter is a plain function, and a plain
      -- function is a POINTER: the callee monomorphizes over a compile-time
      -- constant instead of loading a vtable.
      --
      -- Choosing this form or 'sinkDoc' wrongly cannot miscompile: every
      -- position that needs a stored value renders as `Arc<dyn Fn>`, which
      -- neither satisfies, so a bad choice is a type error in the generated
      -- Rust rather than a wrong answer at run time.
      thinDoc =
        "::rustmorloc::fn_ptr" <> pretty n
          <> parens ("|" <> hcat (punctuate ", " boundTyped) <> "|"
                       <+> "unsafe {" <+> mname <> tupled callArgs <+> "}")
      -- A closure that captures and is passed straight to a sourced
      -- function's callback parameter cannot cross either, so it is a
      -- concrete `move` closure over its captures: no allocation, and the
      -- callee can inline it.
      sinkDoc =
        vsep
          [ "{"
          , indent 4 $
              vsep
                [ "let __morloc_c:" <+> capsT <+> "=" <+> rustTuple capInits <> ";"
                , "move |" <> hcat (punctuate ", " boundTyped) <> "|"
                    <+> "unsafe {" <+> mname <> tupled callArgs <+> "}"
                ]
          , "}"
          ]
  thin <- CMS.gets rsThinClosures
  stageTable <- CMS.gets rsStageTable
  heads <- CMS.gets rsPapplyHeads
  let stage = Map.lookup mid stageTable
      bndWire = case Map.lookup mid reifyInfo of
        Just (_, _, ws) -> Just ws
        Nothing -> Nothing
  case stage of
    Just (StageEntry nctx k smid)
      | nctx /= length ctxArgs ->
          error $ "Rust: staged closure " <> show (render mname) <> " captures " <> show (length ctxArgs)
            <> " values but its stage entry takes " <> show nctx
      | otherwise -> stagedDoc (Just (k, smid)) bndWire capsT capInits ctorArgsFor ctor
    Nothing
      | isJust bndWire && Set.member (render sig) heads ->
          stagedDoc Nothing bndWire capsT capInits ctorArgsFor ctor
      | Set.member (render mname) thin -> return (if null ctxArgs then thinDoc else sinkDoc)
      | otherwise -> return boxedDoc
  where
    -- The function value, wrapped so that each application to its first
    -- argument (see '::rustmorloc::apply1_N') is the one morloc means: a
    -- staged closure runs its stage entry once it has the arguments before
    -- the stage point; a closure that can cross keeps its origin, with each
    -- argument appended to its captured values.
    stagedDoc stage bndWire capsT capInits ctorArgsFor ctor = do
      bts <- mapM (\(Arg _ t) -> rustStoredType t) boundArgs
      resT <- case sigType of
        Function _ o -> rustStoredType o
        o -> rustStoredType o
      wires <- case bndWire of
        Nothing -> return (map (const "None") boundArgs)
        Just ws -> sequence
          [ do
              toWire <- reifyInPlace ast
              let v = maybe "__morloc_v" (\f -> "&" <> parens (f "__morloc_v")) toWire
              return $ "Some((|__morloc_v: &" <> bt <> "| unsafe { ::rustmorloc::reify_capture(" <> v <> ", " <> RP.schemaRef sid <> ") }) as fn(&" <> bt <> ") -> Vec<u8>)"
          | ((sid, ast), bt) <- zipSame ws bts ]
      let n = length boundArgs
          shared = isJust stage && not (null capInits)
          heldT = if shared then "::std::sync::Arc<" <> capsT <> ">" else capsT
          held x = if shared then "::std::sync::Arc::new(" <> x <> ")" else x
          stagedArgs = ctorArgsFor heldT
          dynT ts = rustFnValueType ts resT
          capRefS i (Arg _ t) = captureArg t ("__morloc_sc." <> pretty (i :: Int))
          -- HOST-8: the arguments before the stage point are held in 'Arc's.
          stageCall smid kk =
            let held' j = if j + 1 == kk then "__morloc_xr" else "&*__morloc_x" <> pretty j
                args = mapIndexed capRefS (map fst ctxOwned)
                         <> [rustBridgeArg t (held' j) | (j, Arg _ t) <- indexed (take kk boundArgs)]
             in "unsafe {" <+> RP.rustManifoldName smid <> tupled args <+> "}"
          level i fv
            | i >= n = fv
            | otherwise =
                let bt = bts !! i
                    carries = case stage of
                      Just (kk, _) -> i + 1 < kk
                      Nothing -> False
                    holds =
                      if carries
                        then
                          ["let __morloc_sc = __morloc_sc.clone();"]
                            <> ["let __morloc_x" <> pretty j <> " = __morloc_x" <> pretty j <> ".clone();" | j <- [0 .. i - 1]]
                            <> ["let __morloc_x" <> pretty i <> ": ::std::sync::Arc<" <> bt <> "> = ::std::sync::Arc::new(__morloc_xr.clone());"]
                        else []
                    restTs = drop (i + 1) bts
                    restArgs = ["__morloc_a" <> pretty j | j <- [i + 1 .. n - 1]]
                    -- with no wire form, the next level's function applies the held 'Arc'
                    flat
                      | carries && isNothing bndWire =
                          "let __morloc_g:" <+> dynT restTs <+> "= { let __morloc_f = __morloc_fc.clone(); let __morloc_h = __morloc_x" <> pretty i <> ".clone();"
                            <+> "::std::sync::Arc::new(move |" <> hcat (punctuate ", " [a <> ": &" <> t | (a, t) <- zipSame restArgs restTs]) <> "|"
                            <+> "__morloc_f" <> tupled ("&*__morloc_h" : restArgs) <> ") };"
                      | otherwise =
                          "let __morloc_g = ::rustmorloc::pap" <> pretty (n - i) <> "(&__morloc_fc, __morloc_xr, " <> (wires !! i) <> ");"
                    rest = case stage of
                      Just (kk, smid) | i + 1 == kk -> stageCall smid kk
                      _ -> vsep [flat, level (i + 1) "__morloc_g"]
                 in vsep
                      [ "{"
                      , indent 4 $ vsep
                          [ "let __morloc_fc = " <> fv <> ".clone();"
                          , "::rustmorloc::staged" <> pretty (n - i) <> "(__morloc_fc.clone(), ::std::sync::Arc::new(move |__morloc_xr: &" <> bt <> "| -> " <> dynT (drop (i + 1) bts) <> " {"
                          , indent 4 (vsep (holds <> [rest]))
                          , "}))"
                          ]
                      , "}"
                      ]
      return $
        vsep
          [ "{"
          , indent 4 $
              vsep
                ( [ "let __morloc_caps:" <+> heldT <+> "=" <+> held (rustTuple capInits) <> ";" ]
                    <> ["let __morloc_sc = __morloc_caps.clone();" | isJust stage]
                    <> [ "let __f0 =" <+> ctor <> tupled stagedArgs <> ";"
                       , level 0 "__f0"
                       ]
                )
          , "}"
          ]

-- | The type of a capture in the tuple a closure owns: a packet is held as
-- a '::rustmorloc::PacketRef' (STATE-3), anything else as its stored type.
captureType :: TypeM -> RustM MDoc
captureType t
  | isPacketCapture t = return "::rustmorloc::PacketRef"
  | otherwise = rustStoredType t

-- | A capture read out of the tuple as the argument of the manifold call.
captureArg :: TypeM -> MDoc -> MDoc
captureArg t fld
  | isPacketCapture t = fld <> ".get()"
  | rustArgIsRef t = "&" <> fld
  | otherwise = fld

isPacketCapture :: TypeM -> Bool
isPacketCapture (Serial _) = True
isPacketCapture Passthrough = True
isPacketCapture _ = False

-- | One captured value of the tuple the closure owns (OWN-3).
capInit :: Transfer -> Arg TypeM -> RustM MDoc
capInit o a@(Arg i t) = do
  phs <- asks oeParentHoldings
  let name = (argNamer rustLocals) a
      deref = if holdingOf phs i == Just HRef then "(*" <> name <> ")" else name
  -- A capture the closure owns: a value that is passed by reference must be
  -- cloned out of the frame ('Arc' clone for a function value, which is what
  -- `.clone()` on an `Arc` already is), a 'Copy' scalar is taken as it is, and
  -- a packet pointer is wrapped ('captureType').
  return $
    if isPacketCapture t
      then "::rustmorloc::PacketRef::new(" <> name <> ")"
      else if rustArgIsRef t && not (captureTakes "Rust" t o) then deref <> ".clone()" else deref

-- | How a proxy hands one of its arguments to the wire: a value is put as it
-- is; a closure is reified first (its wire form is its origin tuple).
closureArgPush :: Int -> SerialAST -> Int -> RustM MDoc
closureArgPush i ast sid = do
  toWire <- reifyInPlace ast
  let a = "__a" <> pretty i
      v = maybe a (\f -> "&" <> parens (f a)) toWire
  -- The packet belongs to this application alone: its owner releases it
  -- when the proxy body ends, after the result has been read.
  return $ "let __morloc_own" <> pretty i <> " = ::rustmorloc::Packet::new(" <> RP.putValueFn <> "(" <> v <> ", " <> RP.schemaRef sid <> "));"
    <+> "__morloc_pkts.push(__morloc_own" <> pretty i <> ".as_ptr());"

-- | Decoded straight into its native type, as the shared engine leaves it.
rustIsLeaf :: SerialAST -> Bool
rustIsLeaf s = isSerializable s && not (rustDivertsClosure s)

-- | The Rust type of a value as it crosses. What is decoded straight into
-- its type is that type; a record rebuilt field by field is a tuple of its
-- fields' crossing types, since the record's own form names its native
-- fields (as in C++). The runtime's tuple codec takes at most 8 slots.
rustRawType :: SerialAST -> RustM MDoc
rustRawType s
  | rustIsLeaf s = rustTypeOf (unpackedAsTypeF (wireSerialAstToType rustClosureWireLeaf s))
rustRawType (SerialObject _ _ (FV gv _) _ rs) = do
  when (length rs > 8) $
    CMS.modify $ \st -> st {rsErrors = ("the record " <> unTVar gv <> " is rebuilt field by field where it crosses in Rust, which takes at most 8 fields; it has "
      <> T.pack (show (length rs))) : rsErrors st}
  ds <- mapM (rustRawType . snd) rs
  return $ case ds of
    [d] -> "(" <> d <> ",)"
    _ -> tupled ds
rustRawType (SerialPack _ (_, s)) = rustRawType s
rustRawType (SerialList _ _ v d e) = do
  inner <- rustRawType e
  rustTypeOf (AppF (VarF v) (maybe [] (pure . KiA) d ++ [TyA (rawTypeF inner)]))
rustRawType (SerialTuple _ v es) = do
  inners <- mapM rustRawType es
  rustTypeOf (AppF (VarF v) (map (TyA . rawTypeF) inners))
rustRawType (SerialOptional _ e) = do
  inner <- rustRawType e
  return $ "::std::option::Option<" <> inner <> ">"
rustRawType s = rustTypeOf (unpackedAsTypeF (wireSerialAstToType rustClosureWireLeaf s))

-- | An already rendered Rust type, as a type to render inside another.
rawTypeF :: MDoc -> TypeF
rawTypeF d = VarF (FV (TV "raw") (CV (render d)))

-- | How a proxy reads the result of its call off the wire: a value is got
-- as it is; a closure arrives as its origin tuple and is reflected into a
-- proxy of its own, so a closure may return a closure across pools.
closureResultRead :: SerialAST -> MDoc -> Int -> RustM MDoc
closureResultRead out call sid = do
  fromWire <- reflectInPlace out
  wireT <- rustRawType out
  let got = "::rustmorloc::get_value::<" <> wireT <> ">(" <> call <> ", " <> RP.schemaRef sid <> ")"
  return $ maybe got ($ got) fromWire

-- | Where a value differs between the form a pool holds and the form it
-- travels as. A value's wire form is a function of its 'SerialAST' and of
-- nothing else -- not of its 'TypeM', not of its rendered signature, not of
-- its arity -- so both ends of the wire are rendered from this one traversal
-- and cannot desynchronize.
--
-- Two node kinds differ. A CLOSURE travels as the manifold to call back into
-- plus its captured environment. A custom-PACKED type travels as whatever its
-- packer unpacks it to, which is why a packed node carries the path of the
-- form beneath it as well.
data WirePath
  = AtClosure SerialAST
  | AtPack TypePacker (Maybe WirePath)
  | OverList WirePath
  | OverOpt WirePath
  | OverTuple [Maybe WirePath]

-- | The positions of a wire form that differ from the native value, or
-- 'Nothing' where the two coincide. A record is 'Nothing': it marshals
-- through its own generated impl, which handles its own fields.
-- Each closure on the path is closed, so its signature renders on its own.
wirePath :: SerialAST -> Maybe WirePath
wirePath = openWirePath . closeClosures

-- | The same positions, with each closure as the tree has it. Closing does
-- not change which positions differ.
openWirePath :: SerialAST -> Maybe WirePath
openWirePath ast@(SerialClosure _ _) = Just (AtClosure ast)
openWirePath (SerialPack _ (p, inner)) = Just (AtPack p (openWirePath inner))
openWirePath (SerialList _ _ _ _ inner) = OverList <$> openWirePath inner
openWirePath (SerialOptional _ inner) = OverOpt <$> openWirePath inner
openWirePath (SerialTuple _ _ ss)
  | all isNothing ps = Nothing
  | otherwise = Just (OverTuple ps)
  where
    ps = map openWirePath ss
openWirePath _ = Nothing

-- | Whether a path holds a closure. Routing an aggregate through the
-- structural reify/reflect is a question about CLOSURES only -- the generic
-- codec handles a packer perfectly well on its own -- so it is answered from
-- the one traversal rather than by a second one that could drift from it.
pathHasClosure :: WirePath -> Bool
pathHasClosure (AtClosure _) = True
pathHasClosure (AtPack _ inner) = maybe False pathHasClosure inner
pathHasClosure (OverList p) = pathHasClosure p
pathHasClosure (OverOpt p) = pathHasClosure p
pathHasClosure (OverTuple ps) = any (maybe False pathHasClosure) ps

rustForkChecked :: MDoc -> MDoc
rustForkChecked x = "({ let _mlc_fork = ::rustmorloc::ForkGuard::new(); " <> x <> " })"

-- | A call of a packer on a value that crosses between languages (FAIL-7).
rustCrossingCall :: MDoc -> MDoc -> MDoc
rustCrossingCall f x = "::rustmorloc::cross(|__morloc_x|" <+> f <> "(__morloc_x), " <> x <> ")"

-- | Rebuild a native value from its wire form: each origin becomes a proxy.
renderReflect :: WirePath -> RustM (MDoc -> MDoc)
renderReflect (AtClosure ast) = rustReflectClosureAssembler ast
-- The wire carries what the packer unpacks to, so rebuilding the native value
-- means rebuilding that form first and then packing it.
renderReflect (AtPack p inner) = do
  f <- maybe (return id) renderReflect inner
  facts <- CMS.gets rsSrcFacts
  let packer = pretty (rustSrcRef facts (val (typePackerForward p)))
      ref v = if rustIsCopy (typePackerUnpacked p) then v else "&" <> parens v
  return $ \v -> rustCrossingCall packer (ref (f v))
renderReflect (OverList p) = do
  f <- renderReflect p
  return $ \v -> v <> ".into_iter().map(|__morloc_e| " <> f "__morloc_e" <> ").collect::<Vec<_>>()"
renderReflect (OverOpt p) = do
  f <- renderReflect p
  return $ \v -> v <> ".map(|__morloc_e| " <> f "__morloc_e" <> ")"
-- The source expression is bound ONCE before the slots project out of it.
-- Substituting it per slot would re-evaluate it, and at a dispatch wrapper
-- that expression deserializes a packet: an n-slot tuple would be stitched
-- from n independent deserializations, each with its own shared-memory block
-- to track and free.
renderReflect (OverTuple ps) = do
  u <- getCounter
  fs <- mapM (traverse renderReflect) ps
  let t = "__morloc_tup" <> pretty u
  return $ \v ->
    "{ let" <+> t <+> "=" <+> v <> ";"
      <+> tupled [maybe (slot t j) ($ slot t j) mf | (j, mf) <- indexed fs]
      <+> "}"
  where
    slot v j = v <> "." <> pretty j

-- | The dual: reduce a native value to its wire form by reifying each
-- closure to its origin. Clause for clause the inverse of 'renderReflect',
-- because both are driven by the same 'WirePath'.
renderReify :: WirePath -> RustM (MDoc -> MDoc)
renderReify (AtClosure (SerialClosure _ _)) =
  return $ \v -> "::rustmorloc::require_origin(::rustmorloc::reify(&" <> parens v <> "))"
renderReify (AtClosure _) = error "renderReify: a closure node is a SerialClosure"
-- The inverse: unpack to the form the wire carries, then reduce that.
renderReify (AtPack p inner) = do
  f <- maybe (return id) renderReify inner
  facts <- CMS.gets rsSrcFacts
  let unpacker = pretty (rustSrcRef facts (val (typePackerReverse p)))
      ref v = if rustIsCopy (typePackerPacked p) then v else "&" <> parens v
  return $ \v -> f (rustCrossingCall unpacker (ref v))
renderReify (OverList p) = do
  f <- renderReify p
  return $ \v -> v <> ".iter().map(|__morloc_e| " <> f "__morloc_e" <> ").collect::<Vec<_>>()"
renderReify (OverOpt p) = do
  f <- renderReify p
  return $ \v -> v <> ".as_ref().map(|__morloc_e| " <> f "__morloc_e" <> ")"
-- A slot that is not a closure is COPIED into the wire tuple. Projecting it
-- out by value would move it out of the shared reference the origin builder
-- holds, which a non-'Copy' slot does not allow; a closure slot is only
-- borrowed, so it projects directly.
renderReify (OverTuple ps) = do
  fs <- mapM (traverse renderReify) ps
  return $ \v ->
    tupled
      [ maybe (parens (slot v j) <> ".clone()") ($ slot v j) mf
      | (j, mf) <- indexed fs
      ]
  where
    slot v j = v <> "." <> pretty j

reflectInPlace :: SerialAST -> RustM (Maybe (MDoc -> MDoc))
reflectInPlace = traverse renderReflect . wirePath

reifyInPlace :: SerialAST -> RustM (Maybe (MDoc -> MDoc))
reifyInPlace = traverse renderReify . wirePath

-- | Reflect an incoming closure wire tuple into a native function value.
-- Shares the origin-preserving assembler with the nested and record-field
-- reflects: one reflect, so a value crossing A -> B -> C calls back to A no
-- matter which position it arrived in.
rustReflectClosure :: MDoc -> SerialAST -> RustM MDoc
rustReflectClosure pkt ast@(SerialClosure _ _) = do
  tupSid <- rustSchemaId ast
  assemble <- rustReflectClosureAssembler ast
  return $ assemble ("::rustmorloc::get_value(" <> pkt <> ", " <> RP.schemaRef tupSid <> ")")
rustReflectClosure _ _ = error "rustReflectClosure: expected SerialClosure"

-- | Compute the schema-dependent pieces of an origin-preserving reflect ONCE
-- (in 'RustM', which the schema table needs), returning a PURE assembler that
-- maps a parsed-'ClosureOrigin' expression to the reflected @Arc<dyn Fn>@.
-- Reused by the nested-aggregate reflect ('rustReflectClosureParsed') and the
-- record-field reflect ('printRecordImpls' via 'generateRustStructs'), which
-- differ only in how the origin expression is obtained (an already-parsed tuple
-- vs a @FromVoidstar::read@ off the record's wire slot).
rustReflectClosureAssembler :: SerialAST -> RustM (MDoc -> MDoc)
rustReflectClosureAssembler (SerialClosure ins out) = do
  -- Applied to its first argument, the proxy is the proxy of the rest (see
  -- the C++ member's 'cppClosureProxyLambda').
  step <- case ins of
    [] -> return Nothing
    (a0 : rest) -> do
      a0T <- rustTypeOf (serialAstToNativeType a0)
      a0Sid <- rustSchemaId a0
      toWire <- reifyInPlace a0
      restSid <- rustSchemaId (SerialClosure rest out)
      restArgTs <- mapM (rustTypeOf . serialAstToNativeType) rest
      restResT <- rustTypeOf (serialAstToNativeType out)
      restAssemble <- rustReflectClosureAssembler (SerialClosure rest out)
      let v = maybe "__morloc_x" (\f -> "&" <> parens (f "__morloc_x")) toWire
          restDyn = rustFnValueType restArgTs restResT
      return . Just $
        vsep
          [ "::std::sync::Arc::new(move |__morloc_x: &" <> a0T <> "| -> " <> restDyn <> " {"
          , indent 4 $ vsep
              [ "let mut __morloc_o: ::rustmorloc::ClosureOrigin = __morloc_clo_s.clone();"
              , "__morloc_o.2.push(unsafe { ::rustmorloc::reify_capture(" <> v <> ", " <> RP.schemaRef a0Sid <> ") });"
              , "if let Some((__morloc_n, __morloc_k, __morloc_s)) = crate::__morloc_stage_lookup(__morloc_o.1) {"
              , indent 4 $ vsep
                  [ "if __morloc_o.2.len() == __morloc_n + __morloc_k {"
                  , indent 4 $ vsep
                      [ "let __morloc_pkts: Vec<*const u8> = __morloc_o.2.iter().map(|__morloc_p| __morloc_p.as_ptr()).collect();"
                      , "__morloc_o = unsafe { ::rustmorloc::get_value(::rustmorloc::Packet::new(::rustmorloc::foreign_call(&::rustmorloc::pool_socket(&__morloc_o.0), __morloc_s as u32, &__morloc_pkts)).as_ptr(), " <> RP.schemaRef restSid <> ") };"
                      ]
                  , "}"
                  ]
              , "}"
              , restAssemble "__morloc_o"
              ]
          , "})"
          ]
  argTs <- mapM (rustTypeOf . serialAstToNativeType) ins
  resT <- rustTypeOf (serialAstToNativeType out)
  insSids <- mapM (\ast -> (,) ast <$> rustSchemaId ast) ins
  resSid <- rustSchemaId out
  resultDoc <- closureResultRead out "::rustmorloc::Packet::new(::rustmorloc::foreign_call(__morloc_sock, __morloc_c.1.1 as u32, &__morloc_pkts)).as_ptr()" resSid
  pushes <- sequence [closureArgPush i ast sid | (i, (ast, sid)) <- indexed insSids]
  let n = length ins
      params = ["__a" <> pretty i <> ": &" <> t | (i, t) <- indexed argTs]
      bodyDoc =
        vsep
          [ "let __morloc_sock = &__morloc_c.0;"
          , "let mut __morloc_pkts: Vec<*const u8> = Vec::with_capacity(__morloc_c.1.2.len() + " <> pretty n <> ");"
          , "__morloc_pkts.extend(__morloc_c.1.2.iter().map(|__morloc_p| __morloc_p.as_ptr()));"
          , vsep pushes
          , resultDoc
          ]
  return $ \tup ->
    vsep
      [ "{"
      , indent 4 $
          vsep
            ( [ "let __morloc_clo: ::rustmorloc::ClosureOrigin = " <> tup <> ";" ]
                <> ["let __morloc_clo_s = __morloc_clo.clone();" | isJust step]
                <> [ "let __morloc_caps = (::rustmorloc::pool_socket(&__morloc_clo.0), __morloc_clo.clone());"
                   , "let __morloc_p = ::rustmorloc::proxy" <> pretty n <> "("
                   , indent 4 $
                       vsep
                         [ "__morloc_caps,"
                         , "|__morloc_c: &(String, ::rustmorloc::ClosureOrigin)"
                             <> hcat [", " <> pr | pr <- params] <> "| -> " <> resT <> " { unsafe {"
                         , indent 4 bodyDoc
                         , "} },"
                         , "__morloc_clo,"
                         ]
                   , ");"
                   ]
                <> [ case step of
                       Just st -> "::rustmorloc::staged" <> pretty n <> "(__morloc_p, " <> st <> ")"
                       Nothing -> "__morloc_p"
                   ]
            )
      , "}"
      ]
rustReflectClosureAssembler _ = error "rustReflectClosureAssembler: expected SerialClosure"

-- | Reflect a closure NESTED in an aggregate: the enclosing get_value already
-- produced the wire tuple, so @tup@ is the parsed 'ClosureOrigin' (not a raw
-- packet). Build an origin-preserving @Arc<dyn Fn>@: the reflected value
-- is a proxy carrying the ORIGINAL origin, so a later reify (@reifyN@)
-- reproduces the producing pool (a re-cross A->B->C calls back to A, not B).
rustReflectClosureParsed :: MDoc -> SerialAST -> RustM MDoc
rustReflectClosureParsed tup s = ($ tup) <$> rustReflectClosureAssembler s

-- | Per sourced Rust function, the per-parameter "is generic over its
-- Copy-ness" mask from the DECLARED morloc signature. A bare @a@ is True, and
-- so is an optional or tuple holding one (@?a@, @(a, Int)@): whether it is
-- Copy depends on the instantiation, so host code can only take it by
-- reference. A concrete parameter (Int, Str, [a], record) is False. Read from 'stateSignatures'
-- (still live at codegen): a plain sourced function is 'Monomorphic' with its
-- type variables 'ForallU'-quantified; a typeclass method is 'Polymorphic',
-- whose per-instance 'termGeneral' has been monomorphized, so the class-level
-- signature + the instance's 'classVars' carry the real type variables.
buildSrcTypeVarMask :: MorlocMonad (Map.Map SrcKey [(Bool, Bool)])
buildSrcTypeVarMask = Map.fromList <$> fromSourceSignatures paramMask
  where
    paramMask scope qs t = case declaredFun scope t of
      FunT ps _ -> map (\a -> (isGenericSink scope qs a, isFunParam scope a)) ps
      _ -> []

    isGenericSink scope qs a = case expandT scope a of
      VarT v -> Set.member v qs
      OptionalT t -> isGenericSink scope qs t
      AppT (VarT (TV n)) ts | isTupleName n -> any (isGenericSink scope qs) (tyArgs ts)
      _ -> False

    -- A suspension is a function value of no arguments; the host takes it
    -- through the same trait as any other callable.
    isFunParam scope a = case expandT scope a of
      FunT _ _ -> True
      EffectT _ _ -> True
      _ -> False

-- | 'sfLists'.
buildSrcListMask :: MorlocMonad (Map.Map SrcKey [Bool])
buildSrcListMask = Map.fromList <$> fromSourceSignatures paramMask
  where
    paramMask scope _ t = case declaredFun scope t of
      FunT ps _ -> map (isList . expandT scope) ps
      _ -> []
    isList (AppT (VarT v) [_]) = v == BT.list
    isList _ = False

-- | 'sfNums'.
buildSrcNumMask :: MorlocMonad (Map.Map SrcKey ([Bool], Bool))
buildSrcNumMask = Map.fromList <$> fromSourceSignatures masks
  where
    masks scope _ t = case declaredFun scope t of
      FunT ps r -> (map (numbers scope) ps, result scope r)
      r -> ([], result scope r)
    result scope r = case expandT scope r of
      EffectT _ u -> result scope u
      OptionalT u -> isNumber (expandT scope u)
      u -> numbers scope u
    numbers scope t = case expandT scope t of
      AppT (VarT v) [TyA u] | v == BT.list -> isNumber (expandT scope u)
      u -> isNumber u
    isNumber t = t `elem` [VarT (TV "U64"), VarT (TV "I64")]

-- | 'sfMakers'.
buildSrcMakers :: MorlocMonad (Set.Set SrcKey)
buildSrcMakers = Set.fromList . map fst . filter snd <$> fromSourceSignatures (\scope _ t -> makes scope (result (declaredFun scope t)))
  where
    result (FunT _ r) = r
    result r = r
    makes scope r = case declaredFun scope r of
      EffectT _ u -> makes scope u
      FunT (_ : _) _ -> True
      _ -> False

-- | A value per sourced Rust function, from its declared signature, read
-- through the general scope, and the type variables it quantifies.
fromSourceSignatures :: (Scope -> Set.Set TVar -> Type -> a) -> MorlocMonad [(SrcKey, a)]
fromSourceSignatures f0 = do
  sigs <- Stubs.sourceSignatures
  scope <- MM.getGeneralScope
  return
    [ (srcKey src, f0 scope (Set.fromList (Stubs.ssVars s)) (Stubs.ssType s))
    | s <- sigs
    , let src = Stubs.ssSource s
    , srcLang src == rustLang
    ]

-- | What the Rust pool knows of its types, for spelling stubs (SRC-10).
rustStubNative :: RustState -> Stubs.StubNative
rustStubNative st =
  Stubs.noNative
    { Stubs.nvSpell = \t -> render (CMS.evalState (runReaderT (rustTypeOf t) emptyOwnEnv) st)
    , Stubs.nvPublic = \gv -> Map.lookup gv (rsPublic st)
    , Stubs.nvPoolOnly = \gv ->
        (Map.member gv (rsRecords st) || Map.member gv (rsDataDefs st))
          && Map.notMember gv (rsPublic st)
    , Stubs.nvHandle = \gv -> Set.member gv (rsHandles st)
    , Stubs.nvByValue = rustIsCopy
    , Stubs.nvGenericMask = \src -> Map.lookup (srcKey src) (sfTypeVars (rsSrcFacts st))
    }

translate :: [Source] -> [SerialManifold] -> MorlocMonad Script
translate srcs es0 = do
  -- MORLOC_TEST_MOVES=off: the oracle the copy and move tests compare against
  noMoves <- not <$> liftIO (Env.lookupFlag Env.testMoves True)
  segs0 <- either (MM.throwCompilerBug . ("Rust pool: a segment fails its shape check:" <+>) . vsep . map pretty) return (poolSegments "Rust" es0)
  segs <-
    if noMoves
      then return segs0
      else either (MM.throwCompilerBug . ("Rust pool: an ordered segment fails its shape check:" <+>) . vsep . map pretty) return (orderSegments "Rust" rustIsCopy segs0)
  let es = map segmentBody segs
  let rustSrcs = mapMaybe srcPath [s | s <- srcs, srcLang s == rustLang]
  mapM_ MM.requireSourceFile rustSrcs
  canonicalSrcs <- liftIO (mapM MS.canonicalizePath rustSrcs)
  localCrateDirs <- Map.elems <$> rustLocalDeps
  let absSrcs = unique canonicalSrcs
      fileNumbers = Map.fromList (zipPrefix absSrcs [1 ..])
      srcModules = Map.fromList [(p, i) | (p, c) <- zipSame rustSrcs canonicalSrcs, Just i <- [Map.lookup c fileNumbers]]
      userDirs = unique (map takeDirectory absSrcs ++ localCrateDirs)
      includeDocs = zipWith rustSourceModule [1 ..] absSrcs ++ rustPreludeImport : ["mod __morloc_user_ops;", rustUserFiles absSrcs userDirs]

  debugMode <- MM.gets stateDebugTrace
  debugInfo <- if debugMode
    then (\f i -> Just (f i)) <$> makeManifoldDebugInfoLookup rustLang
    else makeTraceLabelLookup rustLang

  -- Merge the general typedef scope into the Rust concrete scope so a record
  -- field declared via a general alias resolves through its Rust mapping (as
  -- the C++ member does). Concrete entries win on collision.
  universalScopeMap <- MM.gets stateConcreteTypedefs
  generalScope <- MM.gets stateGeneralTypedefs
  let rustScope = fromMaybe Map.empty (Map.lookup rustLang universalScopeMap)
      mergedRustScope = Map.union rustScope generalScope

  srcFacts <- SrcFacts srcModules <$> buildSrcTypeVarMask <*> buildSrcListMask <*> buildSrcNumMask <*> buildSrcMakers
    <*> (indexHelpers . map Stubs.ssSource <$> Stubs.sourceSignatures)
  -- A function missing here would be called as if its signature said nothing,
  -- decoding a copy of what it can be lent.
  case [s | s <- srcs, srcLang s == rustLang, Map.notMember (srcKey s) (sfTypeVars srcFacts)] of
    [] -> return ()
    ss -> MM.throwCompilerBug ("Rust pool: sourced functions with no signature:" <+> hsep (map (pretty . srcName) ss))
  -- Per closure-manifold wire schemas (captured/bound/result), shared with every
  -- pool member; drives the reify path + home-pool dispatch wrappers for a
  -- closure this Rust pool produces and sends to another pool.
  closureAsts <- computeClosureSchemas rustLang es
  logTemplates <- collectRenderedTemplates rustLang
  stageTable <- stageTableEntries
  -- The compiler's own `Try` has no module: its place is `_builtin` (GEN-4).
  typeHomes <- MM.gets (Map.insert (TV "Try") (TypeHome ["_builtin"] "Try") . stateTypeHomes)
  -- Closures' captured and bound arguments are deserialized by their
  -- dispatch wrappers, not by any manifold, so their types are added.
  let poolTypes = concatMap (poolTypesWith serialAstToType) es <> map (unpackedAsTypeF . serialAstToType) (closureSerialASTs closureAsts)
      uses = recordUses poolTypes
      named = dataNamesIn poolTypes
  (gdefs, gfails) <- genDefs rustLang (Set.fromList [g | (g, _, _, _) <- uses] <> named)
  (ddefs, dfails) <- dataDefs rustLang named
  extras <- extraDefs rustLang typeHomes (typeNamesIn poolTypes <> Set.fromList [g | (g, _, _, _) <- uses] <> named)
  intrAsts <- inPoolSerialASTs rustLang es
  depRoots <- depNamespaces "rust"
  let poolAsts = concatMap allSerialASTs es <> intrAsts <> closureSerialASTs closureAsts
      recordObjects = Map.map (nubOrdOn (map (typeKey Map.empty . snd))) (Map.fromListWith (<>) [(g, [rs]) | a <- poolAsts, SerialObject _ _ (FV g _) _ rs <- closedSubtrees generatedObject a])
  let st0 = defaultValue {rsRecordObjects = recordObjects, rsPoolAsts = poolAsts, rsDepNamespaces = depRoots, rsGenFailures = gfails, rsGenDefs = gdefs, rsExtras = extras, rsDataDefs = ddefs, rsDataNames = declaredDataNames generalScope, rsDataFailures = dfails, rsRecordUses = uses, rsTypeHomes = typeHomes, rsDebugInfo = debugInfo, rsLeaves = if debugMode then Set.empty else leafManifolds es, rsCScope = mergedRustScope, rsSrcFacts = srcFacts, rsLogTemplates = logTemplates, rsStageTable = stageTable, rsPool = pool, rsNoMoves = noMoves}
      pool = if noMoves then emptyPoolPlan else planPool (rustCaps mergedRustScope) segs
      ((code, typeFiles), stEnd) = CMS.runState (runReaderT (traverse (rustFaulting ([], [], "") . closureSchemaTexts) closureAsts >>= \closureTable -> makeRustCode includeDocs closureAsts closureTable es) emptyOwnEnv) st0
  mapM_ (MM.throwRejected . ("Rust pool:" <+>) . pretty) (rsErrors stEnd)
  Stubs.writeStubs rustLang (rustStubNative stEnd)
  case rsShapeFaults stEnd of
    [] -> return ()
    fs -> MM.throwCompilerBug ("Rust pool: a form of a segment fails its shape check:" <+> vsep (map pretty fs))
  case rsUndecided stEnd of
    [] -> return ()
    us -> MM.throwCompilerBug ("Rust pool: decisions left unset before lowering:" <+> vsep (map pretty us))
  mapM_ MM.throwError (reverse (rsSchemaFaults stEnd))
  case rsOwnViolations stEnd of
    [] -> return ()
    vs -> MM.throwCompilerBug ("Rust pool: ownership check failed (OWN-1, OWN-2):" <+> vsep (map pretty vs))
  let privateNote = poolPrivateNote [unTVar gv | gv <- Map.keys (rsRecords stEnd), Map.notMember gv (rsPublic stEnd)]

  home <- MM.asks configHome
  deps <- rustDepsUnion
  localCrates <- rustLocalDeps
  -- The crates the generated type files name, for a crate built from them
  -- outside the pool (GEN-7, GEN-13).
  let typeCrates =
        unique
          [ crate
          | (_, txt) <- typeFiles
          , srcLine <- T.lines txt
          , not ("//" `T.isPrefixOf` T.stripStart srcLine)
          , p <- rustPaths srcLine
          , T.isInfixOf "::" p
          , Just (crate, _) <- [Map.lookup (nameRoot p) depRoots]
          ]
      -- A local crate is a path dependency, as in the pool's own manifest.
      depLine crate = case (Map.lookup crate localCrates, Map.lookup crate deps) of
        (Just path, _) -> [render (pretty crate <> " = { path = " <> dquotes (pretty path) <> " }")]
        (_, Just v) -> [render (pretty crate <> " = " <> dquotes (pretty v))]
        _ -> []
      depsNote =
        [ File typesDependenciesName (Code (T.unlines (concatMap depLine typeCrates)))
        | not (null typeCrates)
        ]
  installDir <- MM.gets stateInstallDir
  envPrefix <- MM.gets stateEnvPrefix
  profile <- MM.gets stateLangParams >>= either (MM.throwRejected . pretty) return . resolveRustProfile
  standalone <- MM.gets stateStandalone
  -- A placeholder for the name the crate is built under ('SysOwnCrate').
  let renderedSrc = subVersion (render code)
      (unmarkedSrc, userCalls) = takeUserCallMarks renderedSrc
      poolSrc = unmarkedSrc <> "\n" <> rustUserCalls userCalls <> "\n"
      crateName = "pool_" <> PH.hashText (maybe poolSrc T.pack installDir)
      kind = if isJust standalone then StandaloneRust else PoolCrate
      (cargoToml, buildRs) = makeCargoDocs kind crateName deps localCrates home envPrefix profile
  -- The pool starts from the environment's lock: the installed Rust
  -- binding's lock (SHIM-6, so every crate rustmorloc uses resolves to the
  -- version it pins) extended by the crates earlier
  -- pools resolved. Cargo prunes the entries the pool does not use and never
  -- re-resolves what the lock pins, so the shared target-dir holds one build
  -- of each dependency rather than one per registry-index snapshot, and the
  -- registry is consulted only for a crate the lock does not pin; the pins
  -- cargo adds are merged back after the build where they agree with the
  -- base (Build/CargoLock.hs).
  (locks, lockText) <- rustCrateLocks kind
  maker <- makeTheMaker kind crateName locks
  let poolSubdir = ML.poolDirKey rustLang

  -- The Rust pool is a real Cargo project: `src/main.rs` is the rendered pool
  -- code, `Cargo.toml` pulls in rustmorloc (path dep) + any declared rust-deps,
  -- `Cargo.lock` pins their versions, and `build.rs` supplies the libmorloc.so
  -- link. `cargo build` (makeTheMaker) does dependency resolution and linking.
  return $
    Script
      { scriptBase = "pool"
      , scriptLang = rustLang
      , scriptCode =
          "." :/ Dir "pools"
            ([ Dir poolSubdir
                [ File "Cargo.toml" (Code (render cargoToml))
                , File "Cargo.lock" (Code lockText)
                , File "build.rs" (Code (render buildRs))
                , Dir "src" [File "main.rs" (Code poolSrc), File "__morloc_user_ops.rs" (Code rustUserOps)]
                ]
            ] <> [Dir "types" [Dir "rust" (typeFileTree ".rs" typeFiles <> privateNote <> depsNote)] | not (null typeFiles && null privateNote)]
            )
      , scriptMake = maker
      }

-- | The two locks a pool build reads and the one it writes back to.
data RustLocks = RustLocks
  { rlBase :: FilePath
  -- ^ the lock of the rustmorloc copy the pool path-depends on (SHIM-6),
  -- the authority for every crate rustmorloc pulls in
  , rlEnv :: FilePath
  -- ^ the environment lock under the mutable state root: the base extended
  -- by every crate a pool built here has resolved; absent until first needed
  }

rustLockPaths :: MorlocMonad RustLocks
rustLockPaths = do
  home <- MM.asks configHome
  state <- MM.asks configState
  return
    RustLocks
      { rlBase = rustBindingDir home </> "Cargo.lock"
      , rlEnv = state </> "cache" </> "rust-env.v2.lock"
      }

-- | The locks of a crate of this kind and the text of its first lock.
rustCrateLocks :: CrateKind -> MorlocMonad (RustLocks, Text)
rustCrateLocks kind = do
  locks <- rustLockPaths
  home <- MM.asks configHome
  binding <- readRustLock (rlBase locks)
  base <- case kind of
    PoolCrate -> return binding
    -- The nexus and the runtime are pinned by the runtime's own lock.
    _ -> flip mergeCargoLocks binding <$> readRustLock (home </> "runtime" </> "Cargo.lock")
  (,) locks . mergeCargoLocks base <$> readLockIfPresent (rlEnv locks)

readRustLock :: FilePath -> MorlocMonad Text
readRustLock lockPath = do
  exists <- liftIO (MS.doesFileExist lockPath)
  if exists
    then liftIO (MT.readFile lockPath)
    else
      MM.throwFailed $
        "missing the lock at " <> squotes (pretty lockPath)
          <> "; run `morloc init`, which installs it with the runtime and the Rust binding"

readLockIfPresent :: FilePath -> MorlocMonad Text
readLockIfPresent lockPath = do
  exists <- liftIO (MS.doesFileExist lockPath)
  if exists then liftIO (MT.readFile lockPath) else return ""

-- | A sourced Rust file as a module of the pool crate (SRC-13). Its functions
-- are called by path ('rustSrcRef'); its types are brought to the crate root,
-- where the native forms that name them are written.
rustSourceModule :: Int -> Path -> MDoc
rustSourceModule i absPath =
  vsep
    [ "#[path = " <> rustPathLiteral absPath <> "]"
    , "mod" <+> pretty (rustSrcModule i) <> ";"
    , "use" <+> pretty (rustSrcModule i) <> "::*;"
    ]

-- | Rust's prelude by name. A sourced file's public item of one of these
-- names comes to the crate root by a glob, which would hide the prelude's;
-- an import by name wins over a glob.
rustPreludeImport :: MDoc
rustPreludeImport =
  "use ::std::prelude::rust_2021::{" <> hsep (punctuate "," (map pretty names)) <> "};"
  where
    names :: [Text]
    names =
      [ "AsMut", "AsRef", "Box", "Clone", "Copy", "Default", "DoubleEndedIterator", "Drop", "Eq", "Err"
      , "ExactSizeIterator", "Extend", "Fn", "FnMut", "FnOnce", "From", "FromIterator", "Into"
      , "IntoIterator", "Iterator", "None", "Ok", "Option", "Ord", "PartialEq", "PartialOrd"
      , "Result", "Send", "Sized", "Some", "String", "Sync", "ToOwned", "ToString", "TryFrom"
      , "TryInto", "Unpin", "Vec", "drop"
      ]

-- | 'sfHelpers'.
indexHelpers :: [Source] -> Map.Map Text Source
indexHelpers srcs =
  Map.fromList
    [ (unSrcName (srcName s), s)
    | s <- srcs
    , srcLang s == rustLang
    , (unSrcName (srcName s), srcAlias s) `elem` [("morloc_at", EV "__access_index__"), ("morloc_slice", EV "__get_slice__")]
    ]

-- | A path as a Rust string literal; the module and the user-file table
-- must spell it alike.
rustPathLiteral :: Path -> MDoc
rustPathLiteral = dquotes . pretty . RP.rustEscape . MT.pack

-- | The user's code as panic locations name it, so the pool can tell a user
-- panic from a runtime one (model/runtime/panic.md PANIC-9, PANIC-11): the included
-- sources, the generated operator shims, and, as entries ending in @/@, the
-- directories of the sources and of the local crates.
rustUserFiles :: [Path] -> [Path] -> MDoc
rustUserFiles absPaths dirs =
  "const __MORLOC_USER_FILES: &[&str] = &["
    <> hsep (punctuate "," (map rustPathLiteral absPaths ++ opsFiles ++ map (rustPathLiteral . addSlash) dirs))
    <> "];"
  where
    opsFiles = ["\"src/__morloc_user_ops.rs\"", "concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/src/__morloc_user_ops.rs\")"]
    addSlash d = if "/" `isSuffixOf` d then d else d <> "/"

-- | Sourced Rust binary operators applied through shims in a generated user
-- file, so a panic an operator raises (an integer divided by zero) is located
-- in the user's code (PANIC-11). Each entry is the operator, its shim, the
-- trait the shim requires, and whether it compares (by reference) rather
-- than consumes its operands.
rustOperatorShims :: [(Text, (Text, Text, Bool))]
rustOperatorShims =
  [ ("+", ("add", "::std::ops::Add", False))
  , ("-", ("sub", "::std::ops::Sub", False))
  , ("*", ("mul", "::std::ops::Mul", False))
  , ("/", ("div", "::std::ops::Div", False))
  , ("%", ("rem", "::std::ops::Rem", False))
  , ("&", ("bitand", "::std::ops::BitAnd", False))
  , ("|", ("bitor", "::std::ops::BitOr", False))
  , ("^", ("bitxor", "::std::ops::BitXor", False))
  , ("<<", ("shl", "::std::ops::Shl", False))
  , (">>", ("shr", "::std::ops::Shr", False))
  , ("==", ("eq", "PartialEq", True))
  , ("!=", ("ne", "PartialEq", True))
  , ("<", ("lt", "PartialOrd", True))
  , (">", ("gt", "PartialOrd", True))
  , ("<=", ("le", "PartialOrd", True))
  , (">=", ("ge", "PartialOrd", True))
  ]

-- | The prefix of every local the generated code declares: one the
-- language reserves, so no sourced name is shadowed.
rustLocals :: Text
rustLocals = "__mm_"

-- | Marks the callee of a call of a sourced function in the rendered pool
-- source; 'takeUserCallMarks' removes every mark and records where it was.
userCallMark :: Char
userCallMark = '\x01'

-- | The source without its call marks, and the line and column of the text
-- each mark stood before, as backtraces give them: both from 1, the column
-- in bytes of UTF-8.
takeUserCallMarks :: Text -> (Text, [(Int, Int)])
takeUserCallMarks src =
  let ls = T.splitOn "\n" src
      perLine = map (uncurry unmark) (indexedFrom 1 ls)
   in (T.intercalate "\n" (map fst perLine), concatMap snd perLine)
  where
    unmark n l =
      let pieces = T.splitOn (T.singleton userCallMark) l
          cols = scanl1 (+) [BS.length (TE.encodeUtf8 p) | p <- init pieces]
       in (T.concat pieces, [(n, c + 1) | c <- cols])

-- | Where the generated source calls a sourced function (PANIC-15): a frame
-- at one of these positions is the user's.
rustUserCalls :: [(Int, Int)] -> Text
rustUserCalls calls =
  "const __MORLOC_USER_CALLS: &[(u32, u32)] = &["
    <> T.intercalate ", " [T.pack ("(" <> show l <> ", " <> show c <> ")") | (l, c) <- calls]
    <> "];"

-- | A manifold returns its serialized result as the dispatch's reply
-- (PANIC-10).
rustReply :: MDoc -> MDoc
rustReply e = case T.stripPrefix (render RP.putValueFn <> "(") (render e) of
  Just rest -> "::rustmorloc::put_reply(" <> pretty rest
  Nothing -> e

-- | A comparison shim takes references; an arithmetic shim and a bare
-- operator take values.
rustOperator :: Source -> (TypeM, IOwnership, MDoc) -> (TypeM, IOwnership, MDoc) -> MDoc
rustOperator src (lt, lo, l) (rt, ro, r) = case lookup (unSrcName (srcName src)) rustOperatorShims of
  Just (shim, _, True) -> "__morloc_user_ops::" <> pretty shim <> tupled [rustRef lo l, rustRef ro r]
  Just (shim, _, False) -> "__morloc_user_ops::" <> pretty shim <> tupled [owned lt lo l, owned rt ro r]
  Nothing -> infixOperator src (lt, lo, owned lt lo l) (rt, ro, owned rt ro r)
  where
    owned (Native tf) o x = rustOwn o tf x
    owned _ _ x = x

rustUserOps :: Text
rustUserOps = render . vsep $ "#![allow(dead_code)]" : map shimDoc rustOperatorShims
  where
    shimDoc (op, (name, trait, True)) =
      "#[inline(always)] pub fn " <> pretty name <> "<A: " <> pretty trait <> "<B> + ?Sized, B: ?Sized>(a: &A, b: &B) -> bool { a "
        <> pretty op <> " b }"
    shimDoc (op, (name, trait, False)) =
      "#[inline(always)] pub fn " <> pretty name <> "<A: " <> pretty trait <> "<B>, B>(a: A, b: B) -> A::Output { a "
        <> pretty op <> " b }"

subVersion :: Text -> Text
subVersion = T.replace "__MORLOC_VERSION__" (MT.pack MV.versionStr)

makeRustCode :: [MDoc] -> Map.Map Int ([SerialAST], [SerialAST], SerialAST) -> Map.Map Int ([Text], [Text], Text) -> [SerialManifold] -> RustM (MDoc, [([Text], Text)])
makeRustCode includeDocs0 closureAsts closureTable0 es = do
  planRustPublic es
  structDocs <- generateRustStructs closureAsts es
  enumDocs <- generateRustEnums es
  variantDocs <- generateRustVariants es
  triedDocs <- generateTried es
  -- Records' and `data` arms' conversion helpers, once both are planned.
  convHelpers <- CMS.gets rsConvHelpers
  privateDocs <- (convHelpers <>) <$> privateModuleTree
  stageTable <- CMS.gets rsStageTable
  heads <- papplyHeadSigs (\ins out -> render <$> rustStoredType (typeMof (FunF ins out))) es
  facts <- CMS.gets rsSrcFacts
  thin <- thinClosures (thinSinkNames facts es) stageTable heads es
  -- Keep the closures that can cross, closed over what they capture. The
  -- crossing set matches by signature, so it can name a closure that never
  -- crosses; a thin closure cannot cross, so it is kept out rather than given
  -- a dispatch entry (and with it the boxed form).
  closureTable <-
    Map.filterWithKey (\i _ -> not (Set.member (render (RP.rustManifoldName i)) thin))
      <$> crossingClosures closureRustSig stageTable es closureTable0
  -- Per crossing closure: a home-pool serial dispatch wrapper (so a foreign pool
  -- can apply it) and the reify info (mid + captured schema ids) that
  -- 'rustClosureWrapper' uses to build the closure's origin builder.
  (closureWrappers0, reifyInfo) <- makeClosureDispatch closureAsts closureTable es
  let closureWrappers = stageLookupDoc stageTable : closureWrappers0
  CMS.modify $ \s -> s {rsReifyInfo = reifyInfo, rsThinClosures = thin, rsPapplyHeads = heads}
  homes <- CMS.gets rsTypeHomes
  needsNode <- CMS.gets rsNeedsNode
  needsHook <- (\h -> needsNode || not (Set.null h)) <$> CMS.gets rsHandles
  (typeFiles, typeTree) <- rustTypeFiles homes needsHook needsNode <$> CMS.gets rsPublicDecls
  let includeDocs = includeDocs0 <> typeTree
  program <- buildProgramM Map.empty Map.empty includeDocs [] es translateSegment getRustSchemaTable closureTable
  -- structDocs go in the schema-table section; the closure dispatch wrappers are
  -- free functions spliced into the signatures section.
  return (RP.printProgram (structDocs <> privateDocs <> enumDocs <> variantDocs <> triedDocs) closureWrappers [] program, typeFiles)

-- | A closure value's Rust signature: result type + tupled argument types.
-- Matches the signature seen at a serialize site for the same closure, so a
-- crossing closure and its serialize point compare equal.
closureRustSig :: [TypeF] -> TypeF -> RustM Text
closureRustSig ins out = do
  rt <- rustTypeOf out
  ats <- mapM rustTypeOf ins
  return (render (rt <> tupled ats))

-- | For each crossing closure, emit a home-pool serial dispatch wrapper so a
-- foreign pool can apply it when its reflected proxy calls back on the closure's
-- manifold id: deserialize the captured ++ bound argument packets, call the
-- native closure-body manifold, and serialize the result. Also return, keyed by
-- manifold name, the @(mid, capturedSchemaIds)@ 'rustClosureWrapper' needs to
-- build the closure's origin.
makeClosureDispatch ::
  Map.Map Int ([SerialAST], [SerialAST], SerialAST) ->
  Map.Map Int ([Text], [Text], Text) ->
  [SerialManifold] ->
  RustM ([MDoc], Map.Map Int (Int, [(Int, SerialAST)], [(Int, SerialAST)]))
makeClosureDispatch closureAsts closureTable es = do
  results <- mapM one (filter inTable (concatMap collectClosureManifolds es))
  return (map fst results, Map.fromList (map snd results))
  where
    inTable (NativeManifoldM i _ _ _ _) = Map.member i closureTable
    closureCaptureType :: Int -> Arg (Or TypeS TypeF) -> RustM TypeF
    closureCaptureType i (Arg j o) =
      maybe (error ("morloc bug: capture " <> show j <> " of closure " <> show i <> " has no native type")) return (orNativeType o)
    one (NativeManifoldM i _ _ form _) = do
      ctxTs <- mapM (closureCaptureType i) (manifoldContext form)
      let bndTs = [t | Arg _ t <- manifoldBound form]
          -- inTable guaranteed membership, so this key is present.
          (capScs, _, _) = closureTable Map.! i
          (capAsts, bndAsts, resAst) = closureAsts Map.! i
      argSids <- mapM rustSchemaId (capAsts <> bndAsts)
      resSid <- rustSchemaId resAst
      -- An argument holding a closure or a packed value at any depth arrives
      -- in its WIRE form and is rebuilt in place; the result is reduced to
      -- its wire form the same way.
      argReflects <- mapM reflectInPlace (capAsts <> bndAsts)
      resWire <- reifyInPlace resAst
      argTs <- sequence
        [ if isJust refl
            then rustRawType ast
            else rustTypeOf t
        | (t, ast, refl) <- zip3Same (ctxTs <> bndTs) (capAsts <> bndAsts) argReflects
        ]
      let (capSids, bndSids) = splitAt (length capScs) argSids
          copies = map rustIsCopy (ctxTs <> bndTs)
          argExprs =
            [ deser t sid copy j refl
            | (j, (t, sid, copy, refl)) <- indexed (zip4Same argTs argSids copies argReflects)
            ]
          -- Deserialize each argument packet to the closure body's native param
          -- form: a Copy value by value, a non-Copy value by shared reference.
          deser t sid copy j refl =
            let raw = "::rustmorloc::get_value::<" <> t <> ">(a(" <> pretty j <> "), " <> RP.schemaRef sid <> ")"
                g = case refl of
                  Just assemble -> assemble raw
                  Nothing -> raw
             in if copy then g else rustRef Owned g
          call = RP.rustManifoldName i <> tupled argExprs
          result = maybe call ($ call) resWire
          wrapper =
            vsep
              [ "unsafe fn __morloc_closure_dispatch_" <> pretty i <> "(args: *const *const u8, nargs: usize) -> *mut u8 {"
              , indent 4 $
                  vsep
                    [ "let a = |k: usize| -> *const u8 { if k < nargs { unsafe { *args.add(k) } } else { ::std::ptr::null() } };"
                    , "::rustmorloc::put_reply(&(" <> result <> "), " <> RP.schemaRef resSid <> ")"
                    ]
              , "}"
              ]
      -- The wire form of each capture travels with its schema id: the origin
      -- builder reduces the value through the same 'wirePath' the dispatch
      -- wrapper rebuilds it through.
      return (wrapper, (i, (i, zipSame capSids capAsts, zipSame bndSids bndAsts)))

-- | The stage table ('StageEntry'), for the reflect proxies of closures from
-- other pools.
stageLookupDoc :: Map.Map Int StageEntry -> MDoc
stageLookupDoc tbl =
  vsep
    [ "#[allow(dead_code)]"
    , "fn __morloc_stage_lookup(mid: i64) -> Option<(usize, usize, i64)> {"
    , indent 4 $ vsep
        ( "match mid {"
            : [ indent 4 (pretty f <+> "=> Some((" <> pretty n <> ", " <> pretty k <> ", " <> pretty st <> ")),")
              | (f, StageEntry n k st) <- Map.toAscList tbl ]
            ++ [indent 4 "_ => None,", "}"]
        )
    , "}"
    ]

-- | Collect every record type used in these manifolds, keyed by its FVar, with
-- one representative field list (from a use site). Unlike the shared recmap
-- (which only collects @= "struct"@ records), this also collects user-mapped
-- records (@record Rust => X = "Name"@) so their marshalling impls are emitted.
collectRustRecords :: [SerialAST] -> [SerialManifold] -> [(FVar, [ArgF], [(Key, TypeF)])]
collectRustRecords poolAsts es =
  -- One entry per record; keep the first field list. A generated struct
  -- covers every instantiation with generic parameters, so it is one entry
  -- per general name. A user-mapped struct may be a template the user
  -- wrote, whose instantiations each need their own marshalling, so those are
  -- one entry per (name, form, arguments, fields): a newtype's form over a
  -- record keeps the record's name. 'generateRustStructs' keeps one
  -- impl for instantiations that render the same struct.
  nubBy ((==) `on` \(FV gv cv, ps, rs) -> (gv, cv, if cv == CV "struct" then ([], []) else (ps, rs)))
    $ concatMap (runIdentity . foldWithSerialManifoldM fm) es <> concatMap crossing poolAsts
  where
    fm = defaultValue {opFoldWithNativeExprM = ne, opFoldWithSerialExprM = se}
    ne _ (DeserializeN_ t _ xs) = return $ xs <> generated (seek t)
    ne efull e = return $ foldlNE (<>) (generated (seek (typeFof efull))) e
    se _ e = return $ foldlSE (<>) [] e

    -- A generated record converts its own fields, so any value of it a
    -- pool holds may be marshalled as itself (GEN-14).
    generated = filter (\(FV _ cv, _, _) -> cv == CV "struct")

    -- The records a crossing value is marshalled through: those in the
    -- parts decoded straight into their native types, and in closure
    -- signatures. A user-mapped record rebuilt field by field crosses as a
    -- tuple, so it has no marshaller of its own there.
    crossing s = concat [seek (serialAstToNativeType x) | x <- serialSubtrees s, rustIsLeaf x || isClosure x]
    isClosure (SerialClosure _ _) = True
    isClosure _ = False

    seek :: TypeF -> [(FVar, [ArgF], [(Key, TypeF)])]
    -- A table is an Arrow record batch with its own marshalling in
    -- rustmorloc, not a struct to generate.
    seek (NamF NamTable _ _ _) = []
    seek (NamF _ v@(FV _ _) ps rs) = (v, ps, rs) : concatMap seek (tyArgs ps) <> concatMap (seek . snd) rs
    -- A record reachable only as a `data` arm's field still needs its
    -- struct emitted, so the walk descends through arms as the enum
    -- collector's does.
    seek (VariantF (FV _ _) ps as) = concatMap seek (tyArgs ps) <> concatMap (concatMap seek . snd) as
    seek (AppF t ts) = seek t <> concatMap seek (tyArgs ts)
    seek (FunF ts t) = concatMap seek (t : ts)
    seek (OptionalF t) = seek t
    seek _ = []

-- | The records of a user's own struct that values in these manifolds have,
-- crossing or not, each at types that name no type variable. A record that is
-- only the unpacked type of a serial form is no struct's type (GEN-9).
nativeUserRecords :: [SerialManifold] -> [(FVar, [ArgF], [(Key, TypeF)])]
nativeUserRecords es =
  nubOrd
    [ r
    | r@(_, _, rs) <- concatMap records (held <> native)
    , not (Set.member r unpackedOnly)
    , all (concrete . snd) rs
    ]
  where
    found = concatMap (runIdentity . foldWithSerialManifoldM fm) es
    held = [t | Left t <- found]
    forms = [s | Right s <- found]
    native = map serialAstToNativeType forms
    unpackedOnly =
      Set.fromList (concatMap (records . unpackedAsTypeF . serialAstToType) forms)
        `Set.difference` Set.fromList (concatMap records native)

    fm = defaultValue {opFoldWithNativeExprM = ne, opFoldWithSerialExprM = se}
    ne _ (DeserializeN_ t s xs) = return $ Left t : Right s : xs
    ne efull e = return $ foldlNE (<>) [Left (typeFof efull)] e
    se _ (SerializeS_ s xs) = return $ Right s : xs
    se _ e = return $ foldlSE (<>) [] e

    records t = [(v, ps, rs) | NamF NamRecord v@(FV _ cv) ps rs <- universe t, cv /= CV "struct"]
    universe t = t : concatMap universe (children t)
    children t = case t of
      AppF h ts -> h : tyArgs ts
      NamF _ _ ps rs -> tyArgs ps <> map snd rs
      VariantF _ ps as -> tyArgs ps <> concatMap snd as
      OptionalF x -> [x]
      FunF ts r -> r : ts
      _ -> []
    concrete t = all named (universe t)
    named (VarF (FV (TV v) (CV c))) = v /= c || maybe False (isUpper . fst) (T.uncons v)
    named _ = True

-- | Outer name of a concrete-scope typedef body, when it contributes a name.
bodyName :: TypeU -> Maybe Text
bodyName (VarU (TV n)) = Just n
bodyName (AppU (VarU (TV n)) _) = Just n
bodyName (NamU _ (TV n) _ _) = Just n
bodyName _ = Nothing

-- | Every argument-free @data@ type used in these manifolds, unmerged.
collectRustEnums :: [SerialManifold] -> [(FVar, [ArgF], EnumArms)]
collectRustEnums = concatMap (runIdentity . foldWithSerialManifoldM fm)
  where
    fm = defaultValue {opFoldWithNativeExprM = ne, opFoldWithSerialExprM = se}
    ne _ (DeserializeN_ t s xs) = return $ xs <> seek t <> seek (unpackedAsTypeF (serialAstToType s))
    ne efull e = return $ foldlNE (<>) (seek (typeFof efull)) e
    se _ (SerializeS_ s xs) = return $ seek (unpackedAsTypeF (serialAstToType s)) <> xs
    se _ e = return $ foldlSE (<>) [] e

    seek :: TypeF -> [(FVar, [ArgF], EnumArms)]
    seek (EnumF v@(FV _ _) ps ns) = (v, ps, ns) : concatMap seek (tyArgs ps)
    seek (VariantF (FV _ _) ps as) = concatMap seek (tyArgs ps) <> concatMap (concatMap seek . snd) as
    seek (NamF _ _ _ rs) = concatMap (seek . snd) rs
    seek (AppF t ts) = seek t <> concatMap seek (tyArgs ts)
    seek (FunF ts t) = concatMap seek (t : ts)
    seek (OptionalF t) = seek t
    seek _ = []

-- | Every payload-bearing @data@ type used in these manifolds, unmerged.
collectRustVariants :: [SerialManifold] -> [(FVar, [ArgF], [(Text, [TypeF])])]
collectRustVariants = concatMap (runIdentity . foldWithSerialManifoldM fm)
  where
    fm = defaultValue {opFoldWithNativeExprM = ne, opFoldWithSerialExprM = se}
    ne _ (DeserializeN_ t s xs) = return $ xs <> seek t <> seek (unpackedAsTypeF (serialAstToType s))
    ne efull e = return $ foldlNE (<>) (seek (typeFof efull)) e
    se _ (SerializeS_ s xs) = return $ seek (unpackedAsTypeF (serialAstToType s)) <> xs
    se _ e = return $ foldlSE (<>) [] e

    seek :: TypeF -> [(FVar, [ArgF], [(Text, [TypeF])])]
    seek (VariantF v@(FV _ _) ps as) = (v, ps, as) : concatMap seek (tyArgs ps) <> concatMap (concatMap seek . snd) as
    seek (NamF _ _ _ rs) = concatMap (seek . snd) rs
    seek (AppF t ts) = seek t <> concatMap seek (tyArgs ts)
    seek (FunF ts t) = concatMap seek (t : ts)
    seek (OptionalF t) = seek t
    seek _ = []

-- | Emit the enum definition and marshalling impls for every payload-bearing
-- @data@ type in the pool. Ownership follows the same rule as records and
-- enums: a user-mapped @data Rust => X = "..."@ writes its own type in
-- sourced Rust and gets only the impls.
generateRustVariants :: [SerialManifold] -> RustM [MDoc]
generateRustVariants es = do
  ddefs0 <- CMS.gets rsDataDefs
  poolAsts <- CMS.gets rsPoolAsts
  -- A template some instance of which holds a function, or converts an
  -- arm's field, is marshalled at each instance, whose conversions are
  -- wired by name; any other once for every instance.
  let perInstance = Set.fromList ([gv | (FV gv _, _, arms) <- collectRustVariants es, any holdsFunR (concatMap snd arms)]
                      <> [gv | (gv, dd) <- Map.toList ddefs0, any holdsFunR (concatMap snd (ddArms dd))])
                      <> convertingVariants poolAsts
  named <- mapM occurrence (collectRustVariants es)
  wireArms <- variantWireArms rustTypeOf poolAsts
  -- Merged by rendered name: one declaration per name.
  instances <- concat <$> mapM (uncurry (merged perInstance wireArms)) (Map.toList (Map.fromListWith (flip (<>)) named))
  templates <- templateDecls perInstance
  return (templates <> instances)
  where
    -- Each generated template, declared once from its definition; an
    -- arm's type takes the parameters its fields hold.
    templateDecls perInstance = do
      ddefs <- CMS.gets rsDataDefs
      concat <$> sequence
        [ do
            arms' <- mapM (\(c, ts) -> (,) c <$> mapM rustFieldType ts) (ddArms dd)
            CMS.modify $ \s -> s {rsNeedsNode = rsNeedsNode s || any (not . null . snd) arms'}
            let params = map (pretty . nativeParam) (nativeDataParams dd)
                generics ps = RP.paramList (map (pretty . nativeParam) ps)
                armDecl n c = pretty (render n <> "_" <> c) <> generics (armDataParams dd c)
                decl n = RP.printRustVariant (n <> generics (nativeDataParams dd)) (armDecl n) (armDecl n) arms'
            decls <- declareOrKeep gv decl (pretty (tvarIdentifier gv))
            -- Marshalled once for every instance: two morloc types that are
            -- one Rust type are one instance.
            qname <- rustTypeOf (RecF (FV gv (CV (ddForm dd))) [TyA (VarF (FV (TV ("&" <> unTVar p)) (CV (nativeParam p)))) | p <- ddTypeParams dd])
            let qhead = T.takeWhile (/= '<') (render qname)
                impls = [RP.printVariantImpls params qname (\c -> pretty (qhead <> "_" <> c) <> generics (armDataParams dd c)) [(c, ts, Nothing) | (c, ts) <- arms'] | Set.notMember gv perInstance]
            return (decls <> impls)
        | (gv, dd) <- Map.toList ddefs ]

    -- One occurrence under its rendered name, with each arm's field types
    -- as written and as rendered, so the merge can compare spellings.
    occurrence (v, ps, as) = do
      n <- rustTypeOf (VariantF v ps as)
      as' <- mapM (\(c, ts) -> (\rs -> (c, (ts, map render rs))) <$> mapM rustFieldType ts) as
      return (render n, [(v, ps, as')])
    merged perInstance wireArms name occs = case mergeVariantOccurrences name [((v, ps), as) | (v, ps, as) <- occs] of
      Right ((v, ps), arms) -> makeOne perInstance (Map.lookup name wireArms) (v, ps, arms)
      Left msg -> CMS.modify (\s -> s {rsErrors = msg : rsErrors s}) >> return []

    -- A type gets impls only where it crosses: then each arm field that does
    -- not write as it is held (a closure, a packed value) crosses as its wire
    -- form, converted in the arm's marshalling (GEN-14).
    makeOne perInstance wireArms (FV gv (CV cvText), ps, arms) = do
      userMapped <- rustUserMapsVariant gv cvText
      arms' <- mapM (\(n, ts) -> (,) n <$> mapM rustFieldType ts) arms
      name <- rustTypeOf (VariantF (FV gv (CV cvText)) ps arms)
      let hasFun = any (any containsFunF . snd) arms
          converting = maybe False (any (any fieldConverts . snd)) wireArms
          leaf = T.filter (\c -> isAlphaNum c || c == '_') (render name)
      wired <- case wireArms of
        Just was | hasFun || converting -> mapM (\(c, ts) -> (,,) c ts <$> armWire ("mlc_arm_" <> pretty leaf <> "_" <> pretty c) ts (lookup c was)) arms'
        _ -> return [(c, ts, Nothing) | (c, ts) <- arms']
      ddefs <- CMS.gets rsDataDefs
      -- A generated template whose declaration has no definition: no
      -- instance of it can be spelled.
      dfails <- CMS.gets rsDataFailures
      when (not userMapped && T.any (== '$') cvText && Map.notMember gv ddefs) $
        CMS.modify $ \s -> s {rsErrors = ("the generated Rust type for " <> unTVar gv <> " cannot be defined from its declaration: "
          <> Map.findWithDefault "it does not resolve in Rust" gv dfails) : rsErrors s}
      -- An instance of a template names its arms at the arguments each
      -- arm's type takes.
      armRef <- case Map.lookup gv ddefs of
        Just dd | not userMapped, T.any (== '$') cvText -> do
          args <- mapM (\(p, t) -> (,) p <$> rustFieldType t) (zipPrefix (ddTypeParams dd) (tyArgs ps))
          let headName = T.takeWhile (/= '<') (render name)
          return $ \c -> pretty (headName <> "_" <> c) <> RP.paramList [d | p <- armDataParams dd c, Just d <- [lookup p args]]
        _ -> return (RP.armTypeName name)
      let impls = [RP.printVariantImpls [] name armRef wired | isJust wireArms]
      if userMapped
        then do
          -- A user-written arm is a tuple variant, one field per morloc
          -- field, walked at morloc's type of the field.
          fields <- mapM (\(c, ts) -> (,) c <$> mapM userField ts) arms
          CMS.modify $ \s -> s {rsUserArms = Map.insert (render name) fields (rsUserArms s)}
          let userWired = [(c, fs, mw) | ((c, fs), (_, _, mw)) <- zipSame fields wired]
          return [RP.printUserVariantImpls name userWired | isJust wireArms]
        else if Map.member gv ddefs && T.any (== '$') cvText
          -- A template is marshalled once for every instance
          -- ('templateDecls') unless some instance holds a function.
          then return (if Set.member gv perInstance then impls else [])
          else do
            CMS.modify $ \s -> s {rsNeedsNode = rsNeedsNode s || any (not . null . snd) arms'}
            let decl n = RP.printRustVariant n (RP.armTypeName n) (RP.armTypeName n) arms'
            -- An instance named by its arguments is the pool's own.
            if Map.member gv ddefs
              then return (decl name : impls)
              else (<> impls) <$> declareOrKeep gv decl name

    userField t = (\t' -> (t', isOptional t)) <$> rustFieldType t
    isOptional (OptionalF _) = True
    isOptional _ = False

    -- An arm whose fields include one that converts crosses as the tuple of
    -- its fields' wire forms. A field reached through closures, packers,
    -- lists, optionals and tuples alone converts in place; one that is not
    -- written as it is held otherwise converts through a helper pair built
    -- by the shared engine; a record holding closures converts them in its
    -- own marshalling.
    armWire :: MDoc -> [MDoc] -> Maybe [SerialAST] -> RustM (Maybe RP.ArmWire)
    armWire base ts (Just ss)
      | Just fields <- zipExact ts ss = do
          cfg <- loweringConfig
          convs <- mapIndexedM (conv cfg) fields
          if all isNothing convs
            then return Nothing
            else do
              u <- getCounter
              let slot v j = v <> "." <> pretty j
                  t = "__morloc_arm" <> pretty u
                  plain ty = (ty, \v -> parens v <> ".clone()", id)
                  convs' = [maybe (plain ty) id c | ((ty, _), c) <- zipSame fields convs]
              return . Just $
                RP.ArmWire
                  { RP.awType = RP.tupled1 [w | (w, _, _) <- convs']
                  , RP.awReify = \v -> RP.tupled1 [r (slot v j) | (j, (_, r, _)) <- indexed convs']
                  , RP.awReflect = \v -> "{ let" <+> t <+> "=" <+> v <> ";" <+> RP.tupled1
                      [f (slot t j) | (j, (_, _, f)) <- indexed convs'] <+> "}"
                  }
      where
        conv cfg j (_, s)
          | Just p <- wirePath s = do
              r <- renderReify p
              f <- renderReflect p
              w <- rustRawType s
              return (Just (w, r, f))
          | isSerializable s = return Nothing
          | otherwise = do
              (w, to, from) <- conversionHelpers cfg (base <> "_" <> pretty (j :: Int)) s
              return (Just (w, \v -> to <> "(&" <> parens v <> ")", \v -> from <> parens v))
    armWire _ _ _ = return Nothing

    loweringConfig = do
      facts <- CMS.gets rsSrcFacts
      pool <- CMS.gets rsPool
      userArms <- CMS.gets rsUserArms
      cscope <- CMS.gets rsCScope
      return (rustLowerConfig facts pool userArms cscope)

-- | Whether a type holds a function or suspension.
holdsFunR :: TypeF -> Bool
holdsFunR t = case t of
  FunF _ _ -> True
  _ -> any holdsFunR (childrenOf t)

-- | Whether the user maps this @data@ type to a Rust type of their own, whose
-- arms are tuple variants (RUST-4).
rustUserMapsVariant :: TVar -> Text -> RustM Bool
rustUserMapsVariant gv cvText = (\cscope -> userMapsVariantIn cscope gv cvText) <$> CMS.gets rsCScope

-- | Impls for every nullary @data@ type in the pool, plus the enum itself
-- unless the user maps it.
generateRustEnums :: [SerialManifold] -> RustM [MDoc]
generateRustEnums es = do
  named <- mapM (\(v, ps, ns) -> (\n -> (render n, (v, ps, ns))) <$> rustTypeOf (EnumF v ps ns))
                (collectRustEnums es)
  concat <$> mapM merged (Map.toList (Map.fromListWith (<>) [(n, [o]) | (n, o) <- named]))
  where
    -- Each Rust type gets its own impls, so one name serves one `data` type.
    merged (name, occs@((v, ps, _) : _)) =
      case nubOrd [gv | (FV gv _, _, _) <- occs] of
        [_] -> case mergeEnumOccurrences name (nubOrd [ns | (_, _, ns) <- occs]) of
          Right (Just ctors) -> makeOne (v, ps, ctors)
          Right Nothing -> return []
          Left msg -> failWith msg
        gvs -> failWith $ "the `data` types " <> MT.intercalate ", " (map unTVar gvs) <> " share the Rust name " <> name
    merged (_, []) = return []
    failWith :: Text -> RustM [MDoc]
    failWith msg = CMS.modify (\s -> s {rsErrors = msg : rsErrors s}) >> return []

    makeOne (FV gv (CV cvText), ps, ctors) = do
      userMapped <- cscopeDeclares gv cvText
      name <- rustTypeOf (EnumF (FV gv (CV cvText)) ps ctors)
      let impls = RP.printEnumImpls name ctors
      if userMapped
        then return [RP.printEnumChecks name ctors, impls]
        else (<> [impls]) <$> declareOrKeep gv (\n -> RP.printRustEnum n ctors) name

    -- True iff the concrete scope holds an entry for @gv@ whose body names
    -- @cvText@; that is what distinguishes a real per-language mapping from
    -- a name the compiler defaulted to the type's own.
    cscopeDeclares :: TVar -> Text -> RustM Bool
    cscopeDeclares gv cvText = do
      cscope <- CMS.gets rsCScope
      return $ case Map.lookup gv cscope of
        Just entries -> any (\(_, body, _, _, _) -> bodyName body == Just cvText) entries
        Nothing -> False

-- | The declaration of a generated type: set aside under the type's own name
-- for its package's file (GEN-6) or for the pool's private module (GEN-10),
-- else returned for the crate root under the given name.
declareOrKeep :: TVar -> (MDoc -> MDoc) -> MDoc -> RustM [MDoc]
declareOrKeep gv decl poolName = do
  public <- CMS.gets rsPublic
  homes <- CMS.gets rsTypeHomes
  case (Map.member gv public, Map.lookup gv homes) of
    (True, Just h) -> do
      CMS.modify $ \s -> s {rsPublicDecls = rsPublicDecls s <> [(gv, decl (pretty (typeHomeName h)))]}
      return []
    _ -> maybe (return [decl poolName]) (\path -> [] <$ keepPrivate path decl) . Map.lookup gv =<< CMS.gets rsPrivateData

-- | Set a declaration aside for the pool's private module, at its path from
-- the crate root.
keepPrivate :: Text -> (MDoc -> MDoc) -> RustM ()
keepPrivate q decl =
  let (path, leaf) = T.breakOnEnd "::" q
   in CMS.modify $ \st -> st {rsPrivateDecls = rsPrivateDecls st <> [(fromMaybe path (T.stripSuffix "::" path), decl (pretty leaf))]}

-- | Declare a generated record: in its package's file when it is public,
-- else in the pool's private module (GEN-10), which 'privateModuleTree'
-- writes once all are known.
declareRecord :: TVar -> (MDoc -> MDoc) -> RustM [MDoc]
declareRecord gv decl = do
  public <- CMS.gets rsPublic
  names <- CMS.gets rsRecordNames
  let q = Map.findWithDefault (unTVar gv) gv names
  if Map.member gv public
    then declareOrKeep gv decl (pretty (snd (T.breakOnEnd "::" q)))
    else [] <$ keepPrivate q decl

-- | The pool's private module tree, holding the generated types no
-- package's file holds (GEN-10).
privateModuleTree :: RustM [MDoc]
privateModuleTree = do
  decls <- CMS.gets rsPrivateDecls
  let byPath = Map.fromListWith (flip (<>)) [(maybe [] (T.splitOn "::") (T.stripPrefix "crate::" p), [d]) | (p, d) <- decls]
      tree pre = Map.fromListWith (<>) [(c, [(rest, ds)]) | (c : rest, ds) <- pre]
      renderTree entries =
        vsep $
          [d | ([], ds) <- entries, d <- ds]
            <> [ vsep ["pub mod" <+> pretty (rustModIdent c) <+> "{", indent 4 ("#[allow(unused_imports)] use crate::*;" <> line <> renderTree sub), "}"]
               | (c, sub) <- Map.toList (tree [(p, ds) | (p@(_ : _), ds) <- entries]) ]
  return [renderTree (Map.toList byPath) | not (null decls)]

-- | The marshalling of a generated record the pool marshals (GEN-14): one
-- generic impl, each field written as it is held, converted the same way
-- at every instance (its declared type names no parameter), or, when its
-- conversion depends on the arguments, through a trait for that field
-- implemented by the field's type at each instance. Nothing for a record
-- the pool never marshals.
recordImpls :: Bool -> GenDef -> MDoc -> [MDoc] -> RustM [MDoc]
recordImpls handle gd name params = do
  objectsOf <- CMS.gets rsRecordObjects
  facts <- CMS.gets rsSrcFacts
  pool <- CMS.gets rsPool
  userArms <- CMS.gets rsUserArms
  cscope <- CMS.gets rsCScope
  homesOf <- CMS.gets rsTypeHomes
  let gv = gdVar gd
      cfg = rustLowerConfig facts pool userArms cscope
      objects = Map.findWithDefault [] gv objectsOf
      converts fa = case fa of
        SerialClosure _ _ -> True
        _ -> not (isSerializable fa) || hasClosureOutsideNodes fa
      -- Names derived from the record are global to the crate, so they
      -- carry its package path.
      leaf = Map.findWithDefault (tvarIdentifier gv) gv homeKeys
      homeKeys = Map.map (\h -> encodeModulePath (typeHomePath h <> [typeHomeName h])) homesOf
      complain :: Text -> RustM ()
      complain msg = CMS.modify $ \st -> st {rsErrors = msg : rsErrors st}
      -- The parameters whose position a reference of the record to itself
      -- holds another type at.
      own = [p | (p, KindType) <- gdParams gd]
      swappedParams =
        unique [ p | (_, f) <- gdFields gd, (g, ps) <- selfRefs f, g == gv
                   , (p, a) <- zipPrefix own (tyArgs ps), paramOf a /= Just p ]
      selfRefs t = case t of
        RecF (FV g _) ps -> [(g, ps)]
        NamF _ (FV g _) ps _ -> (g, ps) : concatMap selfRefs (childrenOf t)
        _ -> concatMap selfRefs (childrenOf t)
  if null objects
    then return []
    else do
      planned <- mapIndexedM (field cfg converts leaf complain objects swappedParams) (gdFields gd)
      let fields4 = [f | (f, _, _) <- planned]
          wheres = ([w | (_, Just (w, _), _) <- planned], [w | (_, Just (_, w), _) <- planned])
          extras = concat [d | (_, _, d) <- planned]
          impls = RP.printRecordImplsWhere handle RP.RenderedFieldTypes name params (if null params then Nothing else Just wheres) fields4
      return (extras <> [impls])
  where
    -- One field: its marshalling, its where clauses (writing, reading),
    -- and the helpers and trait items it needs.
    field cfg converts leaf complain objects swappedParams i (k, declT) = do
      let fas = nubOrdOn (typeKey Map.empty) [fa | rs <- objects, Just fa <- [lookup k rs]]
          held = not (null (placeholders declT))
          fld = RP.rustFieldIdent k
      ty <- rustFieldType declT
      -- A field that refers to the record itself is bounded through the
      -- record's parameters: bounding its own type would require the
      -- record's impl at the field's arguments, which for a record nested
      -- at other arguments (`T b a` in `T a b`) never closes.
      let bounded tr
            | recursiveRecord (gdVar gd) [(k, declT)] =
                hcat (punctuate ", " [pretty (nativeParam p) <> ": " <> tr | p <- nativeParams gd])
            | otherwise = ty <> ": " <> tr
          plainWheres = if held then Just (bounded "::rustmorloc::ToVoidstar", bounded "::rustmorloc::FromVoidstar") else Nothing
          varWidth = isVarWidthF declT || held
      case filter converts fas of
        [] -> return ((fld, ty, varWidth, Nothing), plainWheres, [])
        cs@(c : _)
          | not held -> do
              when (length (nubOrd (map (typeKey Map.empty) cs)) > 1) $
                complain ("the field `" <> unKey k <> "` of the generated Rust type for " <> unTVar (gdVar gd) <> " converts two ways")
              nestedClosure c
              m <- marshal cfg (pretty leaf) i 0 c
              return ((fld, ty, True, Just m), Nothing, [])
          | otherwise -> do
              when (any (`elem` swappedParams) (placeholders declT)) $
                complain ("the generated Rust type for " <> unTVar (gdVar gd) <> " cannot convert its field `" <> unKey k
                            <> "`: the record refers to itself at other arguments, where the field holds another type; give "
                            <> unTVar (gdVar gd) <> " a Rust form, `record Rust => " <> unTVar (gdVar gd) <> " = \"...\"`")
              let tr = "MlcConv_" <> pretty leaf <> "_" <> pretty i
              byType <- mapM (\fa -> (\t -> (render t, fa)) <$> rustFieldType (serialAstToNativeType fa)) fas
              let groups = Map.fromListWith (flip (<>)) [(t, [fa]) | (t, fa) <- byType]
              sequence_
                [ complain ( "the generated Rust type " <> render name <> " is used at two morloc types that convert its field `"
                               <> unKey k <> "` differently, so one Rust type cannot hold both; give " <> unTVar (gdVar gd)
                               <> " a Rust form, `record Rust => " <> unTVar (gdVar gd) <> " = \"...\"`" )
                | (_, g) <- Map.toList groups, length (nubOrd [if converts fa then Just (typeKey Map.empty fa) else Nothing | fa <- g]) > 1 ]
              impls <- mapIndexedM
                (\j (t, g) -> case g of
                    fa : _ | converts fa -> do
                      nestedClosure fa
                      m <- marshal cfg (pretty leaf) i (j + 1) fa
                      let how = case m of
                            RP.PackMarshal raw to from -> RP.TraitPack raw to from
                            RP.ClosureMarshal reflect -> RP.TraitClosure reflect
                            RP.ViaTrait _ -> RP.TraitPlain
                      return [RP.printFieldTraitImpl tr (pretty t) i how]
                    _ -> return [RP.printFieldTraitImpl tr (pretty t) i RP.TraitPlain])
                (Map.toList groups)
              return ((fld, ty, True, Just (RP.ViaTrait tr)), Just (ty <> ": " <> tr, ty <> ": " <> tr), RP.printFieldTrait tr : concat impls)
      where
        nestedClosure fa = case fa of
          SerialClosure _ _ -> return ()
          _ | hasClosureOutsideNodes fa ->
                complain ("the field `" <> unKey k <> "` of the generated Rust type for " <> unTVar (gdVar gd)
                            <> " holds a function inside a container, which cannot cross into or out of a Rust pool yet; give "
                            <> unTVar (gdVar gd) <> " a Rust form, `record Rust => " <> unTVar (gdVar gd) <> " = \"...\"`")
            | otherwise -> return ()

    -- How a converting field is marshalled; its conversion functions go to
    -- the pool's helpers.
    marshal cfg leaf i j fa = case fa of
      SerialClosure _ _ -> do
        assembler <- rustReflectClosureAssembler fa
        return (RP.ClosureMarshal {RP.cmReflect = assembler})
      _ -> do
        (raw, to, from) <- conversionHelpers cfg ("mlc_conv_" <> leaf <> "_" <> pretty (i :: Int) <> "_" <> pretty (j :: Int)) fa
        return (RP.PackMarshal raw to from)

-- | A pool helper pair converting a value between its native type and the
-- form it crosses as, through the shared engine: the crossing type and the
-- names of the two functions, which take the native value by reference
-- and the crossing value by value.
conversionHelpers :: LowerConfig RustM -> MDoc -> SerialAST -> RustM (MDoc, MDoc, MDoc)
conversionHelpers cfg base fa = do
  ty <- rustFieldType (serialAstToNativeType fa)
  (toStmts, toE) <- nativeToWire cfg WireReturned "(*mlc_x)" fa
  (fromE, fromStmts) <- wireToNative cfg "mlc_r" fa
  raw <- rustRawType fa
  let to = base <> "_to"
      from = base <> "_from"
  CMS.modify $ \st -> st
    { rsConvHelpers =
        rsConvHelpers st
          <> [ vsep
                 [ "#[allow(non_snake_case, unused_variables)]"
                 , "fn" <+> to <> "(mlc_x: &" <> ty <> ") ->" <+> raw <+> "{"
                 , indent 4 (vsep (map RP.printStmt toStmts <> [RP.printExpr toE]))
                 , "}"
                 , "#[allow(non_snake_case, unused_variables)]"
                 , "fn" <+> from <> "(mlc_r:" <+> raw <> ") ->" <+> ty <+> "{"
                 , indent 4 (vsep (map RP.printStmt fromStmts <> [RP.printExpr fromE]))
                 , "}"
                 ]
             ]
    }
  return (raw, to, from)

-- | Choose the generated types this pool declares in a file of their own,
-- one per declaring module (GEN-6), and give them their paths from the crate
-- root (GEN-4). A type qualifies when its definition cannot depend on its
-- uses: a record with no parameters whose uses all have the same fields, a
-- `data` type with no parameters. Any other generated type is declared in
-- the pool's private module (GEN-10).
planRustPublic :: [SerialManifold] -> RustM ()
planRustPublic es = do
  depRoots <- CMS.gets rsDepNamespaces
  homes <- CMS.gets rsTypeHomes
  ddefs <- CMS.gets rsDataDefs
  cscope <- CMS.gets rsCScope
  defs <- CMS.gets rsGenDefs
  let unparameterized gv = case Map.lookup gv cscope of
        Just ((ps, _, _, _, _) : _) -> null ps
        _ -> False
      -- A type named like a prelude type would hide it in its own module,
      -- where native forms name the prelude type unqualified (`Vec<$1>`),
      -- so it stays in the pool under a pool-private name.
      nameOk gv = maybe False (not . (`Set.member` rustPreludeTypes) . typeHomeName) (Map.lookup gv homes)
      eligible gv = unparameterized gv && nameOk gv
      -- Every generated record the pool uses has one definition, from its
      -- declaration (GEN-9); one that refers to itself is a handle.
      selfRef gd = recursiveRecord (gdVar gd) (gdFields gd)
      recDefs = Map.filter ((== "struct") . gdForm) defs
      -- Rust refuses a generic parameter no field's type names (E0392); a
      -- parameter held only inside a record the pool keeps to itself is
      -- not named.
      usesParams gd = do
        tokens <- Set.fromList . concatMap (T.split (\c -> not (isAlphaNum c || c == '_')) . render) <$> mapM (rustTypeOf . snd) (gdFields gd)
        return (all ((`Set.member` tokens) . nativeParam) (nativeParams gd))
      -- A private type named like a prelude type would hide it in its
      -- module, so its name there is prefixed.
      privateLeaf n = if Set.member n rustPreludeTypes then "Mlc" <> n else n
      privateName gv = "crate::mlc_pool::" <> maybe ("_nohome::" <> privateLeaf (tvarIdentifier gv)) (\h -> render (rustModPath (typeHomePath h)) <> "::" <> privateLeaf (typeHomeName h)) (Map.lookup gv homes)
  vars <- filterM (\(FV gv (CV cv), _, _) -> (&&) (eligible gv) . not <$> rustUserMapsVariant gv cv)
    [o | o@(_, ps, _) <- collectRustVariants es, null ps]
  enums <- filterM (\(FV gv (CV cv), _, _) -> (&&) (eligible gv) . not <$> rustUserMapsVariant gv cv)
    [o | o@(_, ps, _) <- collectRustEnums es, null ps]
  allVars <- filterM (\(FV gv (CV cv), _, _) -> not <$> rustUserMapsVariant gv cv) (collectRustVariants es)
  allEnums <- filterM (\(FV gv (CV cv), _, _) -> not <$> rustUserMapsVariant gv cv) (collectRustEnums es)
  -- A type's place follows from its declaration alone (GEN-10): a file
  -- can name only what any crate can import -- the standard library, the
  -- language's own types, its parameters, and the generated types other
  -- files hold.
  ex <- CMS.gets rsExtras
  let known =
        Set.unions
          [ Map.keysSet recDefs, Map.keysSet ddefs
          , Set.fromList [gv | (FV gv _, _, _) <- allVars], Set.fromList [gv | (FV gv _, _, _) <- allEnums] ]
      -- An unused type (GEN-6) is declared only where a sourced file can name
      -- it, its package's file, and only when it can be written there.
      writable gv = Set.notMember gv known && nameOk gv && spellableHome gv
      spellableHome gv = and [not (Set.member c rustUnspellable) && isIdentifier c | Just h <- [Map.lookup gv homes], c <- typeHomePath h]
      exRecs0 =
        Map.filterWithKey
          (\gv gd -> writable gv && all (isIdentifier . nativeParam) (nativeParams gd) && all ((`Set.notMember` rustUnspellable) . unKey . fst) (gdFields gd))
          (exRecords ex)
      exDatas0 = Map.filterWithKey (\gv dd -> writable gv && all (isIdentifier . nativeParam) (nativeDataParams dd)) (exData ex)
      exVars0 = Map.filterWithKey (\gv _ -> writable gv) (exVariants ex)
      exEnums0 = Map.filterWithKey (\gv _ -> writable gv) (exEnums ex)
      -- An unused type one of whose names another type's would take is left
      -- out.
      armsOf =
        Map.fromList
          ( [(gv, [c | (c, _ : _) <- arms]) | (FV gv _, _, arms) <- allVars]
              <> [(gv, [c | (c, _ : _) <- ddArms dd]) | (gv, dd) <- Map.toList (ddefs <> exDatas0)]
              <> [(gv, [c | (c, _ : _) <- arms]) | (gv, arms) <- Map.toList exVars0] )
      namesFor gv = case Map.lookup gv homes of
        Nothing -> []
        Just h ->
          let n = qualifiedRustName h
           in n : [n <> "Fields" | Just gd <- [Map.lookup gv (recDefs <> exRecs0)], selfRef gd]
                <> [n <> "_" <> c | c <- Map.findWithDefault [] gv armsOf]
      owners =
        Map.fromListWith Set.union
          [ (n, Set.singleton gv)
          | gv <- Set.toList (Set.unions [known, Map.keysSet exRecs0, Map.keysSet exDatas0, Map.keysSet exVars0, Map.keysSet exEnums0])
          , n <- namesFor gv ]
      clashing = Set.unions [os | os <- Map.elems owners, Set.size os > 1]
      unclashed :: Map.Map TVar x -> Map.Map TVar x
      unclashed = Map.filterWithKey (\gv _ -> Set.notMember gv clashing)
      candRecs = unclashed exRecs0
      candDatas = unclashed exDatas0
      candVars = unclashed exVars0
      candEnums = unclashed exEnums0
      extraNames = Set.unions [Map.keysSet candRecs, Map.keysSet candDatas, Map.keysSet candVars, Map.keysSet candEnums]
  let candidates = Map.filterWithKey (\gv gd -> nameOk gv && all (isIdentifier . nativeParam) (nativeParams gd)) recDefs
      nameAll pub = Map.mapWithKey (\gv _ -> if Set.member gv pub then maybe (privateName gv) qualifiedRustName (Map.lookup gv homes) else privateName gv) recDefs
      generated = Set.unions [Map.keysSet recDefs, Set.fromList [gv | (FV gv _, _, _) <- allVars], Set.fromList [gv | (FV gv _, _, _) <- allEnums], extraNames]
      placed =
        placeTypes (rustImportable (Map.keysSet depRoots) Set.empty Set.empty) generated . Map.fromList $
          [(gv, map snd (gdFields gd)) | (gv, gd) <- Map.toList (candidates <> candRecs)]
            <> [(gv, concatMap snd arms) | (FV gv _, _, arms) <- vars]
            <> [(gv, concatMap snd arms) | (gv, arms) <- Map.toList candVars]
            <> [(gv, []) | (FV gv _, _, _) <- enums]
            <> [(gv, []) | gv <- Map.keys candEnums]
            <> [(gv, concatMap snd (ddArms dd)) | (gv, dd) <- Map.toList (ddefs <> candDatas), nameOk gv, all (isIdentifier . nativeParam) (nativeDataParams dd)]
      -- Only a placed type has a name to be written under.
      exRecs = Map.restrictKeys candRecs placed
      exDatas = Map.restrictKeys candDatas placed
      exVars = Map.restrictKeys candVars placed
      exEnumCands = Map.restrictKeys candEnums placed
      recPublic = Set.intersection placed (Map.keysSet candidates)
      extraRecNames = Map.fromList [(gv, qualifiedRustName h) | gv <- Map.keys exRecs, Just h <- [Map.lookup gv homes]]
  CMS.modify $ \s -> s {rsRecords = recDefs, rsRecordNames = nameAll recPublic <> extraRecNames}
  unnamed <- filterM (fmap not . usesParams) (Map.elems recDefs)
  let public = placed
      -- The `data` types with one declaration for every use.
      ownData =
        Map.keysSet ddefs
          <> Set.fromList [gv | (FV gv _, ps, _) <- allVars, null ps]
          <> Set.fromList [gv | (FV gv (CV cv), _, _) <- allEnums, not (T.any (== '$') cv)]
      names = Map.fromList [(gv, qualifiedRustName h) | gv <- Set.toList public, Just h <- [Map.lookup gv homes]]
      handles = Map.keysSet (Map.filter selfRef (recDefs <> exRecs))
      badWords =
        [ (gv, c)
        | gv <- Set.toList (Set.union public (Map.keysSet recDefs)), Just h <- [Map.lookup gv homes]
        , c <- typeHomePath h, Set.member c rustUnspellable || not (isIdentifier c)
        ]
  -- Every use of a generated record is an instance of its definition
  -- (GEN-9). A user-mapped record's unpacked use is a tuple, never its form.
  uses <- CMS.gets rsRecordUses
  forM_ (disagreements recDefs uses) $ \(gv, d) -> do
    msg <- case d of
      FieldDiffers k decl use -> do
        dr <- render <$> rustTypeOf decl
        ur <- render <$> rustTypeOf use
        return ("the generated Rust type for " <> unTVar gv <> " cannot serve one of its uses: " <> fieldDiffersText dr ur k decl use
                 <> "; give " <> unTVar gv
                 <> " a Rust form, `record Rust => " <> unTVar gv <> " = \"...\"`")
      Unmatched e -> return ("the generated Rust type for " <> unTVar gv <> " cannot serve one of its uses: " <> e)
    CMS.modify $ \s -> s {rsErrors = msg : rsErrors s}

  CMS.modify $ \s -> s
    { rsPublic = names
    , rsPrivateData = Map.fromSet privateName (Set.difference ownData placed)
    , rsHandles = handles
    , rsErrors =
        [ "the generated Rust type for " <> unTVar (gdVar gd) <> " cannot be written: a parameter its declaration"
            <> " holds is spelled by none of its fields' Rust forms; give it a Rust form, `record Rust => "
            <> unTVar (gdVar gd) <> " = \"...\"`"
        | gd <- unnamed ]
          <> [ "the generated Rust type for " <> unTVar gv <> " cannot be written: its package path would hold `" <> c
            <> "`, which Rust cannot spell as a module name"
             | (gv, c) <- badWords ]
          <> [ "the generated Rust name " <> n <> " would name both " <> T.intercalate " and " (map unTVar gvs)
             | (n, gvs) <- Map.toList (Map.fromListWith (flip (<>)) ([(n, [gv]) | (gv, n) <- Map.toList names] <> [(n <> "Fields", [gv]) | (gv, n) <- Map.toList names, Set.member gv handles]
                   <> [ (n <> "_" <> c, [gv])
                      | (gv, arms) <- Map.toList (Map.fromList ([(gv, arms) | (FV gv _, _, arms) <- vars] <> [(gv, ddArms dd) | (gv, dd) <- Map.toList ddefs]))
                      , Just n <- [Map.lookup gv names]
                      , (c, _ : _) <- arms
                      ]))
             , length gvs > 1 ]
          <> rsErrors s
    }
  -- Each record derives Debug and PartialEq, and Default, where every
  -- field's type does: a builtin, a standard container, a parameter, a
  -- generated enum (not Default) or another such record.
  errors0 <- CMS.gets rsErrors
  let allRecs = Map.filter (not . selfRef) (recDefs <> exRecs)
  fieldTexts <- mapM (\gd -> concatMap (rustPaths . render) <$> mapM (rustFieldType . snd) (gdFields gd)) allRecs
  enumTexts <- Set.fromList . concatMap (rustPaths . render) <$> mapM rustTypeOf
    ([EnumF fv ps ns | (fv, ps, ns) <- allEnums] <> [EnumF (FV gv (CV (unTVar gv))) [] ns | (gv, ns) <- Map.toList exEnumCands])
  recNames <- CMS.gets rsRecordNames
  CMS.modify $ \s -> s {rsErrors = errors0}
  let paramNames gv = maybe Set.empty (Set.fromList . map nativeParam . nativeParams) (Map.lookup gv allRecs)
      builtin p =
        Set.member p (Set.fromList ["i8", "i16", "i32", "i64", "i128", "isize", "u8", "u16", "u32", "u64", "u128", "usize", "f32", "f64", "bool", "char", "String", "Vec", "Option", "Box"])
          || any (`T.isPrefixOf` p) ["std::collections::", "::std::collections::"] || T.all isDigit p
      qualifying withEnums = go (Map.keysSet allRecs)
        where
          go ok =
            let named = Set.fromList [n | (gv, n) <- Map.toList recNames, Set.member gv ok]
                allowed gv p = builtin p || Set.member p named || Set.member p (paramNames gv) || (withEnums && Set.member p enumTexts)
                ok' = Set.filter (\gv -> all (allowed gv) (Map.findWithDefault [] gv fieldTexts)) ok
             in if ok' == ok then ok else go ok'
      eqLike = qualifying True
      defaultable = qualifying False
  CMS.modify $ \s -> s
    { rsRecordDerives =
        Map.fromList
          [ (gv, ["Debug", "PartialEq"] <> ["Default" | Set.member gv defaultable])
          | gv <- Set.toList eqLike ]
    }
  derives <- CMS.gets rsRecordDerives
  -- The unused types are declared in their packages' files
  -- alone, with no marshalling.
  let declareExtra :: TVar -> (MDoc -> MDoc) -> RustM ()
      declareExtra gv decl = case Map.lookup gv homes of
        Just h ->
          CMS.modify $ \s -> s {rsPublicDecls = rsPublicDecls s <> [(gv, decl (pretty (typeHomeName h)))]}
        Nothing -> return ()
  forM_ (Map.toList exRecs) $ \(gv, gd) -> do
    fields <- mapM (\(k, t) -> (,) (RP.rustFieldIdent k) <$> rustFieldType t) (gdFields gd)
    let params = map (pretty . nativeParam) (nativeParams gd)
        decl n = if selfRef gd then RP.printRustHandle n params fields else RP.printRustStruct n params (Map.findWithDefault [] gv derives) fields
    declareExtra gv decl
  forM_ (Map.toList exDatas) $ \(gv, dd) -> do
    arms' <- mapM (\(c, ts) -> (,) c <$> mapM rustFieldType ts) (ddArms dd)
    let generics ps = RP.paramList (map (pretty . nativeParam) ps)
        armDecl n c = pretty (render n <> "_" <> c) <> generics (armDataParams dd c)
        decl n = RP.printRustVariant (n <> generics (nativeDataParams dd)) (armDecl n) (armDecl n) arms'
    when (any (not . null . snd) arms') $ CMS.modify $ \s -> s {rsNeedsNode = True}
    declareExtra gv decl
  forM_ (Map.toList exVars) $ \(gv, arms) -> do
    arms' <- mapM (\(c, ts) -> (,) c <$> mapM rustFieldType ts) arms
    when (any (not . null . snd) arms') $ CMS.modify $ \s -> s {rsNeedsNode = True}
    declareExtra gv (\n -> RP.printRustVariant n (RP.armTypeName n) (RP.armTypeName n) arms')
  forM_ (Map.toList exEnumCands) $ \(gv, ctors) ->
    declareExtra gv (\n -> RP.printRustEnum n ctors)

-- | Whether a rendered Rust type names only what a crate of generated
-- types can import (GEN-10): the standard library, the language's own and
-- prelude types, paths under the given dependency namespaces (GEN-7), the
-- given generated types, and the given parameters.
rustImportable :: Set.Set Text -> Set.Set Text -> Set.Set Text -> Text -> Bool
rustImportable roots known params = all ok . rustPaths
  where
    ok p
      | Set.member p known = True
      | T.isInfixOf "::" p && Set.member (nameRoot p) roots = True
      | Set.member p params = True
      | Set.member p rustOwnTypes = True
      | any (`T.isPrefixOf` p) ["::std::", "std::", "::core::", "core::"] = True
      | T.all isDigit p = True
      | otherwise = False
    rustOwnTypes =
      Set.fromList
        [ "i8", "i16", "i32", "i64", "i128", "isize", "u8", "u16", "u32", "u64", "u128", "usize"
        , "f32", "f64", "bool", "char", "str", "String", "Vec", "Option", "Box", "dyn", "Fn", "Send", "Sync", "static"
        ]

-- | The paths a Rust text names, each with its separators: `a::b::C`.
rustPaths :: Text -> [Text]
rustPaths t = case T.uncons t of
  Nothing -> []
  Just (c, _)
    | isAlphaNum c || c == '_' || c == ':' ->
        let (p, rest) = T.span (\x -> isAlphaNum x || x == '_' || x == ':') t
         in [T.dropWhileEnd (== ':') p | T.any (\x -> isAlphaNum x || x == '_') p] <> rustPaths rest
    | otherwise -> rustPaths (T.drop 1 t)

-- | A generated type's path from the crate root (GEN-4).
qualifiedRustName :: TypeHome -> Text
qualifiedRustName h = "crate::mlc::types::" <> render (rustModPath (typeHomePath h)) <> "::" <> typeHomeName h

-- | A package path below @crate::mlc::types@, each keyword written as a raw
-- identifier.
rustModPath :: [Text] -> MDoc
rustModPath = pretty . T.intercalate "::" . map rustModIdent

rustModIdent :: Text -> Text
rustModIdent c
  | Set.member c rustReservedWords = "r#" <> c
  | otherwise = c

-- | Types of the Rust prelude, which no generated type may be named.
rustPreludeTypes :: Set.Set Text
rustPreludeTypes =
  Set.fromList
    [ "Vec", "String", "Option", "Result", "Box", "Some", "None", "Ok", "Err", "ToString", "ToOwned"
    , "Fn", "FnMut", "FnOnce", "Send", "Sync", "Sized", "Unpin", "Clone", "Copy", "Drop", "Default"
    , "Eq", "PartialEq", "Ord", "PartialOrd", "Iterator", "IntoIterator", "DoubleEndedIterator"
    , "ExactSizeIterator", "Extend", "FromIterator", "From", "Into", "TryFrom", "TryInto", "AsRef", "AsMut"
    ]

-- | Module path components Rust cannot spell even as raw identifiers.
rustUnspellable :: Set.Set Text
rustUnspellable = Set.fromList ["crate", "self", "super", "Self"]

-- | The files of the generated types set aside in 'rsPublicDecls', one per
-- package, and the module tree that includes them at the crate root.
rustTypeFiles :: Map.Map TVar TypeHome -> Bool -> Bool -> [(TVar, MDoc)] -> ([([Text], Text)], [MDoc])
rustTypeFiles homes needsHook needsNode decls = (files, [tree | needsHook || needsNode || not (null files)])
  where
    byPath = Map.fromListWith (flip (<>)) [(typeHomePath h, [d]) | (gv, d) <- decls, Just h <- [Map.lookup gv homes]]
    files =
      [ ( p
        , render . vsep $
            [ "// Generated by morloc; do not edit."
            , "#[allow(unused_imports)]"
            , "use crate::*;"
            ] <> ds
              <> [""]
        )
      | (p, ds) <- Map.toList byPath
      ]
    -- The release hook every generated arm and handle drops through
    -- (STATE-8), beside the module tree of the generated files.
    tree =
      vsep
        [ "pub mod mlc {"
        , if needsHook then "pub fn rec_release<T>(a: ::std::sync::Arc<T>) { ::rustmorloc::rec_release(a) }" else ""
        , if needsNode then vsep [RP.printRustNode "::rustmorloc::rec_release", RP.printRustNodeImpls] else ""
        , if null files then "" else rustTypesModule "../../types/rust/mlc/types/" (map fst files)
        , "}"
        ]

-- | The @types@ module of a crate's @mlc@ module: one module per generated
-- file path, each including its file from below the given directory.
rustTypesModule :: Text -> [[Text]] -> MDoc
rustTypesModule dir paths = "pub mod types {" <+> hsep (map node (grouped paths [])) <+> "}"
  where
    grouped ps prefix =
      [ (c, prefix <> [c], [rest | (c' : rest) <- ps, c' == c])
      | c <- unique [c | (c : _) <- ps]
      ]
    node (c, full, rests) =
      "pub mod" <+> pretty (rustModIdent c) <+> "{"
        <+> (if [] `elem` rests then "include!(" <> dquotes (pretty (dir <> T.intercalate "/" full <> ".rs")) <> ");" else "")
        <+> hsep (map node (grouped (filter (not . null) rests) full))
        <+> "}"

-- | The root of a standalone crate holding a program's generated Rust types
-- (GEN-13): the @mlc@ module a pool supplies, with a release that drops
-- plainly, since outside a pool there is no runtime drain.
rustStandaloneLib :: [[Text]] -> Text
rustStandaloneLib paths =
  render . vsep $
    [ "// Generated by morloc; do not edit."
    , "#![allow(dead_code, non_camel_case_types)]"
    , "pub mod mlc {"
    , "pub fn rec_release<T>(a: ::std::sync::Arc<T>) { drop(a) }"
    , RP.printRustNode "crate::mlc::rec_release"
    , rustTypesModule "../mlc/types/" paths
    , "}"
    , ""
    ]

-- | Rust keywords, written as raw identifiers in a generated module path.
rustReservedWords :: Set.Set Text
rustReservedWords =
  Set.fromList
    [ "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern"
    , "false", "fn", "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub"
    , "ref", "return", "self", "Self", "static", "struct", "super", "trait", "true", "type", "unsafe"
    , "use", "where", "while", "abstract", "become", "box", "do", "final", "macro", "override", "priv"
    , "typeof", "unsized", "virtual", "yield", "try", "gen"
    ]

-- | Emit a struct definition (only for autogenerated @= "struct"@ records) plus
-- @ToVoidstar/FromVoidstar@ impls for every record used in the pool. User-mapped
-- records provide their own struct (in sourced Rust), so only the impls are
-- emitted for them.
generateRustStructs :: Map.Map Int ([SerialAST], [SerialAST], SerialAST) -> [SerialManifold] -> RustM [MDoc]
generateRustStructs closureAsts es = do
  poolAsts <- CMS.gets rsPoolAsts
  let crossed = collectRustRecords poolAsts es
      nameOf (v, ps, rs) = render <$> rustTypeOf (NamF NamRecord v ps rs)
  keyed <- concat <$> mapM makeOne crossed
  crossedNames <- Set.fromList <$> mapM nameOf [r | r@(FV _ cv, _, _) <- crossed, cv /= CV "struct"]
  checks <- forM (nativeUserRecords es) $ \r@(FV gv _, _, rs) -> do
    name <- nameOf r
    if Set.member name crossedNames
      then return []
      else do
        CMS.modify $ \s -> s {rsUserRecords = Map.insert name rs (rsUserRecords s)}
        fields <- mapM (oneField gv (pretty name)) rs
        return [(name, checkFields (pretty name) fields)]
  -- A Rust struct gets one impl. Instantiations of a user-mapped record that
  -- render the same struct must agree on its fields (they differ only in
  -- parameters no field uses); otherwise one struct cannot hold both.
  let users = Map.fromListWith (flip (<>))
        [(render n, [(gv, render (fieldSig fs))]) | (Just (n, gv, fs), _) <- keyed]
  forM_ (Map.toList users) $ \(n, xs) -> case (nubOrd (map fst xs), nubOrd (map snd xs)) of
    ([_], [_]) -> return ()
    (gvs@(_ : _ : _), _) -> rustError $
      "the records " <> T.intercalate ", " (map unTVar gvs) <> " are all mapped to the Rust struct " <> n
        <> ", whose marshalling only one of them can have"
    _ -> rustError $
      "the Rust struct " <> n <> " is the form of a record used at instantiations whose field types differ;"
        <> " map the record to a generic struct that takes the varying parameters"
  return (firstPerStruct Set.empty keyed <> Map.elems (Map.fromList (concat checks)))
  where
    rustError :: Text -> RustM ()
    rustError msg = CMS.modify (\s -> s {rsErrors = msg : rsErrors s})
    fieldSig fs = hsep [fld <> ":" <+> ty | (fld, ty, _) <- fs]
    firstPerStruct _ [] = []
    firstPerStruct seen ((Nothing, d) : rest) = d : firstPerStruct seen rest
    firstPerStruct seen ((Just (n, _, _), d) : rest)
      | Set.member (render n) seen = firstPerStruct seen rest
      | otherwise = d : firstPerStruct (Set.insert (render n) seen) rest
    -- Each record's closure fields (keyed by the record's general TVar + field
    -- Key), harvested from every (de)serialization site; the 'SerialClosure'
    -- carries the arg/result wire schemas the reify/reflect need. Duplicate keys
    -- (the same record with a closure field at different arities) keep the last.
    -- A record is also reached through a CLOSURE's captured or bound
    -- arguments, whose wire forms no manifold serializes directly -- the
    -- closure's own dispatch wrapper is what deserializes them. Harvesting
    -- only the manifolds leaves such a record without marshalling, and the
    -- generated wrapper then fails to compile against it.
    closureObjects =
      [ o
      | (caps, bnds, res) <- Map.elems closureAsts
      , ast <- caps <> bnds <> [res]
      , o <- serialObjectsOfAST ast
      ]
    harvest :: Map.Map (TVar, Key) SerialAST
    harvest =
      Map.fromList
        [ ((g, k), s)
        | (FV g _, flds) <- concatMap collectSerialObjects es <> closureObjects
        , (k, s@(SerialClosure _ _)) <- flds
        ]

    -- A function field (needs `Arc<dyn Fn>` boxing + reify/reflect); a
    -- suspension field is one of arity zero.
    isFunF = isFunctionTypeF

    -- The marshalling strategy for a field: a function field that has a harvested
    -- crossing 'SerialClosure' gets reify/reflect; anything else is plain. A
    -- function field with NO harvest hit returns Nothing -- it is used natively
    -- but never crosses in this pool, so its record stays struct-only.
    fieldMarshal :: TVar -> Key -> TypeF -> RustM (Maybe RP.ClosureMarshal)
    fieldMarshal g k ty
      | isFunF ty = case Map.lookup (g, k) harvest of
          Just s@(SerialClosure _ _) -> do
            assembler <- rustReflectClosureAssembler s
            return $ Just RP.ClosureMarshal {RP.cmReflect = assembler}
          _ -> return Nothing
      | otherwise = return Nothing

    makeOne :: (FVar, [ArgF], [(Key, TypeF)]) -> RustM [(Maybe (MDoc, TVar, [(MDoc, MDoc, Bool)]), MDoc)]
    makeOne (v@(FV gv _), ps, rs) = case v of
      -- A generated record is defined from its declaration (GEN-9) and
      -- marshalled by one impl ('recordImpls', GEN-14).
      FV _ (CV "struct") -> do
        records <- CMS.gets rsRecords
        case Map.lookup gv records of
          Nothing -> return []
          Just gd -> do
            names <- CMS.gets rsRecordNames
            handle <- Set.member gv <$> CMS.gets rsHandles
            derives <- Map.findWithDefault [] gv <$> CMS.gets rsRecordDerives
            let name = pretty (Map.findWithDefault (unTVar gv) gv names)
                params = map (pretty . nativeParam) (nativeParams gd)
            -- A field holding a parameter has the width of its argument,
            -- which may vary.
            fields <- mapM (\(k, t) -> (\ty -> (RP.rustFieldIdent k, ty, isVarWidthF t || not (null (placeholders t)))) <$> rustFieldType t) (gdFields gd)
            let printDecl n
                  | handle = RP.printRustHandle n params [(fld, ty) | (fld, ty, _) <- fields]
                  | otherwise = RP.printRustStruct n params derives [(fld, ty) | (fld, ty, _) <- fields]
            decl <- declareRecord gv printDecl
            impls <- recordImpls handle gd name params
            return $ map ((,) Nothing) (decl <> impls)
      -- User-mapped record: the user writes the (monomorphic) struct, so only the
      -- marshalling impls are emitted, with concrete field types. A closure field
      -- reifies/reflects in place (via 'fieldMarshal'); the impl is emitted only
      -- when EVERY function field has a harvested crossing site, else struct-only.
      FV _ (CV _) -> do
        -- The struct's name at this instantiation: a template the user
        -- wrote takes this occurrence's arguments.
        name <- rustTypeOf (NamF NamRecord v ps rs)
        CMS.modify $ \s -> s {rsUserRecords = Map.insert (render name) rs (rsUserRecords s)}
        typed <- mapM (\r -> (,) r <$> oneField gv name r) rs
        marshalled <- mapM (\((k, ty), (fld, ty', w)) -> (,) ty . (,,,) fld ty' w <$> fieldMarshal gv k ty) typed
        let fields4 = map snd marshalled
            -- Emit the impl only when EVERY function field has a harvested marshal
            -- (a non-function field imposes no requirement); else struct-only.
            emitImpl = and [not (isFunF ty) || isJust m | (ty, (_, _, _, m)) <- marshalled]
        return [(Just (name, gv, map snd typed), if emitImpl then RP.printRecordImpls RP.StructFieldTypes name [] fields4 else checkFields name (map snd typed))]

    -- The fields' types are checked by the marshalling impl; a struct that
    -- has none is checked alone (REC-8).
    checkFields :: MDoc -> [(MDoc, MDoc, Bool)] -> MDoc
    checkFields name fields =
      "const _: fn(&" <> name <> ") = |r| {" <+> hsep [RP.userFieldHeld ty ("&r." <> fld) <> ";" | (fld, ty, _) <- fields] <+> "};"

    -- Render one field's (name, type, is-variable-width). A self-optional
    -- (?self) is boxed so the recursive cycle is Sized.
    oneField :: TVar -> MDoc -> (Key, TypeF) -> RustM (MDoc, MDoc, Bool)
    oneField selfGv selfName (k, ty) = do
      handles <- CMS.gets rsHandles
      ty' <- case ty of
        OptionalF inner | refersTo selfGv inner, not (Set.member selfGv handles) -> return $ "::std::option::Option<::std::boxed::Box<" <> selfName <> ">>"
        _ -> rustFieldType ty
      return (RP.rustFieldIdent k, ty', isVarWidthF ty)


-- | Conservative: only pure fixed-width scalar (and all-fixed tuple) fields let
-- a record short-circuit shm_size to schema.width. Anything variable-region
-- (Str/Vec/Option/record) or unknown counts as variable (always safe -- a false
-- \"variable\" just uses the correct per-field sum).
isVarWidthF :: TypeF -> Bool
isVarWidthF (VarF (FV (TV gv) _)) = gv == "Str"
isVarWidthF (AppF (VarF (FV (TV gv) _)) ts)
  | isTupleName gv = any isVarWidthF (tyArgs ts)
isVarWidthF _ = True

-- | Lower a manifold body in its own ownership scope: the manifold's
-- holdings, and its enclosing manifold's for its captures. Because this
-- extends the Reader environment with 'local' rather than mutating state,
-- the scope is purely lexical.
withManifoldScope :: Holdings -> Set.Set Int -> RustM a -> RustM a
withManifoldScope hs carried =
  local (\e -> e {oeLoopCarried = carried, oeHoldings = hs, oeParentHoldings = oeHoldings e, oeWireLets = Set.empty})

-- | OWN-12: the lets of a serial manifold that decode a parameter only to
-- pass it to sourced functions, which may read it where it arrived.
wireLets :: SrcFacts -> SerialManifold -> Set.Set Int
wireLets facts sm@(SerialManifold _ _ _ _ body) = go (RS body) `Set.difference` loopCarriedIdsSM sm
  where
    go n = case n of
      RS (ManS _) -> Set.empty
      RSM _ -> Set.empty
      RNM _ -> Set.empty
      RLS _ -> Set.empty
      RLN _ -> Set.empty
      _ -> here n <> Set.unions (map go (rnodeChildren n))

    here n = case rnodeLet n of
      Just (i, RN (DeserializeN _ ast (BndVarS _ _)), b)
        | Just isList <- viewed ast, onlyPassed isList i b -> Set.singleton i
      _ -> Set.empty

    viewed (SerialPrim _ PStr) = Just False
    viewed (SerialList _ _ _ _ (SerialEnum {})) = Just True
    viewed (SerialList _ _ _ _ (SerialPrim _ p))
      | primIsReal p || (primIsInteger p && p `notElem` [PInt, PUInt]) = Just True
    viewed _ = Nothing

    onlyPassed isList i n = case n of
      RN (AppExeN _ (SrcCallP _ src) args)
        | not (srcOperator src)
        , (firstGroup : _) <- provideClosure src [0 .. length args - 1] ->
            and
              [ if readsLocal i a then j `elem` firstGroup && takes isList src j else onlyPassed isList i (argNode a)
              | (j, a) <- indexed args
              ]
      RSM _ -> not (usesIndex i n)
      RNM _ -> not (usesIndex i n)
      RUse j -> i /= j
      RN (LetVarON _ j _ _) -> i /= j
      RN (BndVarON _ j _ _) -> i /= j
      _ -> all (onlyPassed isList i) (rnodeChildren n)

    argNode (NativeArgExpr x) = RN x
    argNode (NativeArgManifold nm) = RNM nm

    readsLocal i (NativeArgExpr (LetVarON _ j _ _)) = i == j
    readsLocal i (NativeArgExpr (BndVarON _ j _ _)) = i == j
    readsLocal _ _ = False

    takes isList src j =
      maybe False (elem (j, (False, False)) . indexed) (Map.lookup (srcKey src) (sfTypeVars facts))
        && maybe False (elem (j, isList) . indexed) (Map.lookup (srcKey src) (sfLists facts))

-- | Track how each manifold holds its locals as the body is folded, so a
-- reference (@&T@) is told from an owned value. For a native-loop manifold
-- the loop-carried locals are additionally recorded (for the @let mut@ /
-- never-move handling).
rustSurround :: SurroundManifoldM RustM PoolDocs PoolDocs LowS LowN (TypeS, PoolDocs) LowArg
rustSurround =
  defaultValue
    { surroundSerialManifoldM = \recurse sm ->
        withManifoldScope (localHoldings "Rust" rustArgIsRef (InSerial sm)) (loopCarriedIdsSM sm) $ do
          facts <- CMS.gets rsSrcFacts
          local (\e -> e {oeWireLets = wireLets facts sm}) (recurse sm)
    , surroundNativeManifoldM = \recurse nm ->
        withManifoldScope (localHoldings "Rust" rustArgIsRef (InNative nm)) Set.empty (recurse nm)
    }

-- | A getter of one field of a tuple a let holds: the let and the field.
tupleFieldTake :: NativeExpr -> Maybe (Int, Int)
tupleFieldTake e = case placeOf e of
  Just (Place j RootLet t ((PField [Left k], _) :| []))
    | PatN _ (PatGet _ [] _) <- e
    , rustFieldsAfterTake True t [Left k] -> Just (j, k)
  _ -> Nothing

-- | A field of a tuple is moved out of its place alone, so the other fields
-- stay readable ('rustTakeGetterWith'), where a let holds the tuple. A tuple
-- cannot implement Drop.
rustFieldsAfterTake :: Bool -> TypeF -> [Either Int Text] -> Bool
rustFieldsAfterTake True (AppF (VarF (FV (TV gv) _)) _) [Left _] = isTupleName gv
rustFieldsAfterTake _ _ _ = False

-- | No tag test may follow a take (see the projection-consume golden's
-- secondMatchRust).
rustCaps :: Scope -> OwnCaps
rustCaps cscope = OwnCaps {ocCheap = rustIsCopy, ocTagAfterTake = False, ocFieldsAfterTake = rustFieldsAfterTake, ocLends = lends, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
  where
    -- RUST-4: an optional field of a user-written enum may sit behind a
    -- pointer, leaving no optional value in memory to lend.
    lends (IntrinsicN (OptionalF _) IntrCtorField _ (s : _)) = case typeFof s of
      VariantF (FV gv (CV cv)) _ _ -> not (userMapsVariantIn cscope gv cv)
      _ -> True
    lends _ = True

-- | Whether the user maps a `data` type to a Rust type of their own.
userMapsVariantIn :: Scope -> TVar -> Text -> Bool
userMapsVariantIn cscope gv cvText = case Map.lookup gv cscope of
  Just entries -> any (\(_, body, _, _, _) -> bodyName body == Just cvText) entries
  Nothing -> False

translateSegment :: SerialManifold -> RustM MDoc
translateSegment m0 = do
  resetCounter
  pp <- CMS.gets rsPool
  facts <- CMS.gets rsSrcFacts
  userArms <- CMS.gets rsUserArms
  cscope <- CMS.gets rsCScope
  let cfg = rustLowerConfig facts pp userArms cscope
  mc <- rustMemberCaps m0
  before <- CMS.gets rsLocalSet
  -- A by-value form's calls are rendered by the by-reference form's plan,
  -- so each call chooses its form ('rustTwinCall').
  lowered <-
    lowerSegment mc pp before m0
      SegmentLower
        { slRef = \_ body -> renderPoolDocs <$> surroundFoldSerialManifoldM rustSurround (defaultFoldRules cfg) body
        , slTwin = \_ nm -> poolCompleteManifolds <$> surroundFoldNativeManifoldM rustSurround (defaultFoldRules cfg) nm
        , slFaults = \es -> CMS.modify (\st -> st {rsSchemaFaults = es <> rsSchemaFaults st})
        , slViolations = \vs -> CMS.modify (\st -> st {rsOwnViolations = rsOwnViolations st <> vs})
        , slUndecided = \us -> CMS.modify (\st -> st {rsUndecided = rsUndecided st <> us})
        , slShape = \fs -> CMS.modify (\st -> st {rsShapeFaults = rsShapeFaults st <> fs})
        }
  return $ case lowered of
    Just (e, docs) -> vsep (e : concat docs)
    Nothing -> mempty

-- | The types of the values and fields a chain of field reads reads.
fieldTypes :: NativeExpr -> [TypeF]
fieldTypes e = case e of
  IntrinsicN ft IntrCtorField _ (x : _) -> ft : typeFof x : fieldTypes x
  _ -> []

-- | The Rust member's preparation capabilities (OWN-3, OWN-7).
rustMemberCaps :: SerialManifold -> RustM MemberCaps
rustMemberCaps m0x = do
  cscope <- CMS.gets rsCScope
  noMoves <- CMS.gets rsNoMoves
  userArms <- CMS.gets rsUserArms
  handles <- CMS.gets rsHandles
  dataNames <- CMS.gets rsDataNames
  let variants = Set.fromList [t | (_, rhs) <- nativeLets m0x, t@(VariantF {}) <- fieldTypes rhs]
  generated <- Set.fromList . map fst . filter snd <$> mapM (\t -> do ty <- rustTypeOf t; return (t, isNothing (Map.lookup (render ty) userArms))) (Set.toList variants)
  argOwn <- rustArgOwnM
  let caps = rustCaps cscope
  return
    MemberCaps
      { mcLang = "Rust"
      , mcForms = rustFormCaps
      , mcTagAfterTake = ocTagAfterTake caps
      , mcRefParam = rustArgIsRef
      , mcCheap = rustIsCopy
      , mcShallow = rustShallowType handles dataNames
      , mcSinks = rustSinkCaps
      , mcArgOwn = argOwn
      , mcNoMoves = noMoves
      , mcBind = BindAfterParamReads (TakeModel caps (`Set.member` generated)) (bindSegment (rustBindCaps caps))
      }

-- | The types whose copy shares what they hold (OWN-6, GEN-1, RUST-4).
rustShallowType :: Set.Set TVar -> Set.Set TVar -> TypeF -> Bool
rustShallowType handles dataNames t = case t of
  VariantF {} -> True
  EnumF {} -> True
  OptionalF {} -> True
  RecF {} -> True
  FunF {} -> True
  _ -> isHandleType handles t || maybe False (`Set.member` dataNames) (recordNameOf t)

-- | The Rust binding caps (OWN-5, OWN-6); 'rustTakeOne' prints the takes.
rustBindCaps :: OwnCaps -> BindCaps
rustBindCaps caps =
  BindCaps
    { bcOwn = caps
    , bcCopies = const False
    , bcTakes = takes
    , bcHandle = const False
    , bcRefs = RefsOfPlan
    }
  where
    takes e = case e of
      IntrinsicN _ IntrCtorField _ [LetVarON (VariantF {}) _ _ _, StrN _ _, IntN _ _] -> True
      _ -> isJust (tupleFieldTake e)

-- | What a Rust manifold may take by value: anything its plan names. Its
-- by-value form returns its result owned (OWN-8).
rustFormCaps :: FormCaps
rustFormCaps = FormCaps {fcMoves = const True, fcByValueLends = False, fcPartialTwins = False}

-- | The sinks of a Rust form under plan @pp@: every closure holds its
-- captures, and a sourced operator that is not a comparison takes its
-- operands by value.
rustSinkCaps :: PoolPlan -> SinkCaps
rustSinkCaps pp = planSinkCaps pp (const True) given
  where
    given src = case lookup (unSrcName (srcName src)) rustOperatorShims of
      Just (_, _, True) -> False
      _ -> True

-- | OWN-8: a result lent from a parameter or owned.
rustCow :: MDoc -> MDoc
rustCow t = "::std::borrow::Cow<'a," <+> t <> ">"

-- | OWN-8: the parameter a result may be lent from, a reference bound to
-- the result's lifetime.
rustArgOfLent :: Arg TypeM -> RustM MDoc
rustArgOfLent a@(Arg _ t) = do
  ts <- rustArgType t
  return ((argNamer rustLocals) a <> ":" <+> "&'a" <+> ts)

-- | OWN-8: the lent shape of a loop ('lentLoopIn').
rustLentLoop :: Slots -> Maybe LentLoop
rustLentLoop slots = case slots of
  Slots _ ll -> ll
  SlotsUnset -> Nothing

-- | OWN-8: the value a loop of a manifold that may lend its result ends
-- with: lent where the leaf is the parameter's slot, or a part of it, as a
-- reference; owned otherwise.
rustKeepSlot :: Slots -> NativeExpr -> MDoc -> RustM MDoc
rustKeepSlot slots e x = do
  let lent = rustLentLoop slots
  case lent of
    Nothing -> return x
    Just lr -> return $ case e of
      LetVarON _ v _ _ | leafLendsIn (llLeaves lr) e -> borrowed v
      BndVarON _ v _ _ | leafLendsIn (llLeaves lr) e -> borrowed v
      _ -> "::std::borrow::Cow::Owned(" <> x <> ")"
  where
    borrowed v = "::std::borrow::Cow::Borrowed(" <> (nvarNamer rustLocals) v <> ")"

-- | OWN-8: whether a native let reads a call's result in place, or
-- OWN-10: a conditional's; and which.
rustLentFrom :: Int -> Bind -> Maybe LentFrom
rustLentFrom i bd = case boundMode "Rust" i bd of
  LetLent from _ -> Just from
  _ -> Nothing

-- | OWN-10: whether a conditional's value is lent or owned.
rustLentIf :: NativeExpr -> RustM Bool
rustLentIf e = return (isJust (condLendOf e))

-- | OWN-8: the value a manifold whose by-reference form returns its result
-- lent or owned returns: a conditional's value as it is.
rustLentReturn :: Int -> Maybe Modes -> Maybe MDoc -> MDoc -> RustM MDoc
rustLentReturn m md lent x = do
  pp <- CMS.gets rsPool
  return $ case (maybe ResultOwned (resultModeOf "Rust" m) md, lentOf pp m, lent) of
    (ResultLent {}, Just lr, lent')
      | not (Set.null (lrIfs lr)) ->
          fromMaybe (error (T.unpack (render (MM.compilerBugMsg callStack ("OWN-10: manifold m" <> pretty m <+> "returns a conditional lent or owned, but its body is not rendered lent:" <+> x))))) lent'
    _ -> x

-- | OWN-10: an arm of a conditional whose value is lent or owned: a part
-- the plan names, bound by reference, borrowed; an inner such conditional
-- passed on; any other value owned.
rustLentArm :: NativeExpr -> NativeExpr -> PoolDocs -> PoolDocs -> RustM PoolDocs
rustLentArm ifE armE raw owned = do
  let value = armValue armE
      innerLent = isJust (condLendOf value)
      x = poolExpr raw
  return $ case condLendOf ifE >>= \cd -> armLend rustIsCopy cd value of
    _ | innerLent -> setPoolExpr (fromMaybe (unrenderedArm ifE) (poolLent raw)) raw
    Just LendsRef -> (setPoolExpr ("::std::borrow::Cow::Borrowed(" <> x <> ")") raw)
    Just LendsPlace -> (setPoolExpr ("::std::borrow::Cow::Borrowed(&" <> x <> ")") raw)
    Nothing -> (setPoolExpr ("::std::borrow::Cow::Owned(" <> poolExpr owned <> ")") owned)

-- | OWN-10: a result lent from a local or owned, its lifetime inferred.
rustCondCow :: MDoc -> MDoc
rustCondCow t = "::std::borrow::Cow<'_," <+> t <> ">"

-- | OWN-8: a let bound to a call whose result is lent or owned, read where
-- it lies: the result held whole, and the let a reference into it. OWN-10:
-- the same for a conditional.
rustLentLet :: LentFrom -> MDoc -> MDoc -> PoolDocs -> [MDoc]
rustLentLet from name t d = case poolLent d of
  Just call ->
    [ "let" <+> name <> "_lent =" <+> call <> ";"
    , "let" <+> name <> ": &" <> t <+> "= &*" <> name <> "_lent;"
    ]
  Nothing -> error (T.unpack (render (MM.compilerBugMsg callStack (ownRule from <> ": let" <+> name <+> "is bound to a value lent or owned, but its right-hand side is not rendered lent:" <+> poolExpr d))))
  where
    ownRule f = case f of
      LentCall -> "OWN-8"
      LentCond -> "OWN-10"

-- | The by-value form of manifold @m@, for a call that hands over owned
-- every argument it takes by value only there (OWN-7).
rustTwinCall :: Int -> [CallArg] -> RustM (Maybe MDoc)
rustTwinCall m args = do
  pp <- CMS.gets rsPool
  noMoves <- CMS.gets rsNoMoves
  argOwn <- rustArgOwnM
  let twin = not noMoves && callForm (twoFormOf pp m) (map argOwn args) == CallByValue
  return (if twin then Just (RP.rustManifoldName m <> "_v") else Nothing)

-- | How a Rust call hands over an argument (OWN-7).
rustArgOwn :: Set.Set TVar -> (NativeExpr -> Bool) -> CallArg -> ArgOwn
rustArgOwn handles lend = callArgOwn (ArgOwnRules own part ANotOwned AOwned)
  where
    own (Native t) o
      | o == TMove || rustIsCopy t = AOwned
      | otherwise = ANotOwned
    own _ _ = AOwned
    part e = if ownerPure handles lend e == Owned then AOwned else ANotOwned

-- | 'rustArgOwn' with what 'rustOwnership' reads of the translator.
rustArgOwnM :: RustM (CallArg -> ArgOwn)
rustArgOwnM = do
  h <- CMS.gets rsHandles
  cscope <- CMS.gets rsCScope
  return (rustArgOwn h (lendable (rustCaps cscope)))

-- | Local (filesystem-path) Rust crates declared in @local-deps: {rust: ...}@,
-- resolved to absolute paths for the generated pool @Cargo.toml@ (@crate = { path
-- = ... }@). Only the root module may declare these ('loadModuleMetadata' rejects
-- them elsewhere), so a DAG-wide union yields exactly the root's set. The path is
-- resolved against the project root (the entry module's directory) -- the native
-- real path; the container anchor rewrite is layered on separately.
rustLocalDeps :: MorlocMonad (Map.Map Text FilePath)
rustLocalDeps = do
  metas <- MM.gets statePackageMeta
  root <- fromMaybe "." <$> MM.gets stateProjectRoot
  let locals =
        [ (crate, T.unpack (ldPath ld))
        | m <- metas
        , (crate, ld) <- Map.toList (Map.findWithDefault Map.empty "rust" (packageLocalDeps m))
        ]
  Map.fromList <$> mapM (\(c, p) -> (,) c <$> liftIO (MS.canonicalizePath (root </> p))) locals

-- | DAG-wide union of every imported module's @rust-deps@ (crate -> semver),
-- written into the generated pool @Cargo.toml@. Two modules declaring the same
-- crate at different versions is a hard error (cargo cannot list a crate twice
-- and silent unification would be surprising).
rustDepsUnion :: MorlocMonad (Map.Map Text Text)
rustDepsUnion = do
  metas <- MM.gets statePackageMeta
  foldM
    ( \acc (crate, ver) -> case Map.lookup crate acc of
        Just v
          | v /= ver ->
              MM.throwRejected $
                "conflicting rust-deps versions for crate "
                  <> squotes (pretty crate)
                  <> ": "
                  <> squotes (pretty v)
                  <> " vs "
                  <> squotes (pretty ver)
        _ -> return (Map.insert crate ver acc)
    )
    Map.empty
    (concatMap (map (\(c, ds) -> (c, dsVersion ds)) . Map.toList . packageRustDeps) metas)

-- | The pool crate's @[profile.release]@ settings, as TOML literals (string
-- forms carry their quotes). Both come from the @rust:@ build parameters.
data RustProfile = RustProfile
  { rpLto :: Text
  , rpOptLevel :: Text
  }
  deriving (Eq, Show)

-- | Resolve the release profile from build parameters, validating against
-- Cargo's own vocabulary. @rust:lto@ takes the values Cargo's @lto@ field takes
-- (@off@, @false@, @thin@, @fat@, @true@) and defaults to @thin@: cross-crate
-- LTO over rustmorloc and the Arrow crates, which costs seconds per pool link
-- and is what a test run turns off. @rust:opt-level@ takes @0@-@3@, @s@ or @z@
-- and defaults to @2@. Returns 'Left' with a user-facing message on an unknown
-- key or value.
resolveRustProfile :: BP.LangParams -> Either Text RustProfile
resolveRustProfile lp = do
  case [key | (key, _) <- Map.toList (Map.findWithDefault Map.empty "rust" lp), key `notElem` ["lto", "opt-level"]] of
    key : _ -> Left ("Rust pools have no build parameter 'rust:" <> key <> "'; expected rust:lto or rust:opt-level")
    [] -> return ()
  lto <- pick "lto" "thin" ltoValues
  opt <- pick "opt-level" "2" optValues
  return (RustProfile lto opt)
  where
    -- (accepted spelling, TOML literal)
    ltoValues = [("off", "\"off\""), ("false", "false"), ("thin", "\"thin\""), ("fat", "\"fat\""), ("true", "true")]
    optValues = [(v, v) | v <- ["0", "1", "2", "3"]] ++ [("s", "\"s\""), ("z", "\"z\"")]
    pick key def table =
      let v = fromMaybe def (BP.lookupParam "rust" key lp)
       in case lookup v table of
            Just lit -> Right lit
            Nothing ->
              Left $
                "unknown rust:" <> key <> " value '" <> v <> "'; expected one of "
                  <> T.intercalate ", " (map fst table)

-- | What a generated Rust crate is built as.
data CrateKind
  = PoolCrate
  | -- | the whole run in one executable, with the program's Rust code (SOLO-1)
    StandaloneRust
  | -- | the same for a program that has none
    StandalonePure
  deriving (Eq, Show)

-- | Render the generated pool crate's @Cargo.toml@ and @build.rs@. rustmorloc
-- is a path dependency on the copy @morloc init@ installs for this compiler
-- (SHIM-6); external crates come from the DAG-wide rust-deps union.
-- @build.rs@ carries the libmorloc.so link (link-search under
-- @$MORLOC_HOME/lib@; libmorloc is found at run time via the nexus-exported
-- LD_LIBRARY_PATH). The release profile must set @panic = "unwind"@ to match
-- rustmorloc/morloc-runtime (the SHM arena relies on Drop-on-unwind cleanup).
makeCargoDocs :: CrateKind -> Text -> Map.Map Text Text -> Map.Map Text FilePath -> FilePath -> Maybe FilePath -> RustProfile -> (MDoc, MDoc)
makeCargoDocs kind crateName deps localCrates home envPrefix profile =
  let rustmorlocPath = rustBindingDir home
      libDir = home </> "lib"
      nameLit = dquotes (pretty crateName)
      -- A local crate (path dep) overrides any registry version line of the same
      -- name; cargo cannot list a crate twice.
      versionDeps = Map.filterWithKey (\c _ -> not (Map.member c localCrates)) deps
      depLines = [pretty crate <> " = " <> dquotes (pretty ver) | (crate, ver) <- Map.toList versionDeps]
      localLines =
        [ pretty crate <> " = { path = " <> dquotes (pretty path) <> " }"
        | (crate, path) <- Map.toList localCrates
        ]
      cargoToml =
        vsep $
          [ [idoc|cargo-features = ["profile-rustflags"]|]
          , ""
          -- Cargo otherwise looks for a workspace in the directories above.
          , "[workspace]"
          , ""
          , "[package]"
          , "name = " <> nameLit
          , [idoc|version = "0.0.0"|]
          , [idoc|edition = "2021"|]
          , ""
          , "[[bin]]"
          , "name = " <> nameLit
          , [idoc|path = "src/main.rs"|]
          , ""
          , "[dependencies]"
          , vsep (morlocCrates rustmorlocPath)
          , vsep depLines
          , vsep localLines
          , ""
          , "[profile.release]"
          -- The defaults are what `morloc init` warms the cache with; a
          -- non-default lto or opt-level builds (and caches) its own set of
          -- dependencies.
          , "opt-level = " <> pretty (rpOptLevel profile)
          , "lto = " <> pretty (rpLto profile)
          , [idoc|panic = "unwind"|]
          -- Line tables let the panic hook walk inlined frames (PANIC-9).
          , [idoc|debug = "line-tables-only"|]
          , "rustflags = " <> pretty (show SC.rustPoolRustflags)
          ]
          -- PANIC-12: macOS otherwise leaves them in the build cache's object
          -- files; packed, they go to a bundle copied beside the pool.
          ++ [[idoc|split-debuginfo = "packed"|] | SI.os == "darwin"]
      pathDep name path features =
        name <> " = { path = " <> dquotes (pretty path) <> (if features then ", features = [\"standalone\"]" else "") <> " }"
      -- SOLO-9: the nexus, the runtime and the binding as one graph.
      morlocCrates binding = case kind of
        PoolCrate -> [pathDep "rustmorloc" binding False]
        StandaloneRust -> pathDep "rustmorloc" binding True : runtimeCrates
        StandalonePure -> runtimeCrates
      runtimeCrates =
        [ pathDep "morloc-nexus" (home </> "runtime" </> "morloc-nexus") True
        , pathDep "morloc-runtime-static" (home </> "runtime" </> "morloc-runtime-static") False
        ]
      -- No runtime rpath to libmorloc: the pool is relocatable and finds it
      -- via LD_LIBRARY_PATH exported by the nexus at launch. link-search is
      -- kept for the build-time link only. A managed build also searches the
      -- environment's libraries and runs with a path to them (PKG-13). Each
      -- directive is a string argument, never part of the format string.
      directive d = "    println!(\"{}\", " <> rustString d <> ");"
      envDirectives = case envPrefix of
        Nothing -> []
        Just p ->
          ("cargo:rustc-link-search=native=" <> p </> "lib")
            : map (("cargo:rustc-link-arg=" <>) . T.unpack) (SC.prefixRustLinkArgs P.hostPlatform p)
      buildRs =
        vsep $
          ["fn main() {"]
            <> map directive (case kind of
                 PoolCrate -> ("cargo:rustc-link-search=native=" <> libDir) : "cargo:rustc-link-lib=dylib=morloc" : envDirectives
                 _ -> ["cargo:rustc-cfg=morloc_standalone"])
            <> ["}"]
  in (cargoToml, buildRs)

-- | A Rust string literal holding @s@.
rustString :: String -> MDoc
rustString s = pretty ("\"" <> concatMap esc s <> "\"")
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc c = [c]

-- | The build of a generated crate, which 'SysOwnCrate' runs.
makeTheMaker :: CrateKind -> Text -> RustLocks -> MorlocMonad [SysCommand]
makeTheMaker kind crateName locks = do
  -- cargo is required at make time (a Rust pool is a Cargo project). Fail fast
  -- with a clear message rather than a raw shell "command not found".
  cargoAvail <- liftIO (findExecutable "cargo")
  case cargoAvail of
    Just _ -> return ()
    Nothing ->
      MM.throwFailed
        "building a Rust pool requires `cargo` on PATH (install Rust: https://rustup.rs)"
  home <- MM.asks configHome
  musl <- MM.gets (maybe False ((== MuslLibc) . standaloneLibc) . stateStandalone)
  let poolSubdir = ML.poolDirKey rustLang
  return $
    [ SysRequireToolchain RustPoolToolchain
    , SysOwnCrate OwnCrate
        { ownPlaceholder = crateName
        , ownDir = "pools" </> poolSubdir
        , ownKind = if kind == PoolCrate then "pool" else "standalone"
        , ownMusl = musl
        , ownOut = "pools" </> poolSubdir </> ML.makeExecutablePoolName rustLang
        , ownOurs = [home </> "runtime", takeDirectory (rustBindingDir home)]
        , ownFlags = SC.rustPoolRustflags
        , ownLocks = (rlBase locks, rlEnv locks)
        }
    ] <> [SysRequireMusl | musl]

-- | The lowering configuration. The core fields are real; the fields for
-- closures/partial application, remote calls, caching, and pattern evaluation
-- raise a clear v1-unsupported error and are unreachable for the pool shapes
-- v1 supports.
rustLowerConfig :: SrcFacts -> PoolPlan -> Map.Map Text [(Text, [RP.UserField])] -> Scope -> LowerConfig RustM
rustLowerConfig facts pool userArms cscope =
  let sinks = rustSinkCaps pool
   in LowerConfig
    { lcLocalPrefix = rustLocals
    , lcSrcName = \src -> pretty (T.cons userCallMark (rustSrcRef facts src))
    , lcSourcedCall = \src _ as -> plainSourcedCall (pretty (T.cons userCallMark (rustSrcRef facts src))) as
    , lcOperator = rustOperator
    -- A curried host returns a function value, applied with call syntax; the
    -- mark records where the call is (PANIC-16).
    , lcApplySrcGroup = \f as ->
        pretty (T.singleton userCallMark) <> parens f <> tupled as
    -- A function the host returns is any 'impl Fn'; morloc holds it as a
    -- function value. One a call group returns is the host's too; a
    -- function at a type variable of the signature is one the host was
    -- given, and is returned as it was (HOST-8).
    -- OWN-7, RUST-5: a fold's step and combine take the accumulator by
    -- value. A sourced function is called with it given; any other function
    -- value borrows it.
    , lcFoldStep = \f x -> case f of
        FoldSourced src ts t -> "|a, b| " <> rustFoldCall facts x src ts t (Owned, "a") (BorrowedRef, "b")
        FoldManifold m -> "|a, b| unsafe { " <> m <> "(::rustmorloc::give(&mut ::std::option::Option::Some(a)), ::rustmorloc::lend(b)) }"
        FoldValue -> "{ let s = " <> x <> "; move |a, b| ::rustmorloc::Invoke2::invoke(&s, &a, b) }"
    , lcFoldCombine = \f x -> case f of
        FoldSourced src ts t -> "|a, b| " <> rustFoldCall facts x src ts t (Owned, "a") (Owned, "b")
        FoldManifold m -> "|a, b| unsafe { " <> m <> "(::rustmorloc::give(&mut ::std::option::Option::Some(a)), ::rustmorloc::give(&mut ::std::option::Option::Some(b))) }"
        FoldValue -> "{ let c = " <> x <> "; move |a, b| ::rustmorloc::Invoke2::invoke(&c, &a, &b) }"
    , lcForkChecked = \_ x -> rustForkChecked x
    , lcPackerCall = \f x -> rustForkChecked (f <> parens x)
    , lcCrossingCall = rustCrossingCall
    , lcSourcedResult = \src n t x -> case t of
        FunF ins@(_ : _) _
          | n < maybe 0 length (Map.lookup (srcKey src) (sfTypeVars facts)) || Set.member (srcKey src) (sfMakers facts) ->
              "::rustmorloc::IntoFnValue" <> pretty (length ins) <> "::into_fn_value" <> parens x
        _ -> rustSourcedResult facts src t x
    , lcSourcedArg = \site own tm x ->
        -- Pass each argument to match how the callee's parameter is written,
        -- adapting by the argument's ownership so no unnecessary copy is made.
        -- A non-Copy parameter (and a sourced type-variable parameter, which is
        -- generic over `&A`) is a reference sink; a Copy parameter is a by-value
        -- (owned) sink; a closure application borrows every argument to match its
        -- `Fn(&T, ...)` signature. A function argument passes BY VALUE (the
        -- callee takes it as `F: Fn`; borrowing `&closure` breaks higher-ranked
        -- closure inference).
        let (isVar, isFunParam) = case site of
              SourcedArg src i ->
                maybe (False, False) (\bs -> if i < length bs then bs !! i else (False, False)) (Map.lookup (srcKey src) (sfTypeVars facts))
              _ -> (False, False)
            isList = case site of
              SourcedArg src i -> maybe False (elem i . map fst . filter snd . indexed) (Map.lookup (srcKey src) (sfLists facts))
              _ -> False
            isNum = case site of
              SourcedArg src i -> maybe False (elem i . map fst . filter snd . indexed . fst) (Map.lookup (srcKey src) (sfNums facts))
              _ -> False
            -- A value parameter: a Copy type is a by-value (owned) sink. A
            -- non-Copy parameter of a sourced function takes the argument as
            -- its type says (RUST-5): given when this is its last use, lent
            -- otherwise. A generated function's is a reference sink.
            byType tf
              | isNum, Just False <- wide64 tf = "::rustmorloc::pass_number" <> parens (rustOwn own tf x)
              | isNum, Just True <- wide64 tf = rustPassNumbers own x
              | rustIsCopy tf = rustOwn own tf x
              | SourcedArg _ _ <- site = (if isList then rustPassList else rustPass) own x
              | otherwise = rustRef own x
         in case tm of
              -- A function-typed argument is a function value (a saturated
              -- sub-manifold is typed by its result, so it never lands here).
              -- Host code may declare a higher-order parameter as
              -- `F: Fn(&A..) -> R`, which an `Arc` does not satisfy, so the
              -- value is handed over through `IntoCallbackN`; every
              -- other function sink (a morloc-defined `&Arc<dyn Fn>`
              -- parameter, a type-variable parameter, a closure application)
              -- borrows it.
              Function ts _
                | isFunParam ->
                    "::rustmorloc::IntoCallback" <> pretty (length ts) <> "::into_callback"
                      <> parens (case own of Owned -> x; _ -> parens x <> ".clone()")
                | otherwise -> rustRef own x
              -- A closure application and a sourced type-variable parameter are
              -- reference sinks; otherwise pass by the value type. (`isVar` is only
              -- ever True under 'SourcedArg'.)
              Native tf
                | ClosureArg <- site -> rustRef own x
                | isVar -> rustRef own x
                | ManifoldArg m j <- site
                , callSink sinks m FormRef j == SKeep ->
                    rustOwn own tf x
                | TwinArg m j <- site
                , callSink sinks m FormByValue j == SKeep ->
                    rustOwn own tf x
                | otherwise -> byType tf
              _ -> x
    , lcConstArg = \_ _ x -> x
    , lcOwnership = rustOwnership
    , lcLendable = lendable (rustCaps cscope)
    , lcArgManifoldOwnership = \_ -> return Owned
    , lcBindCallArgs = False
    , lcOwnArg = rustOwn
    , lcReadArg = rustReadPlace
    -- `?T` is `Option<T>`, whose wire layout is type-driven; a widened value must
    -- be a real `Some(..)` (never a bare `T`) or put_value serializes the wrong
    -- shape. The coercion only ever wraps a non-optional inner, so this is safe.
    -- A constructor in EXPRESSION position is spelled through the qualified
    -- path `<T>::Ctor`, which is legal for any rendered type -- a generic
    -- instantiation `MyBox<i64>` included, where `MyBox<i64>::Ctor` is not.
    -- In PATTERN position that path is not stable Rust, so a pattern names
    -- the bare head (`MyBox::Ctor`); the subject's type pins the arguments.
    -- A generated arm takes its fields as a tuple converted into its arm type;
    -- a user-written arm takes each field converted into the form its
    -- variant declares (RUST-4).
    , lcVariantLit = \ty n _ xs ->
        let arm = "<" <> ty <> ">::" <> pretty n
        in case userArmFields userArms ty n of
             _ | null xs -> arm
             Just fs -> arm <> tupled [RP.userFieldFrom t x | ((t, _), x) <- zipSame fs xs]
             Nothing -> arm <> parens (parens (RP.tupled1 xs) <> ".into()")
    , lcEnumLit = \ty _ n _ -> "<" <> ty <> ">::" <> pretty n
    , lcNoArmMatched = Nothing
    , lcVariantTagTest = \ty n _ subj ->
        "matches!" <> tupled [subj, RP.typeHead ty <> "::" <> pretty n <> " { .. }"]
    -- A generated arm's whole payload sits in one node, mirroring the wire
    -- form, so it has a single field whatever its arity; a user-written arm
    -- is a tuple variant read field by field ('userCtorField', RUST-4). The guard has already established the arm, so the other branch is
    -- unreachable rather than a fallback.
    -- Matched through a REFERENCE. A pattern binding several fields emits
    -- one projection per field against the same subject, so matching by
    -- value would move the payload on the first and leave the rest with
    -- nothing. Borrowing makes each projection independent; the clone is
    -- what hands an owned value on from a borrowed place. A field that is
    -- itself a `data` value clones as a shared box, so a loop that walks a
    -- spine by projection stays linear.
    -- At the subject's last read the field is taken out of the payload
    -- instead ('::rustmorloc::MlcTake').
    , lcCtorField = \how ty n _ i subj -> case userArmFields userArms ty n of
      Just fs -> userCtorField how ty n fs i subj
      Nothing -> case how of
        FieldTake -> rustTakeField ty n i subj
        FieldBorrow -> parens (rustArmField ty n ("&" <> parens subj) ("&__morloc_lb." <> pretty i))
        FieldCopy -> rustArmField ty n ("&" <> parens subj) ("__morloc_lb." <> pretty i <> ".clone()")
    , lcEnumTagTest = \ty _ n _ subj ->
        "::std::matches!" <> tupled [subj, "<" <> ty <> ">::" <> pretty n]
    , lcEnumWireByte = \ty arms subj ->
        parens ("match" <+> subj <+> braces (hsep
          [ "<" <> ty <> ">::" <> pretty n <+> "=>" <+> pretty i <> "u8,"
          | (n, i) <- armTags arms ]))
    , lcListLenTest = \subj n -> parens (parens subj <> ".len() ==" <+> pretty n)
    -- Indexing yields a place, not a value: an element read in place is a
    -- reference into it, one taken (OWN-5) is removed from the list, and any
    -- other is cloned out, as a constructor field is.
    , lcListElem = \how subj i -> case how of
        FieldTake -> "{ let mut __morloc_v = " <> subj <> "; __morloc_v.swap_remove(" <> pretty i <> ") }"
        FieldBorrow -> rustElemRef subj (fromIntegral i)
        FieldCopy -> parens subj <> "[" <> pretty i <> "].clone()"
    , lcCoerceOptional = \x -> "Some(" <> x <> ")"
    , lcTypeOf = \t -> Just . toIType <$> rustTypeOf t
    -- The serialize / raw-deserialize types use the WIRE form: a closure nested
    -- in an aggregate travels as its reified `ClosureOrigin` tuple, so the closure
    -- slot is typed as that tuple ('rustClosureWireLeaf'), not the native
    -- `impl Fn`/`Arc<dyn Fn>`. Mirrors the C++ 'cppClosureWireLeaf'.
    , lcSerialAstType = \s -> Just . toIType <$> rustRawType s
    , lcDeserialAstType = \s -> Just . toIType <$> rustTypeOf (shallowType s)
    , lcRawDeserialAstType = \s -> Just . toIType <$> rustRawType s
    , lcTypeMOf = \_ -> return Nothing
    , lcPackerName = pretty . rustSrcRef facts
    , lcUnpackerName = pretty . rustSrcRef facts
    -- A non-Copy arg to a pack/unpack function is borrowed to match the packer's
    -- `&T` parameter (a Copy arg is passed by value).
    , lcBorrowPackArg = \t -> not (rustIsCopy t)
    , lcLendPart = \t -> not (rustIsCopy t)
    -- the list may be borrowed, so its elements are read through a reference
    , lcWireListIter = \v i -> ("(" <> v <> ").iter()", "(*" <> i <> ")")
    , lcRecordAccessor = \namType fv moved s record field ->
        let raw = record <> "." <> field
         in case (namType, fv) of
              (NamRecord, FV _ (CV cv)) | cv /= "struct" -> do
                t <- rustFieldType (serialAstToNativeType s)
                return $ if moved then (RP.userFieldTake t raw, True) else ("(*" <> RP.userFieldView t ("&" <> raw) <> ")", False)
              _ -> return (raw, True)
    , lcWireField = \r _ s x -> case r of
        SerialObject _ NamRecord (FV _ (CV cv)) _ _ | cv /= "struct" -> do
          t <- rustFieldType (serialAstToNativeType s)
          return (IRawExpr (render (RP.userFieldFrom t (RP.printExpr x))))
        _ -> return x
    , lcDeserialRecordAccessor = \i _ v -> v <> "." <> pretty i
    , lcTupleAccessor = \i v -> v <> "." <> pretty i
    , lcNewIndex = getCounter
    , lcPrintExpr = RP.printExpr
    , lcPrintStmt = RP.printStmt
    , lcEvalPattern = rustEvalPattern
    , lcTakeGetter = rustTakeGetter
    , lcListConstructor = \_ _ _ es -> return ("vec![" <> hcat (punctuate ", " es) <> "]")
    , lcTupleConstructor = tupled
    , lcRecordConstructor = \recType _ _ _ rs -> do
        name <- rustStructCtor recType
        handles <- CMS.gets rsHandles
        held <- heldFields
        let store (k, x) = (k, maybe x (`RP.userFieldFrom` x) (hfForm held recType (unKey k)))
        return $ defaultValue {poolExpr = RP.rustRecordValue (isHandleType handles recType) name (map store rs)}
    -- A function value already IS its stored representation, so storing one
    -- is the identity; re-boxing it would cost an allocation and an
    -- indirection on every store, and lose its registry identity (STATE-4).
    , lcTakeSetter = rustTakeSetter
    , lcMoveRead = \_ _ -> Nothing
    , lcTwinCall = rustTwinCall
    , lcFormProbe = \_ _ -> return (\_ c -> c)
    , lcCallResult = \m tag -> return (formResult rustFormCaps pool tag m)
    , lcOwnLent = \x -> "::std::borrow::Cow::into_owned(" <> x <> ")"
    , lcContextOwnership = rustReadOwnership
    , lcMoveWhereAccepted = \_ _ x -> x
    , lcKeepSlot = rustKeepSlot
    , lcStoreField = \_ v -> return v
    -- Apply a function value with call syntax: a concrete closure inlines, an
    -- `Arc<dyn Fn>` dispatches through its vtable.
    , lcApplyClosure = \callee args -> parens callee <> tupled args
    -- Partially apply a function value one argument at a time, each step
    -- typed explicitly so a borrowed head coerces to the trait object.
    , lcPapply = \t argTypes f xs -> case t of
        FunF rins out -> do
          argTs <- mapM rustStoredType argTypes
          restTs <- mapM (rustStoredType . typeMof) rins
          resT <- rustStoredType (typeMof out)
          let step ts acc x =
                "::rustmorloc::apply1_" <> pretty (length ts + length restTs)
                  <> "::<" <> hcat (punctuate ", " (ts ++ restTs ++ [resT])) <> ">"
                  <> tupled ["&" <> acc, x]
          return (papplySteps step argTs f xs)
        _ | null xs -> return f
          | otherwise -> error "morloc bug: a Rust partial application has no function result type"
    , lcForeignCall = \socketFile mid args ->
        let argList = "&[" <> hcat (punctuate ", " [a <+> "as *const u8" | a <- args]) <> "]"
         in [idoc|::rustmorloc::foreign_call(#{dquotes socketFile}, #{pretty mid}, #{argList})|]
    -- A remote call: args are already-serialized packet pointers (like a
    -- foreign call), so no put_value here. Resources fill the C `resources_t`
    -- with the C++ defaults (-1 for memory/time/cpus, 0 for gpus).
    , lcRemoteCall = \socketFile mid res args ->
        let (rmem, rtime, rcpu, rgpu) = remoteResourceInts res
            (resMem, resTime, resCPU, resGPU) = (pretty rmem, pretty rtime, pretty rcpu, pretty rgpu)
            argList = "&[" <> hcat (punctuate ", " [a <+> "as *const u8" | a <- args]) <> "]"
            call = "::rustmorloc::remote_call(" <> pretty mid <> ", " <> dquotes socketFile
                     <> ", \".morloc-cache\", " <> resMem <> ", " <> resTime <> ", "
                     <> resCPU <> ", " <> resGPU <> ", " <> argList <> ")"
         in return $ defaultValue {poolExpr = call}
    , lcCacheBody = rustCacheBody
    , lcDebugWrap = \_ _ _ body -> return body
    , lcMakeLet = rustMakeLet (rustLowerConfig facts pool userArms cscope)
    , lcReleaseStmt = \v -> "unsafe { ::rustmorloc::release_packet(" <> pretty v <> ", true) };"
    , lcReleaseBorrowedStmt = \v -> "unsafe { ::rustmorloc::release_packet(" <> pretty v <> ", false) };"
    , lcReturn = \e -> "return" <+> rustReply e <> ";"
    -- EMIT-3: the pop follows the result's construction (a move).
    , lcFrameReturn = \i _ _ _ e -> do
        st <- CMS.get
        return $ case rustEntryFrameLine st i of
          Nothing -> Nothing
          Just _ -> Just (vsep ["let __morloc_r =" <+> rustReply e <> ";", "::rustmorloc::frame_pop();", "return __morloc_r;"])
    , lcDupPacket = \e -> "::rustmorloc::dup_packet(" <> e <> ")"
    , lcOwnedArg = \e -> "::rustmorloc::Packet::new(" <> e <> ").as_ptr()"
    , lcLoopBorrow = rustLoopBorrow
    , lcLoopLetRhs = const rustConsumeLetRhs
    , lcLetRhs = rustConsumeLetRhs
    , lcOwnPacketDecl = \v e -> Just ("let" <+> v <+> "= ::rustmorloc::Packet::new(" <> e <> ");", v <> ".as_ptr()")
    , lcMakeIf = rustMakeIf
    , lcMakeIfLadder = rustMakeIfLadder
    , lcLentIf = rustLentIf
    , lcLentArm = rustLentArm
    , lcLentReturn = rustLentReturn
    , lcShortCircuit = \isAnd a b -> a <+> (if isAnd then "&&" else "||") <+> b
    , lcChainLadder = \isAnd flag firstRung rungs ->
        let undecided = if isAnd then flag else "!" <> flag
            rung (stmts, e) =
              vsep ["if" <+> undecided <+> "{", indent 4 (vsep (stmts <> [flag <+> "=" <+> e <> ";"])), "}"]
         in vsep (("let mut" <+> flag <> ": bool =" <+> firstRung <> ";") : map rung rungs)
    , lcMakeLoop = rustMakeLoop
    -- An effect thunk captures by value only when it can outlive the frame that
    -- builds it. The only such position is a manifold return typed
    -- a function value of no arguments ('rustReturnType'); every other renderer erases the
    -- effect row, so a closure reaching one is already a type error. A thunk in
    -- any other frame is forced on the spot or handed to @mlc_try@, which
    -- runs it before returning, so it borrows what it reads and
    -- leaves the value usable afterwards. The C++ member captures by copy
    -- unconditionally, which is safe there because a copy leaves the original
    -- intact; @move@ does not.
    -- The thunk BORROWS what it reads, always. Every suspension has already
    -- become a closure manifold with an explicit capture list by the time a
    -- pool is rendered, so the only thunk left here is the inline device a
    -- `try` runs immediately in the same scope: it never escapes, and nothing
    -- it touches may be taken from the frame that is still using it.
    --
    -- Capturing by value instead would steal every non-'Copy' value the body
    -- reads -- not because THIS thunk outlives anything, but because some
    -- unrelated part of the same frame happened to hold a function value.
    , lcMakeDoBlock = \_ _ stmts expr ->
        return
          ( []
          , case stmts of
              [] -> "||" <+> "{" <+> expr <+> "}"
              _ -> "||" <+> "{" <> nest 4 (line <> vsep (stmts ++ [expr])) <> line <> "}"
          )
    , lcMakeCallback = \param mt stmts expr ->
        return
          ( []
          , "|" <> param <> ":" <+> maybe "_" RP.rustType mt <> "|" <+> "{"
              <> nest 4 (line <> vsep (stmts ++ [expr])) <> line <> "}"
          )
    -- The helper hands back a plain Result so the panic-payload downcast
    -- (which decides what is catchable) stays in rustmorloc; the arms are
    -- built here because only the caller knows this Try's representation.
    , lcMakeTry = \_ thunk okT okWrap errWrap ->
        let (okArm, errArm) = rustTryArms okT okWrap errWrap
         in "::rustmorloc::mlc_try" <> tupled [thunk, okArm, errArm]
    , lcTryArms = rustTryArms
    , lcSerialize = \_ -> defaultSerialize (rustLowerConfig facts pool userArms cscope)
    , lcDeserialize = \_ -> defaultDeserialize (rustLowerConfig facts pool userArms cscope)
    -- Reify a crossing closure to its wire tuple via the arity-indexed trait
    -- method `reifyN` (`ClosureOrigin` = `(String, i64, Vec<Vec<u8>>)`). This is
    -- uniform across a closure built here and a proxy reflected from another
    -- pool, which delegates through the pointer. A function value with no
    -- origin -- one host code created, or one whose context is not wholly
    -- native -- cannot be sent, and 'require_origin' says so by name rather
    -- than panicking on a `None`. The origin is borrowed, and the wire
    -- aggregate that receives it is owned, so it is cloned here.
    , lcReifyClosure = \v s -> case s of
        SerialClosure _ _ ->
          return $ "::rustmorloc::require_origin(::rustmorloc::reify(&" <> parens v <> "))"
        _ -> error "Rust lcReifyClosure: expected SerialClosure"
    , lcReflectClosure = \pkt s -> rustReflectClosure pkt s
    , lcReflectClosureParsed = \tup s -> rustReflectClosureParsed tup s
    -- Divert a list/tuple/optional through the shared structural path when it
    -- carries a closure leaf NOT enclosed in a nominal record. A closure inside a
    -- record field is marshalled by that record's own (nominal) ToVoidstar impl,
    -- so a record node -- and a list/optional OF records ([R]/?R) -- is NOT
    -- diverted (it falls through to Vec/Option + the record impl). See
    -- 'rustDivertsClosure'.
    , lcDivertNestedClosure = rustDivertsClosure
    , lcMakeFunction = rustMakeFunction
    -- A bare function passed to a HOF is a closure over all its params with no
    -- captured context; a lambda/section is a closure over its remaining params
    -- with the applied args captured. Both are the same safe wrapper.
    , lcManifoldName = RP.rustManifoldName
    , lcMakePass = \m sig sigType mname params -> rustClosureWrapper m sig sigType mname [] params
    , lcMakeLambda = rustClosureWrapper
    -- A closure's own type IS its rendered function-value type: one
    -- trait object, the same spelling it has in every other position.
    , lcClosureSig = rustStoredType
    , lcRegisterSchema = rustRegisterSchema
    , lcSchemaFault = \e -> rustFaulting () (Left e)
    , lcTableImportFn = Nothing
    }

-- | Assemble a @let@ binding at the PoolDocs level. A serialize let (mt =
-- Nothing) binds an owned packet pointer; a native let binds its native type.
-- | Does a type render as a function value? A function-valued binding omits
-- its annotation and lets Rust infer it, which keeps the binding readable and
-- costs nothing: the value has one spelling, so there is nothing to disambiguate.
isFunctionTypeF :: TypeF -> Bool
-- A suspension is a function value of no arguments, so its binding omits
-- the annotation like any closure's.
isFunctionTypeF (FunF _ _) = True
isFunctionTypeF _ = False

-- | A projection in the pool plan's takes takes its field like a last
-- read does ('rustTakeField'). Every other projection borrows the subject and
-- clones the field.
rustConsumeLetRhs :: Int -> Bind -> NativeExpr -> PoolDocs -> RustM PoolDocs
rustConsumeLetRhs i bd rhs d0 =
  case boundMode "Rust" i bd of
    LetTake (TakeFirst g) -> do
      ty <- rustTypeOf (tgType g)
      let subj = (nvarNamer rustLocals) (tgSubject g)
          fields = [k | (_, k) <- tgMembers g]
          lv k = "__morloc_lv." <> pretty k
          take' =
            "let" <+> tupled [takenName j | (j, _) <- tgMembers g] <+> "="
              <+> "{ let __morloc_ls = ::std::mem::ManuallyDrop::new(" <> subj <> "); match &*__morloc_ls {"
              <+> RP.typeHead ty <> "::" <> pretty (tgArm g) <> "(__morloc_lb)"
              <+> "=> ::rustmorloc::MlcTake::take_with(unsafe { ::std::ptr::read(__morloc_lb) }, |__morloc_lv|" <+> tupled (map lv fields)
              <> ", |__morloc_lv|" <+> tupled ["::rustmorloc::mlc_copy!(" <> lv k <> ")" | k <- fields] <> "),"
              <+> "#[allow(unreachable_patterns)] _ => unreachable!()"
              <+> "} };"
      return (clearDerived d0) {poolPriorLines = poolPriorLines d0 <> [take'], poolExpr = takenName i}
    LetTake TakeMember -> return (setPoolExpr (takenName i) d0)
    LetTake (TakeOne _) -> rustTakeOne i rhs d0
    _ -> return d0
  where
    takenName j = "__morloc_tk" <> pretty j

rustTakeOne :: (HasCallStack) => Int -> NativeExpr -> PoolDocs -> RustM PoolDocs
rustTakeOne _ (IntrinsicN _ IntrCtorField _ [LetVarON t@(VariantF {}) subj _ _, StrN _ n, IntN _ k]) d = do
  ty <- rustTypeOf t
  userArms <- CMS.gets rsUserArms
  let subj' = (nvarNamer rustLocals) subj
  return (clearDerived d)
    { poolExpr = case userArmFields userArms ty n of
        Just fs -> userCtorField FieldTake ty n fs (fromIntegral k) subj'
        Nothing -> rustTakeField ty n (fromIntegral k) subj'
    }
rustTakeOne _ rhs d
  | Just (subj, k) <- tupleFieldTake rhs =
      return (clearDerived d) {poolExpr = (nvarNamer rustLocals) subj <> "." <> pretty k}
rustTakeOne i rhs _ = error (T.unpack (render (MM.compilerBugMsg callStack ("Rust let n" <> pretty i <+> "takes a value that is not a constructor field of a local:" <+> pretty (show rhs)))))

-- | A loop local 'loopBorrowLocals' found is a reference into what the loop
-- borrowed (OWN-6), so it joins the manifold's borrowed set; its expression
-- is rendered as that reference.
rustLoopBorrow :: Int -> LoopLocal -> NativeExpr -> RustM (Maybe MDoc)
rustLoopBorrow i loopLocal e = do
  hs <- asks oeHoldings
  let byRef j = holdingOf hs j == Just HRef
      var j = (if not (byRef j) then "&" else "") <> (nvarNamer rustLocals) j
      refers = case loopLocal of
        LoopLetLocal bd -> boundMode "Rust" i bd == LetBorrow
        LoopSlotLocal slots ids -> lookup i (slotModes "Rust" slots [(j, ()) | j <- ids]) == Just SlotBorrowed
        LoopSerialSlot -> byRef i
  if not refers
    then return Nothing
    else case borrowPartOf (const True) (const True) e of
      Just part -> Just <$> renderPart var part
      Nothing -> error ("rustLoopBorrow: a borrowed loop local bound to " <> show e)
  where
    renderPart var part = case part of
      BorrowVar j -> return (var j)
      BorrowCtorField t p n k -> do
        ty <- rustTypeOf t
        p' <- renderPart var p
        userArms <- CMS.gets rsUserArms
        return $ case userArmFields userArms ty n of
          Just fs -> userCtorField FieldBorrow ty n fs (fromIntegral k) ("*" <> p')
          Nothing -> rustArmField ty n p' ("&__morloc_lb." <> pretty k)
      BorrowField t j path -> do
        held <- heldFields
        return ("&" <> writeSelectorRust held (Just t) ((nvarNamer rustLocals) j) path)
      BorrowElem p k -> (`rustElemRef` k) <$> renderPart var p
      BorrowIf c a b -> do
        c' <- renderTest var c
        a' <- renderPart var a
        b' <- renderPart var b
        return ("if" <+> c' <+> "{" <+> a' <+> "} else {" <+> b' <+> "}")
      BorrowLet j rhs body -> do
        rhs' <- renderPart var rhs
        body' <- renderPart var body
        return ("{ let" <+> (nvarNamer rustLocals) j <+> "=" <+> rhs' <> ";" <+> body' <+> "}")
      BorrowFail t msg -> do
        ty <- rustTypeOf t
        return ("::rustmorloc::morloc_throw_as::<&" <> ty <> ">(" <> RP.printExpr (IStrLit Nothing msg) <> ")")
    renderTest var c = case c of
      TestTag t p n -> do
        ty <- rustTypeOf t
        p' <- renderPart var p
        return ("matches!(" <> p' <> "," <+> RP.typeHead ty <> "::" <> pretty n <+> "{ .. })")
      TestAnd x y -> do
        x' <- renderTest var x
        y' <- renderTest var y
        return (parens (x' <+> "&&" <+> y'))

-- | A reference to element @k@ of a list.
rustElemRef :: MDoc -> Integer -> MDoc
rustElemRef subj k = parens ("&" <> parens subj <> "[" <> pretty k <> "]")

-- | The fields of arm @n@ of a user-written `data` type at the given
-- rendered type, if it is one.
userArmFields :: Map.Map Text [(Text, [RP.UserField])] -> MDoc -> Text -> Maybe [RP.UserField]
userArmFields userArms ty n = Map.lookup (render ty) userArms >>= lookup n

-- | Read field @i@ of arm @n@ of a user-written `data` value (a tuple
-- variant): borrowed, copied, or taken (OWN-5), each at morloc's type of
-- the field.
userCtorField :: FieldRead -> MDoc -> Text -> [RP.UserField] -> Int -> MDoc -> MDoc
userCtorField how ty n fs i subj = case how of
  FieldBorrow -> parens ("&*" <> parens (arm ("&" <> parens subj) (RP.userFieldView field "__morloc_lf")))
  FieldCopy -> arm ("&" <> parens subj) (RP.userFieldCopy field "__morloc_lf")
  FieldTake ->
    "{ let __morloc_ls = ::std::mem::ManuallyDrop::new(" <> subj <> "); match &*__morloc_ls {"
      <+> RP.userArmPattern (RP.typeHead ty) n all_
      <+> "=> {" <+> hsep ["let" <+> v <+> "= unsafe { ::std::ptr::read(" <> v <> ") };" | v <- all_]
      <+> RP.userFieldTake field ("__morloc_lf" <> pretty i) <+> "},"
      <+> "#[allow(unreachable_patterns)] _ => unreachable!()"
      <+> "} }"
  where
    field = case drop i fs of
      (f : _) -> fst f
      [] -> error ("userCtorField: arm " <> T.unpack n <> " has no field " <> show i)
    all_ = ["__morloc_lf" <> pretty j | (j, _) <- indexed fs]
    one = [if j == i then "__morloc_lf" else "_" | (j, _) <- indexed fs]
    arm s' yield =
      "match" <+> s' <+> "{"
        <+> RP.userArmPattern (RP.typeHead ty) n one <+> "=>" <+> yield <> ","
        <+> "#[allow(unreachable_patterns)] _ => unreachable!()"
        <+> "}"

-- | Match a subject already known to be in arm @n@ and yield an expression
-- over its payload, @mlc_b@.
rustArmField :: MDoc -> Text -> MDoc -> MDoc -> MDoc
rustArmField ty n subj yield =
  "match" <+> subj <+> "{"
    <+> RP.typeHead ty <> "::" <> pretty n <> "(__morloc_lb)"
    <+> "=>" <+> yield <> ","
    <+> "#[allow(unreachable_patterns)] _ => unreachable!()"
    <+> "}"

-- | Take field @i@ out of arm @n@'s payload (OWN-5): the box gives the
-- field up when it holds the only handle, and the field is cloned otherwise
-- ('::rustmorloc::MlcTake'). An arm's one field is its box, so reading the box
-- out and forgetting the shell moves the whole value.
rustTakeField :: MDoc -> Text -> Int -> MDoc -> MDoc
rustTakeField ty n i subj =
  "{ let __morloc_ls = ::std::mem::ManuallyDrop::new(" <> subj <> "); match &*__morloc_ls {"
    <+> RP.typeHead ty <> "::" <> pretty n <> "(__morloc_lb)"
    <+> "=> ::rustmorloc::MlcTake::take_with(unsafe { ::std::ptr::read(__morloc_lb) }, |__morloc_lv| __morloc_lv." <> pretty i
    <> ", |__morloc_lv| ::rustmorloc::mlc_copy!(__morloc_lv." <> pretty i <> ")),"
    <+> "#[allow(unreachable_patterns)] _ => unreachable!()"
    <+> "} }"

-- | A native let of the IR that holds a borrow (OWN-6) is typed as a
-- reference; every other let binds the value its right-hand side was adapted
-- to upstream.
rustMakeLet :: LowerConfig RustM -> (Int -> MDoc) -> Int -> Maybe TypeF -> Maybe (NativeExpr, Bind) -> PoolDocs -> PoolDocs -> RustM PoolDocs
rustMakeLet cfg namer letIndex mt mrhs p1 p2 = do
  wire <- rustWireLet cfg letIndex mrhs
  annDoc <- rustLetAnnotation letIndex mt (fmap snd mrhs)
  -- A loop-carried local's entry deserialize let is reassigned each iteration by
  -- the loop's continue, so it must bind mutably.
  carried <- asks oeLoopCarried
  let lentLet = mrhs >>= \(_, bd) -> rustLentFrom letIndex bd
  ts <- maybe (return "") rustTypeOf mt
  let letKw = if Set.member letIndex carried then "let mut" else "let"
      letLines
        | Just value <- wire = ["let" <+> namer letIndex <+> "=" <+> value <> ";"]
        | Just cond <- lentLet = rustLentLet cond (namer letIndex) ts p1
        | otherwise = [letKw <+> namer letIndex <> annDoc <+> "=" <+> poolExpr p1 <> ";"]
      rs = poolPriorLines p1 <> letLines <> poolPriorLines p2
  return $
    PoolDocs
      { poolCompleteManifolds = poolCompleteManifolds p1 <> poolCompleteManifolds p2
      , poolExpr = poolExpr p2
      , poolPriorLines = rs
      , poolPriorExprs = poolPriorExprs p1 <> poolPriorExprs p2
      , poolReturnFlag = poolReturnFlag p1 || poolReturnFlag p2
      , poolLent = poolLent p2
      , poolThunk = Nothing
      , poolChain = Nothing
      }

-- | OWN-12: the undecoded argument a let of 'wireLets' holds, where its
-- Rust type has such a form.
rustWireLet :: LowerConfig RustM -> Int -> Maybe (NativeExpr, Bind) -> RustM (Maybe MDoc)
rustWireLet cfg i mrhs = do
  wires <- asks oeWireLets
  case mrhs of
    Just (DeserializeN _ ast (BndVarS _ j), _) | Set.member i wires -> do
      (x, stmts) <- expandDeserialize cfg (svarNamer rustLocals j) ast
      return $ case (x, stmts) of
        (IDesCall sid (Just t) _ e, [])
          | ty <- render (RP.rustType t)
          , ty == "String" || "Vec<" `T.isPrefixOf` ty ->
              Just ("::rustmorloc::wire_value::<" <> pretty ty <> ">(" <> RP.printExpr e <> ", " <> RP.schemaRef sid <> ")")
        _ -> Nothing
    _ -> return Nothing

-- | The type annotation of let @letIndex@ of type @mt@ (Nothing: a serial
-- packet), given whether it binds a native right-hand side.
rustLetAnnotation :: Int -> Maybe TypeF -> Maybe Bind -> RustM MDoc
rustLetAnnotation letIndex mt bd =
  case mt of
    Just t | isFunctionTypeF t -> return ""
    Just t
      | Just b <- bd
      , boundMode "Rust" letIndex b == LetBorrow -> do ts <- rustTypeOf t; return (":" <+> "&" <> ts)
    Just t -> do ts <- rustTypeOf t; return (":" <+> ts)
    Nothing -> return (":" <+> "*mut u8")

-- | Native tail-loop assembly. Walks the 'LoopBody' decision tree into a Rust
-- @loop { ... }@ expression bound to the serial result: guards render to
-- @if/else@, native/serial lets to @let@ locals, a base leaf to @break <base>;@
-- (the loop expression's value), and a continue leaf to @let@ temps for the
-- new value of each slot it changes, followed by reassignment of those slots
-- ('changedSlots'). Every temp is computed before any reassignment; which
-- reads move is OWN-2's, and which locals are borrows is OWN-6's.
rustMakeLoop :: LoopResult -> Slots -> [(Int, Maybe PoolDocs)] -> LoopBody LowN LowS PoolDocs -> RustM PoolDocs
rustMakeLoop res slots carried body = do
  resultIdx <- getCounter
  let lent = rustLentLoop slots
  resT <- case res of
    LoopResultSerial -> return "*mut u8"
    LoopResultNative t -> (if isJust lent then rustCow else id) <$> rustTypeOf t
  let resultVar = (helperNamer rustLocals) resultIdx
  bodyLines <- walk body
  -- A native loop's locals are its own, started from their initializers.
  let initLines = concat [poolPriorLines d <> ["let mut" <+> (nvarNamer rustLocals) i <+> "=" <+> poolExpr d <> ";"] | (i, Just d) <- carried]
      loopExpr = vsep ["loop {", indent 4 (vsep bodyLines), "}"]
      resultDecl = "let" <+> resultVar <> ":" <+> resT <+> "=" <+> loopExpr <> ";"
      leaves = loopBodyDocs body <> [d | (_, Just d) <- carried]
  return $ PoolDocs
    { poolCompleteManifolds = concatMap poolCompleteManifolds leaves
    , poolExpr = resultVar
    , poolPriorLines = initLines <> [resultDecl]
    , poolPriorExprs = concatMap poolPriorExprs leaves
    , poolReturnFlag = True
    , poolLent = Nothing
    , poolThunk = Nothing
    , poolChain = Nothing
    }
  where
    walk (LoopBase seDocs) =
      return $ poolPriorLines seDocs <> ["break" <+> poolExpr seDocs <> ";"]
    -- A slot the continue leaves as it is gets no temporary.
    walk (LoopContinue xs) = do
      let changed = [(i, v) | (i, v, _) <- changedSlots [(i, o, d) | (i, Low o d) <- xs]]
      tmpVars <- map (helperNamer rustLocals) <$> mapM (const getCounter) changed
      let priors = concatMap (poolPriorLines . snd) changed
          tmpAssigns = zipWithSame (\tv (_, cd) -> "let" <+> tv <+> "=" <+> poolExpr cd <> ";") tmpVars changed
          reassigns = zipWithSame (\(i, _) tv -> (nvarNamer rustLocals) i <+> "=" <+> tv <> ";") changed tmpVars
      return $ priors <> tmpAssigns <> reassigns
    walk (LoopNLetB i bd (Low r neDocs) b) = do
      annot <- rustLetAnnotation i (Just (typeFof r)) (Just bd)
      let lentLet = rustLentFrom i bd
      ts <- rustTypeOf (typeFof r)
      rest <- walk b
      let letLines
            | Just cond <- lentLet = rustLentLet cond ((nvarNamer rustLocals) i) ts neDocs
            | otherwise = ["let" <+> (nvarNamer rustLocals) i <> annot <+> "=" <+> poolExpr neDocs <> ";"]
      return $ poolPriorLines neDocs <> letLines <> rest
    walk (LoopSLet i (Low _ seDocs) b) = do
      rest <- walk b
      return $ poolPriorLines seDocs <> ["let" <+> (svarNamer rustLocals) i <+> "=" <+> poolExpr seDocs <> ";"] <> rest
    walk (LoopIf (Low _ guardDocs) t e) = do
      tLines <- walk t
      eLines <- walk e
      -- Every branch ends the iteration, so the else branch follows the
      -- guarded one rather than nesting in it (EMIT-5).
      let next = ["continue;" | not (loopBodyBreaks t)]
          ifBlock = vsep ["if" <+> poolExpr guardDocs <+> "{", indent 4 (vsep (tLines <> next)), "}"]
      return $ poolPriorLines guardDocs <> [ifBlock] <> eLines

-- | A chain of guards as one flat block (EMIT-5): a labeled block that
-- breaks out with the first arm whose test holds.
rustMakeIfLadder :: NativeExpr -> Guards -> RustM (MDoc, MDoc)
rustMakeIfLadder origExpr (Guards (c1, _, t1) rungs (_, eD)) = do
  idx <- getCounter
  let v = (helperNamer rustLocals) idx
      label = "'mlc_g" <> pretty idx
  lent <- rustLentIf origExpr
  typeStr <- (if lent then rustCondCow else id) <$> rustTypeOf (typeFof origExpr)
  let taken c d = vsep ["if" <+> parens c <+> "{", indent 4 (vsep (poolPriorLines d ++ ["break" <+> label <+> poolExpr d <> ";"])), "}"]
      body =
        [taken c1 t1]
          <> concat [pre <> [taken c d] | (pre, c, _, d) <- toList rungs]
          <> poolPriorLines eD
          <> [poolExpr eD]
  return (v, vsep ["let" <+> v <> ":" <+> typeStr <+> "=" <+> label <> ": {", indent 4 (vsep body), "};"])

-- | Native @if@ expression, bound to a fresh temp so it composes as a value.
-- The arms are already adapted to the owned result type by the shared 'IfN_'
-- lowering (via 'adaptOwnedElem'), so they splice directly into the owned let.
rustMakeIf :: NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs -> RustM PoolDocs
rustMakeIf origExpr condDocs thenDocs elseDocs = do
  idx <- getCounter
  let v = (helperNamer rustLocals) idx
  -- Both arms have the same rendered type, function-valued or not, so the
  -- conditional SELECTS one and the binding names that type. A suspension
  -- used to be special-cased into a third closure that re-tested the
  -- condition on every force, because no binding could name the two arms'
  -- distinct closure types; one spelling for a function value removed the
  -- reason. Selecting costs one allocation and one indirection less, and
  -- evaluates the condition once.
  lent <- rustLentIf origExpr
  ifStmt <- do
      typeStr <- (if lent then rustCondCow else id) <$> rustTypeOf (typeFof origExpr)
      return $
        vsep
          [ "let" <+> v <> ":" <+> typeStr <+> "= if" <+> parens (poolExpr condDocs) <+> "{"
          , indent 4 (vsep (poolPriorLines thenDocs ++ [poolExpr thenDocs]))
          , "} else {"
          , indent 4 (vsep (poolPriorLines elseDocs ++ [poolExpr elseDocs]))
          , "};"
          ]
  return $
    PoolDocs
      { poolCompleteManifolds =
          poolCompleteManifolds condDocs <> poolCompleteManifolds thenDocs <> poolCompleteManifolds elseDocs
      , poolExpr = v
      , poolPriorLines = poolPriorLines condDocs <> [ifStmt]
      , poolPriorExprs = poolPriorExprs condDocs <> poolPriorExprs thenDocs <> poolPriorExprs elseDocs
      , poolReturnFlag = poolReturnFlag condDocs || poolReturnFlag thenDocs || poolReturnFlag elseDocs
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }

-- | Emit a manifold function definition (@unsafe fn m{i}(..) -> ..@).
-- Deduplicated per (local/remote) so a manifold visited from multiple sites is
-- defined once, matching the C++ member.
-- | The trace line, as a Rust literal, of a manifold that records its call on
-- the frame stack (STATE-5): a call of a named function, labeled with its
-- definition (DIAG-5).
rustFrameLine :: RustState -> Int -> Maybe MDoc
rustFrameLine st callIndex = case rsDebugInfo st callIndex of
  Nothing -> Nothing
  Just (userName, srclocStr) ->
    let nameOut = if T.null userName then "_" else userName
        srclocSuffix = if T.null srclocStr then "" else ", " <> srclocStr
        frameText =
          "\n  at " <> nameOut <> " [rust] (mid=" <> T.pack (show callIndex) <> srclocSuffix <> ")"
     in Just (dquotes (pretty (RP.rustEscape frameText)))

-- | The trace line a manifold pushes on entry: one that records its call
-- and is not a leaf (STATE-5).
rustEntryFrameLine :: RustState -> Int -> Maybe MDoc
rustEntryFrameLine st callIndex
  | Set.member callIndex (rsLeaves st) = Nothing
  | otherwise = rustFrameLine st callIndex

rustMakeFunction ::
  Int -> Maybe Modes -> MDoc -> [Arg TypeM] -> TypeM -> [MDoc] -> MDoc -> Maybe HeadManifoldForm -> Bool -> RustM (Maybe MDoc)
rustMakeFunction callIndex md mname args manifoldType priorLines body headForm isClosure = do
  st <- CMS.get
  let isRemote = case headForm of
        Just HeadManifoldFormRemoteWorker -> True
        _ -> False
      (tag, pmodes, rmode) = case md of
        Just m' -> modesOf "Rust" callIndex m'
        Nothing -> (FormRef, map (const ParamBorrow) args, ResultOwned)
      twin = tag == FormByValue
      done
        | twin = False
        | isRemote = Set.member callIndex (rsRemoteSet st)
        | otherwise = Set.member callIndex (rsLocalSet st)
  if done
    then return Nothing
    else do
      CMS.modify $ \s ->
        if twin
          then s
          else
            if isRemote
              then s {rsRemoteSet = Set.insert callIndex (rsRemoteSet s)}
              else s {rsLocalSet = Set.insert callIndex (rsLocalSet s)}
      -- A function value is a trait object in every position, so a returned
      -- closure names no lifetime: it owns what it captures ('capInit')
      -- and a captured function value is an `Arc` clone, not a borrow.
      retStr0 <- rustReturnType manifoldType
      -- OWN-8: the by-reference form of a manifold that may lend its result
      -- ties the result to the one parameter it lends from.
      let lent = case rmode of
            ResultLent ps | not isRemote -> Just ps
            _ -> Nothing
          lendsFrom j = maybe False (j `elem`) lent
          retStr = maybe retStr0 (const (rustCow retStr0)) lent
      typedArgs <-
        mapM
          ( \(j, (p, a@(Arg i t))) -> case () of
              _ | lendsFrom j, p == ParamBorrow, rustArgIsRef t -> rustArgOfLent a
                | lendsFrom j -> error (T.unpack (render (MM.compilerBugMsg callStack ("OWN-8 parameter n" <> pretty i <+> "is not a reference"))))
                | p == ParamBorrow -> rustArgOf a
                | otherwise -> (\ts -> (argNamer rustLocals) a <> ":" <+> ts) <$> rustArgType t
          )
          (indexed (zipSame pmodes args))
      let fullName
            | twin = mname <> "_v"
            | isRemote = mname <> "_remote"
            | isJust lent = mname <> "<'a>"
            | otherwise = mname
          decl = "unsafe fn" <+> fullName <> tupled typedArgs <+> "->" <+> retStr
          -- STATE-5: a named function records its call; the pop is in its
          -- return statement ('lcFrameReturn'), which follows any sourced
          -- call. A function that records nothing and calls sourced code
          -- keeps a frame at the call (PANIC-15).
          frameStmts = case rustEntryFrameLine st callIndex of
            Nothing -> []
            Just lit -> ["::rustmorloc::frame_push(" <> lit <> ");"]
          leaf = Set.member callIndex (rsLeaves st)
          callFrame
            | null frameStmts && T.any (== userCallMark) (render (vsep (priorLines ++ [body]))) =
                ["let __morloc_call = ::rustmorloc::CallFrame;"]
            | otherwise = []
          -- A labeled manifold is wrapped in a LogGuard: start on
          -- construction, pass or fail on drop. Nothing is placed after the
          -- body because a generated body ends in `return <expr>;`, which
          -- makes any following statement unreachable -- Drop runs on every
          -- path out regardless. The foreign-callee side is skipped for the
          -- same reason as in the C++ member -- the caller pool's wrap already
          -- spans the round trip.
          litOrEmpty = maybe (dquotes mempty) (\t -> dquotes (pretty (RP.rustEscape t)))
          logged = case Map.lookup callIndex (rsLogTemplates st) of
            Just tmpl | not (isForeignCalleeForm headForm) -> Just tmpl
            _ -> Nothing
          bodyLines = case logged of
            Nothing -> priorLines ++ [body]
            Just tmpl ->
              let guardStmt =
                    "let __morloc_log = ::rustmorloc::LogGuard::new("
                      <> hsep (punctuate ","
                           [ dquotes (pretty (RP.rustEscape (renderedGroup tmpl)))
                           , litOrEmpty (renderedStart tmpl)
                           , litOrEmpty (renderedPass tmpl)
                           , litOrEmpty (renderedFail tmpl)
                           , litOrEmpty (renderedBenchKey tmpl)
                           ])
                      <> ");"
               in guardStmt : priorLines ++ [body]
      -- STATE-6: a closure, which code outside morloc may call and whose
      -- panic it may catch, restores the depth it found when a panic
      -- leaves it.
      let inner = frameStmts ++ callFrame ++ bodyLines
          caught onPanic =
            [ "match ::std::panic::catch_unwind(::std::panic::AssertUnwindSafe(||" <+> "{"
            , indent 4 (vsep inner)
            , "})) {"
            , indent 4 (vsep ["Ok(v) => v,", "Err(p) =>" <+> onPanic <> ","])
            , "}"
            ]
          fnBody
            -- STATE-5, STATE-6: a leaf does its frame work only when a panic
            -- leaves it.
            | leaf && isClosure =
                caught ("::rustmorloc::leaf_closure_unwind(" <> maybe "None" (\lit -> "Some(" <> lit <> ")") (rustFrameLine st callIndex) <> ", p)")
            | leaf, Just lit <- rustFrameLine st callIndex =
                caught ("::rustmorloc::leaf_unwind(" <> lit <> ", p)")
            | isClosure =
                [ "let __morloc_saved = ::rustmorloc::frame_enter();"
                , "match ::std::panic::catch_unwind(::std::panic::AssertUnwindSafe(||" <+> "{"
                , indent 4 (vsep inner)
                , "})) {"
                , indent 4 (vsep ["Ok(v) => v,", "Err(p) => ::rustmorloc::closure_rethrow(__morloc_saved, p),"])
                , "}"
                ]
            | otherwise = inner
      return . Just $
        vsep [decl <+> "{", indent 4 (vsep fnBody), "}"]

-- | Whether a closure wire form has a closure among its arguments or as its
-- result.
