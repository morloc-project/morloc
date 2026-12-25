{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Grammars.Translator.Imperative
Description : Imperative IR for two-phase translation
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Provides an imperative IR for code generation. The fold from the compiler's
SerialManifold/NativeExpr AST to IR is written once; per-language printers
convert IR to source code.
-}
module Morloc.CodeGenerator.Grammars.Translator.Imperative
  ( -- * IR types
    IStmt (..)
  , IExpr (..)
  , IParam (..)
  , IType (..)
  , IAccessor (..)
  , IFunMeta (..)
  , IProgram (..)

    -- * IType rendering and conversion
  , renderIType
  , renderITypeText
  , toIType

    -- * Program construction
  , buildProgram
  , buildProgramM
  , papplySteps

    -- * Lowering: serialize/deserialize expansion
  , expandSerialize
  , schemaIdOf
  , expandDeserialize
  , containsClosure
  , WireUse (..)
  , crossing
  , nativeToWire
  , wireToNative

    -- * Expression lowering
  , lowerSerialExpr
  , lowerNativeExpr

    -- * Manifold lowering
  , lowerSerialManifold
  , lowerNativeManifold
  , defaultFoldRules
  , Low (..)
  , LowArg (..)
  , LowN
  , LowS
  , loopBodyDocs

    -- * Full lowering config
  , LowerConfig (..)
  , ThunkCapture (..)
  , FoldFn (..)
  , infixOperator
  , LoopResult (..)
  , LoopLocal (..)
  , ArgSite (..)
  , plainSourcedCall
  , IOwnership (..)
  , FieldRead (..)

    -- * Ownership of a projected value
  , ProjectionTakes (..)
  , projectionTakes
  , getterOfVar
  , ptFinalTakes
  , armIndex
  , markLastReads
  , markLastReadsWith
  , markLastReadsSeeded
  , MarkEnv (..)
  , markEnv
  , argReadsOf
  , namesOf
  , stepReads
  , markLastReadsInBody
  , markLastReadsInNative
  , namedIn
  , moveWalk
  , TakenPart (..)
  , takenPartOf
  , refersInto
  , loopBorrowLocals
  , loopBorrowLocalsExcept
  , ownedPartLets
  , keptIn
  , usesIndex
  , paramReads
  , loopSlots
  , BorrowPart (..)
  , BorrowTest (..)
  , borrowPartOf
  , varIndex
  , consumedParams
  , nativeManifoldsUnder
  , contextTransfers
  , zipModes
  , argBaseRead
  , RNode (..)
  , rnodeChildren
  , heldBlocks
  , namesIn
  , rnodeLet
  , freshIndexAfter
  , rnodeNames
  , rnodeBinds
  , aliasChain
  , readCounts
  , isLastRead
  , takenSubject
  , projectionRead
  , serialReadOf
  , serialReturnsLocal
  , nativeReturnsLocal
  , readTransfer
  , borrowableRoot
  , nativeArgTypeF

    -- * Default serialize/deserialize (for Python/R)
  , defaultSerialize
  , defaultDeserialize

    -- * Re-exported type alias
  , IndexM
  ) where

import Morloc.Data.Zip (indexed, mapIndexedM, zip3Indexed, zip3Same, zipSame, zipWith3Same, zipWithSame)
import Control.Monad.Identity (Identity, runIdentity)
import qualified Control.Monad.State as CMS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Tuple (swap)
import qualified Data.Text as T
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.Grammars.Common
  ( Chain (..)
  , capturesNothing
  , ChainDocs (..)
  , ChainKind (..)
  , Guards (..)
  , DispatchEntry (..)
  , PoolDocs (..)
  , argNamer
  , collectManifoldIds
  , extractLocalDispatch
  , extractRemoteDispatch
  , helperNamer
  , isForeignCalleeForm
  , mergePoolDocs
  , setPoolExpr
  , clearDerived
  , nvarNamer
  , provideClosure
  , hasClosure
  , StageEntry (..)
  , svarNamer
  )
import Morloc.CodeGenerator.LogTemplate (RenderedTemplate (..))
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.SchemaText (WireSchema (..))
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Projection
import Morloc.CodeGenerator.RNode
import Morloc.CodeGenerator.SegmentShape (Segment, segmentBody)
import Morloc.CodeGenerator.Serial (closeClosures, isSerializable, serialAstHasString, serialAstToNativeType, wireSchemaOf)
import Morloc.Data.Doc
import Morloc.Monad (IndexState, compilerBugMsg)
import GHC.Stack (HasCallStack, callStack)

-- Statements
data IStmt
  = IFunDef IFunMeta [IParam] [IStmt] IExpr
  | IAssign Text (Maybe IType) IExpr
  | -- | resultVar, resultType, iterVar, collection, bodyStmts, yieldExpr
    -- Python/C++: resultVar = []; for iterVar in collection: bodyStmts; resultVar.append(yieldExpr)
    -- R: resultVar <- lapply(collection, function(iterVar) { bodyStmts; yieldExpr })
    -- resultType is used by C++ for typed declarations; Python/R pass Nothing
    IMapList Text (Maybe IType) Text IExpr [IStmt] IExpr
  | -- | resultVar, resultType, condition, thenStmts, thenExpr, elseStmts, elseExpr
    -- Semantics: declare resultVar; if cond { thenStmts; resultVar = thenExpr } else { elseStmts; resultVar = elseExpr }
    -- For elif chains, elseStmts contains another IIf and elseExpr is unused (IVar resultVar)
    IIf Text (Maybe IType) IExpr [IStmt] IExpr [IStmt] IExpr
  | -- | resultVar, resultType (optional<final>), source (optional<raw>),
    -- unwrappedVar, unwrappedType (raw), bodyStmts, bodyExpr.
    -- Lifts an inner transformation through an Optional. If source is
    -- null, resultVar is null; otherwise unwrappedVar is bound to the
    -- source's contents, bodyStmts run, and resultVar is set to a
    -- wrapped bodyExpr. Used by SerialOptional in expand{Ser,Deser}ialize
    -- when the inner SerialAST itself requires statement-level construction.
    IIfNotNull Text (Maybe IType) IExpr Text (Maybe IType) [IStmt] IExpr
  | IReturn IExpr
  | IExprStmt IExpr

-- Expressions
data IExpr
  = ICall Text (Maybe [IType]) [[IExpr]]
  | IVar Text
  | IBoolLit Bool
  | IIntLit (Maybe Text) Integer  -- concrete type name (e.g. "int64_t"), Nothing for default
  | IRealLit (Maybe Text) RealLit  -- concrete type name (e.g. "float"), Nothing for default
  | IStrLit (Maybe Text) Text  -- concrete type name (e.g. "bytes"), Nothing for default
  | INullLit (Maybe IType)
  | -- | The one value of @Unit@. Distinct from 'INullLit', which is
    -- the absent value of an optional: a language whose unit and
    -- none are different expressions (Rust's @()@ and
    -- @Option::None@) cannot spell one with the other.
    IUnitLit
  | IListLit [IExpr]
  | ITupleLit [IExpr]
  | IRecordLit NamType FVar [(Key, IExpr)]
  | IAccess IExpr IAccessor
  | ISerCall Int IExpr -- put_value(schemaId, expr)
  -- get_value[<T>](schemaId, expr); type used by C++ template. The Bool says
  -- whether the deserialized type carries a native string anywhere inside it,
  -- which is what a receiving language that cannot hold an interior NUL needs
  -- to know. It is carried here rather than decided in the printer because
  -- only this layer still has the SerialAST.
  | IDesCall Int (Maybe IType) Bool IExpr
  | IForeignCall Text Int [IExpr]
  | IRemoteCall Text Int RemoteResources [IExpr]
  | ILambda [Text] IExpr
  | IRawExpr Text
  | IEval IExpr -- eval: call effect with no args
  | IIntrinsicSave SaveFormat Int IExpr IExpr IExpr -- format, schemaId, level, data, path
  | IIntrinsicLoad Int (Maybe IType) IExpr -- schemaId, returnType, path -> result (nullable)
  | IIntrinsicHash Int IExpr -- schemaId, data -> hex string
  | IIntrinsicCompare Intrinsic Int IExpr IExpr -- @eq or @le, schemaId, two values -> Bool
  | IIntrinsicShow Int IExpr -- schemaId, data -> JSON string
  | IIntrinsicRead Int (Maybe IType) IExpr -- schemaId, returnType, json_string -> typed data (nullable)
  | IIntrinsicConvert Bool Bool Bool Int Int (Maybe IType) (Maybe (IExpr, IExpr)) IExpr -- check?, bytewise?, owned value?, source schemaId, target schemaId, converted type, the Ok and Err arms of a Try built here, value (INTR-10, INTR-11)
  | IIntrinsicUnpack Int (Maybe IType) IExpr -- schemaId, returnType, packet bytes -> typed data
  | IIntrinsicConform Int IExpr -- schemaId, wire-form literal -> the form the decoder gives the schema
  | IIntrinsicOpenIFile Int IExpr -- schema id of what the file stores, path -> handle
  | IIntrinsicClose IExpr -- handle -> ()
  | IIntrinsicUnlinkTemp IExpr
      -- ^ @close given a Str path: unlink a registered temp file (created
      --   by @tmpfile) and drop it from the registry. Errors if the path
      --   was not registered -- @close is not a general file-removal tool.
  | IIntrinsicFSchema IExpr -- path -> schema string
  | IIntrinsicFLength IExpr
      -- ^ handle -> Int element count (read from cached StreamDiag)
  | IIntrinsicStreamLayout Int (Maybe IType) IExpr
      -- ^ @streamLayout on an IFile: schemaId of the [(U64,U64,U64)] result,
      --   return type (for C++ template), handle expression. Per-language
      --   wrappers call mlc_stream_layout and deserialise via
      --   from_voidstar<List<Tuple3<...>>>.
  | IIntrinsicIFileWalk Int (Maybe IType) IExpr IExpr [IExpr]
      -- ^ Unified IFile pattern walker.
      --   schemaId of the result type, return type (for C++ template),
      --   path string expression, handle expression, list of runtime
      --   args (bracket bounds, in DFS order). The walker resolves
      --   the path against the file's value schema; each bracket step
      --   consumes args (1 for `.[]`, 3 for `.[:]`). Per-language
      --   wrappers marshal the runtime args (each an
      --   @Optional<Int64>@-shaped pair) into the C ABI.
  | IIntrinsicNext Int (Maybe IType) IExpr
      -- ^ @next on an IStream: schemaId of the [a] result, return type
      --   (for C++ template), handle expression. Per-language wrappers
      --   call mlc_next and deserialise via from_voidstar<List<T>>.
  | IIntrinsicStream IExpr
      -- ^ @stream :: IFile [a] -> <IO> IStream a: derive an IStream
      --   handle from an open IFile handle (independent fd/mmap/cursor).
  | IIntrinsicOpenOStream Int IExpr
      -- ^ @open :: <IO> (OStream a): schemaId of the list-of-element
      --   `[a]` (streams are list-shaped) and the path expression. The
      --   runtime creates the file and writes the stream header with
      --   the schema metadata block.
  | IIntrinsicOpenIStream Int IExpr
      -- ^ @open :: <IO> (IStream a): schemaId of the list-of-element
      --   `[a]` and the path expression. The declared schema lets the
      --   runtime open the stdin sentinel (routing to the nexus stdin
      --   channel and guarding the incoming stream schema); for a real
      --   file the schema is still read from disk.
  | IIntrinsicWrite Bool Int IExpr IExpr IExpr
      -- ^ @write: schemaId of the [a] value type, level, value, handle.
  | IIntrinsicAppend Int IExpr
      -- ^ @append :: Str -> <IO> (OStream a): schemaId of `[a]`, path.
  | IIntrinsicConcat IExpr IExpr
      -- ^ @concat :: [Str] -> Str -> <IO> (): paths expr, dest expr.
  | IIntrinsicChannel Int
      -- ^ internal @channel: schemaId of the stream's `[a]`.
  | IIntrinsicSpawn Int IExpr IExpr
      -- ^ internal @spawn: schemaId of the producer's OStream argument,
      --   the channel handle, the producer.
  | IIntrinsicSettle IExpr
      -- ^ internal @settle: the channel handle.
  | IIntrinsicFlush IExpr
      -- ^ @flush :: OStream a -> <IO> (): force any buffered elements
      --   to be emitted as a sub-packet. Single-argument: handle expr.
  | IIntrinsicTell
      -- ^ @tell :: <IO> U64: nullary. Number of elements written to the
      --   process's @stdout OStream so far (its element_count).
  | IIntrinsicReplay Bool Int (Maybe IType) IExpr IExpr
      -- ^ @replay: whether the function takes each frame by value, schemaId
      --   of one frame (the list `[a]`), element type `a`, stream handle,
      --   function. The per-language helper reads the
      --   stream to its end and calls the function on each frame.
  | IIntrinsicGather Bool Int (Maybe IType) IExpr
      -- ^ @gather: whether the batches are held natively (else gathered
      --   through a temp-file stream), schemaId of the `[a]` result, its
      --   type, the function run on the handle.
  | IIntrinsicGatherPut Int IExpr IExpr
      -- ^ native @gatherput: schemaId of the batch, handle, batch.
  | IIntrinsicFold Bool (Maybe Int) (Maybe IType) (Maybe IType) IExpr IExpr IExpr IExpr
      -- ^ @fold: whether its batches go through a temp-file stream (FOLD-9),
      --   schemaId of a batch (Nothing: no wire form), the accumulator and
      --   batch types, init, step, combine, the function run on the handle.
  | IIntrinsicFoldPut (Maybe Int) (Maybe IType) (Maybe IType) IExpr IExpr IExpr
      -- ^ @foldput: schemaId of the batch (Nothing: no wire form), the
      --   accumulator and batch types, step, handle, batch.
  | IIntrinsicTmpfile
      -- ^ @tmpfile :: <IO> Str: nullary. Create a fresh empty file in the
      --   morloc tmpdir, register it for removal at end-of-call, and return
      --   its path. Used by the whole-form with:/render: gather.
  | IIntrinsicStdin Int
      -- ^ @stdin :: <IO> IStream a: nullary. schemaId of `[a]`.
  | IIntrinsicStdout Int
      -- ^ @stdout :: <IO> OStream a: nullary. schemaId of `[a]`.
  | IIntrinsicStderr Int
      -- ^ @stderr :: <IO> OStream a: nullary. schemaId of `[a]`.
  | IIntrinsicThrow (Maybe IType) IExpr
      -- ^ @throw :: e -> a: abandon the computation with this message. The
      -- result type @a@ appears nowhere but the return, so a statically
      -- typed member that spells the raise as a value needs it given.

data IParam = IParam Text (Maybe IType)

{- | Structured type representation for the IR.
Carries enough information for any language's printer to render typed declarations.
-}
data IType
  = -- | Primitive type: "int", "double", "std::string", "bool", etc.
    ITyPrim Text
  | -- | List/vector type
    ITyList IType
  | -- | Tuple type
    ITyTuple [IType]
  | -- | Record: name, type params, fields
    ITyRecord Text [IType] [(Key, IType)]
  | -- | Function type
    ITyFunction [IType] IType
  | -- | Unit/void type
    ITyUnit
  | -- | Named type with parameters (e.g., Map k v)
    ITyNamed Text [IType]
  | -- | Serialized data (e.g., const uint8_t* in C++)
    ITySerial
  | -- | Optional type (e.g., std::optional<T> in C++)
    ITyOptional IType
  | -- | Type not known or not needed (Python, R)
    ITyUnknown
  deriving (Show, Eq, Ord)

{- | Render an IType to an MDoc for use in code generation output.
This is used by printers that need the type as rendered text.
-}
renderIType :: IType -> MDoc
renderIType (ITyPrim t) = pretty t
renderIType (ITyList t) = "std::vector<" <> renderIType t <> ">"
renderIType (ITyTuple ts) = "std::tuple<" <> hcat (punctuate ", " (map renderIType ts)) <> ">"
renderIType (ITyRecord name [] _) = pretty name
renderIType (ITyRecord name params _) = pretty name <> encloseSep "<" ">" "," (map renderIType params)
renderIType (ITyFunction args ret) = "std::function<" <> renderIType ret <> tupled (map renderIType args) <> ">"
renderIType ITyUnit = "void"
renderIType (ITyNamed name []) = pretty name
renderIType (ITyNamed name params) = pretty name <> encloseSep "<" ">" "," (map renderIType params)
renderIType (ITyOptional t) = "std::optional<" <> renderIType t <> ">"
renderIType ITySerial = "const uint8_t*"
renderIType ITyUnknown = "auto"

-- | Render an IType to Text (for macro expansion, etc.)
renderITypeText :: IType -> Text
renderITypeText = render . renderIType

{- | Convert a rendered MDoc type to an opaque IType.
This is a transitional bridge: preserves the rendered form as ITyNamed.
C++ currently produces rendered MDoc types; this wraps them for the new IR.
-}
toIType :: MDoc -> IType
toIType d = ITyNamed (render d) []

data IAccessor
  = IIdx Int
  | IKey Key
  | IField Text

data IFunMeta = IFunMeta
  { ifName :: Text
  , ifReturnType :: Maybe IType
  , ifHeadForm :: Maybe HeadManifoldForm
  }

data IProgram = IProgram
  { ipSources :: [Text]
    -- ^ Module-top / parent-load source lines: the language preamble (runtime
    -- bootstrap) for the interpreted pools, or the includes for C++/Rust.
  , ipIncludes :: [Text]
    -- ^ User `source` imports, kept separate so interpreted pools can defer them
    -- past the worker fork (importing thread-spinning libraries in the
    -- coordinator parent and then forking is unsafe on macOS). Empty for the
    -- C++/Rust members, whose includes live in 'ipSources'.
  , ipManifolds :: [Text]
  , ipLocalDispatch :: [DispatchEntry]
  , ipRemoteDispatch :: [DispatchEntry]
  , ipSchemaTable :: [(Text, Maybe Text)]
    -- ^ Each schema's hinted text and, where it differs, its hint-free
    -- text; index = schema ID.
  , ipLogTemplates :: Map.Map Int RenderedTemplate
    -- ^ Per-labeled-midx pre-rendered log templates. See 'LogTemplate'.
  , ipClosureTable :: Map.Map Int ([Text], [Text], Text)
    -- ^ Per-closure-mid wire schemas: (captured-arg schemas, bound-arg schemas,
    -- result schema). Drives the home-pool serial dispatch wrapper and the reify
    -- path for defunctionalized closures that cross a language boundary. Empty
    -- for pools that produce no crossing closures.
  , ipStageTable :: Map.Map Int StageEntry
    -- ^ The program's stage table, the same in each pool, read by its
    -- @mlc_papply@.
  , ipWireConverters :: [Text]
    -- ^ The functions the closure codecs name, which convert a value whose
    -- type has a packer to and from its wire form; defined ahead of the
    -- closure table.
  }

-- | Build an IProgram from pre-rendered sources and manifolds (pure, for Python/R).
--
-- Foreign-callee midxes are stripped from the templates map: a cross-pool
-- labeled call exists once in each pool, and the caller's wrap already
-- measures the full call (socket round-trip included). Wrapping the callee
-- would double-count.
buildProgram ::
  Map.Map Int Text ->
  Map.Map Int RenderedTemplate ->
  [MDoc] ->  -- module-top sources (preamble for py/r, includes for cpp/rust)
  [MDoc] ->  -- deferred user includes (py/r); empty for cpp/rust
  [MDoc] ->
  [SerialManifold] ->
  [(Text, Maybe Text)] ->
  Map.Map Int ([Text], [Text], Text) ->
  IProgram
buildProgram labels templates sources includes manifolds es schemas closureTable =
  let definedIds = collectManifoldIds es
      foreignCalleeIds =
        Set.fromList [i | SerialManifold i _ _ f _ <- es, isForeignCalleeForm (Just f)]
      labels' = Map.restrictKeys labels definedIds
                  `Map.withoutKeys` foreignCalleeIds
      templates' = Map.restrictKeys templates definedIds
                     `Map.withoutKeys` foreignCalleeIds
   in IProgram
        { ipSources = map render sources
        , ipIncludes = map render includes
        , ipManifolds = map render manifolds
        , ipLocalDispatch = extractLocalDispatch labels' es
        , ipRemoteDispatch = extractRemoteDispatch labels' es
        , ipSchemaTable = schemas
        , ipLogTemplates = templates'
        , ipClosureTable = closureTable
        , ipStageTable = Map.empty
        , ipWireConverters = []
        }

-- | Build an IProgram monadically (for C++ where translateSegment runs in a monad).
-- | A partial application written one argument at a time: @step ts acc x@
-- applies @acc@, a function of the argument types @ts@ (then the rest), to
-- @x@, its first argument.
papplySteps :: ([MDoc] -> MDoc -> MDoc -> MDoc) -> [MDoc] -> MDoc -> [MDoc] -> MDoc
papplySteps step = go
  where
    go ts@(_ : rest) acc (x : xs) = go rest (step ts acc x) xs
    go _ acc _ = acc

buildProgramM ::
  (Monad m) =>
  Map.Map Int Text ->
  Map.Map Int RenderedTemplate ->
  [MDoc] ->  -- module-top sources
  [MDoc] ->  -- deferred user includes (empty for cpp/rust)
  [SerialManifold] ->
  (SerialManifold -> m MDoc) ->
  m [(Text, Maybe Text)] ->
  Map.Map Int ([Text], [Text], Text) ->
  m IProgram
buildProgramM labels templates sources includes es translateSeg getSchemas closureTable = do
  manifolds <- mapM translateSeg es
  schemas <- getSchemas
  return $ buildProgram labels templates sources includes manifolds es schemas closureTable

-- | A call of a named source function with the arguments as they are.
plainSourcedCall :: MDoc -> [MDoc] -> MDoc
plainSourcedCall f as = f <> (if null as then tupled as else tupledNoFold as)

-- | Which kind of call an argument is being passed into. Members that vary
-- argument passing by call kind (currently only Rust) branch on this; the
-- others ignore it. Every argument-emission site names its kind, so a new
-- call-emitting path is forced to choose one rather than defaulting silently.
data ArgSite
  = SourcedArg Source Int
  -- ^ i-th argument of a sourced foreign call (carries the declared signature
  -- so a member can, e.g., pass a type-variable parameter by reference)
  | ManifoldArg Int Int
  -- ^ argument of a generated manifold call: the callee and the position of
  -- its parameter
  | TwinArg Int Int
  -- ^ argument of a call of a manifold's by-value form (OWN-7), named as by
  -- 'ManifoldArg'
  | ClosureArg
  -- ^ argument of a native closure application (a function-valued variable)

-- | The ownership form a lowered native expression evaluates to. Members that
-- do not distinguish ownership (C++/Python/R) treat everything as 'Owned'; the
-- Rust member uses it to decide whether to clone, dereference, or borrow an
-- expression at a use site (its borrow-by-default parameter convention makes a
-- non-'Copy' parameter a reference, so feeding it to an owned position requires
-- a clone).
data IOwnership
  = Owned
  -- ^ an owned value (@T@): a literal, a call result, a constructor
  | BorrowedRef
  -- ^ a shared reference (@&T@): a non-'Copy' bound variable, or a
  -- constructor field read in place (OWN-6)
  | BorrowedPlace
  -- ^ a place of type @T@ reached through a borrow (a field of a borrowed
  -- value): moving it out needs a clone, but it is not itself a reference
  deriving (Eq, Show)

-- | How a constructor field is read: taken out of its subject (OWN-5),
-- borrowed where it lies (OWN-6), or copied out.
data FieldRead = FieldTake | FieldBorrow | FieldCopy
  deriving (Eq, Show)

-- | A sourced binary operator written between its operands.
infixOperator :: Source -> (TypeM, IOwnership, MDoc) -> (TypeM, IOwnership, MDoc) -> MDoc
infixOperator src (_, _, l) (_, _, r) = parens (l <+> pretty (unSrcName (srcName src)) <+> r)

-- | Per-language configuration for lowering
data LowerConfig m = LowerConfig
  { lcLocalPrefix :: Text
  -- ^ The prefix of every local generated code declares (Common's namers):
  -- one the language reserves, so no sourced name is shadowed.
  , lcSrcName :: Source -> MDoc
  , lcOperator :: Source -> (TypeM, IOwnership, MDoc) -> (TypeM, IOwnership, MDoc) -> MDoc
  -- ^ Apply a sourced binary operator to its two operands, each with its
  -- type and ownership.
  , lcApplySrcGroup :: MDoc -> [MDoc] -> MDoc
  -- ^ Apply one CONTINUATION group of a curried source call (@f(a)(b)@, the
  -- groups a source statement's @\@rsize@ declares). The first group is the
  -- call itself; each later group applies the function value the previous
  -- group returned. Default is juxtaposition, which is how a host language
  -- with first-class callables spells it.
  , lcFoldStep :: FoldFn -> MDoc -> MDoc
  -- ^ A fold's step as the runtime calls it, given what it is (COPY-7).
  , lcFoldCombine :: FoldFn -> MDoc -> MDoc
  , lcForkChecked :: Bool -> MDoc -> MDoc
  -- ^ FORK-17: a call of user code, wrapped for the fork check; True when it
  -- returns unit.
  , lcPackerCall :: MDoc -> MDoc -> MDoc
  -- ^ A call of a packer on a value.
  , lcCrossingCall :: MDoc -> MDoc -> MDoc
  -- ^ The same where the value crosses between languages, whose failure no
  -- @\@try@ catches (FAIL-7).
  , lcSourcedResult :: Source -> Int -> TypeF -> MDoc -> MDoc
  -- ^ The value a source call given this many arguments returns, of this
  -- type, as morloc holds it. Default is identity; Rust stores a function
  -- the host made ('impl Fn') as a function value (HOST-8).
  , lcSourcedCall :: Source -> [TypeM] -> [MDoc] -> MDoc
  -- ^ A source function called with these arguments, already adapted by
  -- 'lcSourcedArg', given the morloc type of each.
  , lcSourcedArg :: ArgSite -> IOwnership -> TypeM -> MDoc -> MDoc
  -- ^ How to pass one argument at a call, given the call kind ('ArgSite'), the
  -- argument's ownership ('IOwnership'), its 'TypeM', and its rendered
  -- expression. Default is identity (C++/Generic pass args unchanged); Rust
  -- borrows non-'Copy' native args so a value fanned out to several consumers is
  -- shared, borrows every argument of a closure application to match the
  -- by-reference @Fn(&T, ...)@ calling convention, and clones/derefs a borrowed
  -- argument passed to a by-value parameter.
  , lcConstArg :: Maybe [TypeM] -> TypeM -> MDoc -> MDoc
  -- ^ Pass an argument that names a value ('namedArgs') to a sourced call or
  -- a function value so the callee cannot change it (CPP-1). For an operand
  -- of a sourced operator, the operand types are given. Default is identity.
  , lcOwnership :: NativeExpr -> m IOwnership
  -- ^ The ownership form a native expression evaluates to (default: always
  -- 'Owned'). Computed from the original IR so a use site can adapt it; monadic
  -- because a bound variable's ownership depends on the enclosing manifold's
  -- parameter conventions (tracked in member state).
  , lcLendable :: NativeExpr -> Bool
  -- ^ Whether a part, as this projection reads it, may be lent rather than
  -- copied (OWN-6)
  , lcArgManifoldOwnership :: NativeManifold -> m IOwnership
  -- ^ The ownership of the value produced by a manifold used as an argument (a
  -- 'NativeArgManifold'). Always 'Owned' -- a manifold call materializes an owned
  -- value (its return type is the owned @T@, and the return sink clones a borrowed
  -- body) -- so no member distinguishes on the manifold.
  , lcBindCallArgs :: Bool
  -- ^ Bind every computed call argument to a local before the call. Set for a
  -- language that passes arguments unevaluated (R), where an argument nested
  -- in a call would otherwise run inside the callee's frame, or not at all if
  -- the callee never reads it.
  , lcOwnArg :: IOwnership -> TypeF -> MDoc -> MDoc
  -- ^ Adapt an expression to an owned value at an owned sink (a container
  -- element, a return, a let binding, a by-value parameter). Default is identity;
  -- Rust clones a borrowed non-'Copy' value and dereferences a borrowed 'Copy'
  -- reference.
  , lcReadArg :: IOwnership -> MDoc -> MDoc
  -- ^ Adapt an expression to a place a read-only sink takes the address of (a
  -- value serialized, shown, hashed or saved). Default is identity; Rust
  -- dereferences a borrowed reference, so the sink reborrows the value rather
  -- than referencing the reference.
  , lcVariantLit :: MDoc -> Text -> Int -> [MDoc] -> MDoc
  -- ^ Build a payload-bearing `data` value: the type's native spelling at
  -- this occurrence, the arm's name, its 0-based tag, and the rendered
  -- field expressions.
  --
  -- The spelling is the RENDERED type, not the concrete name the type was
  -- declared with: a user's per-language form may be a template, and what
  -- a constructor of @Box Int@ has to name is the instantiation.
  --
  -- Each backend constructs one its own way -- a Rust or C++ enum arm takes
  -- its fields positionally, a Python dataclass is called by name, an R S3
  -- value is a classed list -- so there is no shared spelling to default to.
  , lcEnumLit :: MDoc -> EnumArms -> Text -> Int -> MDoc
  -- ^ Render a `data` constructor as a value in this language: the enum's
  -- rendered type, its arms, the constructor's own name, and its wire tag.
  --
  -- All four are needed because the backends disagree about what an enum
  -- value IS. C++ and Rust name it (@DNA::A@). Python receives the tag as a
  -- plain int from the runtime, so the tag is the value. R holds an ordered
  -- factor, which is its whole level set plus a 1-based code into it, so a
  -- literal cannot be written without the other constructors.
  , lcNoArmMatched :: Maybe (MDoc -> MDoc -> MDoc)
  -- ^ Where a value's form is not checked by its type, the expression a
  -- branch on its arm takes when no arm matched, given the type's rendered
  -- spelling and the subject; then the last arm is tested too. Nothing where
  -- the type guarantees one arm matches.
  , lcVariantTagTest :: MDoc -> Text -> Int -> MDoc -> MDoc
  -- ^ Test whether a payload-bearing value carries a given arm: the type's
  -- rendered spelling, the arm's name, its tag, and the subject.
  --
  -- Separate from 'lcEnumTagTest' because an arm carries arguments:
  -- equality would compare payloads where a pattern must test the
  -- discriminant alone. Every backend asks a different way (@matches!@,
  -- @holds_alternative@, @isinstance@, @inherits@).
  , lcCtorField :: FieldRead -> MDoc -> Text -> Int -> Int -> MDoc -> MDoc
  -- ^ Read one field out of a value whose arm is already established: how
  -- the field is read, the type's rendered spelling, the arm's name, its
  -- tag, the field's index, the subject.
  --
  -- Only ever emitted under a passing tag test, and unreachable from
  -- surface syntax -- a getter aimed at a `data` type is rejected, because
  -- which fields exist depends on the constructor.
  , lcEnumWireByte :: MDoc -> EnumArms -> MDoc -> MDoc
  -- ^ The wire byte of an argument-free constructor's value
  -- ('IntrWireByte'), as the language's U8: the enum's rendered type, its
  -- arms, and the subject.
  , lcEnumTagTest :: MDoc -> EnumArms -> Text -> Int -> MDoc -> MDoc
  -- ^ Test whether an argument-free constructor's value carries a given
  -- tag ('IntrTagTest'): the enum's rendered type, its arms, the
  -- constructor under test, its wire tag (an alphabet's symbol byte), and
  -- the subject.
  --
  -- Sibling of 'lcVariantTagTest', and takes the same arguments for the
  -- same reason: a test cannot be spelled from two rendered expressions
  -- alone. An enum holds nothing but its tag, so every backend still
  -- writes a native @==@ -- but against different right-hand sides, and R
  -- deliberately compares against the bare constructor name rather than
  -- against the factor 'lcEnumLit' builds, which would allocate a whole
  -- level set per test.
  , lcListLenTest :: MDoc -> Int -> MDoc
  -- ^ Test whether a list has exactly this many elements ('IntrListLenTest'):
  -- the subject and the length.
  , lcListElem :: FieldRead -> MDoc -> Int -> MDoc
  -- ^ Read the element at a 0-based index of a list ('IntrListElem'),
  -- taken, read in place or copied: the subject and the index. Only ever
  -- emitted under a passing 'lcListLenTest', so the index is in range.
  , lcCoerceOptional :: MDoc -> MDoc
  -- ^ Widen a value to an optional (@CoerceToOptional@). Default is identity: in
  -- C++/Python/R a @T@ is a valid @?T@ (their serializers are schema-driven). In
  -- Rust @?T@ is a distinct @Option<T>@ whose wire layout is type-driven, so the
  -- value must be wrapped in @Some(..)@. The coercion is only inserted to widen a
  -- non-optional inner, so this never double-wraps.
  , lcTypeOf :: TypeF -> m (Maybe IType)
  , lcSerialAstType :: SerialAST -> m (Maybe IType)
  -- ^ type of a SerialAST for serialization (used for C++ typed declarations)
  , lcDeserialAstType :: SerialAST -> m (Maybe IType)
  -- ^ type of a SerialAST for deserialization (for C++, uses shallowType)
  , lcRawDeserialAstType :: SerialAST -> m (Maybe IType)
  -- ^ raw deserialized type for the _get_value template parameter (C++ specific)
  -- For records, C++ converts to std::tuple; for others, uses serialAstToType
  , lcTypeMOf :: TypeM -> m (Maybe IType)
  , lcPackerName :: Source -> MDoc
  , lcUnpackerName :: Source -> MDoc
  -- | Whether the argument passed to a pack/unpack function during serialize
  -- weaving must be borrowed. Default is 'False' (C++/Py/R bind a value to a
  -- const-ref/by-value param implicitly); Rust borrows a non-'Copy' arg so it
  -- matches the packer's `&T` parameter. The argument is the arg's type.
  , lcBorrowPackArg :: TypeF -> Bool
  , lcLendPart :: TypeF -> Bool
  -- ^ Whether naming a part of this type as a value moves it out, so that a
  -- wire form holds a reference to the part, or a copy of it.
  , lcWireListIter :: MDoc -> MDoc -> (MDoc, MDoc)
  -- ^ A native list walked to write its wire form, and its loop variable:
  -- the collection to loop over and how the body names an element.
  , lcRecordAccessor :: NamType -> FVar -> Bool -> SerialAST -> MDoc -> MDoc -> m (MDoc, Bool)
  -- ^ A field of a native record on its way to the wire, given whether the
  -- field is moved out of the record and its wire form, with whether parts of
  -- what is given may be moved out in turn.
  , lcWireField :: SerialAST -> Key -> SerialAST -> IExpr -> m IExpr
  -- ^ A field read from the wire, as the native record given first holds it.
  , lcDeserialRecordAccessor :: Int -> Key -> MDoc -> MDoc
  -- ^ How to access record fields during deserialization.
  -- For Python/R: same as lcRecordAccessor (by key name)
  -- For C++: uses tuple indexing since records are deserialized as tuples
  , lcTupleAccessor :: Int -> MDoc -> MDoc
  , lcNewIndex :: m Int
  , -- expression/arg lowering fields
    lcPrintExpr :: IExpr -> MDoc
  , lcPrintStmt :: IStmt -> MDoc
  , -- | A pattern call: its result type, its argument types, and the pattern
    -- with its rendered arguments.
    lcEvalPattern :: TypeF -> [TypeF] -> PatApp MDoc -> m MDoc
  -- ^ Pattern evaluation (language-specific because patterns use
  -- language-specific constructors for tuples/records)
  , lcTakeSetter :: NativeExpr -> TypeF -> Selector -> [MDoc] -> m (Maybe MDoc)
  -- ^ A setter whose receiver is kept (OWN-2): the receiver's original, the
  -- result type, the selector, and the receiver and values. 'Nothing'
  -- renders it with 'lcEvalPattern'.
  , lcTakeGetter :: TypeF -> Selector -> MDoc -> m (Maybe MDoc)
  -- ^ A getter on a receiver it owns (OWN-5): the receiver's type, the
  -- selector and the receiver. 'Nothing' renders it with 'lcEvalPattern'.
  , lcListConstructor :: TypeF -> FVar -> [ArgF] -> [MDoc] -> m MDoc
  -- ^ Build a list literal of the given type from rendered elements, each
  -- kept ('lcMoveRead'). R needs FVar to choose c() vs list(). The arguments
  -- are the full applied list, kind arguments included.
  , lcTupleConstructor :: [MDoc] -> MDoc
  -- ^ Build a tuple literal from rendered elements.
  , lcRecordConstructor :: TypeF -> NamType -> FVar -> [ArgF] -> [(Key, MDoc)] -> m PoolDocs
  -- ^ Build a record literal. C++ needs type lookup + counter for temp var.
  , lcMoveRead :: Transfer -> MDoc -> Maybe MDoc
  -- ^ A read rendered as given, where a sink keeps it: the moved read when
  -- its decision moves it (OWN-2, OWN-3, OWN-7); Nothing where the member
  -- renders it as it is.
  , lcTwinCall :: Int -> [CallArg] -> m (Maybe MDoc)
  -- ^ The name of manifold @m@'s by-value form, for a call with these
  -- arguments, when the call uses it (OWN-7); Nothing calls the manifold by
  -- its own name.
  , lcFormProbe :: Int -> [CallArg] -> m ([MDoc] -> MDoc -> MDoc)
  -- ^ A call of manifold @m@ with these arguments, given its printed
  -- arguments and its text, as a test mode checks its form (OWN-7); the
  -- text unchanged outside one.
  , lcCallResult :: Int -> FormTag -> m ResultMode
  -- ^ How form @tag@ of manifold @m@ returns its result (OWN-8)
  , lcOwnLent :: MDoc -> MDoc
  -- ^ A value lent or owned (OWN-8, OWN-10) read as an owned value
  , lcContextOwnership :: TypeM -> Transfer -> IOwnership
  -- ^ How a native context argument of a fully applied call is held, given
  -- the decision the IR carries for it (OWN-3).
  , lcMoveWhereAccepted :: [MDoc] -> MDoc -> MDoc -> MDoc
  -- ^ A sourced call given the moved arguments where the callee accepts
  -- them, and the call with every argument as it is otherwise: the locals
  -- that move, the call with them moved, the call without.
  , lcKeepSlot :: Slots -> NativeExpr -> MDoc -> m MDoc
  -- ^ Adapt the value a native loop ends with, given the loop's 'Slots'
  -- and the value's original (OWN-2).
  , lcStoreField :: TypeF -> MDoc -> m MDoc
  -- ^ Adapt a value to its stored representation inside an aggregate (given the
  -- element/field type). Applied to record fields AND list/tuple elements.
  -- Default is identity; the Rust member wraps a function value in
  -- @Arc<dyn Fn>@ so it fits the boxed trait-object
  -- element type (a bare @impl Fn@ is illegal in a Vec/tuple/struct field, and
  -- the explicit cast is needed because a @vec![..]@ has no per-element declared
  -- type to drive the unsizing coercion). Monadic so the cast type can render.
  , lcPapply :: TypeF -> [TypeM] -> MDoc -> [MDoc] -> m MDoc
  -- ^ Partially apply a local function value (a 'PapplyP'): the result type
  -- (the function of the remaining arguments), the applied arguments' types,
  -- the function, and the arguments. The pool's runtime runs the function's
  -- stage entry when it has one ('mlc_papply').
  , lcApplyClosure :: MDoc -> [MDoc] -> MDoc
  -- ^ Apply a local function value (a 'LocalCallP') to its arguments. Default is
  -- a direct call @f(args)@; the Rust member parenthesizes the callee,
  -- @(f)(args)@, since a field or call expression cannot be called bare.
  , lcForeignCall :: MDoc -> Int -> [MDoc] -> MDoc
  , lcRemoteCall :: MDoc -> Int -> RemoteResources -> [MDoc] -> m PoolDocs
  , lcCacheBody :: SerialAST -> Text -> Int -> [(Arg TypeM, SerialAST)] -> PoolDocs -> m PoolDocs
  -- ^ Wrap a labeled manifold's body in a cache lookup. The returned
  -- 'PoolDocs' must set 'poolExpr' to the temp holding the cached or
  -- freshly-computed result. Args are paired with their 'SerialAST'
  -- so the hook can serialize native bindings and pass each arg's
  -- schema to the content-aware hash; the leading 'SerialAST' is the
  -- result schema (used by cache_store to materialize SHM-backed
  -- payloads before writing).
  , lcDebugWrap :: Maybe TypeF -> Int -> [(Arg TypeM, SerialAST)] -> PoolDocs -> m PoolDocs
  -- ^ Wrap a manifold body, of the given type if its value is native and
  -- not a packet, in a per-language try/catch that, on any
  -- thrown exception, serializes each arg via its 'SerialAST', calls
  -- @morloc_debug_record_frame@ with the (mid, schema, packet bytes)
  -- tuples, and re-raises. Zero cost on the happy path: only the
  -- try-frame overhead, no serialization or hashing. Each translator's
  -- lcDebugWrap closes over its own manifold @(name, srcloc)@ lookup
  -- (from 'makeManifoldDebugInfoLookup') and bakes the strings into the
  -- codegen'd call so the runtime can render them next to @mid=@.
  , lcMakeLet :: (Int -> MDoc) -> Int -> Maybe TypeF -> Maybe (NativeExpr, Bind) -> PoolDocs -> PoolDocs -> m PoolDocs
  -- ^ Let binding assembly at the PoolDocs level. A native let of the IR
  -- passes its right-hand side and how the local binds it; a serial or
  -- helper let passes nothing.
  , lcReleaseStmt :: Text -> MDoc
  -- ^ Produce a statement finishing with a let-bound packet variable:
  -- releasing the shared memory it owns, and, for a member that manages
  -- its own packet buffers, freeing the buffer too. Called at the end of
  -- the let's body, so what the packet holds is given back as soon as the
  -- body is done with it rather than accumulating until the next dispatch
  -- flush. For inline packets (no SHM), the runtime function this targets
  -- is a no-op on that half, so emitting the call unconditionally is safe.
  , lcReleaseBorrowedStmt :: Text -> MDoc
  -- ^ As 'lcReleaseStmt', for a packet whose bytes the value read out of
  -- it still refers to. A function value from another pool is the case
  -- that matters: it carries the packets of whatever it captured, so that
  -- it can be applied later or passed on. Only the shared memory is given
  -- back; the buffer stays.
  , lcReturn :: MDoc -> MDoc
  , lcFrameReturn :: Int -> Maybe Modes -> TypeM -> Bool -> MDoc -> m (Maybe MDoc)
  -- ^ For a manifold that records its call on the frame stack (STATE-5):
  -- its return statement, which pops the call once the result is computed
  -- (EMIT-3), given its mid, its modes (a native manifold's), return type, whether the returned expression
  -- names a local the function owns, and the expression. Nothing for a
  -- manifold that records nothing, which returns with 'lcReturn'.
  , -- | A copy of an argument packet the manifold returns as its result.
    -- The argument lives in the incoming call, which is released before the
    -- result is sent, so a language that frees packets by hand must return
    -- a copy holding its own reference; a collected language returns it.
    lcDupPacket :: MDoc -> MDoc
  , lcLoopBorrow :: Int -> LoopLocal -> NativeExpr -> m (Maybe MDoc)
  -- ^ A local that holds a borrow ('loopBorrowLocals'): the local, what
  -- kind of local it is, and the expression it is bound to, started from
  -- or replaced by, rendered as a borrow.
  -- 'Nothing' when the local holds a value.
  , lcLoopLetRhs :: Slots -> Int -> Bind -> NativeExpr -> PoolDocs -> m PoolDocs
  -- ^ The right-hand side of a native let in a loop body, given the let's
  -- index, binding and original expression. A loop let is emitted by the member's
  -- loop walker rather than 'lcMakeLet', so a member that binds some lets by
  -- taking their value (see 'projectionTakes') applies it here.
  , lcLetRhs :: Int -> Bind -> NativeExpr -> PoolDocs -> m PoolDocs
  -- ^ As 'lcLoopLetRhs', for a native let outside a loop: a member may
  -- rewrite the lowered right-hand side here, before 'lcMakeLet' binds it.
  , lcOwnPacketDecl :: MDoc -> MDoc -> Maybe (MDoc, MDoc)
  -- ^ Given an owner variable and a fresh packet expression, a statement
  -- declaring the owner (which releases the packet when its scope ends) and
  -- the expression reading the packet out of it. Nothing for a language
  -- that cannot scope a packet; the dispatch flush then releases it.
  , lcOwnedArg :: MDoc -> MDoc
  -- ^ A packet serialized for one call's argument list and used by nothing
  -- else, wrapped so it is released once the call has returned (and when an
  -- exception unwinds past the call). Identity for a language that cannot
  -- scope it; the dispatch flush then releases it.
  , lcMakeIf :: NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs -> m PoolDocs
  -- ^ origExpr, condDocs, thenDocs, elseDocs -> result PoolDocs
  -- Produces language-specific if/else structure using a temp result variable
  , lcMakeIfLadder :: NativeExpr -> Guards -> m (MDoc, MDoc)
  , lcLentIf :: NativeExpr -> m Bool
  -- ^ Whether a conditional's value is a local or a part of one it lends,
  -- or a value of its own (OWN-10)
  , lcLentArm :: NativeExpr -> NativeExpr -> PoolDocs -> PoolDocs -> m PoolDocs
  -- ^ An arm of such a conditional, given the conditional, the arm, its
  -- docs, and its docs adapted to an owned value
  , lcLentReturn :: Int -> Maybe Modes -> Maybe MDoc -> MDoc -> m MDoc
  -- ^ The value manifold @m@, of the given modes, returns, given its body's
  -- value lent or owned if it has one and the body's expression: a
  -- conditional's value lent or owned as it is, where the manifold returns
  -- its result lent or owned (OWN-8)
  -- ^ A chain of guards of the conditional's type as one flat block
  -- (EMIT-5): each test after the first runs, with its statements, only if
  -- no earlier one held. Gives the result's expression and the block.
  , lcShortCircuit :: Bool -> MDoc -> MDoc -> MDoc
  -- ^ The language's own short-circuit operator applied to two expressions:
  -- @True@ for and, @False@ for or. A conditional with a Bool literal arm
  -- and an arm that needs no statements is written with it (BASE-3).
  , lcChainLadder :: Bool -> MDoc -> MDoc -> [([MDoc], MDoc)] -> MDoc
  -- ^ A chain's ladder (EMIT-4): for and (@True@) or or, the flag, the
  -- first run, and each rung's statements and run. The flag is declared
  -- with the first run's value; each rung runs while the flag leaves the
  -- chain undecided and assigns its run to the flag.
  , lcMakeLoop :: LoopResult -> Slots -> [(Int, Maybe PoolDocs)] -> LoopBody LowN LowS PoolDocs -> m PoolDocs
  -- ^ Tail-loop assembly. Args: what a base leaf yields; each loop-carried
  -- native local id, with the value it starts from when the loop declares
  -- it; and the body, each guard, let and continue value lowered with its
  -- IR node (so a member can decide how each let binds) and each base leaf
  -- lowered. Emits @while(1){ <walk the tree: guards -> if/else,
  -- lets -> assignments, LoopBase -> result = base; break, LoopContinue ->
  -- reassign the loop-locals via temps> }@. The result 'PoolDocs' carries the
  -- loop as prior lines with the return flag set (a base value is the
  -- manifold's return). In a serial loop the locals are the manifold's
  -- native param vars (@nvarNamer id@), deserialized once by the manifold
  -- prologue; in a native loop they are declared from their initializers,
  -- since the parameters are read-only.
  , lcMakeCallback :: MDoc -> Maybe IType -> [MDoc] -> MDoc -> m ([MDoc], MDoc)
  -- ^ A one-argument function value: the parameter, its type, the statements
  -- of the body and its result -> (hoisted lines, function expression). Used
  -- where a runtime helper calls back with a value that must be finished
  -- first (a @replay frame of a packed element).
  , lcMakeDoBlock :: ThunkCapture -> TypeF -> [MDoc] -> MDoc -> m ([MDoc], MDoc)
  -- ^ type -> prior statements -> return expression -> (hoisted lines,
  -- suspended-thunk expression). Monadic so a language whose thunk form
  -- cannot hold statements (e.g. a Python lambda) can mint a fresh name
  -- for a hoisted def-thunk.
  -- The second argument is the Ok arm's payload type, when the language can
  -- name it; a typed language declares the Ok callback's parameter with it,
  -- so the body's result converts at the call rather than inside the arm's
  -- initializer.
  , lcMakeTry :: Maybe (TypeF, [MDoc], MDoc) -> MDoc -> Maybe MDoc -> (MDoc -> MDoc) -> (MDoc -> MDoc) -> MDoc
  -- ^ see below
  , lcTryArms :: Maybe MDoc -> (MDoc -> MDoc) -> (MDoc -> MDoc) -> (MDoc, MDoc)
  -- ^ the callbacks that build a Try's Ok from a value of the given payload
  -- type, handing the value on, and its Err from a message
  -- ^ @try body@: the type, statements and result of the body where it is
  -- a do-block written inline, the body as a no-arg thunk, a builder wrapping a value
  -- expression in the result's @Ok@ arm, and one wrapping a message
  -- expression in its @Err@ arm.
  --
  -- The arms are passed as builders rather than rendered because only the
  -- backend knows how to spell a unary lambda, and only the caller knows
  -- how to spell a variant literal for this particular @Try@ -- which
  -- differs between a mapped and a generated representation. Each backend
  -- calls its own @mlc_try@ helper, which owns the language's notion of
  -- which failures are catchable.
  , lcSerialize :: Maybe NativeExpr -> MDoc -> SerialAST -> m PoolDocs
  -- ^ Serialize a value, given the expression it is the value of where it
  -- has one
  , lcDeserialize :: TypeF -> MDoc -> SerialAST -> m (MDoc, [MDoc])
  , lcReifyClosure :: MDoc -> SerialAST -> m MDoc
  -- ^ Reify a defunctionalized closure value into its wire form: given the
  -- native closure expression and its 'SerialClosure', produce an expression
  -- yielding the tuple @(home_language, manifold_id, captured_packets)@ that the
  -- generic tuple codec then serializes. The 'SerialClosure' carries the arity,
  -- needed by backends whose reify is arity-indexed (e.g. Rust @reifyN@). Called
  -- at the serialize boundary for a 'SerialClosure'. See 'computeClosureSchemas'.
  , lcReflectClosure :: MDoc -> SerialAST -> m MDoc
  -- ^ Reflect an incoming closure wire form into a native callable: given the
  -- serialized packet expression and the 'SerialClosure' type, produce an
  -- expression yielding a callable that, on application, serializes its
  -- arguments, calls back to the home pool via @foreign_call@ on the closure's
  -- manifold id, and deserializes the result. Called at the deserialize
  -- boundary for a top-level 'SerialClosure' (the whole packet is the closure).
  , lcReflectClosureParsed :: MDoc -> SerialAST -> m MDoc
  -- ^ Like 'lcReflectClosure', but for a closure NESTED in an aggregate: the
  -- enclosing @get_value@ has already deserialized the wire tuple, so the given
  -- expression is the parsed @(home_language, manifold_id, captured_packets)@
  -- tuple, not a raw packet. Build the callable directly from it (no second
  -- @get_value@). Called at the deserialize boundary for a nested 'SerialClosure'.
  , lcDivertNestedClosure :: SerialAST -> Bool
  -- ^ Whether this backend routes THIS aggregate node through 'construct' so a
  -- closure inside it is reified/reflected in place, rather than the whole-value
  -- opaque-leaf short-circuit. C++/Python/R return True for any
  -- list/tuple/record/optional holding a closure; Rust returns False everywhere
  -- (nested-closure support is a documented follow-on -- a bare crossing closure
  -- still works). Lets the shared engine opt in per backend AND per aggregate
  -- shape.
  , -- manifold lowering fields
    lcMakeFunction ::
      Int ->
      Maybe Modes ->
      MDoc ->
      [Arg TypeM] ->
      TypeM ->
      [MDoc] ->
      MDoc ->
      Maybe HeadManifoldForm ->
      Bool ->
      m (Maybe MDoc)
  -- ^ mid, the form's modes (a native manifold's; Nothing for a serial
  -- one), name, all args, return (body) type, priorLines, body, headForm,
  -- and whether the function is a closure (code outside morloc may call it)
  -- Returns Nothing if dedup'd (C++), Just funcDef otherwise. The mid
  -- is threaded so the per-manifold error-wrap can look up user name
  -- and srcloc for the trace line.
  , lcManifoldName :: Int -> MDoc
  -- ^ The name of a manifold's function, given its id.
  , lcMakePass :: Int -> MDoc -> TypeM -> MDoc -> [Arg TypeM] -> m MDoc
  -- ^ Render a whole function/operator passed to a higher-order function
  -- (@ManifoldPass@), given the closure's own callable signature (from
  -- 'lcClosureSig'), the manifold name and its parameters. Most
  -- languages pass the manifold by name; the Rust member wraps it in a safe
  -- closure that adapts each argument to the manifold's parameter convention
  -- (deref a Copy scalar, forward a reference) since a bare @unsafe fn@ does
  -- not implement @Fn@.
  , lcMakeLambda :: Int -> MDoc -> TypeM -> MDoc -> [(Arg TypeM, Transfer)] -> [Arg TypeM] -> m MDoc
  -- ^ closureSig, name, contextArgs with their decisions, boundArgs - partial application
  -- expression. @closureSig@ is the language's rendering of the closure's own
  -- callable signature (from 'lcClosureSig'); languages that do not need it
  -- (Python, R) ignore it.
  , lcClosureSig :: TypeM -> m MDoc
  -- ^ Render a closure manifold's callable signature (e.g. C++ @int(int)@ for a
  -- @ManifoldPart@ that takes an int and returns an int). Empty for languages
  -- whose closures need no static signature.
  , lcRegisterSchema :: WireSchema -> m Int
  -- ^ Register a schema and return its unique ID (index into schema table)
  , lcSchemaFault :: MorlocError -> m ()
  -- ^ Record why a schema could not be built; the caller of the lowering
  -- raises it when the lowering ends.
  , lcTableImportFn :: Maybe Text
  -- ^ A runtime helper that converts a received Arrow record batch into the
  -- language type a module maps @Table@ to, given that type's name. Nothing
  -- for languages with a single table type.
  }

-- | The schema table ID of a tree's wire schema. A tree with none is
-- recorded as a fault for the lowering's caller to raise.
schemaIdOf :: (Monad m) => LowerConfig m -> SerialAST -> m Int
schemaIdOf cfg s = case wireSchemaOf s of
  Right ws -> lcRegisterSchema cfg ws
  Left e -> lcSchemaFault cfg e >> return 0

-- | True if a closure appears anywhere inside the AST. An aggregate is
-- @isSerializable@ even when it holds a closure field (a closure reports
-- serializable so a bare crossing closure hits the top-level reify/reflect
-- clause), so the recursion helpers must additionally refuse to treat such an
-- aggregate as an opaque leaf -- otherwise the nested closure field is never
-- routed through 'lcReifyClosure'/'lcReflectClosure'.
containsClosure :: SerialAST -> Bool
containsClosure = hasClosure

-- | A node that serializes as an opaque leaf: serializable AND not
-- diverted for in-place nested-closure handling by this backend.
isOpaqueLeaf :: LowerConfig m -> SerialAST -> Bool
isOpaqueLeaf cfg s = isSerializable s && not (lcDivertNestedClosure cfg s)

{- | Expand serialization into IR statements.
Returns (final expression representing the serialized value, prior statements).
-}
expandSerialize :: (Monad m) => LowerConfig m -> MDoc -> SerialAST -> m (IExpr, [IStmt])
-- A closure has no opaque leaf form: reify it into its wire tuple first, then
-- let the generic tuple codec serialize that tuple.
expandSerialize cfg v0 s0@(SerialClosure _ _) = do
  reified <- lcReifyClosure cfg v0 s0
  schemaId <- schemaIdOf cfg s0
  return (ISerCall schemaId (IRawExpr (render reified)), [])
expandSerialize cfg v0 s0 = do
  (stmts, vExpr) <- nativeToWire (crossing cfg) WireRead v0 s0
  schemaId <- schemaIdOf cfg s0
  return (ISerCall schemaId vExpr, stmts)

-- | The configuration for converting a value that crosses between languages.
crossing :: LowerConfig m -> LowerConfig m
crossing cfg = cfg {lcPackerCall = lcCrossingCall cfg}

-- | What becomes of a wire form: read where the value it was made from still
-- stands, so it may refer into that value, or returned with its declared type.
data WireUse = WireRead | WireReturned
  deriving (Eq, Show)

-- | How a wire form takes a part of the value it is made from: by reference,
-- by copy, or, from a value made for it alone, by moving it out.
data PartUse = Lent | Copied | Moved
  deriving (Eq, Show)

-- | A native value as its wire form: closures reified, packers unpacked. The
-- value is only read.
nativeToWire :: (Monad m) => LowerConfig m -> WireUse -> MDoc -> SerialAST -> m ([IStmt], IExpr)
nativeToWire cfg use v0 s0
  | isOpaqueLeaf cfg closed = return ([], IRawExpr (render v0))
  | otherwise = construct (if use == WireRead then Lent else Copied) v0 closed
  where
    closed = closeClosures s0

    go how v s
      | not (isOpaqueLeaf cfg s) = construct how v s
      | not (byRef s) || how == Moved = return ([], IRawExpr (render v))
      | how == Lent = return ([], IRawExpr (render ("&" <> parens v)))
      | otherwise = return ([], IRawExpr (render (v <> ".clone()")))

    -- a value just made, which nothing else holds
    made = go Moved

    byRef = lcLendPart cfg . serialAstToNativeType

    -- The declared type of a wire form that holds no reference.
    declared how s
      | how == Lent && refers s = return Nothing
      | otherwise = lcSerialAstType cfg s

    refers s
      | isOpaqueLeaf cfg s = byRef s
      | otherwise = case s of
          SerialList _ _ _ _ x -> refers x
          SerialTuple _ _ xs -> any refers xs
          SerialObject _ _ _ _ rs -> any (refers . snd) rs
          SerialOptional _ x -> refers x
          _ -> False

    -- A closure field inside an aggregate: reify it in place into its wire
    -- tuple, which the enclosing aggregate's generic codec then serializes
    -- against the closure field's tuple schema.
    construct _ v s@(SerialClosure _ _) = do
      reified <- lcReifyClosure cfg v s
      return ([], IRawExpr (render reified))
    -- An unpacked value that is not a leaf is read once per part, so it is
    -- bound to a local first, and the unpacker runs once.
    construct _ v (SerialPack _ (p, s))
      | isOpaqueLeaf cfg s = made call s
      | otherwise = do
          idx <- lcNewIndex cfg
          let h = render ((helperVar cfg) idx)
          (stmts, e) <- made (pretty h) s
          return (IAssign h Nothing (IRawExpr (render call)) : stmts, e)
      where
        unpacker = lcUnpackerName cfg (val (typePackerReverse p))
        arg = if lcBorrowPackArg cfg (typePackerPacked p) then "&(" <> v <> ")" else v
        call = lcPackerCall cfg unpacker arg
    construct how v lst@(SerialList _ _ _ _ s) = do
      idx <- lcNewIndex cfg
      resultType <- declared how lst
      let v' = render $ (helperVar cfg) idx
          iterVar = render $ pretty (lcLocalPrefix cfg) <> "i" <> pretty idx
          (coll, elemOf) = lcWireListIter cfg v (pretty iterVar)
      (before, x) <- go (if how == Moved then Copied else how) elemOf s
      return ([IMapList v' resultType iterVar (IRawExpr (render coll)) before x], IVar v')
    construct how v tup@(SerialTuple _ _ ss) = do
      results <- mapIndexedM (\i s -> go how (lcTupleAccessor cfg i v) s) ss
      let (befores, exprs) = unzip results
      idx <- lcNewIndex cfg
      typeM <- declared how tup
      let v' = render $ (helperVar cfg) idx
      return (concat befores ++ [IAssign v' typeM (ITupleLit exprs)], IVar v')
    construct how v obj@(SerialObject _ namType fv _ rs) = do
      results <- mapM (\(key, s) -> do
        (part, movable) <- lcRecordAccessor cfg namType fv (how == Moved && isOpaqueLeaf cfg s) s v (pretty key)
        go (if how == Moved && not movable then Copied else how) part s) rs
      let (befores, exprs) = unzip results
      idx <- lcNewIndex cfg
      typeM <- if how == Lent && refers obj then return (Just (ITyTuple (map (const ITyUnknown) rs))) else lcSerialAstType cfg obj
      let v' = render $ (helperVar cfg) idx
      let lit = IRecordLit namType fv (zipSame (map fst rs) exprs)
      return
        ( concat befores ++ [IAssign v' typeM lit]
        , IVar v'
        )
    construct how v opt@(SerialOptional _ innerS) = do
      idx <- lcNewIndex cfg
      resultType <- declared how opt
      -- The unwrapped value is the inner *user-facing* (shallow) type, not
      -- the wire form: the inner construct (e.g. SerialPack's unpacker)
      -- consumes the user-facing value and produces the wire form. Using
      -- lcSerialAstType here would declare u0 as the wire form and then
      -- pass it to an unpacker expecting the user-facing form, breaking
      -- compilation. lcDeserialAstType returns the shallow type per the
      -- C++ translator's `cppTypeOf . shallowType`.
      unwrappedType <- lcDeserialAstType cfg innerS
      let v' = render $ (helperVar cfg) idx
          uVar = lcLocalPrefix cfg <> "u" <> T.pack (show idx)
          (source, unwrapped)
            | byRef opt, how /= Moved = ("&" <> parens v, parens ("*" <> pretty uVar))
            | otherwise = (v, pretty uVar)
      (before, x) <- go how unwrapped innerS
      return
        ( [IIfNotNull v' resultType (IRawExpr (render source)) uVar unwrappedType before x]
        , IVar v'
        )
    -- A `data` value whose node does not convert its own arms is rebuilt
    -- arm by arm.
    construct _ v var@(SerialVariant _ (FV _ cv) _ _ arms@(_ : _)) = do
      ty <- nominalTypeDoc cfg (serialAstToNativeType var) cv
      resultType <- lcSerialAstType cfg var
      byVariantArm cfg resultType ty v arms $ \n i ss -> do
        results <- mapIndexedM (\j s -> made (lcCtorField cfg FieldCopy ty n i j v) s) ss
        let (befores, exprs) = unzip results
        return (concat befores, IRawExpr (render (lcVariantLit cfg ty n i (map (lcPrintExpr cfg) exprs))))
    construct _ _ _ = error "Unreachable in nativeToWire"

-- | A table always arrives as an Arrow record batch; when the module maps
-- @Table@ to some other library type and the language has a converter,
-- wrap the deserialized value in it, naming the mapped type.
tableImport :: LowerConfig m -> SerialAST -> IExpr -> IExpr
tableImport cfg (SerialObject _ NamTable (FV _ (CV cv)) _ _) e
  | Just fn <- lcTableImportFn cfg
  , not (T.null cv) =
      ICall fn Nothing [[e, IRawExpr (render (dquotes (pretty cv)))]]
tableImport _ _ e = e

{- | Expand deserialization into IR statements.
Returns (final expression representing the deserialized value, prior statements).
-}
expandDeserialize :: (Monad m) => LowerConfig m -> MDoc -> SerialAST -> m (IExpr, [IStmt])
-- A closure arrives as its wire tuple: reflect it into a native callable that
-- calls back to the producing pool on apply.
expandDeserialize cfg v0 s0@(SerialClosure _ _) = do
  reflected <- lcReflectClosure cfg v0 s0
  return (IRawExpr (render reflected), [])
expandDeserialize cfg v0 s0
  | isOpaqueLeaf cfg s0 = do
      schemaId <- schemaIdOf cfg s0
      desType <- lcDeserialAstType cfg s0
      let call = IDesCall schemaId desType (serialAstHasString s0) (IRawExpr (render v0))
      return (tableImport cfg s0 call, [])
  | otherwise = do
      idx <- lcNewIndex cfg
      rawType <- lcRawDeserialAstType cfg s0
      let rawvar = render $ (helperVar cfg) idx
      schemaId <- schemaIdOf cfg s0
      (x, befores) <- wireToNative (crossing cfg) ((helperVar cfg) idx) s0
      return (x, IAssign rawvar rawType (IDesCall schemaId rawType (serialAstHasString s0) (IRawExpr (render v0))) : befores)

-- | A parsed wire value as its native form: closures reflected, packers
-- applied.
wireToNative :: (Monad m) => LowerConfig m -> MDoc -> SerialAST -> m (IExpr, [IStmt])
wireToNative cfg v0 = check v0 . closeClosures
  where
    check v s
      | isOpaqueLeaf cfg s = return (IRawExpr (render v), [])
      | otherwise = construct v s

    -- A closure field: the enclosing get_value has already parsed its wire
    -- tuple, so reflect the parsed tuple in place into a native callable that
    -- RPCs back to the producing pool on application.
    construct v s@(SerialClosure _ _) = do
      reflected <- lcReflectClosureParsed cfg v s
      return (IRawExpr (render reflected), [])
    construct v (SerialPack _ (p, s')) = do
      (x, before) <- check v s'
      let packer = lcPackerName cfg (val (typePackerForward p))
          -- Borrow the packer's arg (the wire value) for a non-Copy wire type,
          -- matching a `&T` packer parameter.
          x' = if lcBorrowPackArg cfg (typePackerUnpacked p)
                 then "&(" <> lcPrintExpr cfg x <> ")"
                 else lcPrintExpr cfg x
      return (IRawExpr (render (lcPackerCall cfg packer x')), before)
    construct v lst@(SerialList _ _ _ _ s) = do
      idx <- lcNewIndex cfg
      resultType <- lcDeserialAstType cfg lst
      let v' = render $ (helperVar cfg) idx
          iterVar = render $ pretty (lcLocalPrefix cfg) <> "i" <> pretty idx
      (x, before) <- check (pretty (lcLocalPrefix cfg) <> "i" <> pretty idx) s
      return (IVar v', [IMapList v' resultType iterVar (IRawExpr (render v)) before x])
    construct v tup@(SerialTuple _ _ ss) = do
      results <- mapIndexedM (\i s -> check (lcTupleAccessor cfg i v) s) ss
      let (exprs, befores) = unzip results
      typeM <- lcDeserialAstType cfg tup
      v' <- (render . (helperVar cfg)) <$> lcNewIndex cfg
      return (IVar v', concat befores ++ [IAssign v' typeM (ITupleLit exprs)])
    construct v obj@(SerialObject _ namType fv _ rs) = do
      let accessor = lcDeserialRecordAccessor cfg
      results <- mapIndexedM (\i (k, s) -> check (accessor i k v) s) rs
      let (exprs, befores) = unzip results
      typeM <- lcDeserialAstType cfg obj
      idx <- lcNewIndex cfg
      let v' = render $ (helperVar cfg) idx
      held <- mapM (\((k, s), e) -> (,) k <$> lcWireField cfg obj k s e) (zipSame rs exprs)
      let lit = IRecordLit namType fv held
      return
        (IVar v', concat befores ++ [IAssign v' typeM lit])
    construct v opt@(SerialOptional _ innerS) = do
      idx <- lcNewIndex cfg
      resultType <- lcDeserialAstType cfg opt
      unwrappedType <- lcRawDeserialAstType cfg innerS
      let v' = render $ (helperVar cfg) idx
          uVar = lcLocalPrefix cfg <> "u" <> T.pack (show idx)
      (x, before) <- check (pretty uVar) innerS
      return
        ( IVar v'
        , [IIfNotNull v' resultType (IRawExpr (render v)) uVar unwrappedType before x]
        )
    -- A `data` value whose node does not convert its own arms is rebuilt
    -- arm by arm.
    construct v var@(SerialVariant _ (FV _ cv) _ _ arms@(_ : _)) = do
      ty <- nominalTypeDoc cfg (serialAstToNativeType var) cv
      resultType <- lcDeserialAstType cfg var
      swap <$> byVariantArm cfg resultType ty v arms (\n i ss -> do
        results <- mapIndexedM (\j s -> check (lcCtorField cfg FieldCopy ty n i j v) s) ss
        let (exprs, befores) = unzip results
        return (concat befores, IRawExpr (render (lcVariantLit cfg ty n i (map (lcPrintExpr cfg) exprs)))))
    construct _ _ = error "Unreachable in wireToNative"

-- | Branch on a variant's arm and rebuild the arms whose fields need
-- conversion; the others pass through as they are.
byVariantArm ::
  (Monad m) =>
  LowerConfig m ->
  Maybe IType ->
  MDoc ->
  MDoc ->
  [(Text, [SerialAST])] ->
  (Text -> Int -> [SerialAST] -> m ([IStmt], IExpr)) ->
  m ([IStmt], IExpr)
byVariantArm cfg resultType ty v arms rebuild = chain (indexed arms)
  where
    pass = return ([], IRawExpr (render v))
    arm (i, (n, ss))
      | all (isOpaqueLeaf cfg) ss = pass
      | otherwise = rebuild n i ss
    chain [] = pass
    chain [a@(i, (n, _))]
      | Just noMatch <- lcNoArmMatched cfg = do
          (thenStmts, thenExpr) <- arm a
          v' <- render . (helperVar cfg) <$> lcNewIndex cfg
          let cond = IRawExpr (render (lcVariantTagTest cfg ty n i v))
          return ([IIf v' resultType cond thenStmts thenExpr [] (IRawExpr (render (noMatch ty v)))], IVar v')
      | otherwise = arm a
    chain (a@(i, (n, _)) : rest) = do
      (thenStmts, thenExpr) <- arm a
      (elseStmts, elseExpr) <- chain rest
      v' <- render . (helperVar cfg) <$> lcNewIndex cfg
      let cond = IRawExpr (render (lcVariantTagTest cfg ty n i v))
      return ([IIf v' resultType cond thenStmts thenExpr elseStmts elseExpr], IVar v')

-- | What a tail loop's base leaves yield: a packet (a loop that is a pool's
-- serial entry) or a native value of the given type (a loop's native entry).
data LoopResult = LoopResultSerial | LoopResultNative TypeF

-- | A native let with its binding, a carried slot of a native loop with
-- the loop's slot modes and slots, or a carried slot of a serial loop.
data LoopLocal = LoopLetLocal Bind | LoopSlotLocal Slots [Int] | LoopSerialSlot

-- | Lower a serial expression to PoolDocs via the IR.
lowerSerialExpr ::
  (Monad m) =>
  LowerConfig m ->
  SerialExpr ->
  SerialExpr_ PoolDocs LowS LowN (TypeS, PoolDocs) LowArg ->
  m LowS
lowerSerialExpr cfg origExpr se = Low origExpr <$> lowerSerialExprRaw cfg origExpr se

lowerSerialExprRaw ::
  (Monad m) =>
  LowerConfig m ->
  SerialExpr ->
  SerialExpr_ PoolDocs LowS LowN (TypeS, PoolDocs) LowArg ->
  m PoolDocs
lowerSerialExprRaw _ _ (ManS_ f) = return f
lowerSerialExprRaw cfg _ (AppPoolS_ _ (PoolCall mid (Socket _ socketFile) ForeignCall args) _) =
  return $ defaultValue {poolExpr = lcForeignCall cfg socketFile mid (map (argName cfg) args)}
lowerSerialExprRaw cfg _ (AppPoolS_ _ (PoolCall mid (Socket _ socketFile) (RemoteCall res) args) _) =
  lcRemoteCall cfg socketFile mid res (map (argName cfg) args)
lowerSerialExprRaw cfg _ (AppRecS_ _ mid es) =
  return $ mergePoolDocs ((<>) (lcManifoldName cfg mid) . tupled) (map (ownFreshArg cfg) es)
lowerSerialExprRaw cfg _ (AppForeignRecS_ _ mid (Socket _ socketFile) es) =
  return $ mergePoolDocs (\args -> lcForeignCall cfg socketFile mid args) (map (ownFreshArg cfg) es)
lowerSerialExprRaw cfg _ (CacheBodyS_ _ resSa lbl mid args body) =
  lcCacheBody cfg resSa lbl mid args (lowDocs body)
lowerSerialExprRaw cfg _ (DebugWrapS_ _ mid args body) =
  lcDebugWrap cfg Nothing mid args (lowDocs body)
lowerSerialExprRaw cfg (ReturnS (BndVarS _ _)) (ReturnS_ (Low _ x)) =
  return $ ((setPoolExpr (lcDupPacket cfg (poolExpr x)) x) {poolReturnFlag = True})
lowerSerialExprRaw _ _ (ReturnS_ (Low _ x)) = return $ x {poolReturnFlag = True}
lowerSerialExprRaw cfg _ (LoopS_ _ ids body) = do
  body' <- adaptLoopBodyOwned cfg LoopSerialSlot (return . lowDocs) (runIdentity . foldSerialExprM serialVarsOf) body
  lcMakeLoop cfg LoopResultSerial SlotsUnset [(i, Nothing) | i <- ids] body'
lowerSerialExprRaw cfg _ (SerialLetS_ i (Low rhsE e1) (Low bodyS e2)) = case rhsE of
  -- The let RHS is a SerializeS, so the bound variable owns a put_value
  -- tracker entry. Wrap the body to bind its result to a temp helper var,
  -- emit a release call against the let-bound variable, and expose the
  -- temp as the new pool expression. This makes the SHM ref's lifetime
  -- end exactly at the body's last use of the bound variable rather than
  -- carrying it to the outer dispatch boundary.
  SerializeS _ _ -> do
    letResult <- lcMakeLet cfg (svar cfg) i Nothing Nothing e1 e2
    if serialReadOf i bodyS
      then return letResult
      else do
        tmpIdx <- lcNewIndex cfg
        let releaseLine = lcReleaseStmt cfg (render ((svar cfg) i))
            releaseBody =
              defaultValue
                { poolExpr = (helperVar cfg) tmpIdx
                , poolPriorLines = [releaseLine]
                }
        lcMakeLet cfg (helperVar cfg) tmpIdx Nothing Nothing letResult releaseBody
  _ -> lcMakeLet cfg (svar cfg) i Nothing Nothing e1 e2
lowerSerialExprRaw _ _ (NativeLetS_ i _ (Low (ManN (NativeManifold _ _ form _)) e1) (Low bodyE e2))
  | isClosureForm form
  , not (usesIndex i (RS bodyE))
  , not (Set.member i (runIdentity (foldSerialExprM serialVarsOf bodyE))) = return (dropClosureLet e1 e2)
-- As for a native let ('NativeLetN_'): the bound local is owned, unless it
-- is lent, so its RHS is an owned sink.
lowerSerialExprRaw cfg _ (NativeLetS_ i bd (Low rhsE e1) (Low _ e2)) = do
  e1' <-
    if lentBind bd
      then return e1
      else loopBorrowOr cfg i (LoopLetLocal bd) rhsE e1 (adaptOwnedElem cfg rhsE e1 >>= keepRhs cfg rhsE >>= lcLetRhs cfg i bd rhsE)
  lcMakeLet cfg (nvar cfg) i (Just (typeFof rhsE)) (Just (rhsE, bd)) e1' e2
lowerSerialExprRaw cfg _ (LetVarS_ _ i) = return $ defaultValue {poolExpr = (svar cfg) i}
lowerSerialExprRaw cfg _ (BndVarS_ _ i) = return $ defaultValue {poolExpr = (svar cfg) i}
lowerSerialExprRaw cfg _ (SerializeS_ s (Low origE e)) = do
  -- A wire form only reads the value it is made from, so a borrowed Rust
  -- value (e.g. a '&Vec' parameter) is reborrowed rather than cloned.
  e' <- adaptReadElem cfg origE e
  se <- lcSerialize cfg (Just origE) (poolExpr e') s
  return $ ((setPoolExpr (poolExpr se) e') {poolPriorLines = poolPriorLines e' <> poolPriorLines se})

-- | A projection root that a reference may point into: a variable, or another
-- projection of one.
borrowableRoot :: NativeExpr -> Bool
borrowableRoot e = isJust (varIndex e) || maybe False (all (notAnElem . fst) . plPath) (placeOf e)
  where
    notAnElem PElem {} = False
    notAnElem _ = True

-- | The takes of a segment's projection lets, before the plan has
-- decided which lets read in place (OWN-5, OWN-8, OWN-10).
data ProjectionTakes = ProjectionTakes
  { ptTakes :: Set.Set Int
  -- ^ the takes that own the part they take
  , ptCheap :: Set.Set Int
  -- ^ the cheap fields of an arm another value may share, each a take only
  -- where it releases the arm
  , ptReleases :: Set.Set Int -> Map.Map Int (Set.Set Int) -> Set.Set Int
  -- ^ the takes that release their arm (CPP-6), given the takes that are
  -- not takes after all and the lets read in place, each with the locals
  -- it may be lent from
  }

-- | The takes of a plan: the owning takes still taken, and the cheap takes
-- that release.
ptFinalTakes :: ProjectionTakes -> Set.Set Int -> Set.Set Int
ptFinalTakes pt rs = Set.unions [ptTakes pt, Set.intersection (ptCheap pt) rs]

-- | The takes of a segment's projection lets: the let indices whose
-- constructor-payload projection may TAKE the payload out of its subject
-- rather than copy it or alias it.
--
-- Taking a payload is not, in general, an operation on a frame-local. A
-- generated @data@ value holds its constructor's fields behind a shared
-- pointer, so copying the value shares the fields; emptying one through a
-- name that is dead can empty a value this frame never owned. Counting a
-- name's uses therefore proves nothing. This pass fires only where uniqueness
-- is a fact about how the subject was BUILT:
--
--   * the subject is a let of the projection's own manifold, never a
--     parameter, nor a local of an enclosing manifold a closure names by
--     the same index -- see the invariant on 'borrowableRoot';
--   * the subject's own right-hand side constructs a fresh value: a @\@try@
--     result or a constructor literal, each of which allocates its payload on
--     the spot and hands back the only reference to it;
--   * the projection is the subject's only use that could read or share that
--     payload on the path that runs it. A tag test reads the discriminant
--     and never the payload, and an arm that ends in a throw returns
--     nothing, so neither is counted, and of a conditional's two arms only
--     the one that uses the subject more is. Every other mention -- a
--     second projection, a capture, a pass to a call -- disqualifies it;
--   * walking the manifold in evaluation order, nothing names the subject
--     after the projection on the path that runs it (a throw's argument may
--     read it), and no suspension or closure names the subject or holds the
--     projection of a subject bound outside it, since it may run later or
--     more than once. @tagAfterMove@ allows a tag test after the
--     projection; a member sets it when its projection leaves the
--     discriminant readable.
--
-- A member consuming this set must render a bare-throw arm as non-returning,
-- which is what makes the throw exemption sound.
--
-- A getter of a tuple or record field is also taken (OWN-5), on weaker
-- conditions, since such a value holds its fields itself: its subject is any
-- variable, and on the path that runs the getter nothing after it names the
-- subject or a let that refers into or copies it. In a loop body the subject
-- is bound in that body or is a carried slot. A member renders the take as a
-- move, which leaves a subject it does not own unchanged. Where
-- @fieldsAfterTake@ holds of whether a let binds the subject, its type
-- and the taken field, a getter of another field may follow the take.
-- The segment is scanned as one body, its nested manifolds included; a
-- 'Segment' binds each let index once.
projectionTakes :: Bool -> (Bool -> TypeF -> [Either Int Text] -> Bool) -> (TakeShape -> Bool) -> (TypeF -> Bool) -> (Int -> Set.Set Int) -> (Int -> Bool) -> Segment -> ProjectionTakes
projectionTakes tagAfterMove fieldsAfterTake canTake cheap byValue lends seg = ProjectionTakes (fresh <> owningParts) (cheapParts `Set.difference` fresh) releases
  where
  sm@(SerialManifold _ _ _ _ body) = segmentBody seg
  scan = scanSM sm
  defs = Map.toList (csDefs scan)
  owners = letOwners sm
  -- the subject is a let of the projection's own manifold, built fresh
  isFresh subj letIdx =
    maybe False buildsFreshValue (Map.lookup subj (csDefs scan))
      && Map.lookup subj owners == Map.lookup letIdx owners
  fresh = Set.fromList
    [ letIdx
    | (letIdx, subjIdx) <- csProjections scan
    , isFresh subjIdx letIdx
    , Map.findWithDefault 0 subjIdx (csUses scan) == 1
    , isJust (moveWalk tagAfterMove (const Set.empty) lends (Set.singleton subjIdx) Nothing subjIdx letIdx False (RS body))
    ]
  order = Map.fromList [(b, i) | (i, b) <- indexed (bound (RS body))]
  candidates =
      [ (letIdx, subjIdx, field, siblings, owning)
      | (letIdx, subjIdx, shape) <- csGetters scan
      , let field = case shape of
              TakeCtor _ _ f -> Just f
              TakeElemCtor _ _ f -> Just f
              _ -> Nothing
            key = case shape of
              TakeField k -> Just k
              _ -> Nothing
            -- the lets reading another field of the same arm, or, where a
            -- member's take leaves the other fields readable, of the same
            -- tuple or record (OWN-5)
            siblings =
              [i | (i, rhs) <- defs, i /= letIdx, Just f <- [rootField subjIdx rhs], Just f /= field]
                <> [ i
                   | Just k <- [key]
                   , (i, rhs) <- defs
                   , Just (g, j) <- [getterOfVar rhs]
                   , j == subjIdx
                   , Just pl <- [placeOf rhs]
                   , not (pathsOverlap [PField g] [PField k])
                   , let isLet = Map.member subjIdx (csDefs scan) && Map.lookup subjIdx owners == Map.lookup letIdx owners
                   , fieldsAfterTake isLet (plRootType pl) k
                   , fieldsAfterTake isLet (plRootType pl) g
                   ]
            part = takenPartOf shape
            names others = refersInto [d | d@(i, _) <- defs, i /= letIdx, i `notElem` others] subjIdx
            walk others = isJust (moveWalk False byValue lends (names others) (if null others then Nothing else part) subjIdx letIdx False (RS body))
            owning = field == Nothing || isFresh subjIdx letIdx || keptIn byValue letIdx (RS body)
      , canTake shape
      , walk siblings
      -- OWN-5
      , owning || maybe False (cheap . typeFof) (Map.lookup letIdx (csDefs scan))
      ]
  parts = Set.fromList [letIdx | (letIdx, _, _, _, _) <- candidates]
  owningParts = Set.fromList [letIdx | (letIdx, _, _, _, True) <- candidates]
  -- OWN-5
  cheapParts = Set.fromList [letIdx | (letIdx, _, _, _, False) <- candidates]
  isCheap i = maybe False (cheap . typeFof) (Map.lookup i (csDefs scan))
  -- OWN-5, OWN-10, CPP-6: the field takes that release their arm, given
  -- the dropped takes and the lets read in place with their lending locals.
  releases dropped inPlace =
    Set.fromList
      [ letIdx
      | (letIdx, subjIdx, Just _, siblings, _) <- candidates
      , Set.notMember letIdx dropped
      , let taken = [i | i <- siblings, Set.member i parts, Set.notMember i dropped || isCheap i]
            at i = Map.findWithDefault (-1) i order
            into = refersInto [d | d@(i, _) <- defs, i /= letIdx, i `notElem` taken] subjIdx
            names = lentInto letIdx into
      , isJust (moveWalk False byValue lends names Nothing subjIdx letIdx False (RS body))
      , all (\i -> at i < at letIdx) taken
      ]
    where
      lentInto k s =
        let s' = s <> Set.unions [refersInto defs y | (y, from) <- Map.toList inPlace, not (Set.null (Set.intersection from s)), Map.lookup y owners == Map.lookup k owners]
         in if Set.size s' == Set.size s then s else lentInto k s'
  bound n = maybe [] (\(i, _, _) -> [i]) (rnodeLet n) <> concatMap bound (rnodeChildren n)
  -- the field of the subject's arm a projection, however nested, reads
  rootField subj rhs = case placeOf rhs of
    Just p | plRoot p == subj -> rootCtorField p
    _ -> Nothing

-- | The one field a getter of a single field of a variable reads, and the
-- variable.
getterOfVar :: NativeExpr -> Maybe ([Either Int Text], Int)
getterOfVar e = case placeOf e of
  Just (Place j _ _ ((PField k, _) :| [])) -> Just (k, j)
  _ -> Nothing

-- | The part of its subject a projection let takes (OWN-5): a constructor
-- field of an arm, or one field of a tuple or record.
data TakenPart = CtorPart Int | GetterPart [Either Int Text]
  deriving (Eq, Show)

-- | The part of its subject a take of a shape takes, where it leaves the
-- rest of the subject readable. A list element, or a field of one, is a
-- take of the whole list, as the ownership check keys it.
takenPartOf :: TakeShape -> Maybe TakenPart
takenPartOf shape = case shape of
  TakeField k -> Just (GetterPart k)
  TakeCtor _ _ f -> Just (CtorPart (fromIntegral f))
  TakeElem _ -> Nothing
  TakeElemCtor {} -> Nothing

-- | Whether local @i@ is read somewhere under a node where its value is
-- kept: an element of a value being built, a loop's start or next value, a
-- value a body or a let's right-hand side ends in, or an argument a call
-- takes by value (@byValue m@).
keptIn :: (Int -> Set.Set Int) -> Int -> RNode -> Bool
keptIn byValue i = go
  where
    go n = here n || any go (rnodeChildren n)
    here n = case n of
      RN (VariantN _ _ _ xs) -> any isI xs
      RN (ListN _ _ xs) -> any isI xs
      RN (TupleN _ xs) -> any isI xs
      RN (RecordN _ _ _ kvs) -> any (isI . snd) kvs
      RN (LoopN _ starts _) -> any (isI . snd) starts
      RLN (LoopContinue es) -> any (isI . snd) es
      RLS (LoopContinue es) -> any (isI . snd) es
      RLN (LoopBase e) -> ends e
      RN (NativeLetN _ rhs _) -> ends rhs
      RN (ReturnN e) -> ends e
      RN (AppExeN _ (RecCallP mid _) args) -> or [isI a | (j, NativeArgExpr a) <- indexed args, Set.member j (byValue mid)]
      RNM (NativeManifold m _ form@(ManifoldFull _) body) ->
        ends body || or [j == i | (pos, Arg j _) <- indexed (typeMofForm form), Set.member pos (byValue m)]
      RSM (SerialManifold _ _ _ _ body) -> endsS body
      _ -> False
    ends e = case e of
      NativeLetN _ _ b -> ends b
      IfN _ _ a b -> ends a || ends b
      ReturnN x -> ends x
      CoerceN _ _ x -> ends x
      _ -> isI e
    endsS e = case e of
      NativeLetS _ _ b -> endsS b
      SerialLetS _ _ b -> endsS b
      ReturnS x -> endsS x
      SerializeS _ x -> ends x
      _ -> False
    isI e = varIndex e == Just i

-- | A variable and every let that refers into it, directly or through
-- another such let, or copies it.
refersInto :: [(Int, NativeExpr)] -> Int -> Set.Set Int
refersInto defs = grow . Set.singleton
  where
    grow s =
      let s' = s <> Set.fromList [i | (i, rhs) <- defs, Just j <- [aliasRootOf rhs], Set.member j s]
       in if Set.size s' == Set.size s then s else grow s'

-- | Every native local named or called under an expression, the context
-- arguments of the manifolds under it included.
namesIn :: NativeExpr -> Set.Set Int
namesIn = namedIn . RN

-- | One more than every variable index under a node.
freshIndexAfter :: RNode -> Int
freshIndexAfter n0 = 1 + maximum (0 : concatMap here (nodes n0))
  where
    nodes n = n : concatMap nodes (rnodeChildren n)
    here n = maybe [] (\(i, _, _) -> [i]) (rnodeLet n) <> case n of
      RN (LetVarON _ i _ _) -> [i]
      RN (BndVarON _ i _ _) -> [i]
      RN (SerialLetN i _ _) -> [i]
      RN (LoopNS _ _ starts _) -> map fst starts
      RS (SerialLetS i _ _) -> [i]
      RS (LetVarS _ i) -> [i]
      RS (BndVarS _ i) -> [i]
      RS (LoopS _ ids _) -> ids
      RLS (LoopSLet i _ _) -> [i]
      RLN (LoopSLet i _ _) -> [i]
      RNM (NativeManifoldM _ _ _ f _) -> formIds f
      RSM (SerialManifold _ _ f _ _) -> formIds f
      _ -> []
    formIds f = [i | Arg i _ <- manifoldContext f] <> [i | Arg i _ <- manifoldBound f]

-- | Whether a node names native variable @i@: a reference, or a manifold that
-- captures it.
rnodeNames :: Int -> RNode -> Bool
rnodeNames i n = here n || any (rnodeNames i) (rnodeChildren n)
  where
    here (RN (LetVarN _ j _)) = i == j
    here (RN (BndVarN _ j _)) = i == j
    here (RUse j) = i == j
    here (RN (AppExeN _ exe _)) = calls exe
    here (RN (ExeN _ exe)) = calls exe
    here (RSM (SerialManifold _ _ form _ _)) = any (\(Arg j _) -> j == i) (manifoldContext form)
    here (RNM (NativeManifold _ _ form _)) = any (\(Arg j _) -> j == i) (manifoldContext form)
    here _ = False
    calls (LocalCallP j) = j == i
    calls (PapplyP j) = j == i
    calls _ = False

-- | Whether a let binding native variable @i@ lies under a node.
rnodeBinds :: Int -> RNode -> Bool
rnodeBinds i n = maybe False (\(j, _, _) -> i == j) (rnodeLet n) || any (rnodeBinds i) (rnodeChildren n)

-- | Walk a node in evaluation order, knowing whether subject @subj@ has been
-- moved by projection let @k@: the state after it, or Nothing when the
-- subject is named after the move, or moved from inside a closure that did
-- not bind it. A nested manifold called on the spot whose result cannot
-- hold what it reads (owned data, not lent: @lends m@ or its modes say
-- whether manifold @m@ may lend its result; OWN-8) reads its context
-- arguments where it is called (OWN-3); any other names what it captures.
-- With @tagAfterMove@, a tag test may read the subject after the move; with
-- @field@ (the part let @k@ takes), so may a projection of another of its
-- arm's fields, or a getter of another field.
moveWalk :: Bool -> (Int -> Set.Set Int) -> (Int -> Bool) -> Set.Set Int -> Maybe TakenPart -> Int -> Int -> Bool -> RNode -> Maybe Bool
moveWalk tagAfterMove byValue lends names field subj k moved n = case n of
  RN e
    | Just (CtorPart f) <- field
    , Just (Place j _ _ ((PCtor _ i, _) :| [])) <- placeOf e
    , fromIntegral i /= f
    , j == subj ->
        Just moved
  RN e
    | Just (GetterPart g) <- field, Just (g', j) <- getterOfVar e, not (pathsOverlap [PField g'] [PField g]), j == subj -> Just moved
  RN (IntrinsicN _ IntrTagTest _ (LetVarN _ j _ : rest))
    | tagAfterMove && j == subj -> foldM walk moved (map RN rest)
  RN (LetVarN _ j _) | Set.member j names -> if moved then Nothing else Just moved
  RN (BndVarN _ j _) | Set.member j names -> if moved then Nothing else Just moved
  RUse j | Set.member j names -> if moved then Nothing else Just moved
  RN (AppExeN _ exe _) | calls exe -> foldM walk moved (rnodeChildren n) >>= \m -> if m then Nothing else Just m
  RN (ExeN _ exe) | calls exe -> if moved then Nothing else Just moved
  RN (IfN _ c t f) -> branch (RN c) (RN t) (RN f)
  RLS (LoopIf c t f) -> branch (RN c) (RLS t) (RLS f)
  RLN (LoopIf c t f) -> branch (RN c) (RLN t) (RLN f)
  -- the body of a @try runs where it stands; every held value is read in one
  RN (DoBlockN _ _) -> closure
  RNM nm@(NativeManifoldM m _ md (ManifoldFull ctx) _)
    | not (rnodeBinds k n)
    , not (lends m)
    , ownedResult md
    , not (holdsCode (typeFof nm)) ->
        foldM walk moved [RUse i | Arg i _ <- ctx]
  RNM _ -> closure
  RSM _ -> closure
  _ -> case rnodeLet n of
    Just (i, rhs, body)
      | i == k -> walk moved rhs >> walk True body
      | i == subj -> walk moved rhs >> walk False body
      | otherwise -> walk moved rhs >>= \m -> walk m body
    Nothing -> foldM walk moved (rnodeChildren n)
  where
    walk = moveWalk tagAfterMove byValue lends names field subj k
    calls exe = case exe of
      LocalCallP j -> Set.member j names
      PapplyP j -> Set.member j names
      _ -> False
    ownedResult md = case md of
      Modes _ _ ResultOwned _ -> True
      Modes _ _ (ResultLent _) _ -> False
      ModesUnset -> True
    branch c t f = do
      m <- walk moved c
      mt <- walk m t
      mf <- walk m f
      return (mt || mf)
    closure
      | rnodeBinds k n = if introduces byValue subj n then foldM walk moved (rnodeChildren n) else Nothing
      | any (`rnodeNames` n) (Set.toList names) = Nothing
      | otherwise = Just moved

-- | Whether a value of a type may hold a function or a suspension, either
-- of which may capture what built it. An unknown type, or a reference to a
-- type that does not enclose it, may.
holdsCode :: TypeF -> Bool
holdsCode = go Set.empty
  where
    go seen t = case t of
      FunF _ _ -> True
      UnkF _ -> True
      VarF _ -> False
      AppF h as -> go seen h || any (go seen) (tyArgs as)
      NamF _ v ps fs -> let seen' = Set.insert v seen in any (go seen') (tyArgs ps <> map snd fs)
      RecF v as -> Set.notMember v seen || any (go seen) (tyArgs as)
      EnumF _ as _ -> any (go seen) (tyArgs as)
      VariantF v as arms -> let seen' = Set.insert v seen in any (go seen') (tyArgs as <> concatMap snd arms)
      OptionalF x -> go seen x

-- | Whether a node gives native variable @i@ a value of its own each time it
-- runs: a let under it, a loop's carried slot, or a parameter a native
-- manifold takes by value (@byValue m@, its positions; OWN-7).
introduces :: (Int -> Set.Set Int) -> Int -> RNode -> Bool
introduces byValue i n = rnodeBinds i n || here n || any (introduces byValue i) (rnodeChildren n)
  where
    here m = case m of
      RN (LoopN _ starts _) -> i `elem` map fst starts
      RS (LoopS _ carried _) -> i `elem` carried
      RNM (NativeManifold mid _ form _) -> or [j == i | (pos, Arg j _) <- indexed (typeMofForm form), Set.member pos (byValue mid)]
      _ -> False

-- | Mark the last reads of the values a native loop owns, carried or bound
-- in the iteration (OWN-2, OWN-3, OWN-4).
markLastReads :: (MFunctor a) => a -> a
markLastReads = markLastReadsWith Map.empty

-- | 'markLastReads' where a local may refer into another value: @aliases@
-- maps such a local to the value it refers into (OWN-2).
markLastReadsWith :: (MFunctor a) => Map.Map Int Int -> a -> a
markLastReadsWith aliases = markLastReadsSeeded (fmap pure aliases) (const [])

-- | 'markLastReadsWith' where native manifold @m@ also owns the parameters
-- @params m@ (OWN-7).
markLastReadsSeeded :: (MFunctor a) => Map.Map Int [Int] -> (Int -> [Int]) -> a -> a
markLastReadsSeeded aliases params =
  mmap (defaultValue {mapSerialExpr = onS, mapNativeExpr = onN, mapSerialManifold = onSM, mapNativeManifold = onNM})
  where
    mk = markers aliases params
    onS (LoopS t ids b) = LoopS t ids (mkLoopS mk ids b)
    onS e = e
    onN (LoopNS t sl starts b) = LoopNS t sl starts (mkLoopN mk (map fst starts) b)
    onN (DoBlockN t b) = DoBlockN t (mkBlock mk b)
    onN e = e
    onSM (SerialManifold m l f h e) = SerialManifold m l f h (mkSerial mk e)
    onNM (NativeManifoldM m l md f e) = NativeManifoldM m l md f (mkNative mk m e)

-- | How one body is marked, for 'markLastReadsSeeded'.
data Markers = Markers
  { mkNative :: Int -> NativeExpr -> NativeExpr
  , mkSerial :: SerialExpr -> SerialExpr
  , mkLoopN :: [Int] -> LoopBody NativeExpr SerialExpr NativeExpr -> LoopBody NativeExpr SerialExpr NativeExpr
  , mkLoopS :: [Int] -> LoopBody NativeExpr SerialExpr SerialExpr -> LoopBody NativeExpr SerialExpr SerialExpr
  , mkBlock :: NativeExpr -> NativeExpr
  -- ^ a @do@ block's body (OWN-3)
  }

markers :: Map.Map Int [Int] -> (Int -> [Int]) -> Markers
markers aliases params =
  Markers
    { mkNative = \m e ->
        let en = env (RN e)
         in fst (markSpineN en (filter (`Set.notMember` meHeld en) (params m)) [] e)
    , mkSerial = \e -> fst (markSpineS (env (RS e)) [] e)
    , mkLoopN = \ids b -> markLoopBody (env (RLN b)) RN ids b
    , mkLoopS = \ids b -> markLoopBody (env (RLS b)) RS ids b
    , mkBlock = \e -> fst (markSpineN (env (RN e)) [] [] e)
    }
  where
    names = namesOf aliases
    env = markEnv names aliases

-- | What marking a body needs: the locals whose reads are reads of a value,
-- and the values a @do@ block bound by a let reads, which none of their
-- reads may move (OWN-3).
data MarkEnv = MarkEnv
  { meNames :: Int -> [Int]
  , meHeld :: Set.Set Int
  }

markEnv :: (Int -> [Int]) -> Map.Map Int [Int] -> RNode -> MarkEnv
markEnv names aliases n = MarkEnv names (Set.fromList [t | j <- Set.toList (heldReads n), t <- j : aliasChain aliases j])

-- | What the @do@ blocks under a let's value read, by @names@: a block the
-- value may hold through any expression around it, such as a call that
-- may keep what it is given (OWN-3). A block in a manifold of its own is
-- left out.
heldBlocks :: (RNode -> Set.Set Int) -> NativeExpr -> Set.Set Int
heldBlocks names = go . RN
  where
    go n = case n of
      RN (DoBlockN _ x) -> names (RN x)
      -- OWN-3
      RN (EvalN {}) -> Set.empty
      RN (IntrinsicN _ IntrTry _ _) -> Set.empty
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      _ -> foldMap go (rnodeChildren n)

-- | The variables read in the @do@ blocks a let binds under a node
-- ('heldBlocks').
heldReads :: RNode -> Set.Set Int
heldReads n = here n <> Set.unions (map heldReads (rnodeChildren n))
  where
    here m = case m of
      RN (NativeLetN _ rhs _) -> blocks rhs
      RS (NativeLetS _ rhs _) -> blocks rhs
      RLN (LoopNLet _ rhs _) -> blocks rhs
      RLS (LoopNLet _ rhs _) -> blocks rhs
      _ -> Set.empty
    blocks = heldBlocks namedIn

-- | Every native variable named under a node, the context arguments of the
-- manifolds under it included.
namedIn :: RNode -> Set.Set Int
namedIn n = here n <> Set.unions (map namedIn (rnodeChildren n))
  where
    here m = case m of
      RN (LetVarN _ j _) -> Set.singleton j
      RN (BndVarN _ j _) -> Set.singleton j
      RUse j -> Set.singleton j
      RN (AppExeN _ (LocalCallP j) _) -> Set.singleton j
      RN (AppExeN _ (PapplyP j) _) -> Set.singleton j
      RN (ExeN _ (LocalCallP j)) -> Set.singleton j
      RN (ExeN _ (PapplyP j)) -> Set.singleton j
      RNM (NativeManifold _ _ f _) -> Set.fromList [i | Arg i _ <- manifoldContext f]
      RSM (SerialManifold _ _ f _ _) -> Set.fromList [i | Arg i _ <- manifoldContext f]
      _ -> Set.empty

-- | 'markLastReads' over one serial body, with no aliases.
markLastReadsInBody :: SerialExpr -> SerialExpr
markLastReadsInBody e = fst (markSpineS (markEnv (namesOf Map.empty) Map.empty (RS e)) [] e)

-- | 'markLastReads' over one native body, with no aliases.
markLastReadsInNative :: NativeExpr -> NativeExpr
markLastReadsInNative e = fst (markSpineN (markEnv (namesOf Map.empty) Map.empty (RN e)) [] [] e)

-- | What marking a body found besides its marks: the reads of owned values
-- it makes.
type Found = Map.Map Int Int

-- | A let binding @i@ to a right-hand side, over a body the continuation
-- marks: @i@ is owned in the body unless a @do@ block holds it. The
-- right-hand side is marked last, given the reads of the body.
markLet :: MarkEnv -> [Int] -> Int -> (Map.Map Int Int -> (x, Found)) -> ([Int] -> (b, Found)) -> ((x, b), Found)
markLet env owned i rhs body =
  let owned' = if Set.member i (meHeld env) then owned else i : owned
      (body', after) = body owned'
      rest = Map.delete i after
      (rhs', here) = rhs rest
   in ((rhs', body'), Map.unionWith (+) here rest)

-- | Mark the last reads of the native lets of a body along its spine of
-- lets and conditionals, every right-hand side a spine of its own: a step is
-- a conditional's test or the value a spine ends in (OWN-2). @owned@ holds
-- the lets in scope and @later@ the reads that follow the body; the result
-- pairs the marked body with what it found.
markSpineN :: MarkEnv -> [Int] -> [Map.Map Int Int] -> NativeExpr -> (NativeExpr, Found)
markSpineN env owned later e = case e of
  NativeLetBN i bd rhs body ->
    let ((rhs', body'), r) = markLet env owned i (\rest -> markSpineN env owned (rest : later) rhs) (\o -> markSpineN env o later body)
     in (NativeLetBN i bd rhs' body', r)
  SerialLetN i rhs body ->
    let (body', after) = markSpineN env owned later body
        here = stepReads env owned (RS rhs)
     in (SerialLetN i (markStep here (after : later) rhs) body', Map.unionWith (+) here after)
  IfNC t cm c a b ->
    let (a', ma) = markSpineN env owned later a
        (b', mb) = markSpineN env owned later b
        arms = Map.unionWith max ma mb
        (c', here) = markSpineN env owned (arms : later) c
     in (IfNC t cm c' a' b', Map.unionWith (+) here arms)
  DebugWrapN t m args x ->
    let argReads = argReadsOf env owned args
        (x', bodyReads) = markSpineN env (filter (`Map.notMember` argReads) owned) later x
     in (DebugWrapN t m args x', Map.unionWith (+) bodyReads argReads)
  _ ->
    let here = stepReads env owned (RN e)
     in (markStep here later e, here)

markSpineS :: MarkEnv -> [Int] -> SerialExpr -> (SerialExpr, Found)
markSpineS env owned e = case e of
  NativeLetBS i bd rhs body ->
    let ((rhs', body'), r) = markLet env owned i (\rest -> markSpineN env owned [rest] rhs) (\o -> markSpineS env o body)
     in (NativeLetBS i bd rhs' body', r)
  SerialLetS i rhs body ->
    let (body', after) = markSpineS env owned body
        here = stepReads env owned (RS rhs)
     in (SerialLetS i (markStep here [after] rhs) body', Map.unionWith (+) here after)
  ReturnS x -> let (x', r) = markSpineS env owned x in (ReturnS x', r)
  SerializeS ast x -> let (x', r) = markSpineN env owned [] x in (SerializeS ast x', r)
  DebugWrapS t m args x ->
    let argReads = argReadsOf env owned args
        (x', bodyReads) = markSpineS env (filter (`Map.notMember` argReads) owned) x
     in (DebugWrapS t m args x', Map.unionWith (+) bodyReads argReads)
  CacheBodyS t ast lbl m args x ->
    let (x', bodyReads) = markSpineS env owned x
     in (CacheBodyS t ast lbl m args x', Map.unionWith (+) bodyReads (argReadsOf env owned args))
  _ ->
    let here = stepReads env owned (RS e)
     in (markStep here [] e, here)

-- | The owned values the arguments of a cache or debug wrap read.
argReadsOf :: MarkEnv -> [Int] -> [(Arg a, b)] -> Map.Map Int Int
argReadsOf env owned args = Map.fromList [(v, 1) | v <- owned, any (`elem` argIds) (meNames env v)]
  where
    argIds = [i | (Arg i _, _) <- args]

-- | Reads of owned values in one step, a read through an alias counting for
-- every value its chain passes through.
stepReads :: MarkEnv -> [Int] -> RNode -> Map.Map Int Int
stepReads env owned n = Map.fromList [(v, k) | v <- owned, let k = sum [Map.findWithDefault 0 j counts | j <- meNames env v], k > 0]
  where
    counts = readCounts n

-- | Mark, in a step, the reads of the values it reads once and nothing reads
-- after it, the building of a manifold that reads one included (OWN-3).
markStep :: (LastReadIn a) => Map.Map Int Int -> [Map.Map Int Int] -> a -> a
markStep here later x = foldr lastReadIn x (lastReadsOf here later)

-- | The values a step reads once and nothing reads after it.
lastReadsOf :: Map.Map Int Int -> [Map.Map Int Int] -> [Int]
lastReadsOf here later = [v | (v, 1) <- Map.toList here, all (Map.notMember v) later]

-- | The locals whose reads are reads of a value: the value and every local
-- whose chain of aliases passes through it. Built once per alias map.
namesOf :: Map.Map Int [Int] -> Int -> [Int]
namesOf aliases = \v -> v : Map.findWithDefault [] v referrers
  where
    referrers = Map.fromListWith (<>) [(t, [a]) | a <- Map.keys aliases, t <- aliasChain aliases a]

-- | The values a local may refer into, each once, nearest first along each
-- chain, stopping at a cycle.
aliasChain :: Map.Map Int [Int] -> Int -> [Int]
aliasChain aliases a = follow (Set.singleton a) (next a)
  where
    next k = Map.findWithDefault [] k aliases
    follow _ [] = []
    follow seen (t : ts)
      | Set.member t seen = follow seen ts
      | otherwise = t : follow (Set.insert t seen) (next t <> ts)

markLoopBody ::
  (LastReadIn b) =>
  MarkEnv ->
  (b -> RNode) ->
  [Int] ->
  LoopBody NativeExpr SerialExpr b ->
  LoopBody NativeExpr SerialExpr b
markLoopBody env baseNode carried b0 = fst (go (filter (`Set.notMember` meHeld env) carried) b0)
  where
    go owned (LoopBase x) =
      let here = stepReads env owned (baseNode x)
       in (LoopBase (markStep here [] x), here)
    go owned (LoopContinue xs) =
      let total = Map.unionsWith (+) (map (stepReads env owned . RN . snd) xs)
       in (LoopContinue [(i, markStep total [] x) | (i, x) <- xs], total)
    go owned (LoopNLetB i bd x b) =
      let ((x', b'), r) = markLet env owned i (\rest -> markSpineN env owned [rest] x) (\o -> go o b)
       in (LoopNLetB i bd x' b', r)
    go owned (LoopSLet i x b) =
      let (b', after) = go owned b
          here = stepReads env owned (RS x)
       in (LoopSLet i (markStep here [after] x) b', Map.unionWith (+) here after)
    -- A guard moves nothing it is given (OWN-4), only the lets it binds.
    go owned (LoopIf g t e) =
      let (t', mt) = go owned t
          (e', me) = go owned e
          (g', _) = markSpineN env [] [] g
       in (LoopIf g' t' e', Map.unionWith (+) (stepReads env owned (RN g)) (Map.unionWith max mt me))

-- | How many times each native variable is read under a node, where a read
-- that may run more than once counts as two.
readCounts :: RNode -> Map.Map Int Int
readCounts n = case n of
  RN (LetVarN _ j _) -> Map.singleton j 1
  RN (BndVarN _ j _) -> Map.singleton j 1
  RUse j -> Map.singleton j 1
  -- calling or naming a local function reads it (OWN-2)
  RN (AppExeN _ (LocalCallP j) _) -> Map.unionsWith (+) (Map.singleton j 1 : map readCounts (rnodeChildren n))
  RN (AppExeN _ (PapplyP j) _) -> Map.unionsWith (+) (Map.singleton j 1 : map readCounts (rnodeChildren n))
  RN (ExeN _ (LocalCallP j)) -> Map.singleton j 1
  RN (ExeN _ (PapplyP j)) -> Map.singleton j 1
  RN (IfN _ c a b) -> Map.unionWith (+) (readCounts (RN c)) (Map.unionWith max (readCounts (RN a)) (readCounts (RN b)))
  RN (DoBlockN _ _) -> repeated n
  RN (LoopN _ starts body) -> Map.unionsWith (+) (repeated (RLN body) : [readCounts (RN x) | (_, x) <- starts])
  RS (LoopS {}) -> repeated n
  RNM (NativeManifold _ _ f body) -> Map.unionWith (+) (Map.fromListWith (+) [(i, 1) | Arg i _ <- manifoldContext f]) (Map.fromSet (const 2) (outside f body))
  RSM _ -> repeated n
  _ -> Map.unionsWith (+) (map readCounts (rnodeChildren n))
  where
    repeated m = Map.fromSet (const 2) (namedIn m)
    -- a native manifold reads each context argument once, when it is built
    -- (OWN-3); a local its body names that is neither one of those nor its
    -- own counts as read any number of times
    outside f body = namedIn (RN body) `Set.difference` (Set.fromList [i | Arg i _ <- typeMofForm f] <> boundIn (RN body))
    boundIn m = Set.fromList (maybe [] (\(i, _, _) -> [i]) (rnodeLet m) <> slots m) <> Set.unions (map boundIn (rnodeChildren m))
    slots (RN (LoopN _ starts _)) = map fst starts
    slots (RS (LoopS _ ids _)) = ids
    slots (RNM (NativeManifold _ _ g _)) = [i | Arg i _ <- typeMofForm g]
    slots (RSM (SerialManifold _ _ g _ _)) = [i | Arg i _ <- typeMofForm g]
    slots _ = []

-- | Mark the reads of native variable @v@ under a node as its last, leaving
-- closures, manifolds and nested loops alone.
class LastReadIn a where
  lastReadIn :: Int -> a -> a

instance LastReadIn NativeExpr where
  lastReadIn v = mgatedMap lastReadGate (lastReadMap v)

instance LastReadIn SerialExpr where
  lastReadIn v = mgatedMap lastReadGate (lastReadMap v)

lastReadGate :: GateMap
lastReadGate =
  defaultValue
    { gateSerialManifold = const False
    , gateNativeManifold = const False
    , gateSerialExpr = \e -> case e of
        LoopS {} -> False
        _ -> True
    , gateNativeExpr = \e -> case e of
        DoBlockN {} -> False
        _ -> True
    }

lastReadMap :: Int -> ManifoldMap
lastReadMap v = defaultValue {mapNativeExpr = mark, mapNativeManifold = build}
  where
    mark (LetVarON t j _ o) | j == v = LetVarON t j LastRead o
    mark (BndVarON t j _ o) | j == v = BndVarON t j LastRead o
    mark e = e
    -- building a manifold reads its context arguments (OWN-3)
    build nm@(NativeManifoldM m l (Modes tag ps r _) form e) =
      NativeManifoldM m l (Modes tag ps r [if j == v then (LastRead, o) else (k, o) | (Arg j _, (k, o)) <- zipModes nm]) form e
    build nm = nm

-- | The context arguments of a native manifold in the order of 'typeMofRs',
-- each with its mark and transfer; none for a manifold with no modes.
zipModes :: (HasCallStack) => NativeManifold -> [(Arg TypeM, (VarRead, Transfer))]
zipModes (NativeManifoldM m _ md form _) = case md of
  ModesUnset -> []
  Modes _ _ _ cs
    | length cs == length args -> zipSame args cs
    | otherwise -> error (T.unpack (render (compilerBugMsg callStack ("manifold m" <> pretty m <+> "has" <+> pretty (length cs) <+> "context entries for" <+> pretty (length args) <+> "context arguments"))))
  where
    args = typeMofRs (manifoldContext form)

-- | Whether a projection's subject is taken (OWN-5): a local whose read
-- moves it, or a constructor field or list element taken out of one, a
-- temporary nothing else reads.
takenSubject :: NativeExpr -> Bool
takenSubject e
  | (b, steps) <- projectionSteps e
  , all ctorOrElem steps
  , Just (_, TMove, _) <- argBaseRead b =
      True
  | otherwise = False
  where
    ctorOrElem st = case stepKind st of
      StepGet {} -> False
      _ -> True

-- | How a constructor field or list element is read, decided at its root
-- read: taken where its subject is taken (OWN-5); lent where the part may
-- be lent and lies in a local or in a lent part (OWN-6); else copied.
projectionRead :: (NativeExpr -> Bool) -> NativeExpr -> FieldRead
projectionRead lendable e = case e of
  IntrinsicN _ IntrCtorField _ (subj : _) -> pick subj True
  IntrinsicN _ IntrListElem _ (subj : _) ->
    pick subj (isJust (varIndex subj) || projectionRead lendable subj == FieldBorrow)
  _ -> FieldCopy
  where
    pick subj inPlace
      | takenSubject subj = FieldTake
      | inPlace, lendable e, borrowableRoot subj = FieldBorrow
      | otherwise = FieldCopy

-- | Whether a node reads local @i@, calls it, or hands it to a manifold it
-- builds, a pool call's context and a wrap's arguments included.
usesIndex :: Int -> RNode -> Bool
usesIndex i n = here n || any (usesIndex i) (rnodeChildren n)
  where
    here (RUse j) = j == i
    here (RN (LetVarN _ j _)) = j == i
    here (RN (BndVarN _ j _)) = j == i
    here (RS (LetVarS _ j)) = j == i
    here (RS (BndVarS _ j)) = j == i
    here (RN (AppExeN _ exe _)) = calls exe
    here (RN (ExeN _ exe)) = calls exe
    here (RNM (NativeManifold _ _ form _)) = any ((== i) . ann) (manifoldContext form)
    here (RSM (SerialManifold _ _ form _ _)) = any ((== i) . ann) (manifoldContext form)
    here _ = False
    calls (LocalCallP j) = j == i
    calls (PapplyP j) = j == i
    calls _ = False

-- | A closure a let binds that nothing reads: its manifolds are still
-- defined, but the value is never built.
dropClosureLet :: PoolDocs -> PoolDocs -> PoolDocs
dropClosureLet closure body = body {poolCompleteManifolds = poolCompleteManifolds closure <> poolCompleteManifolds body}

-- | Whether an expression is a read of a native variable marked as its last.
isLastRead :: NativeExpr -> Bool
isLastRead (LetVarN _ _ LastRead) = True
isLastRead (BndVarN _ _ LastRead) = True
isLastRead _ = False

-- | The locals under a manifold that hold a borrow rather than a value
-- (OWN-6), given the manifold's borrowed parameters and which types may be
-- borrowed. A loop's carried local qualifies when it starts from a borrow
-- and every continue replaces it with part of one; a let, in a loop or not,
-- qualifies when it names part of one. A part is the value itself, a
-- constructor field or a record field. Nested manifolds are left to their
-- own scope, and an index bound more than once under the manifold never
-- qualifies.
loopBorrowLocals :: (NativeExpr -> Bool) -> Set.Set Int -> RNode -> Set.Set Int
loopBorrowLocals mayBorrow = loopBorrowLocalsExcept mayBorrow Set.empty

-- | 'loopBorrowLocals' where no let in @skip@ qualifies.
loopBorrowLocalsExcept :: (NativeExpr -> Bool) -> Set.Set Int -> Set.Set Int -> RNode -> Set.Set Int
loopBorrowLocalsExcept mayBorrow skip g root = go g root
  where
    go env n = case n of
      RN (LoopN _ starts body) ->
        let b = loopBorrows mayBorrow env (reused <> skip) starts body
         in b <> mconcat (map (go (env <> b)) (filter (not . isManifold) (rnodeChildren n)))
      _
        | Just (i, RN rhs, body) <- rnodeLet n
        , not (isNativeLoopLet n)
        , not (Set.member i reused || Set.member i skip)
        , isJust (borrowPartOf mayBorrow (`Set.member` env) rhs) ->
            Set.insert i (go env (RN rhs) <> go (Set.insert i env) body)
      _ -> mconcat (map (go env) (filter (not . isManifold) (rnodeChildren n)))
    -- a native loop's lets are found by 'loopBorrows'
    isNativeLoopLet (RLN _) = True
    isNativeLoopLet _ = False
    reused = Map.keysSet (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(i, 1) | i <- bindings root]))
    bindings n = loopIds n <> maybe [] (\(i, _, _) -> [i]) (rnodeLet n) <> concatMap bindings (rnodeChildren n)
    loopIds (RN (LoopN _ starts _)) = map fst starts
    loopIds (RS (LoopS _ ids _)) = ids
    loopIds _ = []
    isManifold (RNM _) = True
    isManifold (RSM _) = True
    isManifold _ = False

-- | The lets under a manifold bound to a part of a value the manifold owns
-- (not in @g@) that the let's scope reads again, each with that value: a
-- reference into it, so the part is not copied, and a read of it (OWN-2,
-- OWN-6). A part the value's last read could take (OWN-5) is left alone,
-- unless it is a list element of a value another of these lets refers into
-- and still reads after it, and @lendElems@ says a lent list gives up no
-- element.
ownedPartLets :: (NativeExpr -> Bool) -> Bool -> Set.Set Int -> RNode -> Map.Map Int Int
ownedPartLets mayBorrow lendElems g root = base <> siblings
  where
    -- a later read of the value, or of a let that refers into it
    base0 = go (\later _ r -> any (usesIndex r) later) [] root
    base = go (\later _ r -> any (\i -> any (usesIndex i) later) (r : [i | (i, j) <- Map.toList base0, j == r])) [] root
    lentRoots = Set.fromList (Map.elems base)
    siblings
      | lendElems = go (\later part r -> isElem part && Set.member r lentRoots && any (\i -> any (usesIndex i) later) (lentFrom r)) [] root
      | otherwise = Map.empty
    lentFrom r = [i | i <- Map.keys base, r `elem` baseChain i]
    baseChain i = follow (Set.singleton i) (Map.lookup i base)
      where
        follow seen (Just j) | Set.notMember j seen = j : follow (Set.insert j seen) (Map.lookup j base)
        follow _ _ = []
    go lends later n = case rnodeLet n of
      Just (i, rhs, body) -> here lends i rhs (body : later) <> go lends (body : later) rhs <> go lends later body
      Nothing -> mconcat (map (go lends later) (filter (not . isManifold) (rnodeChildren n)))
    here lends i (RN rhs) later
      | not (Set.member i reused)
      , not (isFunction (typeFof rhs))
      , Just part <- borrowPartOf mayBorrow (const True) rhs
      , Just r <- partRoot part
      , not (Set.member r g)
      , lends later part r =
          Map.singleton i r
    here _ _ _ _ = Map.empty
    partRoot p = case p of
      BorrowCtorField _ q _ _ -> rootOf q
      BorrowElem q _ -> rootOf q
      BorrowField _ j _ -> Just j
      BorrowLet j q (BorrowVar k) | j == k -> partRoot q
      _ -> Nothing
    rootOf (BorrowVar j) = Just j
    rootOf q = partRoot q
    isElem BorrowElem {} = True
    isElem _ = False
    reused = Map.keysSet (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(i, 1) | i <- bindings root]))
    bindings n = loopIds n <> maybe [] (\(i, _, _) -> [i]) (rnodeLet n) <> concatMap bindings (rnodeChildren n)
    loopIds (RN (LoopN _ starts _)) = map fst starts
    loopIds (RS (LoopS _ ids _)) = ids
    loopIds _ = []
    isManifold (RNM _) = True
    isManifold (RSM _) = True
    isManifold _ = False
    -- a function value is never lent
    isFunction FunF {} = True
    isFunction _ = False

-- | A segment with the reads of the parameters manifold @m@ takes by value
-- (@seeds m@) written as reads of a parameter: such a parameter shares its
-- index with what its caller passes, which may be one of the caller's lets.
paramReads :: (Int -> [Int]) -> SerialManifold -> SerialManifold
paramReads seeds = mmap (defaultValue {mapNativeManifold = onNM})
  where
    onNM nm@(NativeManifoldM m l md f e) = case seeds m of
      [] -> nm
      ps -> NativeManifoldM m l md f (asParams (Set.fromList ps) e)
    asParams ps = mgatedMap gate (defaultValue {mapNativeExpr = rd})
      where
        rd (LetVarON t i r o) | Set.member i ps = BndVarON t i r o
        rd x = x
    gate = defaultValue {gateNativeManifold = const False, gateSerialManifold = const False}

-- | The carried locals of every loop under a node.
loopSlots :: RNode -> Set.Set Int
loopSlots n = here n <> Set.unions (map loopSlots (rnodeChildren n))
  where
    here (RN (LoopN _ starts _)) = Set.fromList (map fst starts)
    here (RS (LoopS _ ids _)) = Set.fromList ids
    here _ = Set.empty

-- | The candidate parameters OWN-7 passes by value. The sinks are found
-- only on the part of the body every evaluation runs.
consumedParams :: (Int -> Set.Set Int) -> (NativeExpr -> Bool) -> Set.Set Int -> NativeManifold -> Set.Set Int
consumedParams byValue mayBorrow cands nm@(NativeManifold _ _ _ body) =
  Set.filter (\p -> Set.member p kept && Map.lookup p counts == Just 1) cands
  where
    counts = readCounts (RN body)
    kept = sinks (RN body)
    borrows = loopBorrowLocals mayBorrow cands (RNM nm)
    sinks n = case n of
      RN (IfN _ c _ _) -> sinks (RN c)
      RN (LoopN _ starts _) -> here n <> mconcat [sinks (RN x) | (_, x) <- starts]
      RN (DoBlockN _ _) -> Set.empty
      RNM (NativeManifold m _ form@(ManifoldFull _) _) -> Set.fromList [p | (j, Arg p _) <- indexed (typeMofForm form), Set.member j (byValue m)]
      _ -> here n <> mconcat (map sinks (filter (not . isValueManifold) (rnodeChildren n)))
    here (RN e) = case e of
      LoopN _ starts _ -> Set.fromList [p | (s, BndVarN _ p _) <- starts, not (Set.member s borrows)]
      VariantN _ _ _ xs -> vars xs
      ListN _ _ xs -> vars xs
      TupleN _ xs -> vars xs
      RecordN _ _ _ kvs -> vars (map snd kvs)
      AppExeN _ (RecCallP mid _) args -> Set.fromList [p | (j, NativeArgExpr a) <- indexed args, Just p <- [readOf a], Set.member j (byValue mid)]
      _ -> Set.empty
    here _ = Set.empty
    vars xs = Set.fromList [p | x <- xs, Just p <- [readOf x]]
    -- a nested manifold reads a parameter under its caller's index
    readOf (BndVarN _ p _) = Just p
    readOf (LetVarN _ p _) = Just p
    readOf _ = Nothing
    -- a fully applied manifold is a call, whose arguments may keep (OWN-7)
    isValueManifold (RNM (NativeManifold _ _ ManifoldFull {} _)) = False
    isValueManifold (RNM _) = True
    isValueManifold (RSM _) = True
    isValueManifold _ = False

-- | Every native manifold under a node, nested ones included.
nativeManifoldsUnder :: RNode -> [NativeManifold]
nativeManifoldsUnder n = here <> concatMap nativeManifoldsUnder (rnodeChildren n)
  where
    here = case n of
      RNM nm -> [nm]
      _ -> []

loopBorrows :: (NativeExpr -> Bool) -> Set.Set Int -> Set.Set Int -> [(Int, NativeExpr)] -> LoopBody NativeExpr SerialExpr NativeExpr -> Set.Set Int
loopBorrows mayBorrow g reused starts body = settle (Set.fromList [i | (i, s) <- starts, borrowVar g s, not (Set.member i reused)])
  where
    settle b =
      let (lets, bad) = scan (Set.union g b) body
          b' = Set.difference b bad
       in if b' == b then Set.union b lets else settle b'
    scan env (LoopNLet i rhs k)
      | borrowPart env rhs && not (Set.member i reused) = let (l, bad) = scan (Set.insert i env) k in (Set.insert i l, bad)
      | otherwise = scan (if Set.member i g then env else Set.delete i env) k
    scan env (LoopSLet _ _ k) = scan env k
    scan env (LoopIf _ t e) = scan env t <> scan env e
    scan _ (LoopBase _) = (Set.empty, Set.empty)
    scan env (LoopContinue xs) = (Set.empty, Set.fromList [i | (i, x) <- xs, not (borrowPart env x)])

    borrowPart env e = isJust (borrowPartOf mayBorrow (`Set.member` env) e)

    borrowVar env x = maybe False (`Set.member` env) (varIndex x)

-- | The index a variable read reads.
varIndex :: NativeExpr -> Maybe Int
varIndex (LetVarN _ j _) = Just j
varIndex (BndVarN _ j _) = Just j
varIndex _ = Nothing

-- | An expression whose value is a part of a borrow (OWN-6), in the shape a
-- member renders it as a reference.
data BorrowPart
  = BorrowVar Int
  | BorrowCtorField TypeF BorrowPart Text Integer
  -- ^ the subject's type, the subject, the arm and the field
  | BorrowField TypeF Int [Either Int Text]
  -- ^ a getter of one path, with its receiver's type
  | BorrowElem BorrowPart Integer
  -- ^ a list subject and the element's index
  | BorrowIf BorrowTest BorrowPart BorrowPart
  -- ^ a test, then the two arms
  | BorrowLet Int BorrowPart BorrowPart
  | BorrowFail TypeF Text
  -- ^ the type that fails to be made, and the message

-- | A test a match makes on parts, without copying them.
data BorrowTest
  = TestTag TypeF BorrowPart Text
  -- ^ a variant subject's type, the subject and the arm tested for
  | TestAnd BorrowTest BorrowTest

-- | The part of a borrow an expression names, given which types may be
-- borrowed and which locals hold a borrow.
borrowPartOf :: (NativeExpr -> Bool) -> (Int -> Bool) -> NativeExpr -> Maybe BorrowPart
borrowPartOf mayBorrow = go
  where
    go env e
      | not (mayBorrow e) = Nothing
      | Just (st, s) <- outerStep e = case stepKind st of
          StepCtor n k -> (\p -> BorrowCtorField (typeFof s) p n k) <$> go env s
          StepElem k -> (`BorrowElem` k) <$> go env s
          StepGet {}
            | Just (path, j) <- getterOfVar e, env j -> Just (BorrowField (typeFof s) j path)
          _ -> Nothing
      | otherwise = case e of
          IfN _ c a b
            | Just t <- test env c -> BorrowIf t <$> go env a <*> go env b
          NativeLetN i rhs body -> BorrowLet i <$> go env rhs <*> go (\j -> j == i || env j) body
          IntrinsicN t intr _ [StrN _ msg] | isThrowIntrinsic intr -> Just (BorrowFail t msg)
          _ -> BorrowVar <$> var env e
    var env x = varIndex x >>= \j -> if env j then Just j else Nothing
    test env c = case c of
      IntrinsicN _ IntrTagTest _ [s, StrN _ n]
        | not (isEnum (typeFof s)) ->
            (\p -> TestTag (typeFof s) p n) <$> maybe (go env s) (Just . BorrowVar) (varIndex s)
      IfN _ c1 c2 (LogN _ False) -> TestAnd <$> test env c1 <*> test env c2
      NativeLetN i rhs body | varIndex body == Just i -> test env rhs
      _ -> Nothing
    isEnum EnumF {} = True
    isEnum _ = False

-- | What 'projectionTakes' gathers in one pass over a 'Segment':
-- every native let's right-hand side, every payload projection paired with
-- the index it reads from, and the uses of each index that could observe a
-- payload. 'csDefs' is keyed by bare index, which names one let of a
-- 'Segment' ('Morloc.CodeGenerator.SegmentShape').
data ConsumeScan = ConsumeScan
  { csDefs :: Map.Map Int NativeExpr
  , csProjections :: [(Int, Int)]
  , csUses :: Map.Map Int Int
  , csGetters :: [(Int, Int, TakeShape)]
  -- ^ the lets that may take a part of a variable, with the variable and
  -- the take's shape
  }

instance Semigroup ConsumeScan where
  a <> b =
    ConsumeScan
      (Map.union (csDefs a) (csDefs b))
      (csProjections a <> csProjections b)
      (Map.unionWith (+) (csUses a) (csUses b))
      (csGetters a <> csGetters b)

instance Monoid ConsumeScan where
  mempty = ConsumeScan mempty mempty mempty mempty

-- | A right-hand side that allocates its own payload and yields the only
-- reference to it.
buildsFreshValue :: NativeExpr -> Bool
buildsFreshValue (IntrinsicN _ intr _ _) | intr `elem` [IntrTry, IntrWiden, IntrNarrow] = True
buildsFreshValue (VariantN _ _ _ _) = True
-- A loop body keeps a right-hand side's own lets inside it (see the loop
-- seal in 'invertSerialManifold'); the value is the let's body.
buildsFreshValue (NativeLetN _ _ body) = buildsFreshValue body
buildsFreshValue (SerialLetN _ _ body) = buildsFreshValue body
buildsFreshValue (DebugWrapN _ _ _ body) = buildsFreshValue body
buildsFreshValue (EvalN _ (DoBlockN _ body)) = buildsFreshValue body
buildsFreshValue _ = False

-- | The manifold, serial or native, whose own body binds each native let.
letOwners :: SerialManifold -> Map.Map Int (Either Int Int)
letOwners sm@(SerialManifold r _ _ _ _) = Map.fromList (go (Left r) (RSM sm))
  where
    go m n = [(i, m) | Just (i, _, _) <- [rnodeLet n]] <> concatMap (\c -> go (owner m c) c) (rnodeChildren n)
    owner m c = case c of
      RSM (SerialManifold k _ _ _ _) -> Left k
      RNM (NativeManifoldM k _ _ _ _) -> Right k
      _ -> m

-- | A payload projection whose subject is named directly, as @(this let, the
-- index it reads)@. A projection through another projection is not a
-- candidate: its subject is an alias, and an alias says nothing about who
-- else holds the payload.
projectionOf :: Int -> NativeExpr -> [(Int, Int)]
projectionOf letIdx e = case placeOf e of
  Just p | Just (TakeCtor RootLet _ _) <- takeShapeOf p -> [(letIdx, plRoot p)]
  _ -> []

scanUse :: Int -> ConsumeScan
scanUse i = mempty {csUses = Map.singleton i 1}

scanDef :: Int -> NativeExpr -> ConsumeScan
scanDef i rhs = mempty {csDefs = Map.singleton i rhs}

scanLet :: Int -> NativeExpr -> ConsumeScan
scanLet i rhs = scanDef i rhs <> mempty {csProjections = projectionOf i rhs, csGetters = getterOf i rhs}

-- | A part of a variable a let may take ('takeShapeOf'), as @(this let,
-- the variable, the shape)@. Tuples, records and lists hold their parts by
-- value, so a part of a value the frame owns is unique to it.
getterOf :: Int -> NativeExpr -> [(Int, Int, TakeShape)]
getterOf letIdx e = [(letIdx, plRoot p, shape) | Just p <- [placeOf e], Just shape <- [takeShapeOf p]]

scanSM :: SerialManifold -> ConsumeScan
scanSM (SerialManifold _ _ form _ e) = scanContext form <> scanSE e

scanNM :: NativeManifold -> ConsumeScan
scanNM (NativeManifold _ _ form e) = scanContext form <> scanNE e

-- A nested manifold names its captures by the enclosing frame's indices, so
-- each one is a use there.
scanContext :: ManifoldForm (Or TypeS TypeF) a -> ConsumeScan
scanContext form = mconcat [scanUse i | Arg i _ <- manifoldContext form]

scanSE :: SerialExpr -> ConsumeScan
scanSE (ManS sm) = scanSM sm
scanSE (AppPoolS _ (PoolCall _ _ _ ctx) args) = mconcat (map scanSA args) <> mconcat [scanUse i | Arg i _ <- ctx]
scanSE (AppRecS _ _ es) = mconcat (map scanSE es)
scanSE (AppForeignRecS _ _ _ es) = mconcat (map scanSE es)
scanSE (CacheBodyS _ _ _ _ args e) = mconcat [scanUse i | (Arg i _, _) <- args] <> scanSE e
scanSE (DebugWrapS _ _ args e) = scanSE e <> mconcat [scanUse i | (Arg i _, _) <- args]
scanSE (ReturnS e) = scanSE e
scanSE (SerialLetS _ e1 e2) = scanSE e1 <> scanSE e2
scanSE (NativeLetS i rhs body) = scanLet i rhs <> scanNE rhs <> scanSE body
scanSE (LetVarS _ _) = mempty
scanSE (BndVarS _ _) = mempty
scanSE (SerializeS _ e) = scanNE e
-- The carried ids are reassigned on every back edge, which is a use of each
-- on every iteration. They are manifold parameters and so never candidates,
-- but counting them keeps that a consequence of the scan rather than of where
-- the parameters happen to come from.
scanSE (LoopS _ carried body) = mconcat (map scanUse carried) <> scanLoop carried scanSE body

scanSA :: SerialArg -> ConsumeScan
scanSA (SerialArgManifold sm) = scanSM sm
scanSA (SerialArgExpr e) = scanSE e

scanNA :: NativeArg -> ConsumeScan
scanNA (NativeArgManifold nm) = scanNM nm
scanNA (NativeArgExpr e) = scanNE e

-- A loop-carried local is a manifold parameter, and a let inside a loop body
-- is emitted without consulting the binding decision, so a projection there
-- is recorded as a definition and a use but never as a candidate.
-- A loop let's projection is a candidate only when its subject is bound in
-- the same loop body: a subject bound before the loop is projected once per
-- iteration from one syntactic use, and taking its payload would leave the
-- next iteration an empty value.
-- A getter's subject may also be one of the loop's carried slots: every
-- continue gives each slot a value, and one that names the slot is a read
-- after the take.
scanLoop :: [Int] -> (b -> ConsumeScan) -> LoopBody NativeExpr SerialExpr b -> ConsumeScan
scanLoop slots scanB lbody =
  let inner = go lbody
      local subj = Map.member subj (csDefs inner)
   in inner
        { csProjections = [p | p@(_, subj) <- csProjections inner, local subj]
        , csGetters = [p | p@(_, subj, _) <- csGetters inner, local subj || subj `elem` slots]
        }
  where
    go (LoopIf e t f) = scanNE e <> eitherArm (go t) (go f)
    go (LoopNLet i rhs body) = scanLet i rhs <> scanNE rhs <> go body
    go (LoopSLet _ e body) = scanSE e <> go body
    go (LoopBase e) = scanB e
    go (LoopContinue es) = mconcat (map (scanNE . snd) es)

scanNE :: NativeExpr -> ConsumeScan
scanNE (ManN nm) = scanNM nm
scanNE (AppExeN _ _ args) = mconcat (map scanNA args)
scanNE (PatN _ app) = mconcat (map scanNA (toList app))
scanNE (ReturnN e) = scanNE e
scanNE (SerialLetN _ e1 e2) = scanSE e1 <> scanNE e2
scanNE (NativeLetN i rhs body) = scanLet i rhs <> scanNE rhs <> scanNE body
scanNE (LetVarN _ i _) = scanUse i
scanNE (BndVarN _ i _) = scanUse i
scanNE (DeserializeN _ _ e) = scanSE e
scanNE (LoopN _ starts lbody) = mconcat (map (scanUse . fst) starts) <> mconcat (map (scanNE . snd) starts) <> scanLoop (map fst starts) scanNE lbody
scanNE (ExeN _ _) = mempty
scanNE (ListN _ _ es) = mconcat (map scanNE es)
scanNE (TupleN _ es) = mconcat (map scanNE es)
scanNE (RecordN _ _ _ kvs) = mconcat (map (scanNE . snd) kvs)
scanNE (LogN _ _) = mempty
scanNE (RealN _ _) = mempty
scanNE (IntN _ _) = mempty
scanNE (StrN _ _) = mempty
scanNE (EnumN _ _ _) = mempty
scanNE (VariantN _ _ _ es) = mconcat (map scanNE es)
scanNE (NullN _) = mempty
scanNE (DoBlockN _ e) = scanNE e
scanNE (EvalN _ e) = scanNE e
scanNE (DebugWrapN _ _ args e) = scanNE e <> mconcat [scanUse i | (Arg i _, _) <- args]
scanNE (CoerceN _ _ e) = scanNE e
-- An arm that ends in a throw returns nothing, so it is not counted; whether
-- it runs after the projection is 'moveWalk''s question. Only one arm runs,
-- so an index is used as often as the arm that uses it most.
scanNE (IfN _ c t f) = scanNE c <> eitherArm (scanArm t) (scanArm f)
-- A tag test reads the discriminant, never the payload, so naming a variable
-- here does not make its payload observable. The discriminant is the
-- variant's own index and lives outside the pointer the fields hang off, so
-- it still reads correctly after a field has been taken -- a tag test that
-- runs after the projection answers the same as one that runs before it.
scanNE (IntrinsicN _ IntrTagTest _ (LetVarN _ _ _ : rest)) = mconcat (map scanNE rest)
scanNE (IntrinsicN _ IntrTagTest _ (BndVarN _ _ _ : rest)) = mconcat (map scanNE rest)
scanNE (IntrinsicN _ _ _ es) = mconcat (map scanNE es)
scanNE (MapOptionalN _ _ _ e) = scanNE e
scanNE (WireToNativeN _ _ _ _ es) = mconcat (map scanNE es)
scanNE (NativeToWireN _ _ e) = scanNE e

eitherArm :: ConsumeScan -> ConsumeScan -> ConsumeScan
eitherArm a b =
  ConsumeScan
    (Map.union (csDefs a) (csDefs b))
    (csProjections a <> csProjections b)
    (Map.unionWith max (csUses a) (csUses b))
    (csGetters a <> csGetters b)

scanArm :: NativeExpr -> ConsumeScan
scanArm e
  | endsInThrow e = mempty
  | otherwise = scanNE e
  where
    endsInThrow (IntrinsicN _ intr _ _) | isThrowIntrinsic intr = True
    endsInThrow (DoBlockN _ x) = endsInThrow x
    endsInThrow (EvalN _ x) = endsInThrow x
    endsInThrow (DebugWrapN _ _ _ x) = endsInThrow x
    endsInThrow (ReturnN x) = endsInThrow x
    endsInThrow _ = False

-- | The ownership of each argument of an @AppExeN@, taken from the original IR
-- (a manifold-valued argument is always an owned call result).
argOwnerships :: (Monad m) => LowerConfig m -> [LowArg] -> m [IOwnership]
argOwnerships cfg = mapM (nativeArgOwnership cfg . laOrig)

nativeArgTypeF :: NativeArg -> TypeF
nativeArgTypeF (NativeArgExpr e) = typeFof e
nativeArgTypeF (NativeArgManifold nm) = typeFof nm

nativeArgOwnership :: LowerConfig m -> NativeArg -> m IOwnership
nativeArgOwnership cfg (NativeArgExpr e) = lcOwnership cfg e
nativeArgOwnership cfg (NativeArgManifold nm) = lcArgManifoldOwnership cfg nm

-- | What a do-block thunk captures: copies of the values it reads, or
-- references to them, for a thunk called before the frame that built it
-- returns.
data ThunkCapture = CaptureCopy | CaptureRef
  deriving (Eq, Show)

-- | Assemble a thunk from its already-adapted body.
lowerDoBlock :: (Monad m) => LowerConfig m -> TypeF -> PoolDocs -> m PoolDocs
lowerDoBlock cfg t x = do
  (hoisted, effectExpr) <- lcMakeDoBlock cfg CaptureCopy t (poolPriorLines x) (poolExpr x)
  return
    defaultValue
      { poolExpr = effectExpr
      , poolThunk = Just (t, poolPriorLines x, poolExpr x)
      , poolCompleteManifolds = poolCompleteManifolds x
      , poolPriorLines = hoisted
      , poolPriorExprs = poolPriorExprs x
      }

-- | Adapt a container element (an owned sink) to an owned value, using its
-- ownership and type from the original IR.
adaptOwnedElem :: (Monad m) => LowerConfig m -> NativeExpr -> PoolDocs -> m PoolDocs
adaptOwnedElem cfg origE pd = do
  own <- lcOwnership cfg origE
  return (setPoolExpr (lcOwnArg cfg own (typeFof origE) (poolExpr pd)) pd)

-- | The batch type of a fold step @b -> [a] -> b@.
stepBatchType :: (Monad m) => LowerConfig m -> NativeExpr -> m (Maybe IType)
stepBatchType cfg stepE = case typeFof stepE of
  FunF [_, l] _ -> lcTypeOf cfg l
  _ -> return Nothing

-- | Adapt a value a read-only sink takes the address of (see 'lcReadArg').
adaptReadElem :: (Monad m) => LowerConfig m -> NativeExpr -> PoolDocs -> m PoolDocs
adaptReadElem cfg origE pd = do
  own <- lcOwnership cfg origE
  return (setPoolExpr (lcReadArg cfg own (poolExpr pd)) pd)

-- | Adapt each element of a container to the owned value its slot stores,
-- given its original: owned, kept ('lcMoveRead') when @keep@, and stored
-- ('lcStoreField'; Rust boxes a function value into its @Arc<dyn Fn>@).
ownedElems :: (Monad m) => LowerConfig m -> Bool -> [LowN] -> m [PoolDocs]
ownedElems cfg keep = mapM own
  where
    own (Low e d) = do
      d' <- adaptOwnedElem cfg e d >>= if keep then keepOne cfg e else return
      v <- lcStoreField cfg (typeFof e) (poolExpr d')
      return (setPoolExpr (v) d')

-- | Render a loop local's expression as the borrow the local holds, or
-- otherwise as the value the fallback makes.
loopBorrowOr :: (Monad m) => LowerConfig m -> Int -> LoopLocal -> NativeExpr -> PoolDocs -> m PoolDocs -> m PoolDocs
loopBorrowOr cfg i local oe d fallback = do
  borrowed <- lcLoopBorrow cfg i local oe
  maybe fallback (\x -> return ((setPoolExpr (x) d) {poolPriorLines = []})) borrowed

-- | Own-adapt a loop body's owned sinks. A 'LoopContinue' argument feeds a loop-carried reassignment
-- and an intermediate 'LoopNLet' RHS feeds a fresh local -- both owned sinks, so
-- a borrowed value must be cloned to survive (Rust); a no-op where ownership is
-- trivial (C++/py/r 'lcOwnArg' is identity). Guards, serial lets, and the
-- already-serialized base pass through.
adaptLoopBodyOwned ::
  (Monad m) =>
  LowerConfig m ->
  -- how a continue's slots are held
  LoopLocal ->
  (Low b -> m PoolDocs) ->
  -- the serial variables a base leaf reads
  (b -> Set.Set Int) ->
  LoopBody LowN LowS (Low b) ->
  m (LoopBody LowN LowS PoolDocs)
adaptLoopBodyOwned cfg slot adaptBase baseVars body = go body
  where
    loopSlots = case slot of
      LoopSlotLocal s _ -> s
      _ -> SlotsUnset
    go (LoopIf c t e) = LoopIf c <$> go t <*> go e
    go (LoopNLetB i bd (Low orhs rhs) b) = do
      rhs' <-
        if lentBind bd
          then return rhs
          else loopBorrowOr cfg i (LoopLetLocal bd) orhs rhs (adaptOwnedElem cfg orhs rhs >>= keepRhs cfg orhs >>= lcLoopLetRhs cfg loopSlots i bd orhs)
      LoopNLetB i bd (Low orhs rhs') <$> go b
    go (LoopSLet i rhs@(Low orhs _) b) = do
      rhs' <- ownLoopPacket i rhs
      LoopSLet i (Low orhs rhs') <$> go b
    go (LoopContinue xs) =
      LoopContinue <$> mapM (\(i, Low oe d) -> (,) i . Low oe <$> loopBorrowOr cfg i slot oe d (adaptOwnedElem cfg oe d)) xs
    go (LoopBase d) = LoopBase <$> adaptBase d

    -- A packet a serial let makes each iteration is released when the
    -- iteration ends, rather than when the dispatch does. Only a fresh packet
    -- (made here, or sent back by another pool) is owned, and never one a
    -- base leaf names: that one may be the loop's result.
    ownLoopPacket i (Low orhs rhs)
      | isFreshPacket orhs && not (Set.member i returned) = do
          ownerIdx <- lcNewIndex cfg
          case lcOwnPacketDecl cfg ((helperVar cfg) ownerIdx) (poolExpr rhs) of
            Just (decl, ptr) ->
              return (clearDerived rhs) {poolPriorLines = poolPriorLines rhs <> [decl], poolExpr = ptr}
            Nothing -> return rhs
      | otherwise = return rhs

    isFreshPacket SerializeS {} = True
    isFreshPacket e = isCallResult e

    -- the serial variables some base leaf of the loop reads
    returned = Set.unions (map (baseVars . lowOrig) (loopBases body))

    loopBases (LoopIf _ t e) = loopBases t <> loopBases e
    loopBases (LoopNLet _ _ b) = loopBases b
    loopBases (LoopSLet _ _ b) = loopBases b
    loopBases (LoopBase d) = [d]
    loopBases (LoopContinue _) = []

-- | Every variable index an expression may read: its serial lets and
-- arguments, and the context arguments of the closures, remote calls and
-- wrapped bodies in it, nested manifolds too. A superset only keeps more
-- packets alive.
serialVarsOf :: FoldManifoldM Identity (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int)
serialVarsOf =
  FoldManifoldM
    { opSerialManifoldM = \m@(SerialManifold_ _ _ form _ _) ->
        return (Set.fromList (abilist const const form) <> foldlSM Set.union Set.empty m)
    , opNativeManifoldM = \m@(NativeManifold_ _ _ _ form _) ->
        return (Set.fromList (abilist const const form) <> foldlNM Set.union Set.empty m)
    , opSerialExprM = \e -> return $ case e of
        LetVarS_ _ i -> Set.singleton i
        BndVarS_ _ i -> Set.singleton i
        AppPoolS_ _ (PoolCall _ _ _ ctx) xs -> Set.fromList [i | Arg i _ <- ctx] <> Set.unions xs
        CacheBodyS_ _ _ _ _ args body -> Set.fromList [i | (Arg i _, _) <- args] <> body
        DebugWrapS_ _ _ args body -> Set.fromList [i | (Arg i _, _) <- args] <> body
        _ -> foldlSE Set.union Set.empty e
    , opNativeExprM = \e -> return $ case e of
        AppExeN_ _ x xs -> exeVars x <> Set.unions xs
        PatN_ _ app -> Set.unions (toList app)
        ExeN_ _ x -> exeVars x
        DebugWrapN_ _ _ args body -> Set.fromList [i | (Arg i _, _) <- args] <> body
        _ -> foldlNE Set.union Set.empty e
    , opSerialArgM = return . foldlSA Set.union Set.empty
    , opNativeArgM = return . foldlNA Set.union Set.empty
    }
  where
    exeVars (LocalCallP i) = Set.singleton i
    exeVars (PapplyP i) = Set.singleton i
    exeVars _ = Set.empty

-- | The names of a pool's locals, under its language's local prefix.
svar, nvar, helperVar :: LowerConfig m -> Int -> MDoc
svar cfg = svarNamer (lcLocalPrefix cfg)
nvar cfg = nvarNamer (lcLocalPrefix cfg)
helperVar cfg = helperNamer (lcLocalPrefix cfg)

argName :: (HasTypeM t) => LowerConfig m -> Arg t -> MDoc
argName cfg = argNamer (lcLocalPrefix cfg)

-- | Whether a let is bound to a value lent or owned (OWN-8, OWN-10), which
-- it holds as it is lent, so an owned sink's adaptation does not apply.
lentBind :: Bind -> Bool
lentBind bd = case bd of
  Bind (LetLent {}) -> True
  _ -> False

-- | Adapt a let's right-hand side through 'lcMoveRead', given its original:
-- the value a chain of lets ends in is kept.
keepRhs :: (Monad m) => LowerConfig m -> NativeExpr -> PoolDocs -> m PoolDocs
keepRhs cfg rhsE = keepOne cfg (valueOf rhsE)
  where
    valueOf (NativeLetN _ _ b) = valueOf b
    valueOf e = e

-- | Adapt one kept value through 'lcMoveRead', given its original.
keepOne :: (Monad m) => LowerConfig m -> NativeExpr -> PoolDocs -> m PoolDocs
keepOne cfg e pd = return (maybe pd (`setPoolExpr` pd) (movedRead cfg e (poolExpr pd)))

-- | The moved form of a read @e@ rendered as @x@, where its decision moves
-- it; Nothing for any other expression.
movedRead :: LowerConfig m -> NativeExpr -> MDoc -> Maybe MDoc
movedRead cfg e x = readTransfer e >>= \o -> lcMoveRead cfg o x

-- | The decision a read carries ('argBaseRead'); nothing for any other
-- expression.
readTransfer :: NativeExpr -> Maybe Transfer
readTransfer e = (\(_, o, _) -> o) <$> argBaseRead e

-- | The read a call argument is, which 'movedRead' moves: its type, its
-- transfer, and the read with that transfer replaced. Nothing for any other
-- expression, including a read under a let, return or cast.
argBaseRead :: NativeExpr -> Maybe (TypeF, Transfer, Transfer -> NativeExpr)
argBaseRead e = case e of
  LetVarON t i r o -> Just (t, o, LetVarON t i r)
  BndVarON t i r o -> Just (t, o, BndVarON t i r)
  _ -> Nothing

-- | A lowered node with the node it was lowered from, so a parent reads
-- each child's original from the child itself.
data Low a = Low {lowOrig :: a, lowDocs :: PoolDocs}

-- | A lowered argument of a native call, with its original and its type.
data LowArg = LowArg {laOrig :: NativeArg, laType :: TypeM, laDocs :: PoolDocs}

-- | The lowered parts of a loop body.
loopBodyDocs :: LoopBody LowN LowS PoolDocs -> [PoolDocs]
loopBodyDocs = loopBodyLeaves . trimap lowDocs lowDocs id

type LowN = Low NativeExpr
type LowS = Low SerialExpr

-- | Lower a native expression to PoolDocs via the IR.
lowerNativeExpr ::
  (Monad m) =>
  LowerConfig m ->
  NativeExpr ->
  NativeExpr_ PoolDocs LowS LowN (TypeS, PoolDocs) LowArg ->
  m LowN
lowerNativeExpr cfg origExpr ne = Low origExpr <$> lowerNativeExprRaw cfg origExpr ne

-- | How to finish with the packet bound to serial variable @i@, given the
-- expression its scope covers. A closure built there that captures the
-- packet itself (a context argument it holds in serial form) may be called
-- after the scope ends, so the packet's bytes stay; any value read out of
-- the packet, a function value included, is held in storage of its own.
releaseStmtFor :: LowerConfig m -> Int -> NativeExpr -> Text -> MDoc
releaseStmtFor cfg i body
  | Set.member i (runIdentity (foldNativeExprM capturedPackets body)) = lcReleaseBorrowedStmt cfg
  | otherwise = lcReleaseStmt cfg

-- | The serial variables a closure in an expression holds in serial form,
-- in nested manifolds too.
capturedPackets :: FoldManifoldM Identity (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int) (Set.Set Int)
capturedPackets =
  FoldManifoldM
    { opSerialManifoldM = \m@(SerialManifold_ _ _ form _ _) -> return (held form <> foldlSM Set.union Set.empty m)
    , opNativeManifoldM = \m@(NativeManifold_ _ _ _ form _) -> return (held form <> foldlNM Set.union Set.empty m)
    , opSerialExprM = return . foldlSE Set.union Set.empty
    , opNativeExprM = return . foldlNE Set.union Set.empty
    , opSerialArgM = return . foldlSA Set.union Set.empty
    , opNativeArgM = return . foldlNA Set.union Set.empty
    }
  where
    held form
      | isClosureForm form = Set.fromList [j | Arg j t <- manifoldContext form, serialForm t]
      | otherwise = Set.empty
    serialForm (R _) = False
    serialForm _ = True

-- | A serial expression whose value is a packet another pool sent back: a
-- fresh packet carrying a reference of its own. A same-pool serial call
-- ('AppRecS') is not one: in a language that returns an argument packet
-- as it is (see 'lcDupPacket') its result may be a packet something else
-- still holds.
isCallResult :: SerialExpr -> Bool
isCallResult AppPoolS {} = True
isCallResult AppForeignRecS {} = True
isCallResult _ = False

-- | A call's argument serialized in place is made for that call alone, so it
-- is handed to the call as an owned argument; a packet bound to a variable
-- is released by its binding.
ownFreshArg :: LowerConfig m -> LowS -> PoolDocs
ownFreshArg cfg (Low (SerializeS _ _) d) = (setPoolExpr (lcOwnedArg cfg (poolExpr d)) d)
ownFreshArg _ (Low _ d) = d

-- | Whether a serial expression's value is serial local @i@, past returns
-- and the bodies of lets that pass their body's value on (a let of a
-- serialized value binds its body's value to a local of its own). When it
-- is, the packet the binding owns is the result handed back, so releasing
-- it here would free what the caller is about to read: ownership passes
-- outward, and the dispatch boundary releases it.
serialReadOf :: Int -> SerialExpr -> Bool
serialReadOf i e = case e of
  LetVarS _ j -> j == i
  ReturnS x -> serialReadOf i x
  SerialLetS _ (SerializeS _ _) _ -> False
  SerialLetS _ _ b -> serialReadOf i b
  NativeLetBS _ _ _ b -> serialReadOf i b
  _ -> False

-- | A constructor's 0-based tag within an arm list.
armTagOf :: T.Text -> [(T.Text, [TypeF])] -> Maybe Int
armTagOf nm = findIndex ((== nm) . fst)


-- | The per-shape lowering rules. Reached through 'lowerNativeExpr'.
-- | The unit type.
--
-- @()@ and @Null@ arrive at the same 'NullN' node because their wire form is
-- the same absent-value byte, but their native spellings are not: Rust writes
-- @()@ for the one and @Option::None@ for the other. An optional is never a
-- unit, whatever it wraps.
-- | The native spelling of a `data` type at one occurrence: its per-language
-- form with this instantiation's arguments filled in, which is what a
-- constructor, a tag test or a field projection has to name. A language
-- that renders no types has no spelling to give, and its forms for these do
-- not name the type anyway, so the declared name stands in.
nominalTypeDoc :: (Monad m) => LowerConfig m -> TypeF -> CVar -> m MDoc
nominalTypeDoc cfg t cv = do
  mayT <- lcTypeOf cfg t
  return $ case mayT of
    Just (ITyNamed n []) -> pretty n
    Just it -> renderIType it
    Nothing -> pretty (unCVar cv)

isUnitTypeF :: TypeF -> Bool
isUnitTypeF (VarF (FV gv _)) = gv == BT.unit
isUnitTypeF _ = False

-- | Bind each computed argument of a call to a local ahead of the call when
-- the language would otherwise pass it unevaluated ('lcBindCallArgs').
-- Infix operators are left alone: R's arithmetic forces its operands, and
-- its @&&@ and @||@ short-circuit as they do in every other language.
bindCallArgs ::
  (Monad m) => LowerConfig m -> [LowArg] -> m [LowArg]
bindCallArgs cfg xs
  | lcBindCallArgs cfg = mapM bind xs
  | otherwise = return xs
  where
    bind la@(LowArg a _ x)
      | isValueArg a = return la
      | otherwise = do
          v <- render . (helperVar cfg) <$> lcNewIndex cfg
          return
            la
              { laDocs =
                  (clearDerived x)
                    { poolExpr = pretty v
                    , poolPriorLines = poolPriorLines x <> [lcPrintStmt cfg (IAssign v Nothing (IRawExpr (render (poolExpr x))))]
                    }
              }

-- | An argument that is already a value, so passing it evaluates nothing.
isValueArg :: NativeArg -> Bool
isValueArg (NativeArgExpr e) = case e of
  BndVarN {} -> True
  LetVarN {} -> True
  ExeN {} -> True
  LogN {} -> True
  RealN {} -> True
  IntN {} -> True
  StrN {} -> True
  NullN {} -> True
  EnumN {} -> True
  _ -> False
isValueArg (NativeArgManifold _) = False

-- | @if c then b else False@ is @c && b@ and @if c then True else b@ is
-- @c || b@ (BASE-3). The operands form a chain of the operator (EMIT-4):
-- runs of operands that need no statements are written with the
-- language's operator, at most 'chainRunCap' to a run, and an operand that
-- needs statements starts a rung of the chain's ladder. An operand that is
-- itself a chain of the same operator extends this one, so a chain is flat
-- however long it is.
shortCircuit ::
  (Monad m) =>
  LowerConfig m -> NativeExpr -> NativeExpr -> NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs -> Maybe (m PoolDocs)
shortCircuit cfg condE thenE elseE condDocs thenDocs elseDocs = case (thenE, elseE) of
  (_, LogN _ False) -> Just (combine True thenE thenDocs)
  (LogN _ True, _) -> Just (combine False elseE elseDocs)
  _ -> Nothing
  where
    combine isAnd otherE other = do
      let (c, cch) = chainView isAnd condE condDocs
          (o, och) = chainView isAnd otherE other
          -- The rest of the other operand's chain lies in the scope of the
          -- lets before it; it can be a sibling of their rung only if it
          -- reads none of them.
          separable = Set.null (Set.intersection (cdPreBound o) (cdRungNames o))
          rest
            | separable = och
            | otherwise = Chain isAnd (poolExpr other :| []) Seq.empty
          preO = if separable then cdPre o else poolPriorLines other
          (chain, inHead) = appendChain cch preO rest
          -- the locals the rungs read: the other operand's, unless its
          -- first run joined this chain's first run
          restRungNames
            | not inHead = cdNames o
            | separable = cdRungNames o
            | otherwise = Set.empty
      docs <-
        renderChain
          cfg
          (cdPre c)
          (cdPreBound c)
          (cdRungNames c <> restRungNames)
          (cdNames c <> cdNames o)
          chain
      return
        docs
          { poolCompleteManifolds = poolCompleteManifolds condDocs <> poolCompleteManifolds other
          , poolPriorExprs = poolPriorExprs condDocs <> poolPriorExprs other
          , poolReturnFlag = poolReturnFlag condDocs || poolReturnFlag other
          }

-- | A conditional whose else arm is itself a chain of guards extends that
-- chain, so a chain of guards is one flat block however long it is
-- (EMIT-5). Each language writes the chain as one block, so the statements
-- of a test stay in scope for the tests after it.
guardChain ::
  (Monad m) =>
  LowerConfig m -> NativeExpr -> NativeExpr -> NativeExpr -> NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs -> m PoolDocs
guardChain cfg origExpr condE thenE elseE condDocs thenDocs elseDocs = do
  let firstRung = (poolExpr condDocs, thenE, thenDocs)
  -- a chain extends only one whose arms take the same form (OWN-10)
  lent <- lcLentIf cfg origExpr
  sameForm <- (== lent) <$> lcLentIf cfg (chainValue elseE)
  case currentChain elseDocs of
    Just cd
      | sameForm
      , GuardChain g <- cdChain cd -> do
          let (c, e, t) = guardsFirst g
              chain = Guards firstRung ((cdPre cd, c, e, t) Seq.<| guardsRungs g) (guardsElse g)
          (e', ladder) <- lcMakeIfLadder cfg origExpr chain
          let parts = [condDocs, thenDocs, elseDocs]
          return . attach chain (cdNames cd) . lentValue cfg lent $
            defaultValue
              { poolExpr = e'
              , poolPriorLines = poolPriorLines condDocs <> [ladder]
              , poolCompleteManifolds = concatMap poolCompleteManifolds parts
              , poolPriorExprs = concatMap poolPriorExprs parts
              , poolReturnFlag = any poolReturnFlag parts
              }
    current -> do
      docs <- lentValue cfg lent <$> lcMakeIf cfg origExpr condDocs thenDocs elseDocs
      let elseNames = maybe (namesIn elseE) cdNames current
      return (attach (Guards firstRung Seq.empty (elseE, elseDocs)) elseNames docs)
  where
    attach chain rungNames docs =
      docs
        { poolChain =
            Just
              ChainDocs
                { cdChain = GuardChain chain
                , cdPre = poolPriorLines condDocs
                , cdPreBound = Set.empty
                , cdRungNames = rungNames
                , cdNames = namesIn condE <> namesIn thenE <> rungNames
                , cdExpr = render (poolExpr docs)
                , cdLineCount = length (poolPriorLines docs)
                }
        }

-- | The conditional a chain of guards was built from, past the lets that
-- pass it on ('keepChain').
chainValue :: NativeExpr -> NativeExpr
chainValue e = case e of
  NativeLetN i r (LetVarN _ j _) | i == j -> chainValue r
  NativeLetN _ _ b -> chainValue b
  _ -> e

-- | The most operands of one run of a chain (EMIT-4).
chainRunCap :: Int
chainRunCap = 16

-- | Docs, lowered from the given expression, as a chain of the given
-- operator. Docs that hold no such chain, or were changed since they did,
-- are a chain of one operand.
chainView :: Bool -> NativeExpr -> PoolDocs -> (ChainDocs, Chain)
chainView isAnd e d = case currentChain d of
  Just cd | ShortChain ch <- cdChain cd, chainAnd ch == isAnd -> (cd, ch)
  current ->
    let names = maybe (namesIn e) cdNames current
        ch = Chain isAnd (poolExpr d :| []) Seq.empty
     in ( ChainDocs
          { cdChain = ShortChain ch
          , cdPre = poolPriorLines d
          , cdPreBound = Set.empty
          , cdRungNames = Set.empty
          , cdNames = names
          , cdExpr = render (poolExpr d)
          , cdLineCount = length (poolPriorLines d)
          }
        , ch
        )

-- | The chain docs hold, unless they were changed since it was rendered.
currentChain :: PoolDocs -> Maybe ChainDocs
currentChain d = case poolChain d of
  Just cd
    | length (poolPriorLines d) == cdLineCount cd
    , render (poolExpr d) == cdExpr cd
    , map render (cdPre cd) == map render (take (length (cdPre cd)) (poolPriorLines d)) ->
        Just cd
  _ -> Nothing

-- | A chain followed by an operand's statements and a second chain of the
-- same operator, whose first run follows the statements; and whether that
-- run joined the first chain's first run.
appendChain :: Chain -> [MDoc] -> Chain -> (Chain, Bool)
appendChain a stmts b =
  let (joined, inHead) = case (stmts, Seq.viewr (chainRungs a)) of
        ([], Seq.EmptyR)
          | fits (chainHead a) -> (a {chainHead = chainHead a <> chainHead b}, True)
        ([], rs Seq.:> (s, run))
          | fits run -> (a {chainRungs = rs Seq.|> (s, run <> chainHead b)}, False)
        _ -> (a {chainRungs = chainRungs a Seq.|> (stmts, chainHead b)}, False)
   in (joined {chainRungs = chainRungs joined <> chainRungs b}, inHead)
  where
    fits run = length run + length (chainHead b) <= chainRunCap

renderChain :: (Monad m) => LowerConfig m -> [MDoc] -> Set.Set Int -> Set.Set Int -> Set.Set Int -> Chain -> m PoolDocs
renderChain cfg pre bound rungNames names ch
  | Seq.null (chainRungs ch) = return (chainDocs [] (parens (run (chainHead ch))))
  | otherwise = do
      idx <- lcNewIndex cfg
      let flag = (helperVar cfg) idx
          ladder = lcChainLadder cfg (chainAnd ch) flag (run (chainHead ch)) [(s, run os) | (s, os) <- toList (chainRungs ch)]
      return (chainDocs [ladder] flag)
  where
    run (o :| os) = foldl (lcShortCircuit cfg (chainAnd ch)) o os
    chainDocs ladder e =
      let lines' = pre <> ladder
       in defaultValue
            { poolExpr = e
            , poolPriorLines = lines'
            , poolChain = Just (ChainDocs (ShortChain ch) pre bound rungNames names (render e) (length lines'))
            }

-- | A let around a chain keeps the chain: its statements come before it,
-- and the chain is in its scope.
keepChain :: Int -> NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs
keepChain i rhsE body r = case currentChain body of
  Just cd
    | render (poolExpr r) == cdExpr cd ->
        let n = length (poolPriorLines r)
            ladderLen = cdLineCount cd - length (cdPre cd)
         in r
              { poolChain =
                  Just
                    cd
                      { cdPre = take (n - ladderLen) (poolPriorLines r)
                      , cdPreBound = Set.insert i (cdPreBound cd)
                      , cdNames = namesIn rhsE <> cdNames cd
                      , cdLineCount = n
                      }
              }
  _ -> r {poolChain = Nothing}

-- | Whether an argument of a call names a value: a variable, a newtype cast
-- of one, a single-path field of one, or a constructor field or list element
-- of one.
namesArg :: NativeArg -> Bool
namesArg (NativeArgExpr e) = namesValue e
  where
    namesValue LetVarN {} = True
    namesValue BndVarN {} = True
    namesValue (CoerceN (CoerceNewtype _ _) _ x) = namesValue x
    namesValue x = case outerStep x of
      Just (st, s) -> case stepKind st of
        StepGet sel [] -> length (ungroup sel) == 1 && namesValue s
        StepGet {} -> False
        _ -> namesValue s
      Nothing -> False
namesArg _ = False

-- | Pass each argument of a call that names a value through 'lcConstArg';
-- the operand types are given for a sourced operator.
constArgs :: LowerConfig m -> Maybe [TypeM] -> [LowArg] -> [LowArg]
constArgs cfg operands = map (constArg cfg operands)

constArg :: LowerConfig m -> Maybe [TypeM] -> LowArg -> LowArg
constArg cfg operands la@(LowArg a t d)
  | namesArg a = la {laDocs = (setPoolExpr (lcConstArg cfg operands t (poolExpr d)) d)}
  | otherwise = la

-- | FORK-17: a call of user code, wrapped for the fork check.
forkChecked :: LowerConfig m -> Bool -> (MDoc -> MDoc) -> MDoc -> [PoolDocs] -> PoolDocs
forkChecked cfg unit result call = mergePoolDocs (const (result (lcForkChecked cfg unit call)))

-- | What a fold's step or combine is: a sourced function itself, a
-- generated function that captures nothing (its name), or any other
-- function value (COPY-7).
data FoldFn
  = FoldSourced Source [TypeF] TypeF
  -- ^ with its parameters' types and its result's
  | FoldManifold MDoc
  | FoldValue

foldFn :: LowerConfig m -> NativeExpr -> FoldFn
foldFn cfg e
  | ExeN (FunF ts r) (SrcCallP _ src) <- e, isSourcedFn e = FoldSourced src ts r
  | ManN (NativeManifold m _ form _) <- e, capturesNothing form = FoldManifold (lcManifoldName cfg m)
  | otherwise = FoldValue

-- | A function value that is a sourced function itself, not a closure.
isSourcedFn :: NativeExpr -> Bool
isSourcedFn (ExeN _ (SrcCallP _ src)) = not (srcOperator src)
isSourcedFn _ = False

isUnitF :: TypeF -> Bool
isUnitF (VarF (FV tv _)) = tv == BT.unit
isUnitF _ = False

lowerNativeExprRaw ::
  (Monad m) =>
  LowerConfig m ->
  NativeExpr ->
  NativeExpr_ PoolDocs LowS LowN (TypeS, PoolDocs) LowArg ->
  m PoolDocs
-- Binary operator: emit (lhs op rhs) instead of function call
lowerNativeExprRaw cfg _ (AppExeN_ _ (SrcCallP _ src) [l0, r0])
  | srcOperator src = do
      ol <- nativeArgOwnership cfg (laOrig l0)
      or' <- nativeArgOwnership cfg (laOrig r0)
      let operands = Just [laType l0, laType r0]
          l = laDocs (constArg cfg operands l0)
          r = laDocs (constArg cfg operands r0)
      return $ mergePoolDocs (const (lcOperator cfg src (laType l0, ol, poolExpr l) (laType r0, or', poolExpr r))) [l, r]
lowerNativeExprRaw cfg _ (AppExeN_ resT (SrcCallP _ src) es1) = do
  kept <- mapM keepable es1
  es <- bindCallArgs cfg (constArgs cfg Nothing es1)
  owns <- argOwnerships cfg es
  let argTypes = map laType es
      -- Only the FIRST group is passed to the source function; every later
      -- group is applied to the function value the previous group returned,
      -- so those arguments take the closure-application convention rather
      -- than the host's parameter convention.
      firstGroup = case provideClosure src [0 .. length es - 1] of
        (g : _) -> g
        [] -> []
      site i = if i `elem` firstGroup then SourcedArg src i else ClosureArg
      handleFunctionArgs exprs =
        case provideClosure src (zipWithSame (\(i, t, own) e -> lcSourcedArg cfg (site i) own t e) (zip3Indexed 0 argTypes owns) exprs) of
          [] -> lcSrcName cfg src
          (g0 : gs) -> foldl (lcApplySrcGroup cfg) (lcSourcedCall cfg src [argTypes !! i | i <- firstGroup] g0) gs
      asIs = map (poolExpr . laDocs) es
      call = case [v | Just (v, _) <- kept] of
        [] -> handleFunctionArgs asIs
        vs -> lcMoveWhereAccepted cfg vs (handleFunctionArgs (zipWithSame (\c k -> maybe c snd k) asIs kept)) (handleFunctionArgs asIs)
  return $ forkChecked cfg (isUnitF resT) (lcSourcedResult cfg src (length es) resT) call (map laDocs es)
  where
    -- The local an argument names, and its moved form, where it moves.
    keepable (LowArg (NativeArgExpr e) _ d) = return ((,) (poolExpr d) <$> movedRead cfg e (poolExpr d))
    keepable _ = return Nothing
lowerNativeExprRaw cfg _ (PatN_ t xs) = do
  app <- case xs of
    -- A setter's new values are stored in the rebuilt record, an owned sink.
    PatSet sel recv vals -> PatSet sel (laDocs recv) <$> mapM ownedVal vals
    _ -> return (fmap laDocs xs)
  let es = toList app
  taken <- case (xs, app) of
    (PatGet sel [] (LowArg recv _ _), PatGet _ [] e) -> do
      own <- nativeArgOwnership cfg recv
      if own == Owned
        then lcTakeGetter cfg (nativeArgTypeF recv) sel (poolExpr e)
        else return Nothing
    (PatSet sel (LowArg (NativeArgExpr recv) _ _) _, _) -> lcTakeSetter cfg recv t sel (map poolExpr es)
    _ -> return Nothing
  let argTypes = map (nativeArgTypeF . laOrig) (toList xs)
  patResult <- maybe (lcEvalPattern cfg t argTypes (fmap poolExpr app)) return taken
  return $
    PoolDocs
      { poolCompleteManifolds = concatMap poolCompleteManifolds es
      , poolExpr = patResult
      , poolPriorLines = concatMap poolPriorLines es
      , poolPriorExprs = concatMap poolPriorExprs es
      , poolReturnFlag = any poolReturnFlag es
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }
  where
    ownedVal (LowArg (NativeArgExpr e) _ d) = adaptOwnedElem cfg e d
    ownedVal (LowArg (NativeArgManifold _) _ d) = return d
-- Manifold-call arguments go through lcSourcedArg too (identity for most
-- languages; the Rust member borrows every native arg so a value can fan out to
-- several manifold calls as shared borrows instead of a move-after-move).
lowerNativeExprRaw cfg _ (AppExeN_ resT (LocalCallP idx) xs0) = do
  xs <- bindCallArgs cfg =<< mapM keepOrConst xs0
  owns <- argOwnerships cfg xs
  let applied = lcApplyClosure cfg ((nvar cfg) idx) (zipWith3Same (\own t e -> lcSourcedArg cfg ClosureArg own t e) owns (map laType xs) (map (poolExpr . laDocs) xs))
  return $ forkChecked cfg (isUnitF resT) id applied (map laDocs xs)
  where
    keepOrConst la@(LowArg (NativeArgExpr e) _ d) = do
      return $ case movedRead cfg e (poolExpr d) of
        Just v -> la {laDocs = (setPoolExpr (v) d)}
        Nothing -> constArg cfg Nothing la
    keepOrConst la = return (constArg cfg Nothing la)
-- A partial application of a closure: the pool's runtime runs its stage
-- entry, if it has one, and returns the closure of the remaining arguments.
lowerNativeExprRaw cfg _ (AppExeN_ t (PapplyP idx) xs0) = do
  xs <- bindCallArgs cfg xs0
  owns <- argOwnerships cfg xs
  let argTypes = map laType xs
      es = zipWith3Same (\own at e -> lcSourcedArg cfg ClosureArg own at e) owns argTypes (map (poolExpr . laDocs) xs)
  call <- lcPapply cfg t argTypes ((nvar cfg) idx) es
  return $ forkChecked cfg False id call (map laDocs xs)
lowerNativeExprRaw cfg _ (AppExeN_ _ (RecCallP mid _) xs0) = do
  xs <- map keepArg <$> bindCallArgs cfg xs0
  owns <- argOwnerships cfg xs
  twin <- lcTwinCall cfg mid [CallExpr (laOrig la) | la <- xs]
  probe <- lcFormProbe cfg mid [CallExpr (laOrig la) | la <- xs]
  let name = fromMaybe (lcManifoldName cfg mid) twin
      site = maybe ManifoldArg (const TwinArg) twin mid
      call es = let as = [lcSourcedArg cfg (site j) own t e | (j, (own, t, e)) <- indexed (zip3Same owns (map laType xs) es)] in probe as (name <> tupled as)
  let merged = mergePoolDocs call (map laDocs xs)
  lent <- isLent <$> lcCallResult cfg mid (maybe FormRef (const FormByValue) twin)
  return (lentValue cfg lent merged)
  where
    keepArg la@(LowArg (NativeArgExpr e) _ d) = la {laDocs = maybe d (`setPoolExpr` d) (movedRead cfg e (poolExpr d))}
    keepArg la = la
lowerNativeExprRaw _ _ (ManN_ call) = return call
-- The manifold return is an owned sink: adapt the returned value to an owned
-- value (Rust clones a borrowed/place value; other members are unchanged) so a
-- `&T`/place value does not reach the owned return slot. The adaptation is of
-- the owned read; a value lent or owned keeps its lent rendering (OWN-8).
lowerNativeExprRaw cfg _ (ReturnN_ (Low innerE x)) = do
  x' <- adaptOwnedElem cfg innerE x
  return $ x' {poolReturnFlag = True, poolLent = poolLent x}
lowerNativeExprRaw cfg _ (SerialLetN_ i (Low (SerializeS _ _) x1) (Low body x2)) = do
  -- Same shape as the SerialLetS-with-SerializeS case in lowerSerialExpr:
  -- the let-bound variable owns a put_value tracker entry, so wrap the
  -- body's result with a temp and emit a release call once the body
  -- finishes using the bound variable. This branch covers inner (native-
  -- returning) manifolds whose put_value let-bindings live in NativeExpr
  -- via SerialLetN -- e.g., the m1417-style wrapper around a foreign call.
  -- The body is a NativeExpr, so the temp's declared type must match it
  -- (rather than falling back to the serial type used for SerialLetS). A
  -- native value is never the serial local, so the release always follows.
  letResult <- lcMakeLet cfg (svar cfg) i Nothing Nothing x1 x2
  tmpIdx <- lcNewIndex cfg
  let bodyT = typeFof body
      releaseLine = releaseStmtFor cfg i body (render ((svar cfg) i))
      releaseBody =
        defaultValue
          { poolExpr = (helperVar cfg) tmpIdx
          , poolPriorLines = [releaseLine]
          }
  lcMakeLet cfg (helperVar cfg) tmpIdx (Just bodyT) Nothing letResult releaseBody
lowerNativeExprRaw cfg _ (SerialLetN_ i (Low rhs x1) (Low body x2))
  | isCallResult rhs = do
  -- The let RHS is a call into another pool, so the bound variable owns
  -- the shared-memory reference the callee donated before sending. The
  -- body is native: it has read what it needs out of the packet and holds
  -- it in its own right -- a table's view takes a reference of its own,
  -- and every other value is copied out -- so the donated reference ends
  -- at the body's last use rather than at the dispatch boundary. Without
  -- this a loop that calls into another pool holds every result it has
  -- ever received until the whole loop is done.
  letResult <- lcMakeLet cfg (svar cfg) i Nothing Nothing x1 x2
  tmpIdx <- lcNewIndex cfg
  let bodyT = typeFof body
      releaseLine = releaseStmtFor cfg i body (render ((svar cfg) i))
      releaseBody =
        defaultValue
          { poolExpr = (helperVar cfg) tmpIdx
          , poolPriorLines = [releaseLine]
          }
  lcMakeLet cfg (helperVar cfg) tmpIdx (Just bodyT) Nothing letResult releaseBody
lowerNativeExprRaw cfg _ (SerialLetN_ i (Low _ x1) (Low _ x2)) = lcMakeLet cfg (svar cfg) i Nothing Nothing x1 x2
-- A native let binds an owned local, so its RHS is an owned sink: adapt the
-- bound value (Rust clones a borrowed/place RHS -- e.g. a getter through a
-- borrowed receiver -- to match the owned binding type; other members unchanged).
lowerNativeExprRaw _ _ (NativeLetN_ i _ (Low (ManN (NativeManifold _ _ form _)) x1) (Low bodyE x2))
  | isClosureForm form
  , not (usesIndex i (RN bodyE))
  , not (Set.member i (runIdentity (foldNativeExprM serialVarsOf bodyE))) = return (dropClosureLet x1 x2)
lowerNativeExprRaw cfg _ (NativeLetN_ i bd (Low rhsE x1) (Low bodyE x2)) = do
  -- a let that binds a conditional whose value is lent or owned only to
  -- return it is that conditional (OWN-10)
  lentRhs <- case (rhsE, bodyE) of
    (IfN {}, LetVarN _ j _) | j == i -> lcLentIf cfg rhsE
    (IfN {}, ReturnN (LetVarN _ j _)) | j == i -> lcLentIf cfg rhsE
    _ -> return False
  case (bd, rhsE) of
    (Bind (LetLent LentCond _), IfN {}) -> do
      l <- lcLentIf cfg rhsE
      if l then return () else error (T.unpack (render (compilerBugMsg callStack ("OWN-10: let n" <> pretty i <+> "is bound lent or owned but its conditional is not"))))
    _ -> return ()
  let isReturn = case bodyE of
        ReturnN _ -> True
        _ -> False
  if lentRhs then return (x1 {poolReturnFlag = poolReturnFlag x1 || isReturn}) else do
    x1' <-
      if lentBind bd
        then return x1
        else loopBorrowOr cfg i (LoopLetLocal bd) rhsE x1 (adaptOwnedElem cfg rhsE x1 >>= keepRhs cfg rhsE >>= lcLetRhs cfg i bd rhsE)
    r <- lcMakeLet cfg (nvar cfg) i (Just (typeFof rhsE)) (Just (rhsE, bd)) x1' x2
    return $ case bodyE of
      -- A let that binds a chain of guards only to return it is that chain.
      LetVarN _ j _
        | j == i
        , Just cd <- currentChain x1
        , GuardChain _ <- cdChain cd ->
            r {poolChain = Just cd {cdExpr = render (poolExpr r), cdLineCount = length (poolPriorLines r)}}
      _ -> keepChain i rhsE x2 r
lowerNativeExprRaw cfg _ (LetVarN_ _ i _ _) = return $ defaultValue {poolExpr = (nvar cfg) i}
lowerNativeExprRaw cfg _ (BndVarN_ _ i _ _) = return $ defaultValue {poolExpr = (nvar cfg) i}
lowerNativeExprRaw cfg _ (DeserializeN_ t s (Low _ x)) = do
  (deserialized, assignments) <- lcDeserialize cfg t (poolExpr x) s
  return $
    (clearDerived x)
      { poolExpr = deserialized
      , poolPriorLines = poolPriorLines x <> assignments
      }
lowerNativeExprRaw cfg _ (ExeN_ _ (SrcCallP _ src)) = return $ defaultValue {poolExpr = lcSrcName cfg src}
lowerNativeExprRaw cfg _ (ExeN_ _ (LocalCallP idx)) = return $ defaultValue {poolExpr = (nvar cfg) idx}
lowerNativeExprRaw cfg _ (ExeN_ _ (PapplyP idx)) = return $ defaultValue {poolExpr = (nvar cfg) idx}
lowerNativeExprRaw cfg _ (ExeN_ _ (RecCallP mid _)) = return $ defaultValue {poolExpr = lcManifoldName cfg mid}
lowerNativeExprRaw cfg origExpr (ListN_ v t xs) = do
  xs' <- ownedElems cfg True xs
  lit <- lcListConstructor cfg (typeFof origExpr) v t (map poolExpr xs')
  return $ mergePoolDocs (const lit) xs'
lowerNativeExprRaw cfg _ (TupleN_ _ xs) = do
  xs' <- ownedElems cfg True xs
  return $ mergePoolDocs (lcTupleConstructor cfg) xs'
lowerNativeExprRaw cfg origExpr (RecordN_ o v ps rs) = do
  es <- ownedElems cfg True (map snd rs)
  let recType = typeFof origExpr
  rec' <- lcRecordConstructor cfg recType o v ps (zipSame (map fst rs) (map poolExpr es))
  return $
    rec'
      { poolCompleteManifolds = concatMap poolCompleteManifolds es <> poolCompleteManifolds rec'
      , poolPriorLines = concatMap poolPriorLines es <> poolPriorLines rec'
      , poolPriorExprs = concatMap poolPriorExprs es <> poolPriorExprs rec'
      }
lowerNativeExprRaw cfg _ (LogN_ _ v) = return $ defaultValue {poolExpr = lcPrintExpr cfg (IBoolLit v)}
lowerNativeExprRaw cfg _ (RealN_ (FV _ cv) v) = return $ defaultValue {poolExpr = lcPrintExpr cfg (IRealLit (Just (unCVar cv)) v)}
-- An integer literal whose slot resolved to a real type must be emitted in
-- float form. The typechecker deliberately allows Int-literal-to-real
-- promotion (it is what lets @4 + 2.3@ check), and the nexus side already
-- converts through 'Morloc.CodeGenerator.NumericLiteral.resolveNumericLiteral'.
-- The pool side emitted a bare integer, so a promoted literal reaching an F32
-- slot was written as a Python @int@ against an @f4@ schema and rejected at
-- run time by @pybinding__put_value@. Dispatch on the GENERAL type, which is
-- the only place the promotion is visible; the concrete name is still passed
-- through for the target language's own literal suffix.
lowerNativeExprRaw cfg _ (IntN_ (FV gv cv) v)
  | BT.isRealBaseType (VarU gv) =
      return $ defaultValue
        {poolExpr = lcPrintExpr cfg (IRealLit (Just (unCVar cv)) (RealFinite (fromInteger v)))}
lowerNativeExprRaw cfg _ (IntN_ (FV _ cv) v) = return $ defaultValue {poolExpr = lcPrintExpr cfg (IIntLit (Just (unCVar cv)) v)}
lowerNativeExprRaw cfg _ (StrN_ (FV _ cv) v) =
  let hint = if cv == CV "" then Nothing else Just (unCVar cv)
  in return $ defaultValue {poolExpr = lcPrintExpr cfg (IStrLit hint v)}
lowerNativeExprRaw cfg _ (EnumN_ t n _)
  | EnumF (FV _ cv) _ names <- t = do
      ty <- nominalTypeDoc cfg t cv
      return $ defaultValue {poolExpr = lcEnumLit cfg ty names n (enumArmTag n names)}
  | otherwise = error $ "constructor literal carries a non-enum type: " <> show (pretty t)
-- A constructor's fields are stored positions exactly as a tuple's are: an
-- argument a borrowed variable supplies is cloned into its slot, so one
-- variable can fill two fields.
lowerNativeExprRaw cfg _ (VariantN_ t n i xs)
  | VariantF (FV _ cv) _ _ <- t = do
      ty <- nominalTypeDoc cfg t cv
      xs' <- ownedElems cfg True xs
      return $ mergePoolDocs (lcVariantLit cfg ty n i) xs'
  | otherwise = error $ "constructor literal carries a non-variant type: " <> show (pretty t)
-- The unit value. @UniS@ and @NullS@ share this node -- the wire form is
-- the same absent-value byte -- but the native literal is not: a language
-- with distinct unit and none spellings needs the one the type names. The
-- type is resolved through the alias chain first, so @type Done = ()@ is
-- still a unit.
lowerNativeExprRaw cfg _ (NullN_ t)
  | isUnitTypeF t = return $ defaultValue {poolExpr = lcPrintExpr cfg IUnitLit}
lowerNativeExprRaw cfg _ (NullN_ t) = do
  -- NullN_ carries the full @TypeF@ of the Null's slot (e.g.
  -- @?(BTree Int)@, nested Optionals included). The C++ and Rust printers
  -- spell the absent value at that type (@T{}@, @<T>::None@); Python and R
  -- ignore it.
  mayT <- lcTypeOf cfg t
  return $ defaultValue {poolExpr = lcPrintExpr cfg (INullLit mayT)}
-- A thunk's result leaves the thunk by value, so it is an owned sink like a
-- container element: a value that is merely borrowed here, or that is used
-- somewhere else as well, has to be copied out rather than moved out. Without
-- this, a thunk that yields a value another thunk is still reading -- the two
-- arms of a `@catch` over one variable -- takes it away from them.
lowerNativeExprRaw cfg _ (DoBlockN_ t (Low innerE x)) =
  adaptOwnedElem cfg innerE x >>= lowerDoBlock cfg t
-- A do block run where it is written refers to the locals it reads.
lowerNativeExprRaw cfg _ (EvalN_ _ (Low (DoBlockN {}) x)) | Just (t, stmts, e) <- poolThunk x = do
  (hoisted, block) <- lcMakeDoBlock cfg CaptureRef t stmts e
  return $ (clearDerived x) {poolExpr = lcApplyClosure cfg block [], poolPriorLines = hoisted}
-- Running a suspension is applying a closure to no arguments.
lowerNativeExprRaw cfg _ (DebugWrapN_ t mid args body) = lcDebugWrap cfg (Just t) mid args (lowDocs body)
lowerNativeExprRaw cfg _ (EvalN_ _ (Low _ x)) = return $ (setPoolExpr (lcApplyClosure cfg (poolExpr x) []) x)
-- CoerceToOptional widens a value to an optional. Most languages treat a T as a
-- valid ?T (identity); Rust must wrap the value in Some(..) (see lcCoerceOptional).
-- The wrapped value must be OWNED first: `Some(&T)` is an `Option<&T>`, not the
-- `Option<T>` the sink expects, so a borrowed/place inner is cloned before wrapping.
lowerNativeExprRaw cfg _ (CoerceN_ CoerceToOptional _ (Low innerE x)) = do
  x' <- adaptOwnedElem cfg innerE x >>= keepOne cfg innerE
  -- Adapt the inner to its stored representation before wrapping (Rust boxes a
  -- closure into `Arc<dyn Fn>` so the payload matches the boxed
  -- `Option<Arc<dyn Fn>>` element type), mirroring list/tuple/record.
  boxed <- lcStoreField cfg (typeFof innerE) (poolExpr x')
  return $ (setPoolExpr (lcCoerceOptional cfg boxed) x')
-- Casts are removed when native expressions are built (Serialize); one that
-- reached here would be its argument.
lowerNativeExprRaw _ _ (CoerceN_ (CoerceNewtype _ _) _ (Low _ x)) = return x
-- The two arms feed the conditional's owned result sink, so adapt each to an
-- owned value (like every other owned sink); the condition is not a sink.
lowerNativeExprRaw cfg origExpr (IfN_ _ _ (Low condE condDocs) (Low thenE thenDocs) (Low elseE elseDocs)) = do
  -- An arm's value is the conditional's value, kept on that arm's path (OWN-2).
  lent <- lcLentIf cfg origExpr
  thenDocs' <- arm lent thenE thenDocs
  elseDocs' <- arm lent elseE elseDocs
  case shortCircuit cfg condE thenE elseE condDocs thenDocs' elseDocs' of
    Just docs -> docs
    Nothing -> guardChain cfg origExpr condE thenE elseE condDocs thenDocs' elseDocs'
  where
    keepArm e d = keepOne cfg e d
    arm lent e d = do
      owned <- adaptOwnedElem cfg e d >>= keepArm e
      if lent then lcLentArm cfg origExpr e d owned else return owned
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrHash (SlotSchema schema) [Low dataE dataDocs]) = do
  sid <- lcRegisterSchema cfg schema
  -- The hashed value is only read, through a 'ToVoidstar' (&T) sink; see
  -- 'lcReadArg'.
  dataDocs' <- adaptReadElem cfg dataE dataDocs
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicHash sid (IRawExpr (render (poolExpr dataDocs'))))) dataDocs')
lowerNativeExprRaw cfg _ (IntrinsicN_ _ intr (SlotSchema schema) [Low aE aDocs, Low bE bDocs])
  | intr `elem` [IntrEq, IntrLe] = do
      sid <- lcRegisterSchema cfg schema
      -- both values are only read, as @hash's is
      aDocs' <- adaptReadElem cfg aE aDocs
      bDocs' <- adaptReadElem cfg bE bDocs
      let raw d = IRawExpr (render (poolExpr d))
      return $ mergePoolDocs (const $ lcPrintExpr cfg (IIntrinsicCompare intr sid (raw aDocs') (raw bDocs'))) [aDocs', bDocs']
-- @save takes source args in (level, path, value) order; path-first
-- (after the level) mirrors @savej. The runtime ABI is unchanged:
-- IIntrinsicSave keeps (level, data, path).
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrSave (SlotSchema schema) [Low _ levelDocs, Low _ pathDocs, Low dataE dataDocs]) = do
  sid <- lcRegisterSchema cfg schema
  -- The saved value is only read, through a 'ToVoidstar' (&T) sink (see
  -- @hash above). level and path are scalar/Str, not value sinks.
  dataDocs' <- adaptReadElem cfg dataE dataDocs
  let fmt = SaveVoidstar
      saveExpr = IIntrinsicSave fmt sid
                   (IRawExpr (render (poolExpr levelDocs)))
                   (IRawExpr (render (poolExpr dataDocs')))
                   (IRawExpr (render (poolExpr pathDocs)))
   in return $ mergePoolDocs (const $ lcPrintExpr cfg saveExpr) [levelDocs, pathDocs, dataDocs']
-- @savej takes source args in (path, value) order for
-- partial-application ergonomics (`@savej path` is a reusable sink).
-- The runtime ABI is unchanged: IIntrinsicSave keeps (level, data, path).
-- JSON is not a packet format; codegen always passes a zero level
-- expression so the printed call shape is uniform with @save.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrSaveJ (SlotSchema schema) [Low _ pathDocs, Low dataE dataDocs]) = do
  sid <- lcRegisterSchema cfg schema
  dataDocs' <- adaptReadElem cfg dataE dataDocs
  let fmt = SaveJson
      saveExpr = IIntrinsicSave fmt sid
                   (IRawExpr "0")
                   (IRawExpr (render (poolExpr dataDocs')))
                   (IRawExpr (render (poolExpr pathDocs)))
   in return $ mergePoolDocs (const $ lcPrintExpr cfg saveExpr) [pathDocs, dataDocs']
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrLoad (SlotSchema schema) [Low _ pathDocs]) = do
  sid <- lcRegisterSchema cfg schema
  -- Post effect-migration, @load returns bare `T` (no OptionalF wrap).
  -- The pool-side shim `_mlc_load<T>` requires an explicit template
  -- argument since `T` only appears in the return position; template
  -- deduction from the surrounding context is unreliable, so pass the
  -- resolved type unconditionally.
  innerType <- lcTypeOf cfg (typeFof origExpr)
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicLoad sid innerType (IRawExpr (render (poolExpr pathDocs))))) pathDocs)
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrShow (SlotSchema schema) [Low dataE dataDocs]) = do
  sid <- lcRegisterSchema cfg schema
  -- The shown value is only read, through a 'ToVoidstar' (&T) sink (see @hash
  -- above).
  dataDocs' <- adaptReadElem cfg dataE dataDocs
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicShow sid (IRawExpr (render (poolExpr dataDocs'))))) dataDocs')
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ intr (SlotConvert srcSchema dstSchema) [Low dataE dataDocs])
  | intr `elem` [IntrWiden, IntrNarrow] = do
      srcId <- lcRegisterSchema cfg srcSchema
      dstId <- lcRegisterSchema cfg dstSchema
      -- An owned value the plan moves here, or one nothing else names, is
      -- handed over, so its buffer can be reused; any other is read in place.
      own <- lcOwnership cfg dataE
      let owned = own == Owned && case readTransfer dataE of
            Just TMove -> True
            Just _ -> False
            Nothing -> True
      dataDocs' <- if owned
        then adaptOwnedElem cfg dataE dataDocs >>= keepOne cfg dataE
        else adaptReadElem cfg dataE dataDocs
      let bytewise = byteRun srcSchema && byteRun dstSchema
          value = IRawExpr (render (poolExpr dataDocs'))
          convert outType arms = setPoolExpr (lcPrintExpr cfg (IIntrinsicConvert (intr == IntrNarrow) bytewise owned srcId dstId outType arms value)) dataDocs'
      case typeFof origExpr of
        tryT@(VariantF (FV _ cv) _ arms)
          | intr == IntrNarrow
          , Just okTag <- armTagOf BT.tryOkCtor arms
          , Just errTag <- armTagOf BT.tryErrCtor arms
          , Just [payloadT] <- lookup BT.tryOkCtor arms -> do
              ty <- nominalTypeDoc cfg tryT cv
              outType <- lcTypeOf cfg payloadT
              let (okArm, errArm) = lcTryArms cfg (renderIType <$> outType)
                    (\v -> lcVariantLit cfg ty BT.tryOkCtor okTag [v])
                    (\m -> lcVariantLit cfg ty BT.tryErrCtor errTag [m])
              return (convert outType (Just (IRawExpr (render okArm), IRawExpr (render errArm))))
        t -> (`convert` Nothing) <$> lcTypeOf cfg t
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrRead (SlotSchema schema) [Low _ strDocs]) = do
  sid <- lcRegisterSchema cfg schema
  -- Same rationale as IntrLoad above: @read returns bare `T` now,
  -- pass the resolved type so `_mlc_read<T>` gets its template arg.
  innerType <- lcTypeOf cfg (typeFof origExpr)
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicRead sid innerType (IRawExpr (render (poolExpr strDocs))))) strDocs)
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrConform (SlotSchema schema) [Low _ dataDocs]) = do
  sid <- lcRegisterSchema cfg schema
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicConform sid (IRawExpr (render (poolExpr dataDocs))))) dataDocs)
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrUnpack (SlotSchema schema) [Low _ bytesDocs]) = do
  sid <- lcRegisterSchema cfg schema
  innerType <- lcTypeOf cfg (typeFof origExpr)
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicUnpack sid innerType (IRawExpr (render (poolExpr bytesDocs))))) bytesDocs)
-- @open: every handle kind opens with the schema its file stores, which
-- the runtime checks the file against (an OStream writes it instead).
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrOpen maySchema [Low _ pathDocs]) = do
  let unwrapHead (AppF (VarF (FV v _)) _) = Just v
      unwrapHead (VarF (FV v _)) = Just v
      unwrapHead _ = Nothing
  let headVar = unwrapHead (typeFof origExpr)
      rawPath = IRawExpr (render (poolExpr pathDocs))
      openTyped mkExpr what = do
        schemaText <- case maySchema of
          SlotSchema s -> return s
          _ -> error ("@open :: " ++ what ++ " a -- schema not synthesized (Serialize.hs bug)")
        sid <- lcRegisterSchema cfg schemaText
        return (clearDerived pathDocs) { poolExpr = lcPrintExpr cfg (mkExpr sid rawPath) }
  case headVar of
    Just v | v == BT.ostreamVar -> openTyped IIntrinsicOpenOStream "OStream"
    Just v | v == BT.istreamVar -> openTyped IIntrinsicOpenIStream "IStream"
    Just v | v == BT.ifileVar -> openTyped IIntrinsicOpenIFile "IFile"
    Just (TV t) ->
      error $ "@open: result type must be IFile/IStream/OStream, got " <> T.unpack t
    Nothing ->
      error "@open: unsupported handle type"
-- @close: a Str-path arg (marked by Serialize.hs) unlinks a registered temp
-- file; a handle arg closes the stream/file handle.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrClose maySchema [Low _ handleDocs]) =
  let raw = IRawExpr (render (poolExpr handleDocs))
      node | maySchema == SlotCloseTmp = IIntrinsicUnlinkTemp raw
           | otherwise                                 = IIntrinsicClose raw
  in return $ (clearDerived handleDocs) { poolExpr = lcPrintExpr cfg node }
-- A constructor-pattern tag test. No schema and no runtime call: the whole
-- operation is a comparison in the target language. The arm arrives as a
-- literal name, so the subject's own type decides how to ask -- an enum
-- compares values, because for an argument-free constructor the value IS
-- the tag, while a variant must test the discriminant without touching the
-- payload. See the note on 'IntrTagTest' for why this is a tag test rather
-- than an equality.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrTagTest _ [Low subjectE subjectDocs, Low (StrN _ n) _]) =
  case typeFof subjectE of
    t@(VariantF (FV _ cv) _ arms) -> do
      ty <- nominalTypeDoc cfg t cv
      return $ mergePoolDocs
        (const (lcVariantTagTest cfg ty n (armIndex n (map fst arms)) (poolExpr subjectDocs)))
        [subjectDocs]
    t@(EnumF (FV _ cv) _ names) -> do
      ty <- nominalTypeDoc cfg t cv
      return $ mergePoolDocs
        (const (lcEnumTagTest cfg ty names n (enumArmTag n names)
                  (poolExpr subjectDocs)))
        [subjectDocs]
    t -> error $ "tag test on a type that is not a `data`: " <> show (pretty t)
-- Reading one field out of a value whose arm a guarding tag test has already
-- established. Emitted only under that guard, and with no surface spelling.
lowerNativeExprRaw cfg origE (IntrinsicN_ _ IntrCtorField _ [Low subjectE subjectDocs, Low (StrN _ n) _, Low (IntN _ i) _]) =
  case typeFof subjectE of
    t@(VariantF (FV _ cv) _ arms) -> do
      ty <- nominalTypeDoc cfg t cv
      let how = projectionRead (lcLendable cfg) origE
      return $ mergePoolDocs
        (const (lcCtorField cfg how ty n (armIndex n (map fst arms)) (fromIntegral i) (poolExpr subjectDocs)))
        [subjectDocs]
    t -> error $ "constructor field projection on a non-variant: " <> show (pretty t)
-- A list pattern's length test and element read. Like the tag test, each is
-- written in the target language with no runtime call.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrListLenTest _ [Low _ subjectDocs, Low (IntN _ n) _]) =
  return $ mergePoolDocs
    (const (lcListLenTest cfg (poolExpr subjectDocs) (fromIntegral n)))
    [subjectDocs]
lowerNativeExprRaw cfg origE (IntrinsicN_ _ IntrListElem _ [Low _ subjectDocs, Low (IntN _ i) _]) =
  return $ mergePoolDocs
    (const (lcListElem cfg (projectionRead (lcLendable cfg) origE) (poolExpr subjectDocs) (fromIntegral i)))
    [subjectDocs]
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrFSchema _ [Low _ pathDocs]) =
  return $ (clearDerived pathDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicFSchema (IRawExpr (render (poolExpr pathDocs))))
    }
-- @flen: handle -> Int element count. No schema needed; the runtime
-- returns a raw integer.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrFLength _ [Low _ handleDocs]) =
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicFLength (IRawExpr (render (poolExpr handleDocs))))
    }
-- @next: IStream handle -> <IO> [a]. The wrapper deserialises the
-- materialised voidstar payload into a typed list of the result.
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrNext (SlotSchema schema) [Low _ handleDocs]) = do
  sid <- lcRegisterSchema cfg schema
  resultType <- lcTypeOf cfg (typeFof origExpr)
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicNext sid resultType
          (IRawExpr (render (poolExpr handleDocs))))
    }
-- @streamLayout: IFile handle -> <IO> [(U64,U64,U64)]. The wrapper
-- deserialises the materialised voidstar layout into a typed list of
-- triples.
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrStreamLayout (SlotSchema schema) [Low _ handleDocs]) = do
  sid <- lcRegisterSchema cfg schema
  resultType <- lcTypeOf cfg (typeFof origExpr)
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicStreamLayout sid resultType
          (IRawExpr (render (poolExpr handleDocs))))
    }
-- @stream: derive an IStream handle from an IFile. The runtime opens
-- a fresh slot bound to the same path.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrStream _ [Low _ handleDocs]) =
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicStream (IRawExpr (render (poolExpr handleDocs))))
    }
-- @write: emit one sub-packet of the [a] value to the OStream handle.
-- Source order is (level, handle, value); IIntrinsicWrite keeps
-- (level, value, handle) to match the C ABI `mlc_write(level, handle,
-- voidstar)` and the pool's `_mlc_write(schema, level, value, handle)`
-- helper.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ intr (SlotSchema schema)
                                  [Low _ levelDocs, Low _ handleDocs, Low valueE valueDocs])
  | isWrite intr = do
  sid <- lcRegisterSchema cfg schema
  -- The written value is only read, through a 'ToVoidstar' (&T) sink (see
  -- @hash above). level and handle are not value sinks.
  valueDocs' <- adaptReadElem cfg valueE valueDocs
  let allDocs = [levelDocs, handleDocs, valueDocs']
      raw d = IRawExpr (render (poolExpr d))
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicWrite (intr == IntrSinkWrite) sid (raw levelDocs) (raw valueDocs') (raw handleDocs))
    , poolPriorExprs = concatMap poolPriorExprs allDocs
    , poolPriorLines = concatMap poolPriorLines allDocs
    , poolCompleteManifolds = concatMap poolCompleteManifolds allDocs
    }
-- @append: open an existing stream file for append, returning a fresh
-- OStream handle.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrAppend (SlotSchema schema) [Low _ pathDocs]) = do
  sid <- lcRegisterSchema cfg schema
  return $ (clearDerived pathDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicAppend sid (IRawExpr (render (poolExpr pathDocs))))
    }
-- @concat: byte-level concat of N stream files into one.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrConcat _ [Low _ pathsDocs, Low _ destDocs]) =
  let allDocs = [pathsDocs, destDocs]
      raw d = IRawExpr (render (poolExpr d))
   in return $ (clearDerived pathsDocs)
        { poolExpr = lcPrintExpr cfg
            (IIntrinsicConcat (raw pathsDocs) (raw destDocs))
        , poolPriorExprs = concatMap poolPriorExprs allDocs
        , poolPriorLines = concatMap poolPriorLines allDocs
        , poolCompleteManifolds = concatMap poolCompleteManifolds allDocs
        }
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrChannel (SlotSchema schema) []) = do
  sid <- lcRegisterSchema cfg schema
  return $ defaultValue {poolExpr = lcPrintExpr cfg (IIntrinsicChannel sid)}
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrSpawn (SlotSchema schema) [Low _ handleDocs, Low _ fnDocs]) = do
  sid <- lcRegisterSchema cfg schema
  let raw d = IRawExpr (render (poolExpr d))
  return $ mergePoolDocs (const $ lcPrintExpr cfg (IIntrinsicSpawn sid (raw handleDocs) (raw fnDocs))) [handleDocs, fnDocs]
-- @mapoptional: the function applied to the optional's value, if it has one,
-- in the same per-language null test that lifts a packer through an optional.
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrMapOptional _ [Low _ fnDocs, Low optE optDocs]) = do
  idx <- lcNewIndex cfg
  resultType <- lcTypeOf cfg (typeFof origExpr)
  let innerTf = case typeFof optE of
        OptionalF a -> a
        t -> t
  unwrapType <- lcTypeOf cfg innerTf
  let v' = render $ (helperVar cfg) idx
      uVar = lcLocalPrefix cfg <> "u" <> T.pack (show idx)
      arg = lcSourcedArg cfg ClosureArg Owned (typeMof innerTf) (pretty uVar)
      call = IRawExpr (render (lcApplyClosure cfg (poolExpr fnDocs) [arg]))
      ifStmt = IIfNotNull v' resultType (IRawExpr (render (poolExpr optDocs))) uVar unwrapType [] call
      merged = mergePoolDocs (const (pretty v')) [fnDocs, optDocs]
  return $ merged {poolPriorLines = poolPriorLines merged ++ [lcPrintStmt cfg ifStmt]}
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrSettle _ [Low _ handleDocs]) =
  return $ (setPoolExpr (lcPrintExpr cfg (IIntrinsicSettle (IRawExpr (render (poolExpr handleDocs))))) handleDocs)
-- @flush: force any buffered elements out as a sub-packet.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrFlush _ [Low _ handleDocs]) =
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicFlush (IRawExpr (render (poolExpr handleDocs))))
    }
-- @tell: nullary; read the @stdout stream's element_count.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrTell _ []) =
  return $ defaultValue { poolExpr = lcPrintExpr cfg IIntrinsicTell }
-- @tmpfile: nullary; create + register a temp file, return its path.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrTmpfile _ []) =
  return $ defaultValue { poolExpr = lcPrintExpr cfg IIntrinsicTmpfile }
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ intr (SlotSchema schema) [Low _ fnDocs])
  | intr `elem` [IntrGather, IntrGatherNative] = do
      sid <- lcRegisterSchema cfg schema
      listType <- lcTypeOf cfg (typeFof origExpr)
      let call = IIntrinsicGather (intr == IntrGatherNative) sid listType (IRawExpr (render (poolExpr fnDocs)))
      return $ (setPoolExpr (lcPrintExpr cfg call) fnDocs)
lowerNativeExprRaw cfg _ (IntrinsicN_ _ intr (SlotSchema schema) [Low _ handleDocs, Low valueE valueDocs])
  | intr `elem` [IntrGatherPut, IntrGatherPutNative] = do
      sid <- lcRegisterSchema cfg schema
      let native = intr == IntrGatherPutNative
      valueDocs' <- if native then adaptOwnedElem cfg valueE valueDocs else adaptReadElem cfg valueE valueDocs
      let raw d = IRawExpr (render (poolExpr d))
          putExpr
            | native = IIntrinsicGatherPut sid (raw handleDocs) (raw valueDocs')
            | otherwise = IIntrinsicWrite True sid (IIntLit Nothing 0) (raw valueDocs') (raw handleDocs)
      return $ mergePoolDocs (const $ lcPrintExpr cfg putExpr) [handleDocs, valueDocs']
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ intr mschema [Low iniE iniDocs, Low stepE stepDocs, Low combE combDocs, Low _ fnDocs])
  | intr `elem` [IntrFold, IntrFoldFile] = do
      msid <- traverse (lcRegisterSchema cfg) (slotSchema mschema)
      accType <- lcTypeOf cfg (typeFof origExpr)
      batchType <- stepBatchType cfg stepE
      iniDocs' <- adaptReadElem cfg iniE iniDocs
      let raw d = IRawExpr (render (poolExpr d))
          step = IRawExpr (render (lcFoldStep cfg (foldFn cfg stepE) (poolExpr stepDocs)))
          comb = IRawExpr (render (lcFoldCombine cfg (foldFn cfg combE) (poolExpr combDocs)))
          call = IIntrinsicFold (intr == IntrFoldFile) msid accType batchType (raw iniDocs') step comb (raw fnDocs)
      return $ mergePoolDocs (const $ lcPrintExpr cfg call) [iniDocs', stepDocs, combDocs, fnDocs]
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrFoldPut mschema [Low stepE stepDocs, Low _ handleDocs, Low batchE batchDocs]) = do
  msid <- traverse (lcRegisterSchema cfg) (slotSchema mschema)
  accType <- case typeFof stepE of
    FunF [b, _] _ -> lcTypeOf cfg b
    _ -> return Nothing
  batchType <- stepBatchType cfg stepE
  batchDocs' <- adaptReadElem cfg batchE batchDocs
  let raw d = IRawExpr (render (poolExpr d))
      step = IRawExpr (render (lcFoldStep cfg (foldFn cfg stepE) (poolExpr stepDocs)))
      putExpr = IIntrinsicFoldPut msid accType batchType step (raw handleDocs) (raw batchDocs')
  return $ mergePoolDocs (const $ lcPrintExpr cfg putExpr) [stepDocs, handleDocs, batchDocs']
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrReplay (SlotSchema schema)
                                  [Low handleE handleDocs, Low _ fnDocs]) = do
  sid <- lcRegisterSchema cfg schema
  elemType <- case typeFof handleE of
    AppF _ (tyArgs -> e : _) -> lcTypeOf cfg e
    _ -> return Nothing
  let raw d = IRawExpr (render (poolExpr d))
      replayExpr = IIntrinsicReplay False sid elemType (raw handleDocs) (raw fnDocs)
  return $ mergePoolDocs (const $ lcPrintExpr cfg replayExpr) [handleDocs, fnDocs]
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ intr _ [Low _ msgDocs]) | isThrowIntrinsic intr = do
  resultType <- lcTypeOf cfg (typeFof origExpr)
  return $ (clearDerived msgDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicThrow resultType (IRawExpr (render (poolExpr msgDocs))))
    }
-- @try: Serialize.hs::thunkifyForTry has already forced the body into a
-- DoBlockN thunk, so poolExpr is a no-arg callable (often a bound helper
-- name). The Ok and Err arms are built here rather than in the runtime
-- helper because a `Try` may be mapped to a native type or left for the
-- compiler to generate, and only 'lcVariantLit' knows which.
lowerNativeExprRaw cfg _ (IntrinsicN_ t IntrTry _ [Low bodyE bodyDocs])
  | tryT@(VariantF (FV _ cv) _ arms) <- t
  , Just okTag <- armTagOf BT.tryOkCtor arms
  , Just errTag <- armTagOf BT.tryErrCtor arms = do
      ty <- nominalTypeDoc cfg tryT cv
      okT <- case lookup BT.tryOkCtor arms of
        Just [payloadT] -> fmap renderIType <$> lcTypeOf cfg payloadT
        _ -> return Nothing
      let inline = case bodyE of
            DoBlockN {} -> poolThunk bodyDocs
            _ -> Nothing
      -- a suspension a local holds is lent, as it may be run again
      held <- adaptReadElem cfg bodyE bodyDocs
      let body
            | isJust (varIndex bodyE), lcLendPart cfg (typeFof bodyE) = "&" <> parens (poolExpr held)
            | otherwise = poolExpr bodyDocs
      return $ (clearDerived bodyDocs)
        { poolExpr = lcMakeTry cfg inline body okT
            (\v -> lcVariantLit cfg ty BT.tryOkCtor okTag [v])
            (\m -> lcVariantLit cfg ty BT.tryErrCtor errTag [m])
        }
  | otherwise =
      error $ "@try result is not a Try variant: " <> show (pretty t)
-- @stdin / @stdout / @stderr: nullary intrinsics. The runtime enforces
-- singleton opens per stdio kind; codegen just emits the call with the
-- element schema.
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrStdin (SlotSchema schema) []) = do
  sid <- lcRegisterSchema cfg schema
  return $ defaultValue
    { poolExpr = lcPrintExpr cfg (IIntrinsicStdin sid) }
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrStdout (SlotSchema schema) []) = do
  sid <- lcRegisterSchema cfg schema
  return $ defaultValue
    { poolExpr = lcPrintExpr cfg (IIntrinsicStdout sid) }
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrStderr (SlotSchema schema) []) = do
  sid <- lcRegisterSchema cfg schema
  return $ defaultValue
    { poolExpr = lcPrintExpr cfg (IIntrinsicStderr sid) }
-- @ifile_walk: unified IFile pattern walker.
-- Args: [pathDocs, handleDocs, runtimeArg0, runtimeArg1, ...].
-- Express.hs assembles the path string and runtime args according to
-- the walk-step chain; we forward them to the per-language wrapper.
-- The schema slot from Serialize.hs carries the result type's
-- schema so the wrapper can convert the returned voidstar via
-- from_voidstar<T>.
lowerNativeExprRaw cfg origExpr (IntrinsicN_ _ IntrIFileWalk (SlotSchema schema) (Low _ pathDocs : Low _ handleDocs : runtimeLows)) = do
  sid <- lcRegisterSchema cfg schema
  resultType <- lcTypeOf cfg (typeFof origExpr)
  let runtimeDocs = map lowDocs runtimeLows
      allDocs = pathDocs : handleDocs : runtimeDocs
      raw d = IRawExpr (render (poolExpr d))
  return $ (clearDerived handleDocs)
    { poolExpr = lcPrintExpr cfg
        (IIntrinsicIFileWalk sid resultType
          (raw pathDocs)
          (raw handleDocs)
          (map raw runtimeDocs))
    , poolPriorExprs = concatMap poolPriorExprs allDocs
    , poolPriorLines = concatMap poolPriorLines allDocs
    , poolCompleteManifolds = concatMap poolCompleteManifolds allDocs
    }
lowerNativeExprRaw cfg _ (IntrinsicN_ _ IntrWireByte _ [Low subjectE subjectDocs]) =
  case typeFof subjectE of
    t@(EnumF (FV _ cv) _ names) -> do
      ty <- nominalTypeDoc cfg t cv
      return $ mergePoolDocs (const (lcEnumWireByte cfg ty names (poolExpr subjectDocs))) [subjectDocs]
    t -> error $ "wire byte of a type that is not an enumeration: " <> show (pretty t)
lowerNativeExprRaw _ _ (IntrinsicN_ _ intr _ _) =
  error $ "Runtime intrinsic @" <> show intr <> " reached code generation without schema"
-- Lift a source function through an Optional. Mirrors how
-- expandDeserialize's SerialPack arm wraps an inner deserialization
-- with a packer call, but at the NativeExpr level: the inner
-- expression evaluates to optional<wireT> (e.g. the wire form returned
-- by @load), and we produce optional<userT> by applying `src` to the
-- inner value when present.
-- A native tail loop: its locals start from their initializers (owned
-- copies of the manifold's read-only parameters) and a base leaf is the
-- loop's native value, an owned sink like any returned value.
lowerNativeExprRaw cfg _ (LoopN_ t slots starts body) = do
  let slot = LoopSlotLocal slots (map fst starts)
  starts' <- mapM (\(i, Low oe d) -> (,) i . Just <$> loopBorrowOr cfg i slot oe d (adaptOwnedElem cfg oe d >>= keepOne cfg oe)) starts
  let keepBase (Low ob d) = adaptOwnedElem cfg ob d >>= \d' -> (\v -> (setPoolExpr (v) d')) <$> lcKeepSlot cfg slots ob (poolExpr d')
  body' <- adaptLoopBodyOwned cfg slot keepBase (runIdentity . foldNativeExprM serialVarsOf) body
  lcMakeLoop cfg (LoopResultNative t) slots starts' body'
lowerNativeExprRaw cfg origExpr (MapOptionalN_ _ wireTf src (Low _ innerDocs)) = do
  idx <- lcNewIndex cfg
  -- Result type: optional<userT>. origExpr's TypeF is the outer
  -- optional in user-facing form.
  resultType <- lcTypeOf cfg (typeFof origExpr)
  -- Unwrap type: the wire-form inner (what the inner expression's
  -- optional dereferences to).
  unwrapType <- lcTypeOf cfg wireTf
  let v' = render $ (helperVar cfg) idx
      uVar = lcLocalPrefix cfg <> "u" <> T.pack (show idx)
      packerCall = ICall (render (lcSrcName cfg src)) Nothing [[IVar uVar]]
      ifStmt = IIfNotNull v' resultType (IRawExpr (render (poolExpr innerDocs))) uVar unwrapType [] packerCall
  return $ innerDocs
    { poolPriorLines = poolPriorLines innerDocs ++ [lcPrintStmt cfg ifStmt]
    , poolExpr = pretty v'
    }

-- @replay of a packed element: each frame is decoded in its wire form and
-- finished as a received argument is, then given to the function.
lowerNativeExprRaw cfg _ (WireToNativeN_ _ s IntrReplay schema [Low _ handleDocs, Low fnE fnDocs]) = do
  sid <- lcRegisterSchema cfg schema
  rawElem <- case s of
    SerialList _ _ _ _ se -> lcRawDeserialAstType cfg se
    _ -> error "morloc bug: a @replay frame is not a list"
  rawList <- lcRawDeserialAstType cfg s
  idx <- lcNewIndex cfg
  fnIdx <- lcNewIndex cfg
  let w = (helperVar cfg) idx
      fnVar = render ((helperVar cfg) fnIdx)
  (x, stmts) <- wireToNative cfg w s
  let batchTf = case typeFof fnE of
        FunF [b] _ -> b
        t -> error ("morloc bug: a @replay function of type " <> show t)
      arg = lcSourcedArg cfg ClosureArg Owned (typeMof batchTf) (lcPrintExpr cfg x)
      body = lcApplyClosure cfg (pretty fnVar) [arg]
      bindFn = lcPrintStmt cfg (IAssign fnVar Nothing (IRawExpr (render (poolExpr fnDocs))))
  (hoisted, callback) <- lcMakeCallback cfg w rawList (map (lcPrintStmt cfg) stmts) body
  let raw d = IRawExpr (render (poolExpr d))
      replayExpr = IIntrinsicReplay True sid rawElem (raw handleDocs) (IRawExpr (render callback))
      merged = mergePoolDocs (const $ lcPrintExpr cfg replayExpr) [handleDocs, fnDocs]
  return $ merged {poolPriorLines = poolPriorLines merged ++ [bindFn] ++ hoisted}
-- A decoding intrinsic, its value decoded into the form a received argument
-- is decoded into and given its native form the same way.
lowerNativeExprRaw cfg _ (WireToNativeN_ _ s intr schema argLows) = do
  let argDocs = map lowDocs argLows
  sid <- lcRegisterSchema cfg schema
  rawType <- lcRawDeserialAstType cfg s
  let arg d = IRawExpr (render (poolExpr d))
  call <- case (intr, argDocs) of
    (IntrLoad, [p]) -> return $ IIntrinsicLoad sid rawType (arg p)
    (IntrRead, [x]) -> return $ IIntrinsicRead sid rawType (arg x)
    (IntrUnpack, [x]) -> return $ IIntrinsicUnpack sid rawType (arg x)
    (IntrNext, [h]) -> return $ IIntrinsicNext sid rawType (arg h)
    (IntrGather, [f]) -> return $ IIntrinsicGather False sid rawType (arg f)
    (IntrIFileWalk, path : h : bounds) -> return $ IIntrinsicIFileWalk sid rawType (arg path) (arg h) (map arg bounds)
    _ -> error ("morloc bug: WireToNativeN over " <> show intr)
  idx <- lcNewIndex cfg
  let v = (helperVar cfg) idx
  (x, stmts) <- wireToNative cfg v s
  let merged = mergePoolDocs (const "") argDocs
  return $ merged
    { poolPriorLines = poolPriorLines merged
        ++ map (lcPrintStmt cfg) (IAssign (render v) rawType call : stmts)
    , poolExpr = lcPrintExpr cfg x
    }

-- A native value as its wire form, as a sent argument is, for a runtime
-- intrinsic that writes it.
lowerNativeExprRaw cfg _ (NativeToWireN_ _ s (Low inner innerDocs)) = do
  let local = isJust (varIndex inner)
  docs <- (if local then adaptReadElem else adaptOwnedElem) cfg inner innerDocs
  (v, binding) <-
    if local
      then return (poolExpr docs, [])
      else do
        idx <- lcNewIndex cfg
        let h = helperVar cfg idx
        return (h, [IAssign (render h) Nothing (IRawExpr (render (poolExpr docs)))])
  (stmts, x) <- nativeToWire cfg WireRead v s
  let wire = lcPrintExpr cfg x
      -- the local the wire form was built in is read here only
      built = case x of
        IVar _ -> fromMaybe wire (lcMoveRead cfg TMove wire)
        _ -> wire
  return $ docs
    { poolPriorLines = poolPriorLines docs ++ map (lcPrintStmt cfg) (binding ++ stmts)
    , poolExpr = built
    }

{- | Lower a serial manifold to PoolDocs.
Replaces translateManifold from Common.hs for serial manifolds.
-}
lowerSerialManifold ::
  (Monad m) =>
  LowerConfig m ->
  SerialManifold ->
  SerialManifold_ LowS ->
  m PoolDocs
lowerSerialManifold cfg (SerialManifold _ _ _ _ body) (SerialManifold_ m _ form headForm e) =
  lowerManifold cfg m Nothing form (Just headForm) (typeMof body) (serialReturnsLocal body) (lowDocs e)

{- | Lower a native manifold to PoolDocs.
Replaces translateManifold from Common.hs for native manifolds.
-}
lowerNativeManifold ::
  (Monad m) =>
  LowerConfig m ->
  NativeManifold ->
  NativeManifold_ LowN ->
  m PoolDocs
lowerNativeManifold cfg (NativeManifoldM _ _ _ _ body) (NativeManifold_ m _ md form e) =
  lowerManifold cfg m (Just md) form Nothing (typeMof body) (nativeReturnsLocal body) (lowDocs e)

-- | Whether a serial body's value is a local of its own, past returns and
-- lets: a serial let's local, or the local a let of a serialized value
-- binds its body's value to.
serialReturnsLocal :: SerialExpr -> Bool
serialReturnsLocal e = case e of
  LetVarS _ _ -> True
  ReturnS x -> serialReturnsLocal x
  LoopS {} -> True
  CacheBodyS {} -> True
  SerialLetS _ (SerializeS _ _) _ -> True
  SerialLetS _ _ b -> serialReturnsLocal b
  NativeLetBS _ _ _ b -> serialReturnsLocal b
  _ -> False

-- | Whether a native body's value is a local of its own held by value,
-- past returns and lets: a let bound neither by reference (OWN-6) nor to a
-- value lent or owned (OWN-8, OWN-10), or the local a let of a serialized
-- value or of a call's result binds its body's value to.
nativeReturnsLocal :: NativeExpr -> Bool
nativeReturnsLocal = go Map.empty
  where
    go binds e = case e of
      LetVarON _ j _ _ -> maybe False ownsValue (Map.lookup j binds)
      ReturnN x -> go binds x
      NativeLetBN j bd _ b -> go (Map.insert j bd binds) b
      SerialLetN _ (SerializeS _ _) _ -> True
      SerialLetN _ rhs b
        | isCallResult rhs -> True
        | otherwise -> go binds b
      _ -> False
    ownsValue bd = case bd of
      Bind LetBorrow -> False
      Bind (LetLent {}) -> False
      _ -> True

-- | The manifold's def takes every argument of its form and returns its
-- body's value, whose type is the given 'TypeM' (a closure type when the
-- body is a function value). A closure form is then applied to its context
-- arguments to produce the closure value the surrounding expression uses.
lowerManifold ::
  (Monad m, HasTypeM t) =>
  LowerConfig m ->
  Int ->
  Maybe Modes ->
  ManifoldForm (Or TypeS TypeF) t ->
  Maybe HeadManifoldForm ->
  TypeM ->
  Bool ->
  PoolDocs ->
  m PoolDocs
lowerManifold cfg m md form headForm bodyType returnsLocal bodyPool = do
  let PoolDocs completeManifolds bodyExpr priorLines priorExprs retFlag _ _ _ = bodyPool
  returnedExpr <- lcLentReturn cfg m md (poolLent bodyPool) bodyExpr
  framed <- lcFrameReturn cfg m md bodyType returnsLocal returnedExpr
  -- Apply the return at the manifold boundary if a nested ReturnS_/ReturnN_
  -- set the return flag. Deferring it to here lets intermediate handlers
  -- (notably the serialize-let-wrap that rebinds the body expression to a
  -- temp before emitting a release call) keep poolExpr as a value rather
  -- than a return statement.
  let body = case (retFlag, framed) of
        (True, Just ret) -> ret
        (True, Nothing) -> lcReturn cfg returnedExpr
        (False, Nothing) -> bodyExpr
        (False, Just _) -> error $ "EMIT-3: manifold " <> show m <> " records its call but its body has no return"
      args = typeMofForm form
      mname = lcManifoldName cfg m
  maybeNewManifold <- lcMakeFunction cfg m md mname args bodyType priorLines body headForm (isClosureForm form)
  (callLent, call) <- case form of
        (ManifoldPass _) -> do
          -- An unapplied manifold's callable signature is its whole type:
          -- every parameter is still to come.
          let sigType = Function [t | Arg _ t <- args] bodyType
          sig <- lcClosureSig cfg sigType
          (,) False <$> lcMakePass cfg m sig sigType mname args
        -- Wrap each manifold-call argument through lcSourcedArg (identity for
        -- most languages; the Rust member adapts each native arg to the callee's
        -- convention by ownership, so an already-borrowed arg passes as `&T` and
        -- an owned one is borrowed to `&T` -- never a double reference).
        (ManifoldFull rs) -> do
          -- A non-Native (serialized) argument is an owned deserialized value.
          let callArgs =
                [ case t of
                    Native _ -> (lcContextOwnership cfg t o, t, fromMaybe ((argName cfg) a) (lcMoveRead cfg o ((argName cfg) a)))
                    _ -> (Owned, t, (argName cfg) a)
                | (a@(Arg _ t), o) <- contextTransfers md (typeMofRs rs)
                ]
          twin <- lcTwinCall cfg m [CallContext t o | (Arg _ t, o) <- contextTransfers md (typeMofRs rs)]
          probe <- lcFormProbe cfg m [CallContext t o | (Arg _ t, o) <- contextTransfers md (typeMofRs rs)]
          let site = maybe ManifoldArg (const TwinArg) twin m
              as = [lcSourcedArg cfg (site j) own t x | (j, (own, t, x)) <- indexed callArgs]
          lent <- isLent <$> lcCallResult cfg m (maybe FormRef (const FormByValue) twin)
          return (lent, probe as (fromMaybe mname twin <> tupled as))
        (ManifoldPart rs vs) -> do
          -- The closure's callable signature is result(bound...) -- only the
          -- REMAINING parameters, never the captured context args. Build it
          -- from the bound args and the body's type.
          let sigType = Function [typeMof t | Arg _ t <- vs] bodyType
          sig <- lcClosureSig cfg sigType
          (,) False <$> lcMakeLambda cfg m sig sigType mname (contextTransfers md (typeMofRs rs)) [Arg i (typeMof t) | Arg i t <- vs]
  return . lentValue cfg callLent $
    PoolDocs
      { poolCompleteManifolds = completeManifolds <> maybeToList maybeNewManifold
      , poolExpr = call
      , poolPriorLines = []
      , poolPriorExprs = priorExprs
      , poolReturnFlag = False
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }

-- | A value lent or owned (OWN-8, OWN-10) is read owned, and kept as it is
-- for a read that holds it so.
lentValue :: LowerConfig m -> Bool -> PoolDocs -> PoolDocs
lentValue cfg lent d
  | lent = ((setPoolExpr (lcOwnLent cfg (poolExpr d)) d) {poolLent = Just (poolExpr d)})
  | otherwise = d

isLent :: ResultMode -> Bool
isLent ResultLent {} = True
isLent ResultOwned = False

-- | Each context argument of a manifold with its decision: a native
-- manifold's own, or unset where its pool decides none; a segment's root
-- keeps each (OWN-12).
contextTransfers :: HasCallStack => Maybe Modes -> [Arg TypeM] -> [(Arg TypeM, Transfer)]
contextTransfers md args = case md of
  Just (Modes _ _ _ os)
    | length os == length args -> zipSame args (map snd os)
    | otherwise -> error (T.unpack (render (compilerBugMsg callStack ("a native manifold has" <+> pretty (length os) <+> "context decisions for" <+> pretty (length args) <+> "context arguments" <> "; unreachable after validateDecided"))))
  Just ModesUnset -> [(a, TUnset) | a <- args]
  Nothing -> [(a, TKeep) | a <- args]

-- | Bundle all six fold callbacks into a single FoldWithManifoldM record.
defaultFoldRules ::
  (Monad m) =>
  LowerConfig m ->
  FoldWithManifoldM m PoolDocs PoolDocs LowS LowN (TypeS, PoolDocs) LowArg
defaultFoldRules cfg =
  FoldWithManifoldM
    { opFoldWithSerialManifoldM = lowerSerialManifold cfg
    , opFoldWithNativeManifoldM = lowerNativeManifold cfg
    , opFoldWithSerialExprM = lowerSerialExpr cfg
    , opFoldWithNativeExprM = lowerNativeExpr cfg
    , opFoldWithSerialArgM = \sr sa -> return $ case sa of
        SerialArgManifold_ x -> (typeSof sr, x)
        SerialArgExpr_ x -> (typeSof sr, lowDocs x)
    -- An argument is typed by the value it passes: a saturated manifold is
    -- called in place, so it passes its result; a closure passes a function
    -- of its bound arguments only ('typeFof' of a 'NativeManifold').
    , opFoldWithNativeArgM = \nr na -> return $ case (nr, na) of
        (NativeArgManifold nm, NativeArgManifold_ x) -> LowArg nr (typeMof (typeFof nm)) x
        (_, NativeArgManifold_ x) -> LowArg nr (typeMof nr) x
        (_, NativeArgExpr_ x) -> LowArg nr (typeMof nr) (lowDocs x)
    }

-- | Default serialization for languages without custom PoolDocs logic (Python, R).
defaultSerialize :: (Monad m) => LowerConfig m -> MDoc -> SerialAST -> m PoolDocs
defaultSerialize cfg v s = do
  (expr, stmts) <- expandSerialize cfg v s
  return $
    defaultValue
      { poolExpr = lcPrintExpr cfg expr
      , poolPriorLines = map (lcPrintStmt cfg) stmts
      }

-- | Default deserialization for languages without custom logic (Python, R).
defaultDeserialize :: (Monad m) => LowerConfig m -> MDoc -> SerialAST -> m (MDoc, [MDoc])
defaultDeserialize cfg v s = do
  (expr, stmts) <- expandDeserialize cfg v s
  return (lcPrintExpr cfg expr, map (lcPrintStmt cfg) stmts)

type IndexM = CMS.StateT IndexState Identity

-- | An argument-free constructor's wire tag: its position, or an
-- alphabet's symbol. A miss is a compiler bug, as for 'armIndex'.
enumArmTag :: Text -> EnumArms -> Int
enumArmTag n arms = case enumTagOf arms n of
  Just i -> i
  Nothing -> error ("compiler bug: no tag for constructor " <> show n)

-- | A constructor's position in its type's declaration order, which is a
-- payload-bearing type's wire tag.
--
-- The typechecker resolved this name against the type's own table before
-- codegen ran, so a miss is a compiler bug. Saying so beats returning a
-- past-the-end index, which is a tag no arm answers to and would surface as
-- a wrong branch rather than an error.
armIndex :: Text -> [Text] -> Int
armIndex n names = case elemIndex n names of
  Just i -> i
  Nothing -> error ("compiler bug: no tag for constructor " <> show n)

-- | Whether a schema is a run of bytes: a Str, or a list of an alphabet or
-- of U8, so a conversion between two such is one pass over the bytes.
byteRun :: WireSchema -> Bool
byteRun ws = case T.uncons (wsGeneral ws) of
  Just ('s', rest) -> T.null rest
  Just ('a', rest) -> rest == "u1" || T.isPrefixOf "A" rest
  _ -> False
