{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.BaseTypes
Description : Predefined base type names and constructors
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Smart constructors for the built-in morloc types (Unit, Int, Real, Bool, Str,
List, Tuple, etc.) as both 'TVar' names and 'TypeU' values. These correspond
to the types that are hardwired into the type system and have special
serialization\/deserialization support.
-}
module Morloc.BaseTypes
  ( integralClass
  , numericClass
  , unit
  , real
  , f32
  , f64
  , int
  , i8
  , i16
  , i32
  , i64
  , uint
  , u8
  , u16
  , u32
  , u64
  , bool
  , str
  , primTVar
  , primOfTVar
  , tuple
  , list
  , vector
  , matrix
  , tensor
  , table
  , arrowTable
  , isTableVar
  , record
  , ifileVar
  , istreamVar
  , ostreamVar
  , cellVar
  , collectVar
  , tryVar
  , tryOkCtor
  , tryErrCtor
  , tryU
  , isTryHead
  , doDiscardPrefix
  , doGuardPrefix
  , closeTmpUnlinkMarker
  , isIFileHead
  , mlcKindIFile
  , mlcKindIStream
  , mlcKindOStream
  , handleStorageType
  , handleStorageTypeF
  , patternChainVar
  , extractPatternMethod
  , patternChainGrammarVersion
  , unitU
  , realU
  , f32U
  , f64U
  , intU
  , i8U
  , i16U
  , i32U
  , i64U
  , uintU
  , u8U
  , u16U
  , u32U
  , u64U
  , boolU
  , strU
  , tableU
  , isTableU
  , tupleU
  , listU
  , effectU
  , optionalU
  , isIntegerBaseType
  , isRealBaseType
  ) where

import Data.Word (Word8)
import Morloc.Data.Text (Text, pretty)
import Morloc.CodeGenerator.Namespace (TypeF (..), TArg (..), FVar (..), CVar (..), Prim (..))
import Morloc.Namespace.Prim (ClassName (..), TVar (..))
import Morloc.Namespace.Type (Type (..), TypeU (..), emptyEffectSet)
import Prelude hiding (log)

-- | The classes whose rigid type variables admit literals when a signature is
-- checked as a contract: an integer literal inhabits @a@ under @Integral a@,
-- a real literal under @Numeric a@ (a subclass of @Integral@).
integralClass :: ClassName
integralClass = ClassName "Integral"

numericClass :: ClassName
numericClass = ClassName "Numeric"

unit :: TVar
unit = TV "Unit"

real :: TVar
real = TV "Real"

f32 :: TVar
f32 = TV "F32"

f64 :: TVar
f64 = TV "F64"

int :: TVar
int = TV "Int"

i8 :: TVar
i8 = TV "I8"

i16 :: TVar
i16 = TV "I16"

i32 :: TVar
i32 = TV "I32"

i64 :: TVar
i64 = TV "I64"

u8 :: TVar
u8 = TV "U8"

uint :: TVar
uint = TV "UInt"

u16 :: TVar
u16 = TV "U16"

u32 :: TVar
u32 = TV "U32"

u64 :: TVar
u64 = TV "U64"

bool :: TVar
bool = TV "Bool"

str :: TVar
str = TV "Str"

-- | The general type a primitive is.
primTVar :: Prim -> TVar
primTVar p = case p of
  PBool -> bool
  PStr -> str
  PReal -> real
  PF32 -> f32
  PF64 -> f64
  PInt -> int
  PI8 -> i8
  PI16 -> i16
  PI32 -> i32
  PI64 -> i64
  PUInt -> uint
  PU8 -> u8
  PU16 -> u16
  PU32 -> u32
  PU64 -> u64

-- | The primitive a general type name denotes, if any.
primOfTVar :: TVar -> Maybe Prim
primOfTVar v = lookup v [(primTVar p, p) | p <- [minBound .. maxBound]]

-- | Sentinel stored in an @close@ intrinsic's schema slot when its argument is
-- a @Str@ path rather than a stream handle. Codegen sees this marker and emits
-- the registered-temp-file unlink (mlc_unlink_tmp) instead of a handle close.
-- Not a real schema; only ever compared, never parsed.
closeTmpUnlinkMarker :: Text
closeTmpUnlinkMarker = "@close-unlink-tmp"

list :: TVar
list = TV "List"

tuple :: Int -> TVar
tuple k = TV $ "Tuple" <> pretty k

vector :: TVar
vector = TV "Vector"

matrix :: TVar
matrix = TV "Matrix"

tensor :: Int -> TVar
tensor k = TV $ "Tensor" <> pretty k

table :: TVar
table = TV "Table"

-- | The kindless Arrow-table name used while the bare table is developed
-- apart from the stdlib @table@ module. Dispatches exactly as @Table@.
arrowTable :: TVar
arrowTable = TV "ArrowTable"

-- | True for every general type name that lowers to the Arrow SHM path.
isTableVar :: TVar -> Bool
isTableVar v = v == table || v == arrowTable

record :: TVar
record = TV "Record"

-- | Handle-type sentinels for cross-pool stream handles. The morloc
-- type system treats them as parameterised newtypes; codegen routes
-- pattern access on these heads through the IFile walker (Express.hs)
-- and the @open kind-byte dispatch (Imperative.hs / Nexus.hs). The
-- 'mlcKind*' Word8 values must agree with morloc.h's MLC_KIND_*
-- defines and 'morloc-runtime-types::packet::MLC_KIND_*'.
ifileVar :: TVar
ifileVar = TV "IFile"

istreamVar :: TVar
istreamVar = TV "IStream"

ostreamVar :: TVar
ostreamVar = TV "OStream"

-- | @newtype Cell a = U64@, the handle a folding stream handler
-- accumulates behind. Parameterised for the same reason the stream
-- handles are: it is what forces a handler's init, step and combine to
-- agree on what is being accumulated. Unlike the stream handles it names
-- no on-disk storage, so it takes the identity branch of
-- 'handleStorageType'.
cellVar :: TVar
cellVar = TV "Cell"

-- | @newtype Collect a = Unit@, what a streaming command returns
-- (STRM-7). Produced only by the expansion of @collect and @stdout, and
-- erased to unit after typechecking.
collectVar :: TVar
collectVar = TV "Collect"

-- | @data Try e a = Err e | Ok a@, declared in the @internal@ stdlib module
-- and named here so the compiler can give fallible intrinsics a result type
-- and recognise one in the auto-require pass. Nothing about it is built in:
-- it is an ordinary sum type with no coercion rules and no dedicated wire
-- form, named the same way 'istreamVar' names @IStream@.
--
-- The constructor names travel as 'Text' because that is what 'IntrTagTest'
-- and 'IntrCtorField' take -- a constructor is checked against the
-- scrutinee's constructor table by name, not by term reference.
tryVar :: TVar
tryVar = TV "Try"

tryOkCtor :: Text
tryOkCtor = "Ok"

tryErrCtor :: Text
tryErrCtor = "Err"

-- | @Try e a@ as a 'TypeU'.
tryU :: TypeU -> TypeU -> TypeU
tryU e a = AppU (VarU tryVar) [e, a]

-- | True when a resolved type is headed by 'tryVar'. Callers must alias-
-- evaluate first: this inspects the head as given, so a @type@ synonym over
-- a @Try@ answers False until it has been expanded.
isTryHead :: Type -> Bool
isTryHead (AppT (VarT v) _) = v == tryVar
isTryHead (VarT v)          = v == tryVar
isTryHead _                 = False

-- | Prefix of the variable a bare (unbound) do-block statement is bound to.
--
-- @desugarDo@ mints @_do_<index>@ for a statement whose value nothing
-- consumes, and Treeify's renamer appends @\@<n>@ without disturbing the
-- prefix. The auto-require pass keys on it to find the statements whose
-- failure has nowhere to go, so the name is load-bearing rather than
-- cosmetic: renaming the generated variable silently disables fail-fast on
-- every bare statement in the language.
doDiscardPrefix :: Text
doDiscardPrefix = "_do_"

-- | The name prefix of the binding a refutable do-bind's pattern check is
-- evaluated for. Nothing reads it; it is evaluated for its throw, so it is
-- never moved or dropped.
doGuardPrefix :: Text
doGuardPrefix = "_guard_"

mlcKindIFile :: Word8
mlcKindIFile = 0

mlcKindIStream :: Word8
mlcKindIStream = 1

mlcKindOStream :: Word8
mlcKindOStream = 2

-- | The storage type of a handle target: the type that lives on the
-- wire / on disk under the handle. IFile is a single-value container
-- (like @Maybe a@ in Haskell); IStream and OStream are list-shaped
-- (like @List a@ -- a stream is a sequence of a-values).
--
-- Given a handle constructor's 'TVar' and its element type @a@:
--
--   * @IFile a@   -> @a@       (single value)
--   * @IStream a@ -> @[a]@     (list-shaped)
--   * @OStream a@ -> @[a]@     (list-shaped)
--   * anything else -> Nothing (not a handle)
--
-- This is the single source of truth for the "streams are list-shaped"
-- invariant. Every codegen path that emits an on-wire schema for a
-- handle operation (@open, @append, @stdin/out/err) computes the
-- storage type here and passes it to its type-to-SerialAST converter.
--
-- The runtime enforces the same invariant on the read side
-- (@reject_non_list_stream_schema@ in @morloc-runtime/stream/open.rs@).
handleStorageType :: TVar -> Type -> Maybe Type
handleStorageType v a
  | v == ostreamVar || v == istreamVar = Just (AppT (VarT list) [TyA a])
  | v == ifileVar                      = Just a
  | otherwise                          = Nothing

-- | 'TypeF' twin of 'handleStorageType'. Same rule, different type
-- representation. The 'CVar' slot on the synthesised list 'FVar' is
-- empty because the pool-side @makeSerialAST@ will resolve the
-- concrete language binding via the alias chain.
handleStorageTypeF :: TVar -> TypeF -> Maybe TypeF
handleStorageTypeF v a
  | v == ostreamVar || v == istreamVar =
      Just (AppF (VarF (FV list (CV ""))) [TyA a])
  | v == ifileVar = Just a
  | otherwise     = Nothing

-- | Names for the PatternAccessible typeclass and its canonical string
-- newtype. Instances of 'PatternAccessible w' provide
-- '__extract_pattern__ :: PatternChain (w a) b -> [?Int64] -> w a -> b',
-- which the compiler and runtime cooperate to dispatch pattern accessors
-- (.foo, .[i], .[s:e:p], .0, .(a, b), and chains) through.
patternChainVar :: TVar
patternChainVar = TV "PatternChain"


extractPatternMethod :: Text
extractPatternMethod = "__extract_pattern__"

-- | Grammar version for the canonical PatternChain string form. Bumped
-- for every backward-incompatible grammar change so out-of-tree
-- instances can pin against a compatible compiler.
patternChainGrammarVersion :: Int
patternChainGrammarVersion = 1

-- | True if @t@'s head (after peeling EffectT / AppT / OptionalT
-- wrappers) is the IFile sentinel. Used by Express.hs to route
-- pattern access on IFile-typed receivers through the runtime walker
-- rather than the generic Sliceable/Indexable dispatch, and by
-- Nexus.hs to detect IFile-returning intrinsics.
isIFileHead :: Type -> Bool
isIFileHead t = case peel t of
    VarT v -> v == ifileVar
    _      -> False
  where
    peel (EffectT _ inner) = peel inner
    peel (OptionalT inner) = peel inner
    peel (AppT h _)        = peel h
    peel other             = other

unitU :: TypeU
unitU = VarU $ TV "Unit"

realU :: TypeU
realU = VarU $ TV "Real"

f32U :: TypeU
f32U = VarU $ TV "F32"

f64U :: TypeU
f64U = VarU $ TV "F64"

intU :: TypeU
intU = VarU $ TV "Int"

i8U :: TypeU
i8U = VarU $ TV "I8"

i16U :: TypeU
i16U = VarU $ TV "I16"

i32U :: TypeU
i32U = VarU $ TV "I32"

i64U :: TypeU
i64U = VarU $ TV "I64"

u8U :: TypeU
u8U = VarU $ TV "U8"

uintU :: TypeU
uintU = VarU $ TV "UInt"

u16U :: TypeU
u16U = VarU $ TV "U16"

u32U :: TypeU
u32U = VarU $ TV "U32"

u64U :: TypeU
u64U = VarU $ TV "U64"

boolU :: TypeU
boolU = VarU $ TV "Bool"

strU :: TypeU
strU = VarU $ TV "Str"

tableU :: TypeU
tableU = VarU $ TV "Table"

-- | True for a bare general type that lowers to the Arrow SHM path.
isTableU :: TypeU -> Bool
isTableU (VarU v) = isTableVar v
isTableU _ = False

listU :: TypeU -> TypeU
listU t = AppU (VarU list) [t]

tupleU :: [TypeU] -> TypeU
tupleU ts = AppU (VarU $ tuple (length ts)) ts

effectU :: TypeU -> TypeU
effectU = EffectU emptyEffectSet

optionalU :: TypeU -> TypeU
optionalU = OptionalU

-- | True if `t` names one of the integer base types: Int / Int8..Int64 /
-- UInt / UInt8..UInt64. Used by the typechecker to allow integer literals
-- to inhabit any integer-family type when annotated (Haskell-style numeric
-- literal defaulting). Int8..Int64 and the unsigned variants are now
-- standalone base types (no longer aliases of Int/UInt) because their
-- wire representations differ; this predicate keeps them treated as a
-- coherent family for literal type-checking.
isIntegerBaseType :: TypeU -> Bool
isIntegerBaseType t = t `elem`
  [intU, i8U, i16U, i32U, i64U, uintU, u8U, u16U, u32U, u64U]

-- | True if `t` names one of the real-valued base types: Real / Float32 /
-- Float64. Counterpart to isIntegerBaseType for real literal defaulting.
isRealBaseType :: TypeU -> Bool
isRealBaseType t = t `elem` [realU, f32U, f64U]
