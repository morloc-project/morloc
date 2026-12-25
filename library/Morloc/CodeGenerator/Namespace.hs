{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Namespace
Description : Types and re-exports for the code generation pipeline
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Aggregates core namespace modules and defines code-generator-specific types:
'SerialManifold' (the serialization-annotated call tree), 'SerialAST'
(serialization plans), pool/nexus configuration records, and the 'Script'
output type. This is the prelude import for all codegen modules.
-}
module Morloc.CodeGenerator.Namespace
  ( module Morloc.Namespace.Prim
  , module Morloc.Namespace.Type
  , module Morloc.Namespace.Expr
  , module Morloc.Namespace.State

    -- ** Types used in final translations
  , TypeM (..)
  , TypeF (..)
  , declaredKey
  , typeFKey
  , argFKey
  , mapChildren
  , childrenOf
  , KArgF (..)
  , ArgF
  , kargType
  , TypeS (..)
  , FVar (..)

    -- ** Kinds of type arguments
    --
    -- The @$N@ index in a per-language form counts Type-kinded arguments
    -- only.
  , kindOfK

    -- ** Typeclasses
  , HasTypeF (..)
  , MayHaveTypeF (..)
  , HasTypeS (..)
  , HasTypeM (..)
  , typeMofRs
  , typeMofForm
  , Arg
  , ArgGeneral (..)
  , ManifoldForm (..)
  , HeadManifoldForm (..)
  , emittedId
  , ManifoldKind (..)
  , manifoldContext
  , manifoldBound
  , isClosureForm
  , ArgTypes (..)
  , argTypesToTypeM

    -- ** Manifold data types
  , ExecutableExpressionPool (..)
  , SrcOrigin (..)
  , srcOriginIndex
  , builtSrcCall
  , RemoteForm (..)
  , PolyHead (..)
  , PolyExpr (..)
  , MonoHead (..)
  , MonoExpr (..)
  , monoChildren
  , PoolCall (..)
  , MFunctor (..)
  , GateMap (..)
  , ManifoldMap (..)
  , NativeManifold (..)
  , Modes (..)
  , FormTag (..)
  , ParamMode (..)
  , ResultMode (..)
  , Slots (..)
  , CondMode (..)
  , CondLend (..)
  , LentLoop (..)
  , SlotMode (..)
  , SerialManifold (..)
  , SerialArg (..)
  , NativeArg (..)
  , SerialExpr (..)
  , NativeExpr (..)
  , IntrSlot (..)
  , typeofText
  , slotSchema
  , WireSchema
  , wsConcrete
  , wsGeneral
  , VarRead (..)
  , Transfer (..)
  , Holding (..)
  , ArgOwn (..)
  , CallForm (..)
  , CallArg (..)
  , Bind (..)
  , LetMode (..)
  , LentFrom (..)
  , Take (..)
  , ArmRelease (..)
  , TakeGroup (..)
  , LoopBody (..)
  , loopBodyBreaks
  , trimap
  , trimapM
  , firstContinue
  , renameSlot
  , loopBodyLeaves
  -- unrecursive types
  , FoldManifoldM (..)
  , SurroundManifoldM (..)
  , NativeManifold_ (..)
  , SerialManifold_ (..)
  , SerialArg_ (..)
  , NativeArg_ (..)
  , SerialExpr_ (..)
  , NativeExpr_ (..)
  , foldlSM
  , foldlNM
  , foldlSE
  , foldlNE
  , polySubExprs
  , mapPolySubExprs
  , mapPolySubExprsM
  , foldlSA
  , foldlNA

    -- ** Serialization AST
  , SerialAST (..)
  , ListForm (..)
  , RecId (..)
  , serialBinder
  , withBinder
  , rewriteSerial
  , Prim (..)
  , primIntRange
  , primIsInteger
  , primIsReal
  , traverseSerial
  , serialChildren
  , TypePacker (..)

    -- ** Simple fold over expressions
  , foldSerialManifoldM
  , foldNativeManifoldM
  , foldSerialExprM
  , foldNativeExprM
  , foldNativeArgM
  , foldSerialArgM

    -- ** Contextual fold over expressions
  , surroundFoldSerialManifoldM
  , surroundFoldNativeManifoldM
  , surroundFoldSerialExprM
  , surroundFoldNativeExprM
  , surroundFoldNativeArgM
  , surroundFoldSerialArgM

    -- ** fold withs
  , FoldWithManifoldM (..)
  , foldWithSerialManifoldM
  , foldWithNativeManifoldM
  , foldWithSerialArgM
  , foldWithNativeArgM
  , foldWithSerialExprM
  , foldWithNativeExprM

    -- ** arg magic
  , abimapM
  , abilistM
  , afirstM
  , asecondM
  , abilist
  , abimap
  , afirst
  , asecond
  , abiappendM
  , abiappend

    -- ** docstrings
  , CmdArg (..)
  , CmdDocSet (..)
  , RecDocSet (..)
  , AltDocSet (..)
  , AltArm (..)
  , ArgOptDocSet (..)
  , ArgFlagDocSet (..)
  , ArgPosDocSet (..)

    -- ** weird baby schemes
  , MonoidFold (..)
  , makeMonoidFoldDefault

    -- ** debug-trace codegen helpers
  , sanitizeManifoldName
  , renderSrcLocForDebug
  ) where

import Morloc.CodeGenerator.Nominal
import Morloc.CodeGenerator.SchemaText (WireSchema, wsConcrete, wsGeneral)
import Data.Foldable (toList)
import Control.Monad.Identity (Identity (..), runIdentity)
import Data.Functor.Const (Const (..))
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.Data.Doc
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.Namespace.Type hiding (Unification (..))
import Morloc.Namespace.TypeF
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Morloc.Data.Zip (zipPrefix)

-- | The key of an expanded or tied occurrence of a declared type (NOM-1):
-- its name and the arguments it carries, which are its native ones on both
-- sides of a crossing: a node that converts its own fields is unpacked as
-- its native type, and a record rebuilt field by field crosses as a tuple.
-- An anonymous record is not a declared type, and a declared type referred
-- to by name alone (an opaque 'VarF' or 'AppF') is not read as one.
declaredKey :: TypeF -> Maybe NomKey
declaredKey t = case typeFKey t of
  KNom k -> Just k
  _ -> Nothing

-- | A type as a key argument: morloc names, every expanded or tied
-- declared type its key, an anonymous record its fields.
typeFKey :: TypeF -> KeyType
typeFKey t = case t of
  UnkF (FV v _) -> KUnk v
  VarF (FV v _) -> KVar v
  FunF as r -> KFun (map typeFKey as) (typeFKey r)
  AppF h as -> KApp (typeFKey h) (map argFKey as)
  OptionalF x -> KOpt (typeFKey x)
  NamF o (FV v _) ps rs
    | v == anonRecordVar -> KAnon o [(k, typeFKey x) | (k, x) <- rs]
    | otherwise -> key v ps
  RecF (FV v _) ps -> key v ps
  EnumF (FV v _) ps _ -> key v ps
  VariantF (FV v _) ps _ -> key v ps
  where
    key v ps = KNom (NomKey v (map argFKey ps))

-- | An argument as a key argument.
argFKey :: ArgF -> KeyArg
argFKey (TyA t) = KTy (typeFKey t)
argFKey (KiA k) = KKind $ case k of
  NatLitK n -> KNat n
  StrLitK x -> KStr x
  VoidK x -> KVoid x
  RowK cols -> KRow [(c, typeFKey x) | (c, x) <- cols]

-- | A kind argument as a type-level term; a row erases to its kind.
kargType :: KArgF -> KTerm
kargType k = case k of
  NatLitK n -> NatLitT n
  VoidK x -> VoidT x
  StrLitK x -> StrLitT x
  RowK _ -> VoidT KindRec

kindOfK :: KArgF -> Kind
kindOfK k = case k of
  NatLitK _ -> KindNat
  StrLitK _ -> KindStr
  VoidK x -> x
  RowK _ -> KindRec
data TypeM
  = -- | serialized data that is not deserialized (and may not be representable) in this segment
    Passthrough
  | -- | serialized data that may be deserialized in this language
    Serial TypeF
  | -- | an unserialized native data type
    Native TypeF
  | -- | a function of n inputs and one output (cannot be serialized)
    Function [TypeM] TypeM
  deriving (Show, Eq, Ord)

-- | TypeS is a subset of TypeM that does not allow native types
data TypeS
  = PassthroughS
  | SerialS TypeF
  | FunctionS [TypeM] TypeS -- This is the type of a manifold
  deriving (Show, Eq, Ord)

-- | Whether a list's language form is its type's general one or one
-- declared for its arguments only.
data ListForm = GeneralForm | OwnForm
  deriving (Show, Eq, Ord)

-- | A tree describing how to (de)serialize an object
data SerialAST
  = -- | use an (un)pack function to simplify an object
    SerialPack FVar (TypePacker, SerialAST)
  -- The dim slot distinguishes three cases that all map to a list at the
  -- wire level but to different C++/Py macro arities:
  --   Nothing             -- no Nat slot (plain List a)
  --   Just (NatLitK n)    -- Nat slot with known value (Vector 10 a)
  --   Just NatVoidK       -- Nat slot, value unknown at this site (Vector n a)
  --
  -- A list, tuple, record or `data` node may bind a recursive type: the
  -- first field is the id its back-references ('SerialRef') carry.
  --
  -- A list's 'ListForm' says whether its language form is the one
  -- declared for these arguments only (NATIVE-1), which the schema names.
  | SerialList ListForm (Maybe RecId) FVar (Maybe KArgF) SerialAST
  | SerialTuple (Maybe RecId) FVar [SerialAST]
  | -- | Make a record, table, or object. The parameters indicate
    --   1) NamType - record/table/object
    --   2) FVar - telling the name of the object (e.g., "Person")
    --   3) [ArgF] - the arguments (used as parameters in C++ templates, e.g., map<int, map<int,string>>)
    --   4) [(FVar, SerialAST)] - entries with keys for concrete and general cases
    SerialObject (Maybe RecId) NamType FVar [ArgF] [(Key, SerialAST)]
  | SerialPrim FVar Prim
  -- | Stream handles. The second field is the general (hint-free) form of
  -- what the handle's file stores: `a` for `IFile a`, `[a]` for the
  -- streams. It is printed as a closed schema of its own and is never
  -- walked as part of the value.
  | SerialIFile FVar SerialAST
  | SerialOStream FVar SerialAST
  | SerialIStream FVar SerialAST
  -- A function value. Carries the signature (argument schemas and the
  -- result schema) so the native type is a callable of the right shape;
  -- the wire form is signature-independent -- home language, manifold id,
  -- and the captured argument packets.
  | SerialClosure [SerialAST] SerialAST
  | SerialNull FVar
  | SerialOptional FVar SerialAST
  | -- | A back-reference: the value of the nearest enclosing node that
    -- binds this id. The name and arguments spell the reference's native
    -- type; they play no part in finding the binder.
    SerialRef RecId FVar [ArgF]
  | -- | A `data` type with argument-free constructors: one byte on the
    -- wire, each arm's tag. A plain enumeration's names travel in the
    -- schema so JSON renders the constructor rather than the ordinal and
    -- the runtime can reject an out-of-range tag; an alphabet's symbols do.
    SerialEnum FVar [ArgF] EnumArms
  | -- | A `data` type with payload-bearing arms. Sixteen bytes on the
    -- wire -- a tag and a pointer -- with each arm's fields serialized
    -- as the tuple the pointer leads to. The type arguments ride along
    -- as they do on 'SerialObject', so the native type this lowers to
    -- can instantiate a user's template. The flag says the value is
    -- marshalled by its own node, which converts the arms' fields (GEN-14).
    SerialVariant (Maybe RecId) FVar [ArgF] Bool [(T.Text, [SerialAST])]
  | -- | depending on the language, this may or may not raise an error down the
    -- line, the parameter contains the variable name, which is useful only for
    -- source code comments.
    SerialUnknown FVar
  deriving (Ord, Eq, Show)

-- | The binder of a recursive type in a wire form.
newtype RecId = RecId Int
  deriving (Eq, Ord, Show)

-- | The id a node binds, if any.
serialBinder :: SerialAST -> Maybe RecId
serialBinder s = case s of
  SerialList _ b _ _ _ -> b
  SerialTuple b _ _ -> b
  SerialObject b _ _ _ _ -> b
  SerialVariant b _ _ _ _ -> b
  _ -> Nothing

-- | The node with its binder set, or Nothing for a node that cannot bind:
-- only lists, tuples, records and `data` nodes declare on the wire.
withBinder :: Maybe RecId -> SerialAST -> Maybe SerialAST
withBinder b s = case s of
  SerialList k _ v d x -> Just (SerialList k b v d x)
  SerialTuple _ v xs -> Just (SerialTuple b v xs)
  SerialObject _ o v ps rs | o /= NamTable -> Just (SerialObject b o v ps rs)
  SerialVariant _ v ps c as -> Just (SerialVariant b v ps c as)
  _ -> Nothing

-- | The primitive leaves of a wire form.
data Prim
  = PBool | PStr | PReal | PF32 | PF64
  | PInt | PI8 | PI16 | PI32 | PI64
  | PUInt | PU8 | PU16 | PU32 | PU64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The values a bounded integer primitive holds. `UInt` is 64-bit.
primIntRange :: Prim -> Maybe (Integer, Integer)
primIntRange p = case p of
  PI8 -> Just (-128, 127)
  PI16 -> Just (-32768, 32767)
  PI32 -> Just (-2147483648, 2147483647)
  PI64 -> Just (-9223372036854775808, 9223372036854775807)
  PU8 -> Just (0, 255)
  PU16 -> Just (0, 65535)
  PU32 -> Just (0, 4294967295)
  PU64 -> Just (0, 18446744073709551615)
  PUInt -> primIntRange PU64
  _ -> Nothing

-- | Whether a primitive is an integer, of fixed width or not.
primIsInteger :: Prim -> Bool
primIsInteger p = p == PInt || primIntRange p /= Nothing

-- | Whether a primitive is a floating-point number.
primIsReal :: Prim -> Bool
primIsReal p = p == PReal || p == PF32 || p == PF64

-- | One layer of a wire form: apply an action to each child of a node.
-- The children are a container's elements, fields and arm fields, a
-- packed node's form, and a closure's argument and result forms. A stream
-- handle's storage form is a closed schema of its own, not a child.
traverseSerial :: Applicative f => (SerialAST -> f SerialAST) -> SerialAST -> f SerialAST
traverseSerial f s = case s of
  SerialPack v (p, x) -> (\x' -> SerialPack v (p, x')) <$> f x
  SerialList k b v d x -> SerialList k b v d <$> f x
  SerialTuple b v xs -> SerialTuple b v <$> traverse f xs
  SerialObject b o v ps rs -> SerialObject b o v ps <$> traverse (traverse f) rs
  SerialOptional v x -> SerialOptional v <$> f x
  SerialVariant b v ps c as -> SerialVariant b v ps c <$> traverse (traverse (traverse f)) as
  SerialClosure ins out -> SerialClosure <$> traverse f ins <*> f out
  SerialPrim {} -> pure s
  SerialIFile {} -> pure s
  SerialOStream {} -> pure s
  SerialIStream {} -> pure s
  SerialNull {} -> pure s
  SerialRef {} -> pure s
  SerialEnum {} -> pure s
  SerialUnknown {} -> pure s

-- | The children 'traverseSerial' visits, in order.
serialChildren :: SerialAST -> [SerialAST]
serialChildren = getConst . traverseSerial (\x -> Const [x])

-- | Rewrite every node, children first.
rewriteSerial :: (SerialAST -> SerialAST) -> SerialAST -> SerialAST
rewriteSerial f = f . runIdentity . traverseSerial (Identity . rewriteSerial f)


instance Pretty SerialAST where
  pretty (SerialPack v (packer, s)) =
    parens $
      "SerialPack"
        <+> pretty v
        <+> braces (vsep [pretty packer, pretty s])
  pretty (SerialList _ _ _ dim ef) = parens $ "SerialList" <+> maybe "-" pretty dim <+> pretty ef
  pretty (SerialTuple _ _ efs) = parens $ "SerialTuple" <+> tupled (map pretty efs)
  pretty (SerialObject _ o _ vs rs) =
    parens $
      "SerialObject"
        <+> pretty o
        <+> tupled (map pretty vs)
        <+> encloseSep "{" "}" "," [pretty k <+> "=" <+> pretty p | (k, p) <- rs]
  pretty (SerialPrim v p) = parens ("SerialPrim" <+> viaShow p <+> pretty v)
  pretty (SerialIFile v s) = parens ("SerialIFile" <+> pretty v <+> pretty s)
  pretty (SerialOStream v s) = parens ("SerialOStream" <+> pretty v <+> pretty s)
  pretty (SerialIStream v s) = parens ("SerialIStream" <+> pretty v <+> pretty s)
  pretty (SerialClosure ins out) = parens ("SerialClosure" <+> list (map pretty ins) <+> pretty out)
  pretty (SerialNull v) = parens ("SerialNull" <+> pretty v)
  pretty (SerialOptional v s) = parens ("SerialOptional" <+> pretty v <+> pretty s)
  pretty (SerialRef (RecId r) v _) = parens ("SerialRef" <+> pretty r <+> pretty v)
  pretty (SerialEnum v _ ns) = parens ("SerialEnum" <+> pretty v <+> list (map pretty (armNames ns)))
  pretty (SerialVariant _ v _ _ as) =
    parens ("SerialVariant" <+> pretty v <+> list [pretty n | (n, _) <- as])
  pretty (SerialUnknown v) = parens ("SerialUnknown" <+> pretty v)

-- | Where a call of a sourced function comes from, with the index of the
-- source it calls: the index a user term links it from, or, for a call the
-- compiler builds, the index of the implementation it calls (an instance
-- method's entry), so the source's signature can always be found.
data SrcOrigin = Written Int | Built Int
  deriving (Show, Ord, Eq)

srcOriginIndex :: SrcOrigin -> Int
srcOriginIndex (Written i) = i
srcOriginIndex (Built i) = i

-- | The executor of a call the compiler builds of an implementation.
builtSrcCall :: Indexed Source -> ExecutableExpressionPool
builtSrcCall (Idx i src) = SrcCallP (Built i) src

data ExecutableExpressionPool
  = SrcCallP SrcOrigin Source
  | LocalCallP Int -- a locally defined function
  | PapplyP Int
  -- ^ A partial application of a local function value: applying it to
  -- fewer arguments than it takes runs the work it does before the rest
  -- (its stage entry), if it has one.
  | RecCallP Int (Maybe Lang)
  -- ^ Recursive call to manifold. Nothing = same pool, Just lang = foreign pool.
  deriving (Show, Ord, Eq)

instance Pretty ExecutableExpressionPool where
  pretty (SrcCallP _ src) = pretty src
  pretty (LocalCallP i) = "x" <> pretty i
  pretty (PapplyP i) = "papply_x" <> pretty i
  pretty (RecCallP i Nothing) = "rec_m" <> pretty i
  pretty (RecCallP i (Just lang)) = "rec_foreign_m" <> pretty i <> "@" <> pretty lang

data TypePacker = TypePacker
  { typePackerPacked :: TypeF
  , typePackerUnpacked :: TypeF
  , typePackerForward :: Indexed Source
  , typePackerReverse :: Indexed Source
  }
  deriving (Show, Ord, Eq)

instance Pretty TypePacker where
  pretty p =
    "TypePacker"
      <+> encloseSep
        "{"
        "}"
        ","
        [ "typePackerPacked" <+> "=" <+> pretty (typePackerPacked p)
        , "typePackerUnpacked" <+> "=" <+> pretty (typePackerUnpacked p)
        , "typePackerForward" <+> "=" <+> pretty (typePackerForward p)
        , "typePackerReverse" <+> "=" <+> pretty (typePackerReverse p)
        ]

type Arg = ArgGeneral Int

data ArgGeneral k a = Arg k a
  deriving (Show, Eq, Ord)

instance Annotated ArgGeneral where
  val (Arg _ x) = x
  ann (Arg i _) = i
  annotate i x = Arg i x

instance Functor (ArgGeneral k) where
  fmap f (Arg i x) = Arg i (f x)

instance Bifunctor ArgGeneral where
  bimapM f g (Arg k x) = Arg <$> f k <*> g x

instance HasTypeM TypeS where
  typeMof PassthroughS = Passthrough
  typeMof (SerialS t) = Serial t
  typeMof (FunctionS ts t) = Function (map typeMof ts) (typeMof t)

class HasTypeS a where
  typeSof :: a -> TypeS

{- | Stores arguments to a manifold

Examples:

#1: ManifoldFull [x1 = (runif 0 1), x2 = var "x"]
  source py "foo.py" ("add", "runif")
  foo x = add (runif 0 1) x

Add and runif are both fully applied and their arguments are associated with
expressions.

#2: for `add`:  ManifoldPass [x1 : "float", x2 : "float"]
  source py "foo.py" ("add")
  foo xs = zipWith add xs

x1 and x2 are supplied by the source function

#3: ManifoldPart [x1 = (runif 0 1), x2 = var "x"] [x2 : "float"]
  source py "foo.py" ("add", "runif")
  foo xs = map (add (runif 0 1)) xs

add takes one expression and one bound argument.

The "context" comes first here, it can be partially applied
-}
data ManifoldForm context bound
  = -- | Unapplied function passed as argument.
    ManifoldPass [Arg bound]
  | -- | Fully applied function.
    ManifoldFull [Arg context]
  | -- | Partially applied function
    ManifoldPart [Arg context] [Arg bound]
  deriving (Show, Eq, Ord)

manifoldContext :: ManifoldForm a b -> [Arg a]
manifoldContext (ManifoldFull xs) = xs
manifoldContext (ManifoldPass _) = []
manifoldContext (ManifoldPart xs _) = xs

manifoldBound :: ManifoldForm a b -> [Arg b]
manifoldBound (ManifoldFull _) = []
manifoldBound (ManifoldPass xs) = xs
manifoldBound (ManifoldPart _ ys) = ys

-- | A function-valued manifold: a closure over its context arguments,
-- taking its bound arguments when called. A closure of no bound arguments
-- is a suspension. A 'ManifoldFull' is a saturated call producing a value.
isClosureForm :: ManifoldForm a b -> Bool
isClosureForm (ManifoldFull _) = False
isClosureForm _ = True

instance Bifunctor ManifoldForm where
  bimapM f _ (ManifoldFull xs) = ManifoldFull <$> mapM (\(Arg i x) -> Arg i <$> f x) xs
  bimapM _ g (ManifoldPass xs) = ManifoldPass <$> mapM (\(Arg i x) -> Arg i <$> g x) xs
  bimapM f g (ManifoldPart xs ys) =
    ManifoldPart
      <$> mapM (\(Arg i x) -> Arg i <$> f x) xs
      <*> mapM (\(Arg i x) -> Arg i <$> g x) ys

instance Bifoldable ManifoldForm where
  bilistM f _ (ManifoldFull xs) = mapM (f . val) xs
  bilistM _ g (ManifoldPass xs) = mapM (g . val) xs
  bilistM f g (ManifoldPart xs ys) = (<>) <$> mapM (f . val) xs <*> mapM (g . val) ys

abimapM ::
  (Monad m) => (Int -> a -> m a') -> (Int -> b -> m b') -> ManifoldForm a b -> m (ManifoldForm a' b')
abimapM f _ (ManifoldFull xs) = ManifoldFull <$> mapM (\t -> annotate (ann t) <$> f (ann t) (val t)) xs
abimapM _ g (ManifoldPass xs) = ManifoldPass <$> mapM (\t -> annotate (ann t) <$> g (ann t) (val t)) xs
abimapM f g (ManifoldPart xs ys) =
  ManifoldPart
    <$> mapM (\t -> annotate (ann t) <$> f (ann t) (val t)) xs
    <*> mapM (\t -> annotate (ann t) <$> g (ann t) (val t)) ys

afirstM :: (Monad m) => (Int -> a -> m a') -> ManifoldForm a b -> m (ManifoldForm a' b)
afirstM f = abimapM f (return2 seq)

asecondM :: (Monad m) => (Int -> b -> m b') -> ManifoldForm a b -> m (ManifoldForm a b')
asecondM = abimapM (return2 seq)

abimap :: (Int -> a -> a') -> (Int -> b -> b') -> ManifoldForm a b -> ManifoldForm a' b'
abimap f g = runIdentity . abimapM (return2 f) (return2 g)

afirst :: (Int -> a -> a') -> ManifoldForm a b -> ManifoldForm a' b
afirst f = runIdentity . afirstM (return2 f)

asecond :: (Int -> b -> b') -> ManifoldForm a b -> ManifoldForm a b'
asecond f = runIdentity . asecondM (return2 f)

abilistM :: (Monad m) => (Int -> a -> m c) -> (Int -> b -> m c) -> ManifoldForm a b -> m [c]
abilistM f _ (ManifoldFull xs) = mapM (annappM f) xs
abilistM _ g (ManifoldPass xs) = mapM (annappM g) xs
abilistM f g (ManifoldPart xs ys) = (<>) <$> mapM (annappM f) xs <*> mapM (annappM g) ys

abilist :: (Int -> a -> c) -> (Int -> b -> c) -> ManifoldForm a b -> [c]
abilist f g = runIdentity . abilistM (return2 f) (return2 g)

abiappendM ::
  (Monad m, Monoid c) => (Int -> a -> m c) -> (Int -> b -> m c) -> ManifoldForm a b -> m c
abiappendM f g = fmap mconcat . abilistM f g

abiappend :: (Monoid c) => (Int -> a -> c) -> (Int -> b -> c) -> ManifoldForm a b -> c
abiappend f g = runIdentity . abiappendM (return2 f) (return2 g)

instance Pretty FVar where
  pretty (FV _ c) = pretty c

data RemoteForm = ForeignCall | RemoteCall RemoteResources
  deriving (Show, Eq)

data HeadManifoldForm
  = HeadManifoldFormLocalRoot
  | HeadManifoldFormRemoteWorker
  | HeadManifoldFormLocalForeign
  deriving (Show, Eq)

-- | A manifold's name in its pool: its id, and whether it is the job-side
-- entry of a remote call, which is emitted with a suffix beside the local
-- manifold of the same id.
emittedId :: Int -> HeadManifoldForm -> (Int, Bool)
emittedId i HeadManifoldFormRemoteWorker = (i, True)
emittedId i _ = (i, False)

-- | Whether a manifold's identity must survive downstream optimization
-- passes. 'Preserved' manifolds carry observability hooks (logging, caching,
-- remote dispatch, debug traces) and codegen must emit them as real
-- functions. 'Transparent' manifolds are purely organizational and may be
-- inlined, fused into let-bindings, or otherwise dissolved.
--
-- Set once when the 'PolyManifold' is constructed (see 'mkPolyManifold')
-- and threaded through 'MonoManifold' to the strip sites in
-- 'Morloc.CodeGenerator.Serialize'. New observability hooks (cache,
-- remote, debug) extend the @Preserved@ predicate at construction time
-- and do not need to add their own checks at each optimization pass.
data ManifoldKind
  = Transparent
  | Preserved
  deriving (Show, Eq)

data PolyHead = PolyHead Lang Int [Arg None] PolyExpr

-- no serialization and no argument types
data PolyExpr
  = -- organizational terms that may have undefined types
    PolyManifold Lang Int (ManifoldForm None (Maybe Type)) ManifoldKind PolyExpr
  | PolyRemoteInterface
      Lang -- foreign language
      (Indexed Type) -- return type in calling language
      [Int] -- argument ids
      RemoteForm
      PolyExpr -- foreign expression
  | PolyLet Int PolyExpr PolyExpr
  | PolyReturn PolyExpr
  | PolyApp PolyExpr [PolyExpr]
  | -- | A pattern applied to its arguments, typed as a function of them.
    PolyPat (Indexed Type) (PatApp PolyExpr)
  | PolyCacheBody Text Int [Arg None] PolyExpr
    -- ^ Memoization wrap inserted around a labeled manifold's body
    -- by the 'Express.addCacheWraps' post-pass when the enclosing
    -- 'PolyManifold' has @cache: true@. Fields: label group, the
    -- manifold's midx (used as part of the cache key), the manifold's
    -- bound args (used to compute the per-call key), and the original
    -- body. Every call to the labeled manifold -- cross-pool socket
    -- entry or intra-pool native call alike -- runs this body and
    -- therefore hits the cache hook uniformly.
  | PolyDebugWrap Int [Arg None] PolyExpr
    -- ^ Debug-trace wrap inserted around every foreign-call manifold
    -- body by 'Express.addDebugWraps' when 'stateDebugTrace' is True.
    -- Fields: midx (used as the frame identifier in the emitted
    -- trace) and the manifold's bound args (each becomes a slot the
    -- catch block dumps on exception). Has no per-label semantics --
    -- the wrap is universal when the flag is on. Lowered through
    -- 'MonoDebugWrap' to 'DebugWrapS', which the per-language
    -- translator realizes as a try/catch + 'morloc_debug_record_frame'
    -- call.
  | -- variables in the original tree will all be typed
    -- but I also may need to generate passthrough terms
    PolyBndVar
      ( Three
          Lang -- no type information is known
          Type -- the general type is known, but this is a passing variable without an locally identifiable concrete index
          (Indexed Type)
      )
      Int
  | -- The Let variables are generated only in partialExpress, where the type is known
    PolyLetVar (Indexed Type) Int
  | -- terms that map 1:1 versus SAnno; have defined types in one language
    PolyExe (Indexed Type) ExecutableExpressionPool
  | -- data types
    -- The [Indexed Type] is the FULL list of positional type args of
    -- the list head (Vector / List / Deque / etc.), preserving Nat-kinded
    -- entries as NatLitT so phantom dimensions survive into language
    -- code generators. Use 'partitionKindArgs' to split into type-args
    -- and kind-arg count when feeding macro substitution; the wire-side
    -- @applyDimsToList@ consumes the kind positions directly.
    PolyList (Indexed TVar) [Indexed ArgT] [PolyExpr]
  | PolyTuple (Indexed TVar) [(Indexed Type, PolyExpr)]
  | PolyRecord NamType (Indexed TVar) [Indexed ArgT] [(Key, (Indexed Type, PolyExpr))]
  | PolyLog (Indexed TVar) Bool
  | PolyReal (Indexed TVar) RealLit
  | PolyInt (Indexed TVar) Integer
  | PolyStr (Indexed TVar) Text
  -- | A `data` constructor in a pool: its type, name and 0-based tag.
  -- All three travel because each backend needs a different one -- the
  -- name for C++/Rust, the tag for Python, both for R's factor.
  --
  -- As for @PolyNull@, the type is the FULL type the constructor
  -- inhabits, not just its head: a parameterized `data` has one wire
  -- form and one native declaration per instantiation, and the
  -- arguments are what tell @Try Str Int@ from @Try Str Bool@. A head
  -- alone leaves each arm's field types standing at the declaration's
  -- own parameters, which no pool can spell.
  | PolyEnum (Indexed Type) Text Int
  -- | A payload-bearing constructor applied to its arguments.
  | PolyVariant (Indexed Type) Text Int [PolyExpr]
  -- The Indexed Type carries the FULL type of the Null (e.g.
  -- @?(BTree Int)@, NOT just the underlying TVar). Storing the
  -- complete type lets downstream passes (Serialize -> NativeExpr,
  -- typeFof of enclosing TupleN/RecordN/IfN) preserve the alias's
  -- type arguments. Earlier shapes stored only an @Indexed TVar@,
  -- which lost the args of parameterised aliases and caused the
  -- enclosing literal's typeFof to surface a bare-FVar-with-no-args
  -- that schema computation could not interpret.
  | PolyNull (Indexed Type)
  | PolyDoBlock (Indexed Type) PolyExpr
  | PolyEval (Indexed Type) PolyExpr
  | PolyCoerce Coercion (Indexed Type) PolyExpr
  | PolyIf PolyExpr PolyExpr PolyExpr
  | PolyLoop (Indexed Type) [Int] PolyExpr
    -- ^ Native tail-loop over loop-carried variable ids. Fields: result type
    -- (base-case type), loop-carried var ids (the manifold's bound args),
    -- body. Introduced by 'addLoopWraps' before segmentation. Each tail
    -- back-edge in the body is a 'PolyLoopContinue'.
  | PolyLoopContinue [PolyExpr]
    -- ^ A tail back-edge inside a 'PolyLoop': the new values for the
    -- loop-carried variables (positional with the enclosing loop's var ids).
  | PolyIntrinsic (Indexed Type) Intrinsic [PolyExpr]

data MonoHead = MonoHead Lang Int [Arg None] HeadManifoldForm MonoExpr

data MonoExpr
  = -- organizational terms that may have undefined types
    MonoManifold Int (ManifoldForm None (Maybe Type)) ManifoldKind MonoExpr
  | MonoPoolCall
      (Indexed Type) -- return type in calling language
      Int -- foreign manifold id
      Socket -- foreign pool socket (lang + socket path)
      RemoteForm
      [Arg None] -- arguments
  | MonoLet Int MonoExpr MonoExpr
  | MonoLetVar (Indexed Type) Int
  | MonoReturn MonoExpr
  | MonoApp MonoExpr [MonoExpr]
  | MonoCacheBody Text Int [Arg None] MonoExpr
    -- ^ Monomorphized counterpart of 'PolyCacheBody'. Carries the
    -- label + midx + args forward to 'Serialize' which lowers it to
    -- 'CacheBodyS' / 'CacheBodyN' wrapping the body in serial /
    -- native form respectively.
  | MonoDebugWrap Int [Arg None] MonoExpr
    -- ^ Monomorphized counterpart of 'PolyDebugWrap'. Carries the
    -- midx + args forward to 'Serialize' which lowers it to
    -- 'DebugWrapS'.
  | -- terms that map 1:1 versus SAnno; have defined types in one language
    MonoExe (Indexed Type) ExecutableExpressionPool
  | MonoPat (Indexed Type) (PatApp MonoExpr)
  | MonoBndVar (Three None Type (Indexed Type)) Int -- (Three Lang Type (Indexed Type)) Int  -- (Maybe (Indexed Type))
  -- data types
  | MonoRecord NamType (Indexed TVar) [Indexed ArgT] [(Key, (Indexed Type, MonoExpr))]
  -- See PolyList above for the meaning of the argument list.
  | MonoList (Indexed TVar) [Indexed ArgT] [MonoExpr]
  | MonoTuple (Indexed TVar) [(Indexed Type, MonoExpr)]
  | MonoLog (Indexed TVar) Bool
  | MonoReal (Indexed TVar) RealLit
  | MonoInt (Indexed TVar) Integer
  | MonoStr (Indexed TVar) Text
  -- See @PolyEnum@ for why these carry the whole type rather than its head.
  | MonoEnum (Indexed Type) Text Int
  | MonoVariant (Indexed Type) Text Int [MonoExpr]
  -- See @PolyNull@ for the rationale: store the full type of the
  -- Null literal, not just the inner TVar.
  | MonoNull (Indexed Type)
  | MonoDoBlock (Indexed Type) MonoExpr
  | MonoEval (Indexed Type) MonoExpr
  | MonoCoerce Coercion (Indexed Type) MonoExpr
  | MonoIf MonoExpr MonoExpr MonoExpr
  | MonoLoop (Indexed Type) [Int] MonoExpr
  | MonoLoopContinue [MonoExpr]
  | MonoIntrinsic (Indexed Type) Intrinsic [MonoExpr]

-- | The expressions directly below an expression.
monoChildren :: MonoExpr -> [MonoExpr]
monoChildren (MonoManifold _ _ _ x) = [x]
monoChildren (MonoLet _ a b) = [a, b]
monoChildren (MonoReturn x) = [x]
monoChildren (MonoApp f xs) = f : xs
monoChildren (MonoCacheBody _ _ _ x) = [x]
monoChildren (MonoDebugWrap _ _ x) = [x]
monoChildren (MonoPat _ app) = toList app
monoChildren (MonoRecord _ _ _ rs) = map (snd . snd) rs
monoChildren (MonoList _ _ xs) = xs
monoChildren (MonoTuple _ xs) = map snd xs
monoChildren (MonoVariant _ _ _ xs) = xs
monoChildren (MonoDoBlock _ x) = [x]
monoChildren (MonoEval _ x) = [x]
monoChildren (MonoCoerce _ _ x) = [x]
monoChildren (MonoIf a b c) = [a, b, c]
monoChildren (MonoLoop _ _ x) = [x]
monoChildren (MonoLoopContinue xs) = xs
monoChildren (MonoIntrinsic _ _ xs) = xs
monoChildren _ = []

data PoolCall
  = PoolCall
      Int -- foreign manifold id
      Socket
      RemoteForm
      [Arg TypeM] -- contextual argument that are passed to the foreign function
      -- (not the main arguments to the foreign function)
  deriving (Show)

{- | Represents a single data value that may be passed as an argument through a
pool. It may be serialized, native, or both. If it is serialized only, then
it may be a passthrough type, in whch case its type is not known.
-}
data ArgTypes
  = SerialOnly TypeS
  | NativeOnly TypeF
  | SerialAndNative TypeF
  deriving (Show)

-- | A native manifold: its index, language, how its form takes each
-- parameter and returns its result ('ModesUnset' until a C++ or Rust member
-- sets them; Python and R never do), its form and its body.
data NativeManifold = NativeManifoldM Int Lang Modes (ManifoldForm (Or TypeS TypeF) TypeF) NativeExpr
  deriving (Show)

data SerialManifold
  = SerialManifold Int Lang (ManifoldForm (Or TypeS TypeF) TypeS) HeadManifoldForm SerialExpr
  deriving (Show)

data SerialArg = SerialArgManifold SerialManifold | SerialArgExpr SerialExpr
  deriving (Show)

data NativeArg = NativeArgManifold NativeManifold | NativeArgExpr NativeExpr
  deriving (Show)

data SerialExpr
  = ManS SerialManifold
  | AppPoolS TypeF PoolCall [SerialArg]
  | AppRecS TypeF Int [SerialExpr]
    -- ^ Same-language recursive call: return type, manifold ID, serialized args
  | AppForeignRecS TypeF Int Socket [SerialExpr]
    -- ^ Cross-language recursive call: return type, manifold ID, socket, serialized args
  | CacheBodyS TypeF SerialAST Text Int [(Arg TypeM, SerialAST)] SerialExpr
    -- ^ Cache wrap around a labeled manifold's body in serial form.
    -- Fields: result type, result SerialAST (used so cache_store can
    -- materialize SHM/file-backed result packets to inline voidstar
    -- before writing to disk -- without this, the stored bytes
    -- contain a relptr or path into per-process state that won't
    -- exist when the cache is read back), label group, manifold midx,
    -- manifold's bound args paired with their SerialAST (used both to
    -- serialize native args into packets and to schema-resolve packet
    -- content for the hash so SHM-backed packets hash their actual
    -- values), inner body that produces the serial result. At codegen
    -- the wrap lowers to: serialize-native-args, content-hash,
    -- cache-lookup; on hit return cached bytes; on miss evaluate
    -- body, materialize+store its result bytes, return them.
  | DebugWrapS TypeF Int [(Arg TypeM, SerialAST)] SerialExpr
    -- ^ Debug-trace wrap. Fields: result type, manifold midx, the
    -- manifold's bound args paired with their SerialAST (used to
    -- serialize each arg into a packet on the catch path), and the
    -- inner body. Codegen emits a per-language try/catch around the
    -- body; on exception each arg is serialized + xxh64-hashed +
    -- atomically written to @$DEBUG_DIR/inputs/<hash>.pkt@ (when
    -- the debug dir is set), a frame entry is appended to the
    -- thread-local trace, and the exception is rethrown. Zero cost
    -- on the happy path.
  | ReturnS SerialExpr
  | SerialLetS Int SerialExpr SerialExpr
  | NativeLetBS Int Bind NativeExpr SerialExpr
  | LetVarS (Maybe TypeF) Int
  | BndVarS (Maybe TypeF) Int
  | SerializeS SerialAST NativeExpr
  | LoopS TypeF [Int] (LoopBody NativeExpr SerialExpr SerialExpr)
    -- ^ Native tail-loop. Fields: result type (all base leaves share it);
    -- loop-carried local ids (the manifold's native param vars, reassigned each
    -- iteration); and the loop body as a decision tree ('LoopBody') whose leaves
    -- are either a serialized base-return ('LoopBase', @break@ with that value)
    -- or a reassign-and-iterate ('LoopContinue'). Built by 'serialExpr' from a
    -- 'MonoLoop'. The 'LoopBody' is a SEPARATE non-value IR: 'LoopContinue' is
    -- control flow, never a 'NativeExpr'/'SerialExpr' leaf, so it never reaches
    -- the value-@if@ machinery.
  deriving (Show)

-- | Whether a read of a let-bound native variable is its last on every path
-- through the code around it, so the read may take the value (EVAL-7).
data VarRead = KeptRead | LastRead
  deriving (Show, Eq, Ord)

-- | The decision at a read of a native local (OWN-2, OWN-3, OWN-7);
-- 'TUnset' until a C++ or Rust member decides.
data Transfer = TUnset | TMove | TKeep | TLend
  deriving (Show, Eq, Ord)

-- | How a local holds its value where it is read (OWN-6, OWN-12), derived
-- from its 'Bind', 'ParamMode' or 'SlotMode'.
data Holding = HValue | HRef
  deriving (Show, Eq, Ord)

-- | An argument's ownership at a call (OWN-7).
data ArgOwn = AOwned | ANotOwned
  deriving (Show, Eq, Ord)

-- | Which form of a native manifold a call uses (OWN-7).
data CallForm = CallRef | CallByValue
  deriving (Show, Eq, Ord)

-- | An argument of a call of a native manifold: a context argument with
-- its type and transfer, or an expression argument.
data CallArg = CallContext TypeM Transfer | CallExpr NativeArg

-- | The binding decision of a native let ('BindUnset' until a C++ or Rust
-- member sets it).
data Bind = BindUnset | Bind LetMode
  deriving (Show, Eq)

-- | How a let binds its right-hand side: a copy, OWN-6 ('LetBorrow'),
-- OWN-5 ('LetTake'), or OWN-8 and OWN-10 ('LetLent', with the locals it
-- may be lent from).
data LetMode = LetCopy | LetBorrow | LetTake Take | LetLent LentFrom (Set.Set Int)
  deriving (Show, Eq)

data LentFrom = LentCall | LentCond
  deriving (Show, Eq)

-- | A take (OWN-5) of one field, or of a 'TakeGroup': at its first let, or
-- at another let of it.
data Take = TakeOne ArmRelease | TakeFirst TakeGroup | TakeMember
  deriving (Show, Eq)

-- | Whether a take of a constructor field releases its arm: after it
-- nothing names the value (CPP-6).
data ArmRelease = KeepArm | ReleaseArm
  deriving (Show, Eq)

-- | Field lets taken out of one arm of a `data` value together (OWN-5):
-- the value, its type, the arm, and each let with the field it binds.
data TakeGroup = TakeGroup
  { tgSubject :: Int
  , tgType :: TypeF
  , tgArm :: Text
  , tgMembers :: [(Int, Int)]
  }
  deriving (Show, Eq)

-- | The form of a native manifold, the mode of each parameter in order, the
-- mode of its result (OWN-7, OWN-8), and, at each context argument as the
-- manifold is built, in the order of 'typeMofRs', whether the build is the
-- local's last read and the decision there (OWN-3, OWN-7).
data Modes = ModesUnset | Modes FormTag [ParamMode] ResultMode [(VarRead, Transfer)]
  deriving (Show, Eq)

-- | A native manifold's by-reference or by-value form (OWN-7).
data FormTag = FormRef | FormByValue
  deriving (Show, Eq, Ord)

-- | How a form takes a parameter (OWN-7); 'ParamTakeKept' is a taken one
-- the plan's @msKeptAlways@ names.
data ParamMode = ParamBorrow | ParamCopy | ParamTake | ParamTakeKept
  deriving (Show, Eq)

-- | How a form returns its result (OWN-8); 'ResultLent' names the
-- parameter positions.
data ResultMode = ResultOwned | ResultLent [Int]
  deriving (Show, Eq)

-- | Whether a conditional's value is lent or owned (OWN-8, OWN-10):
-- 'CondUnset' until a C++ or Rust member's plan sets it.
data CondMode = CondUnset | CondOwned | CondLent CondLend
  deriving (Show, Eq)

-- | What the arms of a conditional whose value is lent or owned may lend:
-- every local an arm may return as a reference, those a manifold's lent
-- result names, and the sources an arm may lend whole, read where they lie.
data CondLend = CondLend
  { cdLeaves :: Set.Set Int
  , cdResultLeaves :: Set.Set Int
  , cdPlaces :: Set.Set Int
  }
  deriving (Show, Eq)

-- | How each carried slot of a native loop holds its value, in the order of
-- the loop's starts, and whether the loop is the body of a manifold that
-- may return its result lent ('SlotsUnset' until a C++ or Rust member sets
-- them).
data Slots = SlotsUnset | Slots [SlotMode] (Maybe LentLoop)
  deriving (Show, Eq)

-- | The manifold whose by-reference form a loop is the body of, returning
-- its result lent (OWN-8), and the locals of the loop a base leaf may
-- return lent.
data LentLoop = LentLoop
  { llManifold :: Int
  , llLeaves :: Set.Set Int
  }
  deriving (Show, Eq)

-- | How a carried slot holds its value (OWN-6).
data SlotMode = SlotOwned | SlotBorrowed
  deriving (Show, Eq)

-- | What an intrinsic node knows at compile time: the wire schema of the
-- value it reads or writes, the user-facing type name @typeof yields, or
-- that a @close on a path unlinks a temporary file.
data IntrSlot
  = NoSlot
  | SlotSchema WireSchema
  | SlotConvert WireSchema WireSchema
  -- ^ @widen or @narrow: the source's schema, then the target's
  | SlotCloseTmp
  deriving (Show, Eq, Ord)

-- | The text of @typeof: the argument's general type as written (INTR-4),
-- an anonymous record with its fields, each variable nothing determined
-- named a, b, ... in the order the text shows it.
typeofText :: Type -> Text
typeofText t = render (prettyTypeWith True (rename t))
  where
    names = Map.fromList (zipPrefix (nubOrd (shown t)) [TV n | n <- letters])
    letters = [T.singleton c | c <- ['a' .. 'z']] <> ["t" <> T.pack (show k) | k <- [(1 :: Int) ..]]
    anon n = n == TV "Record" || n == anonRecordVar
    -- the variables in the order the printer writes them
    shown x = case x of
      UnkT v -> [v]
      VarT _ -> []
      FunT ts r -> concatMap shown ts <> shown r
      AppT f as -> shown f <> concatMap shownArg as
      NamT _ n ps rs
        | anon n -> concatMap (shown . snd) rs
        | otherwise -> concatMap shownArg ps
      EffectT _ y -> shown y
      OptionalT y -> shown y
    shownArg (TyA a) = shown a
    shownArg (KiA k) = shownK k
    shownK k = case k of
      KUnkT v -> [v]
      NatAddT x y -> shownK x <> shownK y
      NatMulT x y -> shownK x <> shownK y
      NatSubT x y -> shownK x <> shownK y
      NatDivT x y -> shownK x <> shownK y
      StrConcatT x y -> shownK x <> shownK y
      _ -> []
    rename x = case x of
      UnkT v -> VarT (Map.findWithDefault v v names)
      VarT _ -> x
      FunT ts r -> FunT (map rename ts) (rename r)
      AppT f as -> AppT (rename f) (map renameArg as)
      NamT o v ps rs -> NamT o v (map renameArg ps) [(k, rename y) | (k, y) <- rs]
      EffectT e y -> EffectT e (rename y)
      OptionalT y -> OptionalT (rename y)
    renameArg (TyA a) = TyA (rename a)
    renameArg (KiA k) = KiA (renameK k)
    renameK k = case k of
      KUnkT v -> KVarT (Map.findWithDefault v v names)
      NatAddT x y -> NatAddT (renameK x) (renameK y)
      NatMulT x y -> NatMulT (renameK x) (renameK y)
      NatSubT x y -> NatSubT (renameK x) (renameK y)
      NatDivT x y -> NatDivT (renameK x) (renameK y)
      StrConcatT x y -> StrConcatT (renameK x) (renameK y)
      _ -> k

slotSchema :: IntrSlot -> Maybe WireSchema
slotSchema (SlotSchema ws) = Just ws
slotSchema _ = Nothing

data NativeExpr
  = ManN NativeManifold
  | AppExeN TypeF ExecutableExpressionPool [NativeArg]
  | PatN TypeF (PatApp NativeArg)
  | ReturnN NativeExpr
  | SerialLetN Int SerialExpr NativeExpr
  | NativeLetBN Int Bind NativeExpr NativeExpr
  | LetVarON TypeF Int VarRead Transfer
  | BndVarON TypeF Int VarRead Transfer
  | DeserializeN TypeF SerialAST SerialExpr
  | ExeN TypeF ExecutableExpressionPool
  | -- data types
    -- See PolyList in PolyExpr above. The arguments are the FULL applied
    -- arguments (including a phantom Nat dim). 'typeFof'
    -- reconstructs `AppF (VarF v) args` from these.
    ListN FVar [ArgF] [NativeExpr]
  | TupleN FVar [NativeExpr]
  | RecordN NamType FVar [ArgF] [(Key, NativeExpr)]
  | LogN FVar Bool
  | RealN FVar RealLit
  | IntN FVar Integer
  | StrN FVar Text
  | EnumN TypeF Text Int
  | VariantN TypeF Text Int [NativeExpr]
  -- ^ Constructing a payload-bearing `data` value. Carries the COMPLETE
  -- type, not just the constructor's own FVar: a value's schema describes
  -- every arm, and rebuilding it from the arm being constructed would
  -- describe a one-arm type that no other constructor belongs to.
  -- See @PolyNull@ in this module for the rationale on storing a
  -- @TypeF@ rather than an @FVar@: parameterised aliases lose their
  -- arg list if only the constructor name is kept.
  | NullN TypeF
  | DoBlockN TypeF NativeExpr
  | DebugWrapN TypeF Int [(Arg TypeM, SerialAST)] NativeExpr
  -- ^ 'DebugWrapS' around a body whose value stays native: the first field
  -- is the value's type.
  | EvalN TypeF NativeExpr
  | CoerceN Coercion TypeF NativeExpr
  | IfNC TypeF CondMode NativeExpr NativeExpr NativeExpr
  | IntrinsicN TypeF Intrinsic IntrSlot [NativeExpr]
  | MapOptionalN TypeF TypeF Source NativeExpr
  -- ^ Lift a source function through an Optional. First TypeF is the
  -- result type (the outer optional in user-facing form). Second TypeF
  -- is the unwrapped wire-form inner type (what the inner NativeExpr
  -- evaluates to once dereferenced). The Source is the function applied
  -- to the inner value when present. Mirrors the pack/unpack insertion
  -- that expandSerialize\/expandDeserialize do for SerialPack inside
  -- SerialOptional. Used by Serialize.hs to wrap intrinsic results
  -- (@load) whose user-facing optional type wraps a Packable inner.
  | WireToNativeN TypeF SerialAST Intrinsic WireSchema [NativeExpr]
  -- ^ A runtime intrinsic that decodes a value (@read, @load, @unpack,
  -- @cellget), called with its schema and arguments, and the decoded value
  -- given its native form as a received argument is: decoded into the form
  -- the language decodes that serial AST into, then the packers applied at
  -- every level. The TypeF is the native result.
  | NativeToWireN TypeF SerialAST NativeExpr
  -- ^ A native value in the wire form the serial AST describes, taken apart
  -- as a sent argument is (unpackers at every level), for a runtime
  -- intrinsic that writes it (@show, @save, @cellput, ...). The TypeF is the
  -- wire type.
  | LoopNS TypeF Slots [(Int, NativeExpr)] (LoopBody NativeExpr SerialExpr NativeExpr)
    -- ^ A native tail-loop: the entry of a loop called from its own pool,
    -- taking and returning native values. Fields: result type; each
    -- loop-carried local with the value it starts from (the manifold's
    -- parameters, which the loop does not reassign); and the body, whose
    -- base leaves are native.
  deriving (Show)

-- | The body of a 'LoopS' native tail-loop: a decision tree over guards
-- ('LoopIf') and bindings ('LoopNLet'/'LoopSLet') whose leaves are one of two
-- control actions -- break-with-a-serialized-value ('LoopBase') or
-- reassign-loop-locals-and-iterate ('LoopContinue'). Parameterised over its
-- native (@ne@) and serial (@se@) leaf expressions so the shared translator
-- fold can lower the leaves and hand the translator a @LoopBody PoolDocs
-- PoolDocs@ to render.
--
-- This is deliberately a SEPARATE IR from 'NativeExpr'/'SerialExpr': a
-- 'LoopContinue' is control flow, not a value, so it must never flow through the
-- value-@if@ / @typeFof@ / invert-atomize machinery (which is why 'LoopIf' is
-- not 'IfN').
data LoopBody ne se b
  = LoopIf ne (LoopBody ne se b) (LoopBody ne se b)
    -- ^ guard (native Bool), then-branch, else-branch
  | LoopNLetB Int Bind ne (LoopBody ne se b)
    -- ^ @let n<id> = ne@ scoping over the branch that follows
  | LoopSLet Int se (LoopBody ne se b)
    -- ^ @let s<id> = se@ scoping over the branch that follows
  | LoopBase b
    -- ^ a base-case leaf: assign this value as the result and break (a
    -- serial value in a 'LoopS', a native one in a 'LoopN')
  | LoopContinue [(Int, ne)]
    -- ^ a tail back-edge leaf: each loop-carried slot with its new value,
    -- reassigned before the next iteration
  deriving (Show)

-- | Whether every path through a loop body leaves the loop at a base leaf.
loopBodyBreaks :: LoopBody ne se b -> Bool
loopBodyBreaks (LoopIf _ a b) = loopBodyBreaks a && loopBodyBreaks b
loopBodyBreaks (LoopNLetB _ _ _ b) = loopBodyBreaks b
loopBodyBreaks (LoopSLet _ _ b) = loopBodyBreaks b
loopBodyBreaks (LoopBase _) = True
loopBodyBreaks (LoopContinue _) = False

-- | Rewrite a 'LoopBody's native, serial and base leaves. The single source of
-- truth for descending a 'LoopBody'; the rename/map/fold sites derive from
-- 'trimap' / 'trimapM'. ('loopBodyLeaves' below coalesces the leaf kinds.)
trimapM ::
  (Monad m) =>
  (ne -> m ne') ->
  (se -> m se') ->
  (b -> m b') ->
  LoopBody ne se b ->
  m (LoopBody ne' se' b')
trimapM fne fse fb = go
  where
    go (LoopIf ne t e) = LoopIf <$> fne ne <*> go t <*> go e
    go (LoopNLetB i bd ne b) = LoopNLetB i bd <$> fne ne <*> go b
    go (LoopSLet i se b) = LoopSLet i <$> fse se <*> go b
    go (LoopBase x) = LoopBase <$> fb x
    go (LoopContinue nes) = LoopContinue <$> mapM (traverse fne) nes

trimap :: (ne -> ne') -> (se -> se') -> (b -> b') -> LoopBody ne se b -> LoopBody ne' se' b'
trimap fne fse fb = runIdentity . trimapM (pure . fne) (pure . fse) (pure . fb)

-- | Rename a loop-carried slot in every continue of a body.
renameSlot :: Int -> Int -> LoopBody ne se b -> LoopBody ne se b
renameSlot i i' body = case body of
  LoopIf ne t e -> LoopIf ne (renameSlot i i' t) (renameSlot i i' e)
  LoopNLetB j bd ne b -> LoopNLetB j bd ne (renameSlot i i' b)
  LoopSLet j se b -> LoopSLet j se (renameSlot i i' b)
  LoopBase x -> LoopBase x
  LoopContinue xs -> LoopContinue [(if j == i then i' else j, x) | (j, x) <- xs]

-- | First 'LoopContinue' leaf on the body spine (the back-edge reachable
-- without descending into a base).
firstContinue :: LoopBody ne se b -> Maybe [(Int, ne)]
firstContinue (LoopContinue nes) = Just nes
firstContinue (LoopIf _ a b) = case firstContinue a of
  (Just x) -> Just x
  Nothing -> firstContinue b
firstContinue (LoopNLetB _ _ _ b) = firstContinue b
firstContinue (LoopSLet _ _ b) = firstContinue b
firstContinue (LoopBase _) = Nothing

-- | All leaves in traversal order, every kind coalesced (used where the fold
-- treats them as one type, e.g. 'foldlSE').
loopBodyLeaves :: LoopBody a a a -> [a]
loopBodyLeaves (LoopIf ne t e) = ne : loopBodyLeaves t ++ loopBodyLeaves e
loopBodyLeaves (LoopNLetB _ _ ne b) = ne : loopBodyLeaves b
loopBodyLeaves (LoopSLet _ se b) = se : loopBodyLeaves b
loopBodyLeaves (LoopBase se) = [se]
loopBodyLeaves (LoopContinue nes) = map snd nes

foldlSM :: (b -> a -> b) -> b -> SerialManifold_ a -> b
foldlSM f b (SerialManifold_ _ _ _ _ se) = f b se

foldlNM :: (b -> a -> b) -> b -> NativeManifold_ a -> b
foldlNM f b (NativeManifold_ _ _ _ _ ne) = f b ne

foldlSA :: (b -> a -> b) -> b -> SerialArg_ a a -> b
foldlSA f b (SerialArgManifold_ sm) = f b sm
foldlSA f b (SerialArgExpr_ se) = f b se

foldlNA :: (b -> a -> b) -> b -> NativeArg_ a a -> b
foldlNA f b (NativeArgManifold_ nm) = f b nm
foldlNA f b (NativeArgExpr_ ne) = f b ne

foldlSE :: (b -> a -> b) -> b -> SerialExpr_ a a a a a -> b
foldlSE f b (ManS_ x) = f b x
foldlSE f b (AppPoolS_ _ _ xs) = foldl f b xs
foldlSE f b (AppRecS_ _ _ xs) = foldl f b xs
foldlSE f b (AppForeignRecS_ _ _ _ xs) = foldl f b xs
foldlSE f b (CacheBodyS_ _ _ _ _ _ x) = f b x
foldlSE f b (DebugWrapS_ _ _ _ x) = f b x
foldlSE f b (ReturnS_ x) = f b x
foldlSE f b (SerialLetS_ _ x1 x2) = foldl f b [x1, x2]
foldlSE f b (NativeLetS_ _ _ x1 x2) = foldl f b [x1, x2]
foldlSE _ b (LetVarS_ _ _) = b
foldlSE _ b (BndVarS_ _ _) = b
foldlSE f b (SerializeS_ _ x) = f b x
foldlSE f b (LoopS_ _ _ body) = foldl f b (loopBodyLeaves body)

foldlNE :: (b -> a -> b) -> b -> NativeExpr_ a a a a a -> b
foldlNE f b (AppExeN_ _ _ xs) = foldl f b xs
foldlNE f b (PatN_ _ app) = foldl f b app
foldlNE f b (ManN_ x) = f b x
foldlNE f b (ReturnN_ x) = f b x
foldlNE f b (SerialLetN_ _ x1 x2) = foldl f b [x1, x2]
foldlNE f b (NativeLetN_ _ _ x1 x2) = foldl f b [x1, x2]
foldlNE _ b (LetVarN_ _ _ _ _) = b
foldlNE _ b (BndVarN_ _ _ _ _) = b
foldlNE f b (DeserializeN_ _ _ x) = f b x
foldlNE _ b (ExeN_ _ _) = b
foldlNE f b (ListN_ _ _ xs) = foldl f b xs
foldlNE f b (TupleN_ _ xs) = foldl f b xs
foldlNE f b (RecordN_ _ _ _ rs) = foldl (\b' (_, a') -> f b' a') b rs
foldlNE _ b (LogN_ _ _) = b
foldlNE _ b (RealN_ _ _) = b
foldlNE _ b (IntN_ _ _) = b
foldlNE _ b (StrN_ _ _) = b
foldlNE _ b (EnumN_ _ _ _) = b
foldlNE f b (VariantN_ _ _ _ xs) = foldl f b xs
foldlNE _ b (NullN_ _) = b
foldlNE f b (DoBlockN_ _ x) = f b x
foldlNE f b (DebugWrapN_ _ _ _ x) = f b x
foldlNE f b (EvalN_ _ x) = f b x
foldlNE f b (CoerceN_ _ _ x) = f b x
foldlNE f b (IfN_ _ _ c t e) = foldl f b [c, t, e]
foldlNE f b (IntrinsicN_ _ _ _ xs) = foldl f b xs
foldlNE f b (MapOptionalN_ _ _ _ x) = f b x
foldlNE f b (WireToNativeN_ _ _ _ _ xs) = foldl f b xs
foldlNE f b (NativeToWireN_ _ _ x) = f b x
foldlNE f b (LoopN_ _ _ starts body) = foldl f b (map snd starts <> loopBodyLeaves body)

-- | Apply a function to each immediate subexpression. 'PolyExpr' has no
-- fold or 'MFunctor' instance, so this match and 'polySubExprs' are the
-- places that enumerate every constructor's sub-expressions; both are
-- exhaustive, so a new constructor must be added here.
mapPolySubExprsM :: Applicative m => (PolyExpr -> m PolyExpr) -> PolyExpr -> m PolyExpr
mapPolySubExprsM f e = case e of
  PolyManifold l m form k x -> PolyManifold l m form k <$> f x
  PolyRemoteInterface l t is rf x -> PolyRemoteInterface l t is rf <$> f x
  PolyLet i a b -> PolyLet i <$> f a <*> f b
  PolyReturn x -> PolyReturn <$> f x
  PolyApp h xs -> PolyApp <$> f h <*> traverse f xs
  PolyPat g app -> PolyPat g <$> traverse f app
  PolyCacheBody lbl m as x -> PolyCacheBody lbl m as <$> f x
  PolyDebugWrap m as x -> PolyDebugWrap m as <$> f x
  PolyList v ts xs -> PolyList v ts <$> traverse f xs
  PolyTuple v xs -> PolyTuple v <$> traverse (\(t, x) -> (,) t <$> f x) xs
  PolyRecord o v ps rs -> PolyRecord o v ps <$> traverse (\(k, (t, x)) -> (,) k . (,) t <$> f x) rs
  PolyDoBlock t x -> PolyDoBlock t <$> f x
  PolyEval t x -> PolyEval t <$> f x
  PolyCoerce c t x -> PolyCoerce c t <$> f x
  PolyIf a b c -> PolyIf <$> f a <*> f b <*> f c
  PolyLoop t ids x -> PolyLoop t ids <$> f x
  PolyLoopContinue xs -> PolyLoopContinue <$> traverse f xs
  PolyIntrinsic t i xs -> PolyIntrinsic t i <$> traverse f xs
  PolyVariant t n i xs -> PolyVariant t n i <$> traverse f xs
  PolyBndVar {} -> pure e
  PolyLetVar {} -> pure e
  PolyExe {} -> pure e
  PolyLog {} -> pure e
  PolyReal {} -> pure e
  PolyInt {} -> pure e
  PolyStr {} -> pure e
  PolyEnum {} -> pure e
  PolyNull {} -> pure e

mapPolySubExprs :: (PolyExpr -> PolyExpr) -> PolyExpr -> PolyExpr
mapPolySubExprs f = runIdentity . mapPolySubExprsM (Identity . f)

polySubExprs :: PolyExpr -> [PolyExpr]
polySubExprs = getConst . mapPolySubExprsM (\x -> Const [x])

data MonoidFold m a = MonoidFold
  { monoidSerialManifold :: SerialManifold_ (a, SerialExpr) -> m (a, SerialManifold)
  , monoidNativeManifold :: NativeManifold_ (a, NativeExpr) -> m (a, NativeManifold)
  , monoidSerialArg :: SerialArg_ (a, SerialManifold) (a, SerialExpr) -> m (a, SerialArg)
  , monoidNativeArg :: NativeArg_ (a, NativeManifold) (a, NativeExpr) -> m (a, NativeArg)
  , monoidSerialExpr ::
      SerialExpr_ (a, SerialManifold) (a, SerialExpr) (a, NativeExpr) (a, SerialArg) (a, NativeArg) ->
      m (a, SerialExpr)
  , monoidNativeExpr ::
      NativeExpr_ (a, NativeManifold) (a, SerialExpr) (a, NativeExpr) (a, SerialArg) (a, NativeArg) ->
      m (a, NativeExpr)
  }

makeMonoidFoldDefault :: (Monad m) => a -> (a -> a -> a) -> MonoidFold m a
makeMonoidFoldDefault mempty' mappend' =
  MonoidFold
    { monoidSerialManifold = monoidSerialManifold'
    , monoidNativeManifold = monoidNativeManifold'
    , monoidSerialArg = monoidSerialArg'
    , monoidNativeArg = monoidNativeArg'
    , monoidSerialExpr = monoidSerialExpr'
    , monoidNativeExpr = monoidNativeExpr'
    }
  where
    monoidSerialManifold' (SerialManifold_ m lang form headForm (req, ne)) = do
      return (req, SerialManifold m lang form headForm ne)

    monoidNativeManifold' (NativeManifold_ m lang md form (req, ne)) = do
      return (req, NativeManifoldM m lang md form ne)

    monoidSerialArg' (SerialArgManifold_ (req, sm)) = return (req, SerialArgManifold sm)
    monoidSerialArg' (SerialArgExpr_ (req, se)) = return (req, SerialArgExpr se)

    monoidNativeArg' (NativeArgManifold_ (req, nm)) = return (req, NativeArgManifold nm)
    monoidNativeArg' (NativeArgExpr_ (req, ne)) = return (req, NativeArgExpr ne)

    monoidSerialExpr' (ManS_ (req, sm)) = return (req, ManS sm)
    monoidSerialExpr' (AppPoolS_ t p (unzip -> (reqs, es))) = return (foldl mappend' mempty' reqs, AppPoolS t p es)
    monoidSerialExpr' (AppRecS_ t m (unzip -> (reqs, es))) = return (foldl mappend' mempty' reqs, AppRecS t m es)
    monoidSerialExpr' (AppForeignRecS_ t m s (unzip -> (reqs, es))) = return (foldl mappend' mempty' reqs, AppForeignRecS t m s es)
    monoidSerialExpr' (CacheBodyS_ t resSa lbl m args (req, body)) = return (req, CacheBodyS t resSa lbl m args body)
    monoidSerialExpr' (DebugWrapS_ t m args (req, body)) = return (req, DebugWrapS t m args body)
    monoidSerialExpr' (ReturnS_ (req, se)) = return (req, ReturnS se)
    monoidSerialExpr' (SerialLetS_ i (req1, se1) (req2, se2)) = return (mappend' req1 req2, SerialLetS i se1 se2)
    monoidSerialExpr' (NativeLetS_ i bd (req1, ne) (req2, se)) = return (mappend' req1 req2, NativeLetBS i bd ne se)
    monoidSerialExpr' (LetVarS_ mayT i) = return (mempty', LetVarS mayT i)
    monoidSerialExpr' (BndVarS_ mayT i) = return (mempty', BndVarS mayT i)
    monoidSerialExpr' (SerializeS_ s (req, ne)) = return (req, SerializeS s ne)
    monoidSerialExpr' (LoopS_ t ids body) =
      let reqs = loopBodyLeaves (trimap fst fst fst body)
       in return (foldl mappend' mempty' reqs, LoopS t ids (trimap snd snd snd body))

    monoidNativeExpr' (ManN_ (req, nm)) = return (req, ManN nm)
    monoidNativeExpr' (AppExeN_ t exe (unzip -> (reqs, es))) = return (foldl mappend' mempty' reqs, AppExeN t exe es)
    monoidNativeExpr' (PatN_ t app) = return (foldl mappend' mempty' (fmap fst app), PatN t (fmap snd app))
    monoidNativeExpr' (ReturnN_ (req, ne)) = return (req, ReturnN ne)
    monoidNativeExpr' (SerialLetN_ i (req1, se) (req2, ne)) = return (mappend' req1 req2, SerialLetN i se ne)
    monoidNativeExpr' (NativeLetN_ i bd (req1, ne1) (req2, ne2)) = return (mappend' req1 req2, NativeLetBN i bd ne1 ne2)
    monoidNativeExpr' (LetVarN_ t i r o) = return (mempty', LetVarON t i r o)
    monoidNativeExpr' (BndVarN_ t i r o) = return (mempty', BndVarON t i r o)
    monoidNativeExpr' (DeserializeN_ t s (req, e)) = return (req, DeserializeN t s e)
    monoidNativeExpr' (ExeN_ t exe) = return (mempty', ExeN t exe)
    monoidNativeExpr' (ListN_ v t xs) = return (foldl mappend' mempty' (map fst xs), ListN v t (map snd xs))
    monoidNativeExpr' (TupleN_ v xs) = return (foldl mappend' mempty' (map fst xs), TupleN v $ map snd xs)
    monoidNativeExpr' (RecordN_ o v ps rs) =
      return
        ( foldl mappend' mempty' $ map (fst . snd) rs
        , RecordN o v ps (map (second snd) rs)
        )
    monoidNativeExpr' (LogN_ v x) = return (mempty', LogN v x)
    monoidNativeExpr' (RealN_ v x) = return (mempty', RealN v x)
    monoidNativeExpr' (IntN_ v x) = return (mempty', IntN v x)
    monoidNativeExpr' (StrN_ v x) = return (mempty', StrN v x)
    monoidNativeExpr' (EnumN_ v n i) = return (mempty', EnumN v n i)
    monoidNativeExpr' (VariantN_ v n i xs) =
      return (foldl mappend' mempty' (map fst xs), VariantN v n i (map snd xs))
    monoidNativeExpr' (NullN_ v) = return (mempty', NullN v)
    monoidNativeExpr' (DoBlockN_ t (a, ne)) = return (a, DoBlockN t ne)
    monoidNativeExpr' (DebugWrapN_ t m args (a, ne)) = return (a, DebugWrapN t m args ne)
    monoidNativeExpr' (EvalN_ t (a, ne)) = return (a, EvalN t ne)
    monoidNativeExpr' (CoerceN_ c t (a, ne)) = return (a, CoerceN c t ne)
    monoidNativeExpr' (IfN_ t cm (a1, c) (a2, thenE) (a3, elseE)) =
      return (foldl mappend' mempty' [a1, a2, a3], IfNC t cm c thenE elseE)
    monoidNativeExpr' (IntrinsicN_ t intr msch (unzip -> (reqs, es))) =
      return (foldl mappend' mempty' reqs, IntrinsicN t intr msch es)
    monoidNativeExpr' (MapOptionalN_ t wt src (a, ne)) = return (a, MapOptionalN t wt src ne)
    monoidNativeExpr' (WireToNativeN_ t s intr sch (unzip -> (reqs, es))) =
      return (foldl mappend' mempty' reqs, WireToNativeN t s intr sch es)
    monoidNativeExpr' (NativeToWireN_ t s (a, ne)) = return (a, NativeToWireN t s ne)
    monoidNativeExpr' (LoopN_ t sl starts body) =
      let reqs = map (fst . snd) starts <> loopBodyLeaves (trimap fst fst fst body)
       in return (foldl mappend' mempty' reqs, LoopNS t sl (map (second snd) starts) (trimap snd snd snd body))

-- where
--  * m - monad
--  * sm - SerialManifold folded type
--  * nm - NativeManifold
--  * se - SerialExpr
--  * ne - NativeExpr
--  * sr - SerialArg
--  * nr - NativeArg
data FoldManifoldM m sm nm se ne sr nr = FoldManifoldM
  { opSerialManifoldM :: SerialManifold_ se -> m sm
  , opNativeManifoldM :: NativeManifold_ ne -> m nm
  , opSerialExprM :: SerialExpr_ sm se ne sr nr -> m se
  , opNativeExprM :: NativeExpr_ nm se ne sr nr -> m ne
  , opSerialArgM :: SerialArg_ sm se -> m sr
  , opNativeArgM :: NativeArg_ nm ne -> m nr
  }

instance (Monoid a, Monad m, a ~ b, a ~ c, a ~ d, a ~ e, a ~ f) => Defaultable (FoldManifoldM m a b c d e f) where
  defaultValue =
    FoldManifoldM
      { opSerialManifoldM = return . foldlSM mappend mempty
      , opNativeManifoldM = return . foldlNM mappend mempty
      , opSerialExprM = return . foldlSE mappend mempty
      , opNativeExprM = return . foldlNE mappend mempty
      , opSerialArgM = return . foldlSA mappend mempty
      , opNativeArgM = return . foldlNA mappend mempty
      }

instance
  (Monoid a, Monad m, a ~ b, a ~ c, a ~ d, a ~ e, a ~ f) =>
  Defaultable (FoldWithManifoldM m a b c d e f)
  where
  defaultValue =
    FoldWithManifoldM
      { opFoldWithSerialManifoldM = \_ e -> return . foldlSM mappend mempty $ e
      , opFoldWithNativeManifoldM = \_ e -> return . foldlNM mappend mempty $ e
      , opFoldWithSerialExprM = \_ e -> return . foldlSE mappend mempty $ e
      , opFoldWithNativeExprM = \_ e -> return . foldlNE mappend mempty $ e
      , opFoldWithSerialArgM = \_ e -> return . foldlSA mappend mempty $ e
      , opFoldWithNativeArgM = \_ e -> return . foldlNA mappend mempty $ e
      }

data FoldWithManifoldM m sm nm se ne sr nr = FoldWithManifoldM
  { opFoldWithSerialManifoldM :: SerialManifold -> SerialManifold_ se -> m sm
  , opFoldWithNativeManifoldM :: NativeManifold -> NativeManifold_ ne -> m nm
  , opFoldWithSerialExprM :: SerialExpr -> SerialExpr_ sm se ne sr nr -> m se
  , opFoldWithNativeExprM :: NativeExpr -> NativeExpr_ nm se ne sr nr -> m ne
  , opFoldWithSerialArgM :: SerialArg -> SerialArg_ sm se -> m sr
  , opFoldWithNativeArgM :: NativeArg -> NativeArg_ nm ne -> m nr
  }

data SurroundManifoldM m sm nm se ne sr nr = SurroundManifoldM
  { surroundSerialManifoldM :: (SerialManifold -> m sm) -> SerialManifold -> m sm
  , surroundNativeManifoldM :: (NativeManifold -> m nm) -> NativeManifold -> m nm
  , surroundSerialExprM :: (SerialExpr -> m se) -> SerialExpr -> m se
  , surroundNativeExprM :: (NativeExpr -> m ne) -> NativeExpr -> m ne
  , surroundSerialArgM :: (SerialArg -> m sr) -> SerialArg -> m sr
  , surroundNativeArgM :: (NativeArg -> m nr) -> NativeArg -> m nr
  }

instance Defaultable (SurroundManifoldM m sm nm se ne sr nr) where
  defaultValue =
    SurroundManifoldM
      { surroundSerialManifoldM = \f x -> f x
      , surroundNativeManifoldM = \f x -> f x
      , surroundSerialExprM = \f x -> f x
      , surroundNativeExprM = \f x -> f x
      , surroundSerialArgM = \f x -> f x
      , surroundNativeArgM = \f x -> f x
      }

instance (HasTypeF a) => HasTypeM (Maybe a) where
  typeMof (Just x) = Serial (typeFof x)
  typeMof Nothing = Passthrough

class MayHaveTypeF a where
  mayHaveTypeF :: a -> Maybe TypeF

instance MayHaveTypeF TypeF where
  mayHaveTypeF = Just

instance MayHaveTypeF TypeS where
  mayHaveTypeF PassthroughS = Nothing
  mayHaveTypeF (SerialS t) = Just t
  mayHaveTypeF (FunctionS ts t) = FunF <$> mapM mayHaveTypeF ts <*> mayHaveTypeF t

instance MayHaveTypeF TypeM where
  mayHaveTypeF Passthrough = Nothing
  mayHaveTypeF (Serial t) = Just t
  mayHaveTypeF (Native t) = Just t
  mayHaveTypeF (Function ts t) = FunF <$> mapM mayHaveTypeF ts <*> mayHaveTypeF t

data NativeManifold_ ne = NativeManifold_ Int Lang Modes (ManifoldForm (Or TypeS TypeF) TypeF) ne
data SerialManifold_ se
  = SerialManifold_ Int Lang (ManifoldForm (Or TypeS TypeF) TypeS) HeadManifoldForm se
data SerialArg_ sm se = SerialArgManifold_ sm | SerialArgExpr_ se
data NativeArg_ nm ne = NativeArgManifold_ nm | NativeArgExpr_ ne

typeMofRs :: [Arg (Or TypeS TypeF)] -> [Arg TypeM]
typeMofRs rs = concat [[Arg i t | t <- bilist typeMof typeMof orT] | (Arg i orT) <- rs]

typeMofForm :: (HasTypeM t) => ManifoldForm (Or TypeS TypeF) t -> [Arg TypeM]
typeMofForm =
  concat . abilist (\i r -> [Arg i t | t <- bilist typeMof typeMof r]) (\i r -> [Arg i (typeMof r)])

data SerialExpr_ sm se ne sr nr
  = ManS_ sm
  | AppPoolS_ TypeF PoolCall [sr]
  | AppRecS_ TypeF Int [se]
  | AppForeignRecS_ TypeF Int Socket [se]
  | CacheBodyS_ TypeF SerialAST Text Int [(Arg TypeM, SerialAST)] se
  | DebugWrapS_ TypeF Int [(Arg TypeM, SerialAST)] se
  | ReturnS_ se
  | SerialLetS_ Int se se
  | NativeLetS_ Int Bind ne se
  | LetVarS_ (Maybe TypeF) Int
  | BndVarS_ (Maybe TypeF) Int
  | SerializeS_ SerialAST ne
  | LoopS_ TypeF [Int] (LoopBody ne se se)

data NativeExpr_ nm se ne sr nr
  = AppExeN_ TypeF ExecutableExpressionPool [nr]
  | PatN_ TypeF (PatApp nr)
  | ManN_ nm
  | ReturnN_ ne
  | SerialLetN_ Int se ne
  | NativeLetN_ Int Bind ne ne
  | LetVarN_ TypeF Int VarRead Transfer
  | BndVarN_ TypeF Int VarRead Transfer
  | DeserializeN_ TypeF SerialAST se
  | ExeN_ TypeF ExecutableExpressionPool
  | -- data types
    ListN_ FVar [ArgF] [ne]
  | TupleN_ FVar [ne]
  | RecordN_ NamType FVar [ArgF] [(Key, ne)]
  | LogN_ FVar Bool
  | RealN_ FVar RealLit
  | IntN_ FVar Integer
  | StrN_ FVar Text
  | EnumN_ TypeF Text Int
  | VariantN_ TypeF Text Int [ne]
  -- See @PolyNull@ / @NullN@ for the rationale: store @TypeF@ not @FVar@.
  | NullN_ TypeF
  | DoBlockN_ TypeF ne
  | DebugWrapN_ TypeF Int [(Arg TypeM, SerialAST)] ne
  | EvalN_ TypeF ne
  | CoerceN_ Coercion TypeF ne
  | IfN_ TypeF CondMode ne ne ne
  | IntrinsicN_ TypeF Intrinsic IntrSlot [ne]
  | MapOptionalN_ TypeF TypeF Source ne
  | WireToNativeN_ TypeF SerialAST Intrinsic WireSchema [ne]
  | NativeToWireN_ TypeF SerialAST ne
  | LoopN_ TypeF Slots [(Int, ne)] (LoopBody ne se ne)

manifoldFoldToFoldWith :: FoldManifoldM m sm nm se ne sr nr -> FoldWithManifoldM m sm nm se ne sr nr
manifoldFoldToFoldWith fm =
  FoldWithManifoldM
    { opFoldWithSerialManifoldM = \_ e -> opSerialManifoldM fm e
    , opFoldWithNativeManifoldM = \_ e -> opNativeManifoldM fm e
    , opFoldWithSerialExprM = \_ e -> opSerialExprM fm e
    , opFoldWithNativeExprM = \_ e -> opNativeExprM fm e
    , opFoldWithSerialArgM = \_ e -> opSerialArgM fm e
    , opFoldWithNativeArgM = \_ e -> opNativeArgM fm e
    }

foldSerialManifoldM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> SerialManifold -> m sm
foldSerialManifoldM = surroundFoldSerialManifoldM defaultValue . manifoldFoldToFoldWith

foldNativeManifoldM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> NativeManifold -> m nm
foldNativeManifoldM = surroundFoldNativeManifoldM defaultValue . manifoldFoldToFoldWith

foldSerialArgM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> SerialArg -> m sr
foldSerialArgM = surroundFoldSerialArgM defaultValue . manifoldFoldToFoldWith

foldNativeArgM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> NativeArg -> m nr
foldNativeArgM = surroundFoldNativeArgM defaultValue . manifoldFoldToFoldWith

foldSerialExprM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> SerialExpr -> m se
foldSerialExprM = surroundFoldSerialExprM defaultValue . manifoldFoldToFoldWith

foldNativeExprM :: (Monad m) => FoldManifoldM m sm nm se ne sr nr -> NativeExpr -> m ne
foldNativeExprM = surroundFoldNativeExprM defaultValue . manifoldFoldToFoldWith

foldWithSerialManifoldM ::
  (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> SerialManifold -> m sm
foldWithSerialManifoldM = surroundFoldSerialManifoldM defaultValue

foldWithNativeManifoldM ::
  (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> NativeManifold -> m nm
foldWithNativeManifoldM = surroundFoldNativeManifoldM defaultValue

foldWithSerialArgM :: (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> SerialArg -> m sr
foldWithSerialArgM = surroundFoldSerialArgM defaultValue

foldWithNativeArgM :: (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> NativeArg -> m nr
foldWithNativeArgM = surroundFoldNativeArgM defaultValue

foldWithSerialExprM :: (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> SerialExpr -> m se
foldWithSerialExprM = surroundFoldSerialExprM defaultValue

foldWithNativeExprM :: (Monad m) => FoldWithManifoldM m sm nm se ne sr nr -> NativeExpr -> m ne
foldWithNativeExprM = surroundFoldNativeExprM defaultValue

surroundFoldSerialManifoldM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  SerialManifold ->
  m sm
surroundFoldSerialManifoldM sfm fm = surroundSerialManifoldM sfm f
  where
    f full@(SerialManifold m lang form headForm e) = do
      e' <- surroundFoldSerialExprM sfm fm e
      opFoldWithSerialManifoldM fm full $ SerialManifold_ m lang form headForm e'

surroundFoldNativeManifoldM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  NativeManifold ->
  m nm
surroundFoldNativeManifoldM sfm fm = surroundNativeManifoldM sfm f
  where
    f full@(NativeManifoldM m lang md form e) = do
      e' <- surroundFoldNativeExprM sfm fm e
      opFoldWithNativeManifoldM fm full $ NativeManifold_ m lang md form e'

surroundFoldSerialArgM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  SerialArg ->
  m sr
surroundFoldSerialArgM sfm fm = surroundSerialArgM sfm f
  where
    f full@(SerialArgManifold sm) = do
      sm' <- surroundFoldSerialManifoldM sfm fm sm
      opFoldWithSerialArgM fm full $ SerialArgManifold_ sm'
    f full@(SerialArgExpr se) = do
      se' <- surroundFoldSerialExprM sfm fm se
      opFoldWithSerialArgM fm full $ SerialArgExpr_ se'

surroundFoldNativeArgM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  NativeArg ->
  m nr
surroundFoldNativeArgM sfm fm = surroundNativeArgM sfm f
  where
    f full@(NativeArgManifold nm) = do
      nm' <- surroundFoldNativeManifoldM sfm fm nm
      opFoldWithNativeArgM fm full $ NativeArgManifold_ nm'
    f full@(NativeArgExpr ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeArgM fm full $ NativeArgExpr_ ne'

surroundFoldSerialExprM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  SerialExpr ->
  m se
surroundFoldSerialExprM sfm fm = surroundSerialExprM sfm f
  where
    f full@(ManS e) = do
      e' <- surroundFoldSerialManifoldM sfm fm e
      opFoldWithSerialExprM fm full $ ManS_ e'
    f full@(AppPoolS t pool es) = do
      es' <- mapM (surroundFoldSerialArgM sfm fm) es
      opFoldWithSerialExprM fm full $ AppPoolS_ t pool es'
    f full@(AppRecS t m es) = do
      es' <- mapM (surroundFoldSerialExprM sfm fm) es
      opFoldWithSerialExprM fm full $ AppRecS_ t m es'
    f full@(AppForeignRecS t m s es) = do
      es' <- mapM (surroundFoldSerialExprM sfm fm) es
      opFoldWithSerialExprM fm full $ AppForeignRecS_ t m s es'
    f full@(LoopS t ids body) = do
      body' <- trimapM (surroundFoldNativeExprM sfm fm) (surroundFoldSerialExprM sfm fm) (surroundFoldSerialExprM sfm fm) body
      opFoldWithSerialExprM fm full $ LoopS_ t ids body'
    f full@(CacheBodyS t resSa lbl m args body) = do
      body' <- surroundFoldSerialExprM sfm fm body
      opFoldWithSerialExprM fm full $ CacheBodyS_ t resSa lbl m args body'
    f full@(DebugWrapS t m args body) = do
      body' <- surroundFoldSerialExprM sfm fm body
      opFoldWithSerialExprM fm full $ DebugWrapS_ t m args body'
    f full@(ReturnS e) = do
      e' <- surroundFoldSerialExprM sfm fm e
      opFoldWithSerialExprM fm full $ ReturnS_ e'
    f full@(SerialLetS i sa sb) = do
      sa' <- surroundFoldSerialExprM sfm fm sa
      sb' <- surroundFoldSerialExprM sfm fm sb
      opFoldWithSerialExprM fm full $ SerialLetS_ i sa' sb'
    f full@(NativeLetBS i bd na sb) = do
      sa' <- surroundFoldNativeExprM sfm fm na
      nb' <- surroundFoldSerialExprM sfm fm sb
      opFoldWithSerialExprM fm full $ NativeLetS_ i bd sa' nb'
    f full@(LetVarS t i) = opFoldWithSerialExprM fm full (LetVarS_ t i)
    f full@(BndVarS t i) = opFoldWithSerialExprM fm full (BndVarS_ t i)
    f full@(SerializeS s e) = do
      e' <- surroundFoldNativeExprM sfm fm e
      opFoldWithSerialExprM fm full $ SerializeS_ s e'

surroundFoldNativeExprM ::
  (Monad m) =>
  SurroundManifoldM m sm nm se ne sr nr ->
  FoldWithManifoldM m sm nm se ne sr nr ->
  NativeExpr ->
  m ne
surroundFoldNativeExprM sfm fm = surroundNativeExprM sfm f
  where
    f full@(AppExeN t exe nativeArgs) = do
      nativeArgs' <- mapM (surroundFoldNativeArgM sfm fm) nativeArgs
      opFoldWithNativeExprM fm full $ AppExeN_ t exe nativeArgs'
    f full@(PatN t app) = do
      app' <- mapM (surroundFoldNativeArgM sfm fm) app
      opFoldWithNativeExprM fm full $ PatN_ t app'
    f full@(ManN nativeManifold) = do
      nativeManifold' <- surroundFoldNativeManifoldM sfm fm nativeManifold
      opFoldWithNativeExprM fm full $ ManN_ nativeManifold'
    f full@(ReturnN ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full $ ReturnN_ ne'
    f full@(SerialLetN i se1 ne2) = do
      se1' <- surroundFoldSerialExprM sfm fm se1
      ne2' <- surroundFoldNativeExprM sfm fm ne2
      opFoldWithNativeExprM fm full (SerialLetN_ i se1' ne2')
    f full@(NativeLetBN i bd ne1 ne2) = do
      ne1' <- surroundFoldNativeExprM sfm fm ne1
      ne2' <- surroundFoldNativeExprM sfm fm ne2
      opFoldWithNativeExprM fm full (NativeLetN_ i bd ne1' ne2')
    f full@(LetVarON t i r o) = opFoldWithNativeExprM fm full (LetVarN_ t i r o)
    f full@(BndVarON t i r o) = opFoldWithNativeExprM fm full (BndVarN_ t i r o)
    f full@(DeserializeN t s se) = do
      se' <- surroundFoldSerialExprM sfm fm se
      opFoldWithNativeExprM fm full (DeserializeN_ t s se')
    f full@(ExeN t exe) = opFoldWithNativeExprM fm full (ExeN_ t exe)
    f full@(ListN v t nes) = do
      nes' <- mapM (surroundFoldNativeExprM sfm fm) nes
      opFoldWithNativeExprM fm full (ListN_ v t nes')
    f full@(TupleN t nes) = do
      nes' <- mapM (surroundFoldNativeExprM sfm fm) nes
      opFoldWithNativeExprM fm full (TupleN_ t nes')
    f full@(RecordN o n ps rs) = do
      rs' <- mapM (onSndM (surroundFoldNativeExprM sfm fm)) rs
      opFoldWithNativeExprM fm full (RecordN_ o n ps rs')
      where
        onSndM :: (Monad m) => (b -> m b') -> (a, b) -> m (a, b')
        onSndM g (a, b) = (,) a <$> g b
    f full@(LogN t x) = opFoldWithNativeExprM fm full (LogN_ t x)
    f full@(RealN t x) = opFoldWithNativeExprM fm full (RealN_ t x)
    f full@(IntN t x) = opFoldWithNativeExprM fm full (IntN_ t x)
    f full@(StrN t x) = opFoldWithNativeExprM fm full (StrN_ t x)
    f full@(EnumN t n i) = opFoldWithNativeExprM fm full (EnumN_ t n i)
    f full@(VariantN t n i xs) = do
      xs' <- mapM f xs
      opFoldWithNativeExprM fm full (VariantN_ t n i xs')
    f full@(NullN t) = opFoldWithNativeExprM fm full (NullN_ t)
    f full@(DoBlockN t ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (DoBlockN_ t ne')
    f full@(DebugWrapN t m args ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (DebugWrapN_ t m args ne')
    f full@(EvalN t ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (EvalN_ t ne')
    f full@(CoerceN c t ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (CoerceN_ c t ne')
    f full@(IfNC t cm cond thenE elseE) = do
      cond' <- surroundFoldNativeExprM sfm fm cond
      thenE' <- surroundFoldNativeExprM sfm fm thenE
      elseE' <- surroundFoldNativeExprM sfm fm elseE
      opFoldWithNativeExprM fm full (IfN_ t cm cond' thenE' elseE')
    f full@(IntrinsicN t intr msch nes) = do
      nes' <- mapM (surroundFoldNativeExprM sfm fm) nes
      opFoldWithNativeExprM fm full (IntrinsicN_ t intr msch nes')
    f full@(MapOptionalN t wt src ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (MapOptionalN_ t wt src ne')
    f full@(WireToNativeN t sa intr sch nes) = do
      nes' <- mapM (surroundFoldNativeExprM sfm fm) nes
      opFoldWithNativeExprM fm full (WireToNativeN_ t sa intr sch nes')
    f full@(NativeToWireN t sa ne) = do
      ne' <- surroundFoldNativeExprM sfm fm ne
      opFoldWithNativeExprM fm full (NativeToWireN_ t sa ne')
    f full@(LoopNS t sl starts body) = do
      starts' <- mapM (\(i, e) -> (,) i <$> surroundFoldNativeExprM sfm fm e) starts
      body' <- trimapM (surroundFoldNativeExprM sfm fm) (surroundFoldSerialExprM sfm fm) (surroundFoldNativeExprM sfm fm) body
      opFoldWithNativeExprM fm full (LoopN_ t sl starts' body')

class HasTypeF a where
  typeFof :: a -> TypeF

instance HasTypeF TypeF where
  typeFof = id

instance HasTypeF NativeExpr where
  typeFof (ManN nm) = typeFof nm
  typeFof (AppExeN t _ _) = t
  typeFof (PatN t _) = t
  typeFof (ReturnN e) = typeFof e
  typeFof (SerialLetN _ _ e) = typeFof e
  typeFof (NativeLetBN _ _ _ e) = typeFof e
  typeFof (LetVarON t _ _ _) = t
  typeFof (BndVarON t _ _ _) = t
  typeFof (DeserializeN t _ _) = t
  typeFof (ExeN t _) = t
  typeFof (ListN v args _) = AppF (VarF v) args
  typeFof (TupleN v (map typeFof -> ps)) = AppF (VarF v) (map TyA ps)
  typeFof (RecordN o n ps (map (second typeFof) -> rs)) = NamF o n ps rs
  typeFof (LogN v _) = VarF v
  typeFof (RealN v _) = VarF v
  typeFof (IntN v _) = VarF v
  typeFof (StrN v _) = VarF v
  -- The constructor names travel with the type here for the same reason
  -- they do in 'EnumF': a backend needs them to render the value.
  typeFof (EnumN t _ _) = t
  typeFof (VariantN t _ _ _) = t
  typeFof (NullN t) = t
  typeFof (DoBlockN t _) = t
  typeFof (DebugWrapN t _ _ _) = t
  typeFof (EvalN t _) = t
  typeFof (CoerceN _ t _) = t
  typeFof (IfNC t _ _ _ _) = t
  typeFof (IntrinsicN t _ _ _) = t
  typeFof (MapOptionalN t _ _ _) = t
  typeFof (WireToNativeN t _ _ _ _) = t
  typeFof (NativeToWireN t _ _) = t
  typeFof (LoopNS t _ _ _) = t

class HasTypeM e where
  typeMof :: e -> TypeM

instance HasTypeM TypeM where
  typeMof = id

instance HasTypeM TypeF where
  typeMof (FunF ts t) = Function (map typeMof ts) (typeMof t)
  typeMof (UnkF _) = Passthrough
  typeMof t = Native t

instance HasTypeM NativeExpr where
  typeMof = typeMof . typeFof

instance HasTypeS TypeF where
  typeSof (FunF ts t) = FunctionS (map typeMof ts) (typeSof t)
  typeSof t = SerialS t

instance HasTypeS (Maybe TypeF) where
  typeSof (Just t) = typeSof t
  typeSof Nothing = PassthroughS

-- | A closure manifold ('ManifoldPart' / 'ManifoldPass') is a function from
-- its bound arguments to its return type; with no bound arguments it is a
-- suspension, a function of no arguments. A saturated manifold is just its
-- return type. Mirrors 'typeMof'/'typeSof', which build the function type
-- from the form; without this a closure reports its result type and the
-- serialization machinery mistakes it for a serializable value.
instance HasTypeF NativeManifold where
  typeFof (NativeManifoldM _ _ _ form ne)
    | isClosureForm form = FunF (map val (manifoldBound form)) (typeFof ne)
    | otherwise = typeFof ne

instance HasTypeS SerialExpr where
  typeSof (ManS sm) = typeSof sm
  typeSof (AppPoolS t _ sargs) = FunctionS (map typeMof sargs) (SerialS t)
  typeSof (AppRecS t _ _) = SerialS t
  typeSof (AppForeignRecS t _ _ _) = SerialS t
  typeSof (CacheBodyS t _ _ _ _ _) = SerialS t
  typeSof (DebugWrapS t _ _ _) = SerialS t
  typeSof (ReturnS e) = typeSof e
  typeSof (SerialLetS _ _ e) = typeSof e
  typeSof (NativeLetBS _ _ _ e) = typeSof e
  typeSof (LetVarS t _) = maybe PassthroughS SerialS t
  typeSof (BndVarS t _) = maybe PassthroughS SerialS t
  typeSof (SerializeS _ e) = SerialS (typeFof e)
  typeSof (LoopS t _ _) = SerialS t

instance HasTypeM SerialExpr where
  typeMof = typeMof . typeSof

instance HasTypeM NativeManifold where
  typeMof (NativeManifoldM _ _ _ form e) = typeOfManifold form (typeMof e)

instance HasTypeM SerialManifold where
  typeMof (SerialManifold _ _ form _ e) = typeOfManifold form (typeMof e)

instance HasTypeS SerialManifold where
  typeSof (SerialManifold _ _ form _ e) =
    let inputTypes = concat $ bilist (bilist typeMof typeMof) (return . typeMof) form
     in case inputTypes of
          [] -> typeSof e
          _ -> FunctionS inputTypes (typeSof e)

instance HasTypeS SerialArg where
  typeSof (SerialArgManifold x) = typeSof x
  typeSof (SerialArgExpr x) = typeSof x

typeOfManifold :: (HasTypeM e) => ManifoldForm (Or TypeS TypeF) e -> TypeM -> TypeM
typeOfManifold form outputType =
  let inputTypes = concat $ bilist (bilist typeMof typeMof) (return . typeMof) form
   in case inputTypes of
        [] -> outputType
        _ -> Function inputTypes outputType

instance HasTypeM SerialArg where
  typeMof (SerialArgManifold sm) = typeMof sm
  typeMof (SerialArgExpr e) = typeMof e

instance HasTypeM NativeArg where
  typeMof (NativeArgManifold sm) = typeMof sm
  typeMof (NativeArgExpr e) = typeMof e

{- | Generate one or two types from an ArgType. These types may be native,
serial, or (serial, native) (in that order). The serial types are rendered in
the serial form, currently strings. Note that this operation erases the type
annotation for the serial type, if it exists.
-}
argTypesToTypeM :: ArgTypes -> [TypeM]
argTypesToTypeM (SerialOnly (typeMof -> t)) = [t]
argTypesToTypeM (NativeOnly (typeMof -> t)) = [t]
argTypesToTypeM (SerialAndNative t) = argTypesToTypeM (SerialOnly (SerialS t)) <> argTypesToTypeM (NativeOnly t)

data ManifoldMap = ManifoldMap
  { mapSerialManifold :: SerialManifold -> SerialManifold
  , mapNativeManifold :: NativeManifold -> NativeManifold
  , mapSerialExpr :: SerialExpr -> SerialExpr
  , mapNativeExpr :: NativeExpr -> NativeExpr
  , mapSerialArg :: SerialArg -> SerialArg
  , mapNativeArg :: NativeArg -> NativeArg
  }

instance Defaultable ManifoldMap where
  defaultValue =
    ManifoldMap
      { mapSerialManifold = id
      , mapNativeManifold = id
      , mapSerialExpr = id
      , mapNativeExpr = id
      , mapSerialArg = id
      , mapNativeArg = id
      }

data GateMap = GateMap
  { gateSerialManifold :: SerialManifold -> Bool
  , gateNativeManifold :: NativeManifold -> Bool
  , gateSerialExpr :: SerialExpr -> Bool
  , gateNativeExpr :: NativeExpr -> Bool
  , gateSerialArg :: SerialArg -> Bool
  , gateNativeArg :: NativeArg -> Bool
  }

instance Defaultable GateMap where
  defaultValue =
    GateMap
      { gateSerialManifold = const True
      , gateNativeManifold = const True
      , gateSerialExpr = const True
      , gateNativeExpr = const True
      , gateSerialArg = const True
      , gateNativeArg = const True
      }

class MFunctor a where
  mgatedMap :: GateMap -> ManifoldMap -> a -> a

  mmap :: ManifoldMap -> a -> a
  mmap = mgatedMap defaultValue

instance MFunctor NativeManifold where
  mgatedMap g f nm@(NativeManifoldM m l md form ne)
    | gateNativeManifold g nm = mapNativeManifold f $ NativeManifoldM m l md form (mgatedMap g f ne)
    | otherwise = mapNativeManifold f nm

instance MFunctor SerialManifold where
  mgatedMap g f sm@(SerialManifold m l form headForm se)
    | gateSerialManifold g sm =
        mapSerialManifold f $ SerialManifold m l form headForm (mgatedMap g f se)
    | otherwise = mapSerialManifold f sm

instance MFunctor SerialArg where
  mgatedMap g f sr
    | gateSerialArg g sr = case sr of
        (SerialArgManifold sm) -> mapSerialArg f $ SerialArgManifold (mgatedMap g f sm)
        (SerialArgExpr se) -> mapSerialArg f $ SerialArgExpr (mgatedMap g f se)
    | otherwise = mapSerialArg f sr

instance MFunctor NativeArg where
  mgatedMap g f nr
    | gateNativeArg g nr = case nr of
        (NativeArgManifold nm) -> mapNativeArg f $ NativeArgManifold (mgatedMap g f nm)
        (NativeArgExpr ne) -> mapNativeArg f $ NativeArgExpr (mgatedMap g f ne)
    | otherwise = mapNativeArg f nr

instance MFunctor SerialExpr where
  mgatedMap g f se0
    | gateSerialExpr g se0 = case se0 of
        (ManS sm) -> mapSerialExpr f $ ManS (mgatedMap g f sm)
        (AppPoolS t p serialArgs) -> mapSerialExpr f $ AppPoolS t p (map (mgatedMap g f) serialArgs)
        (AppRecS t m es) -> mapSerialExpr f $ AppRecS t m (map (mgatedMap g f) es)
        (AppForeignRecS t m s es) -> mapSerialExpr f $ AppForeignRecS t m s (map (mgatedMap g f) es)
        (CacheBodyS t resSa lbl m args body) -> mapSerialExpr f $ CacheBodyS t resSa lbl m args (mgatedMap g f body)
        (DebugWrapS t m args body) -> mapSerialExpr f $ DebugWrapS t m args (mgatedMap g f body)
        (ReturnS se) -> mapSerialExpr f $ ReturnS (mgatedMap g f se)
        (SerialLetS i se1 se2) -> mapSerialExpr f $ SerialLetS i (mgatedMap g f se1) (mgatedMap g f se2)
        (NativeLetBS i bd ne1 se2) -> mapSerialExpr f $ NativeLetBS i bd (mgatedMap g f ne1) (mgatedMap g f se2)
        e@(LetVarS _ _) -> mapSerialExpr f e
        e@(BndVarS _ _) -> mapSerialExpr f e
        (SerializeS s ne) -> mapSerialExpr f $ SerializeS s (mgatedMap g f ne)
        (LoopS t ids body) -> mapSerialExpr f $ LoopS t ids (trimap (mgatedMap g f) (mgatedMap g f) (mgatedMap g f) body)
    | otherwise = mapSerialExpr f se0

-- WARNING - mapping must not change the type of any argument
instance MFunctor NativeExpr where
  mgatedMap g f ne0
    | gateNativeExpr g ne0 = case ne0 of
        (AppExeN t exe nativeArgs) -> mapNativeExpr f $ AppExeN t exe (map (mgatedMap g f) nativeArgs)
        (PatN t app) -> mapNativeExpr f $ PatN t (fmap (mgatedMap g f) app)
        (ManN nm) -> mapNativeExpr f $ ManN (mgatedMap g f nm)
        (ReturnN ne) -> mapNativeExpr f $ ReturnN (mgatedMap g f ne)
        (SerialLetN i se ne) -> mapNativeExpr f $ SerialLetN i (mgatedMap g f se) (mgatedMap g f ne)
        (NativeLetBN i bd ne1 ne2) -> mapNativeExpr f $ NativeLetBN i bd (mgatedMap g f ne1) (mgatedMap g f ne2)
        e@LetVarON {} -> mapNativeExpr f e
        e@BndVarON {} -> mapNativeExpr f e
        (DeserializeN t s se) -> mapNativeExpr f $ DeserializeN t s (mgatedMap g f se)
        e@(ExeN _ _) -> mapNativeExpr f e
        (ListN v t nes) -> mapNativeExpr f $ ListN v t (map (mgatedMap g f) nes)
        (TupleN v xs) -> mapNativeExpr f $ TupleN v (map (mgatedMap g f) xs)
        (RecordN o v ps rs) -> mapNativeExpr f $ RecordN o v ps (map (second (mgatedMap g f)) rs)
        e@(LogN _ _) -> mapNativeExpr f e
        e@(RealN _ _) -> mapNativeExpr f e
        e@(IntN _ _) -> mapNativeExpr f e
        e@(StrN _ _) -> mapNativeExpr f e
        e@(EnumN _ _ _) -> mapNativeExpr f e
        (VariantN t n i xs) -> mapNativeExpr f $ VariantN t n i (map (mgatedMap g f) xs)
        e@(NullN _) -> mapNativeExpr f e
        (DoBlockN t ne) -> mapNativeExpr f $ DoBlockN t (mgatedMap g f ne)
        (DebugWrapN t m args ne) -> mapNativeExpr f $ DebugWrapN t m args (mgatedMap g f ne)
        (EvalN t ne) -> mapNativeExpr f $ EvalN t (mgatedMap g f ne)
        (CoerceN c t ne) -> mapNativeExpr f $ CoerceN c t (mgatedMap g f ne)
        (IfNC t cm c thenE elseE) -> mapNativeExpr f $ IfNC t cm (mgatedMap g f c) (mgatedMap g f thenE) (mgatedMap g f elseE)
        (IntrinsicN t intr msch nes) -> mapNativeExpr f $ IntrinsicN t intr msch (map (mgatedMap g f) nes)
        (MapOptionalN t wt src ne) -> mapNativeExpr f $ MapOptionalN t wt src (mgatedMap g f ne)
        (WireToNativeN t s intr sch nes) -> mapNativeExpr f $ WireToNativeN t s intr sch (map (mgatedMap g f) nes)
        (NativeToWireN t s ne) -> mapNativeExpr f $ NativeToWireN t s (mgatedMap g f ne)
        (LoopNS t sl starts body) -> mapNativeExpr f $ LoopNS t sl (map (second (mgatedMap g f)) starts) (trimap (mgatedMap g f) (mgatedMap g f) (mgatedMap g f) body)
    | otherwise = mapNativeExpr f ne0

instance (Pretty a) => Pretty (Arg a) where
  pretty (Arg i x) = "x" <> pretty i <> braces (pretty x)

instance Pretty TypeF where
  pretty (UnkF v) = "*" <> pretty v
  pretty (VarF v) = pretty v
  pretty (FunF ts t) = parens (hsep (punctuate " ->" (map pretty (ts <> [t]))))
  pretty (AppF t ts) = parens (hsep (pretty t : map pretty ts))
  pretty (NamF _ v _ rs) =
    pretty v
      <+> encloseSep "{" "}" ", " [pretty k <+> "::" <+> pretty t | (k, t) <- rs]
  pretty (RecF v []) = "^" <> pretty v
  pretty (RecF v ps) = "^" <> pretty v <> angles (hsep (map pretty ps))
  pretty (EnumF v ps ns) =
    pretty v <+> hsep (map pretty ps) <+> encloseSep "{" "}" " | " (map pretty (armNames ns))
  pretty (VariantF v ps as) =
    pretty v <+> hsep (map pretty ps)
      <+> encloseSep "{" "}" " | " [pretty n <+> hsep (map pretty ts) | (n, ts) <- as]
  pretty (OptionalF t) = "?" <> pretty t

instance Pretty KArgF where
  pretty (NatLitK n) = pretty n
  pretty (VoidK _) = "_"
  pretty (StrLitK s) = dquotes (pretty s)
  pretty (RowK cols) = encloseSep "{" "}" ", " [pretty k <+> "=" <+> pretty t | (k, t) <- cols]

instance Pretty TypeM where
  pretty Passthrough = "Passthrough"
  pretty (Serial c) = "Serial{" <> pretty c <> "}"
  pretty (Native c) = "Native{" <> pretty c <> "}"
  pretty (Function ts t) =
    nest 4 (vsep $ ["Function{"] <> map (\x -> pretty x <+> "->") ts <> [pretty t <> "}"])

instance Pretty TypeS where
  pretty PassthroughS = "PassthroughS"
  pretty (SerialS t) = "SeralS{" <> pretty t <> "}"
  pretty (FunctionS ts t) =
    nest 4 (vsep $ ["Function{"] <> map (\x -> pretty x <+> "->") ts <> [pretty t <> "}"])

instance Pretty PolyHead where
  pretty _ = "PolyHead stub"

instance Pretty PolyExpr where
  pretty (PolyManifold _ _ _ _ _) = "PolyManifold"
  pretty (PolyRemoteInterface _ _ _ _ _) = "PolyRemoteInterface"
  pretty (PolyLet i e1 e2) = "PolyLet<" <> pretty i <> ">" <+> list [pretty e1, pretty e2]
  pretty (PolyReturn e) = "PolyReturn" <+> parens (pretty e)
  pretty (PolyApp e es) = "PolyApp" <+> list (map pretty (e : es))
  pretty (PolyPat _ app) = "PolyPat" <+> pretty (patAppPattern app) <+> list (map pretty (toList app))
  pretty (PolyCacheBody lbl m _ e) =
    "PolyCacheBody<" <> pretty lbl <> ":" <> pretty m <> ">" <+> parens (pretty e)
  pretty (PolyDebugWrap m _ e) =
    "PolyDebugWrap<" <> pretty m <> ">" <+> parens (pretty e)
  pretty (PolyBndVar _ _) = "PolyBndVar"
  pretty (PolyLetVar _ _) = "PolyLetVar"
  pretty (PolyExe _ (SrcCallP _ src)) = "PolyExe<" <> pretty (srcAlias src) <> ">"
  pretty (PolyExe _ (LocalCallP _)) = "PolyExe<local>"
  pretty (PolyExe _ (PapplyP _)) = "PolyExe<papply>"
  pretty (PolyExe _ (RecCallP i _)) = "PolyExe<rec_m" <> pretty i <> ">"
  pretty (PolyList _ _ _) = "PolyList"
  pretty (PolyTuple _ xs) = "PolyTuple" <+> pretty (length xs)
  pretty (PolyRecord _ _ _ _) = "PolyRecord"
  pretty (PolyLog _ _) = "PolyLog"
  pretty (PolyReal _ _) = "PolyReal"
  pretty (PolyInt _ _) = "PolyInt"
  pretty (PolyStr _ _) = "PolyStr"
  pretty (PolyEnum _ n _) = "PolyEnum" <> parens (pretty n)
  pretty (PolyVariant _ n _ xs) = "PolyVariant" <> parens (pretty n) <> tupled (map pretty xs)
  pretty (PolyNull _) = "PolyNull"
  pretty (PolyDoBlock _ e) = "PolyDoBlock" <+> pretty e
  pretty (PolyEval _ e) = "PolyEval" <+> pretty e
  pretty (PolyCoerce _ _ e) = "PolyCoerce" <+> pretty e
  pretty (PolyIf c t e) = "PolyIf" <+> pretty c <+> pretty t <+> pretty e
  pretty (PolyLoop _ ids e) = "PolyLoop" <> list (map pretty ids) <+> parens (pretty e)
  pretty (PolyLoopContinue es) = "PolyLoopContinue" <+> list (map pretty es)
  pretty (PolyIntrinsic _ intr es) = "@" <> pretty (intrinsicName intr) <+> list (map pretty es)

instance Pretty MonoExpr where
  pretty (MonoManifold i form _ e) =
    block 4 ("m" <> pretty i <> tupled (abilist contextArg boundArg form)) (pretty e)
    where
      contextArg j _ = "c" <> pretty j
      boundArg j _ = "b" <> pretty j
  pretty (MonoPoolCall t i _ _ _) = "PoolCall" <> parens (pretty i) <> parens (pretty t)
  pretty (MonoLet i e1 e2) = vsep ["let" <+> "x" <> pretty i <+> "=" <+> pretty e1, pretty e2]
  pretty (MonoLetVar t i) = parens $ "x" <> pretty i <> " :: " <> pretty t
  pretty (MonoReturn e) = "return" <> parens (pretty e)
  pretty (MonoApp e es) = parens (pretty e) <+> hsep (map (parens . pretty) es)
  pretty (MonoPat _ app) = pretty (patAppPattern app) <+> hsep (map (parens . pretty) (toList app))
  pretty (MonoCacheBody lbl m _ e) =
    "cache<" <> pretty lbl <> ":" <> pretty m <> ">" <+> parens (pretty e)
  pretty (MonoDebugWrap m _ e) =
    "debug<" <> pretty m <> ">" <+> parens (pretty e)
  pretty (MonoExe _ exe) = pretty exe
  pretty (MonoBndVar (A _) i) = parens $ "x" <> pretty i <+> ":" <+> "<unknown>"
  pretty (MonoBndVar (B t) i) = parens $ "x" <> pretty i <+> ":" <+> pretty t
  pretty (MonoBndVar (C t) i) = parens $ "x" <> pretty i <+> ":" <+> pretty t
  pretty (MonoList _ _ es) = list (map pretty es)
  pretty (MonoTuple v es) = pretty v <+> tupled (map pretty es)
  pretty (MonoRecord o v fs _) =
    block 4 (pretty o <+> pretty v <> encloseSep "<" ">" "," (map pretty fs)) "manifold record stub"
  pretty (MonoLog _ x) = viaShow x
  pretty (MonoReal _ x) = pretty (showRealLit x)
  pretty (MonoInt _ x) = viaShow x
  pretty (MonoStr _ x) = viaShow x
  pretty (MonoEnum _ n _) = pretty n
  pretty (MonoVariant _ n _ xs) = pretty n <> tupled (map pretty xs)
  pretty (MonoNull _) = "NULL"
  pretty (MonoDoBlock _ e) = "{" <> pretty e <> "}"
  pretty (MonoEval _ e) = "!" <> pretty e
  pretty (MonoCoerce _ _ e) = "coerce(" <> pretty e <> ")"
  pretty (MonoIf c t e) = "if" <+> pretty c <+> "then" <+> pretty t <+> "else" <+> pretty e
  pretty (MonoLoop _ ids e) = "loop" <> list (map pretty ids) <+> braces (pretty e)
  pretty (MonoLoopContinue es) = "continue" <+> list (map pretty es)
  pretty (MonoIntrinsic _ intr es) = "@" <> pretty (intrinsicName intr) <+> list (map pretty es)

instance Pretty MonoHead where
  pretty (MonoHead lang i args headForm e) =
    block 4 "MonoHead" $
      encloseSep
        "{"
        "}"
        ","
        [ "lang:" <+> pretty lang
        , "index:" <+> pretty i
        , "args:" <+> list (map pretty args)
        , "headForm:" <+> viaShow headForm
        , "expr:" <+> pretty e
        ]

instance Pretty PoolCall where
  pretty _ = "PoolCall stub"

instance (Pretty context, Pretty bound) => Pretty (ManifoldForm context bound) where
  pretty (ManifoldPass args) = "ManifoldPass" <+> list (map pretty args)
  pretty (ManifoldFull args) = "ManifoldFull" <+> list (map pretty args)
  pretty (ManifoldPart cargs bargs) =
    "ManifoldFull"
      <+> "{context:"
      <+> list (map pretty cargs)
      <> ","
        <+> "bound:"
        <+> list (map pretty bargs)
      <> "}"

data CmdArg
  = CmdArgPos ArgPosDocSet
  | -- positional argument
    CmdArgOpt ArgOptDocSet
  | -- optional argument
    CmdArgGrp RecDocSet
  | -- argument group (made from a record)
    CmdArgFlag ArgFlagDocSet
  | -- flag option
    CmdArgAlt AltDocSet
  -- one flag per constructor of a `data` type, mutually exclusive
  deriving (Show, Ord, Eq)

-- | A `data`-typed argument unrolled into one option per constructor. The
-- options exclude one another; an argument-free constructor's option is a
-- bare flag, and a payload-bearing one's takes exactly as many values as
-- the constructor has fields.
data AltDocSet = AltDocSet
  { altDocType :: Type
  , -- the argument's type, an optional over the `data` when it may be omitted
    altDocDesc :: [Text]
  , -- free description of the argument
    altDocName :: Maybe Text
  , -- an explicit `@name`, the key a program addresses the argument by
    altDocMetavar :: Text
  , -- the name the argument is shown under; the type's by default
    altDocRequired :: Bool
  , -- exactly one arm must be given; false when the type is optional or a
    -- default is declared
    altDocDefault :: Maybe Text
  , -- the value when no arm is given, as JSON
    altDocArms :: [AltArm]
  }
  deriving (Show, Ord, Eq)

data AltArm = AltArm
  { altArmCtor :: Text
  , -- the constructor's own name
    altArmLong :: Text
  , -- the option's long spelling, the constructor's name lowercased
    altArmFields :: [Type]
  , -- the constructor's field types, one value each on the command line
    altArmDesc :: [Text]
    -- the constructor's docstring
  }
  deriving (Show, Ord, Eq)

data CmdDocSet = CmdDocSet
  { cmdDocDesc :: [Text]
  , -- free description, the first line is used in the top-level help statement
    cmdDocName :: Maybe Text
  , -- an alternative name to give this subcommand (defaults to the function name)
    cmdDocArgs :: [CmdArg]
  , -- one element for each argument to the function
    cmdDocRet :: (Type, [Text])
    -- description of the return data
  , cmdDocRetMime :: Maybe Text
    -- media type of the return value (RFC 6838 `type/subtype`), inherited
    -- from a `@mime`-annotated return type alias; drives how output bytes are
    -- labeled downstream (MCP content blocks, HTTP Content-Type). Nothing when
    -- the return type carries no media type.
  , cmdDocRetEncoding :: Maybe JsonEncoding
    -- the JSON form writers give the return value (WIRE-13), from the
    -- return's docstring or its type's alias chain
  , cmdDocTerminals :: [WithSpec]
    -- terminal-action declarations (`--' @with`) attached to this command.
    -- Empty for internal / synthesized entries and for commands without any
    -- `--' @with` atom. Populated verbatim from the signature preamble.
  , cmdDocEpilogues :: [[Text]]
    -- `@epilogue` blocks from the signature preamble, rendered verbatim at
    -- the foot of this command's help.
  }
  deriving (Show, Ord, Eq)

data RecDocSet = RecDocSet
  { recDocType :: Type
  , -- fully resolved type
    recDocDesc :: [Text]
  , -- free description
    recDocMetavar :: Text
  , -- name of the record used in docs, with record type in uppercase as the default
    recDocOpt :: Maybe CliOpt
  , -- optional argument that expects the entire record
    recDocEntries :: [(Key, Either ArgFlagDocSet ArgOptDocSet)]
    -- all options for this record
  }
  deriving (Show, Ord, Eq)

data ArgOptDocSet = ArgOptDocSet
  { argOptDocType :: Type
  , -- argument type
    argOptDocDesc :: [Text]
  , -- free description
    argOptDocMetavar :: Text
  , -- a variable used in the interface to refer to this argument term
    argOptDocMany :: Bool
  , -- if True, the option accepts many tokens that are assembled into a List;
    -- only legal when the argument type is List a
    argOptDocArg :: CliOpt
  , -- the option
    argOptDocDefault :: Text
    -- the required default vale for an argument
  , argOptDocSource :: Maybe SourceAtom
  , argOptDocForm :: Maybe FormAtom
  , argOptDocChecks :: [Check]
  , argOptDocListSource :: Maybe SourceAtom
  , argOptDocListForm :: Maybe FormAtom
  , argOptDocListChecks :: [Check]
  , argOptDocParse :: [ParseSpec]
    -- `@parse` formats: a value given with a format prefix or extension is a
    -- path, read by that format's handler
  }
  deriving (Show, Ord, Eq)

data ArgFlagDocSet = ArgFlagDocSet
  { argFlagDocDesc :: [Text]
  , -- free description
    argFlagDocOpt :: CliOpt
  , -- invert the default value
    argFlagDocOptRev :: Maybe CliOpt
  , -- force the default value
    argFlagDocDefault :: Text
    -- the possibly inferred default value
  }
  deriving (Show, Ord, Eq)

data ArgPosDocSet = ArgPosDocSet
  { argPosDocType :: Type
  , argPosDocName :: Maybe Text
  , -- an explicit @\@name@ for the positional; becomes its MCP tool-schema
    -- property name (falls back to @_1@, @_2@, ... when absent)
    argPosDocDesc :: [Text]
  , -- free description
    argPosDocMetavar :: Maybe Text
  , -- a variable used in the interface to refer to this argument term
    argPosDocMany :: Bool
    -- if True, the positional accepts many tokens that are assembled into a
    -- List; only legal when the argument type is List a and the positional
    -- is the last in its subcommand signature.
  , argPosDocStdin :: Bool
    -- if True, the positional is optional and reads from stdin when omitted;
    -- at most one per command, must be the last positional.
  , argPosDocSource :: Maybe SourceAtom
  , argPosDocForm :: Maybe FormAtom
  , argPosDocChecks :: [Check]
  , argPosDocListSource :: Maybe SourceAtom
  , argPosDocListForm :: Maybe FormAtom
  , argPosDocListChecks :: [Check]
  , argPosDocParse :: [ParseSpec]
    -- `@parse` formats, as for 'argOptDocParse'
  }
  deriving (Show, Ord, Eq)

-- | Sanitize a morloc term name for embedding in debug-trace output.
-- Non-ident characters collapse to a single '_'; leading digits are
-- prefixed with '_' so the result is a valid identifier fragment in
-- Python/R/C++. Empty input yields the empty string (caller decides
-- the fallback).
sanitizeManifoldName :: Text -> Text
sanitizeManifoldName t
  | T.null t = t
  | otherwise = leading (T.pack (collapse (T.unpack t)))
  where
    ok c = Char.isAlphaNum c || c == '_'
    collapse [] = []
    collapse (c : cs)
      | ok c = c : collapse cs
      | otherwise = '_' : collapse (dropWhile (not . ok) cs)
    leading s = case T.uncons s of
      Just (c, _) | Char.isDigit c -> T.cons '_' s
      _ -> s

-- | Render a 'SrcLoc' as @path:line:col@ for embedding in a debug
-- string literal. Returns 'Nothing' when no path is available -- the
-- runtime uses that to omit the location field from the trace line.
renderSrcLocForDebug :: SrcLoc -> Maybe Text
renderSrcLocForDebug (SrcLoc mpath ln col _ _) = case mpath of
  Nothing -> Nothing
  Just p -> Just (T.pack p <> ":" <> T.pack (show ln) <> ":" <> T.pack (show col))

-- | A type with each of its immediate component types mapped.
mapChildren :: (TypeF -> TypeF) -> TypeF -> TypeF
mapChildren go t = case t of
  NamF o v ps rs -> NamF o v (map (fmap go) ps) [(k, go x) | (k, x) <- rs]
  FunF as r -> FunF (map go as) (go r)
  AppF h as -> AppF (go h) (map (fmap go) as)
  OptionalF x -> OptionalF (go x)
  VariantF v ps as -> VariantF v (map (fmap go) ps) [(c, map go ts) | (c, ts) <- as]
  EnumF v ps cs -> EnumF v (map (fmap go) ps) cs
  RecF v ps -> RecF v (map (fmap go) ps)
  _ -> t

-- | A type's immediate component types, as 'mapChildren' maps them.
childrenOf :: TypeF -> [TypeF]
childrenOf t = case t of
  NamF _ _ ps rs -> tyArgs ps <> map snd rs
  FunF as r -> as <> [r]
  AppF h as -> h : tyArgs as
  OptionalF x -> [x]
  VariantF _ ps as -> tyArgs ps <> concatMap snd as
  EnumF _ ps _ -> tyArgs ps
  RecF _ ps -> tyArgs ps
  _ -> []
