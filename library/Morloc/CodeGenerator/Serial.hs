{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Serial
Description : Build serialization ASTs that describe how to pack\/unpack types
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Constructs 'SerialAST' trees that describe the serialization and
deserialization plan for each type. Handles packer resolution via typeclass instances, and
serializability checking. Distinct from 'Serialize' which inserts
pack\/unpack calls into the manifold tree.
-}
module Morloc.CodeGenerator.Serial
  ( makeSerialAST
  , makeWireSerialAST
  , checkTableColumns
  , checkPackerCoherence
  , findPackerInstances
  , findCoveringPacker
  , selectPackerInstance
  , PackerInstance (..)
  , wireSerialAstToType
  , Unpacked
  , unpackedAsTypeF
  , generatedObject
  , containsFunT
  , containsEffectT
  , containsFunTIn
  , containsEffectTIn
  , checkReadDataType
  , checkReadDataAST
  , checkWriteDataType
  , checkComparable
  , containsFunF
  , serialAstHasString
  , serialKids
  , serialSubtrees
  , serialAstSources
  , chooseSerializationCycle
  , isSerializable
  , prettySerialOne
  , serialAstToType
  , serialAstToNativeType
  , shallowType
  , serialAstToSchema
  , rerootUnder
  , serialOuterName
  , serialOuterKey
  , backRefMatches
  , serialAstToGeneralSchema
  , encode64
  , closureWireSchema
  , schemaOfHeld
  , WireShape (..)
  , WireScalar (..)
  , wireShape
  , isFixedWidthShape
  , generalTypeToSerialAST
  ) where

import Morloc.Data.Zip (zipSame, zipWithSame)
import qualified Data.Char as C
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.Text as DT
import qualified Data.Text.Encoding as DTE
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.Infer
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE
import qualified Morloc.Frontend.Instances as FI
import Morloc.Typecheck.Internal (apply, emptyGamma, kindedChildren, prettyConstraint, qualify, substitute, subtype, unqualify)
import Morloc.Frontend.TypeNames (isReservedTypeName)

-- | Classification of how an aliased outer type maps onto the wire form.
-- Computed by 'makeSerialAST'' from the gscope alias body's outer head.
-- The outer fv (runtime identity) is preserved separately on List/Tuple
-- shapes so the user's concrete mapping survives onto the schema hint.
data AliasShape
  = AliasIsList TypeU      -- ^ body is `List elemT`; element type carried
  | AliasIsTuple [TypeU]   -- ^ body is `Tuple_n a b ...`; field types carried
  | AliasIsOther TypeU     -- ^ body is some other AppU; route via Packable
  | AliasIsNone            -- ^ outer is its own head (no aliasing)

-- | Recurse all the way to a serializable type, parameterized by how a
-- 'SerialClosure' leaf is rendered. Only the closure leaf differs between the
-- native ('serialAstToType') and wire ('wireSerialAstToType') forms; the
-- container recursion is shared here so a new container constructor need only be
-- added once.
--
-- For SerialList, the optional dim slot is reified as a leading
-- kind-kinded (Nat) arg when present. This preserves dimensional
-- metadata in the wire schema. The macro layer (@expandMacro@) is
-- independent: macro indices @$N@ count TYPE args only, so the dim
-- slot here doesn't shift @$N@ positions in the per-language form.
serialAstToTypeWith :: ([SerialAST] -> SerialAST -> TypeF) -> SerialAST -> TypeF
serialAstToTypeWith = serialAstToTypeWith' (\_ inner -> inner)

-- | 'serialAstToTypeWith' with control over a custom-packed node as well. The
-- packer handler is given the packer and the type of the form BENEATH it, and
-- decides which of the two a caller means: the wire shape the value travels as,
-- or the native type the pool holds.
serialAstToTypeWith' ::
  (TypePacker -> TypeF -> TypeF) ->
  ([SerialAST] -> SerialAST -> TypeF) ->
  SerialAST ->
  TypeF
serialAstToTypeWith' onPack onClosure = go
  where
    go (SerialPack _ (p, s)) = onPack p (go s)
    go (SerialList v (Just d) s) = AppF (VarF v) [KiA d, TyA (go s)]
    go (SerialList v Nothing s) = AppF (VarF v) [TyA (go s)]
    go (SerialTuple v ss) = AppF (VarF v) (map (TyA . go) ss)
    go (SerialObject o n ps rs) = NamF o n ps (map (second go) rs)
    go (SerialRec v ps) = RecF v ps
    go (SerialEnum v ps ns) = EnumF v ps ns
    go (SerialVariant v ps _ as) = VariantF v ps [(n, map go fs) | (n, fs) <- as]
    go (SerialReal x) = VarF x
    go (SerialFloat32 x) = VarF x
    go (SerialFloat64 x) = VarF x
    go (SerialInt x) = VarF x
    go (SerialInt8 x) = VarF x
    go (SerialInt16 x) = VarF x
    go (SerialInt32 x) = VarF x
    go (SerialInt64 x) = VarF x
    go (SerialUInt x) = VarF x
    go (SerialUInt8 x) = VarF x
    go (SerialUInt16 x) = VarF x
    go (SerialUInt32 x) = VarF x
    go (SerialUInt64 x) = VarF x
    go (SerialBool x) = VarF x
    go (SerialString x) = VarF x
    go (SerialIFile x _) = VarF x
    go (SerialOStream x _) = VarF x
    go (SerialIStream x _) = VarF x
    go (SerialClosure ins out) = onClosure ins out
    go (SerialNull x) = VarF x
    go (SerialOptional _ s) = OptionalF (go s)
    -- passthrough type, it cannot be deserialized or serialized, only passed in from a different language
    go (SerialUnknown v) = UnkF v

-- | A type at the unpacked level: the native value after its packers have
-- run, the shape the marshaller walks. It is distinct from a native type
-- ('TypeF'): a record at this level carries the native arguments of its
-- use, which name no unpacked value, so it is spelled from its fields
-- (GEN-9). 'unpackedAsTypeF' is the one way back to a 'TypeF'.
newtype Unpacked = Unpacked TypeF
  deriving (Show, Eq, Ord)

-- | Use an unpacked type where a 'TypeF' is expected: to walk it, or to
-- render it through a renderer that spells records from their fields.
unpackedAsTypeF :: Unpacked -> TypeF
unpackedAsTypeF (Unpacked t) = t

-- | The unpacked type of a serial form. A generated record converts its
-- own fields (GEN-14), so it is unpacked as it is held: its native type. So
-- is a closure: it crosses as its origin whatever its signature, and its
-- arguments are converted where it is called.
serialAstToType :: SerialAST -> Unpacked
serialAstToType = Unpacked . throughNodes (\ins out -> FunF (map serialAstToNativeType ins) (serialAstToNativeType out))

-- | A generated record, whose marshalling node converts its own fields
-- (GEN-14). Only C++ and Rust pools have such nodes; 'makeSerialAST'
-- refuses the form in any other language.
generatedObject :: SerialAST -> Bool
generatedObject (SerialObject _ (FV _ (CV "struct")) _ _) = True
generatedObject _ = False

-- | A node that converts its own fields: a generated record, or a `data`
-- type in a compiled pool (GEN-14). It is held and unpacked as its native
-- type.
convertsItself :: SerialAST -> Bool
convertsItself (SerialVariant _ _ c _) = c
convertsItself s = generatedObject s

throughNodes :: ([SerialAST] -> SerialAST -> TypeF) -> SerialAST -> TypeF
throughNodes onClosure s
  | convertsItself s = serialAstToNativeType s
  | otherwise = case s of
      SerialPack _ (_, inner) -> throughNodes onClosure inner
      SerialList v (Just d) x -> AppF (VarF v) [KiA d, TyA (throughNodes onClosure x)]
      SerialList v Nothing x -> AppF (VarF v) [TyA (throughNodes onClosure x)]
      SerialTuple v xs -> AppF (VarF v) (map (TyA . throughNodes onClosure) xs)
      SerialObject o n ps rs -> NamF o n ps (map (second (throughNodes onClosure)) rs)
      SerialOptional _ x -> OptionalF (throughNodes onClosure x)
      SerialVariant v ps _ as -> VariantF v ps [(c, map (throughNodes onClosure) fs) | (c, fs) <- as]
      SerialClosure ins out -> onClosure ins out
      _ -> serialAstToTypeWith onClosure s

{- | The NATIVE type a wire form denotes: at a custom-packed node this is the
type the pool actually holds, where 'serialAstToType' gives the shape the value
travels as. The two differ exactly at a 'SerialPack', and confusing them is how
one side of a boundary comes to name a type the other side does not: a closure
whose argument is custom-packed is @Wrapped -> Int@ natively and @Int -> Int@ on
the wire, and code that must AGREE with a native declaration (a record field's
type, a manifold's signature) has to ask this question rather than the other.
-}
serialAstToNativeType :: SerialAST -> TypeF
serialAstToNativeType =
  serialAstToTypeWith'
    (\p _ -> typePackerPacked p)
    (\ins out -> FunF (map serialAstToNativeType ins) (serialAstToNativeType out))

-- | Like 'serialAstToType', but a closure is rendered as the given wire-tuple
-- leaf type instead of its native callable type ('FunF'). A defunctionalized
-- closure travels as the fixed tuple @(home_language, manifold_id, captured)@,
-- so a static backend serializing/raw-deserializing an aggregate that CONTAINS
-- a closure must type the closure slot as that wire tuple (the reified value),
-- not as the native function. Each backend supplies its own concrete wire-tuple
-- leaf (e.g. the C++ @std::tuple<...>@ or Rust @(String,i64,Vec<Vec<u8>>)@
-- injected via the leaf's concrete name).
wireSerialAstToType :: TypeF -> SerialAST -> Unpacked
wireSerialAstToType wire = Unpacked . throughNodes (\_ _ -> wire)

-- | True when a function type appears anywhere in the type (a bare function, or
-- one nested in a list/tuple/record/optional/effect). Used both by the nexus
-- (which cannot serialize a higher-order value) and the C++ member (which skips
-- generating a native struct (de)serializer for a record with a function field).
containsFunT :: Type -> Bool
containsFunT (FunT _ _) = True
containsFunT (AppT t ts) = containsFunT t || any containsFunT (tyArgs ts)
containsFunT (NamT _ _ ts rs) = any containsFunT (tyArgs ts) || any (containsFunT . snd) rs
containsFunT (EffectT _ t) = containsFunT t
containsFunT (OptionalT t) = containsFunT t
containsFunT _ = False

-- | True when a suspension appears anywhere in the type.
containsEffectT :: Type -> Bool
containsEffectT (EffectT _ _) = True
containsEffectT (FunT ts t) = any containsEffectT ts || containsEffectT t
containsEffectT (AppT t ts) = containsEffectT t || any containsEffectT (tyArgs ts)
containsEffectT (NamT _ _ ts rs) = any containsEffectT (tyArgs ts) || any (containsEffectT . snd) rs
containsEffectT (OptionalT t) = containsEffectT t
containsEffectT _ = False

-- | 'containsFunT' seeing through type names: an alias's or record's body
-- and a `data` type's arms are walked, each name once.
containsFunTIn :: Scope -> Type -> Bool
containsFunTIn scope = holdsIn scope True False

-- | 'containsEffectT' seeing through type names.
containsEffectTIn :: Scope -> Type -> Bool
containsEffectTIn scope = holdsIn scope False True

-- | A function (with @fun@) or a suspension (with @eff@) anywhere in a
-- type, its names expanded through the general scope. A type parameter of
-- a name is walked where it is applied, so a declaration's own parameters
-- need no substitution.
holdsIn :: Scope -> Bool -> Bool -> Type -> Bool
holdsIn scope fun eff = go Set.empty . type2typeu
  where
    go seen t = case t of
      FunU _ _ | fun -> True
      EffectU _ _ | eff -> True
      VarU v -> named seen v []
      AppU (VarU v) xs -> named seen v xs || any (go seen) xs
      _ -> any (go seen) (kindedChildren t)

    named seen v xs
      | Set.member v seen = False
      | otherwise = case Map.lookup v scope of
          Nothing -> False
          Just entries -> any (body (Set.insert v seen)) (selected xs entries)

    -- the declarations the arguments select: a generic parameter takes
    -- any argument, a specialized one only its own; all of them when none
    -- is selected
    selected xs entries =
      case [e | e@(ps, _, _, _, _) <- entries, length ps == length xs, and (zipWithSame fits ps xs)] of
        [] -> entries
        es -> es
    fits (Left _) _ = True
    fits (Right p) x = p == x

    body seen (_, b, _, _, _) = case dataBodyCtors b of
      Just ctors -> any (any (go seen) . snd) ctors
      Nothing -> go seen b

-- | A data-reading intrinsic (@load, @read, @next, @open, @stdin) yields
-- what a file holds, which is data: a function or a suspension has no
-- file form. The result type is usually left to inference, which solves it
-- to whatever the value is used as, so the check waits until the type is
-- known and refuses the read rather than decoding the file under a closure
-- schema.
checkReadDataType :: Int -> Intrinsic -> Type -> MorlocMonad ()
checkReadDataType i intr t0
  | containsEffectT t || containsFunT t =
      MM.throwSourcedError i $
        "@" <> pretty (intrinsicName intr) <+> "reads data, but its result type"
          <+> pretty t0 <+> "holds a function or suspension."
          <+> "Annotate the result with a data type, e.g."
          <+> "`@load path :: <IO> (Try Str Int)`."
  | otherwise = return ()
  where
    -- The intrinsic's own row is the suspension the read is; only what it
    -- yields must be data.
    t = case t0 of
      EffectT _ inner -> inner
      _ -> t0

-- | 'checkReadDataType' on the wire form of the result, where a `data`
-- type named by the result type shows the arms it holds.
checkReadDataAST :: Int -> Intrinsic -> MDoc -> SerialAST -> MorlocMonad ()
checkReadDataAST i intr tdoc ast
  | or [True | SerialClosure {} <- withHeld ast] =
      MM.throwSourcedError i $
        "@" <> pretty (intrinsicName intr) <+> "reads data, but its result type"
          <+> tdoc <+> "holds a function or suspension."
          <+> "Annotate the result with a data type, e.g."
          <+> "`@load path :: <IO> (Try Str Int)`."
  | otherwise = return ()
  where
    -- the element of a stream or file handle is read from the file too
    withHeld a = a : concatMap withHeld (held a <> serialKids a)
    held (SerialIFile _ s) = [s]
    held (SerialIStream _ s) = [s]
    held (SerialOStream _ s) = [s]
    held _ = []

-- | The counterpart for a data-writing intrinsic (@save, @savej,
-- @write): what it writes must be data. A suspension or function is a
-- closure naming a manifold of this build, which means nothing in a file.
checkWriteDataType :: Int -> Intrinsic -> Bool -> MDoc -> MorlocMonad ()
checkWriteDataType i intr holdsClosure tdoc
  | holdsClosure =
      MM.throwSourcedError i $
        "@" <> pretty (intrinsicName intr) <+> "writes data, but its argument type"
          <+> tdoc <+> "holds a function or suspension."
          <+> "Run the suspension first (x <- e) and write the value."
  | otherwise = return ()

-- | INTR-7: @eq and @le compare a wire value the runtime can order, of a
-- type the program determines.
checkComparable :: Int -> Intrinsic -> MDoc -> SerialAST -> MorlocMonad ()
checkComparable i intr tdoc ast = case incomparable ast of
  Nothing -> return ()
  Just what ->
    MM.throwSourcedError i $
      "Values of type" <+> tdoc <+> "cannot be compared on the wire (@" <> pretty (intrinsicName intr)
        <> "): the type holds" <+> what <> ". Write an Eq or Ord instance for it instead."
  where
    incomparable s0 = case s0 of
      SerialPack _ (_, s) -> incomparable s
      SerialList _ _ s -> incomparable s
      SerialOptional _ s -> incomparable s
      SerialTuple _ ss -> firstOf ss
      SerialObject NamTable _ _ _ -> Just "a table"
      SerialObject _ _ _ rs -> firstOf (map snd rs)
      SerialVariant _ _ _ arms -> firstOf (concatMap snd arms)
      SerialIFile {} -> Just "a file handle"
      SerialOStream {} -> Just "a stream"
      SerialIStream {} -> Just "a stream"
      SerialClosure {} -> Just "a function"
      SerialUnknown _ -> Just "a type the program leaves undetermined"
      _ -> Nothing
    firstOf = listToMaybe . mapMaybe incomparable

-- | True when a function appears anywhere in a concrete type. A suspension
-- is a function of no arguments at this level.
containsFunF :: TypeF -> Bool
containsFunF (FunF _ _) = True
containsFunF (AppF t ts) = containsFunF t || any containsFunF (tyArgs ts)
containsFunF (NamF _ _ ts rs) = any containsFunF (tyArgs ts) || any (containsFunF . snd) rs
containsFunF (EnumF _ ts _) = any containsFunF (tyArgs ts)
containsFunF (VariantF _ ts arms) = any containsFunF (tyArgs ts) || any (any containsFunF . snd) arms
containsFunF (OptionalF t) = containsFunF t
containsFunF _ = False

-- | Whether a serialized value can carry a native string anywhere inside it.
--
-- Used by codegen to decide, per deserialization, whether the receiving pool
-- needs the cross-pool NUL guard. A type with no string in it cannot carry an
-- interior NUL, so the check is not emitted at all and costs nothing -- which
-- is why this is answered at compile time rather than by a runtime branch.
--
-- Stream handles are excluded deliberately. Their wire form is a tagged union
-- carrying either a filesystem path, which cannot hold a NUL by POSIX rule, or
-- a bare slot id, which holds no string bytes. A back-reference is excluded
-- too: the declaration it refers to is walked where it stands.
serialAstHasString :: SerialAST -> Bool
serialAstHasString (SerialString _) = True
serialAstHasString (SerialList _ _ s) = serialAstHasString s
serialAstHasString (SerialTuple _ ss) = any serialAstHasString ss
serialAstHasString (SerialObject _ _ _ rs) = any (serialAstHasString . snd) rs
serialAstHasString (SerialPack _ (_, s)) = serialAstHasString s
serialAstHasString (SerialOptional _ s) = serialAstHasString s
serialAstHasString (SerialVariant _ _ _ arms) = any (any serialAstHasString . snd) arms
serialAstHasString (SerialClosure captured _) = any serialAstHasString captured
serialAstHasString _ = False

encode64 :: Int -> String
encode64 i
  | i < 0 = error "Negative size - not in this universe my dear"
  | i < 10 = [C.chr (C.ord '0' + i)] -- 0-9
  | i < 36 = [C.chr (C.ord 'a' + i - 10)]
  | i < 62 = [C.chr (C.ord 'A' + i - 36)]
  | i == 62 = "+"
  | i == 63 = "/"
  | otherwise = "=" <> (encode64 (mod i 64)) <> (encode64 (div i 64))

encode64D :: Int -> MDoc
encode64D i = pretty (encode64 i)

-- | Emit the schema string for a SerialAST.
--
-- Recursive records introduce two new tokens:
--
--   * @&<klen><name>@ -- declare a named schema. Emitted as a prefix on
--     the first SerialObject of a recursive record. The bytes that
--     immediately follow are the schema's body.
--   * @^<klen><name>@ -- back-reference. Emitted in place of a
--     SerialRec; the runtime parser resolves the name to the previously
--     declared Schema.
--
-- Names use the general type variable string (the FVar's TVar), with a
-- @#k@ suffix when the same name is already declared k times on the path
-- above ('pushDecl'). The declaration prefix is only emitted for nodes
-- that are actually back-referenced somewhere below them ('refersTo'), so
-- non-recursive records keep their unprefixed wire form.
serialAstToSchema :: SerialAST -> MDoc
serialAstToSchema = serialAstToSchemaWith addHint

-- | The same wire schema with every concrete-type hint omitted.
--
-- A hint (@\<dict\>@, @\<Point\>@) names the container the *pool's*
-- language builds, so it is a property of the implementation rather
-- than of the interface: recompiling the same signature against a
-- different @root-*@ changes it while changing nothing a caller can
-- observe. The dispatch path needs the concrete form -- that is what
-- the pool speaks -- but anything published as the program's data
-- contract needs this one.
serialAstToGeneralSchema :: SerialAST -> MDoc
serialAstToGeneralSchema = serialAstToSchemaWith (const "")

-- | Shared schema emitter. How a concrete-type hint is rendered is the only
-- thing that differs between the concrete and general forms, so it is the
-- only parameter.
serialAstToSchemaWith :: (FVar -> MDoc) -> SerialAST -> MDoc
serialAstToSchemaWith renderHint ast = emit [] ast
  where
    emit :: DeclPath -> SerialAST -> MDoc
    emit path (SerialPack v (_, s)) = renderHint v <> emit path s
    emit path node@(SerialList v@(FV name _) dim s) =
      declare path node name [] $ \p ->
        renderHint v <> "a" <> encodeDim dim <> emit p s
      where
        encodeDim (Just (NatLitK n)) = ":" <> pretty n
        encodeDim _                  = ""  -- no slot or void-valued slot
    emit path node@(SerialTuple v@(FV name _) ss) =
      declare path node name [] $ \p ->
        renderHint v <> "t" <> encode64D (length ss) <> foldl (<>) "" (map (emit p) ss)
    -- Table primitive (Arrow IPC buffer). Open semantics: declared columns
    -- are a *lower bound*; the runtime accepts any Arrow buffer whose schema
    -- contains at least these columns of at least these types.
    emit _ (SerialObject NamTable _ _ []) = "T"
    emit path (SerialObject NamTable _ _ rs) =
      "T:" <> encode64D (length rs) <> foldl (<>) "" (map (keypair path) rs)
    emit path node@(SerialObject _ v@(FV name _) ps rs) =
      declare path node name ps $ \p ->
        renderHint v <> "m" <> encode64D (length rs)
          <> foldl (<>) "" (map (keypair p) rs)
    emit path (SerialRec (FV name _) ps) = "^" <> encodeKey (resolveWireName path name ps)
    -- `e <count> ( <klen><CtorName> )*`, with the type's own name carried
    -- by the concrete-type hint exactly as a record's is -- `m` does not
    -- spell out the record name either. Counts and key lengths use the
    -- same encoding as `t` and `m`, so the escape covers the full
    -- 256-constructor range.
    emit _ (SerialEnum v _ ns) =
      renderHint v <> "e" <> encode64D (length ns)
        <> foldl (<>) "" (map encodeKey ns)
    -- `v <count> ( <klen><ArmName> <arity> <schema>*arity )*`. The arity is
    -- written out rather than implied so a reader can skip an arm without
    -- understanding its field types.
    emit path node@(SerialVariant v@(FV name _) ps _ as) =
      declare path node name ps $ \p ->
        renderHint v <> "v" <> encode64D (length as)
          <> foldl (<>) "" [ encodeKey n <> encode64D (length fs)
                               <> foldl (<>) "" (map (emit p) fs)
                           | (n, fs) <- as ]
    emit _ (SerialReal v) = renderHint v <> "f8" -- 64 bit float
    emit _ (SerialFloat32 v) = renderHint v <> "f4"
    emit _ (SerialFloat64 v) = renderHint v <> "f8"
    emit _ (SerialInt v) = renderHint v <> "j"
    emit _ (SerialInt8 v) = renderHint v <> "i1"
    emit _ (SerialInt16 v) = renderHint v <> "i2"
    emit _ (SerialInt32 v) = renderHint v <> "i4"
    emit _ (SerialInt64 v) = renderHint v <> "i8"
    emit _ (SerialUInt v) = renderHint v <> "u8"
    emit _ (SerialUInt8 v) = renderHint v <> "u1"
    emit _ (SerialUInt16 v) = renderHint v <> "u2"
    emit _ (SerialUInt32 v) = renderHint v <> "u4"
    emit _ (SerialUInt64 v) = renderHint v <> "u8"
    emit _ (SerialBool v) = renderHint v <> "b"
    emit _ (SerialString v) = renderHint v <> "s"
    -- A handle names its file's schema as a counted, closed string, so a
    -- reopen can check the file against it.
    emit _ (SerialIFile v s) = renderHint v <> "F" <> storageSchema s
    emit _ (SerialOStream v s) = renderHint v <> "O" <> storageSchema s
    emit _ (SerialIStream v s) = renderHint v <> "I" <> storageSchema s
    emit _ (SerialClosure _ _) = pretty closureWireSchema
    emit _ (SerialNull v) = renderHint v <> "z"
    emit path (SerialOptional v s) = renderHint v <> "?" <> emit path s
    emit _ (SerialUnknown v) = renderHint v <> "*"

    storageSchema :: SerialAST -> MDoc
    storageSchema = encodeKey . render . serialAstToGeneralSchema

    keypair :: DeclPath -> (Key, SerialAST) -> MDoc
    keypair path (k, s) = encodeKey (unKey k) <> emit path s

    -- Emit a container node. It goes on the declaration path for its
    -- subtree, and gets the @&<klen><name>@ prefix iff a back-reference
    -- below resolves to it; otherwise the wire form is the unprefixed one.
    declare :: DeclPath -> SerialAST -> TVar -> [ArgF] -> (DeclPath -> MDoc) -> MDoc
    declare path node name ps body =
      let path' = pushDecl path name ps
          wire = declWireName path'
      in (if refersTo path' wire node then "&" <> encodeKey wire else "") <> body path'

-- | A function value crosses as (home language, manifold id, captured
-- argument packets), whatever its signature.
closureWireSchema :: DT.Text
closureWireSchema = render . serialAstToGeneralSchema $
  SerialTuple v [SerialString v, SerialInt v, SerialList v Nothing (SerialList v Nothing (SerialUInt8 v))]
  where
    v = FV (TV "") (CV "")

-- | The length prefix counts UTF-8 bytes: the runtime parser slices bytes.
encodeKey :: DT.Text -> MDoc
encodeKey k = (encode64D . BS.length . DTE.encodeUtf8 $ k) <> pretty k

-- | What a value is, as the command line and the manifest see it.
data WireShape
  = WScalar WireScalar
  | WStr
  | WIFile
  | WEnum
  | WList WireShape
  | WTable
  -- | Tuples, records, variants, stream handles and functions.
  | WCompound
  | WOptional WireShape
  deriving (Eq, Show)

-- | Sized numbers carry their width in bytes.
data WireScalar = WBool | WBigInt | WNull | WSInt Int | WUInt Int | WFloat Int
  deriving (Eq, Show)

wireShape :: SerialAST -> WireShape
wireShape (SerialPack _ (_, s)) = wireShape s
wireShape (SerialList _ _ s) = WList (wireShape s)
wireShape (SerialObject NamTable _ _ _) = WTable
wireShape (SerialOptional _ s) = WOptional (wireShape s)
wireShape (SerialEnum {}) = WEnum
wireShape (SerialString _) = WStr
wireShape (SerialIFile _ _) = WIFile
wireShape (SerialBool _) = WScalar WBool
wireShape (SerialInt _) = WScalar WBigInt
wireShape (SerialNull _) = WScalar WNull
wireShape (SerialInt8 _) = WScalar (WSInt 1)
wireShape (SerialInt16 _) = WScalar (WSInt 2)
wireShape (SerialInt32 _) = WScalar (WSInt 4)
wireShape (SerialInt64 _) = WScalar (WSInt 8)
wireShape (SerialUInt _) = WScalar (WUInt 8)
wireShape (SerialUInt8 _) = WScalar (WUInt 1)
wireShape (SerialUInt16 _) = WScalar (WUInt 2)
wireShape (SerialUInt32 _) = WScalar (WUInt 4)
wireShape (SerialUInt64 _) = WScalar (WUInt 8)
wireShape (SerialFloat32 _) = WScalar (WFloat 4)
wireShape (SerialFloat64 _) = WScalar (WFloat 8)
wireShape (SerialReal _) = WScalar (WFloat 8)
wireShape _ = WCompound

isFixedWidthShape :: WireShape -> Bool
isFixedWidthShape (WScalar WBigInt) = False
isFixedWidthShape (WScalar WNull) = False
isFixedWidthShape (WScalar _) = True
isFixedWidthShape _ = False

-- | The container nodes enclosing the node being emitted, innermost
-- first: each entry is a node's type name, the arguments it was
-- instantiated with, and the name it declares on the wire.
type DeclPath = [(TVar, [ArgF], DT.Text)]

-- | Enter a container node. Two instantiations of one type can nest --
-- an @L Int@ inside an @L Str@ -- and a back-reference from inside the
-- inner one may mean the outer one, so each nested same-named node gets
-- its own wire name: the outermost keeps the type name, the next is
-- @name#1@, and so on. The runtime resolves a back-reference to the
-- nearest enclosing declaration with the same wire name, which is then
-- exactly the node meant.
pushDecl :: DeclPath -> TVar -> [ArgF] -> DeclPath
pushDecl path name ps =
  let k = length [() | (n, _, _) <- path, n == name]
      wire = if k == 0 then unTVar name else unTVar name <> "#" <> DT.pack (show k)
  in (name, ps, wire) : path

declWireName :: DeclPath -> DT.Text
declWireName ((_, _, wire) : _) = wire
declWireName [] = ""

-- | The wire name a back-reference resolves to: the nearest enclosing
-- node it matches ('backRefMatches'). One that matches none keeps its bare
-- name; 'makeSerialAST' refuses such a schema.
resolveWireName :: DeclPath -> TVar -> [ArgF] -> DT.Text
resolveWireName path name ps =
  case [w | (n, qs, w) <- path, backRefMatches (n, qs) name ps] of
    (w : _) -> w
    [] -> unTVar name

-- | Whether a back-reference names an enclosing node, given the node's
-- name and arguments: one carrying arguments names the node of its name at
-- those arguments; one carrying none (a reference cut by name, or the
-- self-containing instance of a `data` type) names the nearest node of its
-- name, as does any reference to a node that carries none (a list- or
-- tuple-shaped recursive alias).
backRefMatches :: (TVar, [ArgF]) -> TVar -> [ArgF] -> Bool
backRefMatches (n, qs) name ps = n == name && (null ps || null qs || map argFKey qs == map argFKey ps)

-- | Whether a back-reference somewhere under @node@ resolves to the wire
-- name @wire@, given that @node@'s own declaration is already the head of
-- @path@. Container children are entered with their declarations pushed,
-- as 'emit' pushes them, so nested declarations shadow exactly as they
-- will on the wire.
refersTo :: DeclPath -> DT.Text -> SerialAST -> Bool
refersTo path wire node = any (refersFrom path wire) (serialKids node)

refersFrom :: DeclPath -> DT.Text -> SerialAST -> Bool
refersFrom path wire n = case n of
  SerialRec (FV name _) ps -> resolveWireName path name ps == wire
  SerialList (FV name _) _ _ -> refersTo (pushDecl path name []) wire n
  SerialTuple (FV name _) _ -> refersTo (pushDecl path name []) wire n
  SerialObject NamTable _ _ _ -> refersTo path wire n
  SerialObject _ (FV name _) ps _ -> refersTo (pushDecl path name ps) wire n
  SerialVariant (FV name _) ps _ _ -> refersTo (pushDecl path name ps) wire n
  SerialPack _ _ -> refersTo path wire n
  SerialOptional _ _ -> refersTo path wire n
  _ -> False

-- | A serial AST and every subtree under it ('serialKids').
serialSubtrees :: SerialAST -> [SerialAST]
serialSubtrees a = a : concatMap serialSubtrees (serialKids a)

-- | The sources of the packers a serial form calls.
serialAstSources :: SerialAST -> [Source]
serialAstSources s = concat [[val (typePackerForward p), val (typePackerReverse p)] | SerialPack _ (p, _) <- serialSubtrees s]

-- | The immediate sub-trees of a node's wire form. A handle's storage form
-- and a closure's signature are not part of the value's wire form, so they
-- are not children.
serialKids :: SerialAST -> [SerialAST]
serialKids node = case node of
  SerialPack _ (_, s) -> [s]
  SerialList _ _ s -> [s]
  SerialTuple _ ss -> ss
  SerialObject _ _ _ rs -> map snd rs
  SerialOptional _ s -> [s]
  SerialVariant _ _ _ as -> concatMap snd as
  SerialIFile {} -> []
  SerialOStream {} -> []
  SerialIStream {} -> []
  SerialClosure {} -> []
  SerialRec {} -> []
  SerialEnum {} -> []
  SerialUnknown {} -> []
  SerialNull {} -> []
  SerialReal {} -> []
  SerialFloat32 {} -> []
  SerialFloat64 {} -> []
  SerialInt {} -> []
  SerialInt8 {} -> []
  SerialInt16 {} -> []
  SerialInt32 {} -> []
  SerialInt64 {} -> []
  SerialUInt {} -> []
  SerialUInt8 {} -> []
  SerialUInt16 {} -> []
  SerialUInt32 {} -> []
  SerialUInt64 {} -> []
  SerialBool {} -> []
  SerialString {} -> []

-- | Make a sub-tree of a serial AST self-contained, so it can be emitted
-- as a schema of its own.
--
-- A cycle is cut where a type is re-entered, leaving a back-reference to
-- the enclosing declaration. A sub-tree sliced out from under that
-- declaration therefore carries back-references to a name it does not
-- declare, and a schema rendered from it alone would not parse. Replacing
-- each such reference with the enclosing tree itself declares the name
-- inside the sub-tree: the enclosing tree's own back-references to that
-- name then sit under the declaration they need.
rerootUnder :: SerialAST -> SerialAST -> SerialAST
rerootUnder parent child = case serialOuterName parent of
  Nothing -> child
  Just v -> go v child
  where
    -- A nested declaration of the same name shadows the parent, so the
    -- references under it are its own and stay.
    go v n | backRefName n == Just v = parent
    go v (SerialPack fv (p, s)) = SerialPack fv (p, go v s)
    go v n@(SerialList fv@(FV v' _) d s)
      | v' == v = n
      | otherwise = SerialList fv d (go v s)
    go v n@(SerialTuple fv@(FV v' _) ss)
      | v' == v = n
      | otherwise = SerialTuple fv (map (go v) ss)
    go v n@(SerialObject nt fv@(FV v' _) ps rs)
      | v' == v && nt /= NamTable = n
      | otherwise = SerialObject nt fv ps [(k, go v s) | (k, s) <- rs]
    go v (SerialOptional fv s) = SerialOptional fv (go v s)
    go v n@(SerialVariant fv@(FV v' _) ps c as)
      | v' == v = n
      | otherwise = SerialVariant fv ps c [(n', map (go v) fs) | (n', fs) <- as]
    go _ s = s

-- | The name a serial AST's outermost node would declare, if it were the
-- target of a back-reference.
serialOuterName :: SerialAST -> Maybe TVar
serialOuterName = fmap fst . serialOuterKey

-- | 'serialOuterName', with the arguments the node declares it at.
serialOuterKey :: SerialAST -> Maybe (TVar, [ArgF])
serialOuterKey (SerialPack _ (_, s)) = serialOuterKey s
serialOuterKey (SerialList (FV v _) _ _) = Just (v, [])
serialOuterKey (SerialTuple (FV v _) _) = Just (v, [])
serialOuterKey (SerialObject _ (FV v _) ps _) = Just (v, ps)
serialOuterKey (SerialOptional (FV v _) _) = Just (v, [])
serialOuterKey (SerialVariant (FV v _) ps _ _) = Just (v, ps)
serialOuterKey _ = Nothing

-- | Emit a schema hint for a newtype boundary. For a default primitive
-- (gv is one of the built-in base types like Int, Real, Str, etc.) the
-- runtime already knows the native type from the schema tag (`f8`, `j`,
-- `i1`, ...) so no hint is needed; emitting one would clutter the schema
-- with redundant information. A non-base gv comes from a newtype or
-- alias-with-custom-form, where the runtime needs the hint to route to
-- the right packer/unpacker.
addHint :: FVar -> MDoc
addHint (FV _ (CV "")) = "" -- no hint if no concrete type is defined
addHint (FV gv (CV v))
  | isBuiltinBaseType gv = ""
  | otherwise = "<" <> pretty v <> ">"

-- | True iff @v@ names one of the hardwired base types whose default
-- per-language native form is implied by the schema tag. Newtypes and
-- user-defined aliases fall through and get a hint.
isBuiltinBaseType :: TVar -> Bool
isBuiltinBaseType v = v `elem`
  [ BT.unit, BT.bool, BT.str
  , BT.real, BT.f32, BT.f64
  , BT.int, BT.i8, BT.i16, BT.i32, BT.i64
  , BT.uint, BT.u8, BT.u16, BT.u32, BT.u64
  , BT.list
  ] || isTupleName (unTVar v)

-- | get only the toplevel type
--
-- See 'serialAstToType' for the dim convention used to keep macro indices
-- aligned with concrete-type bodies.
shallowType :: SerialAST -> TypeF
shallowType (SerialPack _ (p, _)) = typePackerPacked p
shallowType (SerialList v (Just d) s) = AppF (VarF v) [KiA d, TyA (shallowType s)]
shallowType (SerialList v Nothing s) = AppF (VarF v) [TyA (shallowType s)]
shallowType (SerialTuple v ss) = AppF (VarF v) $ map (TyA . shallowType) ss
shallowType (SerialObject o n ps rs) = NamF o n ps (map (second shallowType) rs)
shallowType (SerialReal x) = VarF x
shallowType (SerialFloat32 x) = VarF x
shallowType (SerialFloat64 x) = VarF x
shallowType (SerialInt x) = VarF x
shallowType (SerialInt8 x) = VarF x
shallowType (SerialInt16 x) = VarF x
shallowType (SerialInt32 x) = VarF x
shallowType (SerialInt64 x) = VarF x
shallowType (SerialUInt x) = VarF x
shallowType (SerialUInt8 x) = VarF x
shallowType (SerialUInt16 x) = VarF x
shallowType (SerialUInt32 x) = VarF x
shallowType (SerialUInt64 x) = VarF x
shallowType (SerialBool x) = VarF x
shallowType (SerialString x) = VarF x
shallowType (SerialIFile x _) = VarF x
shallowType (SerialOStream x _) = VarF x
shallowType (SerialIStream x _) = VarF x
shallowType (SerialClosure ins out) = FunF (map shallowType ins) (shallowType out)
shallowType (SerialNull x) = VarF x
shallowType (SerialOptional _ s) = OptionalF (shallowType s)
-- A back-reference is a reference to its record at its arguments.
shallowType (SerialRec v ps) = RecF v ps
shallowType (SerialEnum v ps ns) = EnumF v ps ns
shallowType (SerialVariant v ps _ as) = VariantF v ps [(n, map shallowType fs) | (n, fs) <- as]
shallowType (SerialUnknown v) = UnkF v

-- | One @Packable@ instance: the type it packs, the wire form it packs to,
-- and the pack/unpack pair each language implements it with.
--
-- The wire form belongs to the instance rather than to a language: every
-- language that implements the instance serializes through the same form. Only
-- the sources differ.
data PackerInstance = PackerInstance
  { piHead :: TypeU
  , piWire :: TypeU
  , piSources :: Map.Map Lang (Indexed Source, Indexed Source)
  , piPacks :: Map.Map Lang (Indexed Source)
  -- ^ the languages that implement @pack@, whether or not they also
  -- implement @unpack@
  }

-- | Every @Packable@ instance in the program, with its two methods paired.
--
-- @Packable a b@ declares @pack :: a -> b@ and @unpack :: b -> a@. Which
-- instance a method was declared in is not recorded, so the pairing is
-- recovered from the signatures: a pack @a -> b@ belongs with the unpack whose
-- argument and result are those same two types the other way round. Both
-- signatures are built from one declaration and so name their variables alike,
-- which is what lets them be compared directly.
--
-- A pack matched against the wrong unpack yields a serializer that is well
-- typed and wrong, so this pairing is deliberately strict: an unmatched method
-- contributes no instance, and the type it would have served then reports that
-- no instance covers it.
-- | Reject a constructor whose instances disagree about its wire form.
--
-- A type's wire form is what two pools agree on when they share a value. Two
-- instances constrain each other only where their heads can be instantiated to
-- one type: heads with no common instance describe disjoint sets of use sites
-- and say nothing about each other. Where they do meet, the form that type
-- serializes to must be the same under both, or a value written by one language
-- is read by another under a form it was never written with.
checkPackerCoherence :: MorlocMonad ()
checkPackerCoherence = do
  env <- MM.gets stateInstances
  mapM_ checkPackerSources (FI.instanceDecls env FI.packableClass)
  instances <- findPackerInstances
  let byKey =
        Map.fromListWith
          (<>)
          [(extractKey (piHead pin), [pin]) | pin <- instances]
  mapM_ checkGroup (Map.elems byKey)
  where
    checkGroup :: [PackerInstance] -> MorlocMonad ()
    checkGroup pins = mapM_ (uncurry checkPair) (pairs pins)

    pairs :: [a] -> [(a, a)]
    pairs [] = []
    pairs (x : xs) = [(x, y) | y <- xs] <> pairs xs

    -- Head and wire are qualified over the same variables, so peeling either
    -- gives the list both were built with.
    parts :: PackerInstance -> ([TVar], TypeU, TypeU)
    parts pin =
      let (vs, h) = unqualify (piHead pin)
          (_, w) = unqualify (piWire pin)
       in (vs, h, w)

    checkPair :: PackerInstance -> PackerInstance -> MorlocMonad ()
    checkPair a b = case wireFormsAgree (parts a) (parts b) of
      Just True -> return ()
      Nothing ->
          MM.throwRejected $
            "Cannot decide whether two Packable instances of"
              <+> squotes (pretty (extractKey (piHead a))) <+> "cover a common type:"
              <> "\n" <> indent 2 (pretty (piHead a) <+> "->" <+> pretty (piWire a))
              <> "\n" <> indent 2 (pretty (piHead b) <+> "->" <+> pretty (piWire b))
              <> "\nIf they do, they must give it one wire form."
      Just False ->
          MM.throwRejected $
            "Packable instances disagree on the wire form of"
              <+> squotes (pretty (extractKey (piHead a))) <> ":"
              <> "\n" <> indent 2 (pretty (piHead a) <+> "->" <+> pretty (piWire a))
              <> "\n" <> indent 2 (pretty (piHead b) <+> "->" <+> pretty (piWire b))
              <> "\nBoth cover a common type, so a value of it would be"
              <> "\nwritten under one form and read under the other."
              <> "\nGive the type one wire form."

-- CLS-20: in each language an instance has one source of pack and of unpack.
checkPackerSources :: InstanceDecl -> MorlocMonad ()
checkPackerSources d =
  sequence_
    [ MM.throwSourcedError i $
        "The instance" <+> prettyConstraint (FI.keyConstraint (idKey d))
          <+> "has several" <+> pretty lang <+> "sources of" <+> squotes (pretty m) <> ":"
          <+> hsep [squotes (pretty (srcName s)) | Idx _ s <- srcs]
          <> ". Import fewer modules or remove one"
    | m <- [EV "pack", EV "unpack"]
    , (lang, srcs@(Idx i _ : _ : _)) <- Map.toList (Map.fromListWith (flip (<>)) [(srcLang (val s), [s]) | s <- FI.declSources m d])
    ]

findPackerInstances :: MorlocMonad [PackerInstance]
findPackerInstances = do
  env <- MM.gets stateInstances
  return
    [ PackerInstance
        { piHead = qualify vs1 b1
        , piWire = qualify vs1 a1
        , piSources = pairByLang packSrcs unpackSrcs
        , piPacks = Map.fromList [(srcLang (val p), p) | p <- packSrcs]
        }
    | d <- FI.instanceDecls env FI.packableClass
    , Just pack <- [FI.methodTerm (EV "pack") d]
    , Just unpack <- [FI.methodTerm (EV "unpack") d]
    , (vs1, FunU [a1] b1) <- [unqualify (etype (FI.mtType pack))]
    , (vs2, FunU [a2] b2) <- [unqualify (etype (FI.mtType unpack))]
    , canonicalHead [qualify vs1 (FunU [a1] b1)] == canonicalHead [qualify vs2 (FunU [b2] a2)]
    , let packSrcs = map snd (FI.mtSources pack)
    , let unpackSrcs = map snd (FI.mtSources unpack)
    ]
  where
    pairByLang :: [Indexed Source] -> [Indexed Source] -> Map.Map Lang (Indexed Source, Indexed Source)
    pairByLang ps us =
      Map.fromList [(srcLang (val p), (p, u)) | p <- ps, u <- us, srcLang (val p) == srcLang (val u)]

-- Takes a map of packers with concrete type names as keys. A single concrete
-- type name may map to many single types. For example, the python type "dict"
-- might represent a Map with homogenous keys and values or many things that
-- might be objects in other languages. Similarly, the python "tuple" type maps
-- to tuples of all sizes -- each of which is a different type in both the
-- morloc general type system and many other languages. So the map contains a
-- list of possible packers. Matching the concrete type name to the right packer
-- will be done through subtyping.
-- | Put a name, with its arguments, on the head of a serializer.
--
-- The wire form is unchanged. A newtype that declares a per-language form
-- of its own is not simply its wire parent natively, so the serializer built
-- from the parent carries the newtype's name, for the concrete-type hint to
-- reach the pool, and the newtype's arguments, for its form to be spelled
-- at them. The back-references inside a renamed record or `data` node that
-- meant it are renamed with it, so they still name their declaration
-- (NOM-6); a back-reference keeps the name of the node it was cut at.
setSerialHead :: FVar -> [ArgF] -> SerialAST -> SerialAST
setSerialHead v ps s = case s of
  SerialPack _ x -> SerialPack v x
  SerialList _ d x -> SerialList v d x
  SerialTuple _ xs -> SerialTuple v xs
  SerialObject o (FV g _) qs rs -> renameRefs g qs (SerialObject o v ps rs)
  SerialEnum _ _ ns -> SerialEnum v ps ns
  SerialVariant (FV g _) qs c as -> renameRefs g qs (SerialVariant v ps c as)
  SerialRec _ _ -> s
  SerialReal _ -> SerialReal v
  SerialFloat32 _ -> SerialFloat32 v
  SerialFloat64 _ -> SerialFloat64 v
  SerialInt _ -> SerialInt v
  SerialInt8 _ -> SerialInt8 v
  SerialInt16 _ -> SerialInt16 v
  SerialInt32 _ -> SerialInt32 v
  SerialInt64 _ -> SerialInt64 v
  SerialUInt _ -> SerialUInt v
  SerialUInt8 _ -> SerialUInt8 v
  SerialUInt16 _ -> SerialUInt16 v
  SerialUInt32 _ -> SerialUInt32 v
  SerialUInt64 _ -> SerialUInt64 v
  SerialBool _ -> SerialBool v
  SerialString _ -> SerialString v
  SerialIFile _ s -> SerialIFile v s
  SerialOStream _ s -> SerialOStream v s
  SerialIStream _ s -> SerialIStream v s
  SerialNull _ -> SerialNull v
  SerialOptional _ x -> SerialOptional v x
  SerialUnknown _ -> SerialUnknown v
  -- A closure carries no name of its own; its wire form is signature
  -- independent, so there is no head to rename.
  SerialClosure _ _ -> s
  where
    -- References to the old head, by its name and arguments or by name
    -- alone, under the renamed node and outside any nested node that
    -- redeclares it.
    renameRefs g qs node = case node of
      SerialObject o w ws rs -> SerialObject o w ws [(k, go x) | (k, x) <- rs]
      SerialVariant w ws c as -> SerialVariant w ws c [(n, map go xs) | (n, xs) <- as]
      _ -> node
      where
        keys = map argFKey qs
        go x = case x of
          SerialRec (FV g' _) rs | g' == g, null rs || map argFKey rs == keys -> SerialRec v ps
          SerialObject _ (FV g' _) ws _ | g' == g, map argFKey ws == keys -> x
          SerialVariant (FV g' _) ws _ _ | g' == g, map argFKey ws == keys -> x
          SerialObject o w ws rs -> SerialObject o w ws [(k, go y) | (k, y) <- rs]
          SerialVariant w ws c as -> SerialVariant w ws c [(n, map go ys) | (n, ys) <- as]
          SerialPack w (p, y) -> SerialPack w (p, go y)
          SerialList w d y -> SerialList w d (go y)
          SerialTuple w ys -> SerialTuple w (map go ys)
          SerialOptional w y -> SerialOptional w (go y)
          SerialClosure as r -> SerialClosure (map go as) (go r)
          _ -> x

-- | A declared column is checked against the block's Arrow type at every
-- crossing, and only the flat primitives have an Arrow form the runtime
-- can name. A list or record column in a declaration would compile and
-- then fail on the first receive, so it is refused wherever a table type
-- is lowered.
checkTableColumns :: Int -> [(Key, SerialAST)] -> MorlocMonad ()
checkTableColumns m cols =
  case [k | (k, ast) <- cols, not (isArrowColumn ast)] of
    [] -> return ()
    bad -> MM.throwSourcedError m $
      "A declared table column must be a primitive, Str, or an optional of one;"
      <+> "the type of column" <+> hsep (punctuate "," (map (squotes . pretty) bad))
      <+> "has no Arrow form the runtime can check"

-- | True iff a serial form can be declared as a table column: a flat
-- primitive, a string, or an optional of one.
isArrowColumn :: SerialAST -> Bool
isArrowColumn (SerialOptional _ inner) = isArrowColumn inner
isArrowColumn (SerialReal _) = True
isArrowColumn (SerialFloat32 _) = True
isArrowColumn (SerialFloat64 _) = True
isArrowColumn (SerialInt _) = True
isArrowColumn (SerialInt8 _) = True
isArrowColumn (SerialInt16 _) = True
isArrowColumn (SerialInt32 _) = True
isArrowColumn (SerialInt64 _) = True
isArrowColumn (SerialUInt _) = True
isArrowColumn (SerialUInt8 _) = True
isArrowColumn (SerialUInt16 _) = True
isArrowColumn (SerialUInt32 _) = True
isArrowColumn (SerialUInt64 _) = True
isArrowColumn (SerialBool _) = True
isArrowColumn (SerialString _) = True
isArrowColumn _ = False

-- | Nested tables are not supported yet: a table inside a list, tuple,
-- record, optional or constructor has no wire form, and the pools and the
-- runtime's walkers would each fail on it later and in their own way (the
-- walkers would treat it as holding no pointer). Until support lands, such a
-- type is refused here with one clear message. Nested tables are meant to
-- be legal; this check goes when they are implemented.
-- | A Table, or a type with no wire form, is allowed only as the whole value:
-- an unknown type at the root is passed through untouched.
checkNested :: Int -> Lang -> SerialAST -> MorlocMonad ()
checkNested m lang ast = case concatMap nested (serialKids (unpack ast)) of
  [] -> return ()
  (Left () : _) -> MM.throwSourcedError m $
    "Tables nested inside other values are not supported yet (support is coming soon):"
      <+> "the value here holds a Table inside a list, tuple, record, optional or constructor."
      <+> "For now a Table can cross between languages only as a whole argument or result."
  (Right v : _) -> noWireForm m lang v
  where
    unpack (SerialPack _ (_, s)) = unpack s
    unpack s = s
    nested (SerialObject NamTable _ _ _) = [Left ()]
    nested (SerialUnknown (FV v _)) = [Right v]
    nested s = concatMap nested (serialKids s)

-- | The serial form of a value a pool writes to, or reads from, another
-- process.
makeWireSerialAST :: Int -> Lang -> TypeF -> MorlocMonad SerialAST
makeWireSerialAST m lang t = do
  ast <- makeSerialAST m lang t
  checkLevelPacking m lang ast
  return ast

-- | A recursive value is marshalled by one walk of its type, re-entering
-- its cycle through a back-reference, so a packer inside the cycle runs at
-- every level only if a node that converts itself (GEN-14) holds it there.
-- Any other packer would run at the top level only, so such a type is
-- refused rather than marshalled unpacked.
checkLevelPacking :: Int -> Lang -> SerialAST -> MorlocMonad ()
checkLevelPacking m lang ast
  | not (any (isJust . backRefName) (serialSubtrees ast)) = return ()
  | otherwise =
  case [v | s <- serialSubtrees ast, not (isPack s), Just v <- [serialOuterName s], any ((== Just v) . backRefName) (serialSubtrees s), any isPack (inCycle s)] of
    (v : _) -> MM.throwSourcedError m $
      "The recursive type" <+> squotes (pretty v) <+> "holds a value that needs packing in" <+> pretty lang
        <+> "(a Packable instance) inside its cycle, and a recursive value cannot yet be packed"
        <+> "level by level here, so it cannot be passed between processes, saved, loaded or shown."
    [] -> return ()
  where
    inCycle s
      | convertsItself s = []
      | otherwise = concatMap unconverted (serialKids s)
    unconverted x
      | convertsItself x = []
      | otherwise = x : concatMap unconverted (serialKids x)
    isPack (SerialPack _ _) = True
    isPack _ = False

-- | The declaration a back-reference names.
backRefName :: SerialAST -> Maybe TVar
backRefName (SerialRec (FV v _) _) = Just v
backRefName _ = Nothing

noWireForm :: Int -> Lang -> TVar -> MorlocMonad a
noWireForm m lang v = MM.throwSourcedError m $
  "The type" <+> squotes (pretty v) <+> "has no" <+> pretty lang
    <+> "form, so a value that holds it cannot be passed between languages."
    <+> "Map it to a" <+> pretty lang <+> "type."

-- | The schema of a value this pool must read or write itself, which a
-- passed-through value of unknown type cannot be.
schemaOfHeld :: Int -> Lang -> SerialAST -> MorlocMonad DT.Text
schemaOfHeld m lang ast = case unpack ast of
  SerialUnknown (FV v _) -> noWireForm m lang v
  _ -> checkLevelPacking m lang ast >> return (render (serialAstToSchema ast))
  where
    unpack (SerialPack _ (_, s)) = unpack s
    unpack s = s

makeSerialAST :: Int -> Lang -> TypeF -> MorlocMonad SerialAST
makeSerialAST m lang t0 = do
  instances <- findPackerInstances

  (_, gscope) <- getScope lang

  -- The instances this language can serialize with, grouped by the constructor
  -- they pack.
  let typepackers =
        Map.fromListWith
          (<>)
          [ (extractKey (piHead pin), [pin])
          | pin <- instances
          , Map.member lang (piSources pin)
          ]

  ast <- makeSerialAST' gscope typepackers Set.empty t0
  checkNested m lang ast
  case danglingRefs [] ast of
    [] -> return ()
    (n : _) -> MM.throwCompilerBug ("a wire schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it:" <+> pretty t0)
  when (langName lang `notElem` ["cpp", "rust"] && any generatedObject (serialSubtrees ast)) $
    MM.throwCompilerBug ("a" <+> pretty lang <+> "record has the form of a record a compiled pool marshals itself")
  return ast
  where
    -- A compiled pool marshals a `data` value in its own node, which
    -- converts the arms' fields (GEN-14).
    convertsOwn = langName lang `elem` ["cpp", "rust"]
    -- A declared type is on the path when an instance with its key is, so
    -- one instance reached through two spellings is declared once (NOM-6).
    -- A type that is not declared is matched as written.
    onPath t anc = case declaredKey t of
      Just k -> any ((== Just k) . declaredKey) (Set.toList anc)
      Nothing -> Set.member t anc
    -- The @Set TypeF@ is the types on the path above this one, and it is
    -- what a self-reference is recognised against. The whole type is the
    -- key, not its name: two instantiations of one parameterized type are
    -- two types, and cutting the inner one writes a schema that says the
    -- value contains itself.
    makeSerialAST' ::
      Scope ->
      Map.Map TVar [PackerInstance] ->
      Set.Set TypeF ->
      TypeF ->
      MorlocMonad SerialAST
    -- If the type is unknown in this language, then it must be a passthrough
    -- type. So it will only be represented in the serialization form. As a
    -- string, for now.
    makeSerialAST' _ _ _ (UnkF (FV gv _)) = do
      registry <- MM.gets stateLangRegistry |>> lrEntries
      serialType <- case Map.lookup (langName lang) registry of
        Nothing -> MM.throwSourcedError m "Unsupported language"
        (Just langRegistry) -> return $ CV (lreSerialType langRegistry)
      return $ SerialUnknown (FV gv serialType)
    -- The constructor table is the wire form: take the declaration's.
    makeSerialAST' gscope _ _ (EnumF v@(FV gv _) ps ns) =
      return . SerialEnum v ps $ case TE.enumCtors gscope (TE.whnf gscope (VarU gv)) of
        Just declared -> declared
        Nothing -> ns
    -- Cycle detection at the VariantF entry, as for NamF. A constructor
    -- field naming the type being lowered is the self-referential back-edge,
    -- and it is representable precisely because the payload sits behind a
    -- pointer: the slot's width does not depend on the arms, so the width
    -- equation has a finite fixed point.
    makeSerialAST' gscope typepackers anc t@(VariantF v ps as)
      | onPath t anc = return (SerialRec v ps)
      | otherwise = do
          anc' <- descend t anc
          as' <- mapM (\(n, fs) -> (,) n <$> mapM (makeSerialAST' gscope typepackers anc') fs) as
          return $ SerialVariant v ps convertsOwn as'
    -- A reference of a record or `data` type to an enclosing occurrence of
    -- itself, tied in inference. A self-containing `data` instance's
    -- reference carries no arguments (its own would be infinite) and names
    -- the one instantiation of its name on the path. One met off its type's
    -- path (a field type taken out on its own) is the type unfolded: its
    -- type inferred again.
    makeSerialAST' gscope typepackers anc r@(RecF v@(FV gv _) ps)
      | selfContaining || any ((== declaredKey r) . declaredKey) (Set.toList anc) = return (SerialRec v ps)
      | null ps && not (null (dataTypeParams gscope gv)) =
          MM.throwSourcedError m $ "Reference to a `data` instantiation that is not being built:" <+> pretty r
      | otherwise = do
          unfolded <- inferConcreteType lang (Idx m (typeOf (fst (unweaveTypeF r))))
          makeSerialAST' gscope typepackers anc unfolded
      where
        selfContaining = null ps && length [() | VariantF (FV g _) _ _ <- Set.toList anc, g == gv] == 1
    -- Cycle detection: a bare reference to a type currently being lowered is
    -- a guarded self-recursive back-edge of a recursive alias or `data`
    -- type (a record's or a `data` type's arrives tied, as 'RecF'). It carries a name rather
    -- than a type, so it is matched by name against whatever
    -- instantiation is on the path above it.
    makeSerialAST' gscope typepackers anc ft@(VarF v@(FV gv cv))
      | any ((== Just gv) . typeFHead) (Set.toList anc) = return (SerialRec v [])
      | otherwise = dispatchVarF
      where
        -- Push this type onto the ancestor set for the scope of the body
        -- recursion. Mirrors the @withAncestor@ in the AppF branch and the
        -- NamF branch. Required for self-recursive type aliases used
        -- without args (e.g. @type Pat = [Pat]@): without it the inner
        -- @Pat@ reference inside the list element type is walked with an
        -- empty ancestor set, recursed into again, and loops.
        withAncestorVar :: Set.Set TypeF -> (Set.Set TypeF -> MorlocMonad a) -> MorlocMonad a
        withAncestorVar anc0 action = descend ft anc0 >>= action

        dispatchVarF
          | BT.isTableU finalType = return $ SerialObject NamTable v [] []
          | finalType == BT.unitU = return $ SerialNull v
          | finalType == BT.boolU = return $ SerialBool v
          | finalType == BT.strU = return $ SerialString v
          | finalType == BT.realU = return $ SerialReal v
          | finalType == BT.f32U = return $ SerialFloat32 v
          | finalType == BT.f64U = return $ SerialFloat64 v
          | finalType == BT.intU = return $ SerialInt v
          | finalType == BT.i8U = return $ SerialInt8 v
          | finalType == BT.i16U = return $ SerialInt16 v
          | finalType == BT.i32U = return $ SerialInt32 v
          | finalType == BT.i64U = return $ SerialInt64 v
          | finalType == BT.uintU = return $ SerialUInt v
          | finalType == BT.u8U = return $ SerialUInt8 v
          | finalType == BT.u16U = return $ SerialUInt16 v
          | finalType == BT.u32U = return $ SerialUInt32 v
          | finalType == BT.u64U = return $ SerialUInt64 v
          -- A `data` type is nominal and closed; its constructor names
          -- come straight from the declaration.
          --
          -- By name: an alias of a `data` type is lowered by the alias
          -- branch below, which keeps the `data` type's name on the binder
          -- its fields refer back to.
          | Just ctors <- dataCtorsOfName gscope gv
          , all (null . snd) ctors = return $ SerialEnum v [] (map fst ctors)
          -- A payload-bearing `data` reached by name. Its arms are absent
          -- from the type because the walk that produced it is pure and
          -- cannot resolve a field's per-language form, so they are built
          -- from the declaration here, where the language is known.
          | Just ctors <- dataCtorsOfName gscope gv = withAncestorVar anc $ \anc' -> do
              as <- mapM
                (\(n, fs) -> (,) n <$> mapM
                   (\fu -> inferConcreteType lang (Idx m (typeOf fu))
                             >>= makeSerialAST' gscope typepackers anc')
                   fs)
                ctors
              -- Reached by its bare name, so it was applied to nothing.
              return $ SerialVariant v [] convertsOwn as
          | otherwise = do
              (cscope, _) <- getScope lang
              case aliasShape of
                -- @type X = [E]@: bare alias whose body is list-shaped.
                -- The emitted SerialList carries an FVar whose GV is the
                -- outer alias name (so the @&X@ declaration matches any
                -- @^X@ back-reference inside) but whose CV is the
                -- LANGUAGE-LEVEL list constructor name (so the runtime
                -- schema hint -- e.g. @list@ in Python -- routes to the
                -- right container path). Using the alias's own CV (which
                -- defaults to the alias name itself when there is no
                -- explicit @type Lang => Alias = "..."@ mapping) would
                -- surface as an "Unexpected array hint" at deserialize
                -- time. Same rationale applies to the tuple arm below.
                AliasIsList elemU -> do
                  FV _ listCv <- inferConcreteVar lang (Idx m BT.list)
                  elemTf <- inferConcreteType lang (Idx m (typeOf elemU))
                  elemAST <- withAncestorVar anc (\anc' -> makeSerialAST' gscope typepackers anc' elemTf)
                  return $ SerialList (FV gv listCv) Nothing elemAST
                -- @type X = (A, B, ...)@: bare alias whose body is
                -- tuple-shaped. Hint comes from the n-tuple constructor
                -- (Tuple2/Tuple3/...), GV stays as the alias name.
                AliasIsTuple bodyArgs -> do
                  FV _ tupleCv <- inferConcreteVar lang (Idx m (BT.tuple (length bodyArgs)))
                  elemTfs <- mapM (inferConcreteType lang . Idx m . typeOf) bodyArgs
                  elemASTs <- withAncestorVar anc (\anc' -> mapM (makeSerialAST' gscope typepackers anc') elemTfs)
                  return $ SerialTuple (FV gv tupleCv) elemASTs
                -- @type X = SomePackedT a@: forward through the body's
                -- expansion under the ancestor scope so any recursive
                -- references back to @X@ are caught as @SerialRec@.
                AliasIsOther expanded -> do
                  expandedTf <- inferConcreteType lang (Idx m (typeOf expanded))
                  ast <- withAncestorVar anc (\anc' -> makeSerialAST' gscope typepackers anc' expandedTf)
                  if Map.member gv cscope
                    then return (setSerialHead v [] ast)
                    else return ast
                -- No alias expansion available; fall back to Packable
                -- lookup the same way this branch did before.
                AliasIsNone -> case Map.lookup gv typepackers of
                  (Just ps) -> do
                    selected <- selectPackerInstance m (const True) (VarU gv) ps
                    case selected of
                      Just pin -> do
                        packer <- makeTypePacker pin
                        ast <- makeSerialAST' gscope typepackers anc (typePackerUnpacked packer)
                        return $ SerialPack v (packer, ast)
                      Nothing ->
                        MM.throwSourcedError m $ "No Packable instance for" <+> squotes (pretty cv) <> "."
                  Nothing ->
                    MM.throwSourcedError m $
                      "Cannot find constructor in VarF" <+> dquotes (pretty v) <+> " finalType=" <> pretty finalType

        -- Bare alias body shape classifier. Mirrors the AppF branch's
        -- @aliasShape@ but for a zero-arg @VarF@: we ask gscope for
        -- the alias body and inspect its outer constructor.
        -- Walk through newtype bodies as well as transparent aliases.
        -- A newtype like @newtype Vector (n :: Nat) a = List a@ should
        -- have its list-shape recognised here so the codegen routes
        -- through the list dispatch instead of demanding a Packable
        -- instance. Newtypes whose body is itself a leaf (e.g.
        -- @newtype Bytes = Str@) still fall through to the
        -- Packable-lookup path -- the @aliasShape@ matcher only
        -- recognises @AppU@ shapes (List / Tuple), and a bare @VarU@
        -- body falls under @AliasIsNone@.
        -- When the outer type has a registered @Packable@ instance,
        -- defer to that instance regardless of body shape (see the
        -- AppF branch's @aliasShape@ for the rationale).
        aliasShape
          | Map.member gv typepackers = AliasIsNone
          | otherwise = case TE.expandWireParent gscope (VarU gv) of
              Just expanded@(AppU (VarU h) bodyArgs)
                | h == gv -> AliasIsNone
                | h == BT.list, [elemU] <- bodyArgs -> AliasIsList elemU
                | let bodyRT = bodyArgs
                , h == BT.tuple (length bodyRT) -> AliasIsTuple bodyRT
                | otherwise -> AliasIsOther expanded
              -- A newtype over a leaf (@newtype Name = Str@) is its parent on
              -- the wire, so route through the parent's serializer rather than
              -- demanding a Packable instance. The parameterised branch above
              -- already does this; without the arm here a zero-parameter
              -- newtype over a primitive cannot cross a boundary at all.
              Just expanded@(VarU h)
                | h == gv -> AliasIsNone
                | otherwise -> AliasIsOther expanded
              _ -> AliasIsNone

        -- Evaluate type aliases step-by-step, stopping at known serialization
        -- base types. This prevents aliases like Int64 = Int from collapsing
        -- to Int, which would lose width information for serialization.
        finalType =
          let t = fst $ unweaveTypeF ft
           in resolveToSerialBaseType gscope t

        resolveToSerialBaseType scope t
          | Set.member t serialBaseTypes = t
          | otherwise = case TE.reduceType scope t of
              Just t' -> resolveToSerialBaseType scope t'
              Nothing -> t

        serialBaseTypes = Set.fromList
          [ BT.unitU, BT.boolU, BT.strU, BT.realU
          , BT.f32U, BT.f64U
          , BT.intU, BT.i8U, BT.i16U, BT.i32U, BT.i64U
          , BT.uintU, BT.u8U, BT.u16U, BT.u32U, BT.u64U
          ]

        makeTypePacker :: PackerInstance -> MorlocMonad TypePacker
        makeTypePacker pin = do
          (forwardSource, reverseSource) <- packerSources lang m pin
          packedType <- inferConcreteType lang (Idx m (typeOf (piHead pin)))
          unpackedType <- inferConcreteType lang (Idx m (typeOf (piWire pin)))
          return $
            TypePacker
              { typePackerPacked = packedType
              , typePackerUnpacked = unpackedType
              , typePackerForward = forwardSource
              , typePackerReverse = reverseSource
              }

    -- A function value crossing a pool boundary is defunctionalized: it travels
    -- as a closure datum (home language, manifold id, captured argument packets).
    -- The argument and result schemas shape only the native callable on each
    -- side; the wire form itself is signature-independent (a tuple emitted by
    -- 'SerialClosure'). Recurse so the arg/result native types are available.
    makeSerialAST' gscope typepackers anc (FunF ins out) =
      SerialClosure
        <$> mapM (makeSerialAST' gscope typepackers anc) ins
        <*> makeSerialAST' gscope typepackers anc out
    -- Wire-form construction for an applied type `Foo a b ...`.
    --
    -- Two pieces of information drive dispatch here:
    --   * fv -- the OUTER (general, concrete) name pair from the woven TypeF.
    --     Carries the user's concrete mapping (e.g. std::deque, numpy.ndarray)
    --     and is the runtime identity that survives onto the wire schema hint.
    --   * The gscope alias body of the outer type (one-step expansion). This
    --     tells us the WIRE STRUCTURE -- list-shaped, tuple-shaped, or
    --     opaque-and-Packable-routed -- independent of the concrete mapping.
    --
    -- These are two different facts about the same type and must come from
    -- different scopes: cscope is authoritative for runtime identity (already
    -- resolved by inferConcreteType via pairEval); gscope is authoritative for
    -- wire structure (only the alias body says "Deque is list-shaped").
    -- Cycle detection: a parameterized self-reference like @T7 Int@ inside
    -- @T7 a@'s own body, which arrives as the same applied type this walk
    -- is already lowering. @T7 (T7 Int)@ is NOT that: it is two types that
    -- share a name, and each gets its own expansion.
    makeSerialAST' gscope typepackers anc ft@(AppF (VarF fv@(FV generalTypeName _)) ts0)
      | Set.member ft anc = return (SerialRec fv ts0)
      | otherwise = dispatchAppF
      where
        -- Add the outer type to the ancestor set for the scope of the body
        -- recursion. Mirrors the NamF branch. Required for self-recursive
        -- type aliases (`type Pair a = (a, ?(Pair a))`): without it the
        -- inner `Pair a` reference is walked with an empty ancestor set,
        -- re-expanded, and loops.
        withAncestor :: Set.Set TypeF -> (Set.Set TypeF -> MorlocMonad a) -> MorlocMonad a
        withAncestor anc0 action = descend ft anc0 >>= action

        -- A handle's storage schema comes from the general type, so a pool
        -- that only passes a handle on needs no native form of its elements.
        generalStorage = case (typeOf . fst . unweaveTypeF) ft of
          AppT _ [TyA a] -> handleStorage m Set.empty generalTypeName a
          t -> MM.throwSourcedError m $ "malformed stream handle type:" <+> pretty t

        dispatchAppF
          -- Typed `Table n r`: a ground row surfaces as a SerialObject
          -- NamTable carrying the column schema. The wire encoder emits
          -- @T:K<entries>@ (or bare @T@ for a polymorphic row); @T@ is itself
          -- the dispatch token to the Arrow C Data Interface path. Before the
          -- test for type arguments, since a table has none.
          | BT.isTableVar generalTypeName = case [cols | KiA (RowK cols) <- ts0] of
              [recRs] -> do
                colASTs <- mapM (\(k, tf) -> (,) k <$> makeSerialAST' gscope typepackers anc tf) recRs
                checkTableColumns m colASTs
                return $ SerialObject NamTable fv [] colASTs
              _ ->
                return $ SerialObject NamTable fv [] []
          | null runtimeTs = makeSerialAST' gscope typepackers anc (VarF fv)
          -- An applied `data` type that arrived unresolved. A record's field
          -- types come out of the pure weave, which cannot expand a `data`
          -- type's arms (that needs the per-language scope), so a field of
          -- type @Box Int@ reaches here as a plain application. Resolve it
          -- properly and lower the result; it comes back as the variant or
          -- enum form, which the branches above know how to cut and walk.
          | Just _ <- dataCtorsOfName gscope generalTypeName = do
              let (gt, _) = unweaveTypeF ft
              resolved <- inferConcreteType lang (Idx m (typeOf gt))
              case resolved of
                AppF {} -> MM.throwSourcedError m $
                  "Cannot resolve the arms of" <+> squotes (pretty gt)
                resolvedT -> makeSerialAST' gscope typepackers anc resolvedT
          -- Intercepted here so a handle does not collapse onto its
          -- newtype's bare UInt64.
          | generalTypeName == BT.ifileVar = SerialIFile fv <$> generalStorage
          | generalTypeName == BT.ostreamVar = SerialOStream fv <$> generalStorage
          | generalTypeName == BT.istreamVar = SerialIStream fv <$> generalStorage
          | otherwise = case aliasShape of
              -- Outer alias body is list-shaped (`type Deque a = List a`,
              -- `type Vector n a = List a`, user-defined `type MyArr a = [a]`).
              -- Emit SerialList carrying the outer fv; recurse on the body's
              -- element. Inner element types are passed through unmodified so
              -- specialized variants (Int32, Float32) keep their schema width.
              AliasIsList elemU -> do
                elemTf <- inferConcreteType lang (Idx m (typeOf elemU))
                elemAST <- withAncestor anc (\anc' -> makeSerialAST' gscope typepackers anc' elemTf)
                return $ applyDimsToList dim (SerialList fv Nothing elemAST)

              -- Outer alias body is tuple-shaped (`type Pair a b = (a, b)`).
              -- Same pattern as list: outer fv on the SerialTuple, recurse on
              -- each body arg.
              AliasIsTuple bodyArgs -> do
                elemTfs <- mapM (inferConcreteType lang . Idx m . typeOf) bodyArgs
                elemASTs <- withAncestor anc (\anc' -> mapM (makeSerialAST' gscope typepackers anc') elemTfs)
                return $ SerialTuple fv elemASTs

              -- Outer alias body is something else (`type Foo a = SomePackedT a`).
              -- The user wants serialization to route through SomePackedT's
              -- Packable instance, so we deliberately drop the outer fv: recurse
              -- on the expanded form and let it find the Packable below.
              AliasIsOther expanded -> do
                expandedTf <- inferConcreteType lang (Idx m (typeOf expanded))
                ast <- withAncestor anc (\anc' -> makeSerialAST' gscope typepackers anc' expandedTf)
                -- A type with a per-language form of its own keeps that form on
                -- the head; one without it is its parent natively, and the
                -- parent's own name is the right one to report.
                (cscope, _) <- getScope lang
                ast' <- if Map.member generalTypeName cscope
                          then return (setSerialHead fv ts0 ast)
                          else return ast
                return $ applyDimsToList dim ast'

              -- No outer aliasing: the type is its own head. Dispatch on it
              -- directly: list / tuple / Packable lookup.
              --
              -- When the outer type is in @typepackers@ but its wire
              -- form is list-shaped (e.g. @Vector n a@ with a Packable
              -- bridge whose wire is @List a@), 'applyDimsToList' puts
              -- Vector's length on that list so the wire schema carries
              -- it (DIM-8). Macro indices are unaffected (they count
              -- type args only).
              AliasIsNone
                | finalVar == Just BT.list -> do
                    serves <- shapeServes BT.list
                    if serves
                      then applyDimsToList dim . SerialList fv Nothing <$> makeSerialAST' gscope typepackers anc (head runtimeTs)
                      else packableFallback
                | finalVar == Just (BT.tuple (length runtimeTs)) -> do
                    serves <- shapeServes (BT.tuple (length runtimeTs))
                    if serves
                      then SerialTuple fv <$> mapM (makeSerialAST' gscope typepackers anc) runtimeTs
                      else packableFallback
                | otherwise -> packableFallback
        -- Whether the list or tuple form above can stand in for the type's
        -- Packable instance in this language. That form serializes the type's
        -- own arguments as the elements, which is its body only when the
        -- body's elements are those arguments (@Vector n a = List a@, not
        -- @Map a b = [(a, b)]@); and it builds the type's native form only
        -- when that is the body's (Python's @Deque@ is a list) or the type is
        -- one the runtime builds itself (@Vector@).
        shapeServes :: TVar -> MorlocMonad Bool
        shapeServes shapeHead
          | not bodyHoldsArgs = return False
          | not (Map.member generalTypeName typepackers) = return True
          | isReservedTypeName (unTVar generalTypeName) = return True
          | otherwise = do
              FV _ shapeCv <- inferConcreteVar lang (Idx m shapeHead)
              let FV _ ownCv = fv
              return (ownCv == shapeCv)

        bodyHoldsArgs = case (generalType, evaluatedType) of
          (_, Nothing) -> True
          (AppU _ args, Just (AppU _ bodyArgs)) ->
            filter (isNothing . kindOfU) bodyArgs == filter (isNothing . kindOfU) args
          _ -> False
        -- Classify the outer alias body's wire shape. Empty when the type
        -- is its own head (no aliasing); otherwise tagged by the body's
        -- structural head (List, Tuple, or anything else).
        --
        -- When the outer type has a registered @Packable@ instance,
        -- defer to that instance regardless of body shape: Packable
        -- exists precisely because the native runtime type differs
        -- from the body's structural form (e.g. @Matrix@ packs to
        -- @mlc::Tensor2<$>@, not a tuple). Without this guard the
        -- structural walk would emit the body shape and the
        -- (de)serialiser would skip the pack/unpack hop.
        aliasShape
          | Map.member generalTypeName typepackers = AliasIsNone
          | otherwise = case evaluatedType of
              Just expanded@(AppU (VarU h) bodyArgs)
                | h == generalTypeName -> AliasIsNone   -- alias reduced to itself
                | h == BT.list
                , [elemU] <- filter (isNothing . kindOfU) bodyArgs ->
                    AliasIsList elemU
                | let bodyRT = filter (isNothing . kindOfU) bodyArgs
                , h == BT.tuple (length bodyRT) ->
                    AliasIsTuple bodyRT
                | otherwise -> AliasIsOther expanded
              -- Newtype-to-primitive wire form (e.g. @newtype IFile a = UInt64@):
              -- expandWireParent peels through the newtype to a bare VarU.
              -- Route through the body's serializer so IFile handles marshal
              -- as their wire type without needing a redundant Packable
              -- instance for every newtype with phantom params.
              Just expanded@(VarU _) -> AliasIsOther expanded
              -- A parameterized record reached as an applied type, which is
              -- how one arrives as a FIELD of another record: only the outer
              -- type is evaluated to its record form, so @P (P Int)@ has an
              -- unexpanded @P Int@ inside it. Expanding here is what gives
              -- the field its own record wire form rather than a demand for
              -- a `Packable` instance.
              Just expanded@(NamU {}) -> AliasIsOther expanded
              _ -> AliasIsNone

        -- Look up a Packable instance for the outer type and emit a
        -- SerialPack, or raise a helpful error if no instance is registered.
        packableFallback = case Map.lookup generalTypeName typepackers of
          (Just ps) -> do
            selected <- selectPackerInstance m (const True) generalType ps
            resolved <- maybe (return (Left "no instance head covers it")) (resolvePacker lang m ft) selected
            case resolved of
              Right packer -> do
                ast <- makeSerialAST' gscope typepackers anc (typePackerUnpacked packer)
                return $ SerialPack fv (packer, ast)
              Left reason -> do
                let (gt, ct) = unweaveTypeF ft
                MM.throwSourcedError m $
                  "No Packable instance covers" <+> squotes (pretty gt)
                    <> " (concrete:" <+> pretty ct <> ")."
                    <> "\nInstances declared for" <+> pretty generalTypeName <> ":"
                    <> "\n" <> indent 2 (vsep (map (pretty . piHead) ps))
                    <> "\n" <> reason
          Nothing ->
            let (gt, ct) = unweaveTypeF ft
            in MM.throwSourcedError m $
                 "No Packable instance for type" <+> squotes (pretty gt)
                   <> " (concrete:" <+> pretty ct <> ")."
                   <> "\nDefine an instance, e.g.:"
                   <> "\n  instance Packable <unpacked> (" <> pretty generalTypeName <+> "...) where ..."
                   <> "\nor map" <+> pretty generalTypeName
                   <+> "to a primitive list / tuple / sourced type."

        -- A Nat is a length only as Vector's first parameter (DIM-8): it
        -- annotates the list Vector is, including a literal 0 (a real empty
        -- dimension) and the erased placeholder (no check). Any other type's
        -- Nats are phantoms, or reach a Vector through its representation,
        -- which carries them itself.
        dim :: Maybe KArgF
        dim
          | generalTypeName == BT.vector = listToMaybe [k | KiA k <- ts0, kindOfK k == KindNat]
          | otherwise = Nothing

        applyDimsToList :: Maybe KArgF -> SerialAST -> SerialAST
        applyDimsToList d@(Just _) (SerialList v _ inner) = SerialList v d inner
        applyDimsToList _ ast = ast

        runtimeTs = tyArgs ts0

        basevar :: TypeU -> Maybe TVar
        basevar (VarU v) = Just v
        basevar (NatVarU _) = Nothing
        basevar (IntVarU _) = Nothing
        basevar (ExistU _ _ _) = Nothing
        basevar (ForallU _ _) = Nothing
        basevar (FunU _ _) = Nothing
        basevar (AppU t _) = basevar t
        basevar (NamU _ v _ _) = Just v
        basevar (EffectU _ _) = Nothing
        basevar (OptionalU _) = Nothing
        basevar (NatLitU _) = Nothing
        basevar (NatAddU _ _) = Nothing
        basevar (NatMulU _ _) = Nothing
        basevar (NatSubU _ _) = Nothing
        basevar (NatDivU _ _) = Nothing
        basevar NatVoidU = Nothing
        basevar (StrVarU _) = Nothing
        basevar (StrLitU _) = Nothing
        basevar (StrConcatU _ _) = Nothing
        basevar StrVoidU = Nothing
        basevar (RecVarU _) = Nothing
        basevar RecEmptyU = Nothing
        basevar (RecExtendU _ _ _) = Nothing
        basevar (RecUnionU _ _) = Nothing
        basevar (RecDiffU _ _) = Nothing
        basevar (RecIntersectU _ _) = Nothing
        basevar (RecRestrictU _ _) = Nothing
        basevar (RecDiffListU _ _) = Nothing
        basevar RecVoidU = Nothing
        basevar (ListVarU _) = Nothing
        basevar (ListLitU _) = Nothing
        basevar (ListAppU _ _) = Nothing
        basevar ListVoidU = Nothing
        basevar (SetVarU _) = Nothing
        basevar SetEmptyU = Nothing
        basevar (SetLitU _) = Nothing
        basevar (SetUnionU _ _) = Nothing
        basevar (SetInterU _ _) = Nothing
        basevar (SetDiffU _ _) = Nothing
        basevar SetVoidU = Nothing
        basevar (KeysU _) = Nothing
        basevar (ListToSetU _) = Nothing
        basevar (SizeU _) = Nothing
        basevar (ProjectFieldU _ _) = Nothing
        basevar (RecSingletonU _ _) = Nothing
        basevar (LabeledU _ t) = basevar t

        generalType = fst $ unweaveTypeF ft

        -- Expand only the outer alias, preserving inner type args. Full
        -- evaluation (TE.evaluateType) would chase inner aliases too,
        -- collapsing element types like Int32 into Int and producing the
        -- wrong serialization width. The downstream inferConcreteType call
        -- will resolve concrete types through both scopes correctly.
        --
        -- Walk through newtype bodies as well as transparent aliases:
        -- a newtype like @newtype Vector (n :: Nat) a = List a@ has
        -- @List a@ as its wire form, and the codegen needs to see the
        -- list shape (so @AliasIsList@ fires) rather than demanding a
        -- Packable instance for Vector. Newtypes whose body is a leaf
        -- (e.g. @newtype Bytes = Str@) still fall through to the
        -- Packable-lookup path -- the @aliasShape@ matcher only
        -- recognises @AppU@ list/tuple shapes; a bare @VarU@ body
        -- lands in @AliasIsNone@ which routes to @packableFallback@.
        evaluatedType = TE.expandWireParent gscope generalType

        finalVar = basevar $ maybe generalType id evaluatedType

    -- Cycle detection at the NamF entry. If we are already lowering this
    -- record on the path above us, emit a back-ref; otherwise add it to the
    -- ancestor set and recurse on the fields. A record's reference to
    -- itself arrives tied ('RecF'); what arrives here as a whole record is
    -- a distinct type even when it shares a name, as the inner @P Int@ of
    -- a @P (P Int)@ does.
    makeSerialAST' gscope typepackers anc t@(NamF o n ps rs)
      | onPath t anc = return (SerialRec n ps)
      | otherwise = do
          anc' <- descend t anc
          entries <- mapM (traverse (makeSerialAST' gscope typepackers anc')) rs
          return $ SerialObject o n ps entries
    makeSerialAST' gscope typepackers anc (OptionalF t) = do
      inner <- makeSerialAST' gscope typepackers anc t
      let v = case t of
                VarF fv -> fv
                AppF (VarF fv) _ -> fv
                NamF _ fv _ _ -> fv
                _ -> FV (TV "Optional") (CV "optional")
      return $ SerialOptional v inner
    makeSerialAST' _ _ _ t = MM.throwSourcedError m $ "makeSerialAST' error on type:" <+> pretty t

    -- Step into a type, with a bound on how deep the walk may go. A type
    -- whose expansion does not converge -- non-regular recursion, whose
    -- every ply is a new type -- has no finite wire schema, and the bound
    -- is what turns that into an error a reader can act on rather than a
    -- compiler that never returns. It sits far above any real nesting.
    descend :: TypeF -> Set.Set TypeF -> MorlocMonad (Set.Set TypeF)
    descend t anc
      | Set.size anc >= 100 =
          MM.throwSourcedError m $
            "Cannot build a wire form for" <+> pretty t <> ":"
              <+> "its expansion does not terminate."
      | otherwise = return (Set.insert t anc)

-- | The general form of what a handle of head @v@ over @a@ stores. It is
-- printed as a schema of its own, so it may not refer back to a type
-- enclosing the handle: such a type would need its own schema inside itself.
handleStorage :: Int -> Set.Set Type -> TVar -> Type -> MorlocMonad SerialAST
handleStorage i anc v a = do
  stored <- maybe (MM.throwCompilerBugAt i ("not a handle type:" <+> pretty v)) return (BT.handleStorageType v a)
  s <- generalTypeToSerialAST' i anc stored
  case danglingRefs [] s of
    [] -> return s
    (n : _) -> MM.throwSourcedError i $
      "The element type of" <+> pretty (AppT (VarT v) [TyA a])
        <+> "refers back to the enclosing type" <+> squotes (pretty n)
        <> "; a stream handle cannot hold the type that holds it"

-- | The names of back-references that match no enclosing node
-- ('backRefMatches'): in a schema, a reference to nothing.
danglingRefs :: [(TVar, [ArgF])] -> SerialAST -> [TVar]
danglingRefs declared node = case node of
  SerialRec (FV n _) ps -> [n | not (any (\d -> backRefMatches d n ps) declared)]
  _ -> concatMap (danglingRefs (maybe declared (: declared) (serialOuterKey node))) (serialKids node)

-- | The general name at a type's head, when it has one. Used to match the
-- one occurrence of a recursive type that carries a name rather than a
-- type: a `data` or record self-reference, which inference leaves opaque
-- because its own body cannot be resolved against itself.
typeFHead :: TypeF -> Maybe TVar
typeFHead (VarF (FV gv _)) = Just gv
typeFHead (AppF (VarF (FV gv _)) _) = Just gv
typeFHead (NamF _ (FV gv _) _ _) = Just gv
typeFHead (VariantF (FV gv _) _ _) = Just gv
typeFHead (EnumF (FV gv _) _ _) = Just gv
typeFHead (RecF (FV gv _) _) = Just gv
typeFHead _ = Nothing

-- | The pack/unpack pair a language implements an instance with.
--
-- The table is filtered to the language before use, so a miss here means the
-- filter and this lookup have gone out of step.
packerSources :: Lang -> Int -> PackerInstance -> MorlocMonad (Indexed Source, Indexed Source)
packerSources lang m0 pin = case Map.lookup lang (piSources pin) of
  (Just srcs) -> return srcs
  Nothing ->
    MM.throwSourcedError m0 $
      "No" <+> pretty lang <+> "implementation of the Packable instance for"
        <+> squotes (pretty (piHead pin))

-- | The @pack@ source of the most specific instance whose head covers @t@
-- and that implements @pack@ in @lang@, or Nothing when none does.
findCoveringPacker :: Lang -> Int -> Type -> MorlocMonad (Maybe (Indexed Source))
findCoveringPacker lang m0 t = do
  instances <- findPackerInstances
  let useT = type2typeu t
  selected <- selectPackerInstance m0 (Map.member lang . piPacks) useT instances
  return $ case selected of
    Just pin | extractKey (piHead pin) == extractKey useT -> Map.lookup lang (piPacks pin)
    _ -> Nothing

-- | The Packable instance that serves a type where no use site exists, among
-- those that can run: a value of the type is converted in this pool. The same
-- rule as any use selects it (CLS-16), but over the instances the pool can
-- call, since an instance another language gives converts nothing here and
-- all of them agree on the wire form (CLS-20). Only a type no head matches has
-- none; any other failure to select is an error.
selectPackerInstance ::
  Int -> (PackerInstance -> Bool) -> TypeU -> [PackerInstance] -> MorlocMonad (Maybe PackerInstance)
selectPackerInstance m usable t instances = do
  scope <- MM.getGeneralScope
  env <- MM.gets stateInstances
  let candidates = filter usable instances
      keep d = any (samePacker (idKey d)) candidates
      env' = env {ieByClass = Map.adjust (filter keep) FI.packableClass (ieByClass env)}
  case FI.resolvePackable scope env' t of
    Right (EvInstance key _ _, _) -> return (listToMaybe (filter (samePacker key) candidates))
    Right _ -> return Nothing
    Left (FI.NoInstance _ _) -> return Nothing
    Left e ->
      MM.throwSourcedError m $
        "Cannot select a Packable instance for" <+> squotes (pretty t) <> ":"
          <+> FI.explainResolveError prettyConstraint e
  where
    samePacker key pin = case FI.keyPackedHead key of
      Just h -> generalizes True h (piHead pin) && generalizes True (piHead pin) h
      Nothing -> False

resolvePacker ::
  Lang ->
  Int ->
  TypeF ->
  PackerInstance ->
  MorlocMonad (Either MDoc TypePacker)
resolvePacker lang m0 resolvedType@(AppF _ _) pin = do
  -- The wire form is written as whatever names the instance used, so a record
  -- wire form arrives as the record's name. 'inferConcreteTypeU' resolves the
  -- concrete side to the record body, so the general side has to be resolved
  -- too; weaving a name against an expanded body has no meaning.
  (_, gscope) <- getScope lang
  let unpackedGeneralType = either (const (piWire pin)) id (TE.evaluateType gscope (piWire pin))
      packedGeneralType = piHead pin
  (srcPacked, srcUnpacked) <- packerSources lang m0 pin
  packedConcreteType <- inferConcreteTypeU lang (Idx m0 packedGeneralType)
  unpackedConcreteType <- inferConcreteTypeU lang (Idx m0 unpackedGeneralType)
  maybeUnpackedType <-
    resolveP
      gscope
      resolvedType
      packedConcreteType
      unpackedConcreteType
      (packedGeneralType, unpackedGeneralType)

  case maybeUnpackedType of
    (Right unpackedType) ->
      return . Right $
        TypePacker
          { typePackerPacked = resolvedType
          , typePackerUnpacked = unpackedType
          , typePackerForward = srcPacked
          , typePackerReverse = srcUnpacked
          }
    (Left reason) -> return (Left reason)
  where
    -- Both sides of the packer function are guaranteed to have the same
    -- generic values, this is guaranteed by the implementation of
    -- Restructure.hs. So it is sufficient to resolve the generics in the packed
    -- type and map them to the unpacked type.
    --
    -- Example:
    --
    --  resolveP ("dict" "str" "int") ("dict" a b) ("list" ("list" a b) --> ("list" ("list" "str" "int"))
    --                    x_r             x_u                y_u                       y_r
    --
    -- x_u is the unresolved packed type that is extracted before typechecking
    -- x_r is equal to x_u after type inference
    --
    -- () |- x_u <: x_y -| g
    -- y_r = apply g y_u
    --
    -- y_u is the unresolved unpacked type that is extracted with x_u
    --
    -- y_u and y_r are both processed by Restructure.hs and are both guaranteed
    -- to share the same set of generics. We can find the identity of these
    -- generics by subtyping x_u against x_y. The produced context contains
    -- the types for each generic variable. The context can be applied to
    -- y_u to get the final desired y_r.
    resolveP ::
      Scope ->
      TypeF -> -- resolved packed type (e.g., "dict" "str" "int")
      TypeU -> -- unresolved packed type (e.g., "dict" a b)
      TypeU -> -- unresolved unpacked type (e.g., "list" ("list" a b))
      (TypeU, TypeU) -> -- The general unresolved packed and unpacked types
      MorlocMonad (Either MDoc TypeF) -- the resolved unpacked type, or why this instance does not apply
    resolveP gscope a b c generalTypes = do
      let (ga, ca) = unweaveTypeF a
      -- The two subtype steps are match tests, not assertions. An instance whose
      -- head does not cover this use site is simply not a candidate here; only
      -- the caller knows whether some other instance matched, so neither may
      -- abort. Pairing the forms of an instance that matched may.
      case subtype Map.empty b ca emptyGamma of
        (Left typeErr) ->
          return . Left $
            "its concrete form" <+> pretty b <+> "does not cover" <+> pretty ca <> ":" <+> typeErr
        (Right g) -> do
          let unpackedConcreteType = apply g (existential c)
          -- u  is the unresolved general packed type stored in Desugar.hs
          -- gc is the unresolved general unpacked type
          case generalTypes of
            (u, gc) ->
              case subtype gscope u ga emptyGamma of
                (Left typeErr) ->
                  return . Left $
                    "its general form" <+> pretty u <+> "does not cover" <+> pretty ga <> ":" <+> typeErr
                (Right g2) -> do
                 erased <- erasureIn lang
                 case weave gscope erased Map.empty (apply g2 (existential gc)) unpackedConcreteType of
                    Right t -> return (Right t)
                    Left e ->
                      MM.throwSourcedError m0 $
                        "The unpacked form of a matching Packable instance cannot be paired with its"
                          <+> pretty lang <+> "form:" <+> e

    -- Replaces each generic term with an existential term of the same name
    existential :: TypeU -> TypeU
    existential (ForallU v t0) = substitute v (existential t0)
    existential t0 = t0
resolvePacker _ m0 _ _ = MM.throwSourcedError m0 $ "No packer found for this type"

cv2tv :: CVar -> TVar
cv2tv (CV x) = TV x

unweaveTypeF :: TypeF -> (TypeU, TypeU)
unweaveTypeF (UnkF (FV gv cv)) = (VarU gv, VarU (cv2tv cv))
unweaveTypeF (VarF (FV gv cv)) = (VarU gv, VarU (cv2tv cv))
unweaveTypeF (FunF ts t) =
  let (gt, ct) = unweaveTypeF t
      (gts, cts) = unzip $ map unweaveTypeF ts
   in (FunU gts gt, FunU cts ct)
unweaveTypeF (AppF t ts) =
  let (gt, ct) = unweaveTypeF t
      (gts, cts) = unzip $ map unweaveArg ts
   in (AppU gt gts, AppU ct cts)
unweaveTypeF (NamF n (FV gv cv) ps rs) =
  let (psg, psc) = unzip $ map unweaveArg ps
      fields = map (second unweaveTypeF) rs
   in (NamU n gv psg [(k, g) | (k, (g, _)) <- fields], NamU n (cv2tv cv) psc [(k, c) | (k, (_, c)) <- fields])
unweaveTypeF (OptionalF t) =
  let (gt, ct) = unweaveTypeF t
   in (OptionalU gt, OptionalU ct)

-- A reference to a record unweaves to the record named at its arguments.
unweaveTypeF (RecF (FV gv cv) []) = (VarU gv, VarU (cv2tv cv))
unweaveTypeF (RecF (FV gv cv) ps) =
  let (gs, cs) = unzip (map unweaveArg ps)
   in (AppU (VarU gv) gs, AppU (VarU (cv2tv cv)) cs)
unweaveTypeF (EnumF (FV gv cv) _ _) = (VarU gv, VarU (cv2tv cv))
unweaveTypeF (VariantF (FV gv cv) _ _) = (VarU gv, VarU (cv2tv cv))


-- | A kind argument has no concrete/general distinction; it is duplicated.
unweaveArg :: ArgF -> (TypeU, TypeU)
unweaveArg (TyA t) = unweaveTypeF t
unweaveArg (KiA (RowK cols)) = unweaveTypeF (NamF NamRecord (FV anonRecordVar (CV "@REC")) [] cols)
unweaveArg (KiA k) = let u = ktermU (kargType k) in (u, u)

{- | Given a list of possible ways to (de)serialize data between two languages,
choose one (or none if the list is empty). Currently I just take the first
in the list, but different cycles may have very different performance, so
this will be an important optimization step later on.
-}
chooseSerializationCycle ::
  [(SerialAST, SerialAST)] ->
  Maybe (SerialAST, SerialAST)
chooseSerializationCycle [] = Nothing
chooseSerializationCycle (x : _) = Just x

{- | Determine if a SerialAST can be directly translated to JSON, if not it
will need to be further reduced.
-}
isSerializable :: SerialAST -> Bool
isSerializable s | generatedObject s = True
isSerializable (SerialPack _ _) = False
isSerializable (SerialList _ _ x) = isSerializable x
isSerializable (SerialTuple _ xs) = all isSerializable xs
isSerializable (SerialObject _ _ _ rs) = all (isSerializable . snd) rs
isSerializable (SerialReal _) = True
isSerializable (SerialFloat32 _) = True
isSerializable (SerialFloat64 _) = True
isSerializable (SerialInt _) = True
isSerializable (SerialInt8 _) = True
isSerializable (SerialInt16 _) = True
isSerializable (SerialInt32 _) = True
isSerializable (SerialInt64 _) = True
isSerializable (SerialUInt _) = True
isSerializable (SerialUInt8 _) = True
isSerializable (SerialUInt16 _) = True
isSerializable (SerialUInt32 _) = True
isSerializable (SerialUInt64 _) = True
isSerializable (SerialBool _) = True
isSerializable (SerialString _) = True
isSerializable (SerialIFile _ _) = True
isSerializable (SerialOStream _ _) = True
isSerializable (SerialIStream _ _) = True
isSerializable (SerialClosure _ _) = True
isSerializable (SerialNull _) = True
isSerializable (SerialOptional _ x) = isSerializable x
-- A back-reference adds nothing: the fields of the object it names are
-- checked where that object is.
isSerializable (SerialRec _ _) = True
isSerializable (SerialEnum _ _ _) = True
isSerializable (SerialVariant _ _ c as) = c || all (all isSerializable . snd) as
-- A value of a type this language does not know stays in its serial form.
isSerializable (SerialUnknown _) = True

prettySerialOne :: SerialAST -> MDoc
prettySerialOne (SerialPack _ _) = "SerialPack"
prettySerialOne (SerialList v _ x) = "SerialList" <> angles (pretty v) <> parens (prettySerialOne x)
prettySerialOne (SerialTuple v xs) = "SerialTuple" <> angles (pretty v) <> tupled (map prettySerialOne xs)
prettySerialOne (SerialObject r _ _ rs) =
  block 4 ("SerialObject@" <> viaShow r) $
    vsep (map (\(k, v) -> parens (viaShow k) <> "=" <> prettySerialOne v) rs)
prettySerialOne (SerialEnum v _ ns) =
  "SerialEnum" <> angles (pretty v) <> tupled (map pretty ns)
prettySerialOne (SerialVariant v _ _ as) =
  "SerialVariant" <> angles (pretty v) <> tupled [pretty n | (n, _) <- as]
prettySerialOne (SerialReal _) = "SerialReal"
prettySerialOne (SerialFloat32 _) = "SerialFloat32"
prettySerialOne (SerialFloat64 _) = "SerialFloat64"
prettySerialOne (SerialInt _) = "SerialInt"
prettySerialOne (SerialInt8 _) = "SerialInt8"
prettySerialOne (SerialInt16 _) = "SerialInt16"
prettySerialOne (SerialInt32 _) = "SerialInt32"
prettySerialOne (SerialInt64 _) = "SerialInt64"
prettySerialOne (SerialUInt _) = "SerialUInt"
prettySerialOne (SerialUInt8 _) = "SerialUInt8"
prettySerialOne (SerialUInt16 _) = "SerialUInt16"
prettySerialOne (SerialUInt32 _) = "SerialUInt32"
prettySerialOne (SerialUInt64 _) = "SerialUInt64"
prettySerialOne (SerialBool _) = "SerialBool"
prettySerialOne (SerialString _) = "SerialString"
prettySerialOne (SerialIFile _ _) = "SerialIFile"
prettySerialOne (SerialOStream _ _) = "SerialOStream"
prettySerialOne (SerialIStream _ _) = "SerialIStream"
prettySerialOne (SerialClosure _ _) = "SerialClosure"
prettySerialOne (SerialNull _) = "SerialNull"
prettySerialOne (SerialOptional _ x) = "SerialOptional" <> parens (prettySerialOne x)
prettySerialOne (SerialRec v _) = "SerialRec" <> angles (pretty v)
prettySerialOne (SerialUnknown _) = "SerialUnknown"

-- | Build a SerialAST for a general (nexus-side) type. The Set
-- parameter tracks alias names currently being expanded so a
-- recursive alias (e.g. @type Pair a = (a, ?(Pair a))@) emits a
-- @SerialRec@ back-reference instead of recursing into itself
-- forever. Mirrors @stateSerialAncestors@ in @Serial.makeSerialAST'@
-- on the pool side -- the nexus needs the same protection because
-- top-level constant bindings whose RHS is a recursive-type literal
-- route through @annotateGasts@ here rather than through a pool.
generalTypeToSerialAST :: Int -> Type -> MorlocMonad SerialAST
-- The nexus evaluator runs a suspension where it is written, so an
-- expression of type <E> T produces a T. Only the root is a suspension the
-- evaluator runs; one nested inside a value is a closure the evaluator
-- cannot hold, and the walk below refuses it.
generalTypeToSerialAST i (EffectT _ t) = generalTypeToSerialAST' i Set.empty t
generalTypeToSerialAST i t = generalTypeToSerialAST' i Set.empty t

-- The ancestor set holds the TYPES on the path above the one being
-- lowered, and a self-reference is recognised against it. A structural
-- occurrence (an applied type, a record) is a back-edge only when the same
-- instantiation is already on the path: the inner @Box Int@ of a
-- @Box (Box Int)@ is a different type from the outer, and cutting it would
-- write a schema that says the value contains itself. A bare name is the
-- one occurrence that carries no arguments -- an alias body's or record's
-- own reference to itself -- so it matches by name.
generalTypeToSerialAST' :: Int -> Set.Set Type -> Type -> MorlocMonad SerialAST
generalTypeToSerialAST' i anc (VarT v)
  | v == BT.real = return $ SerialReal (FV v (CV ""))
  -- Dispatch f32/f64 to the precision-specific SerialAST constructors,
  -- not SerialReal. checkRealBounds (and any future bound check) keys off
  -- this distinction to bound a literal against its target type's range
  -- (Float32 max ~3.4e38 vs Float64 max ~1.8e308). Collapsing both to
  -- SerialReal makes Float32 overflow checks silently fall through to
  -- the Float64 path.
  | v == BT.f32 = return $ SerialFloat32 (FV v (CV ""))
  | v == BT.f64 = return $ SerialFloat64 (FV v (CV ""))
  | v == BT.int = return $ SerialInt (FV v (CV ""))
  | v == BT.uint = return $ SerialUInt (FV v (CV ""))
  | v == BT.i8 = return $ SerialInt8 (FV v (CV ""))
  | v == BT.i16 = return $ SerialInt16 (FV v (CV ""))
  | v == BT.i32 = return $ SerialInt32 (FV v (CV ""))
  | v == BT.i64 = return $ SerialInt64 (FV v (CV ""))
  | v == BT.u8 = return $ SerialUInt8 (FV v (CV ""))
  | v == BT.u16 = return $ SerialUInt16 (FV v (CV ""))
  | v == BT.u32 = return $ SerialUInt32 (FV v (CV ""))
  | v == BT.u64 = return $ SerialUInt64 (FV v (CV ""))
  | v == BT.bool = return $ SerialBool (FV v (CV ""))
  | v == BT.str = return $ SerialString (FV v (CV ""))
  | v == BT.unit = return $ SerialNull (FV v (CV ""))
  -- A kindless table declared without parameters is a terminal type; it
  -- lowers to the bare @T@ wire token rather than the alias-expansion
  -- path below, which rejects terminals.
  | BT.isTableVar v = return $ SerialObject NamTable (FV v (CV "")) [] []
  | any ((== Just v) . typeHeadT) (Set.toList anc) = return $ SerialRec (FV v (CV "")) []
  | otherwise = do
      scope <- MM.gets stateGeneralTypedefs
      -- A `data` type is a leaf here: its scope body is a constructor-name
      -- table, not a parent type, so the alias-expansion path below would
      -- try to serialize the table itself. This is the nexus's pure-morloc
      -- path, reached whenever a function over an enum has no sourced
      -- implementation and therefore runs in the nexus rather than a pool.
      case dataCtorsOfName scope v of
       Just ctors
         | all (null . snd) ctors -> return $ SerialEnum (FV v (CV "")) [] (map fst ctors)
       -- A `data` whose constructors take arguments. Each arm's field types
       -- are walked with this type pushed onto the ancestor set, so a
       -- constructor naming its own type becomes a back-reference rather
       -- than recursing forever -- the same cut the alias path below makes.
       Just arms -> do
                   anc' <- descendT i (VarT v) anc
                   arms' <- mapM
                     (\(n, ts) -> (,) n <$> mapM (generalTypeToSerialAST' i anc' . typeOf) ts)
                     arms
                   return $ SerialVariant (FV v (CV "")) [] False arms'
       Nothing
         | Just unfolded <- aliasOfData scope (VarT v) -> generalTypeToSerialAST' i anc unfolded
       Nothing -> case Map.lookup v scope of
        (Just [(_, _, _, True, _)]) -> error "Cannot handle terminal types"
        (Just [([], t', _, False, _)]) -> do
          -- Same retag-outer rule as in @resolveAliasApp@: the alias's
          -- body has a different outer constructor (e.g. @List@ for
          -- @type Pat = [Pat]@), but the @&Pat@/@^Pat@ pair must agree
          -- on the alias's own name. Retag the outer SerialAST node
          -- with @v@ after recursing.
          anc' <- descendT i (VarT v) anc
          inner <- generalTypeToSerialAST' i anc' (typeOf t')
          return $ retagOuterName v inner
        (Just [_]) -> MM.throwSourcedError i $
          "cannot serialize parameterised pure morloc type:" <+> pretty v
        Nothing -> MM.throwSourcedError i $
          "cannot serialize unknown type variable:" <+> pretty v
        x -> MM.throwSourcedError i $
          "cannot serialize type" <+> pretty v
            <+> "-- unexpected scope shape" <+> pretty (show x)
generalTypeToSerialAST' i anc t0@(AppT (VarT v) [TyA t])
  | Set.member t0 anc = return $ SerialRec (FV v (CV "")) [keyArgF (TyA t)]
  | v == BT.list = SerialList (FV v (CV "")) Nothing <$> generalTypeToSerialAST' i anc t
  | v == BT.ifileVar   = SerialIFile   (FV v (CV "")) <$> handleStorage i anc v t
  | v == BT.ostreamVar = SerialOStream (FV v (CV "")) <$> handleStorage i anc v t
  | v == BT.istreamVar = SerialIStream (FV v (CV "")) <$> handleStorage i anc v t
  | otherwise = appliedTypeToSerialAST i anc t0 v [TyA t]
-- A Vector's literal length annotates the list it lowers to (DIM-8).
generalTypeToSerialAST' i anc t0@(AppT (VarT v) [n, a])
  | v == BT.vector, not (Set.member t0 anc) = do
      ast <- appliedTypeToSerialAST i anc t0 v [n, a]
      return $ case (kindArgOf (argU n), ast) of
        (Just k@(NatLitK _), SerialList x _ inner) -> SerialList x (Just k) inner
        _ -> ast
generalTypeToSerialAST' i anc t0@(AppT (VarT v) ts)
  | Set.member t0 anc = return $ SerialRec (FV v (CV "")) (map keyArgF ts)
  | v == (BT.tuple (length ts)) =
      SerialTuple (FV v (CV "")) <$> mapM (generalTypeToSerialAST' i anc) (tyArgs ts)
  -- A Table lowers to a SerialObject NamTable. The encoder emits the
  -- @T@ wire token (or @T:K<entries>@ when the row is concrete), which
  -- is itself the dispatch signal for the Arrow-SHM path; no
  -- concrete-type hint is attached.
  | BT.isTableVar v = do
      let cols = case ts of
            [_, TyA (NamT _ _ _ rs)] -> rs
            _                  -> []
      colASTs <- mapM (secondM (generalTypeToSerialAST' i anc)) cols
      checkTableColumns i colASTs
      return $ SerialObject NamTable (FV BT.table (CV "")) [] colASTs
  | otherwise = appliedTypeToSerialAST i anc t0 v ts
generalTypeToSerialAST' i anc (OptionalT t) = do
  inner <- generalTypeToSerialAST' i anc t
  return $ SerialOptional (FV (TV "Optional") (CV "")) inner
generalTypeToSerialAST' i anc t0@(NamT o v ps rs)
  | Set.member t0 anc = return $ SerialRec (FV v (CV "")) (map keyArgF ps)
  | otherwise = do
      -- Add the record to the ancestor set before recursing into its
      -- fields: a recursive record (e.g. @record Tree where children ::
      -- [Tree]@) has a field whose type mentions @Tree@ again, which would
      -- otherwise expand back into the same NamT and loop. Parameter types
      -- are already substituted into the field types @rs@ by this point;
      -- they ride along so a back-reference can name this instantiation
      -- apart from another of the same record.
      anc' <- descendT i t0 anc
      SerialObject o (FV v (CV "")) (map keyArgF ps)
        <$> mapM (secondM (generalTypeToSerialAST' i anc')) rs
generalTypeToSerialAST' i _ t@(FunT _ _) = MM.throwSourcedError i $
  "A command evaluated without a language pool cannot hold a function value (here of type"
    <+> pretty t <> "); import a language so the command runs in a pool"
generalTypeToSerialAST' i _ (UnkT v) = undeterminedError i [v]
generalTypeToSerialAST' i _ t = MM.throwSourcedError i $
  "cannot serialize type:" <+> pretty t

-- | A general type in the codegen-level form, with no concrete names.
-- Used only to key a serial AST node's instantiation so a back-reference
-- can be matched to the node it cuts against; two occurrences of one
-- type map to equal keys, which is all the matching needs.
-- A kind argument keys as a pool sees it: a length that is not ground
-- carries none (DIM-8), so it changes no wire form.
keyArgF :: ArgT -> ArgF
keyArgF (KiA k) = KiA (groundK k)
keyArgF (TyA t) = TyA (keyTypeF t)

keyTypeF :: Type -> TypeF
keyTypeF (UnkT v) = UnkF (FV v (CV ""))
keyTypeF (VarT v) = VarF (FV v (CV ""))
keyTypeF (FunT ts t) = FunF (map keyTypeF ts) (keyTypeF t)
keyTypeF (AppT t ts) = AppF (keyTypeF t) (map keyArgF ts)
keyTypeF (NamT o v ps rs) = NamF o (FV v (CV "")) (map keyArgF ps) [(k, keyTypeF t) | (k, t) <- rs]
keyTypeF (EffectT _ t) = keyTypeF t
keyTypeF (OptionalT t) = OptionalF (keyTypeF t)

-- | The general name at a type's head, when it has one.
typeHeadT :: Type -> Maybe TVar
typeHeadT (VarT v) = Just v
typeHeadT (AppT (VarT v) _) = Just v
typeHeadT (NamT _ v _ _) = Just v
typeHeadT _ = Nothing

-- | Step into a type, with a bound on how deep the walk may go. An
-- expansion that does not converge -- a type whose every ply is a new
-- instantiation -- has no finite wire form, and the bound is what turns
-- that into an error a reader can act on rather than a compiler that
-- allocates until the machine gives out. It sits far above any real
-- nesting.
descendT :: Int -> Type -> Set.Set Type -> MorlocMonad (Set.Set Type)
descendT i t anc
  | Set.size anc >= 100 =
      MM.throwSourcedError i $
        "Cannot build a wire form for" <+> pretty t <> ":"
          <+> "its expansion does not terminate."
  | otherwise = return (Set.insert t anc)


-- | An applied type constructor: either a `data` type whose parameters must
-- be instantiated before its arms are walked, or an alias to expand.
--
-- A `data` is a leaf here for the same reason a bare one is in the @VarT@
-- clause: its scope body is a constructor table, not a parent type, so
-- alias expansion would try to serialize the table itself. The difference
-- is that the declaration's parameters must first be substituted with the
-- applied arguments, or an arm mentioning a parameter would serialize the
-- bare variable.
appliedTypeToSerialAST :: Int -> Set.Set Type -> Type -> TVar -> [ArgT] -> MorlocMonad SerialAST
appliedTypeToSerialAST i anc t0 v ts = do
  scope <- MM.gets stateGeneralTypedefs
  case dataCtorsOfName scope v of
    Just ctors
      | all (null . snd) ctors -> return $ SerialEnum (FV v (CV "")) [] (map fst ctors)
    Just arms -> do
                let params = maybe [] fst (dataDeclOfName scope v)
                    -- each argument against its parameter, then the types
                    inst = instantiateParams [(p, t) | (p, TyA t) <- zipSame params ts]
                anc' <- descendT i t0 anc
                arms' <- mapM
                  (\(n, fts) ->
                     (,) n <$> mapM (generalTypeToSerialAST' i anc' . inst . typeOf) fts)
                  arms
                return $ SerialVariant (FV v (CV "")) (map keyArgF ts) False arms'
    Nothing -> resolveAliasApp i anc t0 v ts

-- The self-recursion cut for an applied alias is made by the caller, which
-- tests the whole applied type against the ancestor set: a @^name@
-- back-reference is emitted for an instantiation already being expanded,
-- and the runtime resolves it against the enclosing @&name@.
resolveAliasApp :: Int -> Set.Set Type -> Type -> TVar -> [ArgT] -> MorlocMonad SerialAST
resolveAliasApp i anc t0 v ts = do
      scope <- MM.gets stateGeneralTypedefs
      case Map.lookup v scope of
        _ | Just unfolded <- aliasOfData scope t0 -> generalTypeToSerialAST' i anc unfolded
        (Just [(params, body, _, False, _)]) -> do
          -- Substituted before erasure, so that a Nat argument reaches the
          -- Vector it sizes (DIM-8); the erased body has none left to fill.
          let resolved = typeOf (instantiateParams [(tv, argU arg) | (tv, arg) <- paramPairs params ts] body)
          anc' <- descendT i t0 anc
          inner <- generalTypeToSerialAST' i anc' resolved
          -- The expanded body's outer constructor is the alias's
          -- underlying shape (e.g. @Tuple2@ for @type Pair a = (a, ?(Pair a))@).
          -- We must retag the outer SerialAST node with the alias's own
          -- name so the @&name@ declaration emitted by the schema encoder
          -- matches the @^name@ back-references inside (which carry the
          -- alias's name from the @SerialRec@ created by the cutoff
          -- above). Without this retag, an outer @SerialTuple Tuple2@
          -- produces no @&Pair@ on the wire and the @^Pair@ inside
          -- becomes a dangling back-reference.
          return $ retagOuterName v inner
        _ -> MM.throwSourcedError i $
          "cannot serialize type" <+> pretty (AppT (VarT v) ts)
            <+> "-- no per-language alias resolution for" <+> pretty v
            <> ". If" <+> pretty v <+> "is a newtype handle, add"
            <+> "`newtype" <+> pretty v <+> "<params> = <wire-type>` in stdlib/internal."

-- | Replace the outermost FVar's general name with the alias's name.
-- Used after expanding an alias body to keep the alias's identity on
-- the SerialAST's outer node so the @&name@ wire declaration matches
-- the @^name@ back-references produced by @SerialRec@. Preserves the
-- concrete-name slot (empty for nexus-side SerialASTs) and the node's
-- structural shape; primitives and @SerialRec@ pass through unchanged.
retagOuterName :: TVar -> SerialAST -> SerialAST
retagOuterName v' s = case s of
  SerialList     (FV _ cv) d inner -> SerialList     (FV v' cv) d inner
  SerialTuple    (FV _ cv) xs      -> SerialTuple    (FV v' cv) xs
  SerialObject o (FV _ cv) ps rs -> SerialObject o (FV v' cv) ps rs
  SerialOptional (FV _ cv) inner   -> SerialOptional (FV v' cv) inner
  SerialEnum     (FV _ cv) ps ns   -> SerialEnum     (FV v' cv) ps ns
  SerialVariant  (FV _ cv) ps c as -> SerialVariant  (FV v' cv) ps c as
  _ -> s

-- | The unfolding of an alias whose head-normal form is a `data` type. The
-- type serializes as the `data` type under the `data` type's own name, the
-- name its constructors' fields use to refer back to it.
aliasOfData :: Scope -> Type -> Maybe Type
aliasOfData scope t = case TE.dataHead scope u of
  Just (n, _, _) | Just n /= typeHeadT t -> Just (typeOf (TE.unWhnf u))
  _ -> Nothing
  where
    u = TE.whnf scope (type2typeu t)
