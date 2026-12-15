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
  , toWire
  , WireTarget (..)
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
  , serialAstToType
  , serialAstToNativeType
  , shallowType
  , WireSchema
  , wsConcrete
  , wsGeneral
  , wireSchema
  , generalWireOf
  , generalSchemaText
  , wireSchemaOf
  , checkWireSchemas
  , wireParts
  , checkWireSchemasOnce
  , closedLayer
  , closeClosures
  , closedSubtrees
  , typeKey
  , wireRoots
  , wireNodes
  , unboundRefs
  , canonicalRecIds
  , encode64
  , closureWireSchema
  , closureTuple
  , schemaGraph
  , schemaRootForm
  , WriterMark (..)
  , WriterFault (..)
  , writerSchemaText
  , recordNames
  , schemaOfHeld
  , WireShape (..)
  , WireScalar (..)
  , wireShape
  , isFixedWidthShape
  , generalTypeToSerialAST
  , generalAstOf
  ) where

import Morloc.Data.Zip (zipWithSame)
import Data.Functor.Identity (Identity (..))
import GHC.Stack (HasCallStack, callStack)
import qualified Data.Set as Set
import qualified Data.Text as DT
import Text.Printf (printf)
import Data.Word (Word8)
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.Infer
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.SchemaText (SchemaGraph (..), SchemaNode (..), WireFault (..), canonicalSchemaText, encode64, encodeKey, maxSchemaDepth, wireSchemaOfGraphs)
import Control.Monad.State.Strict (StateT, get, modify, put, runStateT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Except (throwError)
import qualified Data.IntMap.Strict as IntMap
import Morloc.CodeGenerator.Nominal (KeyType (..), KeyArg (..), KeyKind (..), NomKey (..))
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE
import qualified Morloc.Frontend.Instances as FI
import Morloc.Typecheck.Internal (apply, emptyGamma, expandTransparentAliases, kindedChildren, mapTypeUChildren, prettyConstraint, qualify, substitute, subtype, unqualify)
import Morloc.Frontend.TypeNames (isReservedTypeName)

-- | Classification of how an aliased outer type maps onto the wire form.
-- Computed by 'makeSerialAST'' from the gscope alias body's outer head.
-- The outer fv (runtime identity) is preserved separately on List/Tuple
-- shapes so the user's concrete mapping survives onto the schema hint.
data AliasShape
  = AliasIsList TypeU      -- ^ body is `List elemT`; element type carried
  | AliasIsTuple [TypeU]   -- ^ body is `Tuple_n a b ...`; field types carried
  | AliasIsOther TypeU     -- ^ any other body: the type is its parent on the wire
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
    go (SerialList _ _ v (Just d) s) = AppF (VarF v) [KiA d, TyA (go s)]
    go (SerialList _ _ v Nothing s) = AppF (VarF v) [TyA (go s)]
    go (SerialTuple _ v ss) = AppF (VarF v) (map (TyA . go) ss)
    go (SerialObject _ o n ps rs) = NamF o n ps (map (second go) rs)
    go (SerialRef _ v ps) = RecF v ps
    go (SerialEnum v ps ns) = EnumF v ps ns
    go (SerialVariant _ v ps _ as) = VariantF v ps [(n, map go fs) | (n, fs) <- as]
    go (SerialPrim x _) = VarF x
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
generatedObject (SerialObject _ _ (FV _ (CV "struct")) _ _) = True
generatedObject _ = False

-- | A node that converts its own fields: a generated record, or a `data`
-- type in a compiled pool (GEN-14). It is held and unpacked as its native
-- type.
convertsItself :: SerialAST -> Bool
convertsItself (SerialVariant _ _ _ c _) = c
convertsItself s = generatedObject s

throughNodes :: ([SerialAST] -> SerialAST -> TypeF) -> SerialAST -> TypeF
throughNodes onClosure s
  | convertsItself s = serialAstToNativeType s
  | otherwise = case s of
      SerialPack _ (_, inner) -> throughNodes onClosure inner
      SerialList _ _ v (Just d) x -> AppF (VarF v) [KiA d, TyA (throughNodes onClosure x)]
      SerialList _ _ v Nothing x -> AppF (VarF v) [TyA (throughNodes onClosure x)]
      SerialTuple _ v xs -> AppF (VarF v) (map (TyA . throughNodes onClosure) xs)
      SerialObject _ o n ps rs -> NamF o n ps (map (second (throughNodes onClosure)) rs)
      SerialOptional _ x -> OptionalF (throughNodes onClosure x)
      SerialVariant _ v ps _ as -> VariantF v ps [(c, map (throughNodes onClosure) fs) | (c, fs) <- as]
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
      SerialObject _ NamTable _ _ _ -> Just "a table"
      SerialIFile {} -> Just "a file handle"
      SerialOStream {} -> Just "a stream"
      SerialIStream {} -> Just "a stream"
      SerialClosure {} -> Just "a function"
      SerialUnknown _ -> Just "a type the program leaves undetermined"
      _ -> firstOf (serialKids s0)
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
serialAstHasString (SerialPrim _ PStr) = True
serialAstHasString (SerialClosure captured _) = any serialAstHasString captured
serialAstHasString s = any serialAstHasString (serialKids s)

-- | The wire schema of a tree (FMT-12), checked against FMT-13. A text too
-- deep is an error at the source of the type, @i@; a tree with an unbound
-- back-reference, or a malformed graph, is a compiler bug.
wireSchema :: HasCallStack => Int -> SerialAST -> Either MorlocError WireSchema
wireSchema i ast = case wireSchemaE ast of
  Left (WireTooDeep d) -> Left (Rejected (AtNode i) (tooDeepMsg d))
  Left (WireBug why) -> Left (Fault (Just (AtNode i)) (MM.compilerBugMsg callStack (pretty why)))
  Right ws -> Right ws

-- | The wire schema of a tree 'generalTypeToSerialAST' built, which names
-- no concrete type, so its two texts are one.
generalWireOf :: Int -> SerialAST -> MorlocMonad WireSchema
generalWireOf i ast = do
  ws <- MM.liftEither (wireSchema i ast)
  if wsConcrete ws == wsGeneral ws
    then return ws
    else MM.throwCompilerBugAt i $
      "a general type's wire schema carries a concrete-type hint:" <+> pretty (wsConcrete ws)

-- | The text of @schema: the hint-free canonical schema of a general type
-- (INTR-4).
generalSchemaText :: Int -> Type -> MorlocMonad DT.Text
generalSchemaText i t = do
  requireDetermined i t
  wsGeneral <$> (generalAstOf i t >>= generalWireOf i)

-- | The wire schema of a tree taken from a type whose wire schemas were all
-- checked when it was built ('makeSerialAST'): any fault is a compiler bug.
wireSchemaOf :: HasCallStack => SerialAST -> Either MorlocError WireSchema
wireSchemaOf ast = case wireSchemaE ast of
  Left (WireTooDeep d) -> Left (Fault Nothing (MM.compilerBugMsg callStack ("an unchecked wire schema reached a render:" <+> tooDeepMsg d)))
  Left (WireBug why) -> Left (Fault Nothing (MM.compilerBugMsg callStack (pretty why)))
  Right ws -> Right ws

tooDeepMsg :: Int -> MDoc
tooDeepMsg d =
  "This type's wire schema nests" <+> pretty d <+> "levels deep; the runtime reads at most"
    <+> pretty maxSchemaDepth <> ", so it cannot be passed between processes, saved or loaded."

wireSchemaE :: SerialAST -> Either WireFault WireSchema
wireSchemaE ast = do
  case unboundRefs ast of
    [] -> return ()
    (n : _) -> Left (WireBug (render ("a wire schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it")))
  hinted <- either (Left . WireBug) Right (schemaGraph (\k -> render . addHintAs k) ast)
  general <- either (Left . WireBug) Right (schemaGraph (\_ _ -> "") ast)
  wireSchemaOfGraphs hinted general

-- | Refuse a type any of whose wire schemas nests deeper than the runtime
-- parses (FMT-13): the tree, and every part of it a program can write on
-- its own -- each closed subtree of it, of every closure signature it
-- reaches and of every handle's stored form, each distinct tree once.
checkWireSchemas :: Int -> SerialAST -> MorlocMonad ()
checkWireSchemas i ast = do
  _ <- either throwError return (wireSchema i ast)
  mapM_ (either throwError return . wireSchema i) (Set.toList (wireParts [ast] `Set.difference` Set.fromList [ast, closedLayer ast]))

-- | 'checkWireSchemas', once per type: the tree built for a type is the
-- same each time it is built.
checkWireSchemasOnce :: (DT.Text, Either Type TypeF) -> Int -> SerialAST -> MorlocMonad ()
checkWireSchemasOnce key i ast = do
  done <- MM.gets (Set.member key . stateWireChecked)
  unless done $ do
    checkWireSchemas i ast
    MM.modify (\s -> s {stateWireChecked = Set.insert key (stateWireChecked s)})

-- | The closed subtrees of some trees, of the closure signatures they
-- reach and of the stored forms of the handles in them, to a fixed point.
wireParts :: [SerialAST] -> Set.Set SerialAST
wireParts = go Set.empty
  where
    go seen [] = seen
    go seen (t : ts) =
      let new = Set.fromList (concatMap (closedSubtrees (const True)) (wireRoots [t])) `Set.difference` seen
          stored = [x | n <- Set.toList new, Just x <- [storedForm n]]
       in go (seen <> new) (stored <> ts)
    storedForm n = case n of
      SerialIFile _ x -> Just x
      SerialOStream _ x -> Just x
      SerialIStream _ x -> Just x
      _ -> Nothing

-- | Where a return's own `@encoding` reaches (WIRE-13): its value, or the
-- elements of the list a stream writes, or nowhere.
data WriterMark = MarkValue | MarkElements | MarkNone
  deriving (Eq, Show)

-- | Why a writer schema cannot be made.
data WriterFault
  = -- | An `@encoding` reaches a value that is not a byte list: the record
    -- and field it is written on, or Nothing for the return itself.
    WriterNotBytes (Maybe (TVar, Key))
  | WriterFault WireFault
  deriving (Eq, Show)

-- | The names of the records in a tree.
recordNames :: SerialAST -> [TVar]
recordNames ast = Set.toList (Set.fromList [v | SerialObject _ k (FV v _) _ _ <- serialSubtrees ast, k /= NamTable])

-- | The text JSON writers read a value's encodings from (WIRE-13): the
-- general text with a @base64@ hint on each byte list an `@encoding`
-- reaches, or Nothing when none reaches one. A field's encoding holds
-- wherever its record occurs. The hint reads back only here, so no
-- language's type can be taken for it.
writerSchemaText :: WriterMark -> Map.Map TVar (Set.Set Key) -> SerialAST -> Either WriterFault (Maybe DT.Text)
writerSchemaText mark fields ast = do
  marked <- markRoot ast >>= walk
  if marked == ast
    then return Nothing
    else do
      graph <- either (Left . WriterFault . WireBug) Right (schemaGraph (const writerHint) marked)
      (t, d) <- either (Left . WriterFault . WireBug) Right (canonicalSchemaText graph)
      if d > maxSchemaDepth then Left (WriterFault (WireTooDeep d)) else return (Just t)
  where
    marker = FV (TV "@encoding base64") (CV "@encoding base64")
    writerHint v = if v == marker then "<base64>" else ""

    markRoot a = case mark of
      MarkNone -> Right a
      MarkValue -> asBytes Nothing a
      MarkElements -> case a of
        SerialList k r v d e -> SerialList k r v d <$> asBytes Nothing e
        _ -> Left (WriterNotBytes Nothing)

    asBytes at a = case a of
      SerialOptional v inner -> SerialOptional v <$> asBytes at inner
      SerialPack v (p, inner) -> (\x -> SerialPack v (p, x)) <$> asBytes at inner
      SerialList k r _ d e | isByte e -> Right (SerialList k r marker d e)
      _ -> Left (WriterNotBytes at)

    isByte e = case e of
      SerialPrim _ PU8 -> True
      SerialPack _ (_, inner) -> isByte inner
      _ -> False

    walk a = case a of
      SerialObject r k fv@(FV v _) ps rs | k /= NamTable -> do
        rs' <- mapM (\(key, x) -> walk x >>= \x' -> if Set.member key (Map.findWithDefault Set.empty v fields)
                                                      then (,) key <$> asBytes (Just (v, key)) x'
                                                      else Right (key, x')) rs
        Right (SerialObject r k fv ps rs')
      SerialList k r v d e -> SerialList k r v d <$> walk e
      SerialTuple r v xs -> SerialTuple r v <$> mapM walk xs
      SerialOptional v x -> SerialOptional v <$> walk x
      SerialPack v (p, x) -> (\x' -> SerialPack v (p, x')) <$> walk x
      SerialVariant r v ps own arms -> SerialVariant r v ps own <$> mapM (\(n, xs) -> (,) n <$> mapM walk xs) arms
      _ -> Right a

-- | The hint the runtime reads a tree's root with (@\<list\>@, or empty),
-- and whether the root is a list.
schemaRootForm :: HasCallStack => SerialAST -> Either MorlocError (DT.Text, Bool)
schemaRootForm ast = case schemaGraph (\k -> render . addHintAs k) ast of
  Left why -> Left (Fault Nothing (MM.compilerBugMsg callStack (pretty why)))
  Right (SchemaGraph root ns) -> Right $ case IntMap.lookup root ns of
    Just n -> (nodeHint n, maybe False (DT.isPrefixOf "a") (headMay (nodePieces n)))
    Nothing -> ("", False)

data SchemaTok = STText DT.Text | STKid Int

data GraphState = GraphState
  { gsNext :: Int
  , gsNodes :: IntMap.IntMap SchemaNode
  , gsCopies :: [(Int, Int, [DT.Text])]
  }

type GraphM = StateT GraphState (Either DT.Text)

-- | The graph of a closed tree: one node per wire node, a back-reference an
-- edge to its binder's node. A node is labelled with the hint the runtime
-- reads it with (FMT-12): a packer's hint reaches only the occurrence it
-- packs, so a packed occurrence whose hint differs is a node of its own,
-- with the same children, and a back-reference never carries it. A tree
-- that is not closed, or holds a node no schema has, is refused.
schemaGraph :: (ListForm -> FVar -> DT.Text) -> SerialAST -> Either DT.Text SchemaGraph
schemaGraph hint ast = do
  (root, st) <- runStateT (edge Map.empty ast) (GraphState 0 IntMap.empty [])
  let nodes = gsNodes st
      copy m (c, i, packs) = case IntMap.lookup i nodes of
        Just n -> Right (IntMap.insert c n {nodeHint = readHint packs n} m)
        Nothing -> Left "a packed schema node has no target"
  SchemaGraph root <$> foldM copy nodes (gsCopies st)
  where
    -- The runtime applies hints from the innermost out: a record keeps the
    -- first it is given, anything else takes the outermost.
    readHint packs n =
      let applied = filter (not . DT.null) (nodeHint n : reverse packs)
          isRecord = maybe False (DT.isPrefixOf "m") (headMay (nodePieces n))
       in case (isRecord, applied) of
            (_, []) -> ""
            (True, h : _) -> h
            (False, hs) -> last hs

    bug :: DT.Text -> GraphM a
    bug = lift . Left

    edge :: Map.Map RecId Int -> SerialAST -> GraphM Int
    edge env node = case peel [] node of
      -- A closure crosses as a tuple, which the runtime reads as any other.
      (packs, SerialClosure _ _) -> edge env closureTuple >>= packed packs
      (packs, SerialRef r (FV name _) _) -> case Map.lookup r env of
        Just i -> packed packs i
        Nothing -> bug (render ("a wire schema refers back to" <+> squotes (pretty name) <+> "outside any declaration of it"))
      (packs, inner) -> do
        i <- fresh
        let env' = maybe env (\r -> Map.insert r i env) (serialBinder inner)
        toks <- lift (tokens inner)
        parts <- concat <$> mapM (part env') toks
        leaf <- lift (leafDepth inner)
        let (ps, ks) = fromToks parts
            own = case inner of
              SerialObject _ NamTable _ _ _ -> ""
              SerialList k _ v _ _ -> hint k v
              _ -> maybe "" (hint GeneralForm) (nodeVar inner)
        modify (\st -> st {gsNodes = IntMap.insert i (SchemaNode own ps ks leaf) (gsNodes st)})
        packed packs i

    peel packs (SerialPack v (_, s)) = peel (packs <> [hint GeneralForm v]) s
    peel packs s = (packs, s)

    packed [] i = return i
    packed packs i = do
      c <- fresh
      modify (\st -> st {gsCopies = (c, i, packs) : gsCopies st})
      return c

    fresh = do
      st <- get
      put st {gsNext = gsNext st + 1}
      return (gsNext st)

    part _ (Left t) = return [STText t]
    part env (Right s) = (\t -> [STKid t]) <$> edge env s

    fromToks = go "" [] []
      where
        go cur ps ks [] = (reverse (cur : ps), reverse ks)
        go cur ps ks (STText t : xs) = go (cur <> t) ps ks xs
        go cur ps ks (STKid k : xs) = go "" (cur : ps) (k : ks) xs

    alphabetSymbol b
      | isAsciiAlphaNum b = DT.singleton (toEnum (fromIntegral b))
      | otherwise = DT.pack (printf "%%%02X" (fromIntegral b :: Int))
    isAsciiAlphaNum b = (b >= 0x30 && b <= 0x39) || (b >= 0x41 && b <= 0x5a) || (b >= 0x61 && b <= 0x7a)
    count = encode64 . length

    nodeVar n = case n of
      SerialList _ _ v _ _ -> Just v
      SerialTuple _ v _ -> Just v
      SerialObject _ _ v _ _ -> Just v
      SerialEnum v _ _ -> Just v
      SerialVariant _ v _ _ _ -> Just v
      SerialPrim v _ -> Just v
      SerialIFile v _ -> Just v
      SerialOStream v _ -> Just v
      SerialIStream v _ -> Just v
      SerialNull v -> Just v
      SerialOptional v _ -> Just v
      SerialUnknown v -> Just v
      _ -> Nothing

    leafDepth :: SerialAST -> Either DT.Text Int
    leafDepth n = case n of
      SerialIFile _ s -> (+ 1) . snd <$> storage s
      SerialOStream _ s -> (+ 1) . snd <$> storage s
      SerialIStream _ s -> (+ 1) . snd <$> storage s
      _ -> return 0

    tokens :: SerialAST -> Either DT.Text [Either DT.Text SerialAST]
    tokens node = case node of
      SerialList _ _ _ dim s -> return [Left ("a" <> encodeDim dim), Right s]
      SerialTuple _ _ ss -> return (Left ("t" <> count ss) : map Right ss)
      -- Table primitive (Arrow IPC buffer). Open semantics: declared columns
      -- are a *lower bound*; the runtime accepts any Arrow buffer whose schema
      -- contains at least these columns of at least these types.
      SerialObject _ NamTable _ _ [] -> return [Left "T"]
      SerialObject _ NamTable _ _ rs -> return (Left ("T:" <> count rs) : keyed rs)
      SerialObject _ _ _ _ rs -> return (Left ("m" <> count rs) : keyed rs)
      -- `e <count> ( <klen><CtorName> )*`, with the type's own name carried
      -- by the concrete-type hint exactly as a record's is.
      SerialEnum _ _ (EnumTags cs) -> return [Left ("e" <> count cs <> DT.concat (map encodeKey cs))]
      -- `A <count> <symbol>*` in byte order (FMT-14).
      SerialEnum _ _ (EnumSymbols ss) -> return [Left ("A" <> count ss <> DT.concat (map (alphabetSymbol . snd) ss))]
      -- `v <count> ( <klen><ArmName> <arity> <schema>*arity )*`. The arity is
      -- written out rather than implied so a reader can skip an arm without
      -- understanding its field types.
      SerialVariant _ _ _ _ as ->
        return $ Left ("v" <> count as)
          : concat [Left (encodeKey n <> count fs) : map Right fs | (n, fs) <- as]
      SerialPrim _ p -> return [Left (render (primSchemaCode p))]
      -- A handle names its file's schema as a counted, closed string, so a
      -- reopen can check the file against it.
      SerialIFile _ s -> (\(t, _) -> [Left ("F" <> encodeKey t)]) <$> storage s
      SerialOStream _ s -> (\(t, _) -> [Left ("O" <> encodeKey t)]) <$> storage s
      SerialIStream _ s -> (\(t, _) -> [Left ("I" <> encodeKey t)]) <$> storage s
      SerialNull _ -> return [Left "z"]
      SerialOptional _ s -> return [Left "?", Right s]
      SerialUnknown _ -> return [Left "*"]
      SerialClosure {} -> Left "a closure reached the schema node builder"
      SerialPack {} -> Left "a packer reached the schema node builder"
      SerialRef {} -> Left "a reference reached the schema node builder"

    keyed rs = concat [[Left (encodeKey (unKey k)), Right s] | (k, s) <- rs]

    encodeDim (Just (NatLitK n)) = ":" <> DT.pack (show n)
    encodeDim _ = ""

    -- A handle's stored schema is closed on its own and written hint-free.
    storage :: SerialAST -> Either DT.Text (DT.Text, Int)
    storage s = case unboundRefs s of
      [] -> schemaGraph (\_ _ -> "") s >>= canonicalSchemaText
      (n : _) -> Left (render ("a handle's stored schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it"))

-- | A function value crosses as (home language, manifold id, captured
-- argument packets), whatever its signature.
closureWireSchema :: DT.Text
closureWireSchema = "t3sjaau1"

closureTuple :: SerialAST
closureTuple =
  SerialTuple Nothing v [SerialPrim v PStr, SerialPrim v PInt, SerialList GeneralForm Nothing v Nothing (SerialList GeneralForm Nothing v Nothing (SerialPrim v PU8))]
  where
    v = FV (TV "") (CV "")

-- | What a value is, as the command line and the manifest see it.
data WireShape
  = WScalar WireScalar
  | WStr
  | WIFile
  | WEnum
  -- | An alphabet value, with its symbols.
  | WAlphabet [Word8]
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
wireShape (SerialList _ _ _ _ s) = WList (wireShape s)
wireShape (SerialObject _ NamTable _ _ _) = WTable
wireShape (SerialOptional _ s) = WOptional (wireShape s)
wireShape (SerialEnum _ _ (EnumTags _)) = WEnum
wireShape (SerialEnum _ _ (EnumSymbols ss)) = WAlphabet (map snd ss)
wireShape (SerialPrim _ p) = primWireShape p
wireShape (SerialIFile _ _) = WIFile
wireShape (SerialNull _) = WScalar WNull
wireShape _ = WCompound

isFixedWidthShape :: WireShape -> Bool
isFixedWidthShape (WScalar WBigInt) = False
isFixedWidthShape (WScalar WNull) = False
isFixedWidthShape (WScalar _) = True
isFixedWidthShape (WAlphabet _) = True
isFixedWidthShape _ = False

primWireShape :: Prim -> WireShape
primWireShape p = case p of
  PBool -> WScalar WBool
  PStr -> WStr
  PReal -> WScalar (WFloat 8)
  PF32 -> WScalar (WFloat 4)
  PF64 -> WScalar (WFloat 8)
  PInt -> WScalar WBigInt
  PI8 -> WScalar (WSInt 1)
  PI16 -> WScalar (WSInt 2)
  PI32 -> WScalar (WSInt 4)
  PI64 -> WScalar (WSInt 8)
  PUInt -> WScalar (WUInt 8)
  PU8 -> WScalar (WUInt 1)
  PU16 -> WScalar (WUInt 2)
  PU32 -> WScalar (WUInt 4)
  PU64 -> WScalar (WUInt 8)

-- | A primitive's token in the schema text.
primSchemaCode :: Prim -> MDoc
primSchemaCode p = case p of
  PBool -> "b"
  PStr -> "s"
  PReal -> "f8"
  PF32 -> "f4"
  PF64 -> "f8"
  PInt -> "j"
  PI8 -> "i1"
  PI16 -> "i2"
  PI32 -> "i4"
  PI64 -> "i8"
  PUInt -> "u8"
  PU8 -> "u1"
  PU16 -> "u2"
  PU32 -> "u4"
  PU64 -> "u8"

-- | Whether a back-reference to @r@ is written in the wire form beneath a
-- node, outside any nested node that binds @r@ again.
refersTo :: RecId -> SerialAST -> Bool
refersTo r = any from . serialKids
  where
    from n = case n of
      SerialRef r' _ _ -> r' == r
      _ | serialBinder n == Just r -> False
        | otherwise -> any from (serialKids n)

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
  SerialClosure {} -> []
  _ -> serialChildren node

-- | Replace each back-reference that a tree does not bind with its binding
-- node from the environment, inside closure signatures too.
closeIn :: Map.Map RecId SerialAST -> SerialAST -> SerialAST
closeIn env = c []
  where
    c bound n = case n of
      SerialRef r _ _ | r `notElem` bound, Just b <- Map.lookup r env -> c bound b
      _ -> runIdentity (traverseSerial (Identity . c (maybe bound (: bound) (serialBinder n))) n)

-- | Every node of a tree's wire form, with the binders above it. A closure's
-- signature is not entered, nor is a node 'descend' refuses.
scopedNodes :: (SerialAST -> Bool) -> SerialAST -> [(Map.Map RecId SerialAST, SerialAST)]
scopedNodes descend = go Map.empty
  where
    go env s = (env, s) : if descend s then concatMap (go env') (serialKids s) else []
      where
        env' = maybe env (\r -> Map.insert r s env) (serialBinder s)

-- | A node with each child closed under it. The children of a closed node
-- are closed.
closedLayer :: SerialAST -> SerialAST
closedLayer s = case serialBinder s of
  Nothing -> s
  Just r -> runIdentity (traverseSerial (Identity . closeIn (Map.singleton r s)) s)

-- | A tree with each closure its wire form reaches closed against the
-- binders above it, so that each signature is a schema of its own. The
-- rest of the tree is unchanged.
closeClosures :: SerialAST -> SerialAST
closeClosures = go Map.empty
  where
    go env s = case s of
      SerialClosure {} -> closeIn env s
      _ ->
        let env' = maybe env (\r -> Map.insert r s env) (serialBinder s)
        in runIdentity (traverseSerial (Identity . go env') s)

-- | The type a node of a wire form stands for. One type has several trees,
-- by which member of its cycle a walk entered first, and one key. A declared
-- type is keyed by its name and arguments. Any other node is keyed by
-- everything that reaches its schema text: its general and native names,
-- dimension, primitive, packer, table columns and children. A
-- back-reference is keyed as its binder, found in the binders above it in
-- the tree or in 'env'; inside the binder's own key it is 'KBack'. A
-- back-reference bound nowhere is keyed by the name and arguments it
-- carries, its binder's key when that binder is a declared type.
typeKey :: Map.Map RecId SerialAST -> SerialAST -> KeyType
typeKey = go []
  where
    go path env s = case s of
      SerialRef r (FV v _) ps
        | Just i <- elemIndex r path -> KBack i
        | Just b <- Map.lookup r env -> go path env b
        | otherwise -> nom v ps
      SerialObject _ NamTable fv _ rs -> node fv [KKind (KRow (fields rs))]
      SerialObject _ o fv@(FV v _) ps rs
        | v == anonRecordVar -> node fv [KTy (KAnon o (fields rs))]
        | otherwise -> nom v ps
      SerialVariant _ (FV v _) ps _ _ -> nom v ps
      SerialEnum (FV v _) ps _ -> nom v ps
      SerialClosure ins out -> KFun (map (go path env) ins) (go path env out)
      SerialOptional fv x -> node fv [KTy (KOpt (go path env x))]
      SerialPack fv (p, x) ->
        node fv [KKind (KStr (DT.pack (show (val (typePackerForward p), val (typePackerReverse p))))), sub x]
      SerialList _ _ fv d x -> node fv ([argFKey (KiA k) | Just k <- [d]] <> [sub x])
      SerialTuple _ fv xs -> node fv (map sub xs)
      SerialIFile fv x -> node fv [sub x]
      SerialOStream fv x -> node fv [sub x]
      SerialIStream fv x -> node fv [sub x]
      SerialPrim fv p -> node fv [KKind (KStr (DT.pack (show p)))]
      SerialNull fv -> node fv []
      SerialUnknown (FV v (CV c)) -> KApp (KUnk v) [KKind (KStr c)]
      where
        (path', env') = case serialBinder s of
          Just r -> (r : path, Map.insert r s env)
          Nothing -> (path, env)
        sub x = KTy (go path' env' x)
        fields rs = [(k, go path' env' x) | (k, x) <- rs]

    nom v ps = KNom (NomKey v (map argFKey ps))
    node (FV v (CV c)) args = KApp (KVar v) (KKind (KStr c) : args)

-- | The subtrees of a tree's wire form ('serialSubtrees') that 'keep'
-- accepts, each closed against the binders above it.
closedSubtrees :: (SerialAST -> Bool) -> SerialAST -> [SerialAST]
closedSubtrees keep s = [closedLayer (closeIn env x) | (env, x) <- scopedNodes (const True) s, keep x]

-- | Some trees, and the signature forms of every closure their wire forms
-- reach, closed, to a fixed point: each signature is a schema of its own.
wireRoots :: HasCallStack => [SerialAST] -> [SerialAST]
wireRoots = fst . wireWalk (const True) (const False)

-- | The nodes 'keep' accepts in the wire forms of some trees and of every
-- closure signature they reach ('wireRoots'), each closed against the
-- binders above it. Nodes below one that 'descend' refuses are not
-- reached, nor are the signatures of closures there.
wireNodes :: HasCallStack => (SerialAST -> Bool) -> (SerialAST -> Bool) -> [SerialAST] -> [SerialAST]
wireNodes descend keep = snd . wireWalk descend keep

wireWalk :: HasCallStack => (SerialAST -> Bool) -> (SerialAST -> Bool) -> [SerialAST] -> ([SerialAST], [SerialAST])
wireWalk descend keep roots0 = go (1000 :: Int) Set.empty (fresh Set.empty roots0)
  where
    -- Each round takes the signatures first found in the round before, so
    -- the fuel bounds the depth of signature nesting, not the number of
    -- forms.
    go _ _ [] = ([], [])
    go fuel seen gen
      | fuel <= 0 = error . DT.unpack . render $ MM.compilerBugMsg callStack
          "the closure signatures of a wire form did not reach a fixed point"
      | otherwise =
          let seen' = foldr Set.insert seen gen
              scoped = [(env, x) | r <- gen, (env, x) <- scopedNodes descend r]
              nodes = [closeIn env x | (env, x) <- scoped, keep x]
              sigs = [p | (env, x@(SerialClosure {})) <- scoped, SerialClosure ins out <- [closeIn env x], p <- ins <> [out]]
              (roots, rest) = go (fuel - 1) seen' (fresh seen' sigs)
          in (gen <> roots, nodes <> rest)
    fresh _ [] = []
    fresh seen (x : xs)
      | Set.member x seen = fresh seen xs
      | otherwise = x : fresh (Set.insert x seen) xs

-- | Emit a schema hint for a newtype boundary. For a default primitive
-- (gv is one of the built-in base types like Int, Real, Str, etc.) the
-- runtime already knows the native type from the schema tag (`f8`, `j`,
-- `i1`, ...) so no hint is needed; emitting one would clutter the schema
-- with redundant information. A non-base gv comes from a newtype or
-- alias-with-custom-form, where the runtime needs the hint to route to
-- the right packer/unpacker. A list whose form is declared for its arguments only names that form,
-- whatever its head (NATIVE-1).
addHintAs :: ListForm -> FVar -> MDoc
addHintAs _ (FV _ (CV "")) = "" -- no hint if no concrete type is defined
addHintAs OwnForm (FV _ (CV v)) = "<" <> pretty v <> ">"
addHintAs GeneralForm (FV gv (CV v))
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
shallowType (SerialList _ _ v (Just d) s) = AppF (VarF v) [KiA d, TyA (shallowType s)]
shallowType (SerialList _ _ v Nothing s) = AppF (VarF v) [TyA (shallowType s)]
shallowType (SerialTuple _ v ss) = AppF (VarF v) $ map (TyA . shallowType) ss
shallowType (SerialObject _ o n ps rs) = NamF o n ps (map (second shallowType) rs)
shallowType (SerialPrim x _) = VarF x
shallowType (SerialIFile x _) = VarF x
shallowType (SerialOStream x _) = VarF x
shallowType (SerialIStream x _) = VarF x
shallowType (SerialClosure ins out) = FunF (map shallowType ins) (shallowType out)
shallowType (SerialNull x) = VarF x
shallowType (SerialOptional _ s) = OptionalF (shallowType s)
-- A back-reference is a reference to its record at its arguments.
shallowType (SerialRef _ v ps) = RecF v ps
shallowType (SerialEnum v ps ns) = EnumF v ps ns
shallowType (SerialVariant _ v ps _ as) = VariantF v ps [(n, map shallowType fs) | (n, fs) <- as]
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
-- at them. The back-references a renamed record or `data` node binds are
-- renamed with it, so their native type is the newtype's (NOM-6).
setSerialHead :: FVar -> [ArgF] -> SerialAST -> SerialAST
setSerialHead v ps s = case s of
  SerialPack _ x -> SerialPack v x
  SerialList k b _ d x -> SerialList k b v d x
  SerialTuple b _ xs -> SerialTuple b v xs
  SerialObject b o _ _ rs -> renameRefs b (SerialObject b o v ps rs)
  SerialEnum _ _ ns -> SerialEnum v ps ns
  SerialVariant b _ _ c as -> renameRefs b (SerialVariant b v ps c as)
  SerialRef {} -> s
  SerialPrim _ p -> SerialPrim v p
  SerialIFile _ x -> SerialIFile v x
  SerialOStream _ x -> SerialOStream v x
  SerialIStream _ x -> SerialIStream v x
  SerialNull _ -> SerialNull v
  SerialOptional _ x -> SerialOptional v x
  SerialUnknown _ -> SerialUnknown v
  -- A closure carries no name of its own; its wire form is signature
  -- independent, so there is no head to rename.
  SerialClosure _ _ -> s
  where
    renameRefs Nothing node = node
    renameRefs (Just r) node = rewriteSerial (rename r) node
    rename r x = case x of
      SerialRef r' _ _ | r' == r -> SerialRef r v ps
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
isArrowColumn (SerialPrim _ _) = True
isArrowColumn _ = False

-- | Nested tables are not supported yet: a table inside a list, tuple,
-- record, optional or constructor has no wire form, and the pools and the
-- runtime's walkers would each fail on it later and in their own way (the
-- walkers would treat it as holding no pointer). Until support lands, such a
-- type is refused here with one clear message. Nested tables are meant to
-- be legal; this check goes when they are implemented.
-- | A Table, or a type with no wire form, is allowed only as the whole value:
-- an unknown type at the root is passed through untouched.
checkNested :: Int -> WireTarget -> SerialAST -> MorlocMonad ()
checkNested m target ast = case concatMap nested (serialKids (unpack ast)) of
  [] -> return ()
  (Left () : _) -> MM.throwSourcedError m $
    "Tables nested inside other values are not supported yet (support is coming soon):"
      <+> "the value here holds a Table inside a list, tuple, record, optional or constructor."
      <+> "For now a Table can cross between languages only as a whole argument or result."
  (Right v : _) -> case target of
    ForPool lang -> noWireForm m lang v
    ForNexus -> MM.throwCompilerBugAt m ("a nexus wire form passes a value of type" <+> squotes (pretty v) <+> "through")
  where
    unpack (SerialPack _ (_, s)) = unpack s
    unpack s = s
    nested (SerialObject _ NamTable _ _ _) = [Left ()]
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
checkLevelPacking m lang ast =
  case [v | s <- serialSubtrees ast, Just r <- [serialBinder s], refersTo r s, any isPack (inCycle s), Just v <- [binderName s]] of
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

-- | The general name of a node that can bind a recursive type.
binderName :: SerialAST -> Maybe TVar
binderName s = case s of
  SerialList _ _ (FV v _) _ _ -> Just v
  SerialTuple _ (FV v _) _ -> Just v
  SerialObject _ _ (FV v _) _ _ -> Just v
  SerialVariant _ (FV v _) _ _ _ -> Just v
  _ -> Nothing

-- | Make a node the binder of the back-references to @r@ beneath it, the
-- node built for the type the references were cut at. A node that already
-- binds keeps its own id, and the references to @r@ take it.
bindRec :: Int -> MDoc -> RecId -> SerialAST -> MorlocMonad SerialAST
bindRec i t r ast
  | r `notElem` refIds ast = return ast
  | Just r' <- serialBinder ast = return (retarget r' ast)
  | Just ast' <- withBinder (Just r) ast = return ast'
  | otherwise = case ast of
      SerialPack (FV v _) _
        | null [() | SerialRef q _ _ <- serialSubtrees ast, q == r] -> MM.throwSourcedError i $
            "The recursive type" <+> squotes t <+> "refers to itself only through a function type inside"
              <+> squotes (pretty v) <> ", which is converted by a Packable instance here; such a type"
              <+> "has no wire form yet, so it cannot be passed between processes, saved, loaded or shown."
      SerialPack (FV v _) _ -> MM.throwSourcedError i $
        "The recursive type" <+> squotes t <+> "recurs through" <+> squotes (pretty v) <> ", which is converted by a"
          <+> "Packable instance here; a recursive value cannot yet be packed level by level,"
          <+> "so it cannot be passed between processes, saved, loaded or shown."
      _ -> MM.throwCompilerBugAt i ("the recursive type" <+> t <+> "has no node to bind it:" <+> pretty ast)
  where
    retarget r' = rewriteSerial $ \x -> case x of
      SerialRef q v ps | q == r -> SerialRef r' v ps
      _ -> x

-- | The ids of every back-reference in a tree, closure signatures included.
refIds :: SerialAST -> [RecId]
refIds s = case s of
  SerialRef r _ _ -> [r]
  _ -> concatMap refIds (serialChildren s)

-- | The names of the back-references that no enclosing node binds.
unboundRefs :: SerialAST -> [TVar]
unboundRefs = go []
  where
    go bound s = case s of
      SerialRef r (FV v _) _ | r `notElem` bound -> [v]
      _ -> concatMap (go (maybe bound (: bound) (serialBinder s))) (serialChildren s)

-- | Number each binder by its height: one more than the highest binder
-- nested inside it. Heights fall along every path, so each is unique on
-- it, and a binder's id depends only on its own subtree.
canonicalRecIds :: SerialAST -> SerialAST
canonicalRecIds = go Map.empty
  where
    go :: Map.Map RecId RecId -> SerialAST -> SerialAST
    go env s = case s of
      SerialRef r v ps -> SerialRef (Map.findWithDefault r r env) v ps
      _ -> case serialBinder s of
        Just r ->
          let r' = RecId (1 + maximum (-1 : map height (serialChildren s)))
              s' = fromMaybe s (withBinder (Just r') s)
          in runIdentity (traverseSerial (Identity . go (Map.insert r r' env)) s')
        Nothing -> runIdentity (traverseSerial (Identity . go env) s)
    height x =
      let below = maximum (-1 : map height (serialChildren x))
      in if isJust (serialBinder x) then below + 1 else below

noWireForm :: Int -> Lang -> TVar -> MorlocMonad a
noWireForm m lang v = MM.throwSourcedError m $
  "The type" <+> squotes (pretty v) <+> "has no" <+> pretty lang
    <+> "form, so a value that holds it cannot be passed between languages."
    <+> "Map it to a" <+> pretty lang <+> "type."

-- | The schema of a value this pool must read or write itself, which a
-- passed-through value of unknown type cannot be.
schemaOfHeld :: Int -> Lang -> SerialAST -> MorlocMonad WireSchema
schemaOfHeld m lang ast = case unpack ast of
  SerialUnknown (FV v _) -> noWireForm m lang v
  _ -> checkLevelPacking m lang ast >> either throwError return (wireSchema m ast)
  where
    unpack (SerialPack _ (_, s)) = unpack s
    unpack s = s

-- | Who reads a wire form: a pool, which holds values in its language's
-- native types, or the nexus, which holds only the wire form.
data WireTarget = ForPool Lang | ForNexus

-- | The serial form of a value a pool holds.
makeSerialAST :: Int -> Lang -> TypeF -> MorlocMonad SerialAST
makeSerialAST m lang = toWire (ForPool lang) m

-- | The one builder of wire forms (FMT-12). Both targets walk a type alike;
-- they differ only where a pool holds a native value the nexus does not:
--
-- * a pool converts a type through its Packable instance and names each
--   node by its native form; the nexus lowers the type to its
--   representation (NEWT-9 makes the two wire forms one);
-- * a pool passes on a value of a type its language has no form for
--   (@*@); the nexus has no such type;
-- * a pool walks a closure's signature, whose native types it calls the
--   closure with; the nexus never calls one.
--
-- A handle's stored form is the nexus target's in both.
toWire :: WireTarget -> Int -> TypeF -> MorlocMonad SerialAST
toWire target m t0 = do
  built <- buildWire target m [] t0
  case unboundRefs built of
    [] -> return ()
    (n : _) -> MM.throwCompilerBug ("a wire schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it:" <+> pretty t0)
  let ast = canonicalRecIds built
  checkWireSchemasOnce (targetName, Right t0) m ast
  checkNested m target ast
  case target of
    ForPool lang
      | langName lang `notElem` ["cpp", "rust"] && any generatedObject (serialSubtrees ast) ->
          MM.throwCompilerBug ("a" <+> pretty lang <+> "record has the form of a record a compiled pool marshals itself")
    _ -> return ()
  return ast
  where
    targetName = case target of
      ForPool lang -> langName lang
      ForNexus -> ""

-- | The wire tree of a type below the given ancestors, its back-references
-- not yet numbered.
buildWire :: WireTarget -> Int -> Anc -> TypeF -> MorlocMonad SerialAST
buildWire target m anc0 t0 = do
  instances <- findPackerInstances

  gscope <- MM.getGeneralScope

  -- The instances a pool can serialize with, grouped by the constructor
  -- they pack. The nexus packs nothing.
  let typepackers = case target of
        ForNexus -> Map.empty
        ForPool lang ->
          Map.fromListWith
            (<>)
            [ (extractKey (piHead pin), [pin])
            | pin <- instances
            , Map.member lang (piSources pin)
            ]

  makeSerialAST' gscope typepackers anc0 t0
  where
    -- A compiled pool marshals a `data` value in its own node, which
    -- converts the arms' fields (GEN-14).
    convertsOwn = case target of
      ForPool lang -> langName lang `elem` ["cpp", "rust"]
      ForNexus -> False
    -- The target's form of a general type.
    concreteOf :: TypeU -> MorlocMonad TypeF
    concreteOf u = case target of
      ForPool lang -> inferConcreteType lang (Idx m (typeOf u))
      ForNexus -> inferGeneralType m (typeOf u)
    concreteVarOf :: TVar -> MorlocMonad FVar
    concreteVarOf v = case target of
      ForPool lang -> inferConcreteVar lang (Idx m v)
      ForNexus -> return (FV v (CV ""))
    -- A list's form is its own when it is not the one 'List' is declared
    -- with at every argument.
    listFormOf :: FVar -> MorlocMonad ListForm
    listFormOf (FV _ cv) = case target of
      ForNexus -> return GeneralForm
      ForPool lang -> do
        cscope <- MM.getConcreteScope lang
        let general =
              [ CV (unTVar (extractKey t))
              | (ps, t, _, True, _) <- Map.findWithDefault [] BT.list cscope
              , all isLeft ps
              ]
        return (if null general || cv `elem` general then GeneralForm else OwnForm)
    -- The types that declare a form of their own in the target.
    ownForms :: MorlocMonad Scope
    ownForms = case target of
      ForPool lang -> fst <$> getScope lang
      ForNexus -> return Map.empty
    -- A packer exists only where some instance does, so only in a pool.
    poolLang :: MorlocMonad Lang
    poolLang = case target of
      ForPool lang -> return lang
      ForNexus -> MM.throwCompilerBugAt m "a Packable instance reached the nexus wire target"
    onPath gscope t = cutAt (== cutKey gscope t)
    -- An applied alias whose built expansion is itself an applied
    -- transparent alias (@Id (Id Int)@ to @Id Int@) is the same type
    -- spelled again, not a type nested in it, so nothing is cut at it. It
    -- stays on the path, so the depth bound counts it.
    aliasStep gscope u = case u of
      AppF (VarF _) _ -> isJust (TE.expandHeadOnly gscope (fst (unweaveTypeF u)))
      _ -> False
    -- The ancestors are the types on the path above this one, and they are
    -- what a self-reference is recognised against. The whole type is the
    -- key, not its name: two instantiations of one parameterized type are
    -- two types, and cutting the inner one writes a schema that says the
    -- value contains itself.
    makeSerialAST' ::
      Scope ->
      Map.Map TVar [PackerInstance] ->
      Anc ->
      TypeF ->
      MorlocMonad SerialAST
    -- If the type is unknown in this language, then it must be a passthrough
    -- type. So it will only be represented in the serialization form. As a
    -- string, for now.
    makeSerialAST' _ _ _ (UnkF (FV gv _)) = case target of
      ForNexus -> undeterminedError m [gv]
      ForPool lang -> do
        registry <- MM.gets stateLangRegistry |>> lrEntries
        serialType <- case Map.lookup (langName lang) registry of
          Nothing -> MM.throwSourcedError m "Unsupported language"
          (Just langRegistry) -> return $ CV (lreSerialType langRegistry)
        return $ SerialUnknown (FV gv serialType)
    -- The constructor table is the wire form: take the declaration's.
    makeSerialAST' gscope _ _ (EnumF v@(FV gv _) ps ns) = do
      let arms = case TE.enumArms gscope (TE.whnf gscope (VarU gv)) of
            Just declared -> declared
            Nothing -> ns
      return (SerialEnum v ps arms)
    -- Cycle detection at the VariantF entry, as for NamF. A constructor
    -- field naming the type being lowered is the self-referential back-edge,
    -- and it is representable precisely because the payload sits behind a
    -- pointer: the slot's width does not depend on the arms, so the width
    -- equation has a finite fixed point.
    makeSerialAST' gscope typepackers anc t@(VariantF v ps as)
      | Just r <- onPath gscope t anc = return (SerialRef r v ps)
      | otherwise = descendInto m t (cutKey gscope t) anc $ \anc' -> do
          as' <- mapM (\(n, fs) -> (,) n <$> mapM (makeSerialAST' gscope typepackers anc') fs) as
          return $ SerialVariant Nothing v ps convertsOwn as'
    -- A reference of a record or `data` type to an enclosing occurrence of
    -- itself, tied in inference. A self-containing `data` instance's
    -- reference carries no arguments (its own would be infinite) and names
    -- the one instantiation of its name on the path. One met off its type's
    -- path (a field type taken out on its own) is the type unfolded: its
    -- type inferred again.
    makeSerialAST' gscope typepackers anc r@(RecF v@(FV gv _) ps)
      | [b] <- selfContaining = return (SerialRef b v ps)
      | Just b <- onPath gscope r anc = return (SerialRef b v ps)
      | null ps && not (null (dataTypeParams gscope gv)) =
          MM.throwSourcedError m $ "Reference to a `data` instantiation that is not being built:" <+> pretty r
      | otherwise = do
          unfolded <- concreteOf (fst (unweaveTypeF r))
          makeSerialAST' gscope typepackers anc unfolded
      where
        selfContaining = [ancId a | null ps, a@Ancestor {ancType = VariantF (FV g _) _ _} <- anc, g == gv]
    -- Cycle detection: a bare reference to a type currently being lowered is
    -- a guarded self-recursive back-edge of a recursive alias or `data`
    -- type (a record's or a `data` type's arrives tied, as 'RecF'). It carries a name rather
    -- than a type, so it is matched by name against whatever
    -- instantiation is on the path above it.
    makeSerialAST' gscope typepackers anc ft@(VarF v@(FV gv cv))
      | Just r <- listToMaybe [ancId a | a <- anc, ancKey a /= CutNever, typeFHead (ancType a) == Just gv] = return (SerialRef r v [])
      | otherwise = dispatchVarF
      where
        -- Push this type onto the ancestors for the body's recursion, and
        -- bind the references to it on the node built. Required for
        -- self-recursive type aliases used without args (e.g. @type Pat =
        -- [Pat]@): without it the inner @Pat@ reference inside the list
        -- element type is recursed into again, and loops.
        withAncestorVar :: (Anc -> MorlocMonad SerialAST) -> MorlocMonad SerialAST
        withAncestorVar = descendInto m ft (cutKey gscope ft) anc

        dispatchVarF
          | BT.isTableU finalType = return $ SerialObject Nothing NamTable v [] []
          | finalType == BT.unitU = return $ SerialNull v
          | VarU tv <- finalType, Just p <- BT.primOfTVar tv = return $ SerialPrim v p
          -- A `data` type is nominal and closed; its constructor names
          -- come straight from the declaration.
          --
          -- By name: an alias of a `data` type is lowered by the alias
          -- branch below, which keeps the `data` type's name on the binder
          -- its fields refer back to.
          | Just (_, ctors) <- dataDeclOfName gscope gv
          , all (null . snd) ctors =
              makeSerialAST' gscope typepackers anc
                (EnumF v [] (maybe (EnumTags (map fst ctors)) EnumSymbols (dataSymbolsOfName gscope gv)))
          -- A payload-bearing `data` reached by name. Its arms are absent
          -- from the type because the walk that produced it is pure and
          -- cannot resolve a field's per-language form, so they are built
          -- from the declaration here, where the language is known.
          | Just ctors <- dataCtorsOfName gscope gv = withAncestorVar $ \anc' -> do
              as <- mapM
                (\(n, fs) -> (,) n <$> mapM
                   (\fu -> concreteOf fu >>= makeSerialAST' gscope typepackers anc')
                   fs)
                ctors
              -- Reached by its bare name, so it was applied to nothing.
              return $ SerialVariant Nothing v [] convertsOwn as
          | otherwise = do
              cscope <- ownForms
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
                  FV _ listCv <- concreteVarOf BT.list
                  elemTf <- concreteOf elemU
                  withAncestorVar $ \anc' ->
                    SerialList GeneralForm Nothing (FV gv listCv) Nothing <$> makeSerialAST' gscope typepackers anc' elemTf
                -- @type X = (A, B, ...)@: bare alias whose body is
                -- tuple-shaped. Hint comes from the n-tuple constructor
                -- (Tuple2/Tuple3/...), GV stays as the alias name.
                AliasIsTuple bodyArgs -> do
                  FV _ tupleCv <- concreteVarOf (BT.tuple (length bodyArgs))
                  elemTfs <- mapM concreteOf bodyArgs
                  withAncestorVar $ \anc' ->
                    SerialTuple Nothing (FV gv tupleCv) <$> mapM (makeSerialAST' gscope typepackers anc') elemTfs
                -- @type X = SomePackedT a@: forward through the body's
                -- expansion under the ancestors so any recursive
                -- references back to @X@ are cut.
                AliasIsOther expanded -> do
                  expandedTf <- concreteOf expanded
                  ast <- withAncestorVar (\anc' -> makeSerialAST' gscope typepackers anc' expandedTf)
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
                  Nothing -> noWireForm' m gv

        -- The wire shape of a bare name's parent (its alias or newtype
        -- body), as the AppF branch's @aliasShape@ does for an applied
        -- type. A type with a Packable instance is serialized by it,
        -- whatever its body.
        aliasShape
          | Map.member gv typepackers = AliasIsNone
          | otherwise = case TE.expandWireParent gscope (VarU gv) of
              Just expanded@(AppU (VarU h) bodyArgs)
                | h == gv -> AliasIsNone
                | h == BT.list, [elemU] <- bodyArgs -> AliasIsList elemU
                | let bodyRT = bodyArgs
                , h == BT.tuple (length bodyRT) -> AliasIsTuple bodyRT
                | otherwise -> AliasIsOther expanded
              Just (VarU h)
                | h == gv -> AliasIsNone
              -- A name for a record, a function, an optional or a newtype
              -- over a leaf (@newtype Name = Str@): its parent on the wire.
              Just expanded -> AliasIsOther expanded
              Nothing -> AliasIsNone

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
          lang <- poolLang
          (forwardSource, reverseSource) <- packerSources lang m pin
          packedType <- concreteOf (piHead pin)
          unpackedType <- concreteOf (piWire pin)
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
    --
    -- The nexus never calls a closure, so it does not walk the signature,
    -- which may hold a type with no language-independent wire form.
    makeSerialAST' gscope typepackers anc (FunF ins out) = case target of
      ForNexus -> return closureLeaf
      ForPool _ ->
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
      | Just r <- onPath gscope ft anc = return (SerialRef r fv ts0)
      | otherwise = dispatchAppF
      where
        -- Push the outer type onto the ancestors for the body's recursion,
        -- and bind the references to it on the node built. Required for
        -- self-recursive type aliases (`type Pair a = (a, ?(Pair a))`):
        -- without it the inner `Pair a` reference is re-expanded, and loops.
        withAncestor :: (Anc -> MorlocMonad SerialAST) -> MorlocMonad SerialAST
        withAncestor = descendInto m ft (cutKey gscope ft) anc

        -- A handle's storage schema is the nexus target's, so a pool that
        -- only passes a handle on needs no native form of its elements.
        generalStorage = case ts0 of
          [TyA a] -> handleStorage m (map generalAncestor anc) generalTypeName (generalF a)
          _ -> MM.throwSourcedError m $ "malformed stream handle type:" <+> pretty ft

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
                return $ SerialObject Nothing NamTable fv [] colASTs
              _ ->
                return $ SerialObject Nothing NamTable fv [] []
          -- An applied `data` type that arrived unresolved. A record's field
          -- types come out of the pure weave, which cannot expand a `data`
          -- type's arms (that needs the per-language scope), so a field of
          -- type @Box Int@ reaches here as a plain application. Resolve it
          -- properly and lower the result; it comes back as the variant or
          -- enum form, which the branches above know how to cut and walk.
          | Just _ <- dataCtorsOfName gscope generalTypeName = do
              let (gt, _) = unweaveTypeF ft
              resolved <- concreteOf gt
              case resolved of
                AppF {} -> MM.throwSourcedError m $
                  "Cannot resolve the arms of" <+> squotes (pretty gt)
                resolvedT -> makeSerialAST' gscope typepackers anc resolvedT
          -- A type applied only to kind arguments (@R 3@) is expanded at
          -- them, as any applied type is; one applied to nothing is its name.
          | null ts0 = makeSerialAST' gscope typepackers anc (VarF fv)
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
                elemTf <- concreteOf elemU
                withAncestor $ \anc' ->
                  applyDimsToList dim . SerialList GeneralForm Nothing fv Nothing <$> makeSerialAST' gscope typepackers anc' elemTf

              -- Outer alias body is tuple-shaped (`type Pair a b = (a, b)`).
              -- Same pattern as list: outer fv on the SerialTuple, recurse on
              -- each body arg.
              AliasIsTuple bodyArgs -> do
                elemTfs <- mapM concreteOf bodyArgs
                withAncestor $ \anc' ->
                  SerialTuple Nothing fv <$> mapM (makeSerialAST' gscope typepackers anc') elemTfs

              -- Outer alias body is something else (`type Foo a = SomePackedT a`).
              -- The user wants serialization to route through SomePackedT's
              -- Packable instance, so we deliberately drop the outer fv: recurse
              -- on the expanded form and let it find the Packable below.
              AliasIsOther expanded -> do
                expandedTf <- concreteOf expanded
                let k = if aliasStep gscope expandedTf then CutNever else cutKey gscope ft
                ast <- descendInto m ft k anc (\anc' -> makeSerialAST' gscope typepackers anc' expandedTf)
                -- A type with a per-language form of its own keeps that form on
                -- the head; one without it is its parent natively, and the
                -- parent's own name is the right one to report.
                cscope <- ownForms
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
                      then do
                        form <- listFormOf fv
                        applyDimsToList dim . SerialList form Nothing fv Nothing <$> makeSerialAST' gscope typepackers anc (head runtimeTs)
                      else packableFallback
                | finalVar == Just (BT.tuple (length runtimeTs)) -> do
                    serves <- shapeServes (BT.tuple (length runtimeTs))
                    if serves
                      then SerialTuple Nothing fv <$> mapM (makeSerialAST' gscope typepackers anc) runtimeTs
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
              FV _ shapeCv <- concreteVarOf shapeHead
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
                | expanded == generalType -> AliasIsNone
                | h == generalTypeName -> AliasIsOther expanded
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
              -- A name for a function or an optional type.
              Just expanded -> AliasIsOther expanded
              Nothing -> AliasIsNone

        -- Look up a Packable instance for the outer type and emit a
        -- SerialPack, or raise a helpful error if no instance is registered.
        packableFallback = case Map.lookup generalTypeName typepackers of
          (Just ps) -> do
            selected <- selectPackerInstance m (const True) generalType ps
            lang <- poolLang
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
        applyDimsToList d@(Just _) (SerialList k b v _ inner) = SerialList k b v d inner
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
        -- Newtype bodies are walked through as well as transparent
        -- aliases: @newtype Vector (n :: Nat) a = List a@ is list-shaped
        -- on the wire, and a newtype over a leaf is its parent
        -- ('AliasIsOther').
        evaluatedType = TE.expandWireParent gscope generalType

        finalVar = basevar $ maybe generalType id evaluatedType

    -- Cycle detection at the NamF entry. If we are already lowering this
    -- record on the path above us, emit a back-ref; otherwise add it to the
    -- ancestor set and recurse on the fields. A record's reference to
    -- itself arrives tied ('RecF'); what arrives here as a whole record is
    -- a distinct type even when it shares a name, as the inner @P Int@ of
    -- a @P (P Int)@ does.
    makeSerialAST' gscope typepackers anc t@(NamF o n ps rs)
      | Just r <- onPath gscope t anc = return (SerialRef r n ps)
      | otherwise = descendInto m t (cutKey gscope t) anc $ \anc' ->
          SerialObject Nothing o n ps <$> mapM (traverse (makeSerialAST' gscope typepackers anc')) rs
    -- An optional is read as its inner type or null, never as a native
    -- type of its own, so it carries no hint (FMT-12).
    makeSerialAST' gscope typepackers anc (OptionalF t) =
      SerialOptional (FV (TV "Optional") (CV "")) <$> makeSerialAST' gscope typepackers anc t
    makeSerialAST' _ _ _ t = MM.throwSourcedError m $ "makeSerialAST' error on type:" <+> pretty t


-- | The types on the path above the one being lowered, innermost first,
-- each with its cut key and the id its node binds.
data Ancestor = Ancestor
  { ancType :: TypeF
  , ancKey :: CutKey
  , ancId :: RecId
  }

type Anc = [Ancestor]

-- | What a type on the path is recognised by. The whole type is the key,
-- not its name: two instantiations of one parameterized type are two
-- types. A declared type is keyed by its name and its general arguments,
-- however it is reached (NOM-6), and an applied type by its head and
-- arguments; the arguments are taken with their transparent aliases
-- expanded, so @P (Id Int)@ is the @P Int@ it means (ALIAS-1). An applied
-- type is never its own expansion's ancestor. Any other type is matched as
-- written. A step from an alias to its respelling is cut at by nothing.
data CutKey
  = CutDeclared TypeU
  | CutApplied TypeU
  | CutOther TypeF
  | CutNever
  deriving (Eq)

cutKey :: Scope -> TypeF -> CutKey
cutKey gscope t = case t of
  NamF _ (FV v _) ps _ | v /= anonRecordVar -> CutDeclared (applied v ps)
  RecF (FV v _) ps -> CutDeclared (applied v ps)
  VariantF (FV v _) ps _ -> CutDeclared (applied v ps)
  EnumF (FV v _) ps _ -> CutDeclared (applied v ps)
  AppF (VarF (FV v _)) ps -> CutApplied (applied v ps)
  _ -> CutOther t
  where
    applied v [] = VarU v
    applied v ps = AppU (VarU v) [nominal (expandTransparentAliases gscope (fst (unweaveArg p))) | p <- ps]
    nominal u = case mapTypeUChildren nominal u of
      NamU _ v [] _ | v /= anonRecordVar -> VarU v
      NamU _ v ps _ | v /= anonRecordVar -> AppU (VarU v) ps
      u' -> u'

-- | The binder of the nearest ancestor with the key.
cutAt :: (CutKey -> Bool) -> Anc -> Maybe RecId
cutAt p anc = listToMaybe [ancId a | a <- anc, p (ancKey a)]

-- | An ancestor as the nexus target sees it: no per-language names.
generalAncestor :: Ancestor -> Ancestor
generalAncestor a =
  a { ancType = generalF (ancType a)
    , ancKey = case ancKey a of
        CutOther t -> CutOther (generalF t)
        k -> k
    }

-- | Lower a type with it pushed onto the ancestors, and bind the
-- back-references cut at it on the node built. The id is the ancestor's
-- depth, unique on every path.
--
-- The depth is bounded. A type whose expansion does not converge --
-- non-regular recursion, whose every ply is a new type -- has no finite
-- wire schema, and the bound is what turns that into an error a reader
-- can act on rather than a compiler that never returns. It sits far above
-- any real nesting.
descendInto :: Int -> TypeF -> CutKey -> Anc -> (Anc -> MorlocMonad SerialAST) -> MorlocMonad SerialAST
descendInto i t k anc body
  | length anc >= 100 =
      MM.throwSourcedError i $
        "Cannot build a wire form for" <+> pretty t <> ":"
          <+> "its expansion does not terminate."
  | otherwise = do
      let r = RecId (length anc)
      body (Ancestor t k r : anc) >>= bindRec i (pretty t) r

-- | The general form of what a handle of head @v@ over @a@ stores, the
-- nexus target's whichever target holds the handle. It is printed as a
-- schema of its own, so it may not refer back to a type enclosing the
-- handle: such a type would need its own schema inside itself. A file or
-- stream holds data (STRM-10).
handleStorage :: Int -> Anc -> TVar -> TypeF -> MorlocMonad SerialAST
handleStorage i anc v a = do
  stored <- maybe (MM.throwCompilerBugAt i ("not a handle type:" <+> pretty v)) return (BT.handleStorageTypeF v a)
  s <- buildWire ForNexus i anc stored
  when (or [True | SerialClosure {} <- serialSubtrees s]) $
    MM.throwSourcedError i $
      "A file or stream holds data, never a function or suspension, but the element type of"
        <+> pretty (AppF (VarF (FV v (CV ""))) [TyA a]) <+> "holds one"
  case unboundRefs s of
    [] -> return (canonicalRecIds s)
    (n : _) -> MM.throwSourcedError i $
      "The element type of" <+> pretty (AppF (VarF (FV v (CV ""))) [TyA a])
        <+> "refers back to the enclosing type" <+> squotes (pretty n)
        <> "; a stream handle cannot hold the type that holds it"

-- | A type with no language's names: the form the nexus target reads.
generalF :: TypeF -> TypeF
generalF t = case t of
  UnkF v -> UnkF (gen v)
  VarF v -> VarF (gen v)
  FunF as r -> FunF (map generalF as) (generalF r)
  AppF h as -> AppF (generalF h) (map arg as)
  NamF o v ps rs -> NamF o (gen v) (map arg ps) [(k, generalF x) | (k, x) <- rs]
  OptionalF x -> OptionalF (generalF x)
  RecF v ps -> RecF (gen v) (map arg ps)
  EnumF v ps ns -> EnumF (gen v) (map arg ps) ns
  VariantF v ps as -> VariantF (gen v) (map arg ps) [(n, map generalF fs) | (n, fs) <- as]
  where
    gen (FV gv _) = FV gv (CV "")
    arg (TyA x) = TyA (generalF x)
    arg (KiA (RowK cols)) = KiA (RowK [(k, generalF x) | (k, x) <- cols])
    arg k = k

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

-- A reference to a record, and a `data` type, unweave to the name at its
-- arguments.
unweaveTypeF (RecF (FV gv cv) []) = (VarU gv, VarU (cv2tv cv))
unweaveTypeF (RecF (FV gv cv) ps) =
  let (gs, cs) = unzip (map unweaveArg ps)
   in (AppU (VarU gv) gs, AppU (VarU (cv2tv cv)) cs)
unweaveTypeF (EnumF v ps _) = unweaveTypeF (RecF v ps)
unweaveTypeF (VariantF v ps _) = unweaveTypeF (RecF v ps)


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
isSerializable (SerialList _ _ _ _ x) = isSerializable x
isSerializable (SerialTuple _ _ xs) = all isSerializable xs
isSerializable (SerialObject _ _ _ _ rs) = all (isSerializable . snd) rs
isSerializable (SerialPrim _ _) = True
isSerializable (SerialIFile _ _) = True
isSerializable (SerialOStream _ _) = True
isSerializable (SerialIStream _ _) = True
isSerializable (SerialClosure _ _) = True
isSerializable (SerialNull _) = True
isSerializable (SerialOptional _ x) = isSerializable x
-- A back-reference adds nothing: the fields of the object it names are
-- checked where that object is.
isSerializable (SerialRef {}) = True
isSerializable (SerialEnum _ _ _) = True
isSerializable (SerialVariant _ _ _ c as) = c || all (all isSerializable . snd) as
-- A value of a type this language does not know stays in its serial form.
isSerializable (SerialUnknown _) = True

-- | The nexus's wire form of a value of a general type. The nexus
-- evaluator runs a suspension where it is written, so an expression of type
-- <E> T produces a T. Only the root is a suspension the evaluator runs; one
-- nested inside a value is a closure the evaluator cannot hold, and is
-- refused here, as is a function value.
generalTypeToSerialAST :: Int -> Type -> MorlocMonad SerialAST
generalTypeToSerialAST i t0 = do
  let t = case t0 of
        EffectT _ inner -> inner
        _ -> t0
  ast <- generalAstOf i t
  scope <- MM.getGeneralScope
  when (containsFunTIn scope t || containsEffectTIn scope t) $
    MM.throwSourcedError i $
      "A command evaluated without a language pool cannot hold a function or suspension (here in a value of type"
        <+> pretty t0 <> "); only a command that calls into a language pool can"
  return ast

-- | The nexus target's wire tree of a general type, a function or
-- suspension crossing as a closure.
generalAstOf :: Int -> Type -> MorlocMonad SerialAST
generalAstOf i t = inferGeneralType i t >>= toWire ForNexus i

-- | A name with no general body. One declared by language forms has no
-- language-independent wire form: no Packable instance can exist for it,
-- since an instance needs a general representation. Any other is a type
-- variable.
noWireForm' :: Int -> TVar -> MorlocMonad a
noWireForm' i v = do
  forms <- MM.gets stateConcreteTypedefs
  MM.throwSourcedError i $
    if any (Map.member v) (Map.elems forms)
      then
        "The type" <+> squotes (pretty v)
          <+> "has no language-independent wire form: it is declared only by language forms"
      else "The type variable" <+> squotes (pretty v) <+> "has no wire form here: nothing fixes it to a type"

-- | The nexus's closure node. Its signature is not walked ('toWire'), so
-- it is a placeholder.
closureLeaf :: SerialAST
closureLeaf = SerialClosure [] (SerialNull (FV BT.unit (CV "")))
