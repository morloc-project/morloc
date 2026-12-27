{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Morloc.CodeGenerator.NumericLiteral
Description : Single source of truth for numeric-literal codegen
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : GPL-3
Maintainer  : zbwrnz@gmail.com
Stability   : experimental

Every wire-form emission for @IntS@ or @RealS@ at any numeric slot
flows through 'resolveNumericLiteral'. The AST node kind (@IntS@ vs
@RealS@) records source syntax; the target 'SerialAST' decides the
wire form. @IntS@ accepts any numeric slot (promotion to Real is total
for Integer values within Float32/Float64 range); @RealS@ only accepts
real slots -- Scientific-to-integer is lossy and rejected at
typecheck.

Bounds checking (integer overflow against target width, real overflow
against IEEE-754 max) lives here so the nexus, the pools and the
validation of @default values share the same table.
-}
module Morloc.CodeGenerator.NumericLiteral
  ( NumLitSrc (..)
  , IntKind (..)
  , RealKind (..)
  , ResolvedNumLit (..)
  , resolveNumericLiteral
  , checkPoolLiteral
  , realTooLarge
  ) where

import qualified Data.Scientific as DS
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc
import qualified Morloc.LangRegistry as LR
import qualified Morloc.Language as ML
import qualified Morloc.Monad as MM

-- | Source-level numeric literal: what the user wrote at the syntax
-- level. Preserved through typecheck so error messages can distinguish
-- "integer literal N" from "float literal x" post-promotion.
data NumLitSrc
  = IntSrc  Integer
  | RealSrc RealLit

-- | Integer targets. IVar is `Int`, the only unbounded one; UVar is
-- `UInt`, which is 64-bit.
data IntKind
  = I8 | I16 | I32 | I64 | IVar
  | U8 | U16 | U32 | U64 | UVar
  deriving (Show, Eq)

-- | Real targets. Real and Float64 share IEEE-754 binary64 storage;
-- Float32 is distinct only in its narrower overflow bound.
data RealKind = F32 | F64 deriving (Show, Eq)

-- | The resolved literal after (source, target) dispatch. Callers
-- pattern-match to render into their target form: 'Nexus.hs' maps to
-- the 'LitType' wire markers (I8X, F32X, ...); pool codegen could map
-- to 'IIntLit'/'IRealLit'.
data ResolvedNumLit
  = ResolvedInt  IntKind Integer
  | ResolvedReal RealKind RealLit

-- | Resolve a numeric literal against its target slot. The source
-- index is used for error localization -- pass the literal's own
-- source-map index (litIx), not the wrapping AnnoS index.
resolveNumericLiteral
  :: Int          -- ^ source-map index for error caret
  -> NumLitSrc    -- ^ what the user wrote
  -> SerialAST   -- ^ what the wire slot needs
  -> MorlocMonad ResolvedNumLit
resolveNumericLiteral i src s = case (src, s) of
  (IntSrc n, SerialPrim _ PInt) -> pure (ResolvedInt IVar n)
  (IntSrc n, SerialPrim _ p)
    | Just k <- intKind p, Just (lo, hi) <- primIntRange p ->
        checkIntRange i (primName p) n lo hi >> pure (ResolvedInt k n)

  -- Integer promoted to real: bounds-check against the IEEE-754 max of
  -- the target width. fromInteger is total on Scientific (arbitrary
  -- precision); toRealFloat collapses out-of-range to infinity, which
  -- isInfinite detects.
  (IntSrc n, SerialPrim _ PF32) -> promoteInt i F32 f32Bound n
  (IntSrc n, SerialPrim _ PF64) -> promoteInt i F64 f64Bound n
  (IntSrc n, SerialPrim _ PReal) -> promoteInt i F64 f64Bound n

  (RealSrc r, SerialPrim _ PF32) -> checkRealRange i "F32" f32Bound r checkF32Overflow >> pure (ResolvedReal F32 r)
  (RealSrc r, SerialPrim _ PF64) -> checkRealRange i "F64" f64Bound r checkF64Overflow >> pure (ResolvedReal F64 r)
  (RealSrc r, SerialPrim _ PReal) -> checkRealRange i "F64" f64Bound r checkF64Overflow >> pure (ResolvedReal F64 r)

  -- Real source at integer target is rejected at typecheck (RealS's
  -- checkE only accepts real base types); non-numeric SerialAST likewise
  -- should never reach codegen for a numeric literal.
  (RealSrc _, SerialPrim _ p) | primIsInteger p ->
      MM.throwCompilerBugAt i $
        "RealS reached codegen against" <+> primName p <+> "target; typecheck should have rejected"
  _ -> MM.throwCompilerBugAt i
         "numeric literal reached codegen at a non-numeric wire slot"

-- | Refuse a literal bound for a pool that changes there (NUM-5): one its
-- morloc type @wire@ does not hold, or one the native form does not.
checkPoolLiteral :: Int -> Lang -> NumLitSrc -> TVar -> CVar -> MorlocMonad ()
checkPoolLiteral i lang src wire (CV form) = case BT.primOfTVar wire of
  Nothing -> return ()
  Just p -> do
    _ <- resolveNumericLiteral i src (SerialPrim (FV wire (CV form)) p)
    case src of
      IntSrc n | primIsInteger p -> do
        reg <- MM.gets stateLangRegistry
        case LR.registryIntegerHolds reg (ML.langName lang) [unTVar wire, form] of
          Nothing -> MM.throwCompilerBugAt i $ "language" <+> squotes (pretty (ML.langName lang)) <+> "is not registered"
          Just holds -> mapM_ (nativeHolds n) holds
      _ -> return ()
  where
    nativeHolds :: Integer -> LR.IntegerHold -> MorlocMonad ()
    nativeHolds n (LR.HoldsRange lo hi)
      | n < lo || n > hi = refuse n ("the range is" <+> pretty lo <+> "to" <+> pretty hi)
    nativeHolds n LR.HoldsDouble
      | isInfinite d || truncate d /= n = refuse n "a double holds no integer of this value"
      where d = fromInteger n :: Double
    nativeHolds _ _ = return ()

    refuse :: Integer -> MDoc -> MorlocMonad ()
    refuse n why = MM.throwSourcedError i $
      "Integer literal" <+> pretty n <+> "does not fit" <+> pretty (unTVar wire) <+> "in" <+> pretty (ML.showLangName lang)
        <> ", where it is" <+> squotes (pretty form) <+> parens why
        <> ". Give it a wider type, or move it to a language whose" <+> pretty (unTVar wire) <+> "holds it."

-- | The type and bound a real literal exceeds, if it does.
realTooLarge :: Prim -> DS.Scientific -> Maybe (MDoc, MDoc)
realTooLarge PF32 v | checkF32Overflow v = Just ("F32", f32Bound)
realTooLarge p v | primIsReal p, checkF64Overflow v = Just (primName p, f64Bound)
realTooLarge _ _ = Nothing

primName :: Prim -> MDoc
primName = pretty . unTVar . BT.primTVar

intKind :: Prim -> Maybe IntKind
intKind p = case p of
  PI8 -> Just I8
  PI16 -> Just I16
  PI32 -> Just I32
  PI64 -> Just I64
  PU8 -> Just U8
  PU16 -> Just U16
  PU32 -> Just U32
  PU64 -> Just U64
  PUInt -> Just UVar
  _ -> Nothing

-- Integer promoted to a real target: report as an "Integer literal"
-- overflow, not a "Float literal" one, so the diagnostic matches the
-- source token even after the fromInteger conversion.
promoteInt :: Int -> RealKind -> MDoc -> Integer -> MorlocMonad ResolvedNumLit
promoteInt i kind bound n =
  let sci = fromInteger n :: DS.Scientific
      (targetName, overflows) = case kind of
        F32 -> ("F32" :: MDoc, checkF32Overflow)
        F64 -> ("F64",         checkF64Overflow)
  in if overflows sci
       then MM.throwSourcedError i $
              "Integer literal" <+> pretty n
              <+> "overflows" <+> targetName
              <+> parens bound
       else pure (ResolvedReal kind (RealFinite sci))

checkIntRange :: Int -> MDoc -> Integer -> Integer -> Integer -> MorlocMonad ()
checkIntRange i name v lo hi
  | v < lo || v > hi = MM.throwSourcedError i $
      "Integer literal" <+> pretty v
      <+> "overflows" <+> name
      <+> "(range" <+> pretty lo <+> "to" <+> pretty hi <> ")"
  | otherwise = pure ()

-- Non-finite RealLit variants are user-written keywords with no
-- magnitude to overflow; only finite payloads are bound-checked.
checkRealRange :: Int -> MDoc -> MDoc -> RealLit -> (DS.Scientific -> Bool) -> MorlocMonad ()
checkRealRange i name bound (RealFinite v) overflows
  | overflows v = MM.throwSourcedError i $
      "Float literal" <+> pretty (show v)
      <+> "overflows" <+> name
      <+> parens bound
  | otherwise = pure ()
checkRealRange _ _ _ _ _ = pure ()

checkF32Overflow :: DS.Scientific -> Bool
checkF32Overflow v = isInfinite (DS.toRealFloat v :: Float)

checkF64Overflow :: DS.Scientific -> Bool
checkF64Overflow v = isInfinite (DS.toRealFloat v :: Double)

f32Bound :: MDoc
f32Bound = "|x| > 3.4e38"

f64Bound :: MDoc
f64Bound = "|x| > 1.8e308"
