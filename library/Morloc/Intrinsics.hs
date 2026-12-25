{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Intrinsics
Description : What each intrinsic returns, performs, reads and writes
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

One declaration per intrinsic. A pass that needs one of these facts asks the
queries here; the type of an intrinsic at a use does not answer them, since a
type variable of its declared type may stand for a @Try@ or a suspension there.
-}
module Morloc.Intrinsics
  ( DataResult (..)
  , DataOperand (..)
  , intrinsicResult
  , intrinsicResultAt
  , intrinsicIsFallible
  , intrinsicIsIO
  , performsEffect
  , performsEffectAt
  , intrinsicReads
  , intrinsicWrites
  ) where

import Data.Text (Text)
import qualified Morloc.BaseTypes as BT
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.Type

data IntrinsicDecl = IntrinsicDecl
  { declResult :: Result
  , declReads :: DataResult
  , declWrites :: [DataOperand]
  }

data Result
  = -- | the type of a fully applied use, which says what running it performs
    -- and whether it can fail
    Returns TypeU
  | -- | typed by its own rule in the typechecker
    ByRule Effect
  | -- | made after typechecking
    AfterTyping Effect
  | -- | rewritten to other expressions before code is generated
    Erased Effect

data Effect
  = NoEffect
  | PerformsIO
  | -- | that of the body it is given
    OfBody

-- | What a result has to do with stored data.
data DataResult
  = NoData
  | -- | a handle on data, whose type may hold no function (INTR-2)
    HandleOnData
  | -- | a value decoded from its wire form
    DecodedData
  deriving (Show, Eq)

-- | An operand, by position, that is put in its wire form.
data DataOperand
  = -- | stored, so its type may hold no function
    Stored Int
  | -- | only read in its wire form
    Encoded Int
  deriving (Show, Eq)

-- | The declared result, with its variables quantified.
intrinsicResult :: Intrinsic -> Maybe TypeU
intrinsicResult intr = case declResult (intrinsicDecl intr) of
  Returns t -> Just t
  _ -> Nothing

-- | The declared result with a type for its quantified variable.
intrinsicResultAt :: Intrinsic -> TypeU -> TypeU
intrinsicResultAt intr a = case intrinsicResult intr of
  Just (ForallU v t) -> substituteTVar v a t
  Just t -> t
  Nothing -> error ("morloc bug: no declared result for " <> show intr)

-- | Whether the intrinsic's own call can fail: its declared result, past its
-- effects, is a @Try@ (INTR-1). @try is not such a call: it is what makes a
-- failure an @Err@.
intrinsicIsFallible :: Intrinsic -> Bool
intrinsicIsFallible = maybe False (fallible . snd . splitEffect) . intrinsicResult
  where
    fallible (AppU (VarU v) _) = v == BT.tryVar
    fallible _ = False

-- | Whether running the intrinsic performs @IO@ of its own.
intrinsicIsIO :: Intrinsic -> Bool
intrinsicIsIO intr = case declResult (intrinsicDecl intr) of
  Returns t -> fst (splitEffect t)
  ByRule e -> own e
  AfterTyping e -> own e
  Erased e -> own e
  where
    own PerformsIO = True
    own _ = False

-- | Whether running the intrinsic may perform an effect, its own or its body's.
performsEffect :: Intrinsic -> Bool
performsEffect intr = case declResult (intrinsicDecl intr) of
  ByRule OfBody -> True
  _ -> intrinsicIsIO intr

-- | Whether a use of this type is a suspended call of the intrinsic. Any other
-- use computes its value, a suspension included, where it stands.
performsEffectAt :: Intrinsic -> Type -> Bool
performsEffectAt intr (EffectT _ _) = performsEffect intr
performsEffectAt _ _ = False

intrinsicReads :: Intrinsic -> DataResult
intrinsicReads = declReads . intrinsicDecl

intrinsicWrites :: Intrinsic -> [DataOperand]
intrinsicWrites = declWrites . intrinsicDecl

-- | Whether a declared type is effectful, and the type under its effect.
splitEffect :: TypeU -> (Bool, TypeU)
splitEffect (ForallU _ t) = splitEffect t
splitEffect (EffectU _ t) = (True, t)
splitEffect t = (False, t)

forAll :: Text -> (TypeU -> TypeU) -> TypeU
forAll n f = ForallU (TV n) (f (VarU (TV n)))

-- | One equation per constructor and no default, so that an intrinsic without a
-- declaration does not build. The batches of @replay,
-- @gatherput and @foldput are converted by their own rules in
-- "Morloc.CodeGenerator.Serialize", so they declare no data here.
intrinsicDecl :: Intrinsic -> IntrinsicDecl
intrinsicDecl IntrSave = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData [Stored 2]
intrinsicDecl IntrSaveJ = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData [Stored 1]
intrinsicDecl IntrLoad = IntrinsicDecl (Returns (forAll "load_" (\a -> EffectU ioEffectSet (BT.tryU BT.strU a)))) DecodedData []
intrinsicDecl IntrHash = IntrinsicDecl (Returns (BT.strU)) NoData [Encoded 0]
intrinsicDecl IntrEq = IntrinsicDecl (Returns BT.boolU) NoData [Encoded 0, Encoded 1]
intrinsicDecl IntrLe = IntrinsicDecl (Returns BT.boolU) NoData [Encoded 0, Encoded 1]
intrinsicDecl IntrVersion = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrCompiled = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrLang = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrSchema = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrTypeof = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrShow = IntrinsicDecl (Returns (BT.strU)) NoData [Encoded 0]
intrinsicDecl IntrRead = IntrinsicDecl (Returns (forAll "read_" (\a -> BT.tryU BT.strU a))) DecodedData []
intrinsicDecl IntrWiden = IntrinsicDecl (Returns (forAll "convert_" id)) NoData []
intrinsicDecl IntrNarrow = IntrinsicDecl (Returns (forAll "convert_" (\a -> BT.tryU BT.strU a))) NoData []
intrinsicDecl IntrDatafile = IntrinsicDecl (Returns (BT.strU)) NoData []
intrinsicDecl IntrUnpack = IntrinsicDecl (Returns (forAll "unpack_" (\a -> EffectU ioEffectSet a))) DecodedData []
intrinsicDecl IntrOpen = IntrinsicDecl (Returns (forAll "open_" (\a -> EffectU ioEffectSet (BT.tryU BT.strU a)))) HandleOnData []
intrinsicDecl IntrClose = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrFSchema = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.strU))) NoData []
intrinsicDecl IntrMap = IntrinsicDecl (ByRule NoEffect) NoData []
intrinsicDecl IntrMapOptional = IntrinsicDecl (AfterTyping NoEffect) NoData []
intrinsicDecl IntrTagTest = IntrinsicDecl (Returns BT.boolU) NoData []
intrinsicDecl IntrWireByte = IntrinsicDecl (Returns BT.u8U) NoData []
intrinsicDecl IntrNewtypeUnwrap = IntrinsicDecl (ByRule NoEffect) NoData []
intrinsicDecl IntrNewtypeWrap = IntrinsicDecl (ByRule NoEffect) NoData []
intrinsicDecl IntrCtorField = IntrinsicDecl (ByRule NoEffect) NoData []
intrinsicDecl IntrListLenTest = IntrinsicDecl (Returns BT.boolU) NoData []
intrinsicDecl IntrListElem = IntrinsicDecl (Returns (forAll "listpat_elem_" id)) NoData []
intrinsicDecl IntrFLength = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.intU))) NoData []
intrinsicDecl IntrStreamLayout = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU (BT.listU (BT.tupleU [BT.u64U, BT.u64U, BT.u64U]))))) NoData []
intrinsicDecl IntrNext = IntrinsicDecl (Returns (forAll "next_a_" (\a -> EffectU ioEffectSet (BT.tryU BT.strU (BT.listU a))))) DecodedData []
intrinsicDecl IntrStream = IntrinsicDecl (Returns (forAll "stream_a_" (\a -> EffectU ioEffectSet (AppU (VarU BT.istreamVar) [a])))) NoData []
intrinsicDecl IntrWrite = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData [Stored 2]
intrinsicDecl IntrSinkWrite = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData [Stored 2]
intrinsicDecl IntrAppend = IntrinsicDecl (Returns (forAll "append_" (\a -> EffectU ioEffectSet (BT.tryU BT.strU a)))) NoData []
intrinsicDecl IntrConcat = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData []
intrinsicDecl IntrFlush = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.unitU))) NoData []
intrinsicDecl IntrStdin = IntrinsicDecl (Returns (forAll "stdin_a" (\a -> EffectU ioEffectSet (BT.tryU BT.strU (AppU (VarU BT.istreamVar) [a]))))) HandleOnData []
intrinsicDecl IntrStdout = IntrinsicDecl (Returns (forAll "stdout_a" (\a -> EffectU ioEffectSet (AppU (VarU BT.ostreamVar) [a])))) NoData []
intrinsicDecl IntrStdoutBracket = IntrinsicDecl (Erased PerformsIO) NoData []
intrinsicDecl IntrCloseCollect = IntrinsicDecl (Returns (forAll "collect_a_" (\a -> EffectU ioEffectSet (AppU (VarU BT.collectVar) [a])))) NoData []
intrinsicDecl IntrNoMatch = IntrinsicDecl (Returns (forAll "throw_" id)) NoData []
intrinsicDecl IntrStderr = IntrinsicDecl (Returns (forAll "stderr_a" (\a -> EffectU ioEffectSet (AppU (VarU BT.ostreamVar) [a])))) NoData []
intrinsicDecl IntrThrow = IntrinsicDecl (Returns (forAll "throw_" id)) NoData []
intrinsicDecl IntrTry = IntrinsicDecl (ByRule OfBody) NoData []
intrinsicDecl IntrTell = IntrinsicDecl (Returns (EffectU ioEffectSet BT.u64U)) NoData []
intrinsicDecl IntrCollect = IntrinsicDecl (Erased PerformsIO) NoData []
intrinsicDecl IntrShape = IntrinsicDecl (Erased NoEffect) NoData []
intrinsicDecl IntrTmpfile = IntrinsicDecl (Returns (EffectU ioEffectSet (BT.tryU BT.strU BT.strU))) NoData []
intrinsicDecl IntrReplay = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrChannel = IntrinsicDecl (Returns (forAll "channel_a_" (\a -> EffectU ioEffectSet (AppU (VarU BT.istreamVar) [a])))) NoData []
intrinsicDecl IntrSpawn = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrSettle = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrGather = IntrinsicDecl (Returns (forAll "gather_a_" (\a -> EffectU ioEffectSet (BT.listU a)))) DecodedData []
intrinsicDecl IntrGatherPut = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrGatherNative = IntrinsicDecl (AfterTyping PerformsIO) NoData []
intrinsicDecl IntrGatherPutNative = IntrinsicDecl (AfterTyping PerformsIO) NoData []
intrinsicDecl IntrFold = IntrinsicDecl (Returns (forAll "fold_b_" (\b -> EffectU ioEffectSet b))) NoData []
intrinsicDecl IntrFoldFile = IntrinsicDecl (AfterTyping PerformsIO) NoData []
intrinsicDecl IntrFoldPut = IntrinsicDecl (Returns (EffectU ioEffectSet BT.unitU)) NoData []
intrinsicDecl IntrIFileWalk = IntrinsicDecl (AfterTyping NoEffect) DecodedData []
intrinsicDecl IntrConform = IntrinsicDecl (AfterTyping NoEffect) NoData []
