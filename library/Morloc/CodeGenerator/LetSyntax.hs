{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Morloc.CodeGenerator.LetSyntax
Description : Native lets, manifolds, loops and reads without their decisions

Patterns that match a native let ignoring its 'Bind', a native manifold
ignoring its 'Modes', a native loop ignoring its 'Slots', a conditional
ignoring its 'CondMode' and a read ignoring its 'Transfer', and builders of
fresh nodes whose decisions are not made yet, for the code that runs before
the decisions are made or never reads one. The C++ and Rust members do not
import this module: every such node they match names its decision.
-}
module Morloc.CodeGenerator.LetSyntax
  ( pattern NativeLetN
  , pattern NativeLetS
  , pattern LoopNLet
  , pattern NativeManifold
  , pattern LoopN
  , pattern LetVarN
  , pattern BndVarN
  , pattern IfN
  , nativeLetN
  , nativeLetS
  , loopNLet
  , nativeManifold
  , loopN
  , letVarN
  , bndVarN
  , ifN
  ) where

import Morloc.CodeGenerator.Namespace

pattern NativeLetN :: Int -> NativeExpr -> NativeExpr -> NativeExpr
pattern NativeLetN i a b <- NativeLetBN i _ a b

pattern NativeLetS :: Int -> NativeExpr -> SerialExpr -> SerialExpr
pattern NativeLetS i a b <- NativeLetBS i _ a b

pattern LoopNLet :: Int -> ne -> LoopBody ne se b -> LoopBody ne se b
pattern LoopNLet i a b <- LoopNLetB i _ a b

pattern NativeManifold :: Int -> Lang -> ManifoldForm (Or TypeS TypeF) TypeF -> NativeExpr -> NativeManifold
pattern NativeManifold m l f e <- NativeManifoldM m l _ f e

pattern LoopN :: TypeF -> [(Int, NativeExpr)] -> LoopBody NativeExpr SerialExpr NativeExpr -> NativeExpr
pattern LoopN t starts b <- LoopNS t _ starts b

pattern LetVarN :: TypeF -> Int -> VarRead -> NativeExpr
pattern LetVarN t i r <- LetVarON t i r _

pattern BndVarN :: TypeF -> Int -> VarRead -> NativeExpr
pattern BndVarN t i r <- BndVarON t i r _

pattern IfN :: TypeF -> NativeExpr -> NativeExpr -> NativeExpr -> NativeExpr
pattern IfN t c a b <- IfNC t _ c a b

{-# COMPLETE NativeManifold #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetBN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarON, BndVarON, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopNS #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfN, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManN, AppExeN, PatN, ReturnN, SerialLetN, NativeLetN, LetVarN, BndVarN, DeserializeN, ExeN, ListN, TupleN, RecordN, LogN, RealN, IntN, StrN, EnumN, VariantN, NullN, DoBlockN, DebugWrapN, EvalN, CoerceN, IfNC, IntrinsicN, MapOptionalN, WireToNativeN, NativeToWireN, LoopN #-}

{-# COMPLETE ManS, AppPoolS, AppRecS, AppForeignRecS, CacheBodyS, DebugWrapS, ReturnS, SerialLetS, NativeLetS, LetVarS, BndVarS, SerializeS, LoopS #-}

{-# COMPLETE LoopIf, LoopNLet, LoopSLet, LoopBase, LoopContinue #-}

nativeLetN :: Int -> NativeExpr -> NativeExpr -> NativeExpr
nativeLetN i = NativeLetBN i BindUnset

nativeLetS :: Int -> NativeExpr -> SerialExpr -> SerialExpr
nativeLetS i = NativeLetBS i BindUnset

loopNLet :: Int -> ne -> LoopBody ne se b -> LoopBody ne se b
loopNLet i = LoopNLetB i BindUnset

nativeManifold :: Int -> Lang -> ManifoldForm (Or TypeS TypeF) TypeF -> NativeExpr -> NativeManifold
nativeManifold m l = NativeManifoldM m l ModesUnset

loopN :: TypeF -> [(Int, NativeExpr)] -> LoopBody NativeExpr SerialExpr NativeExpr -> NativeExpr
loopN t = LoopNS t SlotsUnset

letVarN :: TypeF -> Int -> VarRead -> NativeExpr
letVarN t i r = LetVarON t i r TUnset

bndVarN :: TypeF -> Int -> VarRead -> NativeExpr
bndVarN t i r = BndVarON t i r TUnset

ifN :: TypeF -> NativeExpr -> NativeExpr -> NativeExpr -> NativeExpr
ifN t = IfNC t CondUnset
