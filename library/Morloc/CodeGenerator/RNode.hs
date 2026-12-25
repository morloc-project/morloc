{- |
Module      : Morloc.CodeGenerator.RNode
Description : One node type over the serial, native and loop IR

'RNode' lets a walk cross between the kinds of the IR; 'rnodeChildren'
gives a node's children in the order the generated code evaluates them.
-}
module Morloc.CodeGenerator.RNode
  ( RNode (..)
  , rnodeChildren
  , rnodeLet
  ) where

import Data.Foldable (toList)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace

-- | A node of the IR, for walks that cross between its kinds.
data RNode
  = RS SerialExpr
  | RN NativeExpr
  | RSM SerialManifold
  | RNM NativeManifold
  | RLS (LoopBody NativeExpr SerialExpr SerialExpr)
  | RLN (LoopBody NativeExpr SerialExpr NativeExpr)
  | RUse Int
  -- ^ a read of a local with no expression of its own: an argument a cache
  -- or debug wrap serializes, or a context argument of a pool call

-- | A node's children, in the order the generated code evaluates them.
rnodeChildren :: RNode -> [RNode]
rnodeChildren (RSM (SerialManifold _ _ _ _ e)) = [RS e]
rnodeChildren (RNM (NativeManifold _ _ _ e)) = [RN e]
rnodeChildren (RS e) = case e of
  ManS sm -> [RSM sm]
  AppPoolS _ (PoolCall _ _ _ ctx) args -> map serialArg args <> [RUse i | Arg i _ <- ctx]
  AppRecS _ _ es -> map RS es
  AppForeignRecS _ _ _ es -> map RS es
  CacheBodyS _ _ _ _ args x -> [RUse i | (Arg i _, _) <- args] <> [RS x]
  DebugWrapS _ _ args x -> RS x : [RUse i | (Arg i _, _) <- args]
  ReturnS x -> [RS x]
  SerialLetS _ a b -> [RS a, RS b]
  NativeLetS _ a b -> [RN a, RS b]
  LetVarS _ _ -> []
  BndVarS _ _ -> []
  SerializeS _ x -> [RN x]
  LoopS _ _ body -> [RLS body]
  where
    serialArg (SerialArgManifold sm) = RSM sm
    serialArg (SerialArgExpr x) = RS x
rnodeChildren (RN e) = case e of
  ManN nm -> [RNM nm]
  AppExeN _ _ args -> map nativeArg args
  PatN _ app -> map nativeArg (toList app)
  ReturnN x -> [RN x]
  SerialLetN _ a b -> [RS a, RN b]
  NativeLetN _ a b -> [RN a, RN b]
  LetVarN _ _ _ -> []
  BndVarN _ _ _ -> []
  DeserializeN _ _ x -> [RS x]
  ExeN _ _ -> []
  ListN _ _ xs -> map RN xs
  TupleN _ xs -> map RN xs
  RecordN _ _ _ kvs -> map (RN . snd) kvs
  LogN _ _ -> []
  RealN _ _ -> []
  IntN _ _ -> []
  StrN _ _ -> []
  EnumN _ _ _ -> []
  VariantN _ _ _ xs -> map RN xs
  NullN _ -> []
  DoBlockN _ x -> [RN x]
  DebugWrapN _ _ args x -> RN x : [RUse i | (Arg i _, _) <- args]
  EvalN _ x -> [RN x]
  CoerceN _ _ x -> [RN x]
  IfN _ c t f -> [RN c, RN t, RN f]
  IntrinsicN _ _ _ xs -> map RN xs
  MapOptionalN _ _ _ x -> [RN x]
  WireToNativeN _ _ _ _ xs -> map RN xs
  NativeToWireN _ _ x -> [RN x]
  LoopN _ starts body -> map (RN . snd) starts <> [RLN body]
  where
    nativeArg (NativeArgManifold nm) = RNM nm
    nativeArg (NativeArgExpr x) = RN x
rnodeChildren (RLS b) = loopChildren RS RLS b
rnodeChildren (RLN b) = loopChildren RN RLN b
rnodeChildren (RUse _) = []

loopChildren :: (b -> RNode) -> (LoopBody NativeExpr SerialExpr b -> RNode) -> LoopBody NativeExpr SerialExpr b -> [RNode]
loopChildren _ wrap (LoopIf c t f) = [RN c, wrap t, wrap f]
loopChildren _ wrap (LoopNLet _ a b) = [RN a, wrap b]
loopChildren _ wrap (LoopSLet _ a b) = [RS a, wrap b]
loopChildren base _ (LoopBase x) = [base x]
loopChildren _ _ (LoopContinue xs) = map (RN . snd) xs

-- | The native variable a let binds, its right-hand side and its body.
rnodeLet :: RNode -> Maybe (Int, RNode, RNode)
rnodeLet (RN (NativeLetN i a b)) = Just (i, RN a, RN b)
rnodeLet (RS (NativeLetS i a b)) = Just (i, RN a, RS b)
rnodeLet (RLS (LoopNLet i a b)) = Just (i, RN a, RLS b)
rnodeLet (RLN (LoopNLet i a b)) = Just (i, RN a, RLN b)
rnodeLet _ = Nothing
