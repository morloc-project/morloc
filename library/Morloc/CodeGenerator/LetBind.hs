{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.LetBind
Description : Set and read the binding decision of every native let and loop slot

A C++ or Rust member decides how each native let binds its right-hand side
in one pure pass over a segment ('bindLets'), and how each carried slot of a
native loop holds its value ('bindSlots'), before lowering; lowering prints
the decision the node carries.
-}
module Morloc.CodeGenerator.LetBind
  ( Enclosing (..)
  , bindLets
  , bindLetsN
  , letBinds
  , enclosedLets
  , letModes
  , unboundLets
  , boundMode
  , bindSlots
  , slotModes
  , slotModesIn
  ) where

import GHC.Stack (HasCallStack, callStack)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), rnodeChildren)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc (pretty, render, (<+>))
import Morloc.Data.Zip (zipSame)
import Morloc.Monad (compilerBugMsg)

-- | The manifold whose body a let is in, nested manifolds aside.
data Enclosing = InSerial SerialManifold | InNative NativeManifold

-- | Every native let under a segment bound as @decide@ says, given the
-- manifold it is in, its index and its right-hand side.
bindLets :: (Enclosing -> Int -> NativeExpr -> LetMode) -> SerialManifold -> SerialManifold
bindLets decide = mmap (defaultValue {mapSerialManifold = onSM, mapNativeManifold = onNM})
  where
    onSM sm@(SerialManifold m l form hf e) = SerialManifold m l form hf (within (decide (InSerial sm)) e)
    onNM nm@(NativeManifoldM m l md form e) = NativeManifoldM m l md form (within (decide (InNative nm)) e)
    within :: (MFunctor a) => (Int -> NativeExpr -> LetMode) -> a -> a
    within g = mgatedMap gate (defaultValue {mapNativeExpr = bindN g, mapSerialExpr = bindS g})
    gate = defaultValue {gateNativeManifold = const False, gateSerialManifold = const False}

-- | 'bindLets' over an expression outside any manifold.
bindLetsN :: (Int -> NativeExpr -> LetMode) -> NativeExpr -> NativeExpr
bindLetsN g = mmap (defaultValue {mapNativeExpr = bindN g, mapSerialExpr = bindS g})

bindN :: (Int -> NativeExpr -> LetMode) -> NativeExpr -> NativeExpr
bindN g e = case e of
  NativeLetBN i _ rhs b -> NativeLetBN i (Bind (g i rhs)) rhs b
  LoopNS t sl starts body -> LoopNS t sl starts (bindLoop g body)
  _ -> e

bindS :: (Int -> NativeExpr -> LetMode) -> SerialExpr -> SerialExpr
bindS g e = case e of
  NativeLetBS i _ rhs b -> NativeLetBS i (Bind (g i rhs)) rhs b
  LoopS t ids body -> LoopS t ids (bindLoop g body)
  _ -> e

bindLoop :: (Int -> NativeExpr -> LetMode) -> LoopBody NativeExpr se b -> LoopBody NativeExpr se b
bindLoop g body = case body of
  LoopIf c t f -> LoopIf c (bindLoop g t) (bindLoop g f)
  LoopNLetB i _ rhs b -> LoopNLetB i (Bind (g i rhs)) rhs (bindLoop g b)
  LoopSLet i rhs b -> LoopSLet i rhs (bindLoop g b)
  _ -> body

-- | Every native let under a segment, nested manifolds included, with its
-- right-hand side and binding.
letBinds :: SerialManifold -> [(Int, NativeExpr, Bind)]
letBinds sm = go (RSM sm)
  where
    go n = letHere n <> concatMap go (rnodeChildren n)

-- | Every manifold under a segment with the native lets of its own body,
-- nested manifolds aside: what 'bindLets' gives @decide@.
enclosedLets :: SerialManifold -> [(Enclosing, [(Int, NativeExpr)])]
enclosedLets sm = manifold (RSM sm)
  where
    manifold n = case n of
      RSM s@(SerialManifold _ _ _ _ e) -> body (InSerial s) [RS e]
      RNM nm@(NativeManifoldM _ _ _ _ e) -> body (InNative nm) [RN e]
      _ -> concatMap manifold (rnodeChildren n)
    body enc ns =
      let (lets, nested) = foldMap within ns
       in (enc, lets) : nested
    within n = case n of
      RSM _ -> ([], manifold n)
      RNM _ -> ([], manifold n)
      _ -> ([(i, rhs) | (i, rhs, _) <- letHere n], []) <> foldMap within (rnodeChildren n)

letHere :: RNode -> [(Int, NativeExpr, Bind)]
letHere n = case n of
  RN (NativeLetBN i bd rhs _) -> [(i, rhs, bd)]
  RS (NativeLetBS i bd rhs _) -> [(i, rhs, bd)]
  RLS (LoopNLetB i bd rhs _) -> [(i, rhs, bd)]
  RLN (LoopNLetB i bd rhs _) -> [(i, rhs, bd)]
  _ -> []

-- | The decided lets of a segment.
letModes :: SerialManifold -> [(Int, NativeExpr, LetMode)]
letModes sm = [(i, rhs, m) | (i, rhs, Bind m) <- letBinds sm]

-- | The lets of a segment with no binding decided.
unboundLets :: SerialManifold -> [Int]
unboundLets sm = [i | (i, _, BindUnset) <- letBinds sm]

-- | The decision of let @i@ of a @lang@ pool, which every such let has
-- once its segment is bound.
boundMode :: (HasCallStack) => Text -> Int -> Bind -> LetMode
boundMode _ _ (Bind m) = m
boundMode lang i BindUnset =
  error (T.unpack (render (compilerBugMsg callStack (pretty lang <+> "let n" <> pretty i <+> "has no binding decision" <> "; unreachable after validateDecided"))))

-- | Every native loop's slots under a segment set as @decide@ says, given
-- the manifold the loop is in and the slot.
bindSlots :: (Enclosing -> Int -> SlotMode) -> (Enclosing -> [Int] -> Maybe LentLoop) -> SerialManifold -> SerialManifold
bindSlots decide lent = mmap (defaultValue {mapSerialManifold = onSM, mapNativeManifold = onNM})
  where
    onSM sm@(SerialManifold m l form hf e) = SerialManifold m l form hf (within (InSerial sm) e)
    onNM nm@(NativeManifoldM m l md form e) = NativeManifoldM m l md form (within (InNative nm) e)
    within :: (MFunctor a) => Enclosing -> a -> a
    within enc = mgatedMap gate (defaultValue {mapNativeExpr = slotN enc})
    gate = defaultValue {gateNativeManifold = const False, gateSerialManifold = const False}
    slotN enc e = case e of
      LoopNS t _ starts b -> let ids = map fst starts in LoopNS t (Slots (map (decide enc) ids) (lent enc ids)) starts b
      _ -> e

-- | The mode of each carried slot of a native loop of a @lang@ pool, which
-- every such loop has once its segment is bound.
slotModes :: (HasCallStack) => Text -> Slots -> [(Int, a)] -> [(Int, SlotMode)]
slotModes _ (Slots ms _) starts
  | length ms == length starts = [(i, m) | ((i, _), m) <- zipSame starts ms]
slotModes lang sl starts =
  error (T.unpack (render (compilerBugMsg callStack (pretty lang <+> "loop over" <+> pretty (map fst starts) <+> "has slot modes" <+> pretty (show sl) <> "; unreachable after validateBound"))))

-- | The mode of every carried slot of the native loops under a segment.
slotModesIn :: SerialManifold -> Map.Map Int SlotMode
slotModesIn sm = Map.fromList (go (RSM sm))
  where
    go n = here n <> concatMap go (rnodeChildren n)
    here n = case n of
      RN (LoopNS _ (Slots ms _) starts _) -> [(i, m) | ((i, _), m) <- zipSame starts ms]
      _ -> []
