{- |
Module      : Morloc.CodeGenerator.Value
Description : Which expressions are values, for strict beta-reduction
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Morloc evaluates an argument once, at the application
(EVAL-1). Beta-reduction may therefore substitute an
argument into the body only when evaluating it does nothing: when it is
already a value. Any other argument is bound once by a @let@ at the
application, whatever the number of references to its parameter, zero
included.
-}
module Morloc.CodeGenerator.Value
  ( isValue
  , isValueWith
  , isValueOrMaker
  , etaParts
  , isLambda
  , isSuspension
  , looksUp
  , ValueType
  ) where

import Data.Foldable (toList)
import qualified Data.Text as T
import Morloc.Intrinsics (performsEffect)
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.Type

-- | The facts about a type that decide whether an expression of it is a
-- value, for the resolved types of code generation and the unresolved types
-- of the frontend alike.
class ValueType t where
  -- | the number of inputs of a function type, zero for any other
  typeArity :: t -> Int
  -- | whether the type is a suspension
  isSuspensionType :: t -> Bool

instance ValueType Type where
  typeArity (FunT ts _) = length ts
  typeArity _ = 0
  isSuspensionType = isSuspension

instance ValueType TypeU where
  typeArity (FunU ts _) = length ts
  typeArity (ForallU _ t) = typeArity t
  typeArity _ = 0
  isSuspensionType (EffectU _ _) = True
  isSuspensionType (ForallU _ t) = isSuspensionType t
  isSuspensionType _ = False

-- | A value: evaluating it computes nothing (see the cases of 'isValueWith'),
-- so it may be put anywhere it is used.
isValue :: (Foldable f, ValueType t) => AnnoS (Indexed t) f c -> Bool
isValue = isValueWith (const Nothing)

-- | 'isValue', given the first stage point of each recursive function a
-- 'CallS' may name (the number of arguments after which it does work
-- before the function it returns); without one, a recursive call takes
-- every input of its type.
isValueWith :: (Foldable f, ValueType t) => (EVar -> Maybe Int) -> AnnoS (Indexed t) f c -> Bool
isValueWith = valueWhere makesAtOnce

-- | 'isValue', counting every call that makes a suspension from values, though
-- its function may do work before the suspension exists.
isValueOrMaker :: (Foldable f, ValueType t) => AnnoS (Indexed t) f c -> Bool
isValueOrMaker = valueWhere (\_ _ _ -> True) (const Nothing)

-- | The values, given which functions make a suspension from so many arguments
-- and do nothing else.
valueWhere ::
  (Foldable f, ValueType t) =>
  ((AnnoS (Indexed t) f c -> Bool) -> AnnoS (Indexed t) f c -> Int -> Bool) ->
  (EVar -> Maybe Int) -> AnnoS (Indexed t) f c -> Bool
valueWhere makes stage = go
  where
    go a@(AnnoS (Idx _ t) _ e) = case e of
      -- a partial application the typechecker wrote as a lambda is what the
      -- application is
      LamS _ _ | Just (f, pre) <- etaParts a -> go (AnnoS (Idx 0 t) (annC a) (AppS f pre))
      LamS _ _ -> True
      UniS -> True
      NullS -> True
      RealS _ _ -> True
      IntS _ _ -> True
      LogS _ -> True
      StrS _ -> True
      BndS _ -> True
      LetBndS _ -> True
      CallS _ -> True
      ExeS _ -> True
      DoBlockS _ -> True
      VarS _ alts -> let xs = toList alts in not (null xs) && all go xs
      LstS xs -> all go xs
      TupS xs -> all go xs
      NamS rs -> all (go . snd) rs
      ConS _ _ _ xs -> all go xs
      CoerceS _ x -> go x
      LabelS _ x -> go x
      AppS f xs -> go f && all go xs && (length xs < arity stage f || (isSuspensionType t && makes go f (length xs)))
      PatS (Idx _ ft) _ _ app -> all go app && (length app < typeArity ft || (isSuspensionType t && (not (looksUp app) || makes go a 0)))
      -- a suspended call computes its operands now and runs later; the operand
      -- of @try is the body it runs
      IntrinsicS IntrTry _ -> isSuspensionType t
      IntrinsicS intr xs -> isSuspensionType t && performsEffect intr && all go xs
      _ -> False

-- | Whether a pattern reads a list, which may not have the element.
looksUp :: PatApp a -> Bool
looksUp app = case patAppPattern app of
  PatternBracketIndex -> True
  PatternBracketSlice -> True
  PatternStruct s -> bracketed s
  PatternText _ _ -> False
  where
    bracketed s = case s of
      SelectorBracketIndex _ -> True
      SelectorBracketSlice -> True
      SelectorKey (_, x) xs -> any bracketed (x : map snd xs)
      SelectorIdx (_, x) xs -> any bracketed (x : map snd xs)
      SelectorEnd -> False

-- | Whether a function given n arguments, at a suspension type, only makes the
-- suspension. Work it does first would run late, or more than once, if the call
-- were moved into a suspension, a lambda or a @try (EVAL-1). A source does its
-- work when the suspension runs; a function whose body is not known here may do
-- some before.
makesAtOnce :: Foldable f => (AnnoS g f c -> Bool) -> AnnoS g f c -> Int -> Bool
makesAtOnce value (AnnoS _ _ f0) n = case f0 of
  ExeS _ -> True
  VarS _ alts -> all (\x -> makesAtOnce value x n) (toList alts)
  LabelS _ x -> makesAtOnce value x n
  AppS g ys -> makesAtOnce value g (n + length ys)
  LamS vs body
    | n > length vs -> makesAtOnce value body (n - length vs)
    | otherwise -> value body
  _ -> False

annC :: AnnoS g f c -> c
annC (AnnoS _ c _) = c

-- | A partial application @f pre@ the typechecker eta-expanded into
-- @\vs -> f pre vs@ (its own parameters, named @..@@..@), as its head and
-- the arguments it applies.
etaParts :: Foldable f => AnnoS g f c -> Maybe (AnnoS g f c, [AnnoS g f c])
etaParts (AnnoS _ _ (LamS vs (AnnoS _ _ (AppS f xs))))
  | not (null vs)
  , all isEtaVar vs
  , (pre, post) <- splitAt (length xs - length vs) xs
  , not (null pre)
  , map bndName post == map Just vs
  , all (\v -> v `notElem` concatMap boundNames (f : pre)) vs =
      Just (f, pre)
  where
    isEtaVar (EV v) = T.isInfixOf (T.pack "@@") v
    bndName (AnnoS _ _ (BndS v)) = Just v
    bndName _ = Nothing
etaParts _ = Nothing

-- | A lambda, not counting a partial application the typechecker wrote as
-- one ('etaParts'): that computes its function when evaluated.
isLambda :: Foldable f => AnnoS g f c -> Bool
isLambda n@(AnnoS _ _ (LamS _ _)) = case etaParts n of
  Just _ -> False
  Nothing -> True
isLambda _ = False

-- | The variables referenced in a tree.
boundNames :: Foldable f => AnnoS g f c -> [EVar]
boundNames (AnnoS _ _ (BndS v)) = [v]
boundNames (AnnoS _ _ e) = case e of
  VarS _ _ -> []
  _ -> concat (foldExprSList boundNames e)
  where
    foldExprSList k x = foldExprS (\y -> [k y]) x

isSuspension :: Type -> Bool
isSuspension (EffectT _ _) = True
isSuspension _ = False

-- | The number of arguments a function takes before it runs. A lambda (or a
-- term implemented by one) takes its parameters; a sourced function and a
-- recursive call take every input of their type. A function held in a
-- variable, or computed, has an unknown arity: it may run as soon as it is
-- applied to one argument, so it counts as zero.
arity :: (Foldable f, ValueType t) => (EVar -> Maybe Int) -> AnnoS (Indexed t) f c -> Int
arity stage (AnnoS (Idx _ t) _ e) = case e of
  LamS vs _ -> length vs
  VarS _ alts -> case map (arity stage) (toList alts) of
    [] -> typeArity t
    ns -> minimum ns
  ExeS _ -> typeArity t
  CallS v -> fromMaybe (typeArity t) (stage v)
  LabelS _ x -> arity stage x
  _ -> 0
