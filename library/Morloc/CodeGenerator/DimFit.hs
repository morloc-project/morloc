{- |
Module      : Morloc.CodeGenerator.DimFit
Description : Which conditions on missing lengths a command can check (DIM-3)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A length under an empty list or an absent optional has no value when a
command starts. The runtime then asks whether some natural values of the
missing lengths meet the command's relations together
(morloc-runtime-types, @fits@ in dims.rs). 'checkable' takes the same steps
on the coefficients alone, before any value is known, and answers whether
they will reach a verdict.
-}
module Morloc.CodeGenerator.DimFit
  ( Relation (..)
  , relationVars
  , checkable
  , increasing
  ) where

import Control.Monad.State.Strict (StateT, evalStateT, get, lift, put)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Morloc.Namespace.Prim (TVar)
import Morloc.Typecheck.NatSolver (NatExpr (..), freeNatVars)

data Relation
  = NonNegative NatExpr
  | -- | A length equal to an expression
    EqualTo TVar NatExpr
  | -- | A length that is a multiple of a positive number
    MultipleOf TVar Integer
  deriving (Eq, Ord, Show)

relationVars :: Relation -> Set TVar
relationVars r = case r of
  NonNegative e -> freeNatVars e
  EqualTo v e -> Set.insert v (freeNatVars e)
  MultipleOf v _ -> Set.singleton v

-- | Whether the relations that name a @missing@ variable are decided for
-- every value of the others.
checkable :: Set TVar -> [Relation] -> Bool
checkable missing0 relations = settle missing0 [r | r <- relations, names missing0 r]
  where
    names vs r = not (Set.disjoint vs (relationVars r))
    settle missing open
      | (r : _) <- [r | r <- open, free missing (List.delete r open) r] = settle missing (List.delete r open)
      | (v : _) <- [v | r <- open, Just v <- [root missing r]] =
          let missing' = Set.delete v missing in settle missing' (filter (names missing') open)
      | otherwise = maybe False eliminate (evalStateT (concat <$> mapM rows open) 0)
      where
        rows = relationRows missing

    -- An equation of `+` and `*` that nothing else ties down: it gives a
    -- missing length its value, or adds a missing length to the rest.
    free missing others r = case r of
      EqualTo l e
        | not (neverNegative e) -> False
        | Set.member l missing -> not (Set.member l (freeNatVars e)) && not (any (names (Set.singleton l)) others)
        | otherwise ->
            any (`Set.member` missing) (addends e)
              && not (any (names (Set.intersection missing (freeNatVars e))) others)
      _ -> False

    -- The one missing variable of an equation that always grows with it:
    -- the runtime searches for its value.
    root missing r = case r of
      EqualTo l e
        | Set.notMember l missing
        , [v] <- Set.toList (Set.intersection missing (freeNatVars e))
        , increasing v e
        , Nothing <- evalStateT (linear missing e) 0 ->
            Just v
      _ -> Nothing

-- | Whether an expression only adds and multiplies naturals. An Int label
-- may be negative.
neverNegative :: NatExpr -> Bool
neverNegative e = case e of
  NatLit n -> n >= 0
  NatVar _ -> True
  NatAdd a b -> neverNegative a && neverNegative b
  NatMul a b -> neverNegative a && neverNegative b
  _ -> False

-- | The variables an expression names once, as a term added to the rest.
addends :: NatExpr -> [TVar]
addends e0 = [v | v <- terms e0, length (filter (== v) (occurrences e0)) == 1]
  where
    terms e = case e of
      NatVar v -> [v]
      IntVar v -> [v]
      NatAdd a b -> terms a <> terms b
      _ -> []
    occurrences e = case e of
      NatLit _ -> []
      NatVar v -> [v]
      IntVar v -> [v]
      NatAdd a b -> occurrences a <> occurrences b
      NatSub a b -> occurrences a <> occurrences b
      NatMul a b -> occurrences a <> occurrences b
      NatDiv a b -> occurrences a <> occurrences b

-- | Whether @e@ grows with every step of @v@, whatever the other variables.
increasing :: TVar -> NatExpr -> Bool
increasing v e = case e of
  NatVar u -> u == v
  NatAdd a b -> neverNegative e && (increasing v a || increasing v b)
  NatMul a b -> positiveOr a && positiveOr b && (increasing v a || increasing v b)
  _ -> False
  where
    positiveOr x = case x of
      NatLit n -> n > 0
      _ -> increasing v x

-- | A coefficient; Nothing for one known only when the command runs.
type Coefficient = Maybe Integer

-- | A sum over the missing variables, which must not be negative. Its
-- constant part plays no role in which step applies. A quotient is a
-- variable of its own.
type Row = Map (Either Int TVar) Coefficient

times :: Coefficient -> Coefficient -> Coefficient
times a b
  | a == Just 0 || b == Just 0 = Just 0
  | otherwise = (*) <$> a <*> b

scale :: Coefficient -> Row -> Row
scale k = Map.filter (/= Just 0) . Map.map (times k)

plus :: Row -> Row -> Row
plus a b = Map.filter (/= Just 0) (Map.unionWith (\x y -> (+) <$> x <*> y) a b)

minus :: Row -> Row -> Row
minus a b = plus a (scale (Just (-1)) b)

fresh :: StateT Int Maybe Row
fresh = do
  n <- get
  put (n + 1)
  return (Map.singleton (Left n) (Just 1))

relationRows :: Set TVar -> Relation -> StateT Int Maybe [Row]
relationRows missing r = case r of
  NonNegative e -> uncurry (:) <$> linear missing e
  EqualTo l e -> do
    (x, side) <- linear missing e
    return (both l x <> side)
  MultipleOf l c -> do
    q <- fresh
    return (both l (scale (Just c) q))
  where
    both l x = let d = minus (var l) x in [d, scale (Just (-1)) d]
    var l = if Set.member l missing then Map.singleton (Right l) (Just 1) else Map.empty

-- | An expression as a sum over the missing variables, with the rows that
-- define its quotients; Nothing when it is not one.
linear :: Set TVar -> NatExpr -> StateT Int Maybe (Row, [Row])
linear missing = go
  where
    go e = case e of
      NatLit _ -> return (Map.empty, [])
      NatVar v -> return (var v, [])
      IntVar v -> return (var v, [])
      NatAdd a b -> join plus a b
      NatSub a b -> join minus a b
      NatMul a b -> do
        (x, xs) <- go a
        (y, ys) <- go b
        z <- case () of
          _ | Map.null x -> return (scale (value a) y)
            | Map.null y -> return (scale (value b) x)
            | otherwise -> lift Nothing
        return (z, xs <> ys)
      NatDiv a b -> do
        (x, xs) <- go a
        (y, ys) <- go b
        case () of
          _ | not (Map.null y) -> lift Nothing
            | Map.null x -> return (Map.empty, xs <> ys)
            | otherwise -> do
                q <- fresh
                let rest = minus x (scale (value b) q)
                return (q, [scale (Just (-1)) rest, rest, x] <> xs <> ys)
    var v = if Set.member v missing then Map.singleton (Right v) (Just 1) else Map.empty
    join f a b = do
      (x, xs) <- go a
      (y, ys) <- go b
      return (f x y, xs <> ys)
    value e = case e of
      NatLit n -> Just n
      NatAdd a b -> (+) <$> value a <*> value b
      NatSub a b -> (-) <$> value a <*> value b
      NatMul a b -> (*) <$> value a <*> value b
      _ -> Nothing

-- | Whether removing one variable at a time, by the steps of the runtime's
-- @eliminate@, removes them all.
eliminate :: [Row] -> Bool
eliminate rows0
  | null vars = True
  | (x : _) <- filter simple vars = eliminate (snd (split x))
  | otherwise = any eliminate (take (if length vars > choices then 1 else choices) (concatMap step vars))
  where
    choices = 6
    rows = List.nub (filter (not . Map.null) rows0)
    vars = Set.toList (Set.unions (map Map.keysSet rows))
    split x = List.partition (Map.member x) rows
    simple x = let with = fst (split x) in all (maybe False (> 0) . (Map.! x)) with || all ((== 1) . Map.size) with
    step x
      | Just signed <- mapM (\r -> (,) r <$> (r Map.! x)) with =
          let lower = (Map.singleton x (Just 1), 1) : [r | r@(_, c) <- signed, c > 0]
              upper = [r | r@(_, c) <- signed, c < 0]
           in [ rest <> [plus (scale (Just (negate b)) l) (scale (Just a) u) | (l, a) <- lower, (u, b) <- upper]
              | and [a == 1 || b == -1 | (_, a) <- lower, (_, b) <- upper]
              ]
      | otherwise = []
      where
        (with, rest) = split x
