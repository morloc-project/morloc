{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.TakeGroups
Description : Group the field takes of one subject before lets are bound

A member whose take consumes the subject takes a run of fields of one arm
together, destructuring it once (OWN-5).
-}
module Morloc.CodeGenerator.TakeGroups
  ( TakeModel (..)
  , FieldTakes (..)
  , takeGroups
  ) where

import qualified Control.Monad.State.Strict as CMS
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), freshIndexAfter, keptIn, loopSlots, moveWalk, nativeManifoldsUnder, refersInto, rnodeChildren, rnodeLet, usesIndex, varIndex)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (ManifoldPlan (..), OwnCaps (..), PoolPlan (..), byValueOf, freshBase, lentOf, letMode, nativeLets, planNativeManifold, twoFormOf)

-- | How a member whose take consumes the subject groups takes (OWN-5): its
-- ownership caps and the `data` types the compiler generates.
data TakeModel = TakeModel OwnCaps (TypeF -> Bool)

-- | The field takes a member makes (OWN-5): the groups, each under its
-- first let, and the lets of a kept field taken alone out of a fresh let
-- a group binds.
data FieldTakes = FieldTakes
  { ftGroups :: Map.Map Int TakeGroup
  , ftAlone :: Set.Set Int
  }
  deriving (Show, Eq)

instance Semigroup FieldTakes where
  FieldTakes a b <> FieldTakes c d = FieldTakes (a <> c) (b <> d)

instance Monoid FieldTakes where
  mempty = FieldTakes Map.empty Set.empty

-- | The take groups of an annotated segment under plan @pp@, given the
-- parameters each manifold owns (@seeds@): the segment with each grouped
-- run's lets normalized, and its field takes. A run
-- groups only fields of a local its manifold owns, that no conditional or
-- call lends and no loop carries, and only where the planner's take walk
-- ('moveWalk') finds nothing naming the local after the run and no closure
-- or @do@ block naming it (OWN-3).
takeGroups :: TakeModel -> PoolPlan -> (Int -> [Int]) -> SerialManifold -> (SerialManifold, FieldTakes)
takeGroups (TakeModel caps generated) pp seeds moded@(SerialManifold root _ _ _ _) =
  fieldTakeGroups (freshBase pp) owns (ocCheap caps) generated keeps (isJust . lentOf pp) moded
  where
    lentSources = Set.unions [as | (i, rhs) <- nativeLetsUnder (RSM moded), LetLent _ as <- [letMode pp root i rhs]]
    owns nm@(NativeManifoldM m _ _ _ _) =
      let borrowed = mpBorrowed (planNativeManifold caps pp nm)
          lets = Set.fromList (map fst (nativeLetsUnder (RNM nm)))
       in \boundOnce t ->
            Set.notMember t borrowed
              && Set.notMember t lentSources
              && (t `elem` seeds m || (Set.member t lets && boundOnce t))
              && Set.notMember t slots
    slots = loopSlots (RSM moded)
    keeps c = byValueOf pp c <> twoFormOf pp c

-- | OWN-5: a run of consecutive lets binding fields of one arm of a
-- generated `data` value that @owns@ allows, where 'moveWalk' over the
-- manifold's body with the run in place finds the value unread after it,
-- and each field is kept or of a @cheap@ or generated `data` type, is one
-- take at its first let; a field a nested pattern reads gets a let of its
-- own, and a kept field read through that let alone is taken from it
-- alone. Returns the segment and its field takes. A fresh let's index is at
-- least @base@; @lends m@ is whether manifold
-- @m@ may lend its result (OWN-8).
fieldTakeGroups :: Int -> (NativeManifold -> (Int -> Bool) -> Int -> Bool) -> (TypeF -> Bool) -> (TypeF -> Bool) -> (Int -> Set.Set Int) -> (Int -> Bool) -> SerialManifold -> (SerialManifold, FieldTakes)
fieldTakeGroups base owns isCheap generated keeps lends sm = (sm', foldMap snd (Map.elems rewritten))
  where
    natives = nativeManifoldsUnder (RSM sm)
    sites = Map.fromListWith (+) [(m, 1 :: Int) | NativeManifoldM m _ _ _ _ <- natives]
    single (NativeManifoldM m _ _ _ _) = Map.lookup m sites == Just 1
    bindCounts = Map.fromListWith (+) [(i, 1 :: Int) | (i, _) <- nativeLets sm]
    boundOnce i = Map.lookup i bindCounts == Just 1
    g0 = max base (freshIndexAfter (RSM sm))
    bases = Map.fromList (snd (mapAccumL (\k (NativeManifoldM m _ _ _ e) -> (k + length (nativeLetsUnder (RN e)), (m, k))) g0 natives))
    rewritten =
      Map.fromList
        [ (m, (e', gs))
        | nm@(NativeManifoldM m _ _ _ e) <- natives
        , single nm
        , let scope = RunScope (owns nm boundOnce) (nativeLetsUnder (RN e))
              (e', (_, gs)) = CMS.runState (rewrite scope id e) (Map.findWithDefault g0 m bases, mempty)
        ]
    outermost = defaultValue {gateNativeManifold = const False}
    sm' = mgatedMap outermost (defaultValue {mapNativeManifold = splice}) sm
    splice (NativeManifoldM m l md f e) =
      NativeManifoldM m l md f (mgatedMap outermost (defaultValue {mapNativeManifold = splice}) (maybe e fst (Map.lookup m rewritten)))

    -- @whole@ rebuilds the manifold's body around the expression in hand
    rewrite :: RunScope -> (NativeExpr -> NativeExpr) -> NativeExpr -> CMS.State (Int, FieldTakes) NativeExpr
    rewrite scope whole e = case e of
      NativeLetBN i bd rhs body
        | Just (t, _, arm, _, _) <- fieldRoot rhs
        , scOwns scope t -> do
            let (run, rest) = runOf t arm e
            (k0, gs) <- CMS.get
            let (normal, k1) = CMS.runState (normalize run) k0
            case normal of
              Just lets@((j0, _) : _)
                | let e' = whole (bindAll lets rest)
                , Just g <- validRun scope e' t arm lets -> do
                    CMS.put (k1, FieldTakes (Map.singleton j0 g) (throughFresh e' lets [k0 .. k1 - 1]) <> gs)
                    bindAll lets <$> rewrite scope (whole . bindAll lets) rest
              _ -> descend
        | otherwise -> descend
        where
          descend = do
            rhs' <- rewrite scope (\x -> whole (NativeLetBN i bd x body)) rhs
            NativeLetBN i bd rhs' <$> rewrite scope (whole . NativeLetBN i bd rhs') body
      IfNC t cm c a b -> do
        a' <- rewrite scope (\x -> whole (IfNC t cm c x b)) a
        IfNC t cm c a' <$> rewrite scope (whole . IfNC t cm c a') b
      _ -> return e

    bindAll lets body = foldr (\(j, r) acc -> NativeLetBN j BindUnset r acc) body lets

    -- every let of the run binds a field or reads one through a let of
    -- the run, and nothing reads the value after it
    validRun scope e' t arm lets = do
      tf <- case [st | (_, rhs) <- lets, Just (t', st, _, _, _) <- [fieldRoot rhs], t' == t] of
        (st : _) -> Just st
        [] -> Nothing
      k <- case reverse lets of
        ((j, _) : _) -> Just j
        [] -> Nothing
      let members = [(j, f, ft) | (j, rhs) <- lets, Just (t', arm', f, ft) <- [plainField rhs], t' == t, arm' == arm]
          runIds = map fst lets
          names = refersInto [d | d@(i, _) <- scLets scope, i `notElem` runIds] t
          accepted (j, _, ft) = isCheap ft || generated ft || keptIn keeps j (RN e')
      guard (generated tf)
      guard (length members >= 2)
      guard (length (nubOrd [f | (_, f, _) <- members]) == length members)
      guard (all (\(j, _, _) -> boundOnce j || j >= g0) members)
      guard (all accepted members)
      guard (isJust (moveWalk False keeps lends names Nothing t k False (RN e')))
      return (TakeGroup t tf arm [(j, f) | (j, f, _) <- members])

    -- a kept field of a fresh let of the run, read by no other let, is
    -- taken from it alone
    throughFresh e' lets fresh =
      Set.fromList
        [ j
        | f <- fresh
        , [(j, rhs)] <- [[(j, rhs) | (j, rhs) <- lets, usesIndex f (RN rhs)]]
        , Just (f', _, _, _) <- [plainField rhs]
        , f' == f
        , IntrinsicN _ _ _ (v : _) <- [rhs]
        , generated (typeFof v)
        , boundOnce j
        , keptIn keeps j (RN e')
        ]

    runOf t arm (NativeLetBN i _ rhs body)
      | Just (t', _, arm', _, _) <- fieldRoot rhs
      , t' == t
      , arm' == arm =
          let (r, rest) = runOf t arm body in ((i, rhs) : r, rest)
    runOf _ _ e = ([], e)

    normalize :: [(Int, NativeExpr)] -> CMS.State Int (Maybe [(Int, NativeExpr)])
    normalize = go Map.empty
      where
        go :: Map.Map Int Int -> [(Int, NativeExpr)] -> CMS.State Int (Maybe [(Int, NativeExpr)])
        go _ [] = return (Just [])
        go seen ((i, rhs) : rest) = case plainField rhs of
          Just (_, _, k, _)
            | Map.member k seen -> return Nothing
            | otherwise -> fmap ((i, rhs) :) <$> go (Map.insert k i seen) rest
          Nothing -> case innerField rhs of
            Nothing -> return Nothing
            Just inner@(IntrinsicN ft _ _ [_, _, IntN _ k0]) -> do
              let k = fromIntegral k0
              case Map.lookup k seen of
                Just f -> fmap ((i, replaceInner (LetVarON ft f KeptRead TUnset) rhs) :) <$> go seen rest
                Nothing -> do
                  f <- CMS.get
                  CMS.put (f + 1)
                  fmap ([(f, inner), (i, replaceInner (LetVarON ft f KeptRead TUnset) rhs)] <>) <$> go (Map.insert k f seen) rest
            Just _ -> return Nothing

    plainField e = case e of
      IntrinsicN ft IntrCtorField _ [v, StrN _ arm, IntN _ k] | Just t <- varIndex v -> Just (t, arm, fromIntegral k :: Int, ft)
      _ -> Nothing
    innerField e = case e of
      IntrinsicN _ IntrCtorField _ (x : _) | Just _ <- plainField x -> Just x
      IntrinsicN _ IntrCtorField _ (x : _) -> innerField x
      _ -> Nothing
    replaceInner v e = case e of
      IntrinsicN ft IntrCtorField s (x : xs)
        | Just _ <- plainField x -> IntrinsicN ft IntrCtorField s (v : xs)
        | otherwise -> IntrinsicN ft IntrCtorField s (replaceInner v x : xs)
      _ -> e

-- | The subject, its type, the arm, the field and the field's type of the
-- innermost field read of a chain of constructor field reads.
fieldRoot :: NativeExpr -> Maybe (Int, TypeF, Text, Int, TypeF)
fieldRoot e = case e of
  IntrinsicN ft IntrCtorField _ [v, StrN _ arm, IntN _ k] | Just t <- varIndex v -> Just (t, typeFof v, arm, fromIntegral k, ft)
  IntrinsicN _ IntrCtorField _ (x : _) -> fieldRoot x
  _ -> Nothing

-- | What decides a run of one manifold: whether it owns a local, and its
-- lets with their right-hand sides.
data RunScope = RunScope
  { scOwns :: Int -> Bool
  , scLets :: [(Int, NativeExpr)]
  }

-- | Every native let under a node, with its right-hand side.
nativeLetsUnder :: RNode -> [(Int, NativeExpr)]
nativeLetsUnder n = here <> concatMap nativeLetsUnder (rnodeChildren n)
  where
    here = case rnodeLet n of
      Just (i, RN rhs, _) -> [(i, rhs)]
      _ -> []
