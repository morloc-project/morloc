{- |
Module      : Morloc.CodeGenerator.KeptCopies
Description : Copy a value kept several times in one step ahead of the step

A value a step keeps @k@ times, at positions that each hold a copy of it, and
that nothing reads after the step, needs @k - 1@ copies, not @k@: the copies
are bound to lets ahead of the step, and the step's remaining read is the
value's last (OWN-2, EVAL-2). 'hoistKeptCopies' binds those lets in a form
whose transfers are decided; the form is then marked and decided again.
-}
module Morloc.CodeGenerator.KeptCopies
  ( KeptCaps (..)
  , Hoisted (..)
  , hoistKeptCopies
  ) where

import qualified Control.Monad.State.Strict as CMS
import qualified Data.Map as Map
import qualified Data.Set as Set
import Morloc.CodeGenerator.Grammars.Translator.Imperative (MarkEnv (..), RNode (..), argReadsOf, freshIndexAfter, markEnv, namesOf, rnodeChildren, rnodeLet, stepReads)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Sinks (Sink (..), SinkCaps (..), appSink)
import Morloc.Data.Zip (indexed, zipSame)

-- | What the pass needs from a member: its sinks, the types whose reads
-- never move, the locals that refer into others (as marking is given
-- them), and the parameters each native manifold owns.
data KeptCaps = KeptCaps
  { kcSinks :: SinkCaps
  , kcCheap :: TypeF -> Bool
  , kcAliases :: Map.Map Int [Int]
  , kcParams :: Int -> [Int]
  }

-- | How a position in a step holds what it reads: a copy of its own, a
-- callee that may take it, or anything else.
data Hold = HoldCopy | HoldGive | HoldOther
  deriving (Eq)

-- | The lets a step's copies are bound to, nearest the step last.
type Copies = [(Int, NativeExpr)]

-- | A form with copies bound, and the indices of the lets that bind them.
data Hoisted = Hoisted
  { hoBody :: SerialManifold
  , hoCopies :: Set.Set Int
  }

-- | Bind the copies of every value a step of a decided form keeps more than
-- once and nothing reads after it, or 'Nothing' where no step does. Each
-- manifold's body is walked along its spine as marking walks it; loop and
-- @do@ block bodies are left as they are (OWN-3). New lets are numbered
-- in a range from at least @base@ and past every index in the form; their
-- reads, and the reads they replace, are left for marking and deciding
-- again.
hoistKeptCopies :: KeptCaps -> Int -> SerialManifold -> Maybe Hoisted
hoistKeptCopies kc base sm
  | not (anyRepeat kc (RSM sm)) = Nothing
  | Set.null copies = Nothing
  | otherwise = Just (Hoisted sm' copies)
  where
    sm' = mmap (defaultValue {mapSerialManifold = onSM, mapNativeManifold = onNM}) sm
    g0 = max base (freshIndexAfter (RSM sm))
    (gEnd, bases0) = mapAccumL (\k (key, n) -> (k + n, (key, k))) g0 (manifoldsIn (RSM sm))
    bases = Map.fromList bases0
    copies = Set.fromList [i | i <- letsIn (RSM sm'), i >= g0, i < gEnd]
    letsIn n = maybe [] (\(i, _, _) -> [i]) (rnodeLet n) <> concatMap letsIn (rnodeChildren n)
    supply key = Map.findWithDefault g0 key bases
    names = namesOf (kcAliases kc)
    onSM (SerialManifold m l f h e) =
      let env = markEnv names (kcAliases kc) (RS e)
       in SerialManifold m l f h (CMS.evalState (rootS env e) (supply (Left m)))
    onNM (NativeManifoldM m l md f e) =
      let env = markEnv names (kcAliases kc) (RN e)
          owned = filter (`Set.notMember` meHeld env) (kcParams kc m)
       in NativeManifoldM m l md f (CMS.evalState (fst <$> spineN kc env owned [] True e) (supply (Right m)))
    rootS env e = do
      (pre, e', _) <- spineS kc env [] e
      return (bindS pre e')

-- | Whether some value built or call made under a node reads one local
-- twice where 'hoistStep' may copy it, so that a walk may find a step to
-- copy ahead of.
anyRepeat :: KeptCaps -> RNode -> Bool
anyRepeat kc n = here || any (anyRepeat kc) (rnodeChildren n)
  where
    here = case n of
      RN e -> let is = keptReads kc e in length is /= Set.size (Set.fromList is)
      _ -> False

-- | The locals a value built or call made reads, as a whole element or
-- argument where 'hoistStep' may copy it, held by value and not cheap.
keptReads :: KeptCaps -> NativeExpr -> [Int]
keptReads kc e = case e of
  AppExeN _ exe args -> concat [maybe [] (at (argHold kc exe j)) (argExpr a) | (j, a) <- indexed args]
  ListN _ _ xs -> concatMap (at HoldCopy) xs
  TupleN _ xs -> concatMap (at HoldCopy) xs
  RecordN _ _ _ kvs -> concatMap (at HoldCopy . snd) kvs
  VariantN _ _ _ xs -> concatMap (at HoldCopy) xs
  ReturnN x -> keptReads kc x
  _ -> []
  where
    argExpr a = case a of
      NativeArgExpr x -> Just x
      NativeArgManifold _ -> Nothing
    at h x = case x of
      LetVarON t i KeptRead o | h /= HoldOther, o /= TLend, not (kcCheap kc t) -> [i]
      BndVarON t i KeptRead o | h /= HoldOther, o /= TLend, not (kcCheap kc t) -> [i]
      _ -> keptReads kc x

-- | Every manifold under a node, keyed as serial or native, with the number
-- of reads under it: no more copies than that are bound in its body.
manifoldsIn :: RNode -> [(Either Int Int, Int)]
manifoldsIn n = here <> concatMap manifoldsIn (rnodeChildren n)
  where
    here = case n of
      RSM (SerialManifold m _ _ _ _) -> [(Left m, readsUnder n)]
      RNM (NativeManifoldM m _ _ _ _) -> [(Right m, readsUnder n)]
      _ -> []
    readsUnder x = (case x of RN (LetVarON {}) -> 1; RN (BndVarON {}) -> 1; _ -> 0) + sum (map readsUnder (rnodeChildren x))

type Fresh = CMS.State Int

bindN :: Copies -> NativeExpr -> NativeExpr
bindN pre e = foldr (\(c, x) acc -> NativeLetBN c (Bind LetCopy) x acc) e pre

bindS :: Copies -> SerialExpr -> SerialExpr
bindS pre e = foldr (\(c, x) acc -> NativeLetBS c (Bind LetCopy) x acc) e pre

-- | Whether a let's right-hand side is a step of its own rather than a body
-- with a spine of its own.
plainStep :: NativeExpr -> Bool
plainStep e = case e of
  NativeLetBN {} -> False
  SerialLetN {} -> False
  IfNC {} -> False
  DebugWrapN {} -> False
  _ -> True

-- | A native body along its spine, as 'markSpineN' walks it: @owned@ the
-- locals in scope, @later@ the reads after the body, @here@ whether its
-- final step may be wrapped in lets. Returns the body and the reads it makes.
spineN :: KeptCaps -> MarkEnv -> [Int] -> [Map.Map Int Int] -> Bool -> NativeExpr -> Fresh (NativeExpr, Map.Map Int Int)
spineN kc env owned later here e = case e of
  NativeLetBN i bd rhs body -> do
    let owned' = if Set.member i (meHeld env) then owned else i : owned
    (body', after) <- spineN kc env owned' later here body
    let rest = Map.delete i after
    (pre, rhs', found) <- rhsN kc env owned (rest : later) here rhs
    return (bindN pre (NativeLetBN i bd rhs' body'), Map.unionWith (+) found rest)
  SerialLetN i rhs body -> do
    (body', after) <- spineN kc env owned later here body
    return (SerialLetN i rhs body', Map.unionWith (+) (stepReads env owned (RS rhs)) after)
  IfNC t cm c a b -> do
    let inArms = here && not (lent cm)
    (a', ma) <- spineN kc env owned later inArms a
    (b', mb) <- spineN kc env owned later inArms b
    let arms = Map.unionWith max ma mb
    (c', found) <- spineN kc env owned (arms : later) False c
    return (IfNC t cm c' a' b', Map.unionWith (+) found arms)
  DebugWrapN t m args x -> do
    let argReads = argReadsOf env owned args
    (x', bodyReads) <- spineN kc env (filter (`Map.notMember` argReads) owned) later here x
    return (DebugWrapN t m args x', Map.unionWith (+) bodyReads argReads)
  _
    | here -> do
        (pre, e') <- hoistStep kc env owned later e
        return (bindN pre e', stepReads env owned (RN e))
    | otherwise -> return (e, stepReads env owned (RN e))
  where
    lent cm = case cm of
      CondLent _ -> True
      _ -> False

-- | A let's right-hand side: a step whose copies are bound ahead of the
-- let where @here@, or a body of its own.
rhsN :: KeptCaps -> MarkEnv -> [Int] -> [Map.Map Int Int] -> Bool -> NativeExpr -> Fresh (Copies, NativeExpr, Map.Map Int Int)
rhsN kc env owned later here rhs
  | here, plainStep rhs = do
      (pre, rhs') <- hoistStep kc env owned later rhs
      return (pre, rhs', stepReads env owned (RN rhs))
  | otherwise = do
      (rhs', found) <- spineN kc env owned later here rhs
      return ([], rhs', found)

-- | A serial body along its spine, as 'markSpineS' walks it, with the
-- copies its final step needs bound ahead of it.
spineS :: KeptCaps -> MarkEnv -> [Int] -> SerialExpr -> Fresh (Copies, SerialExpr, Map.Map Int Int)
spineS kc env owned e = case e of
  NativeLetBS i bd rhs body -> do
    let owned' = if Set.member i (meHeld env) then owned else i : owned
    (preB, body', after) <- spineS kc env owned' body
    let rest = Map.delete i after
    (pre, rhs', found) <- rhsN kc env owned [rest] True rhs
    return (pre, NativeLetBS i bd rhs' (bindS preB body'), Map.unionWith (+) found rest)
  SerialLetS i rhs body -> do
    (preB, body', after) <- spineS kc env owned body
    return ([], SerialLetS i rhs (bindS preB body'), Map.unionWith (+) (stepReads env owned (RS rhs)) after)
  ReturnS x -> do
    (pre, x', found) <- spineS kc env owned x
    return (pre, ReturnS x', found)
  DebugWrapS t m args x -> do
    let argReads = argReadsOf env owned args
    (pre, x', bodyReads) <- spineS kc env (filter (`Map.notMember` argReads) owned) x
    return ([], DebugWrapS t m args (bindS pre x'), Map.unionWith (+) bodyReads argReads)
  CacheBodyS t ast lbl m args x -> do
    (pre, x', bodyReads) <- spineS kc env owned x
    return ([], CacheBodyS t ast lbl m args (bindS pre x'), Map.unionWith (+) bodyReads (argReadsOf env owned args))
  SerializeS ast x -> do
    (pre, x', found) <- rhsN kc env owned [] True x
    return (pre, SerializeS ast x', found)
  _ -> return ([], e, stepReads env owned (RS e))

-- | The copies of one step: for each owned local the step reads @k >= 2@
-- times, every read at a position that holds a copy or gives it to a
-- callee (at most one such), none through a local referring into it, none
-- read after the step, held by value and not cheap: a copy bound ahead of
-- the step for every read but one. The read left is the one given, or else
-- the last in evaluation order.
hoistStep :: KeptCaps -> MarkEnv -> [Int] -> [Map.Map Int Int] -> NativeExpr -> Fresh (Copies, NativeExpr)
hoistStep kc env owned later e0 = go [] e0 candidates
  where
    here = stepReads env owned (RN e0)
    candidates = [v | (v, k) <- Map.toList here, k >= 2, all (Map.notMember v) later]
    go :: Copies -> NativeExpr -> [Int] -> Fresh (Copies, NativeExpr)
    go acc e [] = return (acc, e)
    go acc e (v : vs) =
      let rs = readsOf kc v e
       in case picks (Map.findWithDefault 0 v here) rs of
            Nothing -> go acc e vs
            Just picked -> do
              k0 <- CMS.get
              CMS.put (k0 + length picked)
              let pairs = zipSame picked [k0 .. k0 + length picked - 1]
                  byOrdinal = Map.fromList pairs
                  readAt = Map.fromList [(o, x) | (o, _, x) <- rs]
                  copies = [(c, unmarked x) | (o, c) <- pairs, Just x <- [Map.lookup o readAt]]
                  e' = replaceReads kc v (\o x -> (\c -> LetVarON (readType x) c KeptRead TUnset) <$> Map.lookup o byOrdinal) e
              go (acc <> copies) e' vs
    picks k rs
      | length rs == k
      , length gives + length copies == k
      , length gives <= 1
      , all (\(_, _, x) -> heldByValue x && not (kcCheap kc (readType x))) rs =
          Just (if null gives then take (length copies - 1) copies else copies)
      | otherwise = Nothing
      where
        gives = [o | (o, HoldGive, _) <- rs]
        copies = [o | (o, HoldCopy, _) <- rs]
    heldByValue x = case x of
      LetVarON _ _ KeptRead o -> o /= TLend
      BndVarON _ _ KeptRead o -> o /= TLend
      _ -> False
    unmarked x = case x of
      LetVarON t i _ _ -> LetVarON t i KeptRead TUnset
      BndVarON t i _ _ -> BndVarON t i KeptRead TUnset
      _ -> x

readType :: NativeExpr -> TypeF
readType x = case x of
  LetVarON t _ _ _ -> t
  BndVarON t _ _ _ -> t
  _ -> typeFof x

-- | The reads of local @v@ a step makes as a whole element of a value it
-- builds or a whole argument of a call, through any number of such
-- positions, numbered in evaluation order, with how each position holds
-- it. A read anywhere else is not among them.
readsOf :: KeptCaps -> Int -> NativeExpr -> [(Int, Hold, NativeExpr)]
readsOf kc v e = reverse (snd (CMS.execState (visitReads kc v onRead e) (0, [])))
  where
    onRead :: Int -> Hold -> NativeExpr -> Visit NativeExpr
    onRead o h x = CMS.modify (\(n, acc) -> (n, (o, h, x) : acc)) >> return x

-- | Rewrite the reads 'readsOf' lists with @f@, given each one's number.
replaceReads :: KeptCaps -> Int -> (Int -> NativeExpr -> Maybe NativeExpr) -> NativeExpr -> NativeExpr
replaceReads kc v f e = CMS.evalState (visitReads kc v (\o _ x -> return (fromMaybe x (f o x))) e) (0, [])

type Visit = CMS.State (Int, [(Int, Hold, NativeExpr)])

visitReads :: KeptCaps -> Int -> (Int -> Hold -> NativeExpr -> Visit NativeExpr) -> NativeExpr -> Visit NativeExpr
visitReads kc v onRead = within
  where
    at h x
      | isRead x = do
          (o, acc) <- CMS.get
          CMS.put (o + 1, acc)
          onRead o h x
      | otherwise = within x
    isRead x = case x of
      LetVarON _ j _ _ -> j == v
      BndVarON _ j _ _ -> j == v
      _ -> False
    within x = case x of
      ReturnN y -> ReturnN <$> at HoldOther y
      AppExeN t exe args -> AppExeN t exe <$> mapM (arg exe) (indexed args)
      ListN fv ps xs -> ListN fv ps <$> mapM (at HoldCopy) xs
      TupleN fv xs -> TupleN fv <$> mapM (at HoldCopy) xs
      RecordN o fv ps kvs -> RecordN o fv ps <$> mapM (\(k, y) -> (,) k <$> at HoldCopy y) kvs
      VariantN t n i xs -> VariantN t n i <$> mapM (at HoldCopy) xs
      _ -> return x
    arg exe (j, a) = case a of
      NativeArgExpr y -> NativeArgExpr <$> at (argHold kc exe j) y
      NativeArgManifold _ -> return a

-- | How argument @j@ of a call holds what it reads: a by-value position of
-- a manifold every form takes, a callee that may take it, or neither.
argHold :: KeptCaps -> ExecutableExpressionPool -> Int -> Hold
argHold kc exe j = case appSink (kcSinks kc) exe j of
  SGive -> HoldGive
  SKeep
    | RecCallP m _ <- exe
    , Set.member j (scTakes (kcSinks kc) m FormRef) ->
        HoldCopy
  _ -> HoldOther
