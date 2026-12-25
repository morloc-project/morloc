{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Share
Description : Evaluate each named value once, where its uses need it
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A value bound by name -- a parameterless @where@ binding, a top-level constant,
a @let@ -- is evaluated at most once per evaluation of the scope that binds it,
at the nearest point every use passes through:

* a use in one arm of a conditional (or one implementation of a term) is
  served in that arm; uses in several exclusive arms are each served in their
  own arm;
* a use in the argument of @\@try@ is served there, except that a @let@ whose
  value may fail is computed outside it (EVAL-4);
* a lambda or a do-block does not delay it: a use inside one counts as a use
  where the lambda or do-block is built, so the value is computed once there
  and captured;
* a @where@ binding or top-level constant nothing uses is never evaluated;
  a @let@ nothing uses is evaluated where it is written.

A constant -- a value a definition computes without reading its parameters or
other local values ('Morloc.Frontend.Restructure.markConstants') -- is
evaluated once per command, like a top-level one: the copies of it in one
command, whichever function or recursion they came from, are one group.

Treeify expands a term at each place it is named, so the uses of one binding
are several copies of it. Here the copies of a data-typed binding (a type with
no function or suspension in it) within one evaluation of its scope are
replaced by one variable, bound at the placement point by a beta-redex
@(\\x -> region) rhs@. Beta-reduction then applies the ordinary rule for an
argument: a value is substituted, anything else is bound once
('Morloc.CodeGenerator.Value').

A @where@ binding's scope is one expansion of the definition that owns it;
a top-level constant's scope is one command. A pure @let@ is moved into the
regions its uses lie in; it is never moved above anything else, and a let
that performs an effect, a do-block's discarded statement, and a pattern
check's guard are never moved.
-}
module Morloc.Frontend.Share
  ( shareAllBindings
  , sequencing
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.Value (isLambda, isSuspension, isValue, looksUp)
import Morloc.Frontend.Namespace
import qualified Morloc.Monad as MM
import Morloc.TypeEval (headName, wireParentRoot)
import Morloc.Data.Doc (pretty, (<+>))
import Morloc.Data.Zip (indexed)

type Node = AnnoS (Indexed Type) Many Int

-- | Share the named values of each export's tree. A @\@try@ may run what a
-- tree wrote in a lambda if calls link the two trees, in any direction and
-- through any others: the lambda may be an argument or a result.
shareAllBindings :: [Node] -> MorlocMonad [Node]
shareAllBindings roots = mapM (\(i, r) -> shareBindings (Set.member i caught) r) trees
  where
    trees = indexed roots
    caught = linked (Set.fromList [i | (i, r) <- trees, catches r])
    catches r = or [True | AnnoS _ _ (IntrinsicS IntrTry _) <- allNodes r]
    linked seen
      | Set.null new = seen
      | otherwise = linked (Set.union seen new)
      where
        new = Set.fromList [i | (i, _) <- trees, Set.notMember i seen, any (links i) (Set.toList seen)]
    links i j = i `callsInto` j || j `callsInto` i
    i `callsInto` j = not (Set.disjoint (Map.findWithDefault Set.empty i called) (Map.findWithDefault Set.empty j defined))
    -- a tree's calls of what it defines itself stay in it
    called = Map.mapWithKey (\i vs -> Set.difference vs (Map.findWithDefault Set.empty i defined)) $
      Map.fromList [(i, Set.fromList [v | AnnoS _ _ (CallS v) <- allNodes r]) | (i, r) <- trees]
    defined = Map.fromList [(i, Set.fromList [v | AnnoS _ _ (VarS v _) <- allNodes r]) | (i, r) <- trees]

-- | Share the named values of one export's tree. @catches@ holds if a
-- @\@try@ may run part of it.
shareBindings :: Bool -> Node -> MorlocMonad Node
shareBindings catches root = do
  env <- shareEnv
  root' <- bottomUp env root
  -- top-level constants, and constants inside definitions: one evaluation
  -- per command. Both kinds are placed in one pass, so a group is placed
  -- before any group it uses, whichever kind each is: placed in two passes,
  -- a constant whose definition reads a named constant could be bound above
  -- that constant's binder.
  let key u = case termKey env (cafCandidate env) u of
        Just (k, t) -> Just (Left k, t)
        Nothing -> fmap (\(o, t) -> (Right o, t)) (originKey env u)
  shared <- mapRegions (placeGroups env (if catches then Delayed else Never) key) root'
  checkScope shared
  return shared

-- | Every lambda-bound variable is read under its binder: a lambda that binds
-- it, or a let (a let-bound name may be read as a parameter by then).
checkScope :: Node -> MorlocMonad ()
checkScope root = case unbound Set.empty root of
  [] -> return ()
  (EV v : _) -> MM.throwCompilerBug $
    "sharing left" <+> pretty v <+> "outside the lambda that binds it"
  where
    unbound bs (AnnoS _ _ e) = case e of
      BndS v | not (Set.member v bs) -> [v]
      LamS vs b -> unbound (Set.union bs (Set.fromList vs)) b
      LetS v e1 e2 -> unbound bs e1 <> unbound (Set.insert v bs) e2
      _ -> concat (foldExprS (\x -> [unbound bs x]) e)

data ShareEnv = ShareEnv
  { seTermOf :: Int -> Maybe Int
  , seOwner :: Map.Map Int Int
  , seMethod :: Int -> Bool
  , seOwners :: Set.Set Int
  -- ^ the terms that own at least one where-binding
  , seOrigin :: Map.Map Int Int
  -- ^ the constant an expression is a copy of, by index
  , seScope :: Scope
  }

shareEnv :: MorlocMonad ShareEnv
shareEnv = do
  GMap idmap sigmap <- MM.gets stateSignatures
  owners <- MM.gets stateWhereOwner
  origins <- MM.gets stateConstantOrigin
  scope <- MM.getGeneralScope
  let isMethod k = case Map.lookup k sigmap of
        Just (Polymorphic {}) -> True
        _ -> False
  return ShareEnv
    { seTermOf = \i -> Map.lookup i idmap
    , seOwner = owners
    , seMethod = isMethod
    , seOwners = Set.fromList (Map.elems owners)
    , seOrigin = origins
    , seScope = scope
    }

-- | Process innermost scopes first: a definition's own where-bindings at each
-- of its expansions, and each pure let.
bottomUp :: ShareEnv -> Node -> MorlocMonad Node
bottomUp env n0 = do
  AnnoS g c e <- descend n0
  case e of
    VarS v alts
      | Just d <- termOfNode env (AnnoS g c e)
      , Set.member d (seOwners env) ->
          AnnoS g c . VarS v <$> traverse (mapRegionOf (inSuspension (placeGroups env InTry (termKey env (ownedBy env d))))) alts
    LetS v e1 e2 -> sinkLet (AnnoS g c (LetS v e1 e2))
    _ -> return (AnnoS g c e)
  where
    descend (AnnoS g c e) = AnnoS g c <$> mapExprSM (bottomUp env) e

-- | The regions of an export root: the body of each implementation, under
-- the command's own parameters.
mapRegions :: (Node -> MorlocMonad Node) -> Node -> MorlocMonad Node
mapRegions f (AnnoS g c (VarS v alts)) = AnnoS g c . VarS v <$> traverse (mapRegionOf f) alts
mapRegions f n = mapRegionOf f n

-- | Apply to the region under a definition's own parameters. A lambda the
-- body returns is not a parameter list: a value it captures is computed once
-- per call of the definition.
mapRegionOf :: (Node -> MorlocMonad Node) -> Node -> MorlocMonad Node
mapRegionOf f (AnnoS g c (LamS vs body)) = AnnoS g c . LamS vs <$> f body
mapRegionOf f n = f n

-- | Apply to the body of the suspension a definition returns, which its
-- @where@ bindings are part of (EFF-14).
inSuspension :: (Node -> MorlocMonad Node) -> Node -> MorlocMonad Node
inSuspension f (AnnoS g c (DoBlockS body)) = AnnoS g c . DoBlockS <$> f body
inSuspension f n = f n

-- | The term a variable node is a copy of, by its concrete index: an
-- implementation's root keeps the index of the use it was expanded at as its
-- general index.
termOfNode :: ShareEnv -> Node -> Maybe Int
termOfNode env (AnnoS _ ci (VarS _ _)) = seTermOf env ci
termOfNode _ _ = Nothing

-- | A where-bound term owned by term @d@.
ownedBy :: ShareEnv -> Int -> EVar -> Int -> Bool
ownedBy env d _ k = Map.lookup k (seOwner env) == Just d

-- | A top-level term that is not a class method. Local names are renamed
-- with a backtick, which no top-level name contains.
cafCandidate :: ShareEnv -> EVar -> Int -> Bool
cafCandidate env (EV v) k = not (T.any (== '`') v) && not (seMethod env k)

-- | The group of a copy of an eligible term: the term and its type.
termKey :: ShareEnv -> (EVar -> Int -> Bool) -> Node -> Maybe (Int, Type)
termKey env eligible u@(AnnoS (Idx _ t) _ (VarS v alts))
  | Just k <- termOfNode env u
  , eligible v k
  , isData t || (isFunctionValued t && any (not . isValue) alts)
  , not (null alts)
  , all (not . isLambda) alts =
      Just (k, t)
termKey _ _ _ = Nothing

-- | The group of a copy of a constant a definition computes: the constant
-- and its type (a definition used at two types computes two values).
originKey :: ShareEnv -> Node -> Maybe (Int, Type)
originKey env u@(AnnoS (Idx gi t) ci e)
  | Just o <- Map.lookup ci (seOrigin env) <|> Map.lookup gi (seOrigin env)
  , notTerm e
  , isData t || (isFunctionValued t && not (isValue u))
  , not (isLambda u) =
      Just (o, t)
  where
    notTerm (VarS _ _) = False
    notTerm _ = True
originKey _ _ = Nothing

-- | Share every group of a region, users of a binding before the binding
-- they use, so a binding's uses inside another's right-hand side are seen
-- after that right-hand side has been reduced to one copy. The groups may be
-- of several kinds (named constants and the constants definitions compute),
-- told apart by their keys.
--
-- A copy is a node its group key names. An index does not identify a copy:
-- a term's implementation root carries the index of the use it was expanded
-- at, and a coercion wraps a use under the use's index.
placeGroups :: Ord k => ShareEnv -> Kept -> (Node -> Maybe k) -> Node -> MorlocMonad Node
placeGroups env keptFor groupOf region
  | Map.null firstCopy = return region
  | otherwise = foldM placeGroup region order
  where
    isUse k u = groupOf u == Just k
    -- the groups used inside a group's right-hand side (every copy of a group
    -- is the same expression)
    firstCopy = Map.fromListWith (\_ a -> a) [(k, u) | u <- allNodes region, Just k <- [groupOf u]]
    inner k = case Map.lookup k firstCopy of
      Just (AnnoS _ _ e) -> Set.fromList [k' | c <- childrenOf e, u <- allNodes c, Just k' <- [groupOf u]]
      Nothing -> Set.empty
    keys = Map.keys firstCopy
    innerOf = Map.fromList [(k, inner k) | k <- keys]
    order = topo keys
    -- a group is placed once no unplaced group uses it; groups that use
    -- each other (copies that differ, as a recursive constant's can) have no
    -- order that scopes both, so they are left unshared
    topo [] = []
    topo ks = case [k | k <- ks, not (any (\k' -> k' /= k && Set.member k (Map.findWithDefault Set.empty k' innerOf)) ks)] of
      [] -> []
      ready -> ready ++ topo (filter (`notElem` ready) ks)
    placeGroup r k = placeAt AllRegions sequenced (isUse k) (bindCopies k) r
    -- bind the copies under @node@ to one fresh variable
    bindCopies k node@(AnnoS (Idx gi tNode) ci _) =
      case copiesUnder k node of
        [] -> return node
        cs@(rhs0@(AnnoS (Idx gr tx) cr er) : _)
          -- a recursive call in a copy must stay under the term it calls
          | any (escapes node) cs -> return node
          -- where the outcome has no form to be kept in, each use computes it
          | late, not (keepable tx) -> return node
          | otherwise -> do
              x <- freshName rhs0
              let xT = if late then AppT (VarT BT.tryVar) [TyA (VarT BT.str), TyA tx] else tx
                  readAt = if late then raiseKept x xT else bndFor x
              node' <- replaceNodesM (isUse k) readAt node
              -- the binding keeps the placement node's index, which is the
              -- copy's own when the group is placed at its copy, so the
              -- right-hand side takes a fresh one
              gr' <- plainIndex gr
              let rhs1 = AnnoS (Idx gr' tx) cr er
              rhs <- if late then attempt xT rhs1 else return rhs1
              gBody <- plainIndex gi
              cBody <- plainIndex ci
              gLam <- plainIndex gi
              cLam <- plainIndex ci
              let body = case node' of AnnoS (Idx _ t') _ e' -> AnnoS (Idx gBody t') cBody e'
                  lam = AnnoS (Idx gLam (FunT [xT] tNode)) cLam (LamS [x] body)
              return (AnnoS (Idx gi tNode) ci (AppS lam [rhs]))
          where
            late = mayFail rhs0 && readsLate keptFor (isUse k) node
    -- a Table is held by no other value, and without a pool a function is not
    keepable t
      | isData t = maybe True (not . BT.isTableVar) (headName (wireParentRoot (seScope env) (type2typeu t)))
      | otherwise = any callsSource (allNodes region)
    copiesUnder k n = [u | u <- allNodes n, isUse k u]
    bndFor x (AnnoS (Idx gu tu) cu _) = do
      gu' <- plainIndex gu
      cu' <- plainIndex cu
      return (AnnoS (Idx gu' tu) cu' (BndS x))
    -- the term a copy calls back to lies strictly below the placement point
    escapes node copy =
      let targets = Set.difference (callNames copy) (varNames copy)
       in not (Set.null targets) && not (Set.null (Set.intersection targets (varNames' node)))
    callNames n = Set.fromList [v | AnnoS _ _ (CallS v) <- allNodes n]
    varNames n = Set.fromList [v | AnnoS _ _ (VarS v _) <- allNodes n]
    varNames' (AnnoS _ _ e) = Set.unions (map varNames (childrenOf e))

-- | Which uses a group's failure is kept for ('readsLate').
data Kept
  = Never
  | InTry
  -- ^ those in the argument of a @\@try@: the binding is evaluated where a
  -- lambda that reads it is built (EVAL-4)
  | Delayed
  -- ^ those in a @\@try@, a lambda or a suspension: the program wrote the
  -- expression there, and a @\@try@ may run it

-- | Whether a value bound at a node may be read only where the node may not get to,
-- and at least once in a place @Kept@ names: evaluated at the node, its failure
-- would escape a @\@try@ that runs that place.
readsLate :: Kept -> (Node -> Bool) -> Node -> Bool
readsLate keptFor isUse node = under node && not (certain node)
  where
    has n = any isUse (allNodes n)
    under n@(AnnoS _ _ e) = not (isUse n) && case (keptFor, e) of
      (Never, _) -> False
      (_, IntrinsicS IntrTry xs) -> any has xs
      (Delayed, LamS _ b) -> has b
      (Delayed, DoBlockS b) -> has b
      _ -> any under (childrenOf e)
    certain n@(AnnoS _ _ e)
      | isUse n = True
      | otherwise = case e of
          LamS _ _ -> False
          DoBlockS _ -> False
          IntrinsicS IntrTry _ -> False
          IfS c _ _ -> certain c
          -- what follows an effect is not reached if the effect fails, and
          -- the effect happens first
          LetS w r _ | sequencing w || not (isPure r) -> certain r
          -- one implementation is chosen later
          VarS _ alts -> not (null alts) && all certain alts
          -- a partial application does not run the body
          AppS (AnnoS _ _ (LamS vs b)) xs -> any certain xs || (length xs >= length vs && certain b)
          _ -> any certain (childrenOf e)

callsSource :: Node -> Bool
callsSource (AnnoS _ _ (ExeS _)) = True
callsSource _ = False

-- | The outcome of a computation, as the @\@Try@ of the given type.
attempt :: Type -> Node -> MorlocMonad Node
attempt tryT x@(AnnoS (Idx gi _) ci _) = do
  gi' <- plainIndex gi
  ci' <- plainIndex ci
  return (AnnoS (Idx gi' tryT) ci' (IntrinsicS IntrTry [x]))

-- | A use of a value whose outcome is kept in a variable: the value, or the
-- failure raised again.
raiseKept :: EVar -> Type -> Node -> MorlocMonad Node
raiseKept v tryT (AnnoS (Idx gu tu) cu _) = do
  let at t e = (\i c -> AnnoS (Idx i t) c e) <$> plainIndex gu <*> plainIndex cu
      kept = at tryT (BndS v)
      str = VarT BT.str
      field ctor t = do
        subject <- kept
        name <- at str (StrS ctor)
        i <- plainIndex gu
        zero <- at (VarT BT.int) (IntS i 0)
        at t (IntrinsicS IntrCtorField [subject, name, zero])
  subject <- kept
  okName <- at str (StrS BT.tryOkCtor)
  isOk <- at (VarT BT.bool) (IntrinsicS IntrTagTest [subject, okName])
  value <- field BT.tryOkCtor tu
  message <- field BT.tryErrCtor str
  failure <- at (VarT BT.bool) (IntrinsicS IntrThrow [message])
  ok <- at (VarT BT.bool) (LogS True)
  guard' <- at (VarT BT.bool) (IfS isOk ok failure)
  w <- (\k -> EV (BT.doDiscardPrefix <> "kept_" <> T.pack (show k))) <$> MM.getCounter
  at tu (LetS w guard' value)

-- | A pure let: moved into the exclusive regions its uses lie in, but never
-- past an effect: it stays ordered with the statements of its do-block. A let
-- nothing uses stays where it is.
sinkLet :: Node -> MorlocMonad Node
sinkLet n@(AnnoS _ _ (LetS v e1 e2))
  | sequencing v || not (isPure e1) = return n
  -- a let nothing reads still runs where it is written: the function it
  -- calls may act in ways no type records
  | not (any isUse (allNodes e2)) = return n
  -- evaluating a value does nothing, so where it is bound does not matter
  | isValue e1 = return n
  -- a function is built where it is written, like a term whose
  -- implementations are functions
  | isFunctionValued (nodeType e1) = return n
  -- moving it without reaching a region would not change when it runs
  | not (reachesRegion enters sequenced isUse e2) = return n
  | otherwise = placeAt enters sequenced isUse bindHere e2
  where
    -- the work in a @try may fail, though the @try does not
    enters
      | mayFail e1 = NoRegion
      | any isTry (allNodes e1) = TryBodies
      | otherwise = AllRegions
    isTry (AnnoS _ _ (IntrinsicS IntrTry _)) = True
    isTry _ = False
    isUse (AnnoS _ _ (LetBndS v')) = v' == v
    isUse _ = False
    -- each region served gets its own copy of the right-hand side
    bindHere r@(AnnoS (Idx gi t) ci _) = do
      e1' <- reindex e1
      gi' <- plainIndex gi
      ci' <- plainIndex ci
      return (AnnoS (Idx gi' t) ci' (LetS v e1' r))
sinkLet n = return n

-- | The exclusive regions a let may be moved into. The body of a @try runs
-- whenever the @try does; an arm of a conditional may not run.
data Enters = NoRegion | TryBodies | AllRegions
  deriving (Eq)

-- | A let that orders an effect: nothing is placed past it.
sequenced :: Node -> Bool
sequenced (AnnoS _ _ (LetS w r _)) = sequencing w || not (isPure r)
sequenced _ = False

-- | A do-block's discarded statement and a pattern check's guard bind a name
-- nothing reads; they are evaluated for their effect or their throw.
sequencing :: EVar -> Bool
sequencing (EV v) = T.isPrefixOf BT.doDiscardPrefix v || T.isPrefixOf BT.doGuardPrefix v

-- | No effect is performed evaluating it (forces under a lambda or a
-- do-block are performed when those are run, not here).
isPure :: Node -> Bool
isPure (AnnoS _ _ e) = case e of
  EvalS _ -> False
  LamS _ _ -> True
  DoBlockS _ -> True
  _ -> all isPure (childrenOf e)

-- | Place a binding for the uses (@isUse@) below @node@ at the nearest point
-- they all pass through, per exclusive region, and not below a node @stop@
-- holds for; @bind@ builds the binding at a placement point. A let @stop@
-- holds for is entered where only its right-hand side has uses and they lie
-- in a region there: that side is evaluated first, so nothing is passed.
-- @enters@ says which regions are entered: a let that may fail does so where
-- it is written (EVAL-4).
placeAt :: Enters -> (Node -> Bool) -> (Node -> Bool) -> (Node -> MorlocMonad Node) -> Node -> MorlocMonad Node
placeAt enters stop isUse bind = place
  where
    has n = any isUse (allNodes n)
    place n@(AnnoS g c e)
      | isUse n = bind n
      | stop n = case e of
          LetS v r b | not (has b), reachesRegion enters stop isUse r -> do
            r' <- place r
            return (AnnoS g c (LetS v r' b))
          _ -> bind n
      | otherwise = case e of
          LamS _ _ -> bind n
          DoBlockS _ -> bind n
          -- building a suspension runs nothing; its body runs when forced
          AppS _ _ | isSuspension (nodeType n) -> bind n
          -- an applied lambda binds its parameters and runs its body now
          AppS lam@(AnnoS gl cl (LamS vs body)) args
            | not (any has args) -> do
                body' <- place body
                return (AnnoS g c (AppS (AnnoS gl cl (LamS vs body')) args))
            | [_] <- filter has args, not (has body) ->
                AnnoS g c . AppS lam <$> mapM (\x -> if has x then place x else return x) args
            | otherwise -> bind n
          AppS f _ | has f -> bind n
          IfS cond th el
            | enters /= AllRegions || has cond -> bind n
            | otherwise -> do
                th' <- if has th then place th else return th
                el' <- if has el then place el else return el
                return (AnnoS g c (IfS cond th' el'))
          -- a term whose implementations are functions is built where it
          -- is named, like a lambda; data implementations are exclusive
          -- regions
          VarS _ alts
            | any isLambda alts -> bind n
          VarS v alts -> AnnoS g c . VarS v <$> traverse (\a -> if has a then place a else return a) alts
          IntrinsicS IntrTry _ | enters == NoRegion -> bind n
          IntrinsicS IntrTry [arg] -> do
            arg' <- placeTry arg
            return (AnnoS g c (IntrinsicS IntrTry [arg']))
          _ -> case filter has (childrenOf e) of
            [_] -> AnnoS g c <$> mapExprSM (\x -> if has x then place x else return x) e
            _ -> bind n
    -- @try runs its argument once, now: a do-block directly under it is a
    -- region, not a delay
    placeTry a@(AnnoS g c (DoBlockS body))
      | has body = AnnoS g c . DoBlockS <$> place body
      | otherwise = return a
    placeTry a = place a

-- | Whether evaluating an expression may fail.
mayFail :: Node -> Bool
mayFail x@(AnnoS _ _ e)
      | isValue x = False
      | otherwise = case e of
          TupS xs -> any mayFail xs
          LstS xs -> any mayFail xs
          NamS rs -> any (mayFail . snd) rs
          ConS _ _ _ xs -> any mayFail xs
          CoerceS _ y -> mayFail y
          PatS _ _ _ app -> looksUp app || any mayFail app
          IfS a b c -> any mayFail [a, b, c]
          LetS _ a b -> mayFail a || mayFail b
          IntrinsicS IntrTry _ -> False
          -- a match reads a part once its test has passed
          IntrinsicS intr xs | intr `elem` [IntrTagTest, IntrCtorField, IntrListElem] -> any mayFail xs
          VarS _ alts -> any mayFail alts
          _ -> True

-- | Whether 'placeAt' with the same @enters@, @stop@ and @isUse@ would place anything
-- inside an exclusive region (a conditional arm, one implementation of a
-- data term, the argument of @try).
reachesRegion :: Enters -> (Node -> Bool) -> (Node -> Bool) -> Node -> Bool
reachesRegion enters stop isUse = go
  where
    has n = any isUse (allNodes n)
    go n@(AnnoS _ _ e)
      | isUse n = False
      | stop n = case e of
          LetS _ r b -> not (has b) && go r
          _ -> False
      | otherwise = case e of
          LamS _ _ -> False
          DoBlockS _ -> False
          AppS _ _ | isSuspension (nodeType n) -> False
          AppS (AnnoS _ _ (LamS _ body)) args
            | not (any has args) -> go body
            | [x] <- filter has args, not (has body) -> go x
            | otherwise -> False
          AppS f _ | has f -> False
          IfS cond _ _ -> enters == AllRegions && not (has cond)
          VarS _ alts -> not (any isLambda alts)
          IntrinsicS IntrTry [_] -> enters /= NoRegion
          _ -> case filter has (childrenOf e) of
            [x] -> go x
            _ -> False

-------------------------------------------------------------------------------
-- Tree utilities

childrenOf :: ExprS (Indexed Type) Many Int -> [Node]
childrenOf e = foldExprS (: []) e

allNodes :: Node -> [Node]
allNodes n@(AnnoS _ _ e) = n : concatMap allNodes (childrenOf e)

replaceNodesM :: (Node -> Bool) -> (Node -> MorlocMonad Node) -> Node -> MorlocMonad Node
replaceNodesM p f n@(AnnoS g c e)
  | p n = f n
  | otherwise = AnnoS g c <$> mapExprSM (replaceNodesM p f) e

nodeType :: Node -> Type
nodeType (AnnoS (Idx _ t) _ _) = t


-- | A function type; one built by a computation is shared like data.
isFunctionValued :: Type -> Bool
isFunctionValued (FunT _ _) = True
isFunctionValued _ = False

-- | A type with no function or suspension anywhere in it.
isData :: Type -> Bool
isData t = case t of
  FunT _ _ -> False
  EffectT _ _ -> False
  UnkT _ -> False
  AppT h ts -> all isData (h : tyArgs ts)
  NamT _ _ ps rs -> all isData (tyArgs ps) && all (isData . snd) rs
  OptionalT x -> isData x
  _ -> True

freshName :: Node -> MorlocMonad EVar
freshName (AnnoS _ _ (VarS v _)) = do
  k <- MM.getCounter
  return (EV (unEVar v <> "`s" <> T.pack (show k)))
freshName _ = do
  k <- MM.getCounter
  return (EV ("shared`s" <> T.pack (show k)))

-- | A fresh index carrying @parent@'s state except its export membership: a
-- node introduced here is not a command.
plainIndex :: Int -> MorlocMonad Int
plainIndex parent = do
  i <- newIndex parent
  MM.modify' (\s -> s {stateExports = filter (/= i) (stateExports s)})
  return i

-- | A copy of a subtree with fresh indices, for a right-hand side served in
-- more than one region.
reindex :: Node -> MorlocMonad Node
reindex (AnnoS (Idx gi t) ci e) = do
  gi' <- newIndex gi
  ci' <- newIndex ci
  AnnoS (Idx gi' t) ci' <$> mapExprSM reindex e
