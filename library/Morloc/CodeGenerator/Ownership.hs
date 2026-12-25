{- |
Module      : Morloc.CodeGenerator.Ownership
Description : Which values a pool's generated code borrows, shares or takes

The ownership decisions a member makes for a whole pool and for each
manifold, computed once from the IR (model/compiler/codegen/ownership.md).
A member supplies only what differs between languages ('OwnCaps') and
renders from the plans.
-}
module Morloc.CodeGenerator.Ownership
  ( OwnCaps (..)
  , PoolPlan (..)
  , ManifoldSig (..)
  , sigOf
  , manifoldSigs
  , byValueOf
  , twoFormOf
  , keptAlwaysOf
  , lentOf
  , lentResults
  , byValueMap
  , LentResult (..)
  , CondLet (..)
  , condKey
  , plannedCondKey
  , freshBase
  , condLetsIn
  , SegmentLets (..)
  , settleLets
  , SegmentPlan
  , spPool
  , segmentPlan
  , ArmLend (..)
  , armLend
  , condLendOf
  , condParts
  , lendingLets
  , armValue
  , unrenderedArm
  , leafLends
  , leafLendsIn
  , lentLoopOf
  , emptyPoolPlan
  , byValueIndices
  , lendable
  , planPool
  , letValue
  , ManifoldPlan (..)
  , planSerialManifold
  , loopCarriedIdsSM
  , planNativeManifold
  , planNativeManifoldWith
  , borrowedIn
  , letMode
  , readsInPlace
  , armRelease
  , unchangedSlot
  , changedSlots
  , LetPlan (..)
  , letPlan
  , nativeLets
  , FieldTakes (..)
  , takeMembers
  , BindCaps (..)
  , RefModel (..)
  , ManifoldBinding (..)
  , letBinding
  ) where

import Morloc.Data.Zip (indexed)
import GHC.Stack (callStack)
import Morloc.Data.Doc (pretty, render, (<+>))
import qualified Morloc.Data.Text as MT
import Morloc.Monad (compilerBugMsg)
import Data.Foldable (asum, toList)
import qualified Data.Map.Lazy as LazyMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Morloc.CodeGenerator.Grammars.Translator.Imperative
  ( RNode (..)
  , rnodeChildren
  , freshIndexAfter
  , rnodeLet
  , rnodeNames
  , rnodeBinds
  , ProjectionTakes (..)
  , projectionTakes
  , getterOfVar
  , ptFinalTakes
  , consumedParams
  , loopBorrowLocalsExcept
  , ownedPartLets
  , usesIndex
  , nativeManifoldsUnder
  )
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.LetBind (Enclosing (..), enclosedLets, ownLets)
import Morloc.CodeGenerator.Projection
import Morloc.CodeGenerator.SegmentShape (Segment, segmentBody, segmentKey)
import Morloc.CodeGenerator.Grammars.Common (capturesNothing, foldFnPositions)

-- | What a language's representation decides about ownership.
data OwnCaps = OwnCaps
  { ocCheap :: TypeF -> Bool
  -- ^ a type whose copy costs nothing
  , ocTagAfterTake :: Bool
  -- ^ whether a tag test may read a value after a field was taken from it
  , ocFieldsAfterTake :: Bool -> TypeF -> [Either Int MT.Text] -> Bool
  -- ^ whether, of a tuple or record of this type that a let binds (or a
  -- parameter), a getter of another field may read it after this field was
  -- taken (OWN-5)
  , ocLends :: NativeExpr -> Bool
  -- ^ whether a part of a value, as this projection reads it, has a value of
  -- its own type in memory to lend a reference to (OWN-6)
  , ocSharedTakes :: Bool
  -- ^ whether a field may be taken out of a `data` arm whatever built it,
  -- the arm's own count of holders deciding at run time (CPP-6, EVAL-7)
  , ocTakesElems :: Bool
  -- ^ whether an element can be taken out of a list the frame owns while
  -- another part of the list is lent (OWN-5); where it cannot, the element
  -- is lent too
  , ocGivesToSources :: Bool
  -- ^ whether a sourced function may take an argument it is given whole,
  -- and a closure may be given its argument, so that a parameter passed
  -- whole to a sourced call, and a closure's bound parameter, have a
  -- by-value form (OWN-7, CPP-1)
  }

-- | Whether a projection may be borrowed rather than copied (OWN-6).
lendable :: OwnCaps -> NativeExpr -> Bool
lendable caps e = not (ocCheap caps (typeFof e)) && ocLends caps e

-- | What the plan says of one native manifold's signature.
data ManifoldSig = ManifoldSig
  { msByValue :: Maybe (Set.Set Int)
  -- ^ of a fully applied native manifold, the parameter positions it takes
  -- by value (OWN-7); also a fold's step and combine the fold alone calls
  -- (COPY-7)
  , msTwoForm :: Set.Set Int
  -- ^ the positions of the parameters it keeps, or keeps a part of, on
  -- some evaluations but takes by reference: a member may give it a second
  -- form taking them by value, for a call that may move every one of them
  -- (OWN-7); of a closure, only bound parameters
  , msKeptAlways :: Set.Set Int
  -- ^ the positions of 'msTwoForm' its body keeps whole on every
  -- evaluation, so the by-value form drops none of them (OWN-7)
  , msLent :: Maybe LentResult
  -- ^ a result its by-reference form returns lent from a parameter or
  -- owned (OWN-8)
  }
  deriving (Show, Eq)

noSig :: ManifoldSig
noSig = ManifoldSig Nothing Set.empty Set.empty Nothing

-- | The signature of manifold @m@.
sigOf :: PoolPlan -> Int -> ManifoldSig
sigOf pp m = Map.findWithDefault noSig m (ppSigs pp)

-- | The signatures of the manifolds the four maps name: by-value positions,
-- positions only a second form takes, those kept always, and lent results.
manifoldSigs :: Map.Map Int (Set.Set Int) -> Map.Map Int (Set.Set Int) -> Map.Map Int (Set.Set Int) -> Map.Map Int LentResult -> Map.Map Int ManifoldSig
manifoldSigs byValue twoForm keptAlways lent =
  Map.fromList
    [ (m, ManifoldSig (Map.lookup m byValue) (at twoForm) (at keptAlways) (Map.lookup m lent))
    | m <- Set.toList (Set.unions [Map.keysSet byValue, Map.keysSet twoForm, Map.keysSet keptAlways, Map.keysSet lent])
    , let at xs = Map.findWithDefault Set.empty m xs
    ]

byValueOf, twoFormOf, keptAlwaysOf :: PoolPlan -> Int -> Set.Set Int
byValueOf pp = fromMaybe Set.empty . msByValue . sigOf pp
twoFormOf pp = msTwoForm . sigOf pp
keptAlwaysOf pp = msKeptAlways . sigOf pp

lentOf :: PoolPlan -> Int -> Maybe LentResult
lentOf pp = msLent . sigOf pp

-- | Every manifold's lent result (OWN-8).
lentResults :: PoolPlan -> [(Int, LentResult)]
lentResults pp = [(m, lr) | (m, ManifoldSig {msLent = Just lr}) <- Map.toList (ppSigs pp)]

-- | The by-value positions of every fully applied manifold the plan names.
byValueMap :: PoolPlan -> Map.Map Int (Set.Set Int)
byValueMap pp = Map.mapMaybe msByValue (ppSigs pp)

-- | The decisions that span a pool's manifolds.
data PoolPlan = PoolPlan
  { ppSigs :: Map.Map Int ManifoldSig
  -- ^ how each native manifold takes its parameters and returns its result
  , ppSegments :: Map.Map (Int, Bool) SegmentLets
  -- ^ the let decisions of each segment, by its name ('segmentKey')
  , ppFresh :: Maybe Int
  -- ^ one more than every variable index of the planned segments, the first
  -- index a let added to a segment may take; Nothing in a plan built from
  -- no segments
  }

-- | The let decisions of one segment, by let index: a 'Segment' binds each
-- index once.
data SegmentLets = SegmentLets
  { sgTakes :: Set.Set Int
  -- ^ the lets whose payload projection takes the payload (OWN-5)
  , sgReleases :: Set.Set Int
  -- ^ the takes of a constructor field after which nothing names the value,
  -- which release its arm (CPP-6)
  , sgLentLets :: Map.Map Int (Int, Set.Set Int)
  -- ^ the lets bound to a call of a manifold with a lent result that read
  -- the result where it lies, each with the manifold called and the
  -- caller's locals the result may be lent from (OWN-8)
  , sgCondLets :: Map.Map Int CondLet
  -- ^ the lets bound to a conditional that may choose a part of a live
  -- local, read where it lies (OWN-10)
  }

instance Semigroup SegmentLets where
  SegmentLets a b c d <> SegmentLets a' b' c' d' = SegmentLets (a <> a') (b <> b') (c <> c') (d <> d')

instance Monoid SegmentLets where
  mempty = SegmentLets Set.empty Set.empty Map.empty Map.empty

-- | A segment's let decisions (OWN-5, OWN-10, CPP-6): its takes less the
-- dropped ones, the releases 'ptReleases' derives from those and the lets
-- read in place, and the lets read in place.
settleLets :: ProjectionTakes -> Set.Set Int -> Map.Map Int (Int, Set.Set Int) -> Map.Map Int CondLet -> SegmentLets
settleLets pt dropped lentLets condLets =
  SegmentLets
    { sgTakes = ptFinalTakes pt rs `Set.difference` dropped
    , sgReleases = rs
    , sgLentLets = lentLets
    , sgCondLets = condLets
    }
  where
    rs = ptReleases pt dropped (Map.map snd lentLets <> Map.map clSources condLets)

-- | The plan of one segment: its pool's plan, its own let decisions, and
-- the lets of a part the lent results of its native manifolds may lend
-- (OWN-10). Only 'segmentPlan' builds one.
data SegmentPlan = SegmentPlan
  { spPool :: PoolPlan
  , spLets :: SegmentLets
  , spLentParts :: Set.Set Int
  }

-- | The plan of a segment under its pool's plan.
segmentPlan :: PoolPlan -> Segment -> SegmentPlan
segmentPlan pp seg =
  SegmentPlan
    { spPool = pp
    , spLets = Map.findWithDefault mempty (segmentKey seg) (ppSegments pp)
    , spLentParts = Set.unions [lrParts lr | m <- nubOrd [m | NativeManifoldM m _ _ _ _ <- nativeManifoldsUnder (RSM (segmentBody seg))], Just lr <- [lentOf pp m]]
    }

-- | A let bound to a conditional read where it lies (OWN-10): the locals an
-- arm may lend from, the let's type, the keys ('condKey') of the
-- conditionals whose value is the let's, the locals an arm may lend, and
-- the lets of a part an arm lends.
data CondLet = CondLet
  { clSources :: Set.Set Int
  , clType :: TypeF
  , clIfs :: Set.Set (Set.Set Int)
  , clLeaves :: Set.Set Int
  , clParts :: Set.Set Int
  }
  deriving (Eq, Show)

-- | The lets a conditional binds, nested manifolds aside: the conditionals
-- of an 'CondLet' are named by them, since each binds once in its manifold.
condKey :: NativeExpr -> Set.Set Int
condKey e = go (RN e)
  where
    go n = case n of
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      _ -> maybe Set.empty (\(i, _, _) -> Set.singleton i) (rnodeLet n) <> foldMap go (rnodeChildren n)

-- | The key of a conditional as its pool's plan has it: 'condKey' without
-- the lets added to the segment after planning, which take indices of at
-- least 'ppFresh'.
plannedCondKey :: PoolPlan -> NativeExpr -> Set.Set Int
plannedCondKey pp = maybe id (\k -> Set.filter (< k)) (ppFresh pp) . condKey

-- | The first index a let added to a segment after planning may take.
freshBase :: PoolPlan -> Int
freshBase = fromMaybe 0 . ppFresh

-- | How an arm of a conditional whose value is lent or owned lends the
-- local it reads (OWN-8, OWN-10): a reference it holds, or the whole of a
-- local it holds as a value, read where it lies.
data ArmLend = LendsRef | LendsPlace
  deriving (Eq, Show)

-- | The lend of an arm whose value is @e@, given what its conditional
-- lends and whether a value of a type is not worth lending: a leaf read as
-- a reference is lent as it is held, and a whole source read where it lies
-- is lent in place, unless the conditional is also a manifold's result,
-- which a local of the manifold would not outlive.
armLend :: (TypeF -> Bool) -> CondLend -> NativeExpr -> Maybe ArmLend
armLend cheap cd e = case e of
  LetVarON t v _ o -> pick t v o
  BndVarON t v _ o -> pick t v o
  _ -> Nothing
  where
    pick t v o
      | Set.member v (cdLeaves cd), o == TLend = Just LendsRef
      | Set.null (cdResultLeaves cd)
      , Set.member v (cdPlaces cd)
      , o == TKeep
      , not (cheap t) =
          Just LendsPlace
      | otherwise = Nothing

-- | The value of an arm, past the lets before it.
-- | The compiler bug of an arm of a conditional lent or owned (OWN-10)
-- whose own lent conditional is not rendered lent.
unrenderedArm :: NativeExpr -> a
unrenderedArm ifE = error (MT.unpack (render (compilerBugMsg callStack (pretty (MT.pack "OWN-10: an arm of the conditional over lets") <+> pretty (Set.toList (condKey ifE)) <+> pretty (MT.pack "is a conditional lent or owned, but it is not rendered lent")))))

armValue :: NativeExpr -> NativeExpr
armValue e = case e of
  NativeLetBN i _ r@IfN {} (LetVarON _ j _ _) | i == j -> armValue r
  NativeLetBN _ _ _ b -> armValue b
  _ -> e

-- | Whether a base leaf @e@ of a loop returns its value lent (OWN-8): it
-- reads, as a reference, a local the plan says the loop may return lent.
leafLends :: LentResult -> NativeExpr -> Bool
leafLends = leafLendsIn . lrLeaves

-- | Whether a leaf is a read lent from one of @leaves@.
leafLendsIn :: Set.Set Int -> NativeExpr -> Bool
leafLendsIn leaves e = case e of
  LetVarON _ v _ TLend -> Set.member v leaves
  BndVarON _ v _ TLend -> Set.member v leaves
  _ -> False

-- | The lent shape of a loop over @ids@ that is the body of manifold @m@
-- (OWN-8).
lentLoopOf :: PoolPlan -> Int -> [Int] -> Maybe LentLoop
lentLoopOf pp m ids = case lentOf pp m of
  Just lr | Set.null (lrIfs lr), lrSlots lr == ids -> Just (LentLoop m (lrLeaves lr))
  _ -> Nothing

-- | What a conditional whose value is lent or owned lends (OWN-8, OWN-10).
condLendOf :: NativeExpr -> Maybe CondLend
condLendOf e = case e of
  IfNC _ (CondLent cd) _ _ _ -> Just cd
  _ -> Nothing

-- | The lets of a segment of a part a conditional may lend (OWN-10): a
-- conditional let's, or the lent result's of a native manifold in it.
condParts :: SegmentPlan -> Set.Set Int
condParts sp = Set.unions (spLentParts sp : map clParts (condLetsIn sp))

-- | The lets of a segment a lent result or a conditional's value may lend
-- from or lend a part of, and the lets that hold such a value (OWN-8,
-- OWN-10).
lendingLets :: SegmentPlan -> Set.Set Int
lendingLets sp =
  Set.unions
    [ condParts sp
    , Map.keysSet (sgCondLets lets)
    , Map.keysSet (sgLentLets lets)
    , Set.unions (map clSources (Map.elems (sgCondLets lets)))
    , Set.unions (map snd (Map.elems (sgLentLets lets)))
    ]
  where
    lets = spLets sp

-- | The conditional lets of a segment.
condLetsIn :: SegmentPlan -> [CondLet]
condLetsIn = Map.elems . sgCondLets . spLets

-- | How a manifold's by-reference form returns a lent result (OWN-8): the
-- positions and indices of the parameters it may lend from, the result's type,
-- the carried slots of the loop its body is, and the locals of that loop a
-- base leaf may return lent ('lentLeaves'). A body that is a conditional
-- instead has no slots, and the keys ('condKey') of the conditionals whose
-- value is the result, the locals an arm may return lent, and the lets of a
-- part an arm lends ('condTree').
data LentResult = LentResult
  { lrParams :: [(Int, Int)]
  , lrType :: TypeF
  , lrSlots :: [Int]
  , lrLeaves :: Set.Set Int
  , lrIfs :: Set.Set (Set.Set Int)
  , lrParts :: Set.Set Int
  }
  deriving (Eq, Show)

emptyPoolPlan :: PoolPlan
emptyPoolPlan = PoolPlan {ppSigs = Map.empty, ppSegments = Map.empty, ppFresh = Nothing}

planPool :: OwnCaps -> [Segment] -> PoolPlan
planPool caps segs =
  PoolPlan
    { ppSigs = manifoldSigs byValue twoForm keptAlways lent
    , ppSegments = Map.fromList [(segmentKey seg, segmentLets seg) | seg <- segs]
    , ppFresh = Just (maximum (0 : map (freshIndexAfter . RSM) sms))
    }
  where
    -- OWN-8: a fully applied manifold, never a function value, whose body is
    -- a tail loop with one parameter it may keep (OWN-7) that some base leaf
    -- returns as it is or a part of, through the loop's unchanged slot.
    lent = Map.fromList (loopLent <> condLent)
    -- OWN-8: a body that is a conditional whose arms are parameters it may
    -- keep, parts of them, or values of their own.
    condLent =
      [ (m, LentResult ps rt [] (clLeaves cl) (clIfs cl) (clParts cl))
      | NativeManifold m _ form@(ManifoldFull _) body <- natives
      , not (Set.member m asValues)
      , not (Set.member m selfCalled)
      , Nothing <- [spineLoop body]
      , let value = unReturn body
            rt = typeFof value
            two = Map.findWithDefault Set.empty m twoCore
            own = Map.findWithDefault Set.empty m byValue
            params = [(j', i') | (j', Arg i' (Native _)) <- indexed (typeMofForm form), Set.member j' two, Set.notMember j' own]
      , not (ocCheap caps rt)
      , not (isFunT rt)
      , not (isOptionalT rt)
      , Just cl <- [condTree caps keepsAll (\v -> v `elem` map snd params) rt value]
      , not (Set.null (clIfs cl))
      , all (not . Set.null) (Set.toList (clIfs cl))
      , let ps = [p | p@(_, i') <- params, Set.member i' (clSources cl)]
      , length ps == Set.size (clSources cl)
      ]
    unReturn e = case e of
      ReturnN x -> unReturn x
      NativeLetBN i bd r b -> NativeLetBN i bd r (unReturn b)
      _ -> e
    loopLent =
        [ (m, LentResult [(j, i)] rt (map fst starts) leaves Set.empty Set.empty)
        | NativeManifold m _ form@(ManifoldFull _) body <- natives
        , not (Set.member m asValues)
        , not (Set.member m selfCalled)
        , Just (rt, starts, lb) <- [spineLoop body]
        , not (ocCheap caps rt)
        , not (isFunT rt)
        , let two = Map.findWithDefault Set.empty m twoCore
              own = Map.findWithDefault Set.empty m byValue
              cands =
                [ (j', i', ls)
                | (j', Arg i' (Native _)) <- indexed (typeMofForm form)
                , Set.member j' two
                , Set.notMember j' own
                , let ls = lentLeaves caps i' starts lb
                , not (Set.null ls)
                ]
        , [(j, i, leaves)] <- [cands]
        ]
    isManifold n = case n of
      RNM _ -> True
      RSM _ -> True
      _ -> False
    -- the nodes of a manifold's own body, nested manifolds aside
    within top = top : concatMap go (rnodeChildren top)
      where
        go n = case n of
          RNM _ -> []
          RSM _ -> []
          _ -> n : concatMap go (rnodeChildren n)
    selfCalled = Set.fromList [m | (m, ms) <- recCalls, Set.member m ms]
    recCalls = [(m, Set.fromList [c | RN (AppExeN _ (RecCallP c _) _) <- universe (RN body)]) | NativeManifold m _ _ body <- natives]
    keepsAll c = Map.findWithDefault Set.empty c byValue <> Map.findWithDefault Set.empty c twoCore
    isOptionalT OptionalF {} = True
    isOptionalT _ = False
    lentArg rhs = case rhs of
      ManN (NativeManifold m _ form@(ManifoldFull _) _)
        | Just lr <- Map.lookup m lent ->
            named m lr [Just i | (j, Arg i _) <- indexed (typeMofForm form), j `elem` map fst (lrParams lr)]
      AppExeN _ (RecCallP m Nothing) args
        | Just lr <- Map.lookup m lent ->
            named m lr [varIx v | (j, NativeArgExpr v) <- indexed args, j `elem` map fst (lrParams lr)]
      _ -> Nothing
    named m lr vs = case sequence vs of
      Just xs | length xs == length (lrParams lr) -> Just (m, Set.fromList xs)
      _ -> Nothing
    keptAlways =
      Map.filter (not . Set.null) $
        Map.fromList
          [ (m, Set.filter (\j -> any (\(k, Arg i _) -> k == j && Set.member i always) (indexed (typeMofForm form))) positions)
          | NativeManifold m _ form@(ManifoldFull _) body <- natives
          , Just positions <- [Map.lookup m twoForm]
          , let keeps c = Map.findWithDefault Set.empty c byValue <> Map.findWithDefault Set.empty c twoCore
                always = keptOnEveryPath keeps body
          ]
    sms = map segmentBody segs
    -- The let decisions of one segment.
    segmentLets seg =
      settleLets pt (lentParts <> sourceParts) lentLets condLets
      where
        gsms = [segmentBody seg]
        pt = projectionTakes (ocTagAfterTake caps) (ocFieldsAfterTake caps) (canTake caps) (ocCheap caps) keepsAll (`Map.member` lent) seg
        takes0 = ptTakes pt <> ptCheap pt
        releases0 = ptReleases pt Set.empty Map.empty
        -- A part of a result read in place is a reference into it, not a take;
        -- nor is a part of a local a result or a conditional's value may be lent
        -- from (OWN-8, OWN-10), which the let's reads read.
        sourceParts =
          Set.fromList
            [ z
            | sm <- gsms
            , scope <- [n | n <- universe (RSM sm), isManifold n]
            , let lets = [(i, rhs) | n <- within scope, Just (i, RN rhs, _) <- [rnodeLet n]]
                  inScope = Set.fromList (map fst lets)
                  bases = Map.fromList [(i, b) | (i, rhs) <- lets, Just b <- [aliasRootOf rhs]]
                  up seen i = case Map.lookup i bases of
                    Just j | Set.notMember j seen -> up (Set.insert j seen) j
                    _ -> seen
                  chain i = up (Set.singleton i) i
                  lentFrom = [(y, a) | (y, cl) <- Map.toList condLets, a <- Set.toList (clSources cl)] <> [(y, a) | (y, (_, as)) <- Map.toList lentLets, a <- Set.toList as]
                  sources = Set.unions [chain a | (y, a) <- lentFrom, Set.member y inScope]
            , not (Set.null sources)
            , (z, _) <- lets
            , Set.member z takes0
            , not (Set.null (Set.intersection sources (chain z)))
            ]
        lentParts =
          Set.fromList
            [ z
            | sm <- gsms
            , let lets = [(i, rhs) | n <- universe (RSM sm), Just (i, RN rhs, _) <- [rnodeLet n]]
                  bases = Map.fromList [(i, b) | (i, rhs) <- lets, Just b <- [aliasRootOf rhs]]
                  lentHere = Map.keysSet lentLets <> Map.keysSet condLets
                  reaches seen i =
                    Set.member i lentHere
                      || (Set.notMember i seen && maybe False (reaches (Set.insert i seen)) (Map.lookup i bases))
            , (z, _) <- lets
            , Set.member z takes0
            , maybe False (reaches (Set.singleton z)) (Map.lookup z bases)
            ]
        -- OWN-8: a let bound to a call of such a manifold, which passes a named
        -- local where the result may be lent from and reads the result only in
        -- place.
        lentLets =
          Map.fromList
            [ (y, a)
            | sm <- gsms
            , n <- universe (RSM sm)
            , Just (y, RN rhs, body) <- [rnodeLet n]
            , Just a@(_, vs) <- [lentArg rhs]
            , Set.notMember y vs
            , readsInPlace caps keepsAll y body
            ]
        -- OWN-10
        cheapLets = Set.fromList [i | sm <- gsms, n <- universe (RSM sm), Just (i, RN rhs, _) <- [rnodeLet n], ocCheap caps (typeFof rhs)]
        -- OWN-10: a let bound to a conditional whose every arm is a local,
        -- a part of one, or a fresh value, read in place.
        condLets =
          Map.fromList
            [ (y, cl)
            | sm <- gsms
            , let taken = (ptTakes pt <> releases0) `Set.difference` cheapLets
            , n <- universe (RSM sm)
            , Just (y, RN rhs@(IfN t _ _ _), body) <- [rnodeLet n]
            , Map.notMember y lentLets
            , not (ocCheap caps t)
            , not (isFunT t)
            , not (isOptionalT t)
            , let inner = condKey rhs
            , Set.null (Set.intersection inner taken)
            , Just cl <- [condTree caps keepsAll (\v -> neededAfter v y (RSM sm)) t rhs]
            , Set.notMember y (clSources cl)
            , not (Set.null (clLeaves cl))
            , all (not . Set.null) (Set.toList (clIfs cl))
            , readsInPlace caps (keepsLent y body) y body
            ]
        -- A call of an OWN-8 manifold bound by a let that reads its result in
        -- place takes the argument it may lend from by reference.
        keepsLent y body c = case Map.lookup c lent of
          Just lr
            | let passes = length [() | RN e <- universe body, Just (c', vs) <- [lentArg e], c' == c, Set.member y vs]
                  bound = Map.size (Map.filterWithKey (\z (c', vs) -> c' == c && Set.member y vs && rnodeBinds z body) lentLets)
            , passes == bound ->
                keepsAll c `Set.difference` Set.fromList (map fst (lrParams lr))
          _ -> keepsAll c
    -- The second forms the lent, conditional and take analyses see; the
    -- forms a sourced call or a closure's bound parameter adds (OWN-7,
    -- CPP-1) are only emitted and selected by calls.
    twoCore = settleTwo False Set.empty Map.empty
    twoForm = if ocGivesToSources caps then unblocked Set.empty else twoCore
    settleTwo given blocked known =
      let next = twoFormGiven given blocked known
       in if next == known then known else settleTwo given blocked next
    -- A call selects a second form only when it may move every argument
    -- the form takes by value (OWN-7), so a position no call can give is
    -- dropped, and the forms are solved again without it.
    unblocked blocked =
      let two = settleTwo True blocked Map.empty
          blocked' = blocked <> Set.fromList [(m, j) | (m, js) <- Map.toList two, j <- Set.toList js, neverGiven two m j]
       in if blocked' == blocked then two else unblocked blocked'
    neverGiven two m j =
      let args = [a | (m', j', a) <- occurrences, m' == m, j' == j]
       in not (null args) && all (cannotGive two) args
    -- A local a call passes cannot be moved when it is a parameter of the
    -- calling manifold that it takes by reference in every form: a
    -- closure's captured value, or a parameter neither kept nor in a second
    -- form. A let or a top-level manifold's argument may be moved.
    cannotGive two (Just (NativeManifold c _ form _), i) =
      case [(k, isFull form || Set.member i bound0) | (k, Arg i' _) <- indexed (typeMofForm form), i' == i] of
        [(k, bound)] -> not bound || not (Set.member k (Map.findWithDefault Set.empty c byValue <> Map.findWithDefault Set.empty c two))
        _ -> False
      where
        bound0 = Set.fromList [v | Arg v _ <- manifoldBound form]
    cannotGive _ (Nothing, _) = False
    -- Each call of a fully applied manifold with the manifold it is in and
    -- the local it passes at each position.
    occurrences = concat [callsIn Nothing (RSM sm) | sm <- sms]
    callsIn caller n = case n of
      RNM nm@(NativeManifold m _ form body) ->
        here caller (m, form) <> callsIn' (Just nm) (RN body)
      _ -> here' caller n <> concatMap (callsIn caller) (rnodeChildren n)
    callsIn' caller n = here' caller n <> concatMap (callsIn caller) (rnodeChildren n)
    here caller (m, ManifoldFull as) = [(m, j, (caller, i)) | (j, Arg i _) <- indexed as]
    here _ _ = []
    here' caller n = case n of
      RN (AppExeN _ (RecCallP m _) as) -> [(m, j, (caller, i)) | (j, NativeArgExpr v) <- indexed as, Just i <- [varIx v]]
      _ -> []
    twoFormGiven given blocked known =
      Map.filter (not . Set.null) . Map.fromListWith Set.intersection $
        [ (m, positions)
        | NativeManifold m _ form body <- natives
        , case form of
            ManifoldFull _ -> not (Set.member m asValues)
            _ -> given && Set.notMember m fullOccurs
        , let args = typeMofForm form
              boundIds = Set.fromList [i | Arg i _ <- manifoldBound form]
              own = Map.findWithDefault Set.empty m byValue
              keeps c = Map.findWithDefault Set.empty c byValue <> Map.findWithDefault Set.empty c known
              kept = keptSomewhere keeps body <> (if given then givenToSources body else Set.empty)
              sources = letSources (RN body)
              positions =
                Set.fromList
                  [ j
                  | (j, Arg i (Native tf)) <- indexed args
                  , not (ocCheap caps tf)
                  , not (isFunT tf)
                  , Set.notMember j own
                  , Set.notMember (m, j) blocked
                  , isFull form || Set.member i boundIds
                  , not (Set.null (Set.intersection kept (flowsFrom sources i)))
                  ]
        ]
    isFull ManifoldFull {} = True
    isFull _ = False
    fullOccurs = Set.fromList [m | NativeManifold m _ ManifoldFull {} _ <- natives]
    isFunT FunF {} = True
    isFunT _ = False
    byValue = Map.unionWith Set.union (settle Map.empty) foldParams
    -- A fold's step and combine that capture nothing, and occur nowhere
    -- else, are called by the fold alone, which hands over the accumulator
    -- (COPY-7): the step's first parameter and both of combine's.
    foldParams = Map.filterWithKey (\m _ -> Map.findWithDefault 0 m foldUses == Map.findWithDefault (0 :: Int) m manUses) $
      Map.fromListWith Set.intersection
        [ (m, Set.fromList [j | (j, Arg _ (Native tf)) <- indexed (typeMofForm form), j `elem` ps, not (ocCheap caps tf)])
        | (m, form, ps) <- foldFns
        ]
    foldFns =
      [ (m, form, ps)
      | RN (IntrinsicN _ intr _ args) <- nodes
      , (pos, ps) <- foldFnPositions intr
      , ManN (NativeManifold m _ form _) <- take 1 (drop pos args)
      , capturesNothing form
      ]
    foldUses = Map.fromListWith (+) [(m, 1) | (m, _, _) <- foldFns]
    manUses = Map.fromListWith (+) [(m, 1) | RN (ManN (NativeManifold m _ _ _)) <- nodes]
    nodes = concatMap (universe . RSM) sms
    universe n = n : concatMap universe (rnodeChildren n)
    -- A parameter passed on to a by-value parameter is kept too, so the
    -- positions grow from the callees up until nothing changes (OWN-7).
    settle known =
      let next = byValueGiven known
       in if next == known then known else settle next
    byValueGiven known =
      Map.filter (not . Set.null) . Map.fromListWith Set.intersection $
        [ (m, positions)
        | nm@(NativeManifold m _ form@(ManifoldFull _) _) <- natives
        , not (Set.member m asValues)
        , let args = typeMofForm form
              cands = Set.fromList [i | Arg i (Native tf) <- args, not (ocCheap caps tf)]
              kept = consumedParams (\c -> Map.findWithDefault Set.empty c known) (lendable caps) cands nm
              positions = Set.fromList [j | (j, Arg i _) <- indexed args, Set.member i kept]
        ]
    natives = concatMap (nativeManifoldsUnder . RSM) sms
    -- A manifold also used as a function value is called with what its
    -- caller holds, and one occurring more than once takes by value only
    -- what every occurrence does (OWN-7).
    asValues = Set.unions (map (valueIds . RSM) sms)
    valueIds n = notFullIds n <> Set.unions (map valueIds (rnodeChildren n))
      where
        notFullIds (RNM (NativeManifold m _ form _)) | notFull form = Set.singleton m
        notFullIds (RSM (SerialManifold m _ form _ _)) | notFull form = Set.singleton m
        notFullIds _ = Set.empty
    notFull ManifoldFull {} = False
    notFull _ = True

-- | The variables a native expression passes whole to a sourced call that
-- is not an operator, nested function values, suspensions and do blocks
-- aside (OWN-3): a sourced function may take such an argument (CPP-1).
givenToSources :: NativeExpr -> Set.Set Int
givenToSources body = go (RN body)
  where
    go n = case n of
      RN (DoBlockN _ _) -> Set.empty
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      RN (AppExeN _ (SrcCallP _ src) args)
        | not (srcOperator src) ->
            Set.fromList [p | NativeArgExpr a <- args, Just p <- [varOf a]] <> foldMap go (rnodeChildren n)
      _ -> foldMap go (rnodeChildren n)
    varOf (LetVarN _ p _) = Just p
    varOf (BndVarN _ p _) = Just p
    varOf _ = Nothing

-- | The variables a native expression's reads keep anywhere in it: an
-- element of a constructor, list, tuple or record; a value it or a let's
-- right-hand side ends in, on either arm of a conditional; a loop's start
-- or next value; and an argument
-- a call takes by value (@keeps m@, the positions manifold @m@ takes or may
-- take by value). Nested function values and suspensions are their own
-- scopes (OWN-3).
keptSomewhere :: (Int -> Set.Set Int) -> NativeExpr -> Set.Set Int
keptSomewhere keeps body = keptUnder varOf varOf keeps (RN body)
  where
    varOf (LetVarN _ p _) = Just p
    varOf (BndVarN _ p _) = Just p
    varOf _ = Nothing

-- | 'keptSomewhere' under any node, given the variable a kept expression
-- names and the variable a let's right-hand side names.
keptUnder :: (NativeExpr -> Maybe Int) -> (NativeExpr -> Maybe Int) -> (Int -> Set.Set Int) -> RNode -> Set.Set Int
keptUnder varOf letVar keeps top = case top of
  RN body -> ends varOf body <> go top
  _ -> go top
  where
    go n = case n of
      RN (DoBlockN _ _) -> Set.empty
      RNM (NativeManifold m _ form@(ManifoldFull _) _) ->
        Set.fromList [p | (j, Arg p _) <- indexed (typeMofForm form), Set.member j (keeps m)]
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      RN e -> here e <> foldMap go (rnodeChildren n)
      RLN (LoopContinue es) -> vars (map snd es) <> foldMap go (rnodeChildren n)
      RLS (LoopContinue es) -> vars (map snd es) <> foldMap go (rnodeChildren n)
      RLN (LoopBase e) -> ends varOf e <> foldMap go (rnodeChildren n)
      _ -> foldMap go (rnodeChildren n)
    here e = case e of
      VariantN _ _ _ xs -> vars xs
      ListN _ _ xs -> vars xs
      TupleN _ xs -> vars xs
      RecordN _ _ _ kvs -> vars (map snd kvs)
      AppExeN _ (RecCallP mid _) args -> Set.fromList [p | (j, NativeArgExpr a) <- indexed args, Just p <- [varOf a], Set.member j (keeps mid)]
      LoopN _ starts _ -> vars (map snd starts)
      NativeLetN _ rhs _ -> ends letVar rhs
      _ -> Set.empty
    ends v e = case e of
      NativeLetN _ _ b -> ends v b
      IfN _ _ a b -> ends v a <> ends v b
      ReturnN x -> ends v x
      DebugWrapN _ _ _ x -> ends v x
      CoerceN _ _ x -> ends v x
      _ -> maybe Set.empty Set.singleton (v e)
    vars xs = Set.fromList [p | Just p <- map varOf xs]

-- | The variables every evaluation of a body keeps whole, by the keeping
-- reads of 'keptSomewhere'; an arm of a conditional counts only what both
-- arms keep.
keptOnEveryPath :: (Int -> Set.Set Int) -> NativeExpr -> Set.Set Int
keptOnEveryPath keeps = go
  where
    go e = case e of
      NativeLetN _ rhs b -> go rhs <> go b
      IfN _ _ a b -> Set.intersection (go a) (go b)
      ReturnN x -> go x
      DebugWrapN _ _ _ x -> go x
      CoerceN _ _ x -> go x
      _ -> keptSomewhere keeps e `Set.intersection` unconditional e
    -- the variables a node keeps outside any conditional it holds
    unconditional e = case e of
      IfN {} -> Set.empty
      DoBlockN {} -> Set.empty
      _ -> keptSomewhere keeps e `Set.difference` underIf (RN e)
    underIf n = case n of
      RN e@(IfN {}) -> keptSomewhere keeps e
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      _ -> foldMap underIf (rnodeChildren n)

-- | Each native let under a node, with the variables its value may be or
-- refer into: the variable a projection reads from, or a value its
-- right-hand side ends in.
letSources :: RNode -> [(Int, Set.Set Int)]
letSources n = maybe [] (\(i, rhs, _) -> [(i, sourcesOf rhs)]) (rnodeLet n) <> concatMap letSources (rnodeChildren n)
  where
    sourcesOf (RN e) = aliasRootsOf e
    sourcesOf _ = Set.empty

-- | A variable and every let whose value may be it or refer into it.
flowsFrom :: [(Int, Set.Set Int)] -> Int -> Set.Set Int
flowsFrom sources = grow . Set.singleton
  where
    grow s =
      let s' = s <> Set.fromList [i | (i, from) <- sources, not (Set.null (Set.intersection from s))]
       in if Set.size s' == Set.size s then s else grow s'

-- | The loop a manifold body is, past the lets it binds first: the loop's
-- result type, its starts and its body.
spineLoop :: NativeExpr -> Maybe (TypeF, [(Int, NativeExpr)], LoopBody NativeExpr SerialExpr NativeExpr)
spineLoop e = case e of
  NativeLetN _ _ b -> spineLoop b
  ReturnN x -> spineLoop x
  LoopN t starts lb -> Just (t, starts, lb)
  _ -> Nothing

-- | The locals of a loop that hold parameter @p@ as the loop was lent it,
-- or a part of it (OWN-8), when some base leaf returns one of them, and
-- none otherwise: a slot that starts from @p@ and no continue changes, and
-- a let to such a local or to a projection of one that has a
-- value of its own type in memory (OWN-6) and is not optional.
lentLeaves :: OwnCaps -> Int -> [(Int, NativeExpr)] -> LoopBody NativeExpr SerialExpr NativeExpr -> Set.Set Int
lentLeaves caps p starts lb = if hit then known else Set.empty
  where
    (known, hit) = go (Set.fromList slots) lb
    slots = [k | (k, s) <- starts, varIx s == Just p, all (maybe True (unchangedSlot k) . lookup k) (continues lb)]
    go ks b = case b of
      LoopIf _ t f -> let (a, x) = go ks t; (c, z) = go ks f in (a <> c, x || z)
      LoopNLet y rhs r
        | placeIn ks rhs -> go (Set.insert y ks) r
        | otherwise -> go ks r
      LoopSLet _ _ r -> go ks r
      LoopContinue _ -> (ks, False)
      LoopBase x -> (ks, maybe False (`Set.member` ks) (varIx x))
    placeIn ks e = case varIx e of
      Just v -> ok e && Set.member v ks
      Nothing -> case placeOf e of
        Just pl -> Set.member (plRoot pl) ks && all (ok . snd) (plPath pl)
        Nothing -> False
    ok x = lendable caps x && not (isOptional (typeFof x))
    isOptional OptionalF {} = True
    isOptional _ = False
    continues b = case b of
      LoopIf _ t f -> continues t <> continues f
      LoopNLet _ _ r -> continues r
      LoopSLet _ _ r -> continues r
      LoopBase _ -> []
      LoopContinue xs -> [xs]

-- | A conditional whose arms, past the lets each binds, are a conditional
-- of the same kind, a part of a local bound outside it (a projection that
-- has a value of its own type in memory, OWN-6, through lets bound to such
-- parts), or a value of their own; when nothing in it keeps a local an
-- arm may lend from or a part of one. An arm that
-- is the local itself lends it when @whole@ holds of it, and owns it
-- otherwise, as a move there copies nothing.
condTree :: OwnCaps -> (Int -> Set.Set Int) -> (Int -> Bool) -> TypeF -> NativeExpr -> Maybe CondLet
condTree caps keeps whole t top = do
  (ifs, leaves, parts, sources) <- arm Map.empty top
  -- an arm that is a local itself is not a keep of it, any other read is
  let kept = keptSomewhere keeps (dropWhole (Set.intersection leaves sources) top) `Set.difference` (leaves `Set.difference` sources)
  if not (Set.null sources) && Set.null (Set.intersection (sources <> parts) kept)
    then Just (CondLet sources t (Set.fromList (map condKey ifs)) leaves parts)
    else Nothing
  where
    dropWhole ws e = case e of
      NativeLetBN i bd r@IfN {} b@(LetVarN _ j _) | i == j -> NativeLetBN i bd (dropWhole ws r) b
      NativeLetBN i bd r b -> NativeLetBN i bd r (dropWhole ws b)
      IfNC ty cm c a b -> IfNC ty cm c (dropWhole ws a) (dropWhole ws b)
      _ | Just v <- varIx e, Set.member v ws -> NullN (typeFof e)
      _ -> e
    arm env e = case e of
      NativeLetN i r@IfN {} (LetVarN _ j _) | i == j -> arm env r
      NativeLetN i r b -> arm (Map.insert i r env) b
      IfN _ _ a b -> do
        (i1, l1, p1, s1) <- arm env a
        (i2, l2, p2, s2) <- arm env b
        Just (e : i1 <> i2, l1 <> l2, p1 <> p2, s1 <> s2)
      _ | Just v <- varIx e, Just r <- Map.lookup v env -> case part env r of
          Just (ls, src) -> Just ([], Set.singleton v, Set.fromList (v : ls), Set.singleton src)
          Nothing -> fresh
      _ | Just v <- varIx e, Map.notMember v env, whole v -> Just ([], Set.singleton v, Set.empty, Set.singleton v)
      _ -> fresh
    fresh = Just ([], Set.empty, Set.empty, Set.empty)
    part env e = do
      p <- placeOf e
      if all (okPart . snd) (plPath p)
        then case Map.lookup (plRoot p) env of
          Nothing -> Just ([], plRoot p)
          Just r -> (\(ls, src) -> (plRoot p : ls, src)) <$> part env r
        else Nothing
    okPart x = lendable caps x && not (isOptional (typeFof x))
    isOptional OptionalF {} = True
    isOptional _ = False

-- | Whether local @x@ is named where it may be read after, or in the same
-- step as, let @y@ under a node: in the let's body, a later step, a part of
-- the same step, or a body that may run again. True when @y@ is not found.
neededAfter :: Int -> Int -> RNode -> Bool
neededAfter x y top = fromMaybe True (asum (map (go False) (rnodeChildren top)))
  where
    names = rnodeNames x
    go after n = case rnodeLet n of
      Just (i, rhs, body)
        | i == y -> Just (after || names body)
        | otherwise -> go (after || names body) rhs <|> go after body
      Nothing -> case n of
        RN (IfN _ c a b) -> branch after (RN c) [RN a, RN b]
        RLN (LoopIf c a b) -> branch after (RN c) [RLN a, RLN b]
        RLS (LoopIf c a b) -> branch after (RN c) [RLS a, RLS b]
        _
          | repeats n -> asum (map (go (after || names n)) (rnodeChildren n))
          | otherwise ->
              let kids = rnodeChildren n
               in asum [go (after || any names (others k kids)) c | (k, c) <- indexed kids]
    branch after c arms = go (after || any names arms) c <|> asum (map (go after) arms)
    others k kids = [c | (k', c) <- indexed kids, k' /= k]
    repeats n = case n of
      RN (LoopN {}) -> True
      RS (LoopS {}) -> True
      RN (DoBlockN {}) -> True
      RN (IntrinsicN _ IntrTry _ _) -> True
      RNM _ -> True
      RSM _ -> True
      _ -> False

varIx :: NativeExpr -> Maybe Int
varIx (LetVarN _ j _) = Just j
varIx (BndVarN _ j _) = Just j
varIx _ = Nothing

-- | Whether every read of local @y@ under a node reads it in place (OWN-8):
-- no read keeps it or a part of it ('keptUnder', @keeps@ as there),
-- no closure captures it, no let binds it or a part of it, and it is read
-- only by a call, a projection, a conditional's test, or an intrinsic that
-- only reads its argument.
readsInPlace :: OwnCaps -> (Int -> Set.Set Int) -> Int -> RNode -> Bool
readsInPlace caps keeps y body = Set.notMember y kept && all ok (universe body)
  where
    kept = keptUnder readRootOf varIx keeps body
    universe n = n : concatMap universe (rnodeChildren n)
    names e = readRootOf e == Just y
    ok n = case n of
      RNM (NativeManifold _ _ form _) -> isFull form || notCaptured form
      RSM (SerialManifold _ _ form _ _) -> notCaptured form
      RN (NativeLetN z rhs b) -> not (endsIn rhs) || partLet z rhs (RN b)
      RLN (LoopNLet z rhs b) -> not (endsIn rhs) || partLet z rhs (RLN b)
      RN e
        | Just (st@(Step (StepGet _ []) _), s) <- outerStep e
        , names s ->
            isJust (stepGetPath st)
      RN (PatN _ app) -> not (any (\a -> case a of NativeArgExpr x -> names x; _ -> False) (toList app))
      RN (IntrinsicN _ intr _ xs) | any names xs -> intr `elem` [IntrCtorField, IntrListElem, IntrTagTest, IntrListLenTest, IntrWireByte, IntrShow, IntrHash, IntrEq, IntrLe]
      RN (IfN _ _ a b) -> not (endsIn a || endsIn b)
      RN (AppExeN _ (PapplyP _) args) -> not (any names [x | NativeArgExpr x <- args])
      RN (CoerceN _ _ x) -> not (names x)
      RN (MapOptionalN _ _ _ x) -> not (names x)
      RN (NativeToWireN _ _ x) -> not (names x)
      RN (DoBlockN _ x) -> not (endsIn x)
      RN (DebugWrapN _ _ _ x) -> not (endsIn x)
      RN (EvalN _ x) -> not (endsIn x)
      _ -> True
    -- a scalar read out of it, or a part of it bound by reference that is
    -- itself read only in place
    partLet z rhs b =
      ocCheap caps (typeFof rhs)
        || (isPart rhs && readsInPlace caps keeps z b)
    isPart e = lendable caps e && case outerStep e of
      Just (st, s) -> isJust (placeStep st) && names s
      Nothing -> False
    isFull ManifoldFull {} = True
    isFull _ = False
    notCaptured form = all (\(Arg j _) -> j /= y) (manifoldContext form)
    endsIn e = case e of
      NativeLetN _ _ b -> endsIn b
      IfN _ _ a b -> endsIn a || endsIn b
      CoerceN _ _ x -> endsIn x
      DebugWrapN _ _ _ x -> endsIn x
      _ -> names e


-- | The value a right-hand side ends in, past the lets it binds for itself.
letValue :: NativeExpr -> NativeExpr
letValue (NativeLetN _ _ b) = letValue b
letValue e = e

-- | The parameter indices manifold @m@ takes by value.
byValueIndices :: PoolPlan -> Int -> ManifoldForm (Or TypeS TypeF) TypeF -> Set.Set Int
byValueIndices pp m form =
  Set.fromList [i | (j, Arg i _) <- indexed (typeMofForm form), Set.member j positions]
  where
    positions = byValueOf pp m

-- | Whether the take at let @i@ of a segment releases its arm (CPP-6).
armRelease :: SegmentPlan -> Int -> ArmRelease
armRelease sp i = if Set.member i (sgReleases (spLets sp)) then ReleaseArm else KeepArm

-- | The mode of let @i@ of a segment with right-hand side @rhs@ (OWN-5,
-- OWN-6). A take is a payload projection the plan takes; a borrow is any
-- projection of a variable, through fields and list elements.
letMode :: SegmentPlan -> Int -> NativeExpr -> LetMode
letMode sp i rhs
  | Just (_, as) <- Map.lookup i (sgLentLets lets) = LetLent LentCall as
  | Just cl <- Map.lookup i (sgCondLets lets) = LetLent LentCond (clSources cl)
  | Just p <- place, isJust (takeShapeOf p), Set.member i (sgTakes lets) = LetTake (TakeOne (armRelease sp i))
  | isJust place = LetBorrow
  | otherwise = LetCopy
  where
    lets = spLets sp
    place = placeOf rhs

-- | What last-read marking and the move check need to know about a
-- segment's lets, given how a member binds each one: the references, each
-- mapped to the variables it may refer into (OWN-2), and the lets that hold
-- a value of their own.
data LetPlan = LetPlan
  { lpAliases :: Map.Map Int [Int]
  , lpOwned :: Set.Set Int
  }

letPlan :: [(Int, NativeExpr, LetMode)] -> LetPlan
letPlan lets =
  LetPlan
    { lpAliases =
        Map.fromList
          ( [(i, [r]) | (i, rhs, LetBorrow) <- lets, Just r <- [aliasRootOf rhs]]
              <> [(i, Set.toList rs) | (i, _, LetLent _ rs) <- lets]
          )
    , lpOwned = Set.fromList [i | (i, _, mode) <- lets, owns mode]
    }
  where
    owns LetBorrow = False
    owns (LetLent _ _) = False
    owns _ = True


-- | Every native let under a manifold, with its right-hand side, nested
-- manifolds included.
nativeLets :: SerialManifold -> [(Int, NativeExpr)]
nativeLets sm = go (RSM sm)
  where
    go n = maybe [] (\(i, rhs, _) -> [(i, rhsExpr rhs)]) (rnodeLet n) <> concatMap go (rnodeChildren n)
    rhsExpr (RN e) = e
    rhsExpr _ = error "morloc bug: a native let whose right-hand side is not native"

-- | Whether a loop continue gives carried slot @i@ the value it already
-- holds, so the slot need not be reassigned.
unchangedSlot :: Int -> NativeExpr -> Bool
unchangedSlot i e = case e of
  LetVarN _ j _ -> i == j
  BndVarN _ j _ -> i == j
  _ -> False

-- | The carried slots a continue reassigns, with their new values and their
-- IR values: every slot, less those whose IR value is the slot itself.
changedSlots :: [(Int, NativeExpr, a)] -> [(Int, a, NativeExpr)]
changedSlots slots = [(i, v, o) | (i, o, v) <- slots, not (unchangedSlot i o)]

-- | The decisions within one manifold's body.
data ManifoldPlan = ManifoldPlan
  { mpBorrowed :: Set.Set Int
  -- ^ indices that hold a reference: borrowed parameters and the locals that
  -- borrow from them (OWN-6)
  }

-- | The borrows of a serial manifold of a segment.
planSerialManifold :: OwnCaps -> SegmentPlan -> SerialManifold -> ManifoldPlan
planSerialManifold caps sp sm@(SerialManifold _ _ form _ _) =
  borrowPlan caps sp (borrowedIndicesOfForm caps form) (RSM sm)

-- | The borrows of a native manifold of a segment.
planNativeManifold :: OwnCaps -> SegmentPlan -> NativeManifold -> ManifoldPlan
planNativeManifold caps sp nm@(NativeManifold m _ form _) = planNativeManifoldWith caps sp (byValueIndices (spPool sp) m form) nm

-- | The borrows of a manifold's plan (OWN-6).
borrowedIn :: OwnCaps -> SegmentPlan -> Enclosing -> Set.Set Int
borrowedIn caps sp enc = case enc of
  InSerial sm -> mpBorrowed (planSerialManifold caps sp sm)
  InNative nm -> mpBorrowed (planNativeManifold caps sp nm)

-- | 'planNativeManifold' given the parameters the manifold takes by value.
planNativeManifoldWith :: OwnCaps -> SegmentPlan -> Set.Set Int -> NativeManifold -> ManifoldPlan
planNativeManifoldWith caps sp byValue nm@(NativeManifold _ _ form _) =
  borrowPlan caps sp borrowed (RNM nm)
  where
    borrowed = borrowedIndicesOfForm caps form `Set.difference` byValue

-- | The borrows of a manifold of a segment, given its borrowed parameters: the locals that borrow from them (OWN-6), the lets
-- that refer into a value the manifold owns, and the locals that borrow
-- from those.
borrowPlan :: OwnCaps -> SegmentPlan -> Set.Set Int -> RNode -> ManifoldPlan
borrowPlan caps sp borrowed n =
  ManifoldPlan
    { mpBorrowed = refs
    }
  where
    -- A part lent from a value a take later empties is read before it;
    -- a take that moves another field out alone leaves it in place.
    owned = Map.filterWithKey (\i j -> not (any (afterTake i j) takes)) (ownedPartLets (lendable caps) (not (ocTakesElems caps)) borrowed n)
    takes = [(plRoot p, alone p, body) | m <- universe n, Just (i, RN rhs, body) <- [rnodeLet m], Set.member i (sgTakes lets), Just p <- [placeOf rhs], counted (takeShapeOf p)]
    alone p = case takeShapeOf p of
      Just (TakeField k) | ocFieldsAfterTake caps True (plRootType p) k -> Just k
      _ -> Nothing
    rhsOf = Map.fromList [(i, rhs) | m <- universe n, Just (i, RN rhs, _) <- [rnodeLet m]]
    overlaps i (Just k) | Just (g, _) <- getterOfVar =<< Map.lookup i rhsOf = pathsOverlap [PField g] [PField k]
    overlaps _ _ = True
    -- the shapes a member that plans its borrows here may take (OWN-5)
    counted shape = case shape of
      Just TakeField {} -> True
      Just (TakeCtor RootLet _ _) -> True
      _ -> False
    afterTake i j (j', shape, body) = j == j' && overlaps i shape && (usesIndex i body || i `elem` boundIn body)
    boundIn m = maybe [] (\(i, _, _) -> [i]) (rnodeLet m) <> concatMap boundIn (rnodeChildren m)
    universe m = m : concatMap universe (rnodeChildren m)
    lentLets = Set.fromList [i | m <- universe n, Just (i, _, _) <- [rnodeLet m], Set.member i lentIds]
    lets = spLets sp
    lentIds = Map.keysSet (sgLentLets lets) <> Map.keysSet (sgCondLets lets)
    start = borrowed <> Map.keysSet owned <> lentLets <> condSourceRefs
    -- OWN-10: a part of a local a conditional's value may be lent from is
    -- read where it lies, as the local is read wherever that value is
    condSourceRefs =
      let own = within n
          here = Set.fromList [i | m <- own, Just (i, _, _) <- [rnodeLet m]]
          sources = Set.unions [chainUp (Set.singleton a) a | cl <- Map.elems (Map.filterWithKey (\y _ -> Set.member y here) (sgCondLets lets)), a <- Set.toList (clSources cl)]
       in Set.fromList
            [ i
            | not (Set.null sources)
            , m <- own
            , Just (i, RN rhs, _) <- [rnodeLet m]
            , lendable caps rhs
            , isPart rhs
            , not (Set.null (Set.intersection sources (chainUp (Set.singleton i) i)))
            ]
    chainUp seen i = case Map.lookup i bases of
      Just j | Set.notMember j seen -> chainUp (Set.insert j seen) j
      _ -> seen
    isPart = isJust . placeOf
    within top = top : concatMap go (rnodeChildren top)
      where
        go m = case m of
          RNM _ -> []
          RSM _ -> []
          _ -> m : concatMap go (rnodeChildren m)
    refs = settleRefs Set.empty
    settleRefs skip =
      let rs = start <> loopBorrowLocalsExcept (lendable caps) skip start n
          -- a take from a reference copies instead
          late = Set.filter (\d -> any (\t -> any (\j -> Set.notMember j rs && afterTake d j t) (chain d)) takes) (rs `Set.difference` start)
       in if Set.null late then rs else settleRefs (skip <> late)
    -- the values a local refers into, through the lets that refer into them
    chain d = go (Set.singleton d) (Map.lookup d bases)
      where
        go seen (Just j) | Set.notMember j seen = j : go (Set.insert j seen) (Map.lookup j bases)
        go _ _ = []
    bases = Map.fromList [(i, j) | m <- universe n, Just (i, RN rhs, _) <- [rnodeLet m], Just j <- [aliasRootOf rhs]]

-- | The bound-variable indices that are borrowed parameters of a manifold:
-- its native parameters of a type that is not cheap to copy, and its
-- function parameters. Serial (dispatch) parameters are not.
borrowedIndicesOfForm :: (HasTypeM t) => OwnCaps -> ManifoldForm (Or TypeS TypeF) t -> Set.Set Int
borrowedIndicesOfForm caps form =
  Set.fromList [i | Arg i tm <- typeMofForm form, isBorrowed tm]
  where
    isBorrowed (Native tf) = not (ocCheap caps tf)
    isBorrowed (Function _ _) = True
    isBorrowed _ = False

-- | The loop-carried variable indices of a manifold body, or empty if the body
-- is not a native loop. 'addLoopWraps' makes the loop the whole body (possibly
-- under structural wrappers and the entry deserialize lets), so walk that spine.
-- The wrapper set must stay in sync with 'Serialize.loopCarriedTypes', which
-- walks the identical spine to resolve the carried slots' types.
loopCarriedIdsSM :: SerialManifold -> Set.Set Int
loopCarriedIdsSM (SerialManifold _ _ _ _ se) = go se
  where
    go (LoopS _ ids _) = Set.fromList ids
    go (ReturnS x) = go x
    go (SerialLetS _ _ x) = go x
    go (NativeLetS _ _ x) = go x
    go (CacheBodyS _ _ _ _ _ x) = go x
    go (DebugWrapS _ _ _ x) = go x
    go _ = Set.empty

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

-- | The lets a group of @takes@ takes with its first let.
takeMembers :: FieldTakes -> Set.Set Int
takeMembers takes = ftAlone takes <> Set.fromList [i | g <- Map.elems (ftGroups takes), (i, _) <- tgMembers g]

-- | What a member's representation decides about binding a let.
data BindCaps = BindCaps
  { bcOwn :: OwnCaps
  , bcCopies :: TypeF -> Bool
  -- ^ a type a let always copies
  , bcTakes :: NativeExpr -> Bool
  -- ^ whether the member can take the part a planned take projects
  , bcHandle :: TypeF -> Bool
  -- ^ a type whose getter fields are borrowed rather than taken
  , bcRefs :: RefModel
  }

-- | Which locals a member holds as references (OWN-6).
data RefModel
  = RefsOfPlan
  -- ^ 'refsIn'
  | RefsOfPlaces
  -- ^ 'placeRefs', and the projections the plan neither copies nor takes

-- | The borrows of a manifold's plan, less the group members a native
-- manifold binds (OWN-5, OWN-6).
refsIn :: OwnCaps -> SegmentPlan -> Set.Set Int -> Enclosing -> Set.Set Int
refsIn caps sp members enc = case enc of
  InSerial _ -> borrowedIn caps sp enc
  InNative _ -> borrowedIn caps sp enc `Set.difference` Set.intersection members (Set.fromList (map fst (ownLets enc)))

-- | The by-reference parameters of a manifold, and the slots of its own
-- loops that start from one and that no continue changes (OWN-3, OWN-7).
placeRefs :: OwnCaps -> PoolPlan -> Enclosing -> Set.Set Int
placeRefs caps pp enc = params <> Set.unions (map slots (rnodeChildren (enclosingNode enc)))
  where
    params = case enc of
      InNative (NativeManifoldM m _ _ form _) -> Set.fromList [i | Arg i _ <- typeMofForm form] `Set.difference` byValueIndices pp m form
      InSerial (SerialManifold _ _ form _ _) -> borrowedIndicesOfForm caps form
    slots n = case n of
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      RN (LoopNS _ _ starts body) ->
        Set.fromList
          [ i
          | (i, start) <- starts
          , maybe False (`Set.member` params) (varIx start)
          , all (maybe True (unchangedSlot i) . lookup i) (continuesOf body)
          ]
          <> Set.unions (map slots (rnodeChildren n))
      _ -> Set.unions (map slots (rnodeChildren n))

continuesOf :: LoopBody NativeExpr SerialExpr b -> [[(Int, NativeExpr)]]
continuesOf b = case b of
  LoopIf _ t f -> continuesOf t <> continuesOf f
  LoopNLetB _ _ _ r -> continuesOf r
  LoopSLet _ _ r -> continuesOf r
  LoopBase _ -> []
  LoopContinue xs -> [xs]

-- | The projection lets of a manifold's own body whose subject is a let or
-- loop slot of that body (not in @lent@) or a by-value parameter (OWN-5,
-- OWN-7).
ownedProjections :: PoolPlan -> Set.Set Int -> Enclosing -> Set.Set Int
ownedProjections pp lent enc = Set.unions (map (go own0) (rnodeChildren (enclosingNode enc)))
  where
    own0 = case enc of
      InNative (NativeManifoldM m _ _ form _) -> byValueIndices pp m form
      InSerial _ -> Set.empty
    go own n = case n of
      RNM _ -> Set.empty
      RSM _ -> Set.empty
      RN (LoopNS _ _ starts _) ->
        let own' = own <> (Set.fromList (map fst starts) `Set.difference` lent)
         in Set.unions (map (go own') (rnodeChildren n))
      RS (LoopS _ ids _) ->
        Set.unions (map (go (own <> Set.fromList ids)) (rnodeChildren n))
      _ -> case rnodeLet n of
        Just (k, rhs, body) ->
          let here = [k | RN e <- [rhs], Just j <- [takeRootOf e], Set.member j own]
           in Set.fromList here <> go own rhs <> go (Set.insert k own) body
        Nothing -> Set.unions (map (go own) (rnodeChildren n))

-- | The place a take let takes a part of, when its right-hand side has a
-- take's shape (OWN-5).
takePlaceOf :: NativeExpr -> Maybe Place
takePlaceOf e = placeOf e >>= \p -> p <$ takeShapeOf p

-- | The variable a take let takes a part of.
takeRootOf :: NativeExpr -> Maybe Int
takeRootOf = fmap plRoot . takePlaceOf

-- | Whether the planner may take a part of this shape (OWN-5): a field of
-- a `data` arm only where the arm's count of holders decides at run time
-- (CPP-6), and a field of an element's arm only where an element may also
-- be taken.
canTake :: OwnCaps -> TakeShape -> Bool
canTake caps shape = case shape of
  TakeField {} -> True
  TakeElem {} -> True
  TakeCtor {} -> ocSharedTakes caps
  TakeElemCtor {} -> ocSharedTakes caps && ocTakesElems caps

-- | How a member binds the lets of one manifold: the locals it holds as
-- references, and the decision for a let, 'Left' for a compiler bug.
data ManifoldBinding = ManifoldBinding
  { mbRefs :: Set.Set Int
  , mbDecide :: Int -> NativeExpr -> Either LetMode LetMode
  }

-- | How the lets of each manifold of a segment bind (OWN-5, OWN-6).
letBinding :: BindCaps -> SegmentPlan -> FieldTakes -> Segment -> Enclosing -> ManifoldBinding
letBinding bc sp takes seg = bindingOf
  where
    pp = spPool sp
    m0 = segmentBody seg
    members = takeMembers takes
    encs = map fst (enclosedLets m0)
    cached = Map.fromList [(enclosingKey e, build e) | e <- encs]
    bindingOf enc = fromMaybe (build enc) (Map.lookup (enclosingKey enc) cached)
    build enc = ManifoldBinding refs decideHere
      where
        refs = case bcRefs bc of
          RefsOfPlan -> refsIn (bcOwn bc) sp members enc
          RefsOfPlaces -> placeRefs (bcOwn bc) pp enc
        scoped = ownedProjections pp refs enc
        here = LazyMap.fromList [(i, decide i rhs) | (i, rhs) <- ownLets enc]
        decideHere i rhs = fromMaybe (decide i rhs) (Map.lookup i here)
        bound j = either id id <$> Map.lookup j here
        decide i rhs
          | Set.member i (ftAlone takes) = taken (TakeOne ReleaseArm)
          | Just g <- Map.lookup i (ftGroups takes) = taken (TakeFirst g)
          | Set.member i members = taken TakeMember
          | bcCopies bc (typeFof rhs), LetTake t@(TakeOne ReleaseArm) <- planned, takeable = taken t
          | bcCopies bc (typeFof rhs), planned /= LetCopy = Right LetCopy
          | LetLent {} <- planned = Right planned
          | LetTake t <- planned, takeable = taken t
          | isRef = Right LetBorrow
          | otherwise = Right LetCopy
          where
            planned = letMode sp i rhs
            takeable = bcTakes bc rhs && elemsOk && owned
            isRef = case bcRefs bc of
              RefsOfPlan -> Set.member i refs
              RefsOfPlaces -> case planned of
                LetBorrow -> True
                LetTake _ -> True
                _ -> maybe False (\j -> maybe (Set.member j refs) (== LetBorrow) (bound j)) (varIx (letValue rhs))
            owned = case takePlaceOf rhs of
              Just p
                | not (getter && bcHandle bc (plRootType p)) ->
                    case bcRefs bc of
                      RefsOfPlan -> Set.notMember (plRoot p) refs
                      RefsOfPlaces -> Set.member i scoped && subjectOwned (plRoot p)
              _ -> False
            subjectOwned j = maybe (Set.notMember j refs) (not . lends) (bound j)
            elemsOk = case takeShapeOf =<< placeOf rhs of
              Just TakeElemCtor {} -> ocTakesElems (bcOwn bc)
              _ -> True
            getter = case rhs of
              PatN _ (PatGet _ [] _) -> True
              _ -> False
            taken t = case (planned, bcRefs bc) of
              (LetLent {}, _) -> Left planned
              (_, RefsOfPlan) | Set.member i refs -> Left LetBorrow
              _ -> Right (LetTake t)
        lends LetBorrow = True
        lends (LetLent _ _) = True
        lends _ = False

enclosingNode :: Enclosing -> RNode
enclosingNode enc = case enc of
  InSerial sm -> RSM sm
  InNative nm -> RNM nm

-- | A manifold's identity within a segment: its kind and index.
enclosingKey :: Enclosing -> Either Int Int
enclosingKey enc = case enc of
  InSerial (SerialManifold m _ _ _ _) -> Left m
  InNative (NativeManifoldM m _ _ _ _) -> Right m
