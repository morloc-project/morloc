{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Prepare
Description : Prepare, decide, lower and check the forms of a C++ or Rust segment

A segment of a C++ or Rust pool is lowered in each of its forms (OWN-7).
'prepareForm' takes one form from the serial manifold tree to one whose
every decision a printer reads is set: its manifolds' modes, its lets'
bindings, its loops' slots, its conditionals, its last reads and the
transfer at every read. 'lowerSegment' prepares every form a pool emits,
validates them, lowers each with the member's action and checks the result
(OWN-1, OWN-2). 'MemberCaps' holds what a member decides its own way.
-}
module Morloc.CodeGenerator.Prepare
  ( MemberCaps (..)
  , BindStage (..)
  , Binding (..)
  , bindSegment
  , Prepared (..)
  , prepareForm
  , memberCheckCaps
  , SegmentLower (..)
  , lowerSegment
  , contextTransfer
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Forms (FormCaps (..), SegmentForms (..), annotateModes, bindConds, demoteRefCalls, emittedForms, lentCallFaults, lentLoopIn, ownedParams, segmentForms)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), markLastReadsSeeded, nativeManifoldsUnder, paramReads)
import Morloc.CodeGenerator.KeptCopies (Hoisted (..), KeptCaps (..), hoistKeptCopies)
import Morloc.CodeGenerator.LetBind (Enclosing, bindDrift, bindLets, bindSlots, enclosedLets, letModes)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (BindCaps, FieldTakes, LetPlan (..), ManifoldBinding (..), PoolPlan, SegmentPlan, freshBase, lendingLets, letBinding, letPlan, segmentPlan, spPool, twoFormOf)
import Morloc.CodeGenerator.PartCopies (PartCaps (..), PartCopied (..), copyBlockingParts)
import Morloc.CodeGenerator.OwnershipCheck (CheckCaps (..), checkForm)
import Morloc.CodeGenerator.SegmentShape (Segment, resegment, segmentBody, segmentOf)
import Morloc.CodeGenerator.ReadOwn (decideForms, decideTransfers, decidedBody, validateBound)
import Morloc.CodeGenerator.Sinks (Sink (..), SinkCaps, movesAt)
import Morloc.CodeGenerator.TakeGroups (TakeModel (..), takeGroups)
import Morloc.Data.Doc (pretty, (<+>))
import Morloc.Data.Zip (zipWithSame)
import Morloc.Monad (compilerBugMsg)

-- | What a member decides its own way: its name; what its manifolds take by
-- value ('FormCaps'); whether a tag test may follow a take
-- ('Morloc.CodeGenerator.Ownership.ocTagAfterTake'); which parameters it
-- takes by reference; the types whose reads never move; the types whose
-- copy shares what they hold; the sinks of a form under a plan; how a call
-- hands over each argument (OWN-7); whether moves are off; and how it binds
-- lets.
data MemberCaps = MemberCaps
  { mcLang :: Text
  , mcForms :: FormCaps
  , mcTagAfterTake :: Bool
  , mcRefParam :: TypeM -> Bool
  , mcCheap :: TypeF -> Bool
  , mcShallow :: TypeF -> Bool
  , mcSinks :: PoolPlan -> SinkCaps
  , mcArgOwn :: CallArg -> ArgOwn
  , mcNoMoves :: Bool
  , mcBind :: BindStage
  }

-- | A segment with its lets bound, the mode of each loop slot of the
-- manifold a loop is in, and the lets the member would take but binds by
-- reference, each a compiler bug.
data Binding = Binding
  { bdBody :: SerialManifold
  , bdSlot :: Enclosing -> Int -> SlotMode
  , bdConflicts :: [Int]
  }

-- | A segment bound by 'letBinding' under @bc@, its plan @sp@ and field
-- takes @takes@.
bindSegment :: BindCaps -> SegmentPlan -> FieldTakes -> Segment -> Binding
bindSegment bc sp takes seg =
  Binding
    { bdBody = bindLets (\enc -> let d = mbDecide (bind enc) in \i rhs -> either id id (d i rhs)) sm
    , bdSlot = \enc -> let refs = mbRefs (bind enc) in \i -> if Set.member i refs then SlotBorrowed else SlotOwned
    , bdConflicts = [i | (enc, lets) <- enclosedLets sm, let d = mbDecide (bind enc), (i, rhs) <- lets, Left _ <- [d i rhs]]
    }
  where
    sm = segmentBody seg
    bind = letBinding bc sp takes seg

-- | When a member binds lets. 'BindBeforeModes' binds the segment as given,
-- before modes are annotated or reads marked, so it is not run again; its
-- parameter reads are written last, and it takes in place (CPP-6). 'BindAfterParamReads' groups its takes by its
-- 'TakeModel' (OWN-5) and is given the plan, the take groups and the
-- annotated, grouped segment with its parameter reads written.
data BindStage
  = BindBeforeModes (SegmentPlan -> Segment -> Binding)
  | BindAfterParamReads TakeModel (SegmentPlan -> FieldTakes -> Segment -> Binding)

-- | One form of a segment: its body with every transfer decided, the
-- manifold whose by-value form it is, its segment's plan, what binding left unset
-- ('validateBound'), the binding's conflicts, and, for a member that binds
-- after its parameter reads, where binding the decided body again would
-- bind a let or set a loop's slots otherwise ('bindDrift'), leaving out
-- the lets 'copyBlockingParts' rebinds and 'hoistKeptCopies' binds.
data Prepared = Prepared
  { prBody :: SerialManifold
  , prTwin :: Maybe Int
  , prSegment :: SegmentPlan
  , prBound :: [Text]
  , prConflicts :: [Int]
  , prDrift :: [Text]
  }

-- | Form @twin@ (the by-value form of that manifold, or the by-reference
-- form) of a segment under plan @pp@: modes annotated, field takes grouped
-- (unless moves are off), lets bound, slots and conditionals set, the
-- reads of owned parameters written as such, last reads marked (unless
-- moves are off) and the transfer at every read decided. A binding after
-- parameter reads is run again on the decided body, which must bind every
-- let and set every slot as the first run did. 'lowerSegment' demotes the calls that cannot
-- take their by-value form once the decisions are validated. A form whose
-- bound, annotated, grouped or decided body is no 'Segment' is the faults
-- 'resegment' names.
prepareForm :: MemberCaps -> PoolPlan -> Maybe Int -> Segment -> Either [Text] Prepared
prepareForm mc pp twin seg = do
  (binding, bound, withReads, seeds, rebind) <- case mcBind mc of
    BindBeforeModes bind -> do
      let b = bind sp seg
      m1 <- segmentBody <$> resegment lang seg (settle b {bdBody = annotated (bdBody b)})
      let s = seedsIn m1
      Right (b, m1, paramReads s m1, s, Nothing)
    BindAfterParamReads model bind -> do
      let moded = annotated m0
          s = seedsIn moded
      (grouped, groups) <-
        if mcNoMoves mc
          then Right (moded, mempty)
          else takeGroups model sp s <$> resegment lang seg moded
      withParams <- resegment lang seg (paramReads s grouped)
      let b = bind sp groups withParams
          m1 = settle b
      Right (b, m1, m1, s, Just (bind sp groups))
  let aliasesOf = lpAliases . letPlan . letModes
      markAs f = markLastReadsSeeded (aliasesOf f) seeds f
      marked
        | mcNoMoves mc = withReads
        | otherwise = markAs withReads
      decided = decideReads mc pp marked
      redecide = decideReads mc pp . markAs
      parted
        | mcNoMoves mc = Nothing
        | otherwise = copyBlockingParts (PartCaps (mcSinks mc pp) (mcCheap mc) (mcShallow mc) (lendingLets sp) seeds aliasesOf redecide) decided
      decided' = maybe decided pcBody parted
      hoisted
        | mcNoMoves mc = Nothing
        | otherwise = hoistKeptCopies (KeptCaps (mcSinks mc pp) (mcCheap mc) (aliasesOf decided') seeds) (freshBase pp) decided'
      emitted = maybe decided' (redecide . hoBody) hoisted
      copies = maybe Set.empty hoCopies hoisted <> maybe Set.empty pcLets parted
  emittedSeg <- resegment lang seg emitted
  Right
    Prepared
      { prBody = emitted
      , prTwin = twin
      , prSegment = sp
      , prBound = validateBound lang bound
      , prConflicts = bdConflicts binding
      , prDrift = maybe [] (\r -> bindDrift lang (`Set.member` copies) emitted (slotted (r emittedSeg))) rebind
      }
  where
    m0 = segmentBody seg
    sp = segmentPlan pp seg
    lang = mcLang mc
    annotated = annotateModes (mcForms mc) pp twin
    slotted b = bindSlots (bdSlot b) (lentLoopIn lang pp) (bdBody b)
    settle b = bindConds lang sp (slotted b)

-- | The parameters each native manifold of a segment owns, by manifold.
seedsIn :: SerialManifold -> Int -> [Int]
seedsIn sm = \m -> Set.toList (Map.findWithDefault Set.empty m owned)
  where
    owned = ownedParams sm

-- | The transfer at every read and context argument of a form (OWN-2,
-- OWN-3, OWN-6, OWN-7).
decideReads :: MemberCaps -> PoolPlan -> SerialManifold -> SerialManifold
decideReads mc pp = decideTransfers (mcLang mc) (mcRefParam mc) (mcSinks mc pp) decide built
  where
    cheap = mcCheap mc
    decide _ _ h t _ r s
      | h == HRef = TLend
      | movesAt s, r == LastRead, not (cheap t) = TMove
      | otherwise = TKeep
    built _ held (NativeManifoldM _ _ _ form _) at =
      zipWithSame (\sr a@(Arg i _) -> contextTransfer (mcForms mc) cheap (held i) sr a) at (typeMofRs (manifoldContext form))

-- | The transfer of a native manifold's context argument as it is built,
-- given how the builder holds it and its sink and mark: an argument a
-- by-value form takes, or a capture of a closure that holds its captures
-- (OWN-3: a capture is read once, at the build, whatever a form may take).
contextTransfer :: FormCaps -> (TypeF -> Bool) -> Holding -> (Sink, VarRead) -> Arg TypeM -> Transfer
contextTransfer forms cheap h (s, r) (Arg _ t) = case t of
  Native tf -> transfer (takes && not (cheap tf))
  Function _ _ -> transfer takes
  _ -> TKeep
  where
    takes = s == SCapture || fcMoves forms t
    transfer mv
      | h == HRef = TLend
      | mv, movesAt s, r == LastRead = TMove
      | otherwise = TKeep

-- | The ownership check's view of a member under plan @pp@.
memberCheckCaps :: MemberCaps -> PoolPlan -> CheckCaps
memberCheckCaps mc pp =
  CheckCaps
    { ccLang = mcLang mc
    , ccTagAfterTake = mcTagAfterTake mc
    , ccRefParam = mcRefParam mc
    , ccTwoForm = twoFormOf pp
    , ccArgOwn = mcArgOwn mc
    }

-- | What a member does with a segment's forms: lower the by-reference form,
-- lower the by-value form of one manifold, and record faults, ownership
-- check violations, decisions left unset and shape faults ('segmentOf',
-- 'resegment').
data SegmentLower m a b = SegmentLower
  { slRef :: Prepared -> SerialManifold -> m a
  , slTwin :: Prepared -> NativeManifold -> m b
  , slFaults :: [MorlocError] -> m ()
  , slViolations :: [Text] -> m ()
  , slUndecided :: [Text] -> m ()
  , slShape :: [Text] -> m ()
  }

-- | Lower a segment in every form its pool emits, given the manifolds an
-- earlier segment already defined: each form prepared and decided, then
-- the by-reference form lowered and each by-value form after it, each
-- checked (OWN-1, OWN-2). Nothing where the segment is no 'Segment' or a
-- decision is left unset.
lowerSegment :: (Monad m) => MemberCaps -> PoolPlan -> Set.Set Int -> SerialManifold -> SegmentLower m a b -> m (Maybe (a, [b]))
lowerSegment mc pp before m0 sl = case segmentOf lang m0 >>= prepared of
  Left faults -> do
    slShape sl faults
    return Nothing
  Right (refForm, twinForms) -> case (concatMap prBound emitted, decideForms lang prBody demote lentFaults refForm twinForms) of
    ([], Right ((ref, dRef), twins)) -> do
      recordForced (slFaults sl) (map (takeConflict lang) (nubOrd (concatMap prConflicts emitted)) <> map driftFault (nubOrd (concatMap prDrift emitted)))
      a <- slRef sl ref (decidedBody dRef)
      recordForced (slViolations sl) (check ref dRef)
      bs <- mapM twinForm twins
      return (Just (a, bs))
    (bound, faults) -> do
      slUndecided sl (bound <> either id (const []) faults)
      return Nothing
    where
      emitted = refForm : twinForms
  where
    lang = mcLang mc
    prepared seg =
      let forms = segmentForms (mcForms mc) pp m0 (\pp' twin -> prepareForm mc pp' twin seg)
       in case (sfRef forms, partitionEithers (drop 1 (emittedForms before forms))) of
            (Right r, ([], ts)) -> Right (r, ts)
            (r, (ls, _)) -> Left (either id (const []) r <> concat ls)
    demote p = demoteRefCalls (spPool (prSegment p)) (mcArgOwn mc)
    lentFaults p
      | fcByValueLends (mcForms mc) = const []
      | otherwise = lentCallFaults lang (spPool (prSegment p)) (mcArgOwn mc)
    check p d = checkForm (memberCheckCaps mc (spPool (prSegment p))) (prTwin p) (decidedBody d)
    twinForm (p, d) = do
      b <- case [nm | nm@(NativeManifoldM m _ _ form _) <- nativeManifoldsUnder (RSM (decidedBody d)), Just m == prTwin p, twinOf form] of
        (nm : _) -> slTwin sl p nm
        [] -> error "morloc bug: a by-value form whose manifold is not in its segment"
      recordForced (slViolations sl) (check p d)
      return b
    twinOf form = fcPartialTwins (mcForms mc) || case form of
      ManifoldFull _ -> True
      _ -> False

-- | Record a list, each element evaluated first, unless it is empty.
recordForced :: (Monad m) => ([x] -> m ()) -> [x] -> m ()
recordForced f xs = foldr seq () xs `seq` unless (null xs) (f xs)

-- | A binding decision that the decided form would change.
driftFault :: (HasCallStack) => Text -> MorlocError
driftFault d = Fault Nothing (compilerBugMsg callStack ("binding does not settle on the decided form:" <+> pretty d))

-- | A let the plan takes but its form binds by reference.
takeConflict :: (HasCallStack) => Text -> Int -> MorlocError
takeConflict lang i = Fault Nothing (compilerBugMsg callStack (pretty lang <+> "let n" <> pretty i <+> "is taken but bound by reference"))
