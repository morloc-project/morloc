{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : OwnershipCheckTests
Description : Which reads 'checkNative' reports as seeing a taken payload
-}
module OwnershipCheckTests (ownershipCheckTests) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.Data.Zip (indexedFrom)
import Morloc.CodeGenerator.Ownership (changedSlots)
import Morloc.CodeGenerator.LetBind (bindLetsN)
import qualified Data.Text as T
import Morloc.CodeGenerator.OwnershipCheck (CheckCaps (..), checkForm, checkLastReadsNative, checkNative, checkOwnMoves)
import Morloc.Language (makeLang)
import Morloc.CodeGenerator.Projection (RootKind (..), TakeShape (..))
import Morloc.CodeGenerator.Grammars.Translator.Imperative (TakenPart (..), takenPartOf)

-- | A loop continue whose values fill the carried slots 1, 2, ... in order.
cont :: [ne] -> LoopBody ne se b
cont xs = LoopContinue (indexedFrom 1 xs)

-- | OWN-1 over the take and borrow decisions a member renders: let 10 takes
-- a field of 1, let 11 binds a reference to a field of 1.
ownershipCheckTests :: TestTree
ownershipCheckTests = testGroup "ownership checks" [takeCases, slotCases, markCases]

-- | Which carried slots a continue reassigns.
slotCases :: TestTree
slotCases =
  testGroup
    "carried slots a continue changes"
    [ testCase "a slot given itself is left alone" $
        slots (changedSlots [(1, rd 1, 'a'), (2, IntN fv 0, 'b')]) @?= [(2, 'b')]
    , testCase "a slot given another slot is changed" $
        slots (changedSlots [(1, rd 2, 'a'), (2, rd 1, 'b')]) @?= [(1, 'a'), (2, 'b')]
    ]
  where
    slots xs = [(i, v) | (i, v, _) <- xs]
    fv = FV (TV "a") (CV "a")
    rd i = letVarN (VarF fv) i KeptRead

-- | A read marked as a last read must be one (OWN-2), whatever marked it.
markCases :: TestTree
markCases =
  testGroup
    "a marked read is a last read"
    [ testCase "the only read of a let" $
        ok (nativeLetN 2 int (tup [lastRd 2]))
    , testCase "a read in either arm" $
        ok (nativeLetN 2 int (ifN ty (IntN fv 1) (tup [lastRd 2]) (lastRd 2)))
    , testCase "a test read by no arm" $
        ok (nativeLetN 2 int (ifN ty (lastRd 2) (IntN fv 1) (IntN fv 2)))
    , testCase "a read before the local is bound again" $
        ok (nativeLetN 2 int (nativeLetN 3 (tup [lastRd 2]) (nativeLetN 2 int (rd 2))))
    , testCase "a loop slot read by a continue" $
        ok (loopN ty [(1, int)] (LoopContinue [(1, tup [lastRd 1])]))
    , testCase "a read followed by another" $
        bad Map.empty (nativeLetN 2 int (nativeLetN 3 (tup [lastRd 2]) (rd 2)))
    , testCase "a read in the test of a conditional whose arm reads again" $
        bad Map.empty (nativeLetN 2 int (ifN ty (lastRd 2) (rd 2) (IntN fv 2)))
    , testCase "two reads in one step" $
        bad Map.empty (nativeLetN 2 int (tup [lastRd 2, rd 2]))
    , testCase "a later read of a reference into the value" $
        bad (Map.fromList [(11, [2])]) (nativeLetN 2 int (nativeLetN 11 (field 2) (nativeLetN 3 (tup [lastRd 2]) (rd 11))))
    , testCase "a read in a do block of a local bound outside it" $
        bad Map.empty (nativeLetN 2 int (DoBlockN ty (tup [lastRd 2])))
    , testCase "a read in a loop body of a local bound outside it" $
        bad Map.empty (nativeLetN 2 int (loopN ty [(1, int)] (LoopBase (tup [lastRd 2]))))
    , testCase "a read in a loop's guard" $
        bad Map.empty (loopN ty [(1, int)] (LoopIf (lastRd 1) (LoopBase int) (LoopBase int)))
    , testCase "a read of a value a do block bound by a let reads" $
        bad Map.empty (nativeLetN 2 int (nativeLetN 4 (DoBlockN ty (rd 2)) (tup [lastRd 2, rd 4])))
    , testCase "a move at a last read of an owned local" $
        checkOwnMoves (const True) (seg [LetVarON ty 2 LastRead TMove, LetVarON ty 3 KeptRead TKeep]) @?= []
    , testCase "a move at a read not marked last" $
        checkOwnMoves (const True) (seg [LetVarON ty 3 KeptRead TMove])
          @?= ["manifold 1: n3 is moved at a read not marked as its last (OWN-2)"]
    , testCase "a read with no decision" $
        checkOwnMoves (const True) (seg [rd 2]) @?= ["manifold 1: a read of n2 has no ownership decision"]
    , testCase "a read outside the manifolds checked" $
        checkOwnMoves (== 5) (seg [rd 2]) @?= []
    , testCase "the check of a form reports a move at a read not marked last" $
        assertBool "a move at a kept read" (any (T.isInfixOf "not marked as its last") (checkForm caps Nothing (seg [LetVarON ty 3 KeptRead TMove])))
    ]
  where
    caps = CheckCaps "C++" True (const True) (const Set.empty) (const AOwned)
    seg xs = SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot (SerializeS (SerialPrim fv PInt) (tup xs))
    ok e = checkLastReadsNative Map.empty Set.empty e @?= []
    bad aliases e = assertBool "a marked read that is not a last read" (not (null (checkLastReadsNative aliases Set.empty e)))
    fv = FV (TV "a") (CV "a")
    ty = VarF fv
    int = IntN fv 0
    rd i = letVarN ty i KeptRead
    lastRd i = letVarN ty i LastRead
    tup = TupleN (FV (TV "t") (CV "t"))
    field i = IntrinsicN ty IntrCtorField NoSlot [rd i, StrN fv "Link", IntN fv 1]

takeCases :: TestTree
takeCases =
  testGroup
    "no read sees a taken payload"
    -- a read of a value after its payload was taken
    [ testCase "spec-own-1-2" $
        bad (nativeLetN 10 (field 1) (tup [rd 10, rd 1]))
    -- a getter take out of a record leaves its other keys readable, not the
    -- record or the key taken (OWN-5)
    , testCase "a getter take" $ do
        bad (nativeLetN 10 (getK "k" 1) (tup [rd 10, rd 1]))
        bad (nativeLetN 10 (getK "k" 1) (tup [rd 10, getK "k" 1]))
        ok (nativeLetN 10 (getK "k" 1) (tup [rd 10, getK "j" 1]))
    -- a take out of a local that holds a part of a value takes that part's
    -- part, at its whole path from the value
    , testCase "a take through a local bound to a field" $ do
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "k" 1])))
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "l" 16])))
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (nativeLetN 13 (getK "k" 1) (tup [rd 10, rd 13]))))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "j" 1])))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "k" 16])))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, rd 16])))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, rd 1])))
        bad (nativeLetN 11 (getK "j" 1) (nativeLetN 10 (getK "k" 11) (tup [rd 10, rd 11])))
        bad (nativeLetN 16 (rd 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "k" 1])))
        ok (nativeLetN 16 (rd 1) (nativeLetN 10 (getK "k" 16) (tup [rd 10, getK "j" 1])))
    , testCase "a take through a local bound to a constructor's field" $ do
        ok (nativeLetN 16 (fieldK 1 0) (nativeLetN 10 (field 16) (tup [rd 10, field 1])))
        bad (nativeLetN 16 (fieldK 1 0) (nativeLetN 10 (field 16) (tup [rd 10, fieldK 1 0])))
    , testCase "a take through a local bound to a list or its element" $ do
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (elemField 16 0 1) (tup [rd 10, getK "k" 1])))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (elemField 16 0 1) (tup [rd 10, getK "j" 1])))
        bad (nativeLetN 16 (elemOf 1 0) (nativeLetN 10 (getK "k" 16) (tup [rd 10, elemOf 1 1])))
    -- two fields of what a local holds are two parts, however the local
    -- was read out of the value
    , testCase "two takes through one local" $ do
        ok (nativeLetN 16 (elemOf 1 0) (nativeLetN 10 (field 16) (nativeLetN 15 (fieldK 16 0) (tup [rd 10, rd 15]))))
        ok (nativeLetN 16 (fieldK 1 0) (nativeLetN 10 (field 16) (nativeLetN 15 (fieldK 16 0) (tup [rd 10, rd 15]))))
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 10 (field 16) (nativeLetN 15 (fieldK 16 0) (tup [rd 10, rd 15]))))
        bad (nativeLetN 16 (elemOf 1 0) (nativeLetN 10 (field 16) (nativeLetN 15 (field 16) (tup [rd 10, rd 15]))))
        bad (nativeLetN 16 (elemOf 1 0) (nativeLetN 10 (field 16) (tup [rd 10, elemOf 1 0])))
        bad (nativeLetN 16 (elemOf 1 0) (nativeLetN 10 (field 16) (tup [rd 10, elemOf 1 1])))
    -- a getter of two fields builds a value of its own
    , testCase "a take from a getter of two fields" $ do
        let two = PatN ty (PatGet (SelectorKey ("j", SelectorEnd) [("k", SelectorEnd)]) [] (NativeArgExpr (rd 1)))
            idx i j = PatN ty (PatGet (SelectorIdx (i, SelectorEnd) []) [] (NativeArgExpr (rd j)))
        ok (nativeLetN 12 two (nativeLetN 10 (idx 0 12) (nativeLetN 15 (idx 1 12) (tup [rd 10, rd 15]))))
        ok (nativeLetN 12 two (nativeLetN 10 (idx 0 12) (tup [rd 10, idx 1 12, getK "j" 1, rd 1])))
        bad (nativeLetN 12 two (nativeLetN 10 (idx 0 12) (tup [rd 10, idx 0 12])))
        bad (nativeLetN 12 two (nativeLetN 10 (idx 0 12) (tup [rd 10, rd 12])))
    -- a copy is a value of its own, whichever of the two is taken from
    , testCase "a take from a copy" $ do
        ok (nativeLetN 12 (getK "j" 1) (nativeLetN 10 (getK "k" 12) (tup [rd 10, getK "j" 1, rd 1])))
        ok (nativeLetN 12 (rd 1) (nativeLetN 10 (field 12) (tup [rd 10, field 1])))
        bad (nativeLetN 12 (getK "j" 1) (nativeLetN 10 (getK "k" 12) (tup [rd 10, getK "k" 12])))
    , testCase "a release take through a local bound to a field" $ do
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 14 (field 16) (tup [rd 14, getK "k" 1])))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 14 (field 16) (tup [rd 14, rd 16])))
        ok (nativeLetN 11 (getK "j" 1) (nativeLetN 14 (field 11) (tup [rd 14, getK "k" 1])))
        bad (nativeLetN 11 (getK "j" 1) (nativeLetN 14 (field 11) (tup [rd 14, getK "j" 1])))
    -- a take of a field of a list element is a take of the whole list, as
    -- the planner keys it ('takenPartOf')
    , testCase "an element field take" $ do
        bad (nativeLetN 10 (elemField 1 0 1) (tup [rd 10, elemField 1 0 0]))
        bad (nativeLetN 10 (elemField 1 0 1) (tup [rd 10, elemField 1 1 1]))
        bad (nativeLetN 10 (elemField 1 0 1) (tup [rd 10, rd 1]))
        takenPartOf (TakeElemCtor 0 "Link" 1) @?= Nothing
        takenPartOf (TakeElem 0) @?= Nothing
        takenPartOf (TakeCtor RootLet "Link" 1) @?= Just (CtorPart 1)
        takenPartOf (TakeField [Right "k"]) @?= Just (GetterPart [Right "k"])
    -- a tag test after a take reads only the tag, where the member allows it
    , testCase "spec-own-1-3" $ do
        ok (nativeLetN 10 (field 1) (tup [rd 10, tag 1]))
        assertBool "no tag test after a take" (not (null (checkNative False (bindLetsN mode (nativeLetN 10 (field 1) (tup [rd 10, tag 1]))))))
    -- the arm that does not take may read the value
    , testCase "spec-own-1-4" $
        ok (ifN ty (rd 2) (nativeLetN 10 (field 1) (rd 10)) (rd 1))
    -- a take and a read in one step, whose parts run in either order
    , testCase "spec-own-1-5" $
        bad (tup [nativeLetN 10 (field 1) (rd 10), rd 1])
    -- a reference into a value, read after the value's payload was taken
    , testCase "spec-own-1-6" $
        bad (nativeLetN 11 (field 1) (nativeLetN 10 (field 1) (tup [rd 10, rd 11])))
    -- a loop slot taken from is rebound by the back edge
    , testCase "spec-own-1-7" $ do
        ok (loop [(1, IntN fv 0)] (loopNLet 10 (field 1) (cont [rd 10])))
        bad (loop [(1, IntN fv 0)] (loopNLet 10 (field 1) (cont [tup [rd 10, rd 1]])))
    -- a body that may run more than once may not take from outside itself
    , testCase "spec-own-1-8" $
        bad (DoBlockN ty (nativeLetN 10 (field 1) (rd 10)))
    -- a value bound again after a take is a new value
    , testCase "spec-own-1-9" $
        ok (nativeLetN 10 (field 1) (nativeLetN 1 (IntN fv 0) (tup [rd 10, rd 1])))
    -- a body that may run more than once may take from what it binds itself
    , testCase "spec-own-1-10" $
        ok (DoBlockN ty (nativeLetN 1 (tup [IntN fv 0]) (nativeLetN 10 (field 1) (rd 10))))
    -- a take leaves a payload with another owner as it is (CPP-6), so a copy
    -- does not see it; a reference does
    , testCase "spec-own-1-11" $ do
        ok (nativeLetN 2 (rd 1) (nativeLetN 10 (field 1) (tup [rd 10, rd 2])))
        bad (nativeLetN 11 (rd 1) (nativeLetN 10 (field 1) (tup [rd 10, rd 11])))
    -- a body that may run later captures what it reads, so a later take is
    -- seen when it runs
    , testCase "spec-own-1-12" $
        bad (nativeLetN 3 (DoBlockN ty (rd 1)) (nativeLetN 10 (field 1) (tup [rd 10, rd 3])))
    -- a body that captured one part leaves the others to be taken
    , testCase "a take after a body captured another field" $ do
        ok (nativeLetN 16 (getK "j" 1) (nativeLetN 3 (DoBlockN ty (rd 16)) (nativeLetN 10 (getK "k" 1) (tup [rd 10, rd 3]))))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 3 (DoBlockN ty (rd 16)) (nativeLetN 10 (getK "j" 1) (tup [rd 10, rd 3]))))
        bad (nativeLetN 16 (getK "j" 1) (nativeLetN 3 (DoBlockN ty (tup [rd 16, rd 1])) (nativeLetN 10 (getK "k" 1) (tup [rd 10, rd 3]))))
        bad (nativeLetN 16 (fieldK 1 0) (nativeLetN 3 (DoBlockN ty (rd 16)) (nativeLetN 14 (field 1) (tup [rd 14, rd 3]))))
    -- a reference to an element of a list is a reference into the list
    , testCase "spec-own-1-13" $
        bad (nativeLetN 11 (IntrinsicN ty IntrListElem NoSlot [rd 1, IntN fv 0]) (nativeLetN 10 (field 1) (tup [rd 10, rd 11])))
    -- a let moved at its last read in a value being built is not read again
    , testCase "spec-own-1-15" $ do
        okMoving (nativeLetN 2 (IntN fv 0) (tup [lastRd 2]))
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (tup [lastRd 2]) (rd 2)))
    -- a move and another read of the same local in one step
    , testCase "spec-own-1-16" $
        badMoving (nativeLetN 2 (IntN fv 0) (tup [lastRd 2, rd 2]))
    -- a reference into a moved local sees the move; a copy of it does not
    , testCase "spec-own-1-17" $ do
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 11 (field 2) (nativeLetN 3 (tup [lastRd 2]) (rd 11))))
        okMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 12 (field 2) (nativeLetN 3 (tup [lastRd 2]) (rd 12))))
    -- every keeping position moves: a constructor, a record, an optional and
    -- a loop's next values
    , testCase "spec-own-1-18" $ do
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (VariantN ty "Link" 1 [lastRd 2]) (rd 2)))
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (RecordN NamRecord fv [] [(Key "a", lastRd 2)]) (rd 2)))
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (CoerceN CoerceToOptional ty (lastRd 2)) (rd 2)))
        badMoving (loopN ty [(1, IntN fv 0)] (loopNLet 2 (IntN fv 0) (cont [tup [lastRd 2, rd 2]])))
    -- a copy of a moved local is its own value; a reference into the copy is
    -- not a reference into what was moved, and the reverse
    , testCase "spec-own-1-19" $ do
        okMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 12 (rd 2) (tup [lastRd 2, rd 12])))
        badMoving (nativeLetN 1 (IntN fv 0) (nativeLetN 2 (rd 1) (nativeLetN 11 (field 2) (nativeLetN 3 (tup [lastRd 2]) (rd 11)))))
    -- a value moved after a body that may run later read it
    , testCase "spec-own-1-20" $
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 4 (DoBlockN ty (rd 2)) (tup [lastRd 2, rd 4])))
    -- a tag test after a move
    , testCase "spec-own-1-21" $
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (tup [lastRd 2]) (tag 2)))
    -- a let bound to a local at its last read, directly or at the end of a
    -- chain of lets, moves it, and the new let holds the value itself
    , testCase "spec-own-1-22" $ do
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (lastRd 2) (rd 2)))
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (nativeLetN 20 (IntN fv 1) (lastRd 2)) (rd 2)))
        okMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (lastRd 2) (tup [rd 3, rd 3])))
    -- a parameter taken by value moves at its last read like an owned let,
    -- into a value being built or a loop's start
    , testCase "spec-own-1-23" $ do
        okMoving (tup [bndVarN ty 2 LastRead])
        badMoving (nativeLetN 3 (tup [bndVarN ty 2 LastRead]) (bndVarN ty 2 KeptRead))
        badMoving (nativeLetN 3 (loopN ty [(1, bndVarN ty 2 LastRead)] (LoopBase (rd 1))) (bndVarN ty 2 KeptRead))
    -- a let lent from either of two locals reads both (OWN-10)
    , testCase "a let lent from two locals" $ do
        ok (nativeLetN 31 (rd 1) (nativeLetN 10 (field 2) (tup [rd 10, rd 31])))
        bad (nativeLetN 30 (rd 1) (nativeLetN 10 (field 2) (tup [rd 10, rd 30])))
        okMoving (nativeLetN 31 (rd 1) (nativeLetN 3 (tup [lastRd 2]) (rd 31)))
        badMoving (nativeLetN 30 (rd 1) (nativeLetN 3 (tup [lastRd 2]) (rd 30)))
    -- a let bound to a chain of lets that ends in a copy of another field
    -- of the arm holds that field, which the take left readable (CPP-6)
    , testCase "a chain ending in a copy of another field" $
        ok (nativeLetN 10 (field 1) (nativeLetN 12 (nativeLetN 13 (fieldK 1 0) (rd 13)) (tup [rd 12])))
    -- a let bound to a chain of lets that ends in a take holds what was
    -- taken, not a part of the value
    , testCase "a chain ending in a take" $ do
        ok (nativeLetN 12 (nativeLetN 10 (getK "k" 1) (rd 10)) (tup [rd 12, getK "j" 1]))
        ok (nativeLetN 12 (nativeLetN 10 (getK "k" 1) (nativeLetN 13 (rd 10) (rd 13))) (tup [rd 12, getK "j" 1]))
        bad (nativeLetN 12 (nativeLetN 10 (getK "k" 1) (rd 10)) (tup [rd 12, getK "k" 1]))
        bad (nativeLetN 12 (nativeLetN 10 (getK "k" 1) (rd 10)) (tup [rd 12, rd 1]))
    -- a take whose right-hand side reads into no local is reported
    , testCase "a take with no root" $
        bad (nativeLetN 10 (tup [IntN fv 0]) (rd 10))
    , testCase "a wrap reads its arguments" $ do
        badMoving (nativeLetN 2 (IntN fv 0) (SerialLetN 7 (DebugWrapS ty 1 [(Arg 2 (Native ty), SerialPrim fv PInt)] (SerializeS (SerialPrim fv PInt) (tup [lastRd 2]))) (IntN fv 0)))
        okMoving (SerialLetN 7 (DebugWrapS ty 1 [(Arg 2 (Serial ty), SerialPrim fv PInt)] (nativeLetS 2 (IntN fv 0) (SerializeS (SerialPrim fv PInt) (tup [lastRd 2])))) (IntN fv 0))
        okMoving (nativeLetN 2 (IntN fv 0) (SerialLetN 7 (CacheBodyS ty (SerialPrim fv PInt) "c" 1 [(Arg 2 (Native ty), SerialPrim fv PInt)] (SerializeS (SerialPrim fv PInt) (tup [lastRd 2]))) (IntN fv 0)))
    -- the packet of a value is not the native value deserialized from it
    , testCase "a packet passed on after the native value moves" $ do
        let nested t = SerialLetN 7 (ManS (SerialManifold 41 (makeLang "cpp" "cpp") (ManifoldFull [Arg 2 t]) HeadManifoldFormLocalForeign (SerializeS (SerialPrim fv PInt) (IntN fv 0)))) (IntN fv 0)
            after x = nativeLetN 2 (IntN fv 0) (nativeLetN 3 (call [lastRd 2]) x)
        okMoving (after (nested (L (SerialS ty))))
        okMoving (after (nested (L PassthroughS)))
        badMoving (after (nested (R ty)))
        badMoving (after (nested (LR (SerialS ty) ty)))
        okMoving (after (pool (Serial ty)))
        okMoving (after (pool Passthrough))
        badMoving (after (pool (Native ty)))
    -- a setter keeps its receiver
    , testCase "spec-own-1-24" $ do
        okMoving (nativeLetN 2 (IntN fv 0) (setK (lastRd 2)))
        badMoving (nativeLetN 2 (IntN fv 0) (nativeLetN 3 (setK (lastRd 2)) (rd 2)))
    -- a read whose decision moves it is a move wherever it sits
    , testCase "a move given to a sourced call" $ do
        okMoving (nativeLetN 3 (call [lastRd 2]) (rd 3))
        badMoving (nativeLetN 11 (field 2) (nativeLetN 3 (call [lastRd 2]) (rd 11)))
        badMoving (nativeLetN 3 (call [lastRd 2]) (rd 2))
    -- CPP-6
    , testCase "a release take" $ do
        ok (nativeLetN 11 (fieldK 1 0) (nativeLetN 10 (field 1) (tup [rd 10, rd 11])))
        bad (nativeLetN 11 (fieldK 1 0) (nativeLetN 14 (field 1) (tup [rd 14, rd 11])))
        bad (nativeLetN 14 (field 1) (tup [rd 14, fieldK 1 0]))
        bad (nativeLetN 14 (field 1) (tup [rd 14, rd 1]))
        ok (nativeLetN 13 (fieldK 1 0) (nativeLetN 14 (field 1) (tup [rd 14, rd 13])))
        ok (nativeLetN 2 (rd 1) (nativeLetN 14 (field 1) (tup [rd 14, rd 2])))
    , testCase "a call of a local function value is a read after its arguments" $ do
        ok (nativeLetN 11 (fieldK 1 0) (AppExeN ty (LocalCallP 11) [NativeArgExpr (nativeLetN 10 (field 1) (rd 10))]))
        bad (nativeLetN 11 (fieldK 1 0) (AppExeN ty (LocalCallP 11) [NativeArgExpr (nativeLetN 14 (field 1) (rd 14))]))
        bad (nativeLetN 11 (fieldK 1 0) (AppExeN ty (PapplyP 11) [NativeArgExpr (nativeLetN 14 (field 1) (rd 14))]))
        bad (nativeLetN 11 (fieldK 1 0) (nativeLetN 14 (field 1) (tup [rd 14, ExeN ty (LocalCallP 11)])))
    , testCase "a context argument moved as its manifold is built" $ do
        ok (nativeLetN 3 (ManN (built TMove)) (rd 3))
        bad (nativeLetN 3 (ManN (built TMove)) (rd 2))
        ok (nativeLetN 3 (ManN (built TKeep)) (rd 2))
    ]
  where
    getK k i = PatN ty (PatGet (SelectorKey (k, SelectorEnd) []) [] (NativeArgExpr (rd i)))
    call xs = AppExeN ty (SrcCallP (Written 0) (Source (SrcName "f") (makeLang "cpp" "cpp") Nothing (EV "f") Nothing [] [] False False False)) (map NativeArgExpr xs)
    pool t = SerialLetN 7 (AppPoolS ty (PoolCall 42 (Socket (makeLang "py" "py") "pipe-py") ForeignCall [Arg 2 t]) []) (IntN fv 0)
    built o = NativeManifoldM 40 (makeLang "cpp" "cpp") (Modes FormRef [] ResultOwned [(LastRead, o)]) (ManifoldFull [Arg 2 (R ty)]) (IntN fv 0)
    ok e = checkNative True (bindLetsN mode e) @?= []
    okMoving e = checkNative True (moving (bindLetsN mode e)) @?= []
    badMoving e = assertBool "a read sees a moved local" (not (null (checkNative True (moving (bindLetsN mode e)))))
    -- the last reads of local 2 move it
    moving = mmap (defaultValue {mapNativeExpr = moveRead})
    moveRead x = case x of
      LetVarON t 2 LastRead _ -> LetVarON t 2 LastRead TMove
      BndVarON t 2 LastRead _ -> BndVarON t 2 LastRead TMove
      _ -> x
    lastRd i = letVarN ty i LastRead
    bad e = assertBool "a read sees a taken payload" (not (null (checkNative True (bindLetsN mode e))))
    mode i _
      | i == 10 = LetTake (TakeOne KeepArm)
      | i == 15 = LetTake (TakeOne KeepArm)
      | i `elem` [11, 16] = LetBorrow
      | i == 14 = LetTake (TakeOne ReleaseArm)
      | i == 30 = LetLent LentCall (Set.fromList [1, 2])
      | i == 31 = LetLent LentCall (Set.singleton 1)
      | otherwise = LetCopy
    fv = FV (TV "a") (CV "a")
    ty = VarF fv
    rd i = letVarN ty i KeptRead
    tup = TupleN (FV (TV "t") (CV "t"))
    field i = IntrinsicN ty IntrCtorField NoSlot [rd i, StrN fv "Link", IntN fv 1]
    fieldK i k = IntrinsicN ty IntrCtorField NoSlot [rd i, StrN fv "Link", IntN fv k]
    elemOf i j = IntrinsicN ty IntrListElem NoSlot [rd i, IntN fv j]
    elemField i j k = IntrinsicN ty IntrCtorField NoSlot [IntrinsicN ty IntrListElem NoSlot [rd i, IntN fv j], StrN fv "Link", IntN fv k]
    tag i = IntrinsicN ty IntrTagTest NoSlot [rd i, StrN fv "Link"]
    setK r = PatN ty (PatSet (SelectorKey ("k", SelectorEnd) []) (NativeArgExpr r) (NativeArgExpr (IntN fv 2) :| []))
    loop starts body = loopN ty starts body
