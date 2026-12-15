{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : LetBindTests
Description : How the C++ and Rust binding passes bind each native let
-}
module LetBindTests (letBindTests) where

import qualified Control.Monad.State.Strict as CMS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Forms (bindConds)
import Morloc.CodeGenerator.LetBind (Enclosing (..), bindLets, enclosedLets, letBinds, unboundLets)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (BindCaps (..), CondLet (..), FieldTakes (..), LentResult (..), OwnCaps (..), PoolPlan (..), RefModel (..), SegmentLets (..), condLetsIn, settleLets, condParts, emptyPoolPlan, freshBase, manifoldSigs, nativeLets, planPool, readsInPlace, segmentPlan)
import Morloc.CodeGenerator.OwnershipCheck (checkNative)
import Morloc.CodeGenerator.Pools.CAbi.Members.Cpp (CppTypeScope (..), cheapFaults, cppBindCaps, cppCheapType, cppMemberCapsOf)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (ProjectionTakes (..), RNode (..), projectionTakes, moveWalk, refersInto, rnodeChildren, rnodeNames)
import Morloc.CodeGenerator.Prepare (Binding (..), BindStage (..), MemberCaps (..), Prepared (..), SegmentLower (..), bindSegment, contextTransfer, lowerSegment, memberCheckCaps, prepareForm)
import Morloc.CodeGenerator.Sinks (Sink (..))
import Morloc.CodeGenerator.OwnershipCheck (checkForm)
import Morloc.CodeGenerator.Projection (Place (..), placeOf)
import Morloc.CodeGenerator.CallOrder (orderCallArgs, orderSegments)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (rustBindCaps)
import Morloc.CodeGenerator.ReadOwn (validateBound)
import Morloc.CodeGenerator.TakeGroups (TakeModel (..), takeGroups)
import Morloc.CodeGenerator.SegmentShape (Segment, poolSegments, resegment, segmentBody, segmentOf)
import Morloc.Data.Zip (zipSame)
import Morloc.Language (makeLang)
import qualified Morloc.BaseTypes as BT

letBindTests :: TestTree
letBindTests = testGroup "native let bindings" [shapeCases, consumeCases, cppCases, rustCases, capCases, borrowTakeCases, inPlaceCases, orderCases, takeGroupCases, unsetCases, checkCases, settleCases, releaseCases]

-- | The shape a segment must have before it is planned: each native let
-- and loop slot index bound once, nested manifolds included, and one body
-- per manifold.
shapeCases :: TestTree
shapeCases =
  testGroup
    "segment shape"
    [ testCase "a let index bound in two manifolds is rejected" $
        faults sharedLet @?= ["C++: local n20 is bound in more than one place, in manifolds m2, m3"]
    , testCase "a let index bound at two sites of one manifold and in another names each manifold once" $
        faults sharedAtSites @?= [twice "m3", "C++: local n20 is bound in more than one place, in manifolds m3, m4"]
    , testCase "a segment that is rejected is never planned, and is a shape fault" $ do
        let record = SegmentLower (\_ _ -> pure ()) (\_ _ -> pure ()) (\_ -> pure ()) (\_ -> pure ()) (\us -> CMS.modify (<> map ("unset: " <>) us)) (\fs -> CMS.modify (<> fs))
            unplanned = cppCaps {mcBind = BindBeforeModes (\_ _ -> error "planned")}
            (lowered, recorded) = CMS.runState (lowerSegment unplanned emptyPoolPlan Set.empty sharedLet record) []
        fmap (const ()) lowered @?= Nothing
        recorded @?= faults sharedLet
    , testCase "a let index bound in both arms of one manifold's conditional is rejected" $
        faults twoArms @?= ["C++ manifold m2: n9 names 2 locals"]
    , testCase "a loop slot index carried in two manifolds is rejected" $
        faults twoLoops @?= ["C++: local n40 is bound in more than one place, in manifolds m2, m3"]
    , testCase "a native manifold reached at two sites with different bodies is rejected" $
        faults (twoSites (tup [IntN fv 2])) @?= [twice "m3"]
    , testCase "a native manifold reached at two sites with one body is rejected" $
        faults (twoSites (tup [IntN fv 1])) @?= [twice "m3"]
    , testCase "a manifold reached at three sites is named once" $
        faults threeSites @?= [twice "m3"]
    , testCase "a serial manifold reached at two sites is rejected" $
        faults serialTwice @?= [twice "s5"]
    , testCase "a serial and a native manifold of one index in a segment are rejected" $
        faults wrapped @?= ["C++: s5 and m5 are both manifolds of one segment"]
    , testCase "a serial and a native manifold of one index in a pool are rejected" $
        either id (const []) (poolSegments "C++" [serialTwiceFree, rootWith (nativeManifold 5 cpp (ManifoldFull []) (tup [IntN fv 1]))])
          @?= ["C++: s5 and m5 are both manifolds of one pool"]
    , testCase "a form of a segment reaching a manifold at two sites is rejected" $ do
        either id (const []) (resegment "C++" (seg oneSite) markedSites) @?= [twice "m3"]
        either id (const []) (resegment "C++" (seg oneSite) serialTwice) @?= [twice "s5"]
        filter (T.isInfixOf "site") (validateBound "C++" markedSites) @?= [twice "m3"]
    , testCase "a form of a segment is checked for its indices" $
        either id (const []) (resegment "C++" (seg oneSite) sharedLet)
          @?= ["C++: local n20 is bound in more than one place, in manifolds m2, m3"]
    , testCase "a serial let index bound in two manifolds is accepted" $
        faults serialLets @?= []
    , testCase "a parameter out of scope at its site and bound in another manifold is rejected" $
        faults paramElsewhere @?= ["C++: parameter n12 of m3 is not in scope at its site and is bound in more than one place, in manifolds m3, m2"]
    , testCase "parameters of two manifolds out of scope at their sites are rejected" $
        faults paramsTwice @?= ["C++: parameter n12 of m2, m3 is not in scope at its site and is bound in more than one place, in manifolds m2, m3"]
    , testCase "a parameter in scope at its site names the caller's local" $
        faults paramInScope @?= []
    , testCase "a parameter bound nowhere else is accepted" $
        faults (rootWith (nativeManifold 2 cpp (ManifoldPart [] [Arg 12 ty]) (rd 12))) @?= []
    , testCase "a bound parameter whose index is in scope at its site is rejected" $ do
        faults (boundInScope (ManifoldPart [] [Arg 12 ty])) @?= ["C++: local n12 is bound in more than one place, in manifolds m2, m3"]
        faults (boundInScope (ManifoldPass [Arg 12 ty])) @?= ["C++: local n12 is bound in more than one place, in manifolds m2, m3"]
    , testCase "bound parameters of two manifolds of one index are rejected" $
        faults (inRoot (nativeManifold 2 cpp (ManifoldPass [Arg 12 ty]) (rd 12)) (nativeManifold 3 cpp (ManifoldPass [Arg 12 ty]) (rd 12)))
          @?= ["C++: local n12 is bound in more than one place, in manifolds m2, m3"]
    , testCase "a nested let of a root parameter's index is rejected" $
        faults (SerialManifold 1 cpp (ManifoldFull [Arg 10 (R ty)]) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull []) (nativeLetN 10 (tup [IntN fv 1]) (rd 10)))) (ReturnS (LetVarS Nothing 0))))
          @?= ["C++: local n10 is bound in more than one place, in manifolds s1, m2"]
    , testCase "a nested manifold reading a root parameter as context is accepted" $
        faults (SerialManifold 1 cpp (ManifoldFull [Arg 10 (R ty)]) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (manifold 2 (rd 10))) (ReturnS (LetVarS Nothing 0))))
          @?= []
    ]
  where
    faults sm = either id (const []) (segmentOf "C++" sm)
    twice m = "C++: manifold " <> m <> " is reached at more than one site in one segment"
    cpp = makeLang "cpp" "cpp"
    scope = CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty Map.empty Map.empty Map.empty
    cppCaps = cppMemberCapsOf scope (const True) False
    -- the root binds 10, which each manifold takes as a context argument
    inRoot a b = SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 10 (tup [IntN fv 0]) (nativeLetS 30 (ManN a) (nativeLetS 31 (ManN b) (ReturnS (LetVarS Nothing 0)))))
    manifold m = nativeManifold m cpp (ManifoldFull [Arg 10 (R ty)])
    sharedLet = inRoot (manifold 2 (nativeLetN 20 (field 10) (rd 20))) (manifold 3 (nativeLetN 20 (field 10) (rd 20)))
    twoLoops = inRoot (manifold 2 loop) (manifold 3 loop)
    loop = loopN ty [(40, bndVarN ty 10 KeptRead)] (LoopBase (rd 40))
    twoArms =
      inRoot
        (manifold 2 (ifN ty (rd 10) (nativeLetN 9 (tup [IntN fv 1]) (rd 9)) (nativeLetN 9 (tup [IntN fv 2]) (rd 9))))
        (manifold 3 (rd 10))
    -- manifold 3 is called at two sites in manifold 2, its second body
    -- building @other@
    twoSites other =
      inRoot
        (manifold 2 (nativeLetN 41 (ManN (manifold 3 (tup [IntN fv 1]))) (nativeLetN 42 (ManN (manifold 3 other)) (rd 42))))
        (manifold 4 (rd 10))
    sharedAtSites =
      inRoot
        (manifold 2 (nativeLetN 41 (ManN (manifold 3 (nativeLetN 20 (field 10) (rd 20)))) (nativeLetN 42 (ManN (manifold 3 (nativeLetN 20 (field 10) (rd 20)))) (rd 42))))
        (manifold 4 (nativeLetN 20 (field 10) (rd 20)))
    threeSites =
      inRoot
        (manifold 2 (nativeLetN 41 (ManN (manifold 3 (tup [IntN fv 1]))) (nativeLetN 42 (ManN (manifold 3 (tup [IntN fv 2]))) (nativeLetN 43 (ManN (manifold 3 (tup [IntN fv 3]))) (rd 43)))))
        (manifold 4 (rd 10))
    -- manifold 3, called at two sites in manifold 2 with the context
    -- argument n10, read last at the first site and moved there
    markedSites =
      inRoot
        (manifold 2 (nativeLetN 41 (ManN (marked LastRead TMove)) (nativeLetN 42 (ManN (marked KeptRead TKeep)) (rd 42))))
        (manifold 4 (rd 10))
    marked r t = NativeManifoldM 3 cpp (Modes FormRef [] ResultOwned [(r, t)]) (ManifoldFull [Arg 10 (R ty)]) (tup [IntN fv 1])
    serialLets =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (SerialLetS 60 (ManS (serialAt 5)) (ManS (serialAt 6)))
    serialAt k = SerialManifold k cpp (ManifoldFull []) HeadManifoldFormLocalRoot (SerialLetS 50 (LetVarS Nothing 0) (ReturnS (LetVarS Nothing 50)))
    serialTwiceFree =
      SerialManifold 2 cpp (ManifoldFull []) HeadManifoldFormLocalRoot (ManS (serialAt 5))
    serialTwice =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (SerialLetS 60 (ManS (serialAt 5)) (ManS (serialAt 5)))
    oneSite = inRoot (manifold 2 (rd 10)) (manifold 4 (rd 10))
    rootWith a = SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN a) (ReturnS (LetVarS Nothing 0)))
    reads12 m = nativeManifold m cpp (ManifoldFull [Arg 12 (R ty)]) (rd 12)
    paramElsewhere = inRoot (nativeManifold 2 cpp (ManifoldFull []) (nativeLetN 12 (tup [IntN fv 1]) (rd 12))) (reads12 3)
    paramsTwice = inRoot (reads12 2) (reads12 3)
    boundInScope form = rootWith (nativeManifold 2 cpp (ManifoldFull []) (nativeLetN 12 (tup [IntN fv 1]) (nativeLetN 13 (ManN (nativeManifold 3 cpp form (rd 12))) (rd 13))))
    paramInScope = rootWith (nativeManifold 2 cpp (ManifoldFull []) (nativeLetN 12 (tup [IntN fv 1]) (nativeLetN 13 (ManN (reads12 3)) (rd 13))))
    wrapped =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (ManS (SerialManifold 5 cpp (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (nativeManifold 5 cpp (ManifoldFull []) (tup [IntN fv 1]))) (ReturnS (LetVarS Nothing 0)))))

-- | Which payload projections take their part (OWN-5): a subject is fresh
-- only in the manifold whose let builds it.
consumeCases :: TestTree
consumeCases =
  testGroup
    "consumable projections"
    [ testCase "a field of a fresh let in its own manifold is taken" $
        taken (inCaller (nativeLetN 7 (fieldOf 5) (rd 7))) @?= Set.singleton 7
    , testCase "a closure passed to a call does not take a field of its caller's fresh let" $
        taken (inCaller (nativeLetN 6 (AppExeN ty (RecCallP 9 Nothing) [NativeArgManifold (closure (ManifoldPart [Arg 5 (R variantT)] [Arg 8 ty]))]) (rd 6))) @?= Set.empty
    , testCase "a nested manifold does not take a field of its caller's fresh let" $
        taken (inCaller (nativeLetN 6 (ManN (closure (ManifoldFull [Arg 5 (R variantT)]))) (rd 6))) @?= Set.empty
    , testCase "a field of a shared arm only read is taken where its copy costs nothing (OWN-5)" $ do
        takenCheap (aliasRead intT) @?= Set.singleton 7
        takenCheap (aliasRead ty) @?= Set.empty
    , testCase "a take does not release an arm a field read before it is still called through" $ do
        releasedCheap (calledAfter (\x -> AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr x])) @?= Set.singleton 7
        releasedCheap (calledAfter (\x -> AppExeN ty (LocalCallP 6) [NativeArgExpr x])) @?= Set.empty
    , testCase "a take inside an argument does not release an arm the call then reads through a field" $ do
        releasedCheap (calledAround (RecCallP 9 Nothing)) @?= Set.singleton 7
        releasedCheap (calledAround (LocalCallP 6)) @?= Set.empty
        releasedCheap (calledAround (PapplyP 6)) @?= Set.empty
    , testCase "a cheap field of a shared arm that does not release it is no take of the plan" $ do
        takenCheap (cheapThenField intT) @?= Set.empty
        releasedCheap (cheapThenField intT) @?= Set.empty
    , testCase "a call of a local function value or its partial application names it" $
        map (rnodeNames 6 . RN) [AppExeN ty (LocalCallP 6) [], ExeN ty (LocalCallP 6), AppExeN ty (PapplyP 6) [], AppExeN ty (LocalCallP 5) []]
          @?= [True, True, True, False]
    ]
  where
    cpp = makeLang "cpp" "cpp"
    settled cheap sm = settleLets (projectionTakes False (\_ _ _ -> False) (const True) cheap (const Set.empty) (const False) (seg sm)) Set.empty Map.empty Map.empty
    taken = sgTakes . settled (const False)
    takenCheap = sgTakes . settled (== intT)
    releasedCheap = sgReleases . settled (== intT)
    -- let 6 binds field 0 of let 5, an alias of a fresh let 4, and let 7
    -- field 1; @end@ ends the body with let 7 passed to a call
    calledAfter end =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull [])
          (nativeLetN 4 (VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]])
            (nativeLetN 5 (rdV 4)
              (nativeLetN 6 (IntrinsicN ty IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 0])
                (nativeLetN 7 (IntrinsicN intT IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 1])
                  (end (letVarN intT 7 KeptRead))))))))
          (ReturnS (LetVarS Nothing 0)))
    -- let 6 binds field 0 of let 5, an alias of a fresh let 4; @exe@ is
    -- called on an argument that binds let 7 to field 1
    calledAround exe =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull [])
          (nativeLetN 4 (VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]])
            (nativeLetN 5 (rdV 4)
              (nativeLetN 6 (IntrinsicN ty IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 0])
                (AppExeN ty exe
                  [NativeArgExpr (nativeLetN 7 (IntrinsicN intT IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 1]) (letVarN intT 7 KeptRead))]))))))
          (ReturnS (LetVarS Nothing 0)))
    -- let 6 binds cheap field 1 of let 5, an alias of a fresh let 4, then
    -- let 7 field 0, both only read
    cheapThenField t =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull [])
          (nativeLetN 4 (VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]])
            (nativeLetN 5 (rdV 4)
              (nativeLetN 6 (IntrinsicN t IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 1])
                (nativeLetN 7 (IntrinsicN ty IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 0])
                  (AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr (letVarN t 6 KeptRead), NativeArgExpr (letVarN ty 7 KeptRead)])))))))
          (ReturnS (LetVarS Nothing 0)))
    -- let 5 aliases a fresh let 4; let 7 reads a field of it that a call
    -- only reads
    aliasRead t =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull [])
          (nativeLetN 4 (VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]])
            (nativeLetN 5 (rdV 4)
              (nativeLetN 7 (IntrinsicN t IntrCtorField NoSlot [rdV 5, StrN fv "A", IntN fv 0])
                (AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr (letVarN t 7 KeptRead)]))))))
          (ReturnS (LetVarS Nothing 0)))
    fieldOf i = IntrinsicN ty IntrCtorField NoSlot [rdV i, StrN fv "A", IntN fv 0]
    inCaller body =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull []) (nativeLetN 5 (VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]]) body))) (ReturnS (LetVarS Nothing 0)))
    closure form = nativeManifold 3 cpp form (nativeLetN 7 (fieldOf 5) (rd 7))

cppCases :: TestTree
cppCases =
  testGroup
    "C++"
    [ testCase "a value that is not a place is copied" $ mode 10 @?= LetCopy
    , testCase "a field of a live value is a reference" $ mode 11 @?= LetBorrow
    , testCase "a let bound once naming a reference is a reference" $ mode 12 @?= LetBorrow
    , testCase "a scalar part is copied" $ mode 13 @?= LetCopy
    , testCase "a planned take out of an owned value takes" $ mode 14 @?= LetTake (TakeOne KeepArm)
    , testCase "a planned take out of a reference is a reference" $ mode 15 @?= LetBorrow
    , testCase "a call's lent result is read in place" $ mode 16 @?= LetLent LentCall (Set.singleton 10)
    , testCase "a conditional's lent value is read in place" $ mode 17 @?= LetLent LentCond (Set.singleton 10)
    , testCase "every let is bound" $ unboundLets bound @?= []
    , testCase "a take the plan releases carries the release" $
        modeOf 14 (cppBind released sm) @?= LetTake (TakeOne ReleaseArm)
    , testCase "a let naming a parameter is a reference only where its own manifold takes it by reference" $
        [(i, b) | (i, _, b) <- letBinds (cppBind byValue3 twoAliases), i `elem` [20, 21]]
          @?= [(20, Bind LetBorrow), (21, Bind LetCopy)]
    , testCase "a loop slot is a reference only where its own manifold takes its start by reference" $
        [slot enc i | (enc, i) <- zipSame [enc | (enc@(InNative _), _) <- enclosedLets twoLoops] [40, 41]] @?= [SlotBorrowed, SlotOwned]
    , testCase "a let naming a parameter its manifold takes by reference is a reference, whatever the caller binds there" $
        modeOf 20 (cppBind emptyPoolPlan callerCopy) @?= LetBorrow
    , testCase "a part of a parameter is taken only where its own manifold takes the parameter by value" $
        [(i, b) | (i, _, b) <- letBinds (cppBind (takesAt [(1, 20), (1, 21)] byValue3) (twoManifolds (partOf10 20) (partOf10 21))), i `elem` [20, 21]]
          @?= [(20, Bind LetBorrow), (21, Bind (LetTake (TakeOne KeepArm)))]
    , testCase "a loop slot starting from a let that is not a parameter is owned" $ do
        [bdSlot (bindWith cppBC emptyPoolPlan mempty partLoop) enc 40 | (enc@(InNative _), _) <- enclosedLets partLoop] @?= [SlotOwned]
        [bdSlot (bindWith cppBC lent9 mempty partLoop) enc 40 | (enc@(InNative _), _) <- enclosedLets partLoop] @?= [SlotOwned]
    , testCase "a let naming a loop slot the manifold owns is a copy" $
        modeOf 41 (cppBind lent9 partLoop) @?= LetCopy
    , testCase "a segment's conditional parts are those of the lent results of its own manifolds" $ do
        let lentParts = emptyPoolPlan {ppSigs = manifoldSigs Map.empty Map.empty Map.empty (Map.singleton 7 (LentResult [] ty [] Set.empty Set.empty (Set.singleton 33)))}
            within = SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (nativeManifold 7 (makeLang "cpp" "cpp") (ManifoldFull []) (nativeLetN 33 (tup [IntN fv 1]) (rd 33)))) (ReturnS (LetVarS Nothing 0)))
            elsewhere = SerialManifold 5 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (nativeManifold 8 (makeLang "cpp" "cpp") (ManifoldFull []) (nativeLetN 33 (tup [IntN fv 1]) (rd 33)))) (ReturnS (LetVarS Nothing 0)))
        condParts (segmentPlan lentParts (seg within)) @?= Set.singleton 33
        condParts (segmentPlan lentParts (seg elsewhere)) @?= Set.empty
    ]
  where
    partOf10 i = nativeLetN i (IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT 10 KeptRead, StrN fv "A", IntN fv 1]) (rd i)
    lent9 = lentAt (1, 9) (2, Set.singleton 8) emptyPoolPlan
    -- slot 40 starts from let 9, a field of let 8
    partLoop =
      native1
        ( nativeLetN 8 (tup [IntN fv 1])
            (nativeLetN 9 (field 8) (loopN ty [(40, rd 9)] (LoopBase (nativeLetN 41 (rd 40) (rd 41)))))
        )
    native1 body =
      SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 (makeLang "cpp" "cpp") (ManifoldFull []) body)) (ReturnS (LetVarS Nothing 0)))
    -- the caller binds 10; manifold 2 has a parameter 10
    callerCopy =
      SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 10 (tup [IntN fv 1])
            (nativeLetS 30 (ManN (paramOf 2 (nativeLetN 20 (bndVarN ty 10 KeptRead) (rd 20)))) (ReturnS (LetVarS Nothing 0)))
        )
    byValue3 = emptyPoolPlan {ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    -- manifolds 2 and 3 both have a parameter 10, which the caller binds
    twoManifolds a b =
      SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 10 (tup [IntN fv 1]) (nativeLetS 30 (ManN (paramOf 2 a)) (nativeLetS 31 (ManN (paramOf 3 b)) (ReturnS (LetVarS Nothing 0)))))
    paramOf m = nativeManifold m (makeLang "cpp" "cpp") (ManifoldFull [Arg 10 (R ty)])
    twoAliases = twoManifolds (nativeLetN 20 (bndVarN ty 10 KeptRead) (rd 20)) (nativeLetN 21 (bndVarN ty 10 KeptRead) (rd 21))
    twoLoops = twoManifolds (loop 40) (loop 41)
    loop i = loopN ty [(i, bndVarN ty 10 KeptRead)] (LoopBase (rd i))
    slot = bdSlot (bindWith cppBC byValue3 mempty twoLoops)
    released = onSegment 1 (\l -> l {sgReleases = Set.singleton 14}) pp
    pp =
      onSegment 1 (\l -> l {sgCondLets = Map.singleton 17 (CondLet (Set.singleton 10) ty Set.empty Set.empty Set.empty)}) $
        lentAt (1, 16) (2, Set.singleton 10) (takesAt [(1, 14), (1, 15)] emptyPoolPlan)
    sm =
      segment
        [ (10, tup [IntN fv 1])
        , (11, field 10)
        , (12, rd 11)
        , (13, IntrinsicN intT IntrCtorField NoSlot [rdV 10, StrN fv "A", IntN fv 1])
        , (14, IntrinsicN ty IntrCtorField NoSlot [rdV 10, StrN fv "A", IntN fv 2])
        , (15, field 11)
        , (16, tup [rd 10])
        , (17, ifN ty (rd 10) (rd 10) (rd 10))
        ]
    bound = cppBind pp sm
    mode i = modeOf i bound

rustCases :: TestTree
rustCases =
  testGroup
    "Rust"
    [ testCase "the first let of a take group takes the group" $ mode 10 @?= LetTake (TakeFirst takeGroup)
    , testCase "another let of a take group is taken with it" $ mode 11 @?= LetTake TakeMember
    , testCase "a planned take of a field of an unborrowed local takes" $ mode 12 @?= LetTake (TakeOne KeepArm)
    , testCase "a part the manifold does not borrow is copied" $ mode 14 @?= LetCopy
    , testCase "a let is a reference only where its own manifold borrows" $
        [(i, b) | (i, _, b) <- letBinds perManifold, i `elem` [20, 21]] @?= [(20, Bind LetBorrow), (21, Bind LetCopy)]
    , testCase "no let of a manifold with take groups is taken and borrowed" $
        bdConflicts (bindWith (rustBindCaps caps) pp takes sm) @?= []
    , testCase "a take of a reference is listed as a conflict and bound as a reference" $ do
        let refGroup = TakeGroup 10 variantT "A" [(25, 1)]
            ownGroup = TakeGroup 11 variantT "A" [(26, 1)]
            conflictGroups = FieldTakes (Map.fromList [(20, refGroup), (21, ownGroup)]) Set.empty
        bdConflicts (bindWith (rustBindCaps caps) byValue3 conflictGroups twoManifolds) @?= [20]
        [(i, b) | (i, _, b) <- letBinds (bdBody (bindWith (rustBindCaps caps) byValue3 conflictGroups twoManifolds)), i `elem` [20, 21]]
          @?= [(20, Bind LetBorrow), (21, Bind (LetTake (TakeFirst ownGroup)))]
    , testCase "a group take of a let a serial manifold's plan borrows is listed as a conflict" $ do
        let serialGroup = FieldTakes (Map.singleton 21 (TakeGroup 10 variantT "A" [(22, 2)])) Set.empty
        bdConflicts (bindWith (rustBindCaps caps) emptyPoolPlan serialGroup serialParts) @?= [21, 22]
    ]
  where
    serialParts =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull [Arg 10 (R variantT)]) HeadManifoldFormLocalRoot
        (nativeLetS 21 (partOf10 1) (nativeLetS 22 (partOf10 2) (ReturnS (LetVarS Nothing 0))))
    partOf10 k = IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT 10 KeptRead, StrN fv "A", IntN fv k]
    takeGroup = TakeGroup 9 variantT "A" [(10, 1), (11, 2)]
    takes = FieldTakes (Map.singleton 10 takeGroup) Set.empty
    pp = takesAt [(1, 12)] emptyPoolPlan
    -- in a native manifold, where the group's lets are no references
    sm =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            ( ManN
                ( nativeManifold 2 (makeLang "rust" "rs") (ManifoldFull [])
                    ( foldr
                        (uncurry nativeLetN)
                        (rd 0)
                        [ (8, tup [IntN fv 1])
                        , (14, field 8)
                        , (9, tup [IntN fv 1])
                        , (10, IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1])
                        , (11, IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 2])
                        , (12, IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 3])
                        ]
                    )
                )
            )
            (ReturnS (LetVarS Nothing 0))
        )
    mode i = modeOf i (bdBody (bindWith (rustBindCaps caps) pp takes sm))
    -- let n20 in manifold 2, a part of parameter 10 it takes by reference,
    -- and let n21 in manifold 3, a part of parameter 11 it takes by value
    perManifold = bdBody (bindWith (rustBindCaps caps) byValue3 mempty twoManifolds)
    byValue3 = emptyPoolPlan {ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    twoManifolds =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (partOf 2 10 20)) (nativeLetS 31 (ManN (partOf 3 11 21)) (ReturnS (LetVarS Nothing 0))))
    partOf m p i =
      nativeManifold m (makeLang "rust" "rs") (ManifoldFull [Arg p (R variantT)])
        (nativeLetN i (IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT p KeptRead, StrN fv "A", IntN fv 1]) (rd i))
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}

-- | Call arguments that read one local bound ahead of the call (EVAL-2).
orderCases :: TestTree
orderCases =
  testGroup
    "call argument order"
    [ testCase "sibling manifolds bind their hoisted lets under distinct indices" $ do
        let fresh = filter (`notElem` map fst (nativeLets siblings)) (map fst (nativeLets (orderCallArgs (const False) 0 siblings)))
        length fresh @?= 2
        length (Set.fromList fresh) @?= 2
    , testCase "a let hoisted into an arm of a lent conditional keeps it lent" $ do
        let pp = planPool caps [seg lentArm]
            ordered = either (error . show) (map segmentBody) (orderSegments "test" (const False) [seg lentArm])
            ppo = planPool caps (map seg ordered)
        condLetKeys pp @?= Map.singleton 1 [17]
        condLetKeys ppo @?= Map.singleton 1 [17]
        assertBool "no hoist" (sum (map (length . nativeLets) ordered) > length (nativeLets lentArm))
        map (condModes . conds ppo) ordered @?= [condModes (conds pp lentArm)]
        assertBool "not lent" (all (all isLent . condModes . conds ppo) ordered)
    , testCase "a function's local and remote-worker segments are planned apart" $ do
        let remote = SerialManifold 1 rust (ManifoldFull []) HeadManifoldFormRemoteWorker (nativeLetS 30 (ManN (nativeManifold 2 rust (ManifoldFull []) (nativeLetN 17 (tup [IntN fv 1]) (rd 17)))) (ReturnS (LetVarS Nothing 0)))
            pp = planPool caps [seg lentArm, seg remote]
        length (condLetsIn (segmentPlan pp (seg lentArm))) @?= 1
        condLetsIn (segmentPlan pp (seg remote)) @?= []
    , testCase "a hoisted let's index is at least the base" $
        assertBool "" (all (>= 100) (filter (`notElem` map fst (nativeLets siblings)) (map fst (nativeLets (orderCallArgs (const False) 100 siblings)))))
    , testCase "each reading call but the last is bound ahead of the call, in written order" $
        case nativeBody 2 (orderCallArgs (const False) 0 (inNative [reader 10, reader 20, reader 30])) of
          Just (NativeLetBN k1 _ (ManN (NativeManifoldM 10 _ _ _ _)) (NativeLetBN k2 _ (ManN (NativeManifoldM 20 _ _ _ _)) (AppExeN _ _ [NativeArgExpr (LetVarON _ j1 _ _), NativeArgExpr (LetVarON _ j2 _ _), NativeArgManifold (NativeManifoldM 30 _ _ _ _)]))) ->
            (j1, j2) @?= (k1, k2)
          other -> assertFailure ("not hoisted in written order: " <> show other)
    , testCase "a call in a serial manifold's let is ordered" $
        hoists (const False) (inSerial [reader 10, reader 20]) @?= 1
    , testCase "a pool's segments are ordered before its plan, which sees the added lets" $
        case orderSegments "C++" (const False) [seg (inSerialAt cppL [readerAt cppL 10, readerAt cppL 20])] of
          Right [o] -> do
            length (nativeLets (segmentBody o)) @?= 3
            assertBool "every let is below the plan's fresh base" (all ((< freshBase (planPool caps [o])) . fst) (nativeLets (segmentBody o)))
          other -> assertFailure ("not one ordered segment: " <> show (fmap (map segmentBody) other))
    , testCase "calls that read only a cheap local are left alone" $
        hoists (== ty) (inNative [reader 10, reader 20]) @?= 0
    , testCase "no call is ordered when a sourced call lies unbound between bound reading calls" $
        shape (inNative [reader 10, srcArg [NativeArgExpr (rd 5)], reader 20, reader 30]) @?= Just ([], ["m10", "other", "m20", "m30"])
    , testCase "no call is ordered when a call given a function value lies between bound reading calls" $
        shape (inNative [reader 10, srcArg [NativeArgExpr (ExeN (FunF [ty] ty) (LocalCallP 5)), NativeArgExpr (rd 6)], reader 20, reader 30])
          @?= Just ([], ["m10", "other", "m20", "m30"])
    , testCase "a call into another language after the last reading call stays in the call" $
        shape (inNative [reader 10, reader 20, NativeArgExpr (AppExeN ty (RecCallP 50 (Just cppL)) [])])
          @?= Just (["m10"], ["v", "m20", "other"])
    , testCase "no call is ordered when a manifold call that reads nothing shared lies between bound reading calls" $
        shape (inNative [reader 10, NativeArgManifold (nativeManifold 40 rust (ManifoldFull []) (SerialLetN 50 (LetVarS Nothing 3) (rd 50))), reader 20, reader 30])
          @?= Just ([], ["m10", "m40", "m20", "m30"])
    , testCase "no call is ordered when a forced suspension lies between bound reading calls" $
        shape (inNative [reader 10, NativeArgExpr (EvalN ty (rd 5)), reader 20, reader 30]) @?= Just ([], ["m10", "other", "m20", "m30"])
    , testCase "no call is ordered when a tuple and a call reading what it keeps lie between bound reading calls" $
        shape (inNative [reader 10, NativeArgExpr (tup [rd 5, IntN fv 1]), srcArg [NativeArgExpr (rd 5)], reader 20, reader 30])
          @?= Just ([], ["m10", "other", "other", "m20", "m30"])
    , testCase "a tuple of locals between bound reading calls stays in the call" $
        shape (inNative [reader 10, NativeArgExpr (tup [rd 5, IntN fv 1]), reader 20, reader 30])
          @?= Just (["m10", "m20"], ["v", "other", "v", "m30"])
    , testCase "a lambda before the reading calls stays in the call, the readers are bound" $
        shape (inNative [lambda, reader 10, reader 20, reader 30]) @?= Just (["m10", "m20"], ["m60", "v", "v", "m30"])
    , testCase "a pure argument before the last reading call stays in the call" $
        shape (inNative [reader 10, NativeArgExpr (rd 5), reader 20, reader 30]) @?= Just (["m10", "m20"], ["v", "v5", "v", "m30"])
    , testCase "no call is ordered when an argument before the last reading call cannot be bound" $
        hoists (const False) (inNative [reader 10, NativeArgExpr (SerialLetN 50 (LetVarS Nothing 3) (rd 50)), reader 20, reader 30]) @?= 0
    ]
  where
    cppL = makeLang "cpp" "cpp"
    readerAt l m = NativeArgManifold (nativeManifold m l (ManifoldFull [Arg 9 (R ty)]) (rd 9))
    inNative args =
      SerialManifold 1 rust (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 rust (ManifoldFull []) (nativeLetN 9 (tup [IntN fv 1]) (AppExeN ty (RecCallP 7 Nothing) args)))) (ReturnS (LetVarS Nothing 0)))
    inSerial = inSerialAt rust
    inSerialAt l args =
      SerialManifold 1 l (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 9 (tup [IntN fv 1]) (nativeLetS 30 (AppExeN ty (RecCallP 7 Nothing) args) (ReturnS (LetVarS Nothing 0))))
    hoists cheap sm = length (nativeLets (orderCallArgs cheap 0 sm)) - length (nativeLets sm)
    nativeBody m sm = case [e | RN (ManN (NativeManifoldM m' _ _ _ e)) <- rnodes (RSM sm), m' == m] of
      (NativeLetBN 9 _ _ e : _) -> Just e
      _ -> Nothing
    rnodes n = n : concatMap rnodes (rnodeChildren n)
    shape sm = fmap (peel []) (nativeBody 2 (orderCallArgs (const False) 0 sm))
    peel ks (NativeLetBN k _ rhs body) = peel (ks <> [(k, rhs)]) body
    peel ks (AppExeN _ _ args) = (map (rhsTag . snd) ks, map (argTag (map fst ks)) args)
    peel ks _ = (map (rhsTag . snd) ks, ["not a call"])
    rhsTag (ManN (NativeManifoldM m _ _ _ _)) = "m" <> show m
    rhsTag (AppExeN _ (SrcCallP _ _) _) = "src"
    rhsTag _ = "other"
    argTag ks (NativeArgExpr (LetVarON _ j _ _)) = if j `elem` ks then "v" else "v" <> show j
    argTag _ (NativeArgManifold (NativeManifoldM m _ _ _ _)) = "m" <> show m
    argTag _ _ = "other"
    srcArg = NativeArgExpr . AppExeN ty (SrcCallP (Written 0) (Source (SrcName "f") rust Nothing (EV "f") Nothing [] [] False False False))
    rust = makeLang "rust" "rs"
    reader m = NativeArgManifold (nativeManifold m rust (ManifoldFull [Arg 9 (R ty)]) (rd 9))
    lambda = NativeArgManifold (nativeManifold 60 rust (ManifoldPass [Arg 61 ty]) (AppExeN ty (RecCallP 7 Nothing) [NativeArgExpr (rd 61)]))
    caller m = ManN (nativeManifold m rust (ManifoldFull []) (AppExeN ty (RecCallP 7 Nothing) [reader (m + 10), reader (m + 20)]))
    lentArm =
      SerialManifold 1 rust (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            ( ManN
                ( nativeManifold 2 rust (ManifoldFull [])
                    ( foldr
                        (uncurry nativeLetN)
                        (rd 20)
                        [ (9, tup [IntN fv 1])
                        , (12, tup [IntN fv 2])
                        , (8, LogN fv True)
                        , (17, ifN ty (rd 8) (nativeLetN 11 (IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]) (rd 11)) (AppExeN ty (RecCallP 7 Nothing) [reader12 60, reader12 61]))
                        , (20, IntrinsicN ty IntrShow NoSlot [rd 17])
                        ]
                    )
                )
            )
            (ReturnS (LetVarS Nothing 0))
        )
    reader12 m = NativeArgManifold (nativeManifold m rust (ManifoldFull [Arg 12 (R ty)]) (rd 12))
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    condModes n0 = go (RSM n0)
      where
        go n = case n of
          RN (IfNC _ cm _ _ _) -> cm : concatMap go (rnodeChildren n)
          _ -> concatMap go (rnodeChildren n)
    isLent cm = case cm of
      CondLent _ -> True
      _ -> False
    siblings = callers 3 4
    callers a b =
      SerialManifold 1 rust (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            (ManN (nativeManifold 2 rust (ManifoldFull []) (foldr (uncurry nativeLetN) (rd 0) [(9, tup [IntN fv 1]), (40, caller a), (41, caller b)])))
            (ReturnS (LetVarS Nothing 0))
        )

-- | Field takes grouped before binding (OWN-5).
takeGroupCases :: TestTree
takeGroupCases =
  testGroup
    "take groups"
    [ testCase "a consuming take groups a run of fields of one arm" $
        snd (consuming (fields (rd 0))) @?= Map.singleton 10 (TakeGroup 9 variantT "A" [(10, 1), (11, 2), (12, 3)])
    , testCase "a consuming take does not group a run whose subject is read after it" $
        snd (consuming (fields (rdV 9))) @?= Map.empty
    , testCase "a consuming take does not group a run whose subject a closure built before it captures" $
        snd (consuming (capturedBefore (rd 50))) @?= Map.empty
    , testCase "a consuming take groups a run whose subject a call made before it reads" $
        Map.size (snd (consuming (readBefore (rd 50)))) @?= 1
    , testCase "a consuming take does not group a run whose subject's alias a closure built before it captures" $
        snd (consuming (inManifold aliasCaptured (rd 0))) @?= Map.empty
    , testCase "a consuming take does not group a run whose subject's field let a closure built before it captures" $
        snd (consuming (inManifold ((49, armField 3 (rdV 9)) : capture 49 : runOf2) (rd 50))) @?= Map.empty
    , testCase "a consuming take does not group a run whose subject's alias a do block built before it reads" $
        snd (consuming (inManifold ((49, rdV 9) : (50, DoBlockN ty (rdV 49)) : runOf3) (rd 50))) @?= Map.empty
    , testCase "a consuming take groups a run whose subject's alias a call made before it reads" $
        Map.size (snd (consuming (inManifold ((49, rdV 9) : (50, fullReading 49) : runOf3) (rd 50)))) @?= 1
    , testCase "the take walk refuses a move after a closure captures an alias" $ do
        let body = foldr (uncurry nativeLetN) (rd 0) ((9, tup [IntN fv 1]) : aliasCaptured)
            names = refersInto [(49, rdV 9)] 9
        names @?= Set.fromList [9, 49]
        moveWalk False (const Set.empty) (const False) names Nothing 9 12 False (RN body) @?= Nothing
        moveWalk False (const Set.empty) (const False) (Set.singleton 9) Nothing 9 12 False (RN body) @?= Just True
    , testCase "the take walk reads the context of a manifold called on the spot" $ do
        let before = foldr (uncurry nativeLetN) (rd 0) ((9, tup [IntN fv 1]) : (50, fullReading 9) : runOf3)
            after = foldr (uncurry nativeLetN) (rd 0) ((9, tup [IntN fv 1]) : runOf3 <> [(50, fullReading 9)])
        moveWalk False (const Set.empty) (const False) (Set.singleton 9) Nothing 9 12 False (RN before) @?= Just True
        moveWalk False (const Set.empty) (const False) (Set.singleton 9) Nothing 9 12 False (RN after) @?= Nothing
    , testCase "the take walk reads a call made on the spot whose result is owned data" $
        walkWith (const False) (fullReading 9) @?= Just True
    , testCase "the take walk refuses a move after a call whose result is a closure over the subject" $
        walkWith (const False) (fullReturning (ManN (nativeManifold 5 (makeLang "rust" "rs") (ManifoldPart [Arg 9 (R variantT)] [Arg 51 ty]) (rdV 9)))) @?= Nothing
    , testCase "the take walk refuses a move after a call whose result is a do block over the subject" $
        walkWith (const False) (fullReturning (DoBlockN (FunF [] ty) (rdV 9))) @?= Nothing
    , testCase "the take walk refuses a move after a call whose result the plan lends" $
        walkWith (== 4) (fullReading 9) @?= Nothing
    , testCase "the take walk refuses a move after a call whose form lends its result" $
        walkWith (const False) (ManN (NativeManifoldM 4 (makeLang "rust" "rs") (Modes FormRef [ParamBorrow] (ResultLent [0]) [(KeptRead, TUnset)]) (ManifoldFull [Arg 9 (R variantT)]) (rdV 9)))
          @?= Nothing
    , testCase "a nested field read gets a let of its own in the group" $ do
        let (grouped, groups) = consuming nested
        groups @?= Map.singleton 11 (TakeGroup 9 variantT "A" [(11, 2), (31, 1)])
        map fst (nativeLets grouped) @?= [30, 9, 11, 31, 10]
    , testCase "a kept field read through a nested read's let is taken from it" $ do
        let (grouped, takes) = groupWith model emptyPoolPlan nestedKept
        takes @?= FieldTakes (Map.singleton 11 (TakeGroup 9 variantT "A" [(11, 2), (31, 1)])) (Set.singleton 10)
        modeOf 10 (bdBody (bindWith (rustBindCaps caps) emptyPoolPlan takes grouped)) @?= LetTake (TakeOne ReleaseArm)
    , testCase "a field read through a nested read's let and not kept is not taken" $
        Map.keys (snd (consuming nested)) @?= [11]
    , testCase "a run that starts with a nested field read is grouped" $ do
        let (grouped, groups) = consuming nestedFirst
        groups @?= Map.singleton 31 (TakeGroup 9 variantT "A" [(31, 1), (11, 2)])
        map fst (nativeLets grouped) @?= [30, 9, 31, 10, 11]
    , testCase "a run in a nested manifold is grouped with its enclosing manifold's run" $ do
        let (grouped, groups) = consuming enclosing
        groups
          @?= Map.fromList
            [ (10, TakeGroup 9 variantT "A" [(10, 1), (11, 2)])
            , (48, TakeGroup 19 variantT "A" [(48, 1), (21, 2)])
            ]
        map fst (nativeLets grouped) @?= [30, 9, 10, 11, 40, 19, 48, 20, 21]
    , testCase "a fresh let of a group in an arm of a lent conditional keeps it lent" $ do
        let pp = planPool caps [seg lentArm]
            (grouped, takes) = groupWith model pp lentArm
            modes sm = [cm | RN (IfNC _ cm _ _ _) <- universeR (RSM (conds pp sm))]
        condLetKeys pp @?= Map.singleton 1 [17]
        (Map.size (ftGroups takes), Set.size (ftAlone takes)) @?= (1, 1)
        modes grouped @?= modes lentArm
    , testCase "a fresh let's index is bound in no segment of the pool" $ do
        let other = inManifoldAt 5 [(31, tup [IntN fv 1]), (32, tup [IntN fv 2])] (rd 0)
            pp = planPool caps [seg nestedFirst, seg other]
            (grouped, takes) = groupWith model pp nestedFirst
            fresh = filter (`notElem` map fst (nativeLets nestedFirst)) (map fst (nativeLets grouped))
        (Map.size (ftGroups takes), Set.size (ftAlone takes)) @?= (1, 0)
        length fresh @?= 1
        assertBool (show fresh) (all (`notElem` map fst (nativeLets other)) fresh)
    ]
  where
    model = TakeModel caps (`elem` [variantT, ty])
    consuming sm = ftGroups <$> groupWith model emptyPoolPlan sm
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    armField k x = IntrinsicN ty IntrCtorField NoSlot [x, StrN fv "A", IntN fv k]
    fields end = inManifold [(10, armField 1 (rdV 9)), (11, armField 2 (rdV 9)), (12, armField 3 (rdV 9))] end
    nested = inManifold [(11, armField 2 (rdV 9)), (10, armField 1 (IntrinsicN variantT IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]))] (rd 0)
    enclosing =
      inManifold [(10, armField 1 (rdV 9)), (11, armField 2 (rdV 9))]
        (nativeLetN 40 (ManN (nativeManifold 3 (makeLang "rust" "rs") (ManifoldFull []) inner)) (rd 40))
    inner = foldr (uncurry nativeLetN) (rd 0) [(19, tup [IntN fv 1]), (20, armField 1 (IntrinsicN variantT IntrCtorField NoSlot [rdV 19, StrN fv "A", IntN fv 1])), (21, armField 2 (rdV 19))]
    nestedKept = inManifold [(11, armField 2 (rdV 9)), (10, armField 1 (IntrinsicN variantT IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]))] (tup [rd 10, rd 11])
    nestedFirst = inManifold [(10, armField 1 (IntrinsicN variantT IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1])), (11, armField 2 (rdV 9))] (rd 0)
    inManifold = inManifoldAt 1
    capturedBefore end = inManifold ((50, ManN (nativeManifold 4 (makeLang "rust" "rs") (ManifoldPart [Arg 9 (R variantT)] [Arg 51 ty]) (rdV 9))) : runOf3) end
    readBefore end = inManifold ((50, ManN (nativeManifold 4 (makeLang "rust" "rs") (ManifoldFull [Arg 9 (R variantT)]) (rdV 9))) : runOf3) end
    runOf3 = [(10, armField 1 (rdV 9)), (11, armField 2 (rdV 9)), (12, armField 3 (rdV 9))]
    runOf2 = [(10, armField 1 (rdV 9)), (11, armField 2 (rdV 9))]
    capture i = (50, ManN (nativeManifold 4 (makeLang "rust" "rs") (ManifoldPart [Arg i (R variantT)] [Arg 51 ty]) (rdV i)))
    aliasCaptured = (49, rdV 9) : capture 49 : runOf3
    fullReading i = ManN (nativeManifold 4 (makeLang "rust" "rs") (ManifoldFull [Arg i (R variantT)]) (rdV i))
    fullReturning body = ManN (nativeManifold 4 (makeLang "rust" "rs") (ManifoldFull [Arg 9 (R variantT)]) body)
    -- a call bound before a run of takes of the subject, its result read after
    walkWith lends call =
      moveWalk False (const Set.empty) lends (Set.singleton 9) Nothing 9 12 False
        (RN (foldr (uncurry nativeLetN) (rd 50) ((9, tup [IntN fv 1]) : (50, call) : runOf3)))
    lentArm =
      inManifold
        [ (8, LogN fv True)
        , (40, tup [IntN fv 2])
        , ( 17
          , ifN ty (rd 8) (nativeLetN 11 (armField 1 (rdV 9)) (rd 11))
              (foldr (uncurry nativeLetN) (tup [rd 41, rd 42]) [(41, armField 1 (IntrinsicN variantT IntrCtorField NoSlot [rdV 40, StrN fv "A", IntN fv 1])), (42, armField 2 (rdV 40))])
          )
        , (20, IntrinsicN ty IntrShow NoSlot [rd 17])
        ]
        (rd 20)
    universeR n = n : concatMap universeR (rnodeChildren n)
    inManifoldAt m lets end =
      SerialManifold m (makeLang "rust" "rs") (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            (ManN (nativeManifold (m + 1) (makeLang "rust" "rs") (ManifoldFull []) (foldr (uncurry nativeLetN) end ((9, tup [IntN fv 1]) : lets))))
            (ReturnS (LetVarS Nothing 0))
        )

unsetCases :: TestTree
unsetCases =
  testGroup
    "an unbound let"
    [ testCase "the checker reports a let with no binding decision" $
        checkNative True (nativeLetN 10 (rd 1) (rd 10)) @?= ["let n10 has no binding decision"]
    , testCase "an unbound segment lists its lets" $
        unboundLets (segment [(10, rd 1), (11, rd 10)]) @?= [10, 11]
    ]

-- | What the C++ ownership check covers: a by-reference form all of its
-- segment, a by-value form the body of its own manifold.
checkCases :: TestTree
checkCases =
  testGroup
    "C++ ownership check"
    [ testCase "an unbound let is reported once" $
        checkForm caps Nothing (twin [])
          @?= [ "manifold 1: nested manifold 2: nested manifold 4: let n22 has no binding decision"
              , "manifold 1: nested manifold 3: let n20 has no binding decision"
              ]
    , testCase "a by-value form is checked in its own body only" $
        checkForm caps (Just 2) (twin []) @?= []
    , testCase "a by-value form's own body is checked" $
        checkForm caps (Just 2) (twin [23]) @?= ["manifold 2: let n23 has no binding decision"]
    ]
  where
    caps = memberCheckCaps (cppMemberCapsOf scope (const True) False) emptyPoolPlan
    scope = CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty Map.empty Map.empty Map.empty
    rdc i = LetVarON ty i KeptRead TKeep
    cpp = makeLang "cpp" "cpp"
    let_ bd i rhs = NativeLetBN i bd rhs
    -- manifold 2 (with nested manifold 4) and its sibling 3, each with an
    -- unbound let but 2, which has one for each index in @unset@
    twin unset =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        ( NativeLetBS 30 (Bind LetCopy) (ManN two)
            (NativeLetBS 31 (Bind LetCopy) (ManN (manifold 3 (let_ BindUnset 20 (IntN fv 0) (rdc 20))))
              (ReturnS (LetVarS Nothing 0)))
        )
      where
        two = manifold 2 (foldr (\i -> let_ BindUnset i (IntN fv 0)) (let_ (Bind LetCopy) 21 (ManN four) (rdc 21)) unset)
        four = manifold 4 (let_ BindUnset 22 (IntN fv 0) (rdc 22))
    manifold m = NativeManifoldM m cpp (Modes FormRef [] ResultOwned []) (ManifoldFull [])

-- | Binding after parameter reads, run again on a decided form, binds every
-- let as it did; binding before modes is not run again.
settleCases :: TestTree
settleCases =
  testGroup
    "binding settles"
    [ testCase "a binding before modes is not run again on the decided form" $
        prDrift (prepared (prepareForm cppCaps {mcBind = BindBeforeModes (\_ sm -> plantedBinding (segmentBody sm))} emptyPoolPlan Nothing (seg plantedSeg))) @?= []
    , testCase "a Rust form binds as it did before its reads were marked" $
        prDrift (prepared (prepareForm rustMember emptyPoolPlan Nothing (seg rustSeg))) @?= []
    , testCase "a Rust form whose owned parameter's read is marked last binds as it did" $ do
        let form = prepared (prepareForm rustMember paramPlan Nothing (seg paramSeg))
            lastParamReads = [() | RN (BndVarON _ 9 LastRead _) <- universeR (RSM (prBody form))]
        assertBool "no last read of the parameter" (not (null lastParamReads))
        prDrift form @?= []
    , testCase "a binding that reads last reads is reported where it changes" $
        prDrift (prepared (prepareForm planted emptyPoolPlan Nothing (seg plantedSeg))) @?= [drift]
    , testCase "a binding is checked on the form with a kept value's copies bound" $
        prDrift (prepared (prepareForm planted emptyPoolPlan Nothing (seg keptSeg))) @?= [drift]
    , testCase "the lets a kept value's copies are bound to are left out of the check" $ do
        let form = prepared (prepareForm plantedVar emptyPoolPlan Nothing (seg keptSeg))
        [i | RN (NativeLetBN i _ (LetVarON _ 10 _ _) _) <- universeR (RSM (prBody form))] @?= [34]
        prDrift form @?= []
    , testCase "the lets a part copy rebinds are left out of the check" $ do
        let form = prepared (prepareForm placeBorrow emptyPoolPlan Nothing (seg partSeg))
        [i | RN (NativeLetBN i (Bind LetCopy) PatN {} _) <- universeR (RSM (prBody form))] @?= [11]
        prDrift form @?= []
    , testCase "a decided form that is no segment is a shape fault, not a drift" $
        either id (const []) (prepareForm doubled emptyPoolPlan Nothing (seg plantedSeg))
          @?= ["C++: local n10 is bound in more than one place, in manifolds m3, m2"]
    , testCase "a C++ bound form that is no segment is a shape fault" $
        either id (const []) (prepareForm cppCaps {mcBind = BindBeforeModes (\_ -> plantedBinding . withThree . segmentBody)} emptyPoolPlan Nothing (seg plantedSeg))
          @?= ["C++: local n10 is bound in more than one place, in manifolds m3, m2"]
    , testCase "a binding that does not settle is a fault of its segment" $ do
        let record = SegmentLower (\_ _ -> pure ()) (\_ _ -> pure ()) (\es -> CMS.modify (<> map show es)) (\_ -> pure ()) (\_ -> pure ()) (\_ -> pure ())
            (lowered, faults) = CMS.runState (lowerSegment planted emptyPoolPlan Set.empty plantedSeg record) []
        fmap (const ()) lowered @?= Just ()
        assertBool (show faults) (length faults == 1 && all (T.isInfixOf drift . T.pack) faults)
    ]
  where
    scope = CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty Map.empty Map.empty Map.empty
    cppCaps = cppMemberCapsOf scope (const True) False
    ocaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    rustMember = cppCaps {mcLang = "Rust", mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (bindSegment (rustBindCaps ocaps))}
    rustSeg = native (makeLang "rust" "rs") [(9, tup [IntN fv 1]), (10, IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]), (11, field 10)] (rd 11)
    -- a let is a reference where its right-hand side reads a value for the
    -- last time, nested manifolds aside, and a copy otherwise
    planted = cppCaps {mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (\_ _ -> plantedBinding . segmentBody)}
    -- a binding that binds manifold 2's let n10 again, in a manifold 3
    doubled = cppCaps {mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (\_ _ -> plantedBinding . withThree . segmentBody)}
    withThree (SerialManifold r l f h body) = SerialManifold r l f h (nativeLetS 50 (ManN (nativeManifold 3 l (ManifoldFull []) (nativeLetN 10 (tup [IntN fv 2]) (rd 10)))) body)
    plantedBinding sm = Binding (bindLets (\_ _ rhs -> if lastRead (RN rhs) then LetBorrow else LetCopy) sm) (\_ _ -> SlotOwned) []
    lastRead n = case n of
      RN (LetVarON _ _ LastRead _) -> True
      RNM _ -> False
      _ -> any lastRead (rnodeChildren n)
    plantedSeg = native (makeLang "cpp" "cpp") [(10, tup [IntN fv 1]), (11, tup [rd 10])] (rd 11)
    -- let 10 kept twice in let 11, copied in manifold 2's range of fresh indices
    keptSeg = native (makeLang "cpp" "cpp") [(10, tup [IntN fv 1]), (11, tup [rd 10, rd 10])] (rd 11)
    -- a let is a reference where its right-hand side is a local, and a copy otherwise
    plantedVar = cppCaps {mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (\_ _ -> varBinding . segmentBody)}
    varBinding sm = Binding (bindLets (\_ _ rhs -> case rhs of LetVarON {} -> LetBorrow; _ -> LetCopy) sm) (\_ _ -> SlotOwned) []
    -- manifold 3 takes its parameter by value and reads it last in a field let
    paramPlan = emptyPoolPlan {ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    paramSeg =
      native (makeLang "rust" "rs")
        [ (9, tup [IntN fv 1])
        , ( 40
          , ManN
              ( nativeManifold 3 (makeLang "rust" "rs") (ManifoldFull [Arg 9 (R variantT)])
                  (foldr (uncurry nativeLetN) (tup [rd 10, rd 11]) [(10, armOf 9 1), (11, armOf 9 2)])
              )
          )
        ]
        (rd 40)
    armOf j k = IntrinsicN ty IntrCtorField NoSlot [rdV j, StrN fv "A", IntN fv k]
    -- a let is a reference where its right-hand side is a place
    placeBorrow = cppCaps {mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (\_ _ -> placeBinding . segmentBody)}
    placeBinding sm = Binding (bindLets (\_ _ rhs -> if isJust (placeOf rhs) then LetBorrow else LetCopy) sm) (\_ _ -> SlotOwned) []
    -- let 11 borrows a field of let 10, which a tuple then holds
    partSeg = native (makeLang "cpp" "cpp") [(10, TupleN pairV [IntN fv 1, IntN fv 2]), (11, PatN ty (PatGet (SelectorIdx (0, SelectorEnd) []) [] (NativeArgExpr (letVarN (AppF (VarF pairV) [TyA ty, TyA ty]) 10 KeptRead)))), (12, tup [rd 10])] (sourced [rd 11, rd 12])
    pairV = FV (TV "Tuple2") (CV "std::tuple")
    sourced xs = AppExeN ty (SrcCallP (Written 0) (Source (SrcName "f") (makeLang "cpp" "cpp") Nothing (EV "f") Nothing [] [] False False False)) (map NativeArgExpr xs)
    universeR n = n : concatMap universeR (rnodeChildren n)
    drift = "C++ manifold m2: let n11 is bound Bind LetCopy but rebinds Bind LetBorrow"
    native lang lets end =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            (ManN (nativeManifold 2 lang (ManifoldFull []) (foldr (uncurry nativeLetN) end lets)))
            (ReturnS (LetVarS Nothing 0))
        )

-- | Releases as a segment's final takes justify them (OWN-5, OWN-10, CPP-6).
releaseCases :: TestTree
releaseCases =
  testGroup
    "releases from the final takes"
    [ testCase "a conditional read in place that holds a cheap take of the arm it lends from does not release it" $ do
        let l = planned (condHolding True)
        (Map.keys (sgCondLets l), sgTakes l, sgReleases l) @?= ([17], Set.empty, Set.empty)
    , testCase "a conditional holding a take that is no copy of a scalar is not read in place" $
        Map.keys (sgCondLets (planned (condHolding False))) @?= []
    , testCase "a conditional read after a release, lent from a sibling field, leaves the arm unreleased" $ do
        let l = planned (condAfter True)
        (Map.keys (sgCondLets l), sgTakes l, sgReleases l) @?= ([17], Set.empty, Set.empty)
    , testCase "a sibling field still taken lets the take release" $
        sgReleases (planned (condAfter False)) @?= Set.singleton 7
    , testCase "a release derived from the takes that remain names the lets read in place" $ do
        let pt = projectionTakes True (\_ _ _ -> True) (const True) (== intT) (const Set.empty) (const False) (seg (condAfter False))
            cl = CondLet (Set.singleton 6) ty Set.empty (Set.singleton 6) Set.empty
        ptReleases pt Set.empty Map.empty @?= Set.singleton 7
        ptReleases pt (Set.singleton 6) Map.empty @?= Set.empty
        sgReleases (settleLets pt (Set.singleton 6) Map.empty (Map.singleton 17 cl)) @?= Set.empty
        sgReleases (settleLets pt Set.empty Map.empty (Map.singleton 17 cl)) @?= Set.singleton 7
        sgReleases (settleLets pt (Set.singleton 6) (Map.singleton 17 (2, Set.singleton 6)) Map.empty) @?= Set.empty
        sgReleases (settleLets pt (Set.singleton 7) Map.empty Map.empty) @?= Set.empty
    , testCase "a cheap take that no longer releases is no take" $ do
        let pt = projectionTakes True (\_ _ _ -> True) (const True) (== intT) keeps10 (const False) (seg sharedKept)
            settled = settleLets pt (Set.singleton 6) Map.empty Map.empty
        (ptTakes pt, ptCheap pt) @?= (Set.singleton 6, Set.singleton 7)
        sgReleases (settleLets pt Set.empty Map.empty Map.empty) @?= Set.singleton 7
        sgTakes (settleLets pt Set.empty Map.empty Map.empty) @?= Set.fromList [6, 7]
        (sgTakes settled, sgReleases settled) @?= (Set.empty, Set.empty)
    , testCase "each release of a planned fixture is a take, and no let read in place lends from its arm" $
        mapM_ (\(name, sm) -> assertEqual name [] (unjustified (planned sm) sm)) corpus
    ]
  where
    cpp = makeLang "cpp" "cpp"
    planned sm = Map.findWithDefault mempty (1, False) (ppSegments (planPool (bcOwn cppBC) [seg sm]))
    fieldK t j k = IntrinsicN t IntrCtorField NoSlot [rdV j, StrN fv "A", IntN fv k]
    within subj lets end =
      SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 cpp (ManifoldFull []) (foldr (uncurry nativeLetN) end ((4, subj) : lets)))) (ReturnS (LetVarS Nothing 0)))
    fresh4 = VariantN variantT "A" 0 [tup [IntN fv 1], tup [IntN fv 2], tup [IntN fv 3]]
    -- let 6 binds field 0 of let 4 before the conditional let 17, one arm of
    -- which binds let 7 to the Int field 1 and is let 6
    condHolding cheapField =
      within fresh4
        [ (6, fieldK ty 4 0)
        , (3, tup [IntN fv 9])
        , (8, LogN fv True)
        , (17, ifN ty (rd 8) (nativeLetN 7 (fieldK (if cheapField then intT else ty) 4 1) (rd 6)) (rd 3))
        ]
        (nativeLetN 20 (IntrinsicN ty IntrShow NoSlot [rd 17]) (AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr (rd 20), NativeArgExpr (rd 6)]))
    -- let 6 binds field 0 of let 4, let 7 its Int field 1; let 17, a
    -- conditional that may be let 6, is read after let 7 where @lent@
    condAfter lent =
      within fresh4
        [ (6, fieldK ty 4 0)
        , (3, tup [IntN fv 9])
        , (8, LogN fv True)
        , (7, fieldK intT 4 1)
        , (17, if lent then ifN ty (rd 8) (nativeLetN 21 (IntN fv 0) (rd 6)) (rd 3) else AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr (rd 6)])
        ]
        (nativeLetN 20 (IntrinsicN ty IntrShow NoSlot [rd 17]) (AppExeN ty (RecCallP 9 Nothing) [NativeArgExpr (rd 20), NativeArgExpr (rd 6), NativeArgExpr (letVarN intT 7 KeptRead)]))
    keeps10 c = if c == 10 then Set.singleton 0 else Set.empty
    -- let 6 binds field 0 of let 5, an alias of let 4, which call 10 keeps,
    -- and let 7 its Int field 1
    sharedKept =
      within fresh4
        [ (5, rdV 4)
        , (6, fieldK ty 5 0)
        , (7, fieldK intT 5 1)
        ]
        (AppExeN ty (RecCallP 10 Nothing) [NativeArgExpr (rd 6), NativeArgExpr (letVarN intT 7 KeptRead)])
    corpus =
      [ ("condHolding", condHolding True)
      , ("condHoldingKeep", condHolding False)
      , ("condAfter", condAfter True)
      , ("condAfterCall", condAfter False)
      , ("sharedKept", sharedKept)
      ]
    unjustified l sm =
      [ (r, "not a take") | r <- Set.toList (sgReleases l), Set.notMember r (sgTakes l) ]
        <> [ (r, "lent from its arm")
           | r <- Set.toList (sgReleases l)
           , Just rhs <- [lookup r defs]
           , Just p <- [placeOf rhs]
           , let into = refersInto [d | d@(i, _) <- defs, i /= r, Set.notMember i (sgTakes l)] (plRoot p)
           , from <- Map.elems (Map.map snd (sgLentLets l)) <> map clSources (Map.elems (sgCondLets l))
           , not (Set.null (Set.intersection from into))
           ]
      where
        defs = nativeLets sm

-- | Each binding cap's effect through 'letBinding': one segment bound by
-- both members, and by C++ with one cap changed.
capCases :: TestTree
capCases =
  testGroup
    "binding caps"
    [ testCase "C++ copies a scalar a plan takes; Rust takes it" $ do
        cppMode 12 @?= LetCopy
        rustMode 12 @?= LetTake (TakeOne KeepArm)
    , testCase "C++ takes a cheap field a plan takes and releases, so the arm is released (OWN-5)" $ do
        modeOf 12 (bdBody (bindWith cppBC (onSegment 1 (\l -> l {sgReleases = Set.singleton 12}) pp) mempty sm)) @?= LetTake (TakeOne ReleaseArm)
        modeOf 12 (bdBody (bindWith cppBC (onSegment 1 (\l -> l {sgReleases = Set.singleton 12}) pp) mempty unitSm)) @?= LetTake (TakeOne ReleaseArm)
        modeOf 12 (bdBody (bindWith cppBC pp mempty unitSm)) @?= LetCopy
    , testCase "C++ holds one test of cheap types, scalars and the unit, for copies and the plan" $ do
        map (bcCopies cppBC) [intT, unitT, ty] @?= [True, True, False]
        map (ocCheap (bcOwn cppBC)) [intT, unitT, ty] @?= [True, True, False]
    , testCase "the C++ cheapness check names a type whose test disagrees with its spelling" $ do
        cheapFaults "cppCheapType" cppCheapType emptyScope emptyScope [intT, unitT, ty] @?= []
        length (cheapFaults "notCheap" (\_ _ -> False) emptyScope emptyScope [intT, unitT, ty]) @?= 2
    , testCase "a C++ closure capture moves a function value at its last read (OWN-3)" $ do
        let at sr = contextTransfer (mcForms cppMember) (mcCheap cppMember) HValue sr (Arg 1 fnT)
        map at [(SCapture, LastRead), (SCapture, KeptRead), (SKeep, LastRead)] @?= [TMove, TKeep, TKeep]
        contextTransfer (mcForms cppMember) (mcCheap cppMember) HRef (SCapture, LastRead) (Arg 1 fnT) @?= TLend
    , testCase "a C++ closure capture moves a value at its last read, not a scalar" $
        [contextTransfer (mcForms cppMember) (mcCheap cppMember) HValue (SCapture, LastRead) (Arg 1 (Native t)) | t <- [ty, intT]]
          @?= [TMove, TKeep]
    , testCase "C++ takes any planned take; Rust takes only an enum arm's field" $ do
        cppMode 13 @?= LetTake (TakeOne KeepArm)
        rustMode 13 @?= LetCopy
    , testCase "C++ borrows a planned getter take of a handle's field" $ do
        cppMode 15 @?= LetBorrow
        modeOf 15 (bdBody (bindWith cppBC {bcHandle = const False} pp mempty sm)) @?= LetTake (TakeOne KeepArm)
    , testCase "C++ takes a planned field of a list element (ocTakesElems); Rust copies it" $ do
        cppMode 16 @?= LetTake (TakeOne KeepArm)
        rustMode 16 @?= LetCopy
        modeOf 16 (bdBody (bindWith cppBC {bcOwn = (bcOwn cppBC) {ocTakesElems = False}} pp mempty sm)) @?= LetBorrow
    , testCase "a planned take out of a reference is a reference in both members" $ do
        cppMode 18 @?= LetBorrow
        rustMode 18 @?= LetBorrow
    , testCase "a place outside the borrow plan is a reference in C++ and a copy in Rust" $ do
        cppMode 14 @?= LetBorrow
        rustMode 14 @?= LetCopy
        modeOf 14 (bdBody (bindWith cppBC {bcRefs = RefsOfPlan} pp mempty sm)) @?= LetCopy
    , testCase "a slot a continue gives another value is owned in C++, which cannot reseat a reference, and borrowed in Rust" $ do
        [bdSlot (bindWith cppBC emptyPoolPlan mempty loopSeg) enc 40 | (enc@(InNative _), _) <- enclosedLets loopSeg] @?= [SlotOwned]
        [bdSlot (bindWith (rustBindCaps rcaps) emptyPoolPlan mempty loopSeg) enc 40 | (enc@(InNative _), _) <- enclosedLets loopSeg] @?= [SlotBorrowed]
    ]
  where
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    cppMember = cppMemberCapsOf emptyScope (const True) False
    fnT = Function [Native intT] (Native intT)
    cppMode i = modeOf i (bdBody (bindWith cppBC pp mempty sm))
    rustMode i = modeOf i (bdBody (bindWith (rustBindCaps rcaps) pp mempty sm))
    pp = takesAt [(1, i) | i <- [12, 13, 15, 16, 18]] emptyPoolPlan
    sm =
      segment
        [ (8, tup [IntN fv 1])
        , (14, field 8)
        , (9, tup [IntN fv 1])
        , (12, IntrinsicN intT IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1])
        , (7, tup [IntN fv 1])
        , (13, getOf (rd 7))
        , (6, tup [IntN fv 1])
        , (15, getOf (letVarN handleT 6 KeptRead))
        , (5, tup [IntN fv 1])
        , (16, IntrinsicN ty IntrCtorField NoSlot [IntrinsicN ty IntrListElem NoSlot [rd 5, IntN fv 0], StrN fv "A", IntN fv 1])
        , (4, tup [IntN fv 1])
        , (17, field 4)
        , (18, IntrinsicN ty IntrCtorField NoSlot [rdV 17, StrN fv "A", IntN fv 1])
        , (19, tup [rd 17, rd 4])
        ]
    unitSm = segment [(9, tup [IntN fv 1]), (12, IntrinsicN unitT IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]), (19, tup [rd 12])]
    getOf s = PatN ty (PatGet (SelectorKey ("k", SelectorEnd) []) [] (NativeArgExpr s))
    -- manifold 2's loop starts slot 40 from parameter 10, and its continue
    -- sets the slot to a field of itself
    loopSeg =
      SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            ( ManN
                ( nativeManifold 2 (makeLang "cpp" "cpp") (ManifoldFull [Arg 10 (R ty)])
                    (loopN ty [(40, bndVarN ty 10 KeptRead)] (LoopIf (rd 40) (LoopBase (rd 40)) (LoopContinue [(40, field 40)])))
                )
            )
            (ReturnS (LetVarS Nothing 0))
        )

-- | Which planned takes demote a Rust borrow of a part read after them.
borrowTakeCases :: TestTree
borrowTakeCases =
  testGroup
    "takes a borrow plan sees"
    [ testCase "a planned field take of the part's value demotes the part to a copy" $
        rustMode (plan [(1, 17)]) @?= LetCopy
    , testCase "a planned element take, which Rust never performs, leaves the part borrowed" $
        rustMode (plan [(1, 16)]) @?= LetBorrow
    , testCase "a take planned for another manifold's let of the same index leaves the part borrowed" $
        rustMode (plan [(2, 17)]) @?= LetBorrow
    , testCase "a let another manifold's plan lends under the same index is no reference here" $
        modeOf 19 (bdBody (bindWith (rustBindCaps rcaps) (lentAt (2, 19) (3, Set.singleton 5) emptyPoolPlan) mempty sm)) @?= LetCopy
    , testCase "a planned field take in a serial manifold nested in the segment demotes the part to a copy" $
        nestedMode (plan [(1, 17)]) 14 @?= LetCopy
    , testCase "a let naming a let the segment's plan lends is a reference also in a serial manifold nested in the segment" $
        [modeOf 22 (bdBody (bindWith (rustBindCaps rcaps) lent19 mempty s)) | s <- [lentSeg, lentNested]] @?= [LetBorrow, LetBorrow]
    ]
  where
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    plan ks = takesAt ks emptyPoolPlan
    rustMode pp = modeOf 14 (bdBody (bindWith (rustBindCaps rcaps) pp mempty sm))
    nestedMode pp i = modeOf i (bdBody (bindWith (rustBindCaps rcaps) pp mempty nested))
    nested = SerialManifold 1 rs (ManifoldFull []) HeadManifoldFormLocalRoot (ManS (bodyAt 7))
    rs = makeLang "rust" "rs"
    bodyAt m = case sm of SerialManifold _ _ form hf body -> SerialManifold m rs form hf body
    lent19 = lentAt (1, 19) (3, Set.singleton 5) emptyPoolPlan
    lentSeg = segment [(5, tup [IntN fv 1]), (19, tup [rd 5]), (22, rd 19), (21, tup [rd 22, rd 19])]
    lentNested = case lentSeg of
      SerialManifold _ _ form hf body -> SerialManifold 1 rs (ManifoldFull []) HeadManifoldFormLocalRoot (ManS (SerialManifold 7 rs form hf body))
    getOf k s = PatN ty (PatGet (SelectorKey (k, SelectorEnd) []) [] (NativeArgExpr s))
    sm =
      segment
        [ (5, tup [IntN fv 1])
        , (14, getOf "k" (rd 5))
        , (16, IntrinsicN ty IntrListElem NoSlot [rd 5, IntN fv 0])
        , (17, getOf "j" (rd 5))
        , (19, tup [rd 14, rd 5])
        ]

-- | Which parts of a local a let may bind while the local is read in place
-- (OWN-8).
inPlaceCases :: TestTree
inPlaceCases =
  testGroup
    "reads in place"
    [ testCase "a constructor field of the local bound by a let and shown is read in place" $
        inPlace (field 4) @?= True
    , testCase "a part read through a bracket is not read in place" $
        inPlace (firstOf (IntrinsicN ty IntrCtorField NoSlot [bracket (rd 4), StrN fv "Ok", IntN fv 0])) @?= False
    , testCase "a constructor field read through a coercion is not read in place" $
        inPlace (IntrinsicN ty IntrCtorField NoSlot [CoerceN CoerceToOptional ty (rd 4), StrN fv "Ok", IntN fv 0]) @?= False
    ]
  where
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocFieldsAfterTake = \_ _ _ -> False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    inPlace rhs = readsInPlace rcaps (const Set.empty) 4 (RN (nativeLetN 7 rhs (IntrinsicN ty IntrShow NoSlot [rd 7])))
    firstOf s = PatN ty (PatGet (SelectorIdx (0, SelectorEnd) []) [] (NativeArgExpr s))
    bracket s = PatN ty (PatGet (SelectorBracketIndex SelectorEnd) [NativeArgExpr (IntN fv 0)] (NativeArgExpr s))

-- | The binding of the only let @i@ of a segment.
modeOf :: Int -> SerialManifold -> LetMode
modeOf i sm = case [b | (j, _, b) <- letBinds sm, j == i] of
  [Bind m] -> m
  bs -> error ("let " <> show i <> " is bound " <> show bs)

-- | A top-level manifold 1 of native lets bound in turn.
segment :: [(Int, NativeExpr)] -> SerialManifold
segment xs = SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot (foldr (uncurry nativeLetS) (ReturnS (LetVarS Nothing 0)) xs)

field :: Int -> NativeExpr
field i = IntrinsicN ty IntrCtorField NoSlot [rd i, StrN fv "A", IntN fv 1]

ty :: TypeF
ty = VarF fv

-- | A record whose C++ form is a handle.
handleT :: TypeF
handleT = VarF (FV (TV "H") (CV "H"))

emptyScope :: CppTypeScope
emptyScope = CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | The C++ binding caps of a pool whose only handle is 'handleT'.
cppBC :: BindCaps
cppBC = cppBindCaps (CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty (Map.singleton (TV "H") []) Map.empty Map.empty Map.empty Map.empty)

-- | A segment bound by the C++ caps.
cppBind :: PoolPlan -> SerialManifold -> SerialManifold
cppBind pp sm = bdBody (bindWith cppBC pp mempty sm)

-- | A fixture the shape check accepts.
seg :: SerialManifold -> Segment
seg = either (error . T.unpack . T.unlines) id . segmentOf "test"

-- | A fixture bound under plan @pp@.
bindWith :: BindCaps -> PoolPlan -> FieldTakes -> SerialManifold -> Binding
bindWith bc pp takes sm = let s = seg sm in bindSegment bc (segmentPlan pp s) takes s

-- | The take groups of a fixture under plan @pp@.
groupWith :: TakeModel -> PoolPlan -> SerialManifold -> (SerialManifold, FieldTakes)
groupWith model pp sm = let s = seg sm in takeGroups model (segmentPlan pp s) (const []) s

-- | A fixture's conditionals set under plan @pp@.
conds :: PoolPlan -> SerialManifold -> SerialManifold
conds pp sm = bindConds "Rust" (segmentPlan pp (seg sm)) sm

-- | The conditional lets of each local segment of a plan, by root.
condLetKeys :: PoolPlan -> Map.Map Int [Int]
condLetKeys pp = Map.fromList [(r, Map.keys (sgCondLets l)) | ((r, False), l) <- Map.toList (ppSegments pp)]

-- | A plan whose lets of the local segment of root @r@ @f@ changes.
onSegment :: Int -> (SegmentLets -> SegmentLets) -> PoolPlan -> PoolPlan
onSegment r f pp = pp {ppSegments = Map.alter (Just . f . fromMaybe mempty) (r, False) (ppSegments pp)}

-- | A plan with takes added, each by segment and let.
takesAt :: [(Int, Int)] -> PoolPlan -> PoolPlan
takesAt ks pp = foldr (\(r, i) -> onSegment r (\l -> l {sgTakes = Set.insert i (sgTakes l)})) pp ks

-- | A plan with a lent let added, by segment and let.
lentAt :: (Int, Int) -> (Int, Set.Set Int) -> PoolPlan -> PoolPlan
lentAt (r, i) a = onSegment r (\l -> l {sgLentLets = Map.insert i a (sgLentLets l)})

-- | A form 'prepareForm' prepared.
prepared :: Either [Text] Prepared -> Prepared
prepared = either (error . T.unpack . T.unlines) id

intT :: TypeF
intT = VarF (FV (TV "Int") (CV "int"))

unitT :: TypeF
unitT = VarF (FV BT.unit (CV "mlc::Unit"))

variantT :: TypeF
variantT = VariantF (FV (TV "V") (CV "V")) [] [("A" :: Text, [ty, ty, ty])]

fv :: FVar
fv = FV (TV "a") (CV "a")

rd :: Int -> NativeExpr
rd i = letVarN ty i KeptRead

rdV :: Int -> NativeExpr
rdV i = letVarN variantT i KeptRead

tup :: [NativeExpr] -> NativeExpr
tup = TupleN (FV (TV "t") (CV "t"))
