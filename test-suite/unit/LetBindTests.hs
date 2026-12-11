{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : LetBindTests
Description : How the C++ and Rust binding passes bind each native let
-}
module LetBindTests (letBindTests) where

import Control.Exception (evaluate)
import qualified Control.Monad.State.Strict as CMS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Forms (bindConds)
import Morloc.CodeGenerator.LetBind (Enclosing (..), bindLets, enclosedLets, letBinds, letModes, unboundLets)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (BindCaps (..), CondLet (..), FieldTakes (..), LetPlan (..), OwnCaps (..), PoolPlan (..), RefModel (..), emptyPoolPlan, letPlan, freshBase, manifoldSigs, nativeLets, planPool, readsInPlace)
import Morloc.CodeGenerator.OwnershipCheck (checkNative)
import Morloc.CodeGenerator.Pools.CAbi.Members.Cpp (CppTypeScope (..), cppBindCaps, cppMemberCapsOf)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), moveWalk, refersInto, rnodeChildren)
import Morloc.CodeGenerator.Prepare (Binding (..), BindStage (..), MemberCaps (..), Prepared (..), SegmentLower (..), bindSegment, lowerSegment, memberCheckCaps, prepareForm)
import Morloc.CodeGenerator.OwnershipCheck (checkForm)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (orderCallArgs, rustBindCaps)
import Morloc.CodeGenerator.TakeGroups (TakeModel (..), takeGroups)
import Morloc.Language (makeLang)

letBindTests :: TestTree
letBindTests = testGroup "native let bindings" [cppCases, rustCases, capCases, borrowTakeCases, inPlaceCases, orderCases, takeGroupCases, unsetCases, checkCases, settleCases]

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
        [slot enc 40 | (enc@(InNative _), _) <- enclosedLets twoLoops] @?= [SlotBorrowed, SlotOwned]
    , testCase "a let naming a parameter its manifold takes by reference is a reference, whatever the caller binds there" $
        modeOf 20 (cppBind emptyPoolPlan callerCopy) @?= LetBorrow
    , testCase "a part of a parameter is taken only where its own manifold takes the parameter by value" $
        [b | (20, _, b) <- letBinds (cppBind byValue3 {ppTakes = Set.singleton (1, 20)} (twoManifolds partOf10 partOf10))]
          @?= [Bind LetBorrow, Bind (LetTake (TakeOne KeepArm))]
    , testCase "a part of a let bound in two arms, each owned, is taken" $
        modeOf 20 (cppBind emptyPoolPlan {ppTakes = Set.singleton (1, 20)} twoArms) @?= LetTake (TakeOne KeepArm)
    , testCase "a loop slot starting from a let that is not a parameter is owned" $ do
        [bdSlot (bindSegment cppBC emptyPoolPlan mempty partLoop) enc 40 | (enc@(InNative _), _) <- enclosedLets partLoop] @?= [SlotOwned]
        [bdSlot (bindSegment cppBC lent9 mempty partLoop) enc 40 | (enc@(InNative _), _) <- enclosedLets partLoop] @?= [SlotOwned]
    , testCase "a let naming a loop slot the manifold owns is a copy" $
        modeOf 41 (cppBind lent9 partLoop) @?= LetCopy
    , testCase "a let bound in two manifolds to a parameter is a copy in both, and no manifold holds the parameter" $ do
        let body = cppBind byValue3 (twoManifolds nineOf10 nineOf10)
        [b | (9, _, b) <- letBinds body] @?= [Bind LetCopy, Bind LetCopy]
        Set.member 10 (lpHeld (letPlan (letModes body))) @?= False
    , testCase "a chain of parts rebound in two arms at every depth binds in time linear in its depth" $ do
        let chainBinds = letBinds (cppBind chainPlan chain)
        r <- timeout 10000000 (evaluate (length (show chainBinds)))
        assertBool "timed out" (isJust r)
        [b | (i, _, b) <- chainBinds, i == 100 + chainDepth] @?= replicate 2 (Bind (LetTake (TakeOne KeepArm)))
    ]
  where
    nineOf10 = nativeLetN 9 (bndVarN ty 10 KeptRead) (rd 9)
    chainDepth = 40
    chainPlan = emptyPoolPlan {ppTakes = Set.fromList [(1, 100 + t) | t <- [1 .. chainDepth]]}
    -- let 100 + t is a field of let 100 + t - 1, bound in both arms of a conditional
    chain = native1 (nativeLetN 5 (tup [IntN fv 0]) (nativeLetN 100 (tup [IntN fv 1]) (chainAt 1)))
    chainAt t
      | t > chainDepth = rd 5
      | otherwise =
          ifN ty (rd 5)
            (nativeLetN (100 + t) (field (99 + t)) (chainAt (t + 1)))
            (nativeLetN (100 + t) (field (99 + t)) (rd (100 + t)))
    partOf10 = nativeLetN 20 (IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT 10 KeptRead, StrN fv "A", IntN fv 1]) (rd 20)
    -- let 9 is bound in both arms of a conditional, each time to a tuple
    twoArms =
      native1
        ( nativeLetN 5 (tup [IntN fv 0])
            ( ifN ty (rd 5)
                (nativeLetN 9 (tup [IntN fv 1]) (nativeLetN 20 (IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]) (rd 20)))
                (nativeLetN 9 (tup [IntN fv 2]) (rd 9))
            )
        )
    lent9 = emptyPoolPlan {ppLentLets = Map.singleton (1, 9) (2, Set.singleton 8)}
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
    -- manifolds 2 and 3 both have a parameter 10
    twoManifolds a b =
      SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (paramOf 2 a)) (nativeLetS 31 (ManN (paramOf 3 b)) (ReturnS (LetVarS Nothing 0))))
    paramOf m = nativeManifold m (makeLang "cpp" "cpp") (ManifoldFull [Arg 10 (R ty)])
    twoAliases = twoManifolds (nativeLetN 20 (bndVarN ty 10 KeptRead) (rd 20)) (nativeLetN 21 (bndVarN ty 10 KeptRead) (rd 21))
    twoLoops = twoManifolds loop loop
    loop = loopN ty [(40, bndVarN ty 10 KeptRead)] (LoopBase (rd 40))
    slot = bdSlot (bindSegment cppBC byValue3 mempty twoLoops)
    released = pp {ppReleases = Set.singleton (1, 14)}
    pp =
      emptyPoolPlan
        { ppTakes = Set.fromList [(1, 14), (1, 15)]
        , ppLentLets = Map.singleton (1, 16) (2, Set.singleton 10)
        , ppCondLets = Map.singleton (1, 17) (CondLet (Set.singleton 10) ty Set.empty Set.empty Set.empty)
        }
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
        [b | (20, _, b) <- letBinds perManifold] @?= [Bind LetBorrow, Bind LetCopy]
    , testCase "no let of a manifold with take groups is taken and borrowed" $
        bdConflicts (bindSegment (rustBindCaps caps) pp takes sm) @?= []
    , testCase "a take of a reference is listed as a conflict and bound as a reference" $ do
        let conflictGroups = FieldTakes (Map.singleton 20 (TakeGroup 10 variantT "A" [(21, 1)])) Set.empty
        bdConflicts (bindSegment (rustBindCaps caps) byValue3 conflictGroups twoManifolds) @?= [20]
        [b | (20, _, b) <- letBinds (bdBody (bindSegment (rustBindCaps caps) byValue3 conflictGroups twoManifolds))]
          @?= [Bind LetBorrow, Bind (LetTake (TakeFirst (TakeGroup 10 variantT "A" [(21, 1)])))]
    , testCase "a group take of a let a serial manifold's plan borrows is listed as a conflict" $ do
        let serialGroup = FieldTakes (Map.singleton 21 (TakeGroup 10 variantT "A" [(22, 2)])) Set.empty
        bdConflicts (bindSegment (rustBindCaps caps) emptyPoolPlan serialGroup serialParts) @?= [21, 22]
    ]
  where
    serialParts =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull [Arg 10 (R variantT)]) HeadManifoldFormLocalRoot
        (nativeLetS 21 (partOf10 1) (nativeLetS 22 (partOf10 2) (ReturnS (LetVarS Nothing 0))))
    partOf10 k = IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT 10 KeptRead, StrN fv "A", IntN fv k]
    takeGroup = TakeGroup 9 variantT "A" [(10, 1), (11, 2)]
    takes = FieldTakes (Map.singleton 10 takeGroup) Set.empty
    pp = emptyPoolPlan {ppTakes = Set.singleton (1, 12)}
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
    mode i = modeOf i (bdBody (bindSegment (rustBindCaps caps) pp takes sm))
    -- let n20 in manifold 2, a part of parameter 10 it takes by reference,
    -- and in manifold 3, a part of parameter 11 it takes by value
    perManifold = bdBody (bindSegment (rustBindCaps caps) byValue3 mempty twoManifolds)
    byValue3 = emptyPoolPlan {ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    twoManifolds =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (partOf 2 10)) (nativeLetS 31 (ManN (partOf 3 11)) (ReturnS (LetVarS Nothing 0))))
    partOf m p =
      nativeManifold m (makeLang "rust" "rs") (ManifoldFull [Arg p (R variantT)])
        (nativeLetN 20 (IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT p KeptRead, StrN fv "A", IntN fv 1]) (rd 20))
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}

-- | Call arguments that read one local bound ahead of the call (EVAL-2).
orderCases :: TestTree
orderCases =
  testGroup
    "call argument order"
    [ testCase "sibling manifolds bind their hoisted lets under distinct indices" $ do
        let fresh = filter (`notElem` map fst (nativeLets siblings)) (map fst (nativeLets (orderCallArgs 0 siblings)))
        length fresh @?= 2
        length (Set.fromList fresh) @?= 2
    , testCase "a let hoisted into an arm of a lent conditional keeps it lent" $ do
        let pp = planPool caps [lentArm]
            ordered = orderCallArgs (freshBase pp) lentArm
        Map.keys (ppCondLets pp) @?= [(1, 17)]
        assertBool "no hoist" (length (nativeLets ordered) > length (nativeLets lentArm))
        condModes (bindConds "Rust" pp 1 ordered) @?= condModes (bindConds "Rust" pp 1 lentArm)
        assertBool "not lent" (all isLent (condModes (bindConds "Rust" pp 1 ordered)))
    , testCase "two sites of one manifold bind their hoisted lets under distinct indices" $ do
        let fresh = filter (`notElem` map fst (nativeLets twoSites)) (map fst (nativeLets (orderCallArgs 0 twoSites)))
        length fresh @?= 2
        length (Set.fromList fresh) @?= 2
    , testCase "a hoisted let's index is at least the base" $
        assertBool "" (all (>= 100) (filter (`notElem` map fst (nativeLets siblings)) (map fst (nativeLets (orderCallArgs 100 siblings)))))
    ]
  where
    rust = makeLang "rust" "rs"
    reader m = NativeArgManifold (nativeManifold m rust (ManifoldFull [Arg 9 (R ty)]) (rd 9))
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
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    condModes n0 = go (RSM n0)
      where
        go n = case n of
          RN (IfNC _ cm _ _ _) -> cm : concatMap go (rnodeChildren n)
          _ -> concatMap go (rnodeChildren n)
    isLent cm = case cm of
      CondLent _ -> True
      _ -> False
    siblings = callers 3 4
    twoSites = callers 3 3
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
        let (grouped, takes) = takeGroups model emptyPoolPlan (const []) nestedKept
        takes @?= FieldTakes (Map.singleton 11 (TakeGroup 9 variantT "A" [(11, 2), (31, 1)])) (Set.singleton 10)
        modeOf 10 (bdBody (bindSegment (rustBindCaps caps) emptyPoolPlan takes grouped)) @?= LetTake (TakeOne ReleaseArm)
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
        let pp = planPool caps [lentArm]
            (grouped, takes) = takeGroups model pp (const []) lentArm
            modes sm = [cm | RN (IfNC _ cm _ _ _) <- universeR (RSM (bindConds "Rust" pp 1 sm))]
        Map.keys (ppCondLets pp) @?= [(1, 17)]
        (Map.size (ftGroups takes), Set.size (ftAlone takes)) @?= (1, 1)
        modes grouped @?= modes lentArm
    , testCase "a fresh let's index is bound in no segment of the pool" $ do
        let other = inManifoldAt 5 [(31, tup [IntN fv 1]), (32, tup [IntN fv 2])] (rd 0)
            pp = planPool caps [nestedFirst, other]
            (grouped, takes) = takeGroups model pp (const []) nestedFirst
            fresh = filter (`notElem` map fst (nativeLets nestedFirst)) (map fst (nativeLets grouped))
        (Map.size (ftGroups takes), Set.size (ftAlone takes)) @?= (1, 0)
        length fresh @?= 1
        assertBool (show fresh) (all (`notElem` map fst (nativeLets other)) fresh)
    ]
  where
    model = TakeModel caps (`elem` [variantT, ty])
    consuming sm = ftGroups <$> takeGroups model emptyPoolPlan (const []) sm
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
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
        prDrift (prepareForm cppCaps {mcBind = BindBeforeModes (\_ sm -> plantedBinding sm)} emptyPoolPlan Nothing plantedSeg) @?= []
    , testCase "a Rust form binds as it did before its reads were marked" $
        prDrift (prepareForm rustMember emptyPoolPlan Nothing rustSeg) @?= []
    , testCase "a Rust form whose owned parameter's read is marked last binds as it did" $ do
        let prepared = prepareForm rustMember paramPlan Nothing paramSeg
            lastParamReads = [() | RN (BndVarON _ 9 LastRead _) <- universeR (RSM (prBody prepared))]
        assertBool "no last read of the parameter" (not (null lastParamReads))
        prDrift prepared @?= []
    , testCase "a binding that reads last reads is reported where it changes" $
        prDrift (prepareForm planted emptyPoolPlan Nothing plantedSeg) @?= [drift]
    , testCase "a binding that does not settle is a fault of its segment" $ do
        let lower = SegmentLower (\_ _ -> pure ()) (\_ _ -> pure ()) (\es -> CMS.modify (<> map show es)) (\_ -> pure ()) (\_ -> pure ())
            (lowered, faults) = CMS.runState (lowerSegment planted emptyPoolPlan Set.empty plantedSeg lower) []
        fmap (const ()) lowered @?= Just ()
        assertBool (show faults) (length faults == 1 && all (T.isInfixOf drift . T.pack) faults)
    ]
  where
    scope = CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty Map.empty Map.empty Map.empty
    cppCaps = cppMemberCapsOf scope (const True) False
    ocaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    rustMember = cppCaps {mcLang = "Rust", mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (bindSegment (rustBindCaps ocaps))}
    rustSeg = native (makeLang "rust" "rs") [(9, tup [IntN fv 1]), (10, IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]), (11, field 10)] (rd 11)
    -- a let is a reference where its right-hand side reads a value for the
    -- last time, nested manifolds aside, and a copy otherwise
    planted = cppCaps {mcBind = BindAfterParamReads (TakeModel ocaps (const True)) (\_ _ -> plantedBinding)}
    plantedBinding sm = Binding (bindLets (\_ _ rhs -> if lastRead (RN rhs) then LetBorrow else LetCopy) sm) (\_ _ -> SlotOwned) []
    lastRead n = case n of
      RN (LetVarON _ _ LastRead _) -> True
      RNM _ -> False
      _ -> any lastRead (rnodeChildren n)
    plantedSeg = native (makeLang "cpp" "cpp") [(10, tup [IntN fv 1]), (11, tup [rd 10])] (rd 11)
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
    universeR n = n : concatMap universeR (rnodeChildren n)
    drift = "C++ manifold m2: let n11 is bound Bind LetCopy but rebinds Bind LetBorrow"
    native lang lets end =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        ( nativeLetS 30
            (ManN (nativeManifold 2 lang (ManifoldFull []) (foldr (uncurry nativeLetN) end lets)))
            (ReturnS (LetVarS Nothing 0))
        )

-- | Each binding cap's effect through 'letBinding': one segment bound by
-- both members, and by C++ with one cap changed.
capCases :: TestTree
capCases =
  testGroup
    "binding caps"
    [ testCase "C++ copies a scalar a plan takes; Rust takes it" $ do
        cppMode 12 @?= LetCopy
        rustMode 12 @?= LetTake (TakeOne KeepArm)
    , testCase "C++ takes any planned take; Rust takes only an enum arm's field" $ do
        cppMode 13 @?= LetTake (TakeOne KeepArm)
        rustMode 13 @?= LetCopy
    , testCase "C++ borrows a planned getter take of a handle's field" $ do
        cppMode 15 @?= LetBorrow
        modeOf 15 (bdBody (bindSegment cppBC {bcHandle = const False} pp mempty sm)) @?= LetTake (TakeOne KeepArm)
    , testCase "C++ takes a planned field of a list element (ocTakesElems); Rust copies it" $ do
        cppMode 16 @?= LetTake (TakeOne KeepArm)
        rustMode 16 @?= LetCopy
        modeOf 16 (bdBody (bindSegment cppBC {bcOwn = (bcOwn cppBC) {ocTakesElems = False}} pp mempty sm)) @?= LetBorrow
    , testCase "a planned take out of a reference is a reference in both members" $ do
        cppMode 18 @?= LetBorrow
        rustMode 18 @?= LetBorrow
    , testCase "a place outside the borrow plan is a reference in C++ and a copy in Rust" $ do
        cppMode 14 @?= LetBorrow
        rustMode 14 @?= LetCopy
        modeOf 14 (bdBody (bindSegment cppBC {bcRefs = RefsOfPlan} pp mempty sm)) @?= LetCopy
    , testCase "Rust does not take out of a let its plan borrows, where another manifold binds the let too" $
        [b | (20, _, b) <- letBinds (bdBody (bindSegment (rustBindCaps rcaps) aliasPlan mempty aliasSeg))] @?= [Bind LetBorrow, Bind (LetTake (TakeOne KeepArm))]
    , testCase "C++ copies a parameter into a let another manifold binds too, and takes out of the copy" $
        [(i, b) | (i, _, b) <- letBinds (cppBind aliasPlan (twoBinders cpp (bndVarN variantT))), i `elem` [9, 20]]
          @?= concat (replicate 2 [(9, Bind LetCopy), (20, Bind (LetTake (TakeOne KeepArm)))])
    , testCase "C++ does not take out of a projection it binds as a reference, where another manifold binds the let too" $
        [(i, b) | (i, _, b) <- letBinds (cppBind aliasPlan (twoBinders cpp projection)), i `elem` [9, 20]]
          @?= [(i, Bind LetBorrow) | _ <- [2, 3 :: Int], i <- [9, 20]]
    , testCase "a slot a continue gives another value is owned in C++, which cannot reseat a reference, and borrowed in Rust" $ do
        [bdSlot (bindSegment cppBC emptyPoolPlan mempty loopSeg) enc 40 | (enc@(InNative _), _) <- enclosedLets loopSeg] @?= [SlotOwned]
        [bdSlot (bindSegment (rustBindCaps rcaps) emptyPoolPlan mempty loopSeg) enc 40 | (enc@(InNative _), _) <- enclosedLets loopSeg] @?= [SlotBorrowed]
    ]
  where
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    cppMode i = modeOf i (bdBody (bindSegment cppBC pp mempty sm))
    rustMode i = modeOf i (bdBody (bindSegment (rustBindCaps rcaps) pp mempty sm))
    pp = emptyPoolPlan {ppTakes = Set.fromList [(1, i) | i <- [12, 13, 15, 16, 18]]}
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
    -- manifold 3's parameter is by value; let 20 is a planned take
    aliasPlan = emptyPoolPlan {ppTakes = Set.singleton (1, 20), ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    aliasSeg = twoBinders (makeLang "rust" "rs") (bndVarN variantT)
    -- manifolds 2 and 3 each bind n9 from their parameter and n20 to a field
    -- of n9
    twoBinders lang nine =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (binder lang nine 2 10)) (nativeLetS 31 (ManN (binder lang nine 3 11)) (ReturnS (LetVarS Nothing 0))))
    binder lang nine m p =
      nativeManifold m lang (ManifoldFull [Arg p (R variantT)])
        (nativeLetN 9 (nine p KeptRead) (nativeLetN 20 (IntrinsicN ty IntrCtorField NoSlot [rdV 9, StrN fv "A", IntN fv 1]) (rd 20)))
    cpp = makeLang "cpp" "cpp"
    projection p r = IntrinsicN variantT IntrCtorField NoSlot [bndVarN variantT p r, StrN fv "A", IntN fv 1]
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
        modeOf 19 (bdBody (bindSegment (rustBindCaps rcaps) emptyPoolPlan {ppLentLets = Map.singleton (2, 19) (3, Set.singleton 5)} mempty sm)) @?= LetCopy
    , testCase "a planned field take in a serial manifold nested in the segment demotes the part to a copy" $
        nestedMode (plan [(1, 17)]) 14 @?= LetCopy
    , testCase "a let naming a let the segment's plan lends is a reference also in a serial manifold nested in the segment" $
        [modeOf 22 (bdBody (bindSegment (rustBindCaps rcaps) lent19 mempty s)) | s <- [lentSeg, lentNested]] @?= [LetBorrow, LetBorrow]
    ]
  where
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
    plan ks = emptyPoolPlan {ppTakes = Set.fromList ks}
    rustMode pp = modeOf 14 (bdBody (bindSegment (rustBindCaps rcaps) pp mempty sm))
    nestedMode pp i = modeOf i (bdBody (bindSegment (rustBindCaps rcaps) pp mempty nested))
    nested = SerialManifold 1 rs (ManifoldFull []) HeadManifoldFormLocalRoot (ManS (bodyAt 7))
    rs = makeLang "rust" "rs"
    bodyAt m = case sm of SerialManifold _ _ form hf body -> SerialManifold m rs form hf body
    lent19 = emptyPoolPlan {ppLentLets = Map.singleton (1, 19) (3, Set.singleton 5)}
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
    rcaps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}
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

-- | The C++ binding caps of a pool whose only handle is 'handleT'.
cppBC :: BindCaps
cppBC = cppBindCaps (CppTypeScope Map.empty Map.empty Map.empty Set.empty Set.empty (Map.singleton (TV "H") []) Map.empty Map.empty Map.empty Map.empty)

-- | A segment bound by the C++ caps.
cppBind :: PoolPlan -> SerialManifold -> SerialManifold
cppBind pp sm = bdBody (bindSegment cppBC pp mempty sm)

intT :: TypeF
intT = VarF (FV (TV "Int") (CV "int"))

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
