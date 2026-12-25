{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : FormsTests
Description : How each form of a manifold takes and returns values
-}
module FormsTests (formsTests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Forms
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), argBaseRead, nativeManifoldsUnder, readTransfer, rnodeChildren)
import Morloc.CodeGenerator.LetBind (Enclosing (..), bindSlots, slotModes, slotModesIn)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Sinks (SinkCaps (..))
import Morloc.CodeGenerator.ReadOwn (decideTransfers, validateBound, validateDecided)
import Morloc.CodeGenerator.Ownership (CondLet (..), LentResult (..), ManifoldSig (..), OwnCaps (..), PoolPlan (..), SegmentLets (..), byValueMap, emptyPoolPlan, manifoldSigs, segmentPlan, twoFormOf)
import Morloc.CodeGenerator.SegmentShape (segmentOf)
import Morloc.Language (makeLang)
import Morloc.Data.Zip (zipSame)
import Morloc.CodeGenerator.Pools.CAbi.Members.Cpp (CppGetScope (..), cppArgRules)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (rustArgOwn)

formsTests :: TestTree
formsTests = testGroup "manifold forms" [paramCases, resultCases, formCases, unsetCases, slotCases, condCases, callCases]

-- Manifold 2 takes positions 0 and 1 by value, keeps 2 and 3 on some
-- evaluations (3 on every one), and position 4 holds a value not worth
-- moving.
paramCases :: TestTree
paramCases =
  testGroup
    "parameters"
    [ testCase "the by-reference form copies what the plan takes by value" $
        params FormRef @?= [ParamCopy, ParamCopy, ParamBorrow, ParamBorrow, ParamBorrow]
    , testCase "the by-value form takes its second form's parameters" $
        params FormByValue @?= [ParamCopy, ParamCopy, ParamTake, ParamTakeKept, ParamBorrow]
    , testCase "a value not worth moving is never copied or taken" $
        paramModesOf "C++" 2 (formModes caps (pp {ppSigs = Map.adjust (\s -> s {msByValue = Just (Set.singleton 4)}) 2 (ppSigs pp)}) FormRef 2 args) !! 4 @?= ParamBorrow
    , testCase "the by-value form takes the positions worth moving" $
        twinPositions caps pp 2 args @?= [2, 3]
    , testCase "its plan takes them by value" $
        byValueMap (byValuePlan caps pp 2 args) @?= Map.singleton 2 (Set.fromList [0, 1, 2, 3])
    , testCase "a call missing a by-value position is by reference" $
        callForm (Set.fromList [2, 3, 4]) [AOwned, AOwned, AOwned] @?= CallRef
    ]
  where
    params tag = paramModesOf "C++" 2 (formModes caps pp tag 2 args)

resultCases :: TestTree
resultCases =
  testGroup
    "results"
    [ testCase "a manifold the plan lends from returns lent or owned" $
        result caps FormRef @?= ResultLent [2]
    , testCase "a by-value form that lends returns lent or owned (C++)" $
        result caps FormByValue @?= ResultLent [2]
    , testCase "a by-value form that does not lend returns owned (Rust)" $
        result caps {fcByValueLends = False} FormByValue @?= ResultOwned
    , testCase "a manifold the plan does not lend from returns owned" $
        resultModeOf "C++" 2 (formModes caps emptyPoolPlan FormRef 2 args) @?= ResultOwned
    , testCase "a call reads the result of the form it calls" $
        [formResult c lent tag 2 | c <- [caps, caps {fcByValueLends = False}], tag <- [FormRef, FormByValue]]
          @?= [ResultLent [2], ResultLent [2], ResultLent [2], ResultOwned]
    ]
  where
    lent = pp {ppSigs = Map.adjust (\s -> s {msLent = Just (LentResult [(2, 12)] ty [] Set.empty Set.empty Set.empty)}) 2 (ppSigs pp)}
    result c tag = resultModeOf "C++" 2 (formModes c lent tag 2 args)

formCases :: TestTree
formCases =
  testGroup
    "segment forms"
    [ testCase "a by-value form for each manifold that has one" $
        Map.keys (sfByValue forms) @?= [2]
    , testCase "each form is prepared under its own plan" $ do
        snd (sfRef forms) @?= Nothing
        fmap snd (Map.lookup 2 (sfByValue forms)) @?= Just (Just 2)
        fmap (byValueMap . fst) (Map.lookup 2 (sfByValue forms)) @?= Just (Map.singleton 2 (Set.fromList [0, 1, 2, 3]))
    , testCase "every manifold of an annotated form has its modes" $
        [m | NativeManifoldM m _ ModesUnset _ _ <- nativeManifoldsUnder (RSM (annotateModes caps pp (Just 2) seg))] @?= []
    , testCase "the by-value manifold is annotated in its by-value form" $
        [(m, tag) | NativeManifoldM m _ (Modes tag _ _ _) _ _ <- nativeManifoldsUnder (RSM (annotateModes caps pp (Just 2) seg))]
          @?= [(2, FormByValue), (3, FormRef)]
    ]
  where
    forms = segmentForms caps pp seg (,)

unsetCases :: TestTree
unsetCases =
  testGroup
    "unset modes"
    [ testCase "a manifold with no modes is a compiler bug" $ do
        r <- try (evaluate (length (paramModesOf "C++" 2 ModesUnset)))
        case r of
          Left (ErrorCall msg) -> assertBool msg (not (null msg))
          Right n -> assertFailure ("read " <> show n <> " modes")
    ]

caps :: FormCaps
caps = FormCaps {fcMoves = moves, fcByValueLends = True, fcPartialTwins = True}
  where
    moves (Native t) = t /= intT
    moves _ = False

pp :: PoolPlan
pp =
  emptyPoolPlan
    { ppSigs =
        manifoldSigs
          (Map.singleton 2 (Set.fromList [0, 1]))
          (Map.fromList [(2, Set.fromList [2, 3, 4]), (3, Set.singleton 0)])
          (Map.singleton 2 (Set.singleton 3))
          Map.empty
    }

args :: [Arg TypeM]
args = [Arg i (Native t) | (i, t) <- [(10, ty), (11, ty), (12, ty), (13, ty), (14, intT)]]

-- | A segment holding manifold 2, which holds manifold 3 (a scalar's
-- second form, so no by-value form).
seg :: SerialManifold
seg = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 20 (ManN outer) (ReturnS (LetVarS Nothing 0)))
  where
    outer = nativeManifold 2 lang (ManifoldFull [Arg i (R t) | Arg i (Native t) <- args]) (ManN inner)
    inner = nativeManifold 3 lang (ManifoldFull [Arg 14 (R intT)]) (letVarN intT 14 KeptRead)

lang :: Lang
lang = makeLang "cpp" "cpp"

ty :: TypeF
ty = VarF (FV (TV "a") (CV "a"))

intT :: TypeF
intT = VarF (FV (TV "Int") (CV "int"))

slotCases :: TestTree
slotCases =
  testGroup
    "loop slots"
    [ testCase "every native loop's slots are set, per enclosing manifold" $
        slotModesIn (bindSlots decide (const (const Nothing)) loops) @?= Map.fromList [(40, SlotBorrowed), (41, SlotOwned), (50, SlotOwned)]
    , testCase "a loop lends as the plan of the manifold it is in says" $ do
        lentLoops (lentPlan 2) @?= [([40, 41], Just (LentLoop 2 (Set.singleton 40))), ([50], Nothing)]
        -- manifold 3's lent result names manifold 2's slots: neither loop lends
        lentLoops (lentPlan 3) @?= [([40, 41], Nothing), ([50], Nothing)]
    , testCase "a loop does not lend in a form that returns its manifold's result owned" $
        lentLoopsOf ResultOwned (lentPlan 2) @?= [([40, 41], Nothing), ([50], Nothing)]
    , testCase "a loop's slot modes in the order of its starts" $
        slotModes "Rust" (Slots [SlotOwned, SlotBorrowed] Nothing) [(40, ()), (41, ())] @?= [(40, SlotOwned), (41, SlotBorrowed)]
    , testCase "a loop with no slot modes is a compiler bug" $ do
        r <- try (evaluate (length (slotModes "C++" SlotsUnset [(40, ())])))
        case r of
          Left (ErrorCall msg) -> assertBool msg (not (null msg))
          Right n -> assertFailure ("read " <> show n <> " slot modes")
    ]
  where
    -- slot 40 of manifold 2's loop refers to what it starts from; manifold
    -- 3's loop owns slot 50
    decide (InNative (NativeManifoldM 2 _ _ _ _)) 40 = SlotBorrowed
    decide _ _ = SlotOwned
    lentPlan m = emptyPoolPlan {ppSigs = manifoldSigs Map.empty Map.empty Map.empty (Map.singleton m (LentResult [] ty [40, 41] (Set.singleton 40) Set.empty Set.empty))}
    lentLoops = lentLoopsOf (ResultLent [])
    lentLoopsOf r plan = found (RSM (bindSlots decide (lentLoopIn "C++" plan) (loopsWith r)))
    found n = case n of
      RN (LoopNS _ (Slots _ ll) starts _) -> (map fst starts, ll) : concatMap found (rnodeChildren n)
      _ -> concatMap found (rnodeChildren n)
    loop ids = loopN ty [(i, letVarN ty 14 KeptRead) | i <- ids] (LoopBase (letVarN ty 14 KeptRead))
    loops = loopsWith ResultOwned
    loopsWith r =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (NativeManifoldM 2 lang (Modes FormRef [] r []) (ManifoldFull []) (loop [40, 41])))
          (nativeLetS 31 (ManN (NativeManifoldM 3 lang (Modes FormRef [] r []) (ManifoldFull []) (loop [50]))) (ReturnS (LetVarS Nothing 0))))

condCases :: TestTree
condCases =
  testGroup
    "conditional modes"
    [ testCase "a manifold's conditional result is lent where its form returns it lent" $ do
        modesIn (ResultLent []) (lentPlan 2) @?= [CondLent (CondLend (Set.singleton 11) (Set.singleton 11) Set.empty)]
        modesIn ResultOwned (lentPlan 2) @?= [CondOwned]
    , testCase "another manifold's lent result does not make a conditional lent" $
        modesIn (ResultLent []) (lentPlan 3) @?= [CondOwned]
    , testCase "a conditional let's value is lent, its whole sources in place" $
        modesIn ResultOwned condPlan @?= [CondLent (CondLend (Set.fromList [1, 11]) Set.empty (Set.singleton 1))]
    , testCase "a conditional the plan did not reach is reported" $
        assertBool "no report" (any ("is not planned lent or owned" `T.isInfixOf`) (validateDecided "C++" (seg2 ResultOwned)))
    ]
  where
    body = ifN ty (letVarN ty 1 KeptRead) (nativeLetN 11 (letVarN ty 1 KeptRead) (letVarN ty 11 KeptRead)) (letVarN ty 1 KeptRead)
    seg2 r = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 30 (ManN (NativeManifoldM 2 lang (Modes FormRef [] r []) (ManifoldFull []) body)) (ReturnS (LetVarS Nothing 0)))
    lentPlan m = emptyPoolPlan {ppSigs = manifoldSigs Map.empty Map.empty Map.empty (Map.singleton m (LentResult [] ty [] (Set.singleton 11) (Set.singleton (Set.singleton 11)) Set.empty))}
    condPlan = emptyPoolPlan {ppSegments = Map.singleton (1, False) mempty {sgCondLets = Map.singleton 30 (CondLet (Set.singleton 1) ty (Set.singleton (Set.singleton 11)) (Set.fromList [1, 11]) Set.empty)}}
    modesIn r plan = case segmentOf "C++" (seg2 r) of
      Right s -> found (RSM (bindConds "C++" (segmentPlan plan s) (seg2 r)))
      Left fs -> error (show fs)
    found n = case n of
      RN (IfNC _ cm _ _ _) -> cm : concatMap found (rnodeChildren n)
      _ -> concatMap found (rnodeChildren n)

callCases :: TestTree
callCases =
  testGroup
    "call forms"
    [ testCase "a call whose by-value positions are all owned uses the by-value form" $
        callForm ps [ANotOwned, ANotOwned, AOwned, AOwned, AOwned] @?= CallByValue
    , testCase "one unowned by-value position makes the call by reference" $
        callForm ps [AOwned, AOwned, AOwned, ANotOwned, AOwned] @?= CallRef
    , testCase "a manifold with one form is called by reference" $
        callForm Set.empty [AOwned] @?= CallRef
    , testCase "a part of a value is owned as its member prints it" $ do
        [callArgOwn (ArgOwnRules (\_ _ -> AOwned) (const ANotOwned) AOwned AOwned) (CallExpr (NativeArgExpr p)) | p <- parts] @?= [ANotOwned, ANotOwned, ANotOwned]
        [callArgOwn (ArgOwnRules (\_ _ -> ANotOwned) (const AOwned) ANotOwned ANotOwned) (CallExpr (NativeArgExpr p)) | p <- parts] @?= [AOwned, AOwned, AOwned]
    , testCase "a C++ list element is owned only where it is moved out" $ do
        cppPart (elemOf recT (LetVarON (listT recT) 15 LastRead TMove)) @?= AOwned
        cppPart (elemOf recT (LetVarON (listT recT) 15 LastRead TKeep)) @?= ANotOwned
    , testCase "a C++ constructor field is a place, even of a moved value" $
        cppPart (ctorOf (moved 15)) @?= ANotOwned
    , testCase "a C++ getter is owned where it is an rvalue" $ do
        cppPart (getOf (key "k") (LetVarON recT 15 LastRead TMove)) @?= ANotOwned
        cppPart (getOf (key "k") (elemOf recT (LetVarON (listT recT) 15 LastRead TMove))) @?= AOwned
        cppPart (getOf (key "k") (elemOf handleT (LetVarON (listT handleT) 15 LastRead TMove))) @?= ANotOwned
        cppPart (getOf (key "o") (LetVarON recT 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (SelectorKey ("k", SelectorEnd) [("o", SelectorEnd)]) (LetVarON recT 15 LastRead TKeep)) @?= AOwned
    , testCase "a C++ getter of a pointer-stored ?T is owned whatever the type in hand calls the record" $ do
        cppPart (getOf (key "o") (LetVarON expandedT 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (key "o") (LetVarON (RecF recV []) 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (key "q") (LetVarON expandedT 15 LastRead TKeep)) @?= ANotOwned
    , testCase "a C++ getter whose field type is unknown is owned" $
        cppPart (getOf (key "z") (LetVarON (RecF (FV (TV "U") (CV "U")) []) 15 LastRead TKeep)) @?= AOwned
    , testCase "a C++ getter of a generic field is decided at the receiver's arguments" $ do
        cppPart (getOf (key "val") (LetVarON (nodeT ty) 15 LastRead TKeep)) @?= ANotOwned
        cppPart (getOf (key "val") (LetVarON (RecF nodeV [TyA ty]) 15 LastRead TKeep)) @?= ANotOwned
        cppPart (getOf (key "val") (LetVarON (RecF nodeV [TyA (OptionalF ty)]) 15 LastRead TKeep)) @?= ANotOwned
        cppPart (getOf (key "val") (LetVarON (nodeT (OptionalF recT)) 15 LastRead TKeep)) @?= ANotOwned
        cppPart (getOf (key "val") (LetVarON (nodeT (OptionalF (RecF recV []))) 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (key "val") (LetVarON (RecF nodeV [TyA (OptionalF (RecF recV []))]) 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (key "next") (LetVarON (nodeT ty) 15 LastRead TKeep)) @?= AOwned
        cppPart (getOf (key "val") (LetVarON (RecF nodeV []) 15 LastRead TKeep)) @?= AOwned
    , testCase "spec-own-7-6" $ do
        [cppPart x | x <- certain] @?= map (const ANotOwned) certain
        [cppPart x | x <- opaque] @?= map (const AOwned) opaque
        [rustPart x | x <- wrapped] @?= map (const ANotOwned) wrapped
    , testCase "spec-own-7-7" $ do
        twinReads cppOwn wrapLet @?= [TMove, TMove, TMove, TMove]
        twinReads own wrapLet @?= [TMove, TMove, TKeep, TKeep]
        twinReads cppOwn (LetVarON ty 12 KeptRead TKeep) @?= [TMove, TMove, TKeep, TKeep]
    , testCase "a C++ bracket getter is owned where it reads a built element" $ do
        cppPart (bracketOf atK (LetVarON (listT recT) 15 LastRead TKeep)) @?= AOwned
        cppPart (bracketOf atK (LetVarON (listT handleT) 15 LastRead TKeep)) @?= ANotOwned
        cppPart (bracketOf (SelectorKey ("o", SelectorBracketIndex SelectorEnd) []) (LetVarON recT 15 LastRead TKeep)) @?= AOwned
        cppPart (bracketOf (SelectorKey ("k", SelectorEnd) [("o", SelectorBracketIndex SelectorEnd)]) (LetVarON recT 15 LastRead TKeep)) @?= AOwned
    , testCase "a Rust bracket getter is owned" $
        rustPart (bracketOf atK (LetVarON (listT recT) 15 KeptRead TKeep)) @?= AOwned
    , testCase "a Rust part is owned where its lowering gives an owned value" $ do
        rustPart (ctorOf (LetVarON ty 15 LastRead TLend)) @?= ANotOwned
        rustPart (ctorOf (moved 15)) @?= AOwned
        rustArgOwn Set.empty (const False) (CallExpr (NativeArgExpr (ctorOf (LetVarON ty 15 KeptRead TKeep)))) @?= AOwned
        rustPart (getOf (key "k") (LetVarON recT 15 LastRead TMove)) @?= AOwned
        rustPart (getOf (key "k") (LetVarON recT 15 KeptRead TKeep)) @?= ANotOwned
    , testCase "a by-reference call keeps what only the by-value form would move" $
        built [TMove, TMove, TMove, TKeep, TMove] @?= [TMove, TMove, TKeep, TKeep, TKeep]
    , testCase "a by-reference call that moves a by-value position is reported" $ do
        length (refCallMoves twoForm own (const True) (root [TMove, TMove, TMove, TKeep, TMove])) @?= 1
        refCallMoves twoForm own (const True) (demoteRefCalls pp own (root [TMove, TMove, TMove, TKeep, TMove])) @?= []
        refCallMoves twoForm own (const True) (root [TMove, TKeep, TMove, TMove, TMove]) @?= []
        length (refCallMoves twoForm own (const True) (callRoot [TMove, TMove, TMove, TKeep, TMove])) @?= 1
        refCallMoves twoForm own (const True) (demoteRefCalls pp own (callRoot [TMove, TMove, TMove, TKeep, TMove])) @?= []
        -- a let lent from a call that is not by reference is lentCallFaults'
        length (lentCallFaults "C++" pp own lentRoot) @?= 1
        refCallMoves twoForm own (const True) (demoteRefCalls pp own lentRoot) @?= []
        refCallMoves twoForm own (/= 1) (root [TMove, TMove, TMove, TKeep, TMove]) @?= []
    , testCase "a by-value call keeps its moves" $
        built [TMove, TKeep, TMove, TMove, TMove] @?= [TMove, TKeep, TMove, TMove, TMove]
    , testCase "a moved read argument is owned, and demoting it keeps it" $ do
        own (CallExpr (NativeArgExpr (moved 15))) @?= AOwned
        fmap (\(_, _, set) -> readTransfer (set TKeep)) (argBaseRead (moved 15)) @?= Just (Just TKeep)
    , testCase "a read under a native let is not moved through, so it is not owned" $ do
        readTransfer (letWrapped TMove) @?= Nothing
        own (CallExpr (NativeArgExpr (letWrapped TMove))) @?= ANotOwned
    , testCase "every unset decision of a segment is reported, located" $
        validateDecided "C++" (root [TMove, TUnset])
          @?= [ "C++ manifold m1: let n20 has no binding decision"
              , "C++ manifold m2: has context transfers [TMove,TUnset]"
              , "C++ manifold m2: a read of n14 has no transfer"
              ]
    , testCase "a decided segment has nothing unset" $
        validateDecided "C++" (SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (NativeLetBS 20 (Bind LetCopy) (ManN (NativeManifoldM 2 lang (Modes FormRef [] ResultOwned []) (ManifoldFull []) (moved 14))) (ReturnS (LetVarS Nothing 0)))) @?= []
    , testCase "a let index bound in both branches of a manifold is reported" $
        validateDecided "C++" (dupRoot (TKeep, TKeep))
          @?= ["C++ manifold m2: n30 names 2 locals"]
    , testCase "a let index bound in two manifolds of a segment is reported" $
        validateDecided "C++" (segRoot 20 (ManN (inner 20))) @?= ["C++: local n20 is bound in more than one place, in manifolds s1, m2"]
    , testCase "a manifold reached twice in a segment is reported" $
        validateDecided "C++" (segRoot 21 (NativeLetBN 22 (Bind LetCopy) (ManN (inner 23)) (ManN (inner 23)))) @?= ["C++: manifold m2 is reached at more than one site in one segment"]
    , testCase "deciding a manifold that binds an index twice leaves its reads unset" $
        [o | LetVarON _ 30 _ o <- readsOf (decideTransfers "C++" (const False) (SinkCaps (\_ _ -> Set.empty) (const True) (const False)) (\_ _ _ _ _ _ _ -> TMove) (\_ _ _ _ -> []) (dupRoot (TUnset, TUnset)))]
          @?= [TUnset, TUnset]
    , testCase "binding validation names unset modes, before reads are marked or decided" $ do
        validateBound "C++" unsetRoot @?= ["C++ manifold m1: let n20 has no binding decision", "C++ manifold m2: has no modes"]
        ownedParams unsetRoot @?= Map.empty
        [o | LetVarON _ _ _ o <- readsOf (decideTransfers "C++" (const False) (SinkCaps (\_ _ -> Set.empty) (const True) (const False)) (\_ _ _ _ _ _ _ -> TMove) (\_ _ _ _ -> []) unsetRoot)] @?= [TUnset]
    , testCase "a let lent from a call takes the call's by-reference form" $ do
        lentCallFaults "C++" pp own lentRoot @?= ["C++: let n30 is lent from a call of m2 that does not take the by-reference form (OWN-8)"]
        lentCallFaults "C++" pp own (demoteRefCalls pp own lentRoot) @?= []
        [o | LetVarON _ _ _ o <- readsOf (demoteRefCalls pp own lentRoot)] @?= [TMove, TMove, TKeep, TKeep, TKeep]
    , testCase "a read under a return is not moved through, so it is not owned" $ do
        readTransfer (ReturnN (moved 15)) @?= Nothing
        own (CallExpr (NativeArgExpr (ReturnN (moved 15)))) @?= ANotOwned
    ]
  where
    ps = Set.fromList [2, 3, 4]
    parts = [getOf (key "k") (moved 15), ctorOf (moved 15), elemOf ty (moved 15)]
    key k = SelectorKey (k, SelectorEnd) []
    getOf sel s = PatN ty (PatGet sel [] (NativeArgExpr s))
    ctorOf s = IntrinsicN ty IntrCtorField NoSlot [s, StrN fvA "Ok", IntN fvA 0]
    elemOf t s = IntrinsicN t IntrListElem NoSlot [s, IntN fvA 0]
    fvA = FV (TV "a") (CV "a")
    recV = FV (TV "R") (CV "R")
    recT = NamF NamRecord recV [] [(Key "k", ty), (Key "o", OptionalF (RecF recV []))]
    handleT = RecF (FV (TV "H") (CV "H")) []
    listT t = AppF (VarF (FV (TV "List") (CV "std::vector"))) [TyA t]
    -- R declares o a back-reference, stored as a pointer; the type in hand
    -- may spell R expanded
    expandedT = NamF NamRecord recV [] [(Key "k", ty), (Key "o", OptionalF (NamF NamRecord recV [] [(Key "k", ty)])), (Key "q", OptionalF ty)]
    bracketOf sel s = PatN ty (PatGet sel [NativeArgExpr (IntN fvA 0)] (NativeArgExpr s))
    atK = SelectorBracketIndex (SelectorKey ("k", SelectorEnd) [])
    getScope =
      CppGetScope
        { cgHandles = Map.singleton (TV "H") [(Key "k", ty)]
        , cgDataNames = Set.empty
        , cgDeclared =
            Map.fromList
              [ (TV "R", ([], [(Key "k", ty), (Key "o", OptionalF (RecF recV [])), (Key "q", OptionalF ty)]))
              , (TV "H", ([], [(Key "k", ty)]))
              , (TV "Node", ([TV "a"], [(Key "val", paramA), (Key "next", OptionalF (RecF nodeV [TyA paramA]))]))
              ]
        , cgCaps = OwnCaps {ocCheap = const False, ocTagAfterTake = True, ocFieldsAfterTake = \_ _ _ -> True, ocLends = const True, ocSharedTakes = True, ocTakesElems = True, ocGivesToSources = True}
        , cgType = const "T"
        }
    -- record Node a = Node {val :: a, next :: ?(Node a)}
    nodeV = FV (TV "Node") (CV "struct")
    paramA = VarF (FV (TV "&a") (CV "a"))
    nodeT a = NamF NamRecord nodeV [TyA a] [(Key "val", a), (Key "next", OptionalF (RecF nodeV [TyA a]))]
    cppRules = cppArgRules getScope (\_ o -> if o == TMove then AOwned else ANotOwned)
    cppOwn = callArgOwn cppRules
    cppPart e = cppOwn (CallExpr (NativeArgExpr e))
    certain = [LetVarON ty 15 KeptRead TKeep, ctorOf (moved 15), elemOf ty (LetVarON (listT ty) 15 LastRead TKeep), getOf (key "k") (LetVarON recT 15 KeptRead TKeep)]
    wrapLet = NativeLetBN 16 (Bind LetCopy) (moved 17) (moved 16)
    wrapped = [wrapLet, ReturnN (moved 15), CoerceN (CoerceNewtype Wrap (VarU (TV "a"))) ty (moved 15), SerialLetN 16 (LetVarS Nothing 0) (moved 15)]
    opaque = wrapped <> [StrN fvA "s", AppExeN ty (RecCallP 3 Nothing) [], getOf (key "z") (LetVarON (RecF (FV (TV "U") (CV "U")) []) 15 KeptRead TKeep)]
    twinReads o x = [t | LetVarON _ i _ t <- readsOf (demoteRefCalls pp o (segRoot 20 (AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr e | e <- [moved 10, moved 11, x, moved 13, moved 14]]))), i `elem` [10, 11, 13, 14]]
    rustPart e = rustArgOwn Set.empty (const True) (CallExpr (NativeArgExpr e))
    dupRoot (o1, o2) =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (NativeLetBS 20 (Bind LetCopy)
          (ManN (NativeManifoldM 2 lang (Modes FormRef [ParamBorrow] ResultOwned []) (ManifoldPass [Arg 14 intT])
            (IfNC intT CondOwned (LetVarON intT 14 KeptRead TKeep)
              (NativeLetBN 30 (Bind LetCopy) (LetVarON intT 14 KeptRead TKeep) (LetVarON intT 30 KeptRead o1))
              (NativeLetBN 30 (Bind LetBorrow) (LetVarON intT 14 KeptRead TKeep) (LetVarON intT 30 KeptRead o2)))))
          (ReturnS (LetVarS Nothing 0)))
    inner j = NativeManifoldM 2 lang (Modes FormRef [] ResultOwned []) (ManifoldFull []) (NativeLetBN j (Bind LetCopy) (moved 14) (LetVarON intT j KeptRead TMove))
    segRoot i rhs = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (NativeLetBS i (Bind LetCopy) rhs (ReturnS (LetVarS Nothing 0)))
    unsetRoot = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 20 (ManN (NativeManifoldM 2 lang ModesUnset (ManifoldFull [Arg 14 (R intT)]) (letVarN intT 14 KeptRead))) (ReturnS (LetVarS Nothing 0)))
    lentRoot =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (NativeLetBS 30 (Bind (LetLent LentCall (Set.singleton 14))) (AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (moved i) | i <- [10 .. 14]]) (ReturnS (LetVarS Nothing 0)))
    twoForm = twoFormOf pp
    callRoot ts = segRoot 20 (AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (LetVarON intT i KeptRead o) | (i, o) <- zipSame [10 .. 14] ts])
    readsOf sm = [e | RN e@(LetVarON {}) <- universe (RSM sm)]
    universe n = n : concatMap universe (rnodeChildren n)
    moved i = LetVarON intT i KeptRead TMove
    letWrapped o = NativeLetBN 16 (Bind LetCopy) (letVarN intT 14 KeptRead) (LetVarON intT 15 KeptRead o)
    own = callArgOwn (ArgOwnRules (\_ o -> if o == TMove then AOwned else ANotOwned) (const AOwned) ANotOwned AOwned)
    built ts = concat [map snd os | NativeManifoldM 2 _ (Modes _ _ _ os) _ _ <- nativeManifoldsUnder (RSM (demoteRefCalls pp own (root ts)))]
    root ts = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 20 (ManN (two ts)) (ReturnS (LetVarS Nothing 0)))
    two ts = NativeManifoldM 2 lang (Modes FormRef (map (const ParamBorrow) args) ResultOwned [(LastRead, o) | o <- ts]) (ManifoldFull [Arg i (R t) | Arg i (Native t) <- args]) (letVarN intT 14 KeptRead)
