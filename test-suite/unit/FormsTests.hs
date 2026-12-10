{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : FormsTests
Description : How each form of a manifold takes and returns values
-}
module FormsTests (formsTests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Forms
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), argBaseRead, nativeManifoldsUnder, readTransfer, rnodeChildren)
import Morloc.CodeGenerator.LetBind (Enclosing (..), bindSlots, slotModes, slotModesIn)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.ReadOwn (decideTransfers, validateBound, validateDecided)
import Morloc.CodeGenerator.Ownership (LentResult (..), PoolPlan (..), emptyPoolPlan)
import Morloc.Language (makeLang)

formsTests :: TestTree
formsTests = testGroup "manifold forms" [paramCases, resultCases, formCases, unsetCases, slotCases, callCases]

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
        paramModesOf "C++" 2 (formModes caps (pp {ppByValue = Map.singleton 2 (Set.singleton 4)}) FormRef 2 args) !! 4 @?= ParamBorrow
    , testCase "the by-value form takes the positions worth moving" $
        twinPositions caps pp 2 args @?= [2, 3]
    , testCase "its plan takes them by value" $
        ppByValue (byValuePlan caps pp 2 args) @?= Map.singleton 2 (Set.fromList [0, 1, 2, 3])
    , testCase "a call missing a by-value position is by reference" $
        callForm (Set.fromList [2, 3, 4]) [AOwned, AOwned, AOwned] @?= Just CallRef
    , testCase "a call takes the twin positions only in the by-value form" $ do
        callTakes pp (const AOwned) 2 [] @?= Set.fromList [0, 1]
        callTakes pp (const AOwned) 2 (replicate 5 (NativeArgExpr (letVarN intT 14 KeptRead))) @?= Set.fromList [0, 1, 2, 3, 4]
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
    lent = pp {ppLent = Map.singleton 2 (LentResult [(2, 12)] ty [] Set.empty Set.empty Set.empty)}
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
        fmap (ppByValue . fst) (Map.lookup 2 (sfByValue forms)) @?= Just (Map.singleton 2 (Set.fromList [0, 1, 2, 3]))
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
    { ppByValue = Map.singleton 2 (Set.fromList [0, 1])
    , ppTwoForm = Map.fromList [(2, Set.fromList [2, 3, 4]), (3, Set.singleton 0)]
    , ppKeptAlways = Map.singleton 2 (Set.singleton 3)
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
        slotModesIn (bindSlots decide loops) @?= Map.fromList [(40, SlotBorrowed), (41, SlotOwned), (50, SlotOwned)]
    , testCase "a loop's slot modes in the order of its starts" $
        slotModes "Rust" (Slots [SlotOwned, SlotBorrowed]) [(40, ()), (41, ())] @?= [(40, SlotOwned), (41, SlotBorrowed)]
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
    loop ids = loopN ty [(i, letVarN ty 14 KeptRead) | i <- ids] (LoopBase (letVarN ty 14 KeptRead))
    loops =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (nativeManifold 2 lang (ManifoldFull []) (loop [40, 41])))
          (nativeLetS 31 (ManN (nativeManifold 3 lang (ManifoldFull []) (loop [50]))) (ReturnS (LetVarS Nothing 0))))

callCases :: TestTree
callCases =
  testGroup
    "call forms"
    [ testCase "a call whose by-value positions are all owned uses the by-value form" $
        callForm ps [ANotOwned, ANotOwned, AOwned, AOwned, AOwned] @?= Just CallByValue
    , testCase "one unowned by-value position makes the call by reference" $ do
        callForm ps [AOwned, AOwned, AOwned, ANotOwned, AOwned] @?= Just CallRef
        callForm ps [AOwned, AOwned, AUnknown, ANotOwned, AOwned] @?= Just CallRef
    , testCase "an unknown argument at a by-value position leaves the form undecided" $
        callForm ps [AOwned, AOwned, AUnknown, AOwned, AOwned] @?= Nothing
    , testCase "a manifold with one form is called by reference" $
        callForm Set.empty [AOwned] @?= Just CallRef
    , testCase "a by-reference call keeps what only the by-value form would move" $
        built [TMove, TMove, TMove, TKeep, TMove] @?= [TMove, TMove, TKeep, TKeep, TKeep]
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
          @?= ["C++: let n30 is bound in more than one place, in manifolds [2,2]", "C++ manifold m2: n30 names 2 locals"]
    , testCase "a let index bound in two manifolds of a segment is reported" $
        validateDecided "C++" (segRoot 20 (ManN (inner 20))) @?= ["C++: let n20 is bound in more than one place, in manifolds [1,2]"]
    , testCase "a manifold reached twice in a segment binds its lets once" $
        validateDecided "C++" (segRoot 21 (NativeLetBN 22 (Bind LetCopy) (ManN (inner 23)) (ManN (inner 23)))) @?= []
    , testCase "deciding a manifold that binds an index twice leaves its reads unset" $
        [o | LetVarON _ 30 _ o <- readsOf (decideTransfers "C++" (const False) (\_ _ _ _ _ _ -> TMove) (\_ _ _ -> []) (dupRoot (TUnset, TUnset)))]
          @?= [TUnset, TUnset]
    , testCase "binding validation names unset modes, before reads are marked or decided" $ do
        validateBound "C++" unsetRoot @?= ["C++ manifold m1: let n20 has no binding decision", "C++ manifold m2: has no modes"]
        ownedParams unsetRoot @?= Map.empty
        [o | LetVarON _ _ _ o <- readsOf (decideTransfers "C++" (const False) (\_ _ _ _ _ _ -> TMove) (\_ _ _ -> []) unsetRoot)] @?= [TUnset]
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
    dupRoot (o1, o2) =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (NativeLetBS 20 (Bind LetCopy)
          (ManN (NativeManifoldM 2 lang (Modes FormRef [ParamBorrow] ResultOwned []) (ManifoldPass [Arg 14 intT])
            (IfN intT (LetVarON intT 14 KeptRead TKeep)
              (NativeLetBN 30 (Bind LetCopy) (LetVarON intT 14 KeptRead TKeep) (LetVarON intT 30 KeptRead o1))
              (NativeLetBN 30 (Bind LetBorrow) (LetVarON intT 14 KeptRead TKeep) (LetVarON intT 30 KeptRead o2)))))
          (ReturnS (LetVarS Nothing 0)))
    inner j = NativeManifoldM 2 lang (Modes FormRef [] ResultOwned []) (ManifoldFull []) (NativeLetBN j (Bind LetCopy) (moved 14) (LetVarON intT j KeptRead TMove))
    segRoot i rhs = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (NativeLetBS i (Bind LetCopy) rhs (ReturnS (LetVarS Nothing 0)))
    unsetRoot = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 20 (ManN (NativeManifoldM 2 lang ModesUnset (ManifoldFull [Arg 14 (R intT)]) (letVarN intT 14 KeptRead))) (ReturnS (LetVarS Nothing 0)))
    lentRoot =
      SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot
        (NativeLetBS 30 (Bind (LetLent LentCall (Set.singleton 14))) (AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (moved i) | i <- [10 .. 14]]) (ReturnS (LetVarS Nothing 0)))
    readsOf sm = [e | RN e@(LetVarON {}) <- universe (RSM sm)]
    universe n = n : concatMap universe (rnodeChildren n)
    moved i = LetVarON intT i KeptRead TMove
    letWrapped o = NativeLetBN 16 (Bind LetCopy) (letVarN intT 14 KeptRead) (LetVarON intT 15 KeptRead o)
    own = callArgOwn (\_ o -> if o == TMove then AOwned else ANotOwned)
    built ts = concat [os | NativeManifoldM 2 _ (Modes _ _ _ os) _ _ <- nativeManifoldsUnder (RSM (demoteRefCalls pp own (root ts)))]
    root ts = SerialManifold 1 lang (ManifoldFull []) HeadManifoldFormLocalRoot (nativeLetS 20 (ManN (two ts)) (ReturnS (LetVarS Nothing 0)))
    two ts = NativeManifoldM 2 lang (Modes FormRef (map (const ParamBorrow) args) ResultOwned ts) (ManifoldFull [Arg i (R t) | Arg i (Native t) <- args]) (letVarN intT 14 KeptRead)
