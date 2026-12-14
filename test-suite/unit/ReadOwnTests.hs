{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : ReadOwnTests
Description : The pass that puts an ownership decision on every read
-}
module ReadOwnTests (readOwnTests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), contextTransfers, nativeReturnsLocal, rnodeChildren, serialReadOf, serialReturnsLocal)
import Morloc.CodeGenerator.LetBind (Enclosing (..))
import Morloc.CodeGenerator.Ownership (ArmLend (..), LentResult (..), armLend, leafLends)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.ReadOwn
import Morloc.CodeGenerator.Forms (contextMarks)
import Morloc.CodeGenerator.Sinks (SinkCaps (..))
import Morloc.Language (makeLang)

readOwnTests :: TestTree
readOwnTests =
  testGroup
    "read ownership"
    [ testCase "every read is decided" $
        (unsetReads segment, unsetReads decided) @?= ([12, 10, 11, 10, 12], [])
    , testCase "a read is decided in the manifold whose body it is in" $
        readsOf decided @?= [(12, TKeep), (10, TLend), (11, TMove), (10, TKeep), (12, TKeep)]
    , testCase "a nested manifold's context is decided by the manifold that builds it" $
        map snd (contextTransfers (Just (modesOf3 decided)) [Arg 10 (Native ty0), Arg 11 (Native ty0)]) @?= [TMove, TKeep]
    , testCase "a context argument keeps its mark when it is decided" $
        contextMarks (modesOf3 decided) @?= [LastRead, LastRead]
    , testCase "a local's holding follows its parameter mode or binding" $
        [(i, holdingOf (localHoldings "C++" (const True) (InNative (held [])) ) i) | i <- [20 .. 24]]
          @?= [(20, Just HRef), (21, Just HValue), (22, Just HRef), (23, Just HRef), (24, Just HValue)]
    , testCase "a borrowed parameter of a type passed by value holds a value" $
        holdingOf (localHoldings "C++" (const False) (InNative (held []))) 20 @?= Just HValue
    , testCase "reads that agree with their holdings are accepted" $
        holdingViolations "C++" (const True) (const True) (root (held [(20, TLend), (21, TMove), (22, TLend), (23, TLend), (24, TKeep)])) @?= []
    , testCase "a move of a local that holds a reference is refused" $
        map (T.isInfixOf "holds a reference") (holdingViolations "C++" (const True) (const True) (root (held [(20, TMove)]))) @?= [True]
    , testCase "a lend of a local that holds a value is refused" $
        map (T.isInfixOf "but read") (holdingViolations "C++" (const True) (const True) (root (held [(24, TLend)]))) @?= [True]
    , testCase "a function-valued context argument is checked against its holding" $
        map (T.isInfixOf "holds a reference") (holdingViolations "C++" (const True) (const True) (root (capturing TMove))) @?= [True]
    , testCase "a closure takes a native or function capture whose read moves" $
        [ captureTakes "C++" t o
        | t <- [Native ty0, Function [Native ty0] (Native ty0)]
        , o <- [TMove, TKeep, TLend]
        ]
          @?= [True, False, False, True, False, False]
    , testCase "a closure never takes a serialized capture" $
        map (captureTakes "C++" (Serial ty0)) [TMove, TUnset] @?= [False, False]
    , testCase "a manifold the check is not asked about is skipped" $
        holdingViolations "C++" (const True) (/= 5) (root (held [(20, TMove)])) @?= []
    , testCase "spec-own-12-1" $
        holdingOf (localHoldings "C++" (const True) (InSerial rootWith)) 40 @?= Just HRef
    , testCase "a serial body's value is a local it reads past returns and lets" $ do
        serialReadOf 7 (ReturnS (ReturnS (LetVarS Nothing 7))) @?= True
        serialReadOf 7 (SerialLetS 8 (LetVarS Nothing 1) (LetVarS Nothing 7)) @?= True
        serialReadOf 7 (SerialLetS 8 (SerializeS (SerialNull fvA) (IntN fvA 1)) (LetVarS Nothing 7)) @?= False
        serialReadOf 7 (LetVarS Nothing 6) @?= False
    , testCase "a body returns a local of its own held by value" $ do
        serialReturnsLocal (ReturnS (LetVarS Nothing 7)) @?= True
        serialReturnsLocal (ReturnS (BndVarS Nothing 7)) @?= False
        nativeReturnsLocal (NativeLetBN 5 (Bind LetCopy) (IntN fvA 1) (ReturnN (letVarN ty0 5 LastRead))) @?= True
        nativeReturnsLocal (NativeLetBN 5 (Bind LetBorrow) (IntN fvA 1) (ReturnN (letVarN ty0 5 LastRead))) @?= False
        nativeReturnsLocal (ReturnN (bndVarN ty0 5 LastRead)) @?= False
    , testCase "an arm lends a reference the plan names, or a whole source kept in place" $ do
        let cl = CondLend (Set.fromList [2, 3]) Set.empty (Set.singleton 3)
            result = CondLend (Set.singleton 4) (Set.singleton 4) Set.empty
            rd i o = LetVarON ty0 i KeptRead o
        armLend (const False) cl (rd 2 TLend) @?= Just LendsRef
        armLend (const False) cl (rd 2 TKeep) @?= Nothing
        armLend (const False) cl (rd 3 TKeep) @?= Just LendsPlace
        armLend (const True) cl (rd 3 TKeep) @?= Nothing
        armLend (const False) cl (rd 3 TMove) @?= Nothing
        armLend (const False) result (rd 4 TLend) @?= Just LendsRef
        armLend (const False) cl {cdResultLeaves = Set.singleton 4} (rd 3 TKeep) @?= Nothing
        armLend (const False) cl (IntN fvA 1) @?= Nothing
    , testCase "a loop's base leaf is lent where it reads a named local as a reference" $ do
        let lr = LentResult [(0, 1)] ty0 [1] (Set.fromList [1, 6]) Set.empty Set.empty
        leafLends lr (LetVarON ty0 6 LastRead TLend) @?= True
        leafLends lr (LetVarON ty0 6 LastRead TMove) @?= False
        leafLends lr (BndVarON ty0 7 LastRead TLend) @?= False
    , testCase "a printer refuses a read with no decision" $ do
        r <- try (evaluate (transferOrFail "C++" TUnset))
        case r of
          Left (ErrorCall msg) -> assertBool msg ("no ownership decision" `isInfixOf` msg)
          Right o -> assertFailure ("decided " <> show o)
    ]
  where
    decided = decideTransfers "C++" (const True) noSinks decide built segment
    -- reads in manifold 3 are references; in manifold 2 a bound read moves
    -- and a let's read is kept
    decide enc local _ _ _ _ _
      | encId enc == 3 = TLend
      | local == BoundLocal = TMove
      | otherwise = TKeep
    built enc _ (NativeManifoldM m _ _ _ _) _
      | encId enc == 2 && m == 3 = [TMove, TKeep]
      | otherwise = []
    noSinks = SinkCaps (\_ _ -> Set.empty) (const True) (const False)
    encId (InNative (NativeManifoldM m _ _ _ _)) = m
    encId (InSerial (SerialManifold m _ _ _ _)) = m
    ty0 = VarF fvA
    fvA = FV (TV "a") (CV "a")
    modesOf3 sm = head ([md | RNM (NativeManifoldM 3 _ md _ _) <- nodes (RSM sm)] <> [ModesUnset])

-- | Manifold 5, built in a root that binds its context arguments, borrows
-- parameter 20 and takes 21, binds 22 by borrow, 23
-- lent and 24 by copy, and reads each local as given.
held :: [(Int, Transfer)] -> NativeManifold
held rs =
  NativeManifoldM 5 cpp (Modes FormRef [ParamBorrow, ParamTake] ResultOwned [(KeptRead, TKeep), (KeptRead, TKeep)]) (ManifoldFull [Arg 20 (R ty), Arg 21 (R ty)]) $
    NativeLetBN 22 (Bind LetBorrow) (IntN fv 0) $
      NativeLetBN 23 (Bind (LetLent LentCall Set.empty)) (IntN fv 0) $
        NativeLetBN 24 (Bind LetCopy) (IntN fv 0) (TupleN fv [LetVarON ty i KeptRead t | (i, t) <- rs])
  where
    cpp = makeLang "cpp" "cpp"
    fv = FV (TV "a") (CV "a")
    ty = VarF fv

-- | Manifold 5 borrows parameter 20 and builds manifold 6, which captures
-- 20 as a function value with the given transfer.
capturing :: Transfer -> NativeManifold
capturing o =
  NativeManifoldM 5 cpp (Modes FormRef [ParamBorrow] ResultOwned [(KeptRead, TKeep)]) (ManifoldFull [Arg 20 (R ty)]) $
    ManN (NativeManifoldM 6 cpp (Modes FormRef [ParamBorrow] ResultOwned [(LastRead, o)]) (ManifoldFull [Arg 20 (R (FunF [ty] ty))]) (IntN fv 0))
  where
    cpp = makeLang "cpp" "cpp"
    fv = FV (TV "a") (CV "a")
    ty = VarF fv

-- | A segment's root given a native parameter 40.
rootWith :: SerialManifold
rootWith = SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull [Arg 40 (R (VarF (FV (TV "a") (CV "a"))))]) HeadManifoldFormLocalRoot (ReturnS (LetVarS Nothing 0))

root :: NativeManifold -> SerialManifold
root nm@(NativeManifoldM _ _ _ form _) =
  SerialManifold 1 (makeLang "cpp" "cpp") (ManifoldFull []) HeadManifoldFormLocalRoot $
    foldr (\i b -> NativeLetBS i (Bind LetCopy) (IntN (FV (TV "a") (CV "a")) 0) b) (NativeLetBS 30 (Bind LetCopy) (ManN nm) (ReturnS (LetVarS Nothing 0))) [i | Arg i _ <- manifoldContext form]

-- | Manifold 2, in a serial root, takes parameter 11, binds local 10 and
-- loops on slot 12, and builds manifold 3, which reads 10 and captures 10 and parameter 11.
segment :: SerialManifold
segment =
  SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot $
    NativeLetBS 30 (Bind LetCopy) (ManN two) (ReturnS (LetVarS Nothing 0))
  where
    two =
      NativeManifoldM 2 cpp (Modes FormRef [ParamTake] ResultOwned []) (ManifoldPass [Arg 11 ty]) $
        NativeLetBN 12 (Bind LetCopy) (LoopNS ty (Slots [SlotOwned] Nothing) [(12, IntN fv 0)] (LoopBase (letVarN ty 12 KeptRead))) $
          NativeLetBN 10 (Bind LetCopy) (IntN fv 0) (TupleN fv [ManN three, bndVarN ty 11 LastRead, rd 10, rd 12])
    three = NativeManifoldM 3 cpp (Modes FormRef [ParamBorrow, ParamBorrow] ResultOwned [(LastRead, TUnset), (LastRead, TUnset)]) (ManifoldFull [Arg 10 (R ty), Arg 11 (R ty)]) (rd 10)
    rd i = letVarN ty i KeptRead
    cpp = makeLang "cpp" "cpp"
    fv = FV (TV "a") (CV "a")
    ty = VarF fv

-- | Every read under a node with its decision, in written order.
readsOf :: SerialManifold -> [(Int, Transfer)]
readsOf sm = [x | n <- nodes (RSM sm), x <- here n]
  where
    here n = case n of
      RN (LetVarON _ i _ o) -> [(i, o)]
      RN (BndVarON _ i _ o) -> [(i, o)]
      _ -> []

nodes :: RNode -> [RNode]
nodes n = n : concatMap nodes (rnodeChildren n)
