{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : ProjectionTests
Description : The projection view of each node shape
-}
module ProjectionTests (projectionTests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.List (isInfixOf)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax (letVarN, bndVarN)
import Morloc.CodeGenerator.Projection
import Morloc.CodeGenerator.Grammars.Translator.Imperative (FieldRead (..), projectionRead, takenSubject)

projectionTests :: TestTree
projectionTests =
  testGroup
    "projection view"
    [ testCase "a let variable is a projection with no steps" $
        view (rd 1) @?= Just (1, RootLet, [])
    , testCase "a bound variable is a projection with no steps" $
        view (bndVarN ty 2 KeptRead) @?= Just (2, RootBound, [])
    , testCase "a constructor field of a variable" $
        view (ctor (rd 1) "Ok" 0) @?= Just (1, RootLet, [Ctor "Ok" 0])
    , testCase "a list element of a variable" $
        view (elemAt (rd 1) 3) @?= Just (1, RootLet, [Elem 3])
    , testCase "steps run from the root outward" $
        view (ctor (elemAt (get (rd 1) key) 2) "Ok" 1)
          @?= Just (1, RootLet, [Get [[Right "k"]] 0, Elem 2, Ctor "Ok" 1])
    , testCase "a getter of one path with no bracket has that path" $ do
        let Just p = projection (get (rd 1) key)
        map stepGetPath (projSteps p) @?= [Just [Right "k"]]
        map isPlaceStep (projSteps p) @?= [True]
        map stepHasNoBounds (projSteps p) @?= [True]
    , testCase "a getter of two paths has no one path" $ do
        let Just p = projection (get (rd 1) (SelectorKey ("a", SelectorEnd) [("b", SelectorEnd)]))
        map stepGetPath (projSteps p) @?= [Nothing]
        map isPlaceStep (projSteps p) @?= [False]
    , testCase "a bracket getter keeps its bounds" $ do
        let sel = SelectorKey ("k", SelectorBracketIndex SelectorEnd) []
            Just p = projection (PatN ty (PatGet sel [NativeArgExpr (IntN fv 0)] (NativeArgExpr (rd 1))))
        view (PatN ty (PatGet sel [NativeArgExpr (IntN fv 0)] (NativeArgExpr (rd 1))))
          @?= Just (1, RootLet, [Get [[Right "k"]] 1])
        map stepHasNoBounds (projSteps p) @?= [False]
        map stepGetPath (projSteps p) @?= [Nothing]
    , testCase "a projection of a value that is not a variable has no root" $ do
        view (ctor (IntN fv 0) "Ok" 0) @?= Nothing
        shape (snd (projectionSteps (ctor (IntN fv 0) "Ok" 0))) @?= [Ctor "Ok" 0]
    , testCase "an expression that takes no step is no projection" $
        fmap (const ()) (outerStep (IntN fv 0)) @?= Nothing
    , testCase "a constructor field with other arguments is a compiler bug" $
        compilerBug (IntrinsicN ty IntrCtorField NoSlot [rd 1, IntN fv 0])
    , testCase "a list element with other arguments is a compiler bug" $
        compilerBug (IntrinsicN ty IntrListElem NoSlot [rd 1])
    , testCase "a part is taken where its root read moves" $ do
        takenSubject (root TMove) @?= True
        projectionRead lendAll (ctor (root TMove) "Ok" 0) @?= FieldTake
        projectionRead lendAll (elemAt (ctor (root TMove) "Ok" 0) 1) @?= FieldTake
    , testCase "a part of a root read at its last read that does not move is not taken" $ do
        takenSubject (root TLend) @?= False
        projectionRead lendAll (ctor (root TLend) "Ok" 0) @?= FieldBorrow
        projectionRead (const False) (ctor (root TKeep) "Ok" 0) @?= FieldCopy
    , testCase "a part below a getter is never taken" $
        projectionRead (const False) (ctor (get (root TMove) key) "Ok" 0) @?= FieldCopy
    , testCase "a list element is lent only from a local or a lent part" $ do
        projectionRead lendAll (elemAt (ctor (root TLend) "Ok" 0) 1) @?= FieldBorrow
        projectionRead lendAll (elemAt (get (root TLend) key) 1) @?= FieldCopy
    ]
  where
    key = SelectorKey ("k", SelectorEnd) []
    root = LetVarON ty 1 LastRead
    lendAll = const True
    compilerBug e = do
      r <- try (evaluate (length (snd (projectionSteps e))))
      case r of
        Left (ErrorCall msg) -> assertBool msg ("Compiler bug" `isInfixOf` msg)
        Right _ -> assertFailure "expected a compiler bug"

data Shape = Ctor Text Integer | Elem Integer | Get [[Either Int Text]] Int
  deriving (Show, Eq)

shape :: [Step] -> [Shape]
shape = map (one . stepKind)
  where
    one k = case k of
      StepCtor n i -> Ctor n i
      StepElem i -> Elem i
      StepGet sel bounds -> Get (ungroup sel) (length bounds)

view :: NativeExpr -> Maybe (Int, RootKind, [Shape])
view e = (\p -> (projRoot p, projRootKind p, shape (projSteps p))) <$> projection e

ty :: TypeF
ty = VarF fv

fv :: FVar
fv = FV (TV "a") (CV "a")

rd :: Int -> NativeExpr
rd i = letVarN ty i KeptRead

ctor :: NativeExpr -> Text -> Integer -> NativeExpr
ctor s n i = IntrinsicN ty IntrCtorField NoSlot [s, StrN fv n, IntN fv i]

elemAt :: NativeExpr -> Integer -> NativeExpr
elemAt s i = IntrinsicN ty IntrListElem NoSlot [s, IntN fv i]

get :: NativeExpr -> Selector -> NativeExpr
get s sel = PatN ty (PatGet sel [] (NativeArgExpr s))
