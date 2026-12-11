{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : ProjectionTests
Description : The projection view of each node shape
-}
module ProjectionTests (projectionTests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import Test.QuickCheck (Gen, forAll, oneof, sized, elements, choose, counterexample)
import Data.Foldable (toList)
import qualified Data.Set as Set

import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax (letVarN, bndVarN, nativeLetN, ifN)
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
        let steps = snd (projectionSteps (get (rd 1) key))
        map stepGetPath steps @?= [Just [Right "k"]]
        map stepHasNoBounds steps @?= [True]
    , testCase "a getter of two paths has no one path" $
        map stepGetPath (snd (projectionSteps (get (rd 1) (SelectorKey ("a", SelectorEnd) [("b", SelectorEnd)])))) @?= [Nothing]
    , testCase "a bracket getter keeps its bounds" $ do
        let sel = SelectorKey ("k", SelectorBracketIndex SelectorEnd) []
            e = PatN ty (PatGet sel [NativeArgExpr (IntN fv 0)] (NativeArgExpr (rd 1)))
            steps = snd (projectionSteps e)
        view e @?= Just (1, RootLet, [Get [[Right "k"]] 1])
        map stepHasNoBounds steps @?= [False]
        map stepGetPath steps @?= [Nothing]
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
    , testCase "a place runs from its root outward" $
        placeView (ctor (elemAt (get (rd 1) key) 2) "Ok" 1)
          @?= Just (1, RootLet, [PField [Right "k"], PElem 2, PCtor "Ok" 1])
    , testCase "a variable alone is no place" $
        placeView (rd 1) @?= Nothing
    , testCase "a getter of two paths, a bracket and a slice are no place" $ do
        placeView (get (rd 1) (SelectorKey ("a", SelectorEnd) [("b", SelectorEnd)])) @?= Nothing
        placeView (bracket (rd 1)) @?= Nothing
        placeView (ctor (bracket (rd 1)) "Ok" 0) @?= Nothing
        placeView (PatN ty (PatGet SelectorBracketSlice [NativeArgExpr (IntN fv 0), NativeArgExpr (IntN fv 1), NativeArgExpr (IntN fv 1)] (NativeArgExpr (rd 1)))) @?= Nothing
    , testCase "a place of a value that is not a variable has no root" $
        placeView (ctor (IntN fv 0) "Ok" 0) @?= Nothing
    , testCase "the parts a let may take" $ do
        shapeOf (get (rd 1) key) @?= Just (TakeField [Right "k"])
        shapeOf (ctor (bndVarN ty 2 KeptRead) "Ok" 1) @?= Just (TakeCtor RootBound "Ok" 1)
        shapeOf (elemAt (rd 1) 3) @?= Just (TakeElem 3)
        shapeOf (ctor (elemAt (rd 1) 3) "Ok" 1) @?= Just (TakeElemCtor 3 "Ok" 1)
        shapeOf (ctor (ctor (rd 1) "Ok" 0) "Ok" 1) @?= Nothing
        shapeOf (elemAt (get (rd 1) key) 0) @?= Nothing
    , testCase "a nested constructor field is keyed by the field of its root" $
        (rootCtorField =<< placeOf (ctor (ctor (rd 1) "A" 0) "B" 1)) @?= Just 0
    , testCase "a read root passes through brackets and coercions" $ do
        readRootOf (bracket (rd 4)) @?= Just 4
        readRootOf (coerce (ctor (rd 4) "Ok" 0)) @?= Just 4
        readRootOf (IntN fv 0) @?= Nothing
    , testCase "an alias root names the let a value ends in" $ do
        aliasRootOf (nativeLetN 7 (ctor (rd 4) "Ok" 0) (rd 7)) @?= Just 7
        aliasRootOf (get (nativeLetN 7 (rd 4) (rd 5)) key) @?= Just 5
        aliasRootOf (bracket (rd 4)) @?= Nothing
    , testCase "past its own lets, an alias root is what the let refers into" $ do
        aliasRootPastLets (nativeLetN 7 (ctor (rd 4) "Ok" 0) (rd 7)) @?= Just 4
        aliasRootPastLets (get (nativeLetN 7 (rd 4) (rd 7)) key) @?= Just 4
        aliasRootPastLets (nativeLetN 7 (rd 4) (rd 5)) @?= Just 5
    , testCase "the alias roots of a conditional are those of both arms" $
        aliasRootsOf (ifN ty (rd 9) (ctor (rd 4) "Ok" 0) (coerce (rd 5))) @?= Set.fromList [4, 5]
    , testProperty "every place is an alias of its root" $
        forAll genExpr $ \e ->
          case placeOf e of
            Just p -> counterexample (show e) (all (== Just (plRoot p)) [aliasRootOf e, aliasRootPastLets e, readRootOf e])
            Nothing -> counterexample (show e) True
    , testProperty "an alias root is the only alias root" $
        forAll genExpr $ \e ->
          counterexample (show e) (maybe True (\r -> aliasRootsOf e == Set.singleton r) (aliasRootOf e))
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

placeView :: NativeExpr -> Maybe (Int, RootKind, [PStep])
placeView e = (\p -> (plRoot p, plRootKind p, map fst (toList (plPath p)))) <$> placeOf e

shapeOf :: NativeExpr -> Maybe TakeShape
shapeOf e = takeShapeOf =<< placeOf e

bracket :: NativeExpr -> NativeExpr
bracket s = PatN ty (PatGet (SelectorBracketIndex SelectorEnd) [NativeArgExpr (IntN fv 0)] (NativeArgExpr s))

coerce :: NativeExpr -> NativeExpr
coerce = CoerceN CoerceToOptional ty

-- | Expressions built of variables, projections of every shape, lets,
-- conditionals and coercions.
genExpr :: Gen NativeExpr
genExpr = sized go
  where
    go n
      | n <= 0 = leaf
      | otherwise =
          oneof
            [ leaf
            , (\s f -> ctor s "A" f) <$> sub <*> choose (0, 2)
            , (\s i -> elemAt s i) <$> sub <*> choose (0, 2)
            , (\s k -> get s (SelectorKey (k, SelectorEnd) [])) <$> sub <*> elements ["a", "b"]
            , (\s -> get s (SelectorKey ("a", SelectorEnd) [("b", SelectorEnd)])) <$> sub
            , bracket <$> sub
            , coerce <$> sub
            , nativeLetN <$> choose (1, 6) <*> sub <*> sub
            , ifN ty <$> sub <*> sub <*> sub
            ]
      where
        sub = go (n `div` 2)
    leaf = oneof [rd <$> choose (1, 6), (\i -> bndVarN ty i KeptRead) <$> choose (1, 6), pure (IntN fv 0)]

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
view e = case projectionSteps e of
  (LetVarON _ j _ _, steps) -> Just (j, RootLet, shape steps)
  (BndVarON _ j _ _, steps) -> Just (j, RootBound, shape steps)
  _ -> Nothing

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
