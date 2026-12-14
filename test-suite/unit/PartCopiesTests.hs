{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : PartCopiesTests
Description : A borrowed part copied where the borrow keeps its root from moving
-}
module PartCopiesTests (partCopiesTests) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Set as Set
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), markLastReadsSeeded, rnodeChildren)
import Morloc.CodeGenerator.LetBind (letModes)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (LetPlan (..), letPlan)
import Morloc.CodeGenerator.PartCopies
import Morloc.CodeGenerator.Projection (PKey (..), PStep (..), Place (..), RootKind (..), pathKeys, pathsOverlap)
import Morloc.CodeGenerator.ReadOwn (decideTransfers)
import Morloc.CodeGenerator.Sinks (SinkCaps (..), movesAt)
import Morloc.Data.Zip (zipSame)
import Morloc.Language (makeLang)

partCopiesTests :: TestTree
partCopiesTests =
  testGroup
    "a part copied so that its root moves"
    [ testCase "spec-own-6-20" $ do
        spine (decided (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])]))
          @?= [(10, LetCopy, []), (11, LetBorrow, [(10, TKeep)]), (12, LetCopy, [(10, TKeep)]), (13, LetCopy, [(11, TLend), (12, TKeep)])]
        spine (run (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])]))
          @?= [(10, LetCopy, []), (11, LetCopy, [(10, TKeep)]), (12, LetCopy, [(10, TMove)]), (13, LetCopy, [(11, TKeep), (12, TKeep)])]
    , testCase "the rebound lets are the ones named" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])])
          @?= Just (Set.singleton 11)
    , testCase "a let whose root does not move once decided again is left bound" $
        fmap (\p -> (pcLets p, pcReverted p)) (copyBlockingParts ((partCaps Set.empty) {pcRedecide = id}) (decided (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])])))
          @?= Just (Set.empty, Set.singleton 11)
    , testCase "a root whose copy shares what it holds is left alone" $
        copied (partCapsWith (== recT) Set.empty) (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])])
          @?= Nothing
    , testCase "a root given to a callee that may take it by reference is left alone" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (give 10), own (use [rd 11, rd 12])])
          @?= Nothing
    , testCase "a part kept while its root is only read is left alone" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (use [rd 10]), own (keep 11)])
          @?= Nothing
    , testCase "a root read again after the keep is left alone" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 10])])
          @?= Nothing
    , testCase "a root kept in one arm of a conditional after the let is left alone" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (ifN ty (bnd 2) (use [rd 11, keep 10]) (use [rd 11]))])
          @?= Nothing
    , testCase "a part bound in the arm that keeps the root is copied" $
        copied (partCaps Set.empty) (lets [own mk, own (ifN ty (bnd 2) (nativeLetB 20 LetBorrow (getB 10) (nativeLetB 21 LetCopy (keep 10) (use [rd 20, rd 21]))) (use [rd 10]))])
          @?= Just (Set.singleton 20)
    , testCase "a let the plan lends from is left alone" $
        copied (partCaps (Set.singleton 11)) (lets [own mk, borrow (getB 10), own (keep 10), own (use [rd 11, rd 12])])
          @?= Nothing
    , testCase "a part whose copy costs nothing is left alone" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getter cheap "b"), own (keep 10), own (use [letVarN cheap 11 KeptRead, rd 12])])
          @?= Nothing
    , testCase "two parts of one root that overlap are left alone" $
        copied (partCaps Set.empty) (lets [own mk3, borrow (getter3 "b"), borrow (getter3 "b"), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Nothing
    , testCase "a borrow dead before the keep is left bound" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), borrow (getter ty "c"), own (use [rd 12]), own (keep 10), own (use [rd 11, rd 14])])
          @?= Just (Set.singleton 11)
    , testCase "a live borrow that cannot be copied keeps the root" $
        copied (partCaps (Set.singleton 12)) (lets [own mk3, borrow (getter3 "b"), borrow (getter3 "c"), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Nothing
    , testCase "two live borrows apart, of a root with a third field, are both copied" $
        copied (partCaps Set.empty) (lets [own mk3, borrow (getter3 "b"), borrow (getter3 "c"), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Just (Set.fromList [11, 12])
    , testCase "two live borrows, one overlapping a dead third, are both copied" $ do
        copied (partCaps Set.empty) (lets [own mkN3, borrow (getN3 innerT ["a"]), borrow (getN3 ty ["y"]), borrow (getN3 ty ["a", "b"]), own (use [rd 13]), own (keep 10), own (use [rd 11, rd 12, rd 15])])
          @?= Just (Set.fromList [11, 12])
        copied (partCaps Set.empty) (lets [own mkN3, borrow (getN3 innerT ["a"]), borrow (getN3 ty ["y"]), borrow (getN3 ty ["a", "b"]), own (keep 10), own (use [rd 11, rd 12, rd 13, rd 14])])
          @?= Nothing
    , testCase "a carried root kept and then continued with is left alone" $
        copied (partCaps Set.empty) (lets [own (LoopNS ty (Slots [SlotOwned] Nothing) [(20, mk)] (LoopIf (bnd 2) (LoopNLetB 21 (Bind LetCopy) (nativeLetB 22 LetBorrow (getB 20) (use [rd 22, keep 20])) (LoopContinue [(20, rd 20)])) (LoopBase (rd 20))))])
          @?= Nothing
    , testCase "a borrow read only in the keep's step is copied" $
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), own (use [rd 11, keep 10])])
          @?= Just (Set.singleton 11)
    , testCase "parts that hold all the root holds are left bound" $ do
        copied (partCaps Set.empty) (lets [own mkC, borrow (getterC "b"), own (keep 10), own (use [rd 11, rd 12])])
          @?= Nothing
        copied (partCaps Set.empty) (lets [own mk, borrow (getB 10), borrow (getter ty "c"), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Nothing
    , testCase "a part and a part of it under one getter overlap" $ do
        copied (partCaps Set.empty) (lets [own mkNest, borrow (getPath innerT ["a"]), borrow (getPath ty ["a", "b"]), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Nothing
        copied (partCaps Set.empty) (lets [own mkNest, borrow (getPath ty ["a", "b"]), borrow (getPath innerT ["a"]), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Nothing
        copied (partCaps Set.empty) (lets [own mkNest, borrow (getPath ty ["a", "b"]), borrow (getPath ty ["a", "c"]), own (keep 10), own (use [rd 11, rd 12, rd 13])])
          @?= Just (Set.fromList [11, 12])
    , testCase "a path's keys count each field of a getter" $ do
        pathsOverlap [PField [Right "a"]] [PField [Right "a", Right "b"]] @?= True
        pathsOverlap [PField [Right "a", Right "b"]] [PField [Right "a"], PField [Right "b"]] @?= True
        pathsOverlap [PField [Right "a", Right "c"]] [PField [Right "a"], PField [Right "b"]] @?= False
        pathKeys [PField [Right "a", Left 1], PElem 2] @?= [KField (Right "a"), KField (Left 1), KElem 2]
    , testCase "a shared value on the path to a part is a shared path" $ do
        sharedOnPath shallow (place recT [(PField [Right "b"], ty)]) @?= False
        sharedOnPath shallow (place (listOf dataT) [(PElem 0, dataT), (PCtor "A" 0, ty)]) @?= True
        sharedOnPath shallow (place dataT [(PCtor "A" 0, ty)]) @?= True
        sharedOnPath shallow (place outerT [(PField [Right "r", Right "b"], ty)]) @?= False
        sharedOnPath shallow (place outerT [(PField [Right "d", Right "x"], ty)]) @?= True
        sharedOnPath shallow (place ty [(PField [Right "q", Right "b"], ty)]) @?= True
    ]

-- | 'copyBlockingParts' on a decided form, its rebound lets. A let the
-- pass chose and then left bound is a failure of its rule.
copied :: PartCaps -> SerialManifold -> Maybe (Set.Set Int)
copied pc sm = case copyBlockingParts pc (decided sm) of
  Nothing -> Nothing
  Just p
    | not (Set.null (pcReverted p)) -> error ("lets chosen whose root did not move: " <> show (pcReverted p))
    | Set.null (pcLets p) -> Nothing
    | otherwise -> Just (pcLets p)

-- | A form decided and given to 'copyBlockingParts', as 'prepareForm' does.
run :: SerialManifold -> SerialManifold
run sm = maybe d pcBody (copyBlockingParts (partCaps Set.empty) d)
  where
    d = decided sm

partCaps :: Set.Set Int -> PartCaps
partCaps = partCapsWith shallow

partCapsWith :: (TypeF -> Bool) -> Set.Set Int -> PartCaps
partCapsWith sh fixed = PartCaps caps (== cheap) sh fixed (const []) (lpAliases . letPlan . letModes) decided

-- | A form marked under the aliases its lets' bindings give, and decided.
decided :: SerialManifold -> SerialManifold
decided sm = decide (markLastReadsSeeded (lpAliases (letPlan (letModes sm))) (const []) sm)
  where
    decide = decideTransfers "C++" (const True) caps dec built
    dec _ _ h t _ r s
      | h == HRef = TLend
      | movesAt s, r == LastRead, t /= cheap = TMove
      | otherwise = TKeep
    built _ held (NativeManifoldM _ _ _ form _) at =
      [ if held i == HRef then TLend else if r == LastRead && movesAt s then TMove else TKeep
      | (Arg i _, (s, r)) <- zipSame (manifoldContext form) at
      ]

caps :: SinkCaps
caps = SinkCaps (\_ _ -> Set.empty) (const True) (const False)

shallow :: TypeF -> Bool
shallow t = case t of
  VariantF {} -> True
  _ -> False

-- | A serial root binding native lets 10, 11, ... to the given bindings
-- and right-hand sides.
lets :: [(LetMode, NativeExpr)] -> SerialManifold
lets xs = SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot (go (10 :: Int) xs)
  where
    go i ((m, x) : rest) = NativeLetBS i (Bind m) x (go (i + 1) rest)
    go _ [] = ReturnS (LetVarS Nothing 0)

own, borrow :: NativeExpr -> (LetMode, NativeExpr)
own x = (LetCopy, x)
borrow x = (LetBorrow, x)

nativeLetB :: Int -> LetMode -> NativeExpr -> NativeExpr -> NativeExpr
nativeLetB i m = NativeLetBN i (Bind m)

-- | Each let of the root's spine with its binding and the reads its value
-- makes.
spine :: SerialManifold -> [(Int, LetMode, [(Int, Transfer)])]
spine (SerialManifold _ _ _ _ e) = go e
  where
    go (NativeLetBS i (Bind m) x b) = (i, m, readsIn (RN x)) : go b
    go _ = []

readsIn :: RNode -> [(Int, Transfer)]
readsIn n = case n of
  RN (LetVarON _ i _ o) -> [(i, o)]
  RN (BndVarON _ i _ o) -> [(i, o)]
  RNM _ -> []
  _ -> concatMap readsIn (rnodeChildren n)

place :: TypeF -> [(PStep, TypeF)] -> Place
place rt steps = case [(st, NullN t) | (st, t) <- steps] of
  (s : rest) -> Place 10 RootLet rt (s :| rest)
  [] -> error "a place with no steps"

mk :: NativeExpr
mk = AppExeN recT (SrcCallP (Written 0) (src False)) []

-- | A tuple holding a copy of a local.
keep :: Int -> NativeExpr
keep i = TupleN (FV (TV "t") (CV "t")) [rd i]

-- | A call that may take its argument or take it by reference (CPP-1).
give :: Int -> NativeExpr
give i = AppExeN ty (SrcCallP (Written 0) (src False)) [NativeArgExpr (rd i)]

-- | An operator that only reads its arguments.
use :: [NativeExpr] -> NativeExpr
use xs = AppExeN ty (SrcCallP (Written 0) (src True)) (map NativeArgExpr xs)

getB :: Int -> NativeExpr
getB i = PatN ty (PatGet (SelectorKey ("b", SelectorEnd) []) [] (NativeArgExpr (letVarN recT i KeptRead)))

-- | A getter of one path of local 10, of type 'nestT'.
getPath :: TypeF -> [Text] -> NativeExpr
getPath t ks = PatN t (PatGet (foldr (\k sel -> SelectorKey (k, sel) []) SelectorEnd ks) [] (NativeArgExpr (letVarN nestT 10 KeptRead)))

mk3, mkN3, mkC :: NativeExpr
mk3 = AppExeN rec3T (SrcCallP (Written 0) (src False)) []
mkN3 = AppExeN nest3T (SrcCallP (Written 0) (src False)) []
mkC = AppExeN recC (SrcCallP (Written 0) (src False)) []

-- | A getter of a field of local 10, of type 'rec3T'.
getter3 :: Text -> NativeExpr
getter3 k = PatN ty (PatGet (SelectorKey (k, SelectorEnd) []) [] (NativeArgExpr (letVarN rec3T 10 KeptRead)))

-- | A getter of a field of local 10, of type 'recC'.
getterC :: Text -> NativeExpr
getterC k = PatN ty (PatGet (SelectorKey (k, SelectorEnd) []) [] (NativeArgExpr (letVarN recC 10 KeptRead)))

-- | A getter of one path of local 10, of type 'nest3T'.
getN3 :: TypeF -> [Text] -> NativeExpr
getN3 t ks = PatN t (PatGet (foldr (\k sel -> SelectorKey (k, sel) []) SelectorEnd ks) [] (NativeArgExpr (letVarN nest3T 10 KeptRead)))

mkNest :: NativeExpr
mkNest = AppExeN nestT (SrcCallP (Written 0) (src False)) []

getter :: TypeF -> Text -> NativeExpr
getter t k = PatN t (PatGet (SelectorKey (k, SelectorEnd) []) [] (NativeArgExpr (letVarN recT 10 KeptRead)))

rd :: Int -> NativeExpr
rd i = letVarN ty i KeptRead

bnd :: Int -> NativeExpr
bnd i = bndVarN ty i KeptRead

src :: Bool -> Source
src op = Source (SrcName "f") cpp Nothing (EV "f") Nothing [] [] False op False

cpp :: Lang
cpp = makeLang "cpp" "cpp"

cheap :: TypeF
cheap = VarF (FV (TV "i") (CV "i"))

ty :: TypeF
ty = VarF (FV (TV "a") (CV "a"))

recT :: TypeF
recT = NamF NamRecord (FV (TV "R") (CV "R")) [] [(Key "b", ty), (Key "c", ty)]

rec3T :: TypeF
rec3T = NamF NamRecord (FV (TV "R3") (CV "R3")) [] [(Key "b", ty), (Key "c", ty), (Key "d", ty)]

-- | A record whose only field besides @b@ costs nothing to copy.
recC :: TypeF
recC = NamF NamRecord (FV (TV "RC") (CV "RC")) [] [(Key "b", ty), (Key "n", cheap)]

nest3T :: TypeF
nest3T = NamF NamRecord (FV (TV "N3") (CV "N3")) [] [(Key "a", innerT), (Key "y", ty), (Key "z", ty)]

nestT :: TypeF
nestT = NamF NamRecord (FV (TV "N") (CV "N")) [] [(Key "a", innerT), (Key "z", ty)]

innerT :: TypeF
innerT = NamF NamRecord (FV (TV "I") (CV "I")) [] [(Key "b", ty), (Key "c", ty)]

outerT :: TypeF
outerT = NamF NamRecord (FV (TV "O") (CV "O")) [] [(Key "r", recT), (Key "d", dataT)]

dataT :: TypeF
dataT = VariantF (FV (TV "D") (CV "D")) [] [("A", [ty])]

listOf :: TypeF -> TypeF
listOf t = AppF (VarF (FV (TV "List") (CV "std::vector"))) [TyA t]
