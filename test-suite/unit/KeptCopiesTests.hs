{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : KeptCopiesTests
Description : Copies of a value kept several times in one step, bound ahead of it
-}
module KeptCopiesTests (keptCopiesTests) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), markLastReadsSeeded, rnodeChildren)
import Morloc.CodeGenerator.KeptCopies
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.ReadOwn (decideTransfers)
import Morloc.CodeGenerator.Sinks (SinkCaps (..), movesAt)
import Morloc.Data.Zip (indexed, zipSame)
import Morloc.Language (makeLang)

keptCopiesTests :: TestTree
keptCopiesTests =
  testGroup
    "copies of a value kept in one step"
    [ testCase "spec-own-2-21" $
        spine (lets [mk, tup [rd 10, rd 10]])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
    , testCase "a value kept three times is copied twice and moved once" $
        spine (lets [mk, tup [rd 10, rd 10, rd 10]])
          @?= [(10, []), (12, [(10, TKeep)]), (13, [(10, TKeep)]), (11, [(12, TMove), (13, TMove), (10, TMove)])]
    , testCase "a value read after the step is left alone" $
        spine (lets [mk, tup [rd 10, rd 10], tup [rd 10, rd 11]])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)]), (12, [(10, TMove), (11, TMove)])]
    , testCase "a value the step also only reads is left alone" $
        spine (lets [mk, tup [rd 10, rd 10, AppExeN ty (SrcCallP (Written 0) (src True)) [NativeArgExpr (rd 10)]]])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep), (10, TKeep)])]
    , testCase "a value the step reads through a local referring into it is left alone" $
        spineWith (Map.fromList [(11, [10])]) (borrowing (tup [rd 10, rd 10, rd 11]))
          @?= [(10, []), (11, [(10, TKeep)]), (12, [(10, TKeep), (10, TKeep), (11, TLend)])]
    , testCase "a value a closure built in the step captures is left alone" $
        spine (lets [mk, tup [rd 10, rd 10, ManN (closure [10])]])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)])]
    , testCase "a value kept twice in a loop's body is left alone" $
        spine (lets [mk, LoopNS ty (Slots [SlotOwned] Nothing) [(1, IntN fv 0)] (LoopBase (tup [rd 10, rd 10]))])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)])]
    , testCase "each arm of a conditional copies ahead of its own step" $
        arms (lets [mk, ifN ty (bnd 2) (tup [rd 10, rd 10]) (tup [rd 10, rd 10])])
          @?= [[(12, [(10, TKeep)]), (0, [(12, TMove), (10, TMove)])], [(13, [(10, TKeep)]), (0, [(13, TMove), (10, TMove)])]]
    , testCase "a conditional lent where it lies, or its test, copies nothing ahead" $ do
        arms (lets [mk, IfNC ty (CondLent (CondLend Set.empty Set.empty Set.empty)) (bnd 2) (NativeLetBN 20 (Bind LetCopy) (tup [rd 10, rd 10]) (rd 20)) (rd 10)])
          @?= [[(20, [(10, TKeep), (10, TKeep)]), (0, [(20, TMove)])], [(0, [(10, TMove)])]]
        test (lets [mk, ifN ty (NativeLetBN 20 (Bind LetCopy) (tup [rd 10, rd 10]) (rd 20)) (IntN fv 0) (IntN fv 1)])
          @?= [(20, [(10, TKeep), (10, TKeep)]), (0, [(20, TKeep)])]
    , testCase "a value given to a callee once is moved there, and copied where it is kept" $
        spine (lets [mk, tup [rd 10, AppExeN ty (SrcCallP (Written 0) (src False)) [NativeArgExpr (rd 10)]]])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
    , testCase "a value given to two callees is left alone" $
        spine (lets [mk, AppExeN ty (SrcCallP (Written 0) (src False)) (map (NativeArgExpr . rd) [10, 10])])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)])]
    , testCase "a manifold's by-value positions keep; a position only its second form takes does not" $ do
        spine (lets [mk, AppExeN ty (RecCallP 2 Nothing) (map (NativeArgExpr . rd) [10, 10])])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
        spine (lets [mk, tup [rd 10, AppExeN ty (RecCallP 3 Nothing) [NativeArgExpr (rd 10)]]])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)])]
    , testCase "a value whose copy costs nothing is left alone" $
        spine (lets [mk, TupleN fv [letVarN cheap 10 KeptRead, letVarN cheap 10 KeptRead]])
          @?= [(10, []), (11, [(10, TKeep), (10, TKeep)])]
    , testCase "the read left to move is the last in evaluation order" $ do
        spine (lets [mk, tup [rd 10, AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (rd 10)]]])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
        lastRead (lets [mk, tup [AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (rd 10)], rd 10]])
          @?= Just (11, 1)
        lastRead (lets [mk, AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (AppExeN ty (RecCallP 2 Nothing) [NativeArgExpr (rd 10)]), NativeArgExpr (rd 10)]])
          @?= Just (11, 1)
    , testCase "a parameter a native manifold owns is copied ahead of its body's step" $
        nativeSpine (taking (ReturnN (tup [bnd 20, bnd 20])))
          @?= [(33, [(20, TKeep)]), (0, [(33, TMove), (20, TMove)])]
    , testCase "the copies are the lets numbered from the base, and nothing else" $ do
        fmap hoCopies (hoistKeptCopies (keptCaps Map.empty) 1000 (decided Map.empty (lets [mk, tup [rd 10, rd 10]])))
          @?= Just (Set.singleton 1000)
        fmap hoCopies (hoistKeptCopies (keptCaps Map.empty) 1000 (decided Map.empty (lets [mk, tup [rd 10, rd 10], tup [rd 10, rd 11]])))
          @?= Nothing
    , testCase "a debug or cache wrapper's body copies inside the wrapper" $ do
        wrapped (DebugWrapS ty 1 [])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
        wrapped (CacheBodyS ty (SerialTuple Nothing fv []) "c" 1 [])
          @?= [(10, []), (12, [(10, TKeep)]), (11, [(12, TMove), (10, TMove)])]
    ]

-- | The forms 'prepareForm' gives 'hoistKeptCopies' and makes of it:
-- marked and decided before and after.
run :: Map.Map Int [Int] -> SerialManifold -> SerialManifold
run aliases sm = maybe d (decided aliases . hoBody) (hoistKeptCopies (keptCaps aliases) 0 d)
  where
    d = decided aliases sm

-- | A form marked and decided.
decided :: Map.Map Int [Int] -> SerialManifold -> SerialManifold
decided aliases = decide . mark
  where
    kc = keptCaps aliases
    mark = markLastReadsSeeded (kcAliases kc) (kcParams kc)
    decide = decideTransfers "C++" (const True) (kcSinks kc) dec built
    dec _ _ h t _ r s
      | h == HRef = TLend
      | movesAt s, r == LastRead, t /= cheap = TMove
      | otherwise = TKeep
    built _ held (NativeManifoldM _ _ _ form _) at =
      [ if held i == HRef then TLend else if r == LastRead && movesAt s then TMove else TKeep
      | (Arg i _, (s, r)) <- zipSame (manifoldContext form) at
      ]

keptCaps :: Map.Map Int [Int] -> KeptCaps
keptCaps aliases = KeptCaps caps (== cheap) aliases params
  where
    params 5 = [20]
    params _ = []

-- | Manifold 2 takes both positions by value in every form; manifold 3
-- takes position 0 only in its second form.
caps :: SinkCaps
caps = SinkCaps takes (const True) (const False)
  where
    takes 2 _ = Set.fromList [0, 1]
    takes 3 FormByValue = Set.singleton 0
    takes _ _ = Set.empty

-- | A serial root binding native lets 10, 11, ... by copy to the given
-- right-hand sides.
lets :: [NativeExpr] -> SerialManifold
lets xs = root (go (10 :: Int) xs)
  where
    go i (x : rest) = NativeLetBS i (Bind LetCopy) x (go (i + 1) rest)
    go _ [] = ReturnS (LetVarS Nothing 0)

-- | Let 10, let 11 borrowing it, and a step.
borrowing :: NativeExpr -> SerialManifold
borrowing step =
  root (NativeLetBS 10 (Bind LetCopy) mk (NativeLetBS 11 (Bind LetBorrow) (rd 10) (NativeLetBS 12 (Bind LetCopy) step (ReturnS (LetVarS Nothing 0)))))

-- | Native manifold 5 takes parameter 20 by value, built in a root.
taking :: NativeExpr -> SerialManifold
taking body =
  root (NativeLetBS 30 (Bind LetCopy) (ManN (NativeManifoldM 5 cpp (Modes FormRef [ParamTake] ResultOwned []) (ManifoldPass [Arg 20 ty]) body)) (ReturnS (LetVarS Nothing 0)))

root :: SerialExpr -> SerialManifold
root = SerialManifold 1 cpp (ManifoldFull []) HeadManifoldFormLocalRoot

-- | A closure capturing @ctx@.
closure :: [Int] -> NativeManifold
closure ctx = NativeManifoldM 40 cpp (Modes FormRef [ParamBorrow] ResultOwned [(KeptRead, TUnset) | _ <- ctx]) (ManifoldPart [Arg i (R ty) | i <- ctx] [Arg 41 ty]) (IntN fv 0)

-- | Each let of the root's spine after 'run', with the reads its value
-- makes (nested manifolds aside).
spine :: SerialManifold -> [(Int, [(Int, Transfer)])]
spine = spineWith Map.empty

spineWith :: Map.Map Int [Int] -> SerialManifold -> [(Int, [(Int, Transfer)])]
spineWith aliases sm = case run aliases sm of
  SerialManifold _ _ _ _ e -> go e
  where
    go (NativeLetBS i _ x b) = (i, readsIn (RN x)) : go b
    go _ = []

-- | The lets of a root whose body, the lets of spec-own-2-21, is wrapped
-- by @wrap@, after 'run'.
wrapped :: (SerialExpr -> SerialExpr) -> [(Int, [(Int, Transfer)])]
wrapped wrap = case lets [mk, tup [rd 10, rd 10]] of
  SerialManifold m l f h e -> case run Map.empty (SerialManifold m l f h (wrap e)) of
    SerialManifold _ _ _ _ (DebugWrapS _ _ _ b) -> go b
    SerialManifold _ _ _ _ (CacheBodyS _ _ _ _ _ b) -> go b
    _ -> []
  where
    go (NativeLetBS i _ x b) = (i, readsIn (RN x)) : go b
    go _ = []

-- | The lets and step of each arm of the conditional let 11 is bound to,
-- the step as index 0.
arms :: SerialManifold -> [[(Int, [(Int, Transfer)])]]
arms sm = case run Map.empty sm of
  SerialManifold _ _ _ _ (NativeLetBS _ _ _ (NativeLetBS _ _ (IfNC _ _ _ a b) _)) -> [native a, native b]
  _ -> []

-- | The lets and value of the test of the conditional let 11 is bound to.
test :: SerialManifold -> [(Int, [(Int, Transfer)])]
test sm = case run Map.empty sm of
  SerialManifold _ _ _ _ (NativeLetBS _ _ _ (NativeLetBS _ _ (IfNC _ _ c _ _) _)) -> native c
  _ -> []

-- | The lets and step of native manifold 5's body after 'run'.
nativeSpine :: SerialManifold -> [(Int, [(Int, Transfer)])]
nativeSpine sm = case run Map.empty sm of
  SerialManifold _ _ _ _ (NativeLetBS _ _ (ManN (NativeManifoldM _ _ _ _ e)) _) -> native e
  _ -> []

native :: NativeExpr -> [(Int, [(Int, Transfer)])]
native (NativeLetBN i _ x b) = (i, readsIn (RN x)) : native b
native e = [(0, readsIn (RN e))]

-- | The let whose read of local 10 moves, and that read's place among the
-- step's reads of 10 and its copies, in evaluation order.
lastRead :: SerialManifold -> Maybe (Int, Int)
lastRead sm = case [(i, k) | (i, rs) <- spine sm, (k, (10, TMove)) <- indexed [r | r@(j, _) <- rs, j == 10 || j >= 12]] of
  [x] -> Just x
  _ -> Nothing

readsIn :: RNode -> [(Int, Transfer)]
readsIn n = case n of
  RN (LetVarON _ i _ o) -> [(i, o)]
  RN (BndVarON _ i _ o) -> [(i, o)]
  RNM _ -> []
  _ -> concatMap readsIn (rnodeChildren n)

mk :: NativeExpr
mk = AppExeN ty (SrcCallP (Written 0) (src False)) []

rd :: Int -> NativeExpr
rd i = letVarN ty i KeptRead

bnd :: Int -> NativeExpr
bnd i = bndVarN ty i KeptRead

tup :: [NativeExpr] -> NativeExpr
tup = TupleN fv

src :: Bool -> Source
src op = Source (SrcName "f") cpp Nothing (EV "f") Nothing [] [] False op False

cpp :: Lang
cpp = makeLang "cpp" "cpp"

cheap :: TypeF
cheap = VarF (FV (TV "i") (CV "i"))

ty :: TypeF
ty = VarF fv

fv :: FVar
fv = FV (TV "a") (CV "a")
