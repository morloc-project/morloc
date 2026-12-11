{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : LetBindTests
Description : How the C++ and Rust binding passes bind each native let
-}
module LetBindTests (letBindTests) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.LetBind (letBinds, unboundLets)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (CondLet (..), OwnCaps (..), PoolPlan (..), emptyPoolPlan, manifoldSigs)
import Morloc.CodeGenerator.OwnershipCheck (checkNative)
import Morloc.CodeGenerator.Pools.CAbi.Members.Cpp (CppTypeScope (..), cppBindLets, cppMemberCapsOf, cppSegment)
import Morloc.CodeGenerator.Prepare (memberCheckCaps)
import Morloc.CodeGenerator.OwnershipCheck (checkForm)
import Morloc.CodeGenerator.Pools.CAbi.Members.Rust (rustBindLets, rustTakeConflicts)
import Morloc.Language (makeLang)

letBindTests :: TestTree
letBindTests = testGroup "native let bindings" [cppCases, rustCases, unsetCases, checkCases]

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
        modeOf 14 (cppBindLets (== intT) (const False) released (cppSegment released sm) sm) @?= LetTake (TakeOne ReleaseArm)
    ]
  where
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
    bound = cppBindLets (== intT) (const False) pp (cppSegment pp sm) sm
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
        rustTakeConflicts caps pp 1 groups members sm @?= []
    , testCase "a take of a reference is listed as a conflict and bound as a reference" $ do
        let conflictGroups = Map.singleton 20 (TakeGroup 10 variantT "A" [(21, 1)])
        rustTakeConflicts caps byValue3 1 conflictGroups (Set.singleton 21) twoManifolds @?= [20]
        [b | (20, _, b) <- letBinds (rustBindLets caps byValue3 1 conflictGroups (Set.singleton 21) twoManifolds)]
          @?= [Bind LetBorrow, Bind (LetTake (TakeFirst (TakeGroup 10 variantT "A" [(21, 1)])))]
    ]
  where
    takeGroup = TakeGroup 9 variantT "A" [(10, 1), (11, 2)]
    groups = Map.singleton 10 takeGroup
    members = Set.fromList [10, 11]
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
    mode i = modeOf i (rustBindLets caps pp 1 groups members sm)
    -- let n20 in manifold 2, a part of parameter 10 it takes by reference,
    -- and in manifold 3, a part of parameter 11 it takes by value
    perManifold = rustBindLets caps byValue3 1 Map.empty Set.empty twoManifolds
    byValue3 = emptyPoolPlan {ppSigs = manifoldSigs (Map.singleton 3 (Set.singleton 0)) Map.empty Map.empty Map.empty}
    twoManifolds =
      SerialManifold 1 (makeLang "rust" "rs") (ManifoldFull []) HeadManifoldFormLocalRoot
        (nativeLetS 30 (ManN (partOf 2 10)) (nativeLetS 31 (ManN (partOf 3 11)) (ReturnS (LetVarS Nothing 0))))
    partOf m p =
      nativeManifold m (makeLang "rust" "rs") (ManifoldFull [Arg p (R variantT)])
        (nativeLetN 20 (IntrinsicN ty IntrCtorField NoSlot [bndVarN variantT p KeptRead, StrN fv "A", IntN fv 1]) (rd 20))
    caps = OwnCaps {ocCheap = const False, ocTagAfterTake = False, ocLends = const True, ocSharedTakes = False, ocTakesElems = False, ocGivesToSources = False}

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
