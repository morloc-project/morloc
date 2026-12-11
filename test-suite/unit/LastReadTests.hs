{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : LastReadTests
Description : Which reads of a loop's values 'markLastReads' marks as their last
-}
module LastReadTests (lastReadTests) where

import qualified Data.Map.Strict as Map
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

import qualified Data.Set as Set
import Morloc.CodeGenerator.Grammars.Common (D (..), sealLoop)
import Morloc.CodeGenerator.Forms (contextMarks)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), rnodeChildren, loopBorrowLocals, markLastReads, markLastReadsInBody, markLastReadsInNative, markLastReadsWith, namesIn, usesIndex)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.OwnershipCheck (checkLastReadsNative)
import Morloc.Data.Zip (indexedFrom, zipSame)
import Morloc.Language (makeLang)

-- | A loop continue whose values fill the carried slots 1, 2, ... in order.
cont :: [ne] -> LoopBody ne se b
cont xs = LoopContinue (indexedFrom 1 xs)

lastReadTests :: TestTree
lastReadTests = testGroup "ownership in native loops" [lastReadCases, borrowCases]

-- | Which locals of a loop over borrowed parameter 5 hold a borrow (OWN-6).
borrowCases :: TestTree
borrowCases =
  testGroup
    "borrowed loop locals"
    -- a walk into what it was lent carries a borrow
    [ testCase "spec-own-6-2" $
        borrows [(1, par 5)] (LoopIf (rd 1) (LoopBase (IntN fv 0)) (loopNLet 10 (field 1) (cont [rd 10])))
          @?= [1, 10]
    -- an alias of a borrow is a borrow
    , testCase "spec-own-6-3" $
        borrows [(1, par 5)] (loopNLet 10 (rd 1) (loopNLet 11 (field 10) (cont [rd 11])))
          @?= [1, 10, 11]
    -- a fresh value in any continue makes the local own its value
    , testCase "spec-own-6-4" $
        borrows [(1, par 5)] (LoopIf (rd 1) (cont [field 1]) (cont [tup [rd 1]]))
          @?= []
    -- a local replaced by one that owns its value owns its own
    , testCase "spec-own-6-5" $
        borrows [(1, par 5), (2, par 5)] (cont [rd 2, tup [rd 1]])
          @?= []
    -- a local started from a value it was not lent owns it
    , testCase "spec-own-6-6" $
        borrows [(1, IntN fv 0)] (cont [rd 1])
          @?= []
    -- a let naming part of an owned value owns its value
    , testCase "spec-own-6-7" $
        borrows [(1, par 5), (2, par 5)] (loopNLet 10 (field 2) (cont [rd 1, tup [rd 10]]))
          @?= [1]
    -- a part of a type that may not be borrowed is a value
    , testCase "spec-own-6-9" $
        borrowsIf ((/= cheap) . typeFof) [(1, par 5)] (loopNLet 10 (IntrinsicN cheap IntrCtorField NoSlot [rd 1, StrN fv "Link", IntN fv 0]) (loopNLet 11 (field 1) (cont [rd 11])))
          @?= [1, 11]
    -- an index bound twice is never a borrow, nor is a local replaced by it
    , testCase "spec-own-6-8" $
        borrows [(1, par 5)] (LoopIf (rd 1) (loopNLet 10 (field 1) (cont [rd 10])) (loopNLet 10 (tup [rd 1]) (LoopBase (rd 10))))
          @?= []
    -- a local bound to a match whose every arm is a part, or fails, is a borrow
    , testCase "spec-own-6-10" $
        borrows [(1, par 5)] (loopNLet 10 (ifN ty (tag 1 "End") (rd 1) (ifN ty (tag 1 "Link") (nativeLetN 11 (field 1) (rd 11)) failed)) (cont [rd 10]))
          @?= [1, 10, 11]
    -- a match with an arm that builds a value owns its value
    , testCase "spec-own-6-11" $
        borrows [(1, par 5)] (loopNLet 10 (ifN ty (tag 1 "End") (tup [rd 1]) (field 1)) (cont [rd 10]))
          @?= []
    -- a match whose arm binds a type that may not be borrowed owns its value
    , testCase "spec-own-6-12" $
        borrowsIf ((/= cheap) . typeFof) [(1, par 5)] (loopNLet 10 (ifN ty (tag 1 "Link") (nativeLetN 11 (IntrinsicN cheap IntrCtorField NoSlot [rd 1, StrN fv "Link", IntN fv 0]) (rd 11)) (rd 1)) (cont [rd 10]))
          @?= []
    -- a conditional on anything but constructor tags owns its value
    , testCase "spec-own-6-13" $
        borrows [(1, par 5)] (loopNLet 10 (ifN ty (rd 2) (field 1) (rd 1)) (cont [rd 10]))
          @?= []
    -- a let outside a loop naming part of a borrow is a borrow, and so is
    -- one naming part of it
    , testCase "spec-own-6-15" $
        Set.toList (loopBorrowLocals (const True) (Set.singleton 5) (RN (nativeLetN 10 (field 5) (nativeLetN 11 (field 10) (rd 11)))))
          @?= [10, 11]
    -- a nested pattern: a test of both tags, bound to a local, then a field
    -- of a field
    , testCase "spec-own-6-16" $
        borrows [(1, par 5)] (cont [ifN ty (nativeLetN 12 (ifN ty (tag 1 "Link") (IntrinsicN ty IntrTagTest NoSlot [field 1, StrN fv "Link"]) (LogN fv False)) (rd 12)) (nativeLetN 11 (IntrinsicN ty IntrCtorField NoSlot [field 1, StrN fv "Link", IntN fv 1]) (rd 11)) (rd 1)])
          @?= [1, 11]
    -- a let in a serial body naming part of a borrow is a borrow, and so
    -- is one naming part of it
    , testCase "spec-own-6-18" $
        Set.toList (loopBorrowLocals (const True) (Set.singleton 5) (RS (nativeLetS 10 (field 5) (nativeLetS 11 (field 10) (LetVarS Nothing 3)))))
          @?= [10, 11]
    -- a loop's let that refers into a value the frame owns stays a borrow,
    -- and so does a let naming part of it
    , testCase "spec-own-6-19" $
        Set.toList (loopBorrowLocals (const True) (Set.fromList [5, 10]) (RN (loopN ty [(1, IntN fv 0)] (loopNLet 10 (tup [rd 1]) (loopNLet 11 (field 10) (LoopBase (rd 11)))))))
          @?= [11]
    ]
  where
    par i = bndVarN ty i KeptRead
    tag i n = IntrinsicN ty IntrTagTest NoSlot [rd i, StrN fv n]
    failed = IntrinsicN ty IntrThrow NoSlot [StrN fv "no clause matched the argument"]
    cheap = VarF (FV (TV "i") (CV "i"))
    field i = IntrinsicN ty IntrCtorField NoSlot [rd i, StrN fv "Link", IntN fv 1]
    borrows = borrowsIf (const True)
    borrowsIf ok starts b = Set.toList (loopBorrowLocals ok (Set.singleton 5) (RN (loopN ty starts b)))

lastReadCases :: TestTree
lastReadCases =
  testGroup
    "last reads"
    -- a read with none after it is marked
    [ testCase "spec-own-2-1" $
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (rd 10))))
          @?= [[1], [10]]
    -- only the later of two reads is marked
    , testCase "spec-own-2-2" $
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (tup [rd 10, rd 1]))))
          @?= [[], [10, 1]]
    -- two reads in one step are both kept
    , testCase "spec-own-2-3" $
        marks (loop [1] (LoopBase (tup [rd 1, rd 1])))
          @?= [[]]
    -- the continue's values are one step
    , testCase "spec-own-2-4" $
        marks (loop [1, 2] (cont [rd 1, tup [rd 2, rd 1]]))
          @?= [[2]]
    -- a read in a closure is kept and keeps every earlier read
    , testCase "spec-own-3-1" $
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (DoBlockN ty (rd 1)))))
          @?= [[], []]
    -- each branch marks its own last read
    , testCase "spec-own-2-5" $
        marks (loop [1] (LoopIf (rd 2) (LoopBase (rd 1)) (cont [tup [rd 1]])))
          @?= [[], [1], [1]]
    -- a read of a local that refers into a value is a read of the value, in
    -- its own step
    , testCase "spec-own-2-7" $
        marksWith (Map.fromList [(10, 1)]) (loop [1] (loopNLet 10 (rd 1) (LoopBase (tup [rd 10, rd 1]))))
          @?= [[], [10]]
    -- and after it
    , testCase "spec-own-2-8" $ do
        marks (loop [1] (loopNLet 10 (rd 1) (loopNLet 11 (rd 1) (LoopBase (rd 10)))))
          @?= [[], [1], [10]]
        marksWith (Map.fromList [(10, 1)]) (loop [1] (loopNLet 10 (rd 1) (loopNLet 11 (rd 1) (LoopBase (rd 10)))))
          @?= [[], [], [10]]
    -- a chain of locals referring into one another counts toward each link
    , testCase "spec-own-2-9" $
        marksWith (Map.fromList [(10, 1), (11, 10)]) (loop [1] (loopNLet 10 (rd 1) (loopNLet 11 (rd 10) (loopNLet 12 (rd 10) (LoopBase (rd 11))))))
          @?= [[], [], [], [11]]
    -- outside a loop, the later of two reads in different steps is the last
    , testCase "spec-own-2-10" $
        bodyMarks (lets [IntN fv 0, tup [rd 10], tup [rd 10, rd 11]])
          @?= [[], [], [10, 11]]
    -- two reads in one step are both kept
    , testCase "spec-own-2-11" $
        bodyMarks (lets [IntN fv 0, tup [rd 10, rd 10]])
          @?= [[], []]
    -- a conditional's reads are counted along its paths: one read in each
    -- arm is the last read in each
    , testCase "spec-own-2-12" $ do
        bodyMarks (lets [IntN fv 0, ifN ty (rd 2) (rd 10) (tup [rd 10, IntN fv 1])])
          @?= [[], [10, 10]]
        bodyMarks (lets [IntN fv 0, ifN ty (rd 2) (rd 10) (tup [rd 10, rd 10])])
          @?= [[], [10]]
    -- a conditional bound by a let marks each arm as a body of its own, its
    -- lets included
    , testCase "spec-own-2-13" $
        bodyMarks (lets [IntN fv 0, ifN ty (rd 2) (nativeLetN 20 (rd 10) (tup [rd 20, rd 10])) (rd 10)])
          @?= [[], [20, 10, 10]]
    -- a read after a let-bound conditional keeps the reads in its arms
    , testCase "spec-own-2-14" $
        bodyMarks (lets [IntN fv 0, ifN ty (rd 2) (nativeLetN 20 (rd 10) (tup [rd 20, rd 10])) (rd 10), tup [rd 10]])
          @?= [[], [20], [10]]
    -- the same in a loop body
    , testCase "spec-own-2-15" $
        marks (loop [1] (loopNLet 10 (ifN ty (rd 2) (nativeLetN 20 (rd 1) (tup [rd 20])) (rd 1)) (LoopBase (tup [rd 10, rd 1]))))
          @?= [[20], [10, 1]]
    -- and in a native manifold's body, where a let's right-hand side that is
    -- a body of lets marks its own lets
    , testCase "spec-own-2-16" $
        nativeMarks (nativeLetN 10 (IntN fv 0) (nativeLetN 11 (nativeLetN 20 (rd 10) (tup [rd 20])) (tup [rd 11])))
          @?= [10, 20, 11]
    -- a loop's next values run the lets they depend on first, one value
    -- after another, each a step of its own
    , testCase "spec-own-2-17" $ do
        sealed (sealLoop (cont [D (rd 10) [(10, Right (tup [rd 1]))], D (rd 12) [(12, Right (tup [rd 11])), (11, Right (rd 1))]]))
          @?= ([10, 11, 12], [False, False])
        -- a let two values share is bound once
        sealed (sealLoop (cont [D (rd 10) [(10, Right (rd 1))], D (tup [rd 10]) [(10, Right (rd 1))]]))
          @?= ([10], [False, False])
        -- a leaf that depends on a serial let keeps its lets in its values
        sealed (sealLoop (cont [D (rd 10) [(10, Right (rd 1))], D (rd 11) [(11, Left (LetVarS Nothing 3))]]))
          @?= ([], [True, False])
    -- a call of a local function is a read of it
    , testCase "spec-own-2-18" $
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (tup [rd 10, AppExeN ty (LocalCallP 1) []]))))
          @?= [[], [10]]
    -- so is a reference to one that is not applied
    , testCase "spec-own-2-20" $ do
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (tup [rd 10, ExeN ty (LocalCallP 1)]))))
          @?= [[], [10]]
        marks (loop [1] (loopNLet 10 (rd 1) (LoopBase (tup [rd 10, ExeN ty (PapplyP 1)]))))
          @?= [[], [10]]
        bodyMarks (lets [IntN fv 0, DoBlockN ty (ExeN ty (LocalCallP 10)), tup [rd 10, rd 11]])
          @?= [[], [], [11]]
    , testCase "the names under an expression include the local functions it calls or names" $
        namesIn (tup [AppExeN ty (LocalCallP 1) [], AppExeN ty (PapplyP 2) [], ExeN ty (LocalCallP 3), ExeN ty (PapplyP 4)])
          @?= Set.fromList [1, 2, 3, 4]
    , testCase "building a manifold at a local's last read marks its context argument" $ do
        buildMarks (lets [IntN fv 0, ManN (built [10]), tup [rd 11]]) @?= [[LastRead]]
        buildMarks (lets [IntN fv 0, ManN (built [10]), tup [rd 10, rd 11]]) @?= [[KeptRead]]
        buildMarks (lets [IntN fv 0, tup [ManN (built [10]), rd 10]]) @?= [[KeptRead]]
    , testCase "a pool call reads its context arguments" $
        serialMarks (nativeLetS 10 (IntN fv 0) (ReturnS (poolCall [10] (rd 10))))
          @?= []
    , testCase "a pool call's context argument is a use" $
        usesIndex 10 (RS (poolCall [10] (IntN fv 0))) @?= True
    , testCase "a cache wrap reads its arguments" $
        serialMarks
          ( nativeLetS 10 (IntN fv 0) $
              nativeLetS 11 (tup [rd 10]) $
                ReturnS (CacheBodyS ty (SerialPrim fv PInt) "c" 1 [(Arg 10 (Native ty), SerialPrim fv PInt)] (SerializeS (SerialPrim fv PInt) (rd 11)))
          )
          @?= [11]
    -- a do block a let's value holds through a conditional's arm holds what
    -- it reads
    , testCase "spec-own-3-3" $
        bodyMarks (lets [IntN fv 0, ifN ty (rd 2) (DoBlockN ty (rd 10)) (DoBlockN ty (IntN fv 1)), tup [rd 10, rd 11]])
          @?= [[], [], [11]]
    -- a value a do block bound by a let reads is never moved, before the
    -- block or after it
    , testCase "spec-own-3-2" $
        bodyMarks (lets [IntN fv 0, DoBlockN ty (rd 10), tup [rd 10, rd 11]])
          @?= [[], [], [11]]
    -- and so does a block a let's value may hold through a call it is given
    , testCase "spec-own-3-6" $
        bodyMarks (lets [IntN fv 0, AppExeN ty (LocalCallP 2) [NativeArgExpr (DoBlockN ty (rd 10))], tup [rd 10, rd 11]])
          @?= [[], [], [11]]
    -- a block run on the spot holds nothing once it returns
    , testCase "a block a let runs on the spot is not held" $ do
        bodyMarks (lets [IntN fv 0, IntrinsicN ty IntrTry NoSlot [DoBlockN ty (rd 10)], tup [rd 10, rd 11]])
          @?= [[], [], [10, 11]]
        bodyMarks (lets [IntN fv 0, EvalN ty (DoBlockN ty (rd 10)), tup [rd 10, rd 11]])
          @?= [[], [], [10, 11]]
    -- a let a do block binds is marked within the block; what the block
    -- reads from outside is not, nor a read in a block nested in it, nor
    -- a read in a block a let inside it binds
    , testCase "spec-own-3-5" $ do
        blockMarks (nativeLetN 10 (IntN fv 0) (tup [DoBlockN ty (nativeLetN 20 (rd 10) (tup [rd 20, rd 10]))]))
          @?= [20]
        blockMarks (tup [DoBlockN ty (nativeLetN 20 (IntN fv 0) (tup [DoBlockN ty (rd 20), rd 20]))])
          @?= []
        blockMarks (tup [DoBlockN ty (nativeLetN 20 (IntN fv 0) (nativeLetN 21 (DoBlockN ty (rd 20)) (tup [rd 20, rd 21])))])
          @?= [21]
    -- a guard is never marked
    , testCase "spec-own-4-1" $
        marks (loop [1] (LoopIf (rd 1) (LoopBase (IntN fv 0)) (LoopBase (IntN fv 1))))
          @?= [[], [], []]
    -- a value the loop does not own is never marked
    , testCase "spec-own-2-6" $
        marks (loop [1] (LoopBase (rd 7)))
          @?= [[]]
    -- a marked read is the only read of its step and none follows on any path
    , testProperty "spec-own-1-1" $
        forAll genBody $ \b ->
          let b' = case markLastReads (loop carriedVars b) of
                LoopN _ _ m -> m
                _ -> b
           in checkCoverage $
                cover 30 (any (\(Step _ _ x) -> not (null (marked x))) (concat (paths b'))) "marks a read" $
                  all pathSound (paths b')
    -- the same, where lets refer into the values they are bound to
    , testProperty "spec-own-1-14" $
        forAll ((,) <$> genBody <*> genAliases) $ \(b, aliases) ->
          let b' = case markLastReadsWith aliases Set.empty (loop carriedVars b) of
                LoopN _ _ m -> m
                _ -> b
           in all (pathSoundWith aliases) (paths b')
    -- every mark is a last read by the ownership check's own liveness
    , testProperty "marks agree with the checker's liveness" $
        forAll ((,) <$> genBody <*> genAliases) $ \(b, aliases) ->
          let marked' = markLastReadsWith aliases Set.empty (loop carriedVars b)
           in counterexample (show (checkLastReadsNative (fmap pure aliases) Set.empty marked')) $
                null (checkLastReadsNative (fmap pure aliases) Set.empty marked')
    ]

ty :: TypeF
ty = VarF fv

fv :: FVar
fv = FV (TV "a") (CV "a")

rd :: Int -> NativeExpr
rd i = letVarN ty i KeptRead

tup :: [NativeExpr] -> NativeExpr
tup = TupleN (FV (TV "t") (CV "t"))

loop :: [Int] -> LoopBody NativeExpr SerialExpr NativeExpr -> NativeExpr
loop ids = loopN ty [(i, IntN fv 0) | i <- ids]

-- | The variables each step marks, in the order the steps are written.
marks :: NativeExpr -> [[Int]]
marks = marksWith Map.empty

-- | A serial body of native lets 10, 11, ... bound to the given right-hand
-- sides in turn.
lets :: [NativeExpr] -> SerialExpr
lets = go 10
  where
    go i (x : xs) = nativeLetS i x (go (i + 1) xs)
    go _ [] = ReturnS (LetVarS Nothing 0)

-- | The variables each let of a body marks, in order.
bodyMarks :: SerialExpr -> [[Int]]
bodyMarks = spine . markLastReadsInBody
  where
    spine (NativeLetS _ x b) = marked x : spine b
    spine _ = []

-- | The loop lets in front of a sealed continue, in order, and whether each
-- of its values still binds a let of its own.
sealed :: LoopBody NativeExpr SerialExpr NativeExpr -> ([Int], [Bool])
sealed (LoopNLet i _ k) = let (is, vs) = sealed k in (i : is, vs)
sealed (LoopContinue xs) = ([], [case x of NativeLetBN {} -> True; _ -> False | (_, x) <- xs])
sealed _ = ([], [])

-- | A native manifold built from the context arguments @ctx@, none marked.
built :: [Int] -> NativeManifold
built ctx = NativeManifoldM 30 (makeLang "cpp" "cpp") (Modes FormRef [] ResultOwned [(KeptRead, TUnset) | _ <- ctx]) (ManifoldFull [Arg i (R ty) | i <- ctx]) (IntN fv 0)

-- | The context marks of each native manifold a serial body builds.
buildMarks :: SerialExpr -> [[VarRead]]
buildMarks e = [contextMarks md | RNM (NativeManifoldM _ _ md _ _) <- universe (RS (markLastReadsInBody e))]
  where
    universe n = n : concatMap universe (rnodeChildren n)

-- | The variables the native expressions of a serial body mark.
serialMarks :: SerialExpr -> [Int]
serialMarks = go . markLastReadsInBody
  where
    go (NativeLetS _ x b) = marked x <> go b
    go (ReturnS x) = go x
    go (AppPoolS _ _ args) = concat [go x | SerialArgExpr x <- args]
    go (SerializeS _ x) = marked x
    go (CacheBodyS _ _ _ _ _ x) = go x
    go _ = []

-- | A pool call with the given context arguments and one argument.
poolCall :: [Int] -> NativeExpr -> SerialExpr
poolCall ctx x =
  AppPoolS
    ty
    (PoolCall 1 (Socket (makeLang "py" "py") "pipe-py") ForeignCall [Arg i (Native ty) | i <- ctx])
    [SerialArgExpr (SerializeS (SerialPrim fv PInt) x)]

-- | The variables a native body marks, in the order they are written.
nativeMarks :: NativeExpr -> [Int]
nativeMarks = marked . markLastReadsInNative

-- | The variables the do blocks in a body mark, in the order they are
-- written.
blockMarks :: NativeExpr -> [Int]
blockMarks = marked . markLastReads

-- | 'marks' with locals that refer into other values.
marksWith :: Map.Map Int Int -> NativeExpr -> [[Int]]
marksWith aliases e = case markLastReadsWith aliases Set.empty e of
  LoopN _ _ b -> steps b
  _ -> []
  where
    steps (LoopIf g t f) = marked g : steps t <> steps f
    steps (LoopNLet _ x b) = marked x : steps b
    steps (LoopSLet _ _ b) = steps b
    steps (LoopBase x) = [marked x]
    steps (LoopContinue xs) = [concatMap (marked . snd) xs]

marked :: NativeExpr -> [Int]
marked (LetVarN _ i LastRead) = [i]
marked (TupleN _ xs) = concatMap marked xs
marked (DoBlockN _ x) = marked x
marked (IfN _ c a b) = marked c <> marked a <> marked b
marked (NativeLetN _ x b) = marked x <> marked b
marked _ = []

carriedVars :: [Int]
carriedVars = [1, 2, 3]

-- | A step of one path through an iteration: whether it is a guard, the
-- variable it binds, and its expression.
data Step = Step Bool (Maybe Int) NativeExpr

paths :: LoopBody NativeExpr SerialExpr NativeExpr -> [[Step]]
paths (LoopIf g t f) = map (Step True Nothing g :) (paths t <> paths f)
paths (LoopNLet i x b) = [p <> q | p <- spinePaths i x, q <- paths b]
paths (LoopSLet _ _ b) = paths b
paths (LoopBase x) = [[Step False Nothing x]]
paths (LoopContinue xs) = [[Step False Nothing (tup (map snd xs))]]

-- | The paths through a right-hand side bound to @i@: a conditional's test is
-- a step and each arm a path, a let's right-hand side a body of its own, and
-- the value the body ends in a step that binds @i@.
spinePaths :: Int -> NativeExpr -> [[Step]]
spinePaths i (IfN _ c a b) = map (Step False Nothing c :) (spinePaths i a <> spinePaths i b)
spinePaths i (NativeLetN j x b) = [p <> q | p <- spinePaths j x, q <- spinePaths i b]
spinePaths i x = [[Step False (Just i) x]]

-- | Reads of each variable, a read inside a closure counting twice.
reads' :: NativeExpr -> Map.Map Int Int
reads' (LetVarN _ i _) = Map.singleton i 1
reads' (ExeN _ (LocalCallP i)) = Map.singleton i 1
reads' (TupleN _ xs) = Map.unionsWith (+) (map reads' xs)
reads' (DoBlockN _ x) = Map.map (* 2) (reads' x)
reads' _ = Map.empty

closureMarks :: NativeExpr -> [Int]
closureMarks (TupleN _ xs) = concatMap closureMarks xs
closureMarks (DoBlockN _ x) = marked x
closureMarks _ = []

-- | Run one path, moving each variable at its marked read: no step may read
-- a moved variable, and a step that moves one reads it nowhere else. A let
-- binds its variable afresh. The continue reassigns every carried variable
-- and a base leaf ends the loop, so one path is one whole iteration.
pathSound :: [Step] -> Bool
pathSound = pathSoundWith Map.empty

-- | 'pathSound' where a read of a local is also a read of every value its
-- chain of aliases passes through.
pathSoundWith :: Map.Map Int Int -> [Step] -> Bool
pathSoundWith aliases = go []
  where
    -- genAliases only refers to lower indices, so a chain ends.
    through j = j : maybe [] through (Map.lookup j aliases)
    go _ [] = True
    go moved (Step guarded binds x : rest) =
      let r = Map.fromListWith (+) [(v, k) | (j, k) <- Map.toList (reads' x), v <- through j]
          ms = marked x
       in null (closureMarks x)
            && all (`Map.notMember` r) moved
            && (null ms || not guarded)
            && all (\v -> Map.lookup v r == Just 1) ms
            && go (filter (\v -> Just v /= binds) (moved <> ms)) rest

-- | Lets 10 and up referring into a carried value or an earlier let.
genAliases :: Gen (Map.Map Int Int)
genAliases = Map.fromList . concat <$> mapM pick [10 .. 14]
  where
    pick i = frequency [(1, pure []), (1, (\t -> [(i, t)]) <$> elements (carriedVars <> [10 .. i - 1]))]

genBody :: Gen (LoopBody NativeExpr SerialExpr NativeExpr)
genBody = sized (go (10 :: Int))
  where
    go next n
      | n <= 0 = leaf
      | otherwise =
          frequency
            [ (2, leaf)
            , (2, LoopIf <$> genExpr <*> go next (n `div` 2) <*> go next (n `div` 2))
            , (3, loopNLet next <$> genExpr <*> go (next + 1) (n - 1))
            , (2, loopNLet next <$> genSpine (100 * next) 2 <*> go (next + 1) (n - 1))
            ]
    leaf = oneof [LoopBase <$> genExpr, LoopContinue . zipSame carriedVars <$> vectorOf (length carriedVars) genExpr]

-- | A right-hand side that is a conditional or a let, its lets numbered from
-- @base@ and read by what follows them.
genSpine :: Int -> Int -> Gen NativeExpr
genSpine base depth
  | depth <= 0 = genExprWith (inner base)
  | otherwise =
      frequency
        [ (1, genExprWith (inner base))
        , (2, ifN ty <$> genExprWith (inner base) <*> genSpine (base + 10) (depth - 1) <*> genSpine (base + 20) (depth - 1))
        , (2, nativeLetN base <$> genExprWith (inner base) <*> genSpine (base + 1) (depth - 1))
        ]
  where
    inner b = [b - k | k <- [1 .. 3], b - k > 100 * (b `div` 100)]

genExpr :: Gen NativeExpr
genExpr = genExprWith []

-- | 'genExpr', also reading the given locals.
genExprWith :: [Int] -> Gen NativeExpr
genExprWith extra = sized (\n -> go (min n 4))
  where
    go :: Int -> Gen NativeExpr
    go 0 =
      frequency
        [ (4, rd <$> elements locals)
        , (1, (\i -> ExeN ty (LocalCallP i)) <$> elements locals)
        , (2, pure (IntN fv 0))
        ]
    go n =
      frequency
        [ (3, go 0)
        , (2, tup <$> (choose (0, 3) >>= \k -> vectorOf k (go (n - 1))))
        , (1, DoBlockN ty <$> go (n - 1))
        ]
    locals = carriedVars <> [10, 11, 12, 7] <> extra
