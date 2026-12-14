{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : ListSolverTests
Description : Unit tests for the ordered list solver
-}
module ListSolverTests (listSolverTests) where

import qualified Data.Map.Strict as Map
import Morloc.Namespace.Prim (TVar (..))
import Morloc.Namespace.Type (TypeU (..))
import Morloc.Typecheck.ListSolver
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

var :: ListExpr
var = ListVar (TV "l")

lit :: ListExpr
lit = ListLit [StrLitU "x"]

listSolverTests :: TestTree
listSolverTests =
  testGroup
    "ListSolver"
    [ testCase "a variable equal to itself and more is a contradiction" $
        case solveList var (ListApp var lit) of
          Left (ListContradiction _) -> return ()
          r -> assertFailure ("expected a contradiction, got " <> show r)
    , testCase "and the other way round" $
        case solveList (ListApp lit var) var of
          Left (ListContradiction _) -> return ()
          r -> assertFailure ("expected a contradiction, got " <> show r)
    , testCase "a variable equal to itself and another variable defers" $
        solveList var (ListApp var (ListVar (TV "m"))) @?= Left ListDeferred
    , testCase "a variable equal to a ground list is solved" $
        solveList var lit @?= Right (Map.singleton (TV "l") lit)
    ]
