{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.SumTypes
  ( sumTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

sumTests :: TestTree
sumTests =
  testGroup
    "SUM"
    [ rejectNaming
        "spec-sum-2-1"
        ["Constructor", "X", "unique"]
        []
        [r|
        data A = X
        data B = X | Y
        f :: B -> Int
        f b = 1
        |]
    , accept
        "spec-sum-2-2"
        [r|
        data A = X
        data B = Z | Y
        f :: B -> Int
        f b = 1
        |]
    , rejectNaming
        "spec-sum-7-2"
        ["T", "refers", "itself", "parameters"]
        []
        [r|
        data T a = L a | N (T [a])
        f :: T Int -> Int
        f x = 1
        |]
    , rejectShowing
        "spec-sum-7-3"
        ["'T [a] b'"]
        ["'T b a'"]
        [r|
        data T a b = L a | N (T b a) | M (T [a] b)
        f :: T Int Str -> Int
        f x = 1
        |]
    , rejectShowing
        "spec-sum-7-4"
        ["'T (a, b) b'"]
        []
        [r|
        data T a b = L a | N (T (a, b) b)
        f :: T Int Str -> Int
        f x = 1
        |]
    , accept
        "spec-sum-7-5"
        [r|
        data T a b = L a b | N (T b a) | M (T a a)
        record R a b = R { x :: a, y :: ?(R b a), z :: ?(R a a) }
        f :: T Int Str -> R Int Str -> Int
        f x y = 1
        |]
    ]
