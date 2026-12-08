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
    , accept
        "spec-sum-8-1"
        [r|
        data DNA = T 'T' | A 'A' | G 'G' | C 'C'
        comp :: DNA -> DNA
        comp | A = T
             | T = A
             | C = G
             | G = C
        |]
    , accept
        "spec-sum-8-2"
        [r|
        data Odd = Nul '\0' | Quote '"' | Slash '\\' | Tick '\'' | Top '\xff' | E '\xe9'
        f :: Odd -> Odd
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-3"
        "a name and a character literal"
        [r|
        data DNA = A 'A' | C | G 'G'
        f :: DNA -> DNA
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-4"
        "Symbol 'A' is declared twice in alphabet 'DNA'"
        [r|
        data DNA = A 'A' | C 'C' | Other 'A'
        f :: DNA -> DNA
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-5"
        "takes no type parameters"
        [r|
        data DNA a = A 'A' | C 'C'
        f :: DNA Int -> DNA Int
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-6"
        "only a newtype may derive Packable"
        [r|
        data DNA = A 'A' | C 'C' deriving (Packable)
        f :: DNA -> DNA
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-7"
        "a name and a character literal"
        [r|
        data DNA = A 'A' | C Int
        f :: DNA -> DNA
        f x = x
        |]
    , rejectSaying
        "spec-sum-8-10"
        "already declared by another"
        [r|
        data DNA = A 'A' | C 'C'
        data RNA = A 'A' | U 'U'
        f :: DNA -> DNA
        f x = x
        |]
    ]
