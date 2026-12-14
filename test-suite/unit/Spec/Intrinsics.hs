{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Intrinsics
  ( intrTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

intrTests :: TestTree
intrTests =
  testGroup
    "INTR"
    [ typecheckGivesString
        "spec-intr-4-4"
        "[a]"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @typeof []
        |]
    , typecheckGivesString
        "spec-intr-4-5"
        "?a"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @typeof Null
        |]
    , typecheckGivesString
        "spec-intr-4-10"
        "({v :: [a], w :: Int}, [b])"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @typeof ({v = [], w = 1}, [])
        |]
    , typecheckGivesString
        "spec-intr-4-11"
        "{v :: Int}"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @typeof {v = x}
        |]
    , typecheckGivesString
        "spec-intr-4-12"
        "T:35chroms3posj4qualf8"
        [r|
        module main (f)
        type Schema = {chrom = Str, pos = Int, qual = Real}
        f :: Table 3 Schema -> Str
        f x = @schema x
        |]
    , typecheckGivesString
        "spec-intr-4-13"
        "&11m23valj3sub?^11"
        [r|
        module main (f)
        type Id a = a
        record P a = P { val :: a, sub :: ?(P (Id a)) }
        f :: P Int -> Str
        f x = @schema x
        |]
    , typecheckGivesString
        "spec-intr-4-15"
        "m11am11bj"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @schema {a = {b = x}}
        |]
    , typecheckGivesString
        "spec-intr-4-16"
        "j"
        [r|
        module main (f)
        type Id a = a
        f :: Id (Id Int) -> Str
        f x = @schema x
        |]
    , typecheckGivesString
        "spec-intr-4-17"
        "&11t2ja^11"
        [r|
        module main (f)
        type Id a = a
        type R2 a = (a, [R2 (Id a)])
        f :: R2 Int -> Str
        f x = @schema x
        |]
    , typecheckGivesString
        "spec-intr-4-18"
        "&11v21L1j1N1^11"
        [r|
        module main (f)
        type Id a = a
        data T a = L a | N (T (Id a))
        f :: T Int -> Str
        f x = @schema x
        |]
    , rejectTypecheckSaying
        "spec-intr-4-14"
        "Tables nested"
        [r|
        module main (f)
        f :: [Table 3 {x = Int}] -> Str
        f x = @schema x
        |]
    , rejectTypecheckSaying
        "spec-intr-4-6"
        "not determined"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @schema (\y -> y)
        |]
    , rejectTypecheckSaying
        "spec-intr-4-7"
        "not determined"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @schema []
        |]
    , rejectTypecheckSaying
        "spec-intr-4-8"
        "no language-independent wire form"
        [r|
        module main (f)
        type Handle
        type Py => Handle = "object"
        f :: Handle -> Str
        f h = @schema h
        |]
    , rejectSaying
        "spec-intr-9-1"
        "non-functional"
        [r|
        module main (f)
        f :: Int -> Try Str Int
        f x = @try x 1
        |]
    , accept
        "spec-intr-9-5"
        [r|
        module main (f)
        f :: Int -> Try Str Int
        f x = @try x
        |]
    , rejectSaying
        "spec-intr-9-2"
        "non-functional"
        [r|
        module main (f)
        effect IO
        f :: OStream Int -> [Int] -> <IO> (Try Str ())
        f o xs = @write 3 o xs 7
        |]
    , accept
        "spec-intr-9-6"
        [r|
        module main (f)
        effect IO
        f :: OStream Int -> [Int] -> <IO> (Try Str ())
        f o xs = @write 3 o xs
        |]
    , acceptTypecheck
        "spec-intr-9-3"
        [r|
        module main (f)
        f :: Int -> Int
        f x = @throw "boom" x
        |]
    , rejectSaying
        "spec-intr-9-4"
        "non-functional"
        [r|
        module main (f)
        f :: Int -> Str
        f x = @version x
        |]
    ]
