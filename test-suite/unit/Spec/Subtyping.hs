{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Subtyping
  ( subTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

subTests :: TestTree
subTests =
  testGroup
    "SUB"
    [ accept
        "spec-sub-4-1"
        [r|
        module main (g)
        g :: Int -> ?Int
        g x = (x :: Int)
        |]
    , accept
        "spec-sub-4-2"
        [r|
        module main (g)
        data Lone = P | Q
        g :: Lone -> ?Lone
        g x = match x | P = (P :: Lone) | Q = Null
        |]
    , reject
        "spec-sub-4-3"
        [r|
        module main (g)
        g :: Int -> Real
        g x = (x :: Int)
        |]
    ]
