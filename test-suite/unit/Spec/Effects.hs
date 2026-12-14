{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Effects
  ( effTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

effTests :: TestTree
effTests =
  testGroup
    "EFF"
    [ rejectSaying
        "spec-eff-13-1"
        "Inescapable effect"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick")
        tick :: Int -> <IO> Int
        class Run a where
          run :: a -> Int
        instance Run (Int -> <IO> Int) where
          run g = 1
        f :: Int -> Int
        f x = run tick
        |]
    , accept
        "spec-eff-13-2"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick")
        tick :: Int -> <IO> Int
        class Run a where
          run :: a -> <IO> Int
        instance Run (Int -> <IO> Int) where
          run g = g 1
        f :: Int -> <IO> Int
        f x = run tick
        |]
    , rejectSaying
        "spec-eff-13-3"
        "Inescapable effect"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick", "run_cb" as runCb)
        tick :: Int -> <IO> Int
        runCb :: (Int -> <IO> Int) -> Int
        f :: Int -> Int
        f x = runCb tick
        |]
    , rejectSaying
        "spec-eff-13-4"
        "Inescapable effect"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick")
        tick :: Int -> <IO> Int
        class Run a where
          run :: a -> Int
        instance Run (<IO> Int) where
          run g = 1
        f :: Int -> Int
        f x = run (tick x)
        |]
    , accept
        "spec-eff-13-5"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick")
        tick :: Int -> <IO> Int
        class Run a where
          run :: a -> <IO> Int
        instance Run (<IO> Int) where
          run g = g
        f :: Int -> <IO> Int
        f x = run (tick x)
        |]
    , rejectSaying
        "spec-eff-13-6"
        "Inescapable effect"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("tick")
        tick :: Int -> <IO> Int
        class Run a where
          run :: a -> Int
        instance Run (Int -> <IO> Int)
        f :: Int -> Int
        f x = run tick
        |]
    , rejectSaying
        "spec-eff-13-7"
        "Effect variable"
        [r|
        module main (leak)
        effect IO
        source Py from "lib.py" ("run_pure" as runPure, "load")
        runPure :: (Int -> <e> Int) -> Int
        load :: Int -> <IO> Int
        leak :: Int -> Int
        leak x = runPure load
        |]
    , accept
        "spec-eff-13-8"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("run_eff" as runEff, "load")
        runEff :: (Int -> <e> Int) -> <e> Int
        load :: Int -> <IO> Int
        f :: Int -> <IO> Int
        f x = runEff load
        |]
    , rejectSaying
        "an undeclared effect in an expression annotation is rejected"
        "Undeclared effect 'Bogus'"
        [r|
        module main (h)
        effect IO
        source Py from "lib.py" ("load")
        load :: Int -> <IO> Int
        h :: Int -> Int
        h x = let s = (load x :: <IO, Bogus> Int) in x
        |]
    , rejectSaying
        "a bang in the first guard condition of a let is rejected"
        "'!' at the RHS of a let"
        [r|
        module main (g)
        effect IO
        source Py from "lib.py" ("is_big" as isBig)
        isBig :: Int -> <IO> Bool
        g :: Int -> <IO> Int
        g p = let x = (? !(isBig p) = 1 : 2) in x
        |]
    , rejectSaying
        "a bang in a match scrutinee of a let is rejected"
        "'!' at the RHS of a let"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("read_it" as readIt)
        readIt :: Int -> <IO> (Int, Int)
        f :: Int -> <IO> Int
        f p =
          let a = 1
              b = match !(readIt p) | (x, _) = x
          in b
        |]
    , accept
        "a bang in the first guard condition of a do-block let is hoisted"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("is_big" as isBig)
        isBig :: Int -> <IO> Bool
        f :: Int -> <IO> Int
        f p = do
          let x = (? !(isBig p) = 1 : 2)
          do x
        |]
    , accept
        "a bang in a match scrutinee is hoisted"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("read_it" as readIt)
        readIt :: Int -> <IO> (Int, Int)
        f :: Int -> <IO> Int
        f p = match !(readIt p)
          | (a, _) = a
        |]
    , accept
        "a bang in a match scrutinee inside a do-block let binds at the statement"
        [r|
        module main (f)
        effect IO
        source Py from "lib.py" ("read_it" as readIt, "add")
        readIt :: Int -> <IO> (Int, Int)
        add :: Int -> Int -> Int
        f :: Int -> <IO> Int
        f p = do
          let n = add 1 (match !(readIt p) | (a, _) = a)
          n
        |]
    , rejectSaying
        "an undeclared effect in an instance head is rejected"
        "Undeclared effect"
        [r|
        module main (f)
        class Run a where
          run :: a -> Int
        instance Run (Int -> <Bogus> Int) where
          run g = 1
        f :: Int -> Int
        f x = 1
        |]
    ]
