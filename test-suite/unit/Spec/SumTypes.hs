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
    [ accept
        "spec-sum-2-1"
        [r|
        data A = X | Z
        data B = X | Y
        f :: B
        f = X
        g :: A
        g = X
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
        "spec-sum-2-3"
        ["X", "A", "B"]
        []
        [r|
        data A = X
        data B = X | Y
        konst :: a -> b -> a
        konst x y = x
        h :: Int
        h = konst 1 X
        |]
    , accept
        "spec-sum-2-4"
        [r|
        data A = X
        data B = X | Y
        konst :: a -> b -> a
        konst x y = x
        h :: Int
        h = konst 1 (X :: B)
        |]
    , accept
        "spec-sum-2-5"
        [r|
        data A = X
        data B = X | Y
        same :: a -> a -> a
        same x y = x
        h :: B -> B
        h y = same X y
        |]
    , accept
        "spec-sum-2-6"
        [r|
        data A = X | Z
        data B = X | Y
        isX :: B -> Int
        isX | X = 1
            | Y = 0
        isZ :: A -> Int
        isZ | X = 0
            | Z = 1
        |]
    , accept
        "spec-sum-2-7"
        [r|
        data Boolean = T | F
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        comp :: DNA -> DNA
        comp | A = T
             | T = A
             | C = G
             | G = C
        flip :: Boolean -> Boolean
        flip | T = F
             | F = T
        |]
    , rejectNaming
        "spec-sum-2-8"
        ["X", "A", "B"]
        []
        [r|
        data A = X
        data B = X | Y
        h = X
        |]
    , rejectNaming
        "spec-sum-2-9"
        ["X", "B"]
        []
        [r|
        data B = X | Y | X
        f :: B
        f = Y
        |]
    , accept
        "spec-sum-2-11"
        [r|
        class Sh a where
          sh :: a -> Str
        instance Sh Int where
          sh x = "i"
        data A = X
        data B = X | Y
        f :: (B, Str)
        f = ((X :: B), sh 1)
        |]
    , accept
        "spec-sum-2-13"
        [r|
        data DNA = A 'A' | C 'C'
        data RNA = A 'A' | U 'U'
        h :: ?DNA
        h = A
        k :: [?RNA]
        k = [A, Null, U]
        |]
    , rejectNaming
        "spec-sum-2-14"
        ["Red", "Color", "Hue"]
        []
        [r|
        module main (Red)
        data Color = Red | Blue
        data Hue = Red | Green
        |]
    , accept
        "spec-sum-2-15"
        [r|
        data Box = B Int
        data Box2 = B Int | E
        h :: ?Box
        h = B 1
        |]
    , accept
        "spec-sum-2-17"
        [r|
        data Color = Red | Blue
        data Hue = Red | Green
        type Box (r :: Rec)
        eq :: a -> a -> Bool
        sel :: Box (r + s + {c = a}) -> Box r -> Box s -> a
        h :: Box ({n = Int} + {m = Int} + {c = Color}) -> Box {n = Int} -> Box {m = Int} -> Bool
        h p q w = eq (sel p q w) Red
        |]
    , accept
        "spec-sum-6-1"
        [r|
        data B = X | Y
        isY | Y = 1
            | _ = 0
        h :: Int
        h = isY X
        |]
    , accept
        "spec-sum-6-2"
        [r|
        data A = X | Z
        data B = X | Y
        apply1 :: (a -> Int) -> a -> Int
        apply1 f x = f x
        g :: B -> Int
        g b = apply1 (\v -> match v | X = 1 | _ = 0) b
        |]
    , rejectNaming
        "spec-sum-6-3"
        ["Flag", "Local"]
        []
        [r|
        module fl (Flag, Boolean)
          data Flag = T | Off
          data Boolean = T | F
        module main (f)
          import .fl as Fl
          data Local = T | U
          f :: Local -> Int
          f | Fl.T = 1
            | _ = 0
        |]
    , accept
        "spec-sum-6-4"
        [r|
        module fl (Flag, Boolean)
          data Flag = T | Off
          data Boolean = T | F
        module main (f)
          import .fl as Fl
          data Local = T | U
          f :: Fl.Flag -> Int
          f | Fl.T = 1
            | _ = 0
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
    , accept
        "spec-sum-8-10"
        [r|
        data DNA = A 'A' | C 'C'
        data RNA = A 'A' | U 'U'
        f :: DNA -> DNA
        f x = A
        g :: RNA
        g = A
        |]
    ]
