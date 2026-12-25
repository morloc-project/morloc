{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Composition
  ( compTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

compTests :: TestTree
compTests =
  testGroup
    "COMP"
    [ accept
        "spec-comp-1-1"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data DNAX = ..DNA | N 'N'
        f :: DNAX
        f = N
        g :: DNAX
        g = A
        |]
    , accept
        "spec-comp-1-2"
        [r|
        data Level = Low | Mid | High
        data LevelX = ..Level | Extreme
        f :: LevelX -> Int
        f | Low = 0
          | Mid = 1
          | High = 2
          | Extreme = 3
        |]
    , rejectNaming
        "spec-comp-1-3"
        ["P"]
        []
        [r|
        record P where
          x :: Int
        data D = ..P | Q
        f :: D
        f = Q
        |]
    , accept
        "spec-comp-1-4"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data RNA = A 'A' | C 'C' | G 'G' | U 'U'
        data NucAny = ..DNA | ..RNA hiding (A, C, G)
        f :: NucAny -> Int
        f | U = 1
          | _ = 0
        |]
    , accept
        "spec-comp-1-5"
        [r|
        module a (DNA)
          data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        module main (f)
          import .a (DNA)
          data DNAX = ..DNA | N 'N'
          f :: DNAX -> Int
          f | N = 1
            | A = 0
            | C = 0
            | G = 0
            | T = 0
        |]
    , accept
        "spec-comp-1-6"
        [r|
        module a (DNA)
          data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        module main (f, g)
          import .a as M
          data DNAX = ..M.DNA | N 'N'
          f :: DNAX
          f = A
          g :: M.DNA
          g = M.A
        |]
    , accept
        "spec-comp-1-7"
        [r|
        module a (DNA)
          data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        module b (DNAX)
          import .a (DNA)
          data DNAX = ..DNA | N 'N'
        module main (f)
          import .b (DNAX)
          data Iupac = ..DNAX | R 'R' | Y 'Y'
          f :: Iupac
          f = A
        |]
    , rejectNaming
        "spec-comp-1-8"
        ["Ping", "Pong"]
        []
        [r|
        data Ping = ..Pong | P1
        data Pong = ..Ping | P2
        f :: Ping
        f = P1
        |]
    , rejectNaming
        "spec-comp-7-4"
        ["Result"]
        []
        [r|
        data Result e a = Ok a | Err e
        data R1 a = ..Result a | Pending
        f :: R1 Int
        f = Pending
        |]
    , accept
        "spec-comp-3-3"
        [r|
        class TotalInto a b where
          into :: a -> b
        data Level = Low | Mid | High
        data LevelX = ..Level | Extreme
          deriving (TotalInto U8)
        f :: LevelX -> U8
        f x = into x
        |]
    , rejectNaming
        "spec-comp-3-4"
        ["TotalInto"]
        []
        [r|
        class TotalInto a b where
          into :: a -> b
        data Shape = Dot | Circle Real
        data ShapeX = ..Shape | Square
          deriving (TotalInto U8)
        f :: ShapeX
        f = Dot
        |]
    , accept
        "spec-comp-1-10"
        [r|
        record Point where
          x :: Real
          y :: Real
        record Point3 where
          ..Point
          z :: Real
        f :: Point3
        f = {x = 1.0, y = 2.0, z = 3.0}
        g :: Point3 -> Real
        g p = .x p
        |]
    , rejectNaming
        "spec-comp-1-11"
        ["Level"]
        []
        [r|
        data Level = Low | High
        record R where
          ..Level
          y :: Int
        f :: R
        f = {y = 1}
        |]
    , accept
        "spec-comp-1-12"
        [r|
        record P = P {x :: Int}
        record Q = Q {..P, y :: Int}
        f :: Q
        f = {x = 1, y = 2}
        |]
    , accept
        "spec-comp-2-6"
        [r|
        record Point3 where
          x :: Real
          y :: Real
          z :: Real
        record Point2 where
          ..Point3 hiding (z)
        f :: Point2
        f = {x = 1.0, y = 2.0}
        |]
    , rejectNaming
        "spec-comp-2-7"
        ["w", "Point3"]
        []
        [r|
        record Point3 where
          x :: Real
          y :: Real
          z :: Real
        record Point2 where
          ..Point3 hiding (w)
        f :: Point2
        f = {x = 1.0, y = 2.0, z = 1.0}
        |]
    , reject
        "spec-comp-2-8"
        [r|
        record P where
          x :: Int
        record Q where
          ..P hiding (x)
        f :: Int
        f = 1
        |]
    , reject
        "spec-comp-3-6"
        [r|
        record Point where
          x :: Real
          y :: Real
        record Point3 where
          ..Point
          z :: Real
        f :: Point3 -> Point
        f p = p
        |]
    , accept
        "spec-comp-5-5"
        [r|
        record Point where
          x :: Real
          y :: Real
        record Pixel where
          x :: Int
          w :: Int
        record Clash where
          ..Point
          ..Pixel
        f :: Clash -> Int
        f c = .x c
        g :: Clash -> Real
        g c = .y c
        |]
    , reject
        "spec-comp-5-9"
        [r|
        record Point where
          x :: Real
          y :: Real
        record Pixel where
          x :: Int
          w :: Int
        record Clash where
          ..Point
          ..Pixel
        f :: Clash -> Real
        f c = .x c
        |]
    , rejectNaming
        "spec-comp-5-6"
        ["workers", "threads"]
        []
        [r|
        record AlignOpts where
          --' Worker threads
          --' @arg --threads
          --' @default 4
          threads :: Int
        record FlagClash where
          ..AlignOpts
          --' Workers
          --' @arg --threads
          --' @default 2
          workers :: Int
        f :: Int
        f = 1
        |]
    , accept
        "spec-comp-7-5"
        [r|
        record Pair a b where
          one :: a
          two :: b
        record Triple a b c where
          ..Pair a b
          three :: c
        f :: Triple Int Str Bool
        f = {one = 1, two = "a", three = True}
        |]
    , accept
        "spec-comp-8-7"
        [r|
        record Tree where
          label :: Str
          children :: [Tree]
        record WTree where
          ..Tree
          weight :: Real
        f :: WTree
        f = {label = "a", children = [{label = "b", children = [], weight = 1.0}], weight = 2.0}
        |]
    , accept
        "spec-comp-2-1"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Purine = ..DNA hiding (C, T)
        f :: Purine -> Int
        f | A = 0
          | G = 1
        |]
    , rejectNaming
        "spec-comp-2-2"
        ["Z", "DNA"]
        []
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Purine = ..DNA hiding (C, Z)
        f :: Purine -> Int
        f | A = 0
          | G = 1
        |]
    , reject
        "spec-comp-2-3"
        [r|
        data Level = Low | Mid | High
        data None = ..Level hiding (Low, Mid, High)
        f :: Level
        f = Low
        |]
    , rejectNaming
        "spec-comp-2-4"
        ["C", "Purine"]
        []
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Purine = ..DNA hiding (C, T)
        f :: Purine -> Int
        f | A = 0
          | C = 1
          | _ = 2
        |]
    , reject
        "spec-comp-3-1"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data DNAX = ..DNA | N 'N'
        f :: DNA -> DNAX
        f x = x
        |]
    , accept
        "spec-comp-3-2"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data DNAX = ..DNA | N 'N'
        f :: DNAX -> DNAX
        f x = x
        |]
    , accept
        "spec-comp-5-1"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data RNA = A 'A' | C 'C' | G 'G' | U 'U'
        data Both = ..DNA | ..RNA
        f :: [Both]
        f = [A, T, U]
        |]
    , accept
        "spec-comp-5-2"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Moved = ..DNA | A 'Z'
        f :: Moved
        f = A
        |]
    , accept
        "spec-comp-5-7"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Own = A 'Z' | ..DNA
        f :: Own
        f = A
        |]
    , rejectNaming
        "spec-comp-5-8"
        ["A"]
        []
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Bad = ..DNA | A 'Y' | A 'Z'
        f :: Bad
        f = T
        |]
    , rejectNaming
        "spec-comp-5-3"
        ["Ad", "A"]
        []
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Bad = ..DNA | Ad 'A'
        f :: Bad
        f = T
        |]
    , reject
        "spec-comp-5-4"
        [r|
        data DNA = A 'A' | C 'C' | G 'G' | T 'T'
        data Bad = ..DNA | Foo
        f :: Bad
        f = T
        |]
    , accept
        "spec-comp-7-1"
        [r|
        data Result e a = Ok a | Err e
        data Result3 e a = ..Result e a | Pending
        f :: Result3 Str Int
        f = Ok 1
        g :: Result3 Str Int -> Int
        g | (Ok x) = x
          | (Err _) = 0
          | Pending = 1
        |]
    , rejectNaming
        "spec-comp-7-2"
        ["a"]
        []
        [r|
        data Result e a = Ok a | Err e
        data Result3 e = ..Result e a | Pending
        f :: Result3 Str
        f = Pending
        |]
    , accept
        "spec-comp-7-3"
        [r|
        data Result e a = Ok a | Err e
        data ResultI e = ..Result e Int | Pending
        f :: ResultI Str
        f = Ok 3
        |]
    , accept
        "spec-comp-8-1"
        [r|
        data Expr = Lit Int | Add Expr Expr
        data ExprX = ..Expr | Mul ExprX ExprX
        f :: ExprX
        f = Add (Mul (Lit 1) (Lit 2)) (Lit 3)
        |]
    , rejectNaming
        "spec-comp-8-2"
        ["L"]
        []
        [r|
        data L a = E | Cons a (L a)
        data LI = ..L Int | X
        f :: LI
        f = X
        |]
    , rejectNaming
        "spec-comp-8-3"
        ["Expr2", "Bind"]
        []
        [r|
        data Expr2 = Lit2 Int | Let2 Bind
        record Bind where
          val :: Expr2
        data E3 = ..Expr2 | Z
        f :: E3
        f = Z
        |]
    , accept
        "spec-comp-8-4"
        [r|
        data L a = E | Cons a (L a)
        data L2 a = ..L a | Snoc (L2 a) a
        f :: L2 Int
        f = Cons 1 (Snoc E 2)
        |]
    , accept
        "spec-comp-8-5"
        [r|
        type Exprs = [Expr]
        data Expr = Lit Int | Block Exprs
        data ExprX = ..Expr | Neg ExprX
        f :: ExprX
        f = Block [Neg (Lit 1)]
        |]
    , rejectNaming
        "spec-comp-8-6"
        ["A"]
        []
        [r|
        type A = (H, A)
        data H = C A | D
        data X = ..H | Z
        f :: X
        f = Z
        |]
    , rejectSaying
        "spec-comp-1-9"
        "takes no type parameters"
        [r|
        data DNA = A 'A' | C 'C'
        data X a = ..DNA | N 'N'
        f :: X Int
        f = N
        |]
    , rejectNaming
        "spec-comp-3-5"
        ["TotalInto"]
        []
        [r|
        class TotalInto a b where
          into :: a -> b
        data Shape a = Dot | Circle a
        data ShapeX a = ..Shape a | Square
          deriving (TotalInto U8)
        f :: ShapeX Int -> U8
        f x = into x
        |]
    , reject
        "spec-comp-2-5"
        [r|
        data Level = Low | Mid | High
        data L2 = ..Level hiding ()
        f :: L2
        f = Low
        |]
    ]
