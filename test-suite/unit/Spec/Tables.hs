{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Tables
  ( tableTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Text.RawString.QQ
import Spec.Common

tableTests :: TestTree
tableTests =
  testGroup
    "TAB"
    [ rejectShowing
        "spec-tab-2-1"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (bind xy xy)
        |]
    , accept
        "spec-tab-2-2"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        z1 :: Tbl {z=Int}
        h :: Int
        h = ncols (bind xy z1)
        |]
    , rejectShowing
        "spec-tab-2-3"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        h :: Int -> Tbl ({x = Int} + {x = Str})
        |]
    , rejectShowing
        "spec-tab-3-3"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        sel :: l@[Str] -> Tbl r -> Tbl (Restrict r l)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (sel ["q"] xy)
        |]
    , accept
        "spec-tab-3-4"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        sel :: l@[Str] -> Tbl r -> Tbl (Restrict r l)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (sel ["y"] xy)
        |]
    , rejectShowing
        "spec-tab-7-2"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = ncols (add s 1 xy)
        |]
    , rejectShowing
        "spec-tab-7-3"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (add "x" 1 xy)
        |]
    , accept
        "spec-tab-7-4"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (add "z" 1 xy)
        |]
    , accept
        "spec-tab-7-5"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = let n = "z" in ncols (add n 1 xy)
        |]
    , rejectShowing
        "spec-tab-7-6"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: f@Str -> Int
        h f = ncols (add f 1 xy)
        |]
    , accept
        "spec-tab-7-7"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        h :: f@Str -> Tbl r -> Tbl (r + Singleton f Int)
        h f t = add f 1 t
        |]
    , rejectShowing
        "spec-tab-7-8"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        k :: Int
        k = 1
        w :: f@Str -> Tbl r -> Tbl (r + Singleton f Int)
        w f t = add f 1 t
        h :: Int
        h = ncols (w "x" xy)
        |]
    , rejectShowing
        "spec-tab-7-9"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        w :: f@Str -> Tbl r -> Tbl (r + Singleton f Int)
        w f t = add f 1 t
        h :: Str -> Int
        h s = ncols (w s xy)
        |]
    , accept
        "spec-tab-7-10"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        put :: f@Str -> Int -> Tbl r -> Tbl ((r - f) + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = ncols (put s 1 xy)
        |]
    , accept
        "spec-tab-7-11"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        put :: f@Str -> Int -> Tbl r -> Tbl ((r - f) + Singleton f Int)
        h :: f@Str -> Tbl r -> Tbl ((r - f) + Singleton f Int)
        h f t = put f 1 t
        |]
    , rejectShowing
        "spec-tab-7-12"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        xy :: Tbl {x=Int, y=Str}
        show :: a -> Int
        h :: Str -> Int
        h s = show (get s xy)
        |]
    , accept
        "spec-tab-7-13"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = get "x" xy
        |]
    , rejectShowing
        "spec-tab-7-14"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        xy :: Tbl {x=Int, y=Str}
        show :: a -> Int
        h :: Int
        h = show (get "q" xy)
        |]
    , accept
        "spec-tab-7-15"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> Tbl r -> ProjectField r f
        h f t = get f t
        |]
    , rejectShowing
        "spec-tab-7-16"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        show :: a -> Int
        h :: f@Str -> Tbl r -> Int
        h f t = show (get f t)
        |]
    , accept
        "spec-tab-7-17"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        show :: a -> Int
        h :: Member f (Keys r) => f@Str -> Tbl r -> Int
        h f t = show (get f t)
        |]
    , rejectShowing
        "spec-tab-7-18"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        sel :: l@[Str] -> Tbl r -> Tbl (Restrict r l)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: [Str] -> Int
        h l = ncols (sel l xy)
        |]
    , accept
        "spec-tab-7-19"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        sel :: l@[Str] -> Tbl r -> Tbl (Restrict r l)
        h :: l@[Str] -> Tbl r -> Tbl (Restrict r l)
        h l t = sel l t
        |]
    , accept
        "spec-tab-7-20"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        h :: Tbl a -> Tbl b -> Tbl (a + b)
        h s t = bind s t
        |]
    , accept
        "spec-tab-7-21"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        h :: Tbl a -> Tbl b -> Tbl (a + b) -> Int
        h s t u = ncols (bind t s)
        |]
    , rejectShowing
        "spec-tab-7-22"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        h :: Tbl a -> Tbl b -> Int
        h s t = ncols (bind s t)
        |]
    , accept
        "spec-tab-7-23"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        h :: Disjoint (Keys a) (Keys b) => Tbl a -> Tbl b -> Int
        h s t = ncols (bind s t)
        |]
    , accept
        "spec-tab-7-24"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        bind :: Tbl r1 -> Tbl r2 -> Tbl (r1 + r2)
        ncols :: a -> Int
        h :: Tbl (a + b + c) -> Tbl a -> Tbl c -> Int
        h u s t = ncols (bind s t)
        |]
    , accept
        "spec-tab-7-25"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h f g t = ren f g t
        |]
    , rejectShowing
        "spec-tab-7-26"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (ren "x" "y" xy)
        |]
    , accept
        "spec-tab-7-27"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (ren "x" "w" xy)
        |]
    , rejectShowing
        "spec-tab-7-28"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = ncols (ren "x" s xy)
        |]
    , rejectShowing
        "spec-tab-7-29"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = g s
          where
            g n = ncols (add n 1 xy)
        |]
    , accept
        "spec-tab-7-30"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = g "z"
          where
            g n = ncols (add n 1 xy)
        |]
    , rejectShowing
        "spec-tab-7-31"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = g "x"
          where
            g n = ncols (add n 1 xy)
        |]
    , rejectShowing
        "spec-tab-7-32"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = ncols (w s xy)
          where
            w :: f@Str -> Tbl r -> Tbl (r + Singleton f Int)
            w f t = add f 1 t
        |]
    , accept
        "spec-tab-7-33"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = ncols (w "z" xy)
          where
            w :: f@Str -> Tbl r -> Tbl (r + Singleton f Int)
            w f t = add f 1 t
        |]
    , rejectShowing
        "spec-tab-7-34"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Int
        h = w "x" xy
          where
            w :: f@Str -> Tbl r -> Int
            w f t = ncols (add f 1 t)
        |]
    , rejectShowing
        "spec-tab-7-35"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        map :: (a -> b) -> [a] -> [b]
        h :: [Str] -> [Int]
        h ss = map (\s -> ncols (add s 1 xy)) ss
        |]
    , rejectShowing
        "spec-tab-7-36"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        h :: f@Str -> Int -> Tbl r -> Int
        h = k
        k :: f@Str -> Int -> Tbl r -> Int
        k f i t = ncols (add f i t)
        |]
    , rejectShowing
        "spec-tab-7-37"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        h :: Str -> Int
        h s = ncols (g xy)
          where
            g = add s 1
        |]
    , rejectShowing
        "spec-tab-7-38"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        dyn :: [Str] -> Tbl r -> Tbl s
        xy :: Tbl {x=Int, y=Str}
        show :: a -> Int
        h :: Int
        h = show (get "x" (dyn ["x"] xy))
        |]
    , rejectShowing
        "spec-tab-7-39"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        type Ext f r = Tbl (r + Singleton f Int)
        add2 :: f@Str -> Tbl r -> Ext f r
        h :: Str -> Int
        h s = ncols (add2 s xy)
        |]
    , rejectShowing
        "spec-tab-7-40"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        type Ext f r = Tbl (r + Singleton f Int)
        type Ext2 f r = Ext f r
        add2 :: f@Str -> Tbl r -> Ext2 f r
        h :: Str -> Int
        h s = ncols (add2 s xy)
        |]
    , rejectShowing
        "spec-tab-7-41"
        ["not known to hold (TAB-7)"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        type Ext f r = Tbl (r + Singleton f Int)
        type Two f r = (Int, Ext f r)
        add2 :: f@Str -> Tbl r -> Two f r
        h :: Str -> Int
        h s = ncols (add2 s xy)
        |]
    , rejectShowing
        "spec-tab-7-42"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        type Ext r f = Tbl (r + Singleton f Int)
        type Rev f r = Ext r f
        add2 :: f@Str -> Tbl r -> Rev f r
        h :: Int
        h = ncols (add2 "x" xy)
        |]
    , accept
        "spec-tab-7-43"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        type Cols = {a = Int, b = Str}
        type More = Cols
        ab :: Tbl More
        h :: Int
        h = ncols (add "z" 1 ab)
        |]
    , rejectShowing
        "spec-tab-7-44"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        add :: f@Str -> Int -> Tbl r -> Tbl (r + Singleton f Int)
        ncols :: a -> Int
        type Cols = {a = Int, b = Str}
        type More = Cols
        ab :: Tbl More
        h :: Int
        h = ncols (add "a" 1 ab)
        |]
    , accept
        "spec-tab-7-45"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        ext :: Tbl r -> Tbl (r + {q = Int})
        h :: Int
        h = ncols (ext xy)
        |]
    , rejectShowing
        "spec-tab-7-46"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ncols :: a -> Int
        xy :: Tbl {x=Int, y=Str}
        ext :: Tbl r -> Tbl (r + {x = Int})
        h :: Int
        h = ncols (ext xy)
        |]
    , rejectShowing
        "spec-tab-7-47"
        ["Constraint violation"]
        []
        [r|
        module main (h)
        type Tbl (r :: Rec)
        h :: Int -> Tbl {a = ProjectField {x = Int} "q"}
        |]
    ]
