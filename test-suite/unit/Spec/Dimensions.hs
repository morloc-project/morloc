{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Dimensions
  ( dimTests
  , dim5Tests
  , dim7Tests
  , dim11Tests
  , dim12Tests
  ) where

import Morloc.Frontend.Namespace
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit
import Text.RawString.QQ
import qualified Data.Map.Strict as DM
import qualified Data.Set as DS
import Morloc.Typecheck.NatDecide (Condition (..), Decision (..), decide)
import Morloc.Typecheck.NatSolver (NatExpr (..))
import Spec.Common

dimTests :: TestTree
dimTests =
  testGroup
    "DIM"
    [ accept
        "spec-dim-6-1"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        type Foo (n :: Nat) (m :: Nat) = Vector (n + m) Int
        h :: Foo n m -> Int
        f :: Foo 1 3 -> Int
        f x = h x
        |]
    , rejectUser
        "spec-dim-6-2"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        type Foo (n :: Nat) (m :: Nat) = Vector (n + m) Int
        h :: Foo n n -> Int
        f :: Foo 1 2 -> Int
        f x = h x
        |]
    , rejectUser
        "spec-dim-6-3"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        type Foo (n :: Nat) (m :: Nat) = Vector (n + m) Int
        h :: Foo (n + 5) m -> Int
        f :: Foo 1 3 -> Int
        f x = h x
        |]
    , accept
        "spec-dim-6-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        type Foo (n :: Nat) (m :: Nat) = Vector (n + m) Int
        h :: Foo (n + 3) m -> Int
        f :: Foo 1 3 -> Int
        f x = h x
        |]
    , rejectUser
        "spec-dim-6-5"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        h :: Vector (m + 1) Int -> Int
        f :: Vector 0 Int -> Int
        f x = h x
        |]
    , accept
        "spec-dim-6-6"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        h :: Vector (m + 1) Int -> Int
        f :: Vector 1 Int -> Int
        f x = h x
        |]
    , accept
        "spec-dim-9-1"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) (n :: Nat) a = ((m@Int, n@I64), Vector (m * n) a)
        h :: M m k Int -> M k n Int -> Int
        f :: M 2 3 Int -> M 3 1 Int -> Int
        f x y = h x y
        |]
    , reject
        "spec-dim-9-2"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        f :: (n@Int, Int) -> Vector n Int
        |]
    , reject
        "spec-dim-9-3"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) a = ((k@Int, Int), Vector m a)
        f :: M 2 Int -> Int
        |]
    , reject
        "spec-dim-9-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) a = ((m@Real, Int), Vector m a)
        f :: M 2 Int -> Int
        |]
    , reject
        "spec-dim-9-5"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) a = ([m@Int], Vector m a)
        f :: M 2 Int -> Int
        |]
    , reject
        "spec-dim-9-7"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) a = ((m@Int, m@Int), Vector m a)
        f :: M 2 Int -> Int
        |]
    , reject
        "spec-dim-9-8"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        newtype M (m :: Nat) a = ({k = m@Int}, Vector m a)
        f :: M 2 Int -> Int
        |]
    , rejectUser
        "spec-dim-10-1"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        total :: Vector k Int -> Int
        h w src = total (roll w src)
        |]
    , accept
        "spec-dim-10-2"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        total :: Vector k Int -> Int
        h :: w@Int -> Vector (m + w - 1) Int -> Int
        h w src = total (roll w src)
        |]
    , rejectUser
        "spec-dim-10-3"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        h w src = roll w src
        |]
    , reject
        "spec-dim-10-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        mk :: Int -> Vector n Real
        dot :: Vector n Real -> Vector n Real -> Real
        f :: Int -> Real
        f k = dot (mk k) (mk k)
        |]
    , accept
        "spec-dim-10-5"
        [r|
        module main (f, g)
        newtype Vector (n :: Nat) a = List a
        keep :: Vector n Real -> Vector m Real
        len :: Vector k Real -> Int
        f :: Vector n Real -> Vector m Real
        f v = keep (keep v)
        g :: Vector n Real -> Int
        g v = len (keep v)
        |]
    , reject
        "spec-dim-10-6"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        keep :: Vector n Real -> Vector m Real
        f :: Vector n Real -> Vector n Real
        f v = keep v
        |]
    , rejectSaying
        "spec-dim-10-7"
        "POLY-7"
        [r|
        module main (run)
        newtype V (n :: Nat) = Int
        g :: V 3 -> Int
        run :: a -> V n -> Int
        run k x = g x
        |]
    , accept
        "spec-dim-10-8"
        [r|
        module main (run)
        newtype V (n :: Nat) = Int
        g :: V n -> Int
        run :: a -> V n -> Int
        run k x = g x
        |]
    , reject
        "spec-dim-10-9"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        run :: Int -> (V n -> Int, Int)
        run k = (g3, k)
        |]
    , accept
        "spec-dim-10-10"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        run :: Int -> (V n -> Int, Int)
        app :: (V m -> Int, Int) -> V m -> Int
        use :: Int
        use = app (run 1) v3
        |]
    , accept
        "spec-dim-10-11"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        apply :: (V n -> Int) -> Int
        apply f = f v3
        |]
    , reject
        "spec-dim-10-12"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        apply :: (V n -> Int) -> Int
        use :: Int
        use = apply g3
        |]
    , accept
        "spec-dim-10-13"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        apply :: (V n -> Int) -> Int
        use :: Int
        use = apply len
        |]
    , reject
        "spec-dim-10-14"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        mk :: Int -> (V n, V n -> Int)
        mk k = (v3, g3)
        |]
    , reject
        "spec-dim-10-15"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        v3 :: V 3
        len :: V k -> Int
        run :: Int -> [V n -> Int]
        run k = [g3]
        |]
    , reject
        "spec-dim-10-16"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        g5 :: V 5 -> Int
        v3 :: V 3
        len :: V k -> Int
        dot :: V n -> V n -> Int
        mk :: Int -> V n
        map :: (a -> b) -> [a] -> [b]
        apply :: (V n -> Int) -> Int
        apply f = f v3
        useA :: ((V 5 -> Int) -> Int) -> Int
        useA k = k g5
        use :: Int
        use = useA apply
        |]
    , reject
        "spec-dim-10-17"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        g5 :: V 5 -> Int
        v3 :: V 3
        len :: V k -> Int
        dot :: V n -> V n -> Int
        mk :: Int -> V n
        map :: (a -> b) -> [a] -> [b]
        apply :: (V n -> Int) -> Int
        apply f = f v3
        xs :: [V n]
        xs = map mk [1, 2]
        |]
    , reject
        "spec-dim-10-18"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        g5 :: V 5 -> Int
        v3 :: V 3
        len :: V k -> Int
        dot :: V n -> V n -> Int
        mk :: Int -> V n
        map :: (a -> b) -> [a] -> [b]
        apply :: (V n -> Int) -> Int
        apply f = f v3
        ys :: [V n]
        ys = map (\k -> mk k) [1, 2]
        |]
    , reject
        "spec-dim-10-19"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        g5 :: V 5 -> Int
        v3 :: V 3
        len :: V k -> Int
        dot :: V n -> V n -> Int
        mk :: Int -> V n
        map :: (a -> b) -> [a] -> [b]
        apply :: (V n -> Int) -> Int
        apply f = f v3
        useB :: ((V n -> Int) -> Int) -> Int
        useB k = k (\v -> k (\u -> dot u v))
        use :: Int
        use = useB apply
        |]
    , accept
        "spec-dim-10-20"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        g3 :: V 3 -> Int
        g5 :: V 5 -> Int
        v3 :: V 3
        len :: V k -> Int
        dot :: V n -> V n -> Int
        mk :: Int -> V n
        map :: (a -> b) -> [a] -> [b]
        apply :: (V n -> Int) -> Int
        apply f = f v3
        use :: Int -> V n
        use k = mk k
        ok :: [Int]
        ok = map (\k -> len (mk k)) [1, 2]
        use2 :: Int -> Int -> V n
        use2 a b = mk a
        |]
    , accept
        "spec-dim-10-21"
        [r|
        module main (build, two)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        len :: V k -> Int
        map :: (a -> b) -> [a] -> [b]
        build = mk
        two :: Int -> V n
        two = mk 2
        |]
    , reject
        "spec-dim-10-22"
        [r|
        module main (xs)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        len :: V k -> Int
        map :: (a -> b) -> [a] -> [b]
        build = mk 1
        xs :: [V n]
        xs = map build [1, 2]
        |]
    , reject
        "spec-dim-10-23"
        [r|
        module main (xs)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        len :: V k -> Int
        map :: (a -> b) -> [a] -> [b]
        sel k = mk 1 k
        xs :: [V n]
        xs = map sel [1, 2]
        |]
    , accept
        "spec-dim-10-24"
        [r|
        module main (ys)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        len :: V k -> Int
        map :: (a -> b) -> [a] -> [b]
        sel :: Int -> V n
        sel k = mk 1 k
        ys :: [Int]
        ys = map (\k -> len (sel k)) [1, 2]
        |]
    , accept
        "spec-dim-10-25"
        [r|
        module main (ys)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        len :: V k -> Int
        sel k = mk 1 k
        ys :: Int
        ys = len (sel 2)
        |]
    , reject
        "spec-dim-10-26"
        [r|
        module main (bar)
        newtype V (n :: Nat) = Int
        mk :: Int -> V n
        mk2 :: Int -> Int -> V n
        len :: V k -> Int
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        bar v = dot (mk 1) v
        |]
    , reject
        "spec-dim-10-27"
        [r|
        module main (bar)
        newtype V (n :: Nat) = Int
        mk :: Int -> V n
        mk2 :: Int -> Int -> V n
        len :: V k -> Int
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        bar v ks = map (\k -> dot (mk k) v) ks
        |]
    , accept
        "spec-dim-10-28"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        mk :: Int -> V n
        mk2 :: Int -> Int -> V n
        len :: V k -> Int
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        open :: Int -> Int -> V n
        open b = let y = 1 in mk2 b
        g = mk
        use :: Int
        use = len (g 3)
        class Op a where
          op :: Int -> a
        instance Op Int where
          op k = k
        |]
    , reject
        "spec-dim-10-29"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        len :: V k -> Int
        v3 :: V 3
        both :: [V m] -> Int
        const :: a -> b -> a
        f :: Int -> Int -> V n
        f a b = const (mk a b) (both (map (f a) [1, 2]))
        |]
    , reject
        "spec-dim-10-30"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        len :: V k -> Int
        v3 :: V 3
        const :: a -> b -> a
        f :: Int -> Int -> V n
        f a b = const (mk a b) (dot (f a b) (mk a b))
        |]
    , accept
        "spec-dim-10-31"
        [r|
        module main (*)
        newtype V (n :: Nat) = Int
        mk :: Int -> Int -> V n
        dot :: V n -> V n -> Int
        map :: (a -> b) -> [a] -> [b]
        len :: V k -> Int
        v3 :: V 3
        apply :: (V n -> Int) -> Int
        apply g = g v3
        wrap :: (V m -> Int) -> Int
        wrap g = apply g
        h :: (V n -> Int) -> Int -> Int
        h g k = g (mk k k)
        use :: Int
        use = wrap len
        |]
    , reject
        "spec-dim-10-32"
        [r|
        module main (f)
        newtype V (n :: Nat) = Int
        g0 :: Int -> V 0
        f :: Int -> (n@Int -> V n)
        f k = g0
        |]
    , reject
        "spec-dim-10-33"
        [r|
        module main (run)
        newtype V (n :: Nat) = Int
        mk :: k@Int -> V k
        isZero :: Int -> Bool
        g :: k@Int -> V k
        g k = ? isZero k = mk k : g 0
        run :: Int -> V 3
        run x = g 3
        |]
    , accept
        "spec-dim-10-34"
        [r|
        module main (common)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        common :: Int -> Tbl m
        common k = filt (flags t) t
          where
            t = sim k
        |]
    , accept
        "spec-dim-10-35"
        [r|
        module main (common)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        common k = filt (flags t) t
          where
            t = sim k
        |]
    , reject
        "spec-dim-10-36"
        [r|
        module main (common)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        common :: Int -> Tbl m
        common k = filt (flags (sim k)) (sim k)
        |]
    , reject
        "spec-dim-10-37"
        [r|
        module main (common)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        common :: Int -> Tbl m
        common k = filt (flags (t k)) (t k)
          where
            t x = sim x
        |]
    , accept
        "spec-dim-10-38"
        [r|
        module main (run)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        common k = filt (flags t) t
          where
            t = sim k
        size :: Tbl n -> Int
        run :: Int -> Int
        isPos :: Int -> Bool
        run k = ? isPos k = size (common k) : 0
        |]
    , reject
        "spec-dim-10-40"
        [r|
        module main (run)
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Int
        fst :: (a, b) -> a
        inc :: Int -> Int
        common :: a -> Int -> Int
        common x k = filt (flags (fst t)) (fst t)
          where
            t = (sim k, x)
        run :: Int -> Int
        run k = common inc k
        |]
    , reject
        "spec-dim-10-39"
        [r|
        module main (common)
        effect IO
        type Tbl (n :: Nat)
        sim :: Int -> Tbl n
        flags :: Tbl n -> Vector n Bool
        filt :: Vector n Bool -> Tbl n -> Tbl m
        type Job n = <IO> Tbl n
        mkJob :: Int -> Job n
        common :: Int -> <IO> Tbl m
        common k = do
          a <- t
          b <- t
          filt (flags a) b
          where
            t = mkJob k
        |]
    , reject
        "spec-dim-10-41"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        h :: Vector 9 Int -> Vector 6 Int
        h v = let r = roll in r 3 v
        |]
    , reject
        "spec-dim-10-42"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        h :: Vector 9 Int -> Vector 6 Int
        h v = (\r -> r 3 v) roll
        |]
    , reject
        "spec-dim-10-43"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        app :: (a -> b -> c) -> a -> b -> c
        h :: Vector 9 Int -> Vector 6 Int
        h v = app roll 3 v
        |]
    , reject
        "spec-dim-10-44"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        dot :: Vector k Int -> Vector k Int -> Int
        h :: Vector 9 Int -> Int
        h v = let r = roll in dot (r 3 v) (r 4 v)
        |]
    , reject
        "spec-dim-10-45"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        dot :: Vector k Int -> Vector k Int -> Int
        zeros :: n@Int -> Vector n Int
        map :: (a -> b) -> [a] -> [b]
        pick :: [a] -> a
        h :: [Int] -> Int
        h ns = let xs = map zeros ns in dot (pick xs) (pick xs)
        |]
    , reject
        "spec-dim-10-46"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        q = roll
        r = q
        h :: Vector 9 Int -> Vector 6 Int
        h v = r 3 v
        |]
    , accept
        "spec-dim-10-47"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        q = roll
        r = q
        h :: Vector 9 Int -> Vector 7 Int
        h v = r 3 v
        |]
    , reject
        "spec-dim-10-48"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        dot :: Vector k Int -> Vector k Int -> Int
        r = roll
        h :: Vector 9 Int -> Int
        h v = dot (r 3 v) (r 4 v)
        |]
    , reject
        "spec-dim-10-49"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        flipped :: Vector n Int -> w@Int -> Vector (n - w + 1) Int
        h :: Vector 9 Int -> Vector 6 Int
        h v = (flipped v) 3
        |]
    , reject
        "spec-dim-10-50"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        class Win a where
          win :: w@Int -> Vector n a -> Vector (n - w + 1) a
        instance Win Int where
          win = roll
        h :: Vector 9 Int -> Vector 6 Int
        h v = win 3 v
        |]
    , accept
        "spec-dim-10-51"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        class Win a where
          win :: w@Int -> Vector n a -> Vector (n - w + 1) a
        instance Win Int where
          win = roll
        h :: Vector 9 Int -> Vector 7 Int
        h v = win 3 v
        |]
    , reject
        "spec-dim-10-52"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        h :: Int -> Vector 9 Int -> Vector 6 Int
        h = roll
        |]
    , reject
        "spec-dim-10-53"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        two :: a@Int -> b@Int -> Vector (a - b) Int
        h :: b@Int -> a@Int -> Vector (a - b) Int
        h = two
        |]
    , accept
        "spec-dim-10-54"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        two :: a@Int -> b@Int -> Vector (a - b) Int
        h :: b@Int -> Vector (9 - b) Int
        h = two 9
        |]
    , accept
        "spec-dim-10-55"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        rep :: k@Int -> [a] -> [a]
        map :: (a -> b) -> [a] -> [b]
        h :: [Int] -> [[Int] -> [Int]]
        h ns = map rep ns
        |]
    , accept
        "spec-dim-10-56"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        class Win a where
          win :: w@Int -> Vector n a -> Vector (n - w + 1) a
        instance Win Int
        h :: Vector 9 Int -> Vector 7 Int
        h v = win 3 v
        |]
    , reject
        "spec-dim-10-57"
        [r|
        module main (h)
        newtype Vector (n :: Nat) a = List a
        roll :: w@Int -> Vector n Int -> Vector (n - w + 1) Int
        roll2 :: w@Int -> Vector n Int -> Vector (n - w + 2) Int
        cond :: Bool
        h = do
          ? cond = roll : roll2
        |]
    , accept
        "spec-dim-10-58"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h f g t = ren f g t
        |]
    , reject
        "spec-dim-10-59"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        ren :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h :: f@Str -> g@Str -> Tbl (l + Singleton f a + r) -> Tbl (l + Singleton g a + r)
        h f g t = ren g f t
        |]
    , accept
        "spec-dim-10-60"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> Str -> Tbl r -> ProjectField r f
        h f g t = get f t
        |]
    , reject
        "spec-dim-10-61"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> Str -> Tbl r -> ProjectField r f
        h f g t = get g t
        |]
    , reject
        "spec-dim-10-62"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> g@Str -> Tbl r -> ProjectField r f
        h f g t = get g t
        |]
    , accept
        "spec-dim-10-63"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        drop :: l@[Str] -> Tbl r -> Tbl (r - l)
        h :: l@[Str] -> k@[Str] -> Tbl r -> Tbl (r - l)
        h l k t = drop l t
        |]
    , reject
        "spec-dim-10-64"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        drop :: l@[Str] -> Tbl r -> Tbl (r - l)
        h :: l@[Str] -> k@[Str] -> Tbl r -> Tbl (r - l)
        h l k t = drop k t
        |]
    , reject
        "spec-dim-10-65"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        up :: Str -> Str
        h :: f@Str -> Tbl (Singleton f Int)
        h f = asCol (up f) 1
        |]
    , accept
        "spec-dim-10-66"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> Str -> Tbl (Singleton f Int)
        h f s = let g = f in asCol g 1
        |]
    , reject
        "spec-dim-10-67"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> Str -> Tbl (Singleton f Int)
        h f s = let g = s in asCol g 1
        |]
    , accept
        "spec-dim-10-68"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        dec :: Int -> Int
        isZero :: Int -> Bool
        h :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        h f g k = ? isZero k = asCol f k : h f g (dec k)
        |]
    , reject
        "spec-dim-10-69"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        dec :: Int -> Int
        isZero :: Int -> Bool
        h :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        h f g k = ? isZero k = asCol f k : h g f (dec k)
        |]
    , accept
        "spec-dim-10-70"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        dec :: Int -> Int
        isZero :: Int -> Bool
        h :: f@Str -> Int -> Tbl (Singleton f Int)
        h f k = go f k
          where
            go c i = ? isZero i = asCol c i : go c (dec i)
        |]
    , reject
        "spec-dim-10-71"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        up :: Str -> Str
        dec :: Int -> Int
        isZero :: Int -> Bool
        h :: f@Str -> Int -> Tbl (Singleton f Int)
        h f k = go f k
          where
            go c i = ? isZero i = asCol c i : go (up c) (dec i)
        |]
    , accept
        "spec-dim-10-72"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Str -> Str -> Int
        h a b = same (asCol a 1) (asCol a 2)
        |]
    , reject
        "spec-dim-10-73"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Str -> Str -> Int
        h a b = same (asCol a 1) (asCol b 2)
        |]
    , reject
        "spec-dim-10-74"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: a@Str -> b@Str -> Int
        h a b = same (asCol a 1) (asCol b 2)
        |]
    , reject
        "spec-dim-10-75"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        map :: (a -> b) -> [a] -> [b]
        pick :: [a] -> a
        h :: [Str] -> Int
        h ss = let ts = map (\s -> asCol s 1) ss in same (pick ts) (pick ts)
        |]
    , accept
        "spec-dim-10-76"
        [r|
        module main (h)
        type V (n :: Nat)
        sq :: k@Int -> V (k * k)
        dot :: V n -> V n -> Int
        h :: Int -> Int -> Int
        h a b = dot (sq a) (sq a)
        |]
    , reject
        "spec-dim-10-77"
        [r|
        module main (h)
        type V (n :: Nat)
        sq :: k@Int -> V (k * k)
        dot :: V n -> V n -> Int
        h :: Int -> Int -> Int
        h a b = dot (sq a) (sq b)
        |]
    , accept
        "spec-dim-10-78"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> Str -> Tbl r -> ProjectField r f
        h f s t = g f t
          where
            g c u = get c u
        |]
    , reject
        "spec-dim-10-79"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        get :: f@Str -> Tbl r -> ProjectField r f
        h :: f@Str -> Str -> Tbl r -> ProjectField r f
        h f s t = g s t
          where
            g c u = get c u
        |]
    , reject
        "spec-dim-10-80"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Str -> Str -> Int
        h a b = same (g a) (g b)
          where
            g c = asCol c 1
        |]
    , reject
        "spec-dim-10-81"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Int -> Int
        h k = same (w "x" "y") (asCol "x" k)
          where
            w :: f@Str -> Str -> Tbl (Singleton f Int)
            w f g = asCol g 1
        |]
    , accept
        "spec-dim-10-82"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Int -> Int
        h k = same (w "x" "y") (asCol "x" k)
          where
            w :: f@Str -> Str -> Tbl (Singleton f Int)
            w f g = asCol f 1
        |]
    , accept
        "spec-dim-10-83"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = do
          let s = mk i
          a <- s
          dot a a
        |]
    , reject
        "spec-dim-10-84"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = do
          let s = mk i
          a <- s
          b <- s
          dot a b
        |]
    , accept
        "spec-dim-10-85"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        sqIO :: k@Int -> <IO> V (k * k)
        h :: Int -> <IO> Int
        h i = do
          let s = sqIO i
          a <- s
          b <- s
          dot a b
        |]
    , reject
        "spec-dim-10-86"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = do
          let s = do
                x <- mk i
                x
          a <- s
          b <- s
          dot a b
        |]
    , reject
        "spec-dim-10-87"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = (\s -> do {a <- s; b <- s; dot a b}) (mk i)
        |]
    , reject
        "spec-dim-10-88"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        mk :: Int -> <IO> V n
        twice :: <IO> V n -> <IO> Int
        h :: Int -> <IO> Int
        h i = twice (mk i)
        |]
    , accept
        "spec-dim-10-89"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        sqIO :: k@Int -> <IO> V (k * k)
        twice :: <IO> V n -> <IO> Int
        h :: Int -> <IO> Int
        h i = twice (sqIO i)
        |]
    , accept
        "spec-dim-10-90"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        retry :: Int -> <IO> a -> <IO> a
        h :: Int -> <IO> Int
        h i = do
          a <- retry 3 (mk i)
          dot a a
        |]
    , reject
        "spec-dim-10-91"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        both :: <IO> a -> <IO> (a, a)
        h :: Int -> <IO> Int
        h i = do
          p <- both (mk i)
          dot (.0 p) (.1 p)
        |]
    , reject
        "spec-dim-10-92"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        rep :: Int -> <IO> a -> <IO> [a]
        pick :: [a] -> a
        h :: Int -> <IO> Int
        h i = do
          p <- rep 2 (mk i)
          dot (pick p) (pick p)
        |]
    , accept
        "spec-dim-10-93"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        act :: V n -> <IO> V n
        h :: Int -> <IO> Int
        h i = do
          a <- mk i
          b <- act a
          dot a b
        |]
    , accept
        "spec-dim-10-94"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        mk :: Int -> <IO> V n
        h :: Int -> <IO> V m
        h i = mk i
        |]
    , accept
        "spec-dim-10-95"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = run (mk i)
          where
            run s = do
              a <- s
              dot a a
        |]
    , reject
        "spec-dim-10-96"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk :: Int -> <IO> V n
        h :: Int -> <IO> Int
        h i = run (mk i)
          where
            run s = do
              a <- s
              b <- s
              dot a b
        |]
    , reject
        "spec-dim-10-97"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        mk2 :: Int -> <IO> (<IO> V n)
        h :: Int -> <IO> Int
        h i = do
          t <- mk2 i
          a <- t
          b <- t
          dot a b
        |]
    , reject
        "spec-dim-10-98"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h s t = same (asCol s 1) t
        |]
    , reject
        "spec-dim-10-99"
        [r|
        module main (h)
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        c :: V n
        d :: V n
        h :: Int -> Int
        h k = dot c d
        |]
    , accept
        "spec-dim-10-100"
        [r|
        module main (h)
        type V (n :: Nat)
        c :: V n
        len :: V n -> Int
        h :: Int -> Int
        h k = len c
        |]
    , reject
        "spec-dim-10-101"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        s :: <IO> V n
        h :: Int -> <IO> Int
        h i = do
          a <- s
          b <- s
          dot a b
        |]
    , accept
        "spec-dim-10-102"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        dot :: V n -> V n -> Int
        h :: <IO> V n -> <IO> Int
        h s = do
          a <- s
          b <- s
          dot a b
        |]
    , reject
        "spec-dim-10-103"
        [r|
        module main (h)
        effect IO
        type V (n :: Nat)
        mk :: Int -> <IO> V n
        twice :: <IO> V n -> <IO> Int
        app :: (a -> b) -> a -> b
        h :: Int -> <IO> Int
        h i = app twice (mk i)
        |]
    , accept
        "spec-dim-10-104"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Int -> Int
        h k = same (g "x") (asCol "x" k)
          where
            g c = asCol c 1
        |]
    , reject
        "spec-dim-10-105"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        h :: Int -> Int
        h k = same (g "y") (asCol "x" k)
          where
            g c = asCol c 1
        |]
    , accept
        "spec-dim-10-106"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> Tbl (Singleton f Int)
        h f = (\c -> asCol c 1) f
        |]
    , reject
        "spec-dim-10-107"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> Str -> Tbl (Singleton f Int)
        h f g = (\c -> asCol c 1) g
        |]
    , reject
        "spec-dim-10-108"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        up :: Str -> Str
        h :: f@Str -> Int
        h f = let g = \c -> asCol c 1 in same (g f) (g (up f))
        |]
    , accept
        "spec-dim-10-109"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        drop :: l@[Str] -> Tbl r -> Tbl (r - l)
        same :: a -> a -> Int
        h :: [Str] -> Tbl r -> Int
        h l t = same (drop l t) (drop l t)
        |]
    , reject
        "spec-dim-10-110"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        drop :: l@[Str] -> Tbl r -> Tbl (r - l)
        same :: a -> a -> Int
        h :: [Str] -> [Str] -> Tbl r -> Int
        h l k t = same (drop l t) (drop k t)
        |]
    , reject
        "spec-dim-10-111"
        [r|
        module main (h)
        effect IO
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        name :: Int -> <IO> Str
        h :: Int -> <IO> Int
        h i = do
          a <- name i
          b <- name i
          same (asCol a 1) (asCol b 1)
        |]
    , accept
        "spec-dim-10-112"
        [r|
        module main (h)
        effect IO
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        name :: Int -> <IO> Str
        h :: Int -> <IO> Int
        h i = do
          a <- name i
          same (asCol a 1) (asCol a 2)
        |]
    , reject
        "spec-dim-10-113"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        up :: Str -> Str
        h :: Str -> Int
        h s = same (asCol n 1) (asCol n 2)
          where
            n = up s
        |]
    , accept
        "spec-dim-10-114"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        same :: a -> a -> Int
        up :: Str -> Str
        h :: Str -> Int
        h s = same t t
          where
            t = asCol (up s) 1
        |]
    , reject
        "spec-dim-10-115"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        dec :: Int -> Int
        isZero :: Int -> Bool
        h :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        h f g k = ? isZero k = asCol f k : p g f (dec k)
        p :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        p f g k = h f g k
        |]
    , reject
        "spec-dim-10-116"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> g@Str -> Tbl (Singleton f Int)
        h = \f -> \g -> asCol g 1
        |]
    , accept
        "spec-dim-10-117"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> g@Str -> Tbl (Singleton f Int)
        h = \f -> \g -> asCol f 1
        |]
    , reject
        "spec-dim-10-118"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        h :: f@Str -> g@Str -> Tbl (Singleton f Int)
        h f = \g -> asCol g 1
        |]
    , reject
        "spec-dim-10-119"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        isZero :: Int -> Bool
        h :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        h f g k = ? isZero k = asCol f k : asCol g k
        |]
    , reject
        "spec-dim-10-120"
        [r|
        module main (h)
        type Tbl (r :: Rec)
        asCol :: f@Str -> Int -> Tbl (Singleton f Int)
        isZero :: Int -> Bool
        h :: f@Str -> g@Str -> Int -> Tbl (Singleton f Int)
        h f g k = let n = (? isZero k = f : g) in asCol n k
        |]
    ]

dim7Tests :: TestTree
dim7Tests =
  testGroup
    "DIM-7"
    [ accept
        "spec-dim-7-4"
        [r|
        module main (f, g)
        newtype Vector (n :: Nat) a = List a
        h :: Vector m Int -> Int
        sq :: Vector n Int -> Vector (n * n - 2 * n + 1) Int
        pairs :: Vector n Int -> Vector (n * (n - 1) / 2) Int
        f :: Vector n Int -> Int
        f x = h (sq x)
        g :: Vector n Int -> Int
        g x = h (pairs x)
        |]
    , rejectNaming
        "spec-dim-7-5"
        ["solution"]
        ["decide"]
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        sq :: Vector (m * m) Int -> Int
        f :: Vector n Int -> Int
        f x = sq x
        |]
    , rejectNaming
        "spec-dim-7-6"
        ["solution"]
        ["decide"]
        [r|
        module main (x)
        newtype Vector (n :: Nat) a = List a
        sq :: Vector (m * m) Int -> Vector (m - 3) Int
        v :: Vector 4 Int
        x = sq v
        |]
    , localOption (mkTimeout 20000000) $ accept
        "spec-dim-7-7"
        [r|
        module main (feat, chain, half)
        newtype Vector (n :: Nat) a = List a
        conv :: Vector k Real -> Vector h Real -> Vector (h - k + 1) Real
        pool :: Vector n Real -> Vector (n / 2) Real
        shrink :: Vector n Real -> Vector ((n - 2) / 2 + 1) Real
        feat :: Vector k Real -> Vector h Real -> Vector ((h - k + 1) / 2) Real
        feat a b = pool (conv a b)
        chain :: Vector k Real -> Vector h Real -> Vector ((h - k + 1 - 2) / 2 + 1) Real
        chain a b = shrink (conv a b)
        half :: n@Int -> Vector (n / 2) Real -> Int
        half n x = 1
        |]
    , rejectNaming
        "spec-dim-7-8"
        ["fails"]
        ["decide"]
        [r|
        module main (g)
        newtype Vector (n :: Nat) a = List a
        half :: Vector n Int -> Vector ((n - 7) / 2 + 9) Int
        len :: Vector n Int -> Int
        g :: Vector n Int -> Int
        g x = len (half x)
        |]
    , testCase "spec-dim-7-1" $
        decide (DS.fromList [n]) [NatGe (NatSub (NatVar n) (NatLit 1)) (NatLit 0)]
          @?= Refuted (DM.fromList [(n, 0)])
    , testCase "spec-dim-7-2" $
        case decide (DS.fromList [m, n]) [NatEq (NatMul (NatVar m) (NatVar n)) (NatMul (NatVar n) (NatVar m))] of
          Holds _ -> return ()
          d -> assertFailure (show d)
    , testCase "spec-dim-7-3" $
        decide (DS.fromList [n]) [NatEq (NatVar n) (NatAdd (NatVar m) (NatLit 1))]
          @?= Refuted (DM.fromList [(n, 0)])
    ]
  where
    n = TV "n"
    m = TV "m"

dim5Tests :: TestTree
dim5Tests =
  testGroup
    "DIM-5"
    [ rejectUser
        "spec-dim-5-1"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Int
        f v = len3 v
        |]
    , rejectUser
        "spec-dim-5-2"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Int -> Int
        f k = len3 (mk k)
        |]
    , rejectUser
        "spec-dim-5-3"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        f :: BQ -> Int
        f r = len3 (.bases r)
        |]
    , rejectUser
        "spec-dim-5-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Vector 3 Int
        f v = v
        |]
    , rejectUser
        "spec-dim-5-5"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Vector Int -> Int
        f a b = dot a b
        |]
    , rejectUser
        "spec-dim-5-6"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Vector n Int -> Int
        f a b = dot a b
        |]
    , rejectUser
        "spec-dim-5-7"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Int -> Int
        f k = len3 (same (mk k))
        |]
    , rejectUser
        "spec-dim-5-8"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        map :: (a -> b) -> [a] -> [b]
        f :: [Vector Int] -> [Int]
        f vs = map len3 vs
        |]
    , rejectUser
        "spec-dim-5-9"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Int
        f v = len3 (pack3 v)
        |]
    , rejectUser
        "spec-dim-5-10"
        [r|
        module main (f, h)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: (Vector Int -> Int) -> Int
        f g = g [1]
        h :: Int
        h = f len3
        |]
    , accept
        "spec-dim-5-11"
        [r|
        module main (f, g, h, k)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        f :: Vector Int -> Int
        f v = size v
        g :: Vector 3 Int -> Vector Int
        g v = v
        h :: Vector Int -> Vector Int
        h v = same v
        k :: Vector Int -> Vector m Int
        k v = v
        |]
    , accept
        "spec-dim-5-12"
        [r|
        module main (f, g, h)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        map :: (a -> b) -> [a] -> [b]
        f :: [Int] -> [Int]
        f ks = map size (map (\k -> same (mk k)) ks)
        g :: [Int] -> [Int]
        g ks = map size (map mk ks)
        h :: [Vector Int]
        h = [[1], [1, 2], mk 3]
        |]
    ]

dim11Tests :: TestTree
dim11Tests =
  testGroup
    "DIM-11"
    [ rejectUser
        "spec-dim-11-1"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector 3 Int -> Vector 7 Int
        f y = .[0:2] y
        |]
    , rejectUser
        "spec-dim-11-2"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector n Int -> Vector n Int
        f y = .[0:2] y
        |]
    , rejectUser
        "spec-dim-11-3"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector 3 Int -> Int -> Int
        f y k = len3 (.[0:k] y)
        |]
    , rejectUser
        "spec-dim-11-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector 9 Int -> Int
        f y = dot (.[0:2] y) (.[0:5] y)
        |]
    , rejectUser
        "spec-dim-11-5"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        type Nine = Vector 9 Int
        f :: Nine -> Nine
        f y = .[0:2] y
        |]
    , rejectUser
        "spec-dim-11-6"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: [Vector 3 Int] -> [Int]
        f vs = map len3 (map (.[0:2]) vs)
        |]
    , rejectUser
        "spec-dim-11-7"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector 3 Int -> Int
        f y = let g = \z -> .[0:2] z in len3 (g y)
        |]
    , rejectUser
        "spec-dim-11-8"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f :: Vector 3 Int -> Int
        f y = len3 (g y)
        g z = .[0:2] z
        |]
    , accept
        "spec-dim-11-9"
        [r|
        module main (f1, f2, f3, f4, f5, f6, f7)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f1 :: Vector 3 Int -> Vector 2 Int
        f1 y = .[0:2] y
        f2 :: Vector 9 Int -> Int
        f2 y = dot (.[-2:] y) (.[7:99] y)
        f3 :: Vector 9 Int -> Int
        f3 y = len5 (.[::-2] y)
        f4 :: Vector 9 Int -> Int
        f4 y = len2 (.[6:2:-2] y)
        f5 :: Vector n Int -> Vector n Int
        f5 y = .[::-1] y
        f6 :: Vector 9 Int -> Vector 0 Int
        f6 y = .[5:2] y
        f7 :: Vector 9 Int -> Int
        f7 y = let k = 2 in len2 (.[0:k] y)
        |]
    , accept
        "spec-dim-11-10"
        [r|
        module main (f1, f2, f3, f4, f5)
        newtype Vector (n :: Nat) a = List a
        len3 :: Vector 3 Int -> Int
        size :: Vector n Int -> Int
        dot :: Vector n Int -> Vector n Int -> Int
        same :: Vector n Int -> Vector n Int
        mk :: Int -> Vector Int
        pack3 :: Vector n Int -> Vector (n + 3) Int
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector 2 Int -> Int
        len5 :: Vector 5 Int -> Int
        f1 :: Vector 3 Int -> Int -> Int
        f1 y k = size (.[0:k] y)
        f2 :: [Vector 3 Int] -> [Int]
        f2 vs = map size (map (.[0:2]) vs)
        f3 :: [Vector 3 Int] -> [Int]
        f3 vs = map len2 (map (\y -> .[0:2] y) vs)
        f4 :: Vector 3 Int -> Int
        f4 y = len2 (g y)
        g z = .[0:2] z
        f5 :: Vector n Int -> Vector Int
        f5 y = .[0:2] y
        |]
    , rejectUser
        "spec-dim-11-11"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        class SliceableDim f where
          __get_slice_dim__ :: ?I64 -> ?I64 -> ?I64 -> f n a -> f m a
        instance SliceableDim Vector
        f :: IFile (Vector 9 Int) -> Vector 9 Int
        f h = .[0:2] h
        |]
    , accept
        "spec-dim-11-12"
        [r|
        module main (f)
        map :: (a -> b) -> [a] -> [b]
        f :: [IFile [Int]] -> [[Int]]
        f hs = map (.[0:2]) hs
        |]
    ]

dim12Tests :: TestTree
dim12Tests =
  testGroup
    "DIM-12"
    [ rejectUser
        "spec-dim-12-2"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> BQ
        f a b = {bases = a, quals = b}
        |]
    , rejectUser
        "spec-dim-12-3"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector n Int -> Vector m Int -> BQ
        f a b = {bases = a, quals = b}
        |]
    , rejectUser
        "spec-dim-12-4"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector Int -> Vector Int -> BQ
        f a b = {bases = a, quals = b}
        |]
    , rejectUser
        "spec-dim-12-5"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Int -> BQ
        f x = {bases = [1,2,3], quals = [4]}
        |]
    , rejectUser
        "spec-dim-12-6"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> BQ
        f a b = r where
          r = {bases = a, quals = b}
        |]
    , rejectUser
        "spec-dim-12-7"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> [BQ]
        f a b = [{bases = a, quals = b}]
        |]
    , rejectUser
        "spec-dim-12-8"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> Rd
        f a b = {name = "x", seq = {bases = a, quals = b}}
        |]
    , rejectUser
        "spec-dim-12-9"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> Rd
        f a b = r where
          r = {name = "x", seq = {bases = a, quals = b}}
        |]
    , rejectUser
        "spec-dim-12-10"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> VP
        f a b = (a, b)
        |]
    , rejectUser
        "spec-dim-12-11"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> Sq
        f a b = [a, b]
        |]
    , rejectUser
        "spec-dim-12-12"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> WP
        f a b = {bases = a, quals = b}
        |]
    , rejectUser
        "spec-dim-12-13"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> Two
        f x y = {a = x, b = y, c = [1,2,3,4,5]}
        |]
    , rejectUser
        "spec-dim-12-14"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: BQ -> Vector 1 Int -> BQ
        f r b = .(.quals = b) r
        |]
    , rejectUser
        "spec-dim-12-15"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: BQ 3 -> Vector 1 Int -> BQ
        f r b = .(.quals = b) r
        |]
    , rejectUser
        "spec-dim-12-16"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Rd -> Vector 1 Int -> Rd
        f r b = .(.seq.quals = b) r
        |]
    , rejectUser
        "spec-dim-12-17"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 1 Int -> [BQ] -> [BQ]
        f b rs = map (\r -> idBQ (.(.quals = b) r)) rs
        |]
    , rejectUser
        "spec-dim-12-18"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 1 Int -> [Rd] -> [Rd]
        f b rs = map (\r -> idRd (.(.seq.quals = b) r)) rs
        |]
    , rejectUser
        "spec-dim-12-19"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: [Rd] -> [(Rd, Int)]
        f rs = map (\r -> (idRd r, len3 (.seq.quals r))) rs
        |]
    , rejectUser
        "spec-dim-12-20"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: BQ -> Int
        f r = len2 (.bases r) (.quals r)
        |]
    , accept
        "spec-dim-12-21"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector n Int -> Vector n Int -> BQ
        f a b = {bases = a, quals = b}
        |]
    , accept
        "spec-dim-12-22"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Int -> BQ
        f x = {bases = [1,2,3], quals = [4,5,6]}
        |]
    , accept
        "spec-dim-12-23"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> [BQ]
        f a b = [{bases = a, quals = a}, {bases = b, quals = b}]
        |]
    , accept
        "spec-dim-12-24"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Bool -> Vector 3 Int -> Vector 1 Int -> BQ
        f t a b = ? t = {bases = a, quals = a} : {bases = b, quals = b}
        |]
    , accept
        "spec-dim-12-25"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Vector 3 Int -> Vector 1 Int -> Two
        f x y = {a = x, b = y, c = [1,2,3,4]}
        |]
    , accept
        "spec-dim-12-26"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: BQ 3 -> Vector 3 Int -> BQ
        f r b = .(.quals = b) r
        |]
    , accept
        "spec-dim-12-27"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: Rd -> BQ 4 -> Rd
        f r b = .(.seq = b, .name = "x") r
        |]
    , accept
        "spec-dim-12-28"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: [BQ] -> [Int]
        f rs = map (\r -> len2 (.bases r) (.quals r)) rs
        |]
    , accept
        "spec-dim-12-29"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: [BQ] -> [Int]
        f rs = map want rs
        |]
    , accept
        "spec-dim-12-30"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        f :: BQ -> (Vector Int, Vector Int)
        f r = .(.bases, .quals) r
        |]
    , accept
        "spec-dim-12-31"
        [r|
        module main (f)
        newtype Vector (n :: Nat) a = List a
        record BQ (n :: Nat) where
          bases :: Vector n Int
          quals :: Vector n Int
        record Rd where
          name :: Str
          seq :: BQ
        record Two (n :: Nat) (m :: Nat) where
          a :: Vector n Int
          b :: Vector m Int
          c :: Vector (n + m) Int
        newtype VP (n :: Nat) = (Vector n Int, Vector n Int)
        newtype Sq (n :: Nat) = [Vector n Int]
        newtype WP (n :: Nat) = BQ n
        map :: (a -> b) -> [a] -> [b]
        len2 :: Vector n Int -> Vector n Int -> Int
        len3 :: Vector 3 Int -> Int
        want :: BQ n -> Int
        idBQ :: BQ -> BQ
        idRd :: Rd -> Rd
        copy :: BQ n -> BQ n
        copy r = .(.quals = .bases r) r
        f :: [BQ] -> [BQ]
        f rs = map copy rs
        |]
    ]
