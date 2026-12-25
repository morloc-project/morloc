{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Modules
  ( modTests
  ) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Text.RawString.QQ
import qualified Data.Map.Strict as DM
import Morloc.Frontend.Namespace
import Morloc.Module (globMatch, nestedPackageFile)
import qualified System.Directory as SD
import Spec.Common

accepts :: String -> FilePath -> TestTree
accepts name rel = acceptFixtureWhere name WorkspaceFound rel (const (return ()))

modTests :: TestTree
modTests =
  testGroup
    "MOD"
    [ acceptFixture "spec-mod-1-1" "mod-1/siblings.loc"
    , rejectFixture "spec-mod-1-2" False "has the name of the local module" "mod-1/clash.loc"
    , rejectFixture "spec-mod-1-3" False "import .helper" "mod-1/bare.loc"
    , acceptFixture "spec-mod-1-4" "mod-1/headless.loc"
    , rejectFixture "spec-mod-1-6" False "'main', 'spare'" "mod-1/unused.loc"
    , rejectFixture "spec-mod-1-7" False "does not reach: 'ca', 'cb'" "mod-1/cycle.loc"
    , rejectFixture "spec-mod-1-8" False "import each other in a cycle" "mod-1/onlycycle.loc"
    , rejectFixture "spec-mod-1-9" False "Module 'test' imports '.main'" "mod-1/overmain.loc"
    , rejectFixture "spec-mod-1-10" False "'a.b' and 'b'" "mod-1/samelast.loc"
    , rejectFixture "spec-mod-1-11" False "has a dotted name" "mod-1/dottedsib.loc"
    , rejectFixture "spec-mod-1-12" False "the code before the first header" "mod-1/headspare.loc"
    , rejectFixture "spec-mod-1-13" False "'libtwo', 'spare'" "mod-1/uses-libtwo.loc"
    , rejectFixture "spec-mod-1-14" False "does not reach: 'ca', 'cb'" "mod-1/uses-libcycle.loc"
    , rejectFixture "spec-mod-1-15" False "reaches 'shapes-eq'" "mod-1/uses-shapes.loc"
    , acceptFixture "spec-mod-1-16" "mod-1/diamond.loc"
    , acceptFixture "spec-mod-1-17" "mod-1/instonly.loc"
    , acceptFixture "spec-mod-1-18" "mod-1/headfirst.loc"
    , acceptFixture "spec-mod-1-19" "mod-1/uses-anonlib.loc"
    , acceptFixture "spec-mod-1-20" "mod-1/uses-headfirst.loc"
    , rejectFixture "spec-mod-1-21" False "'extra', 'spare'" "trees/ident/pkg/demo/extra.loc"
    , accepts "spec-mod-1-22" "trees/ident/pkg/demo/headsib.loc"
    , acceptFixture "spec-mod-1-23" "mod-1/nested/main.loc"
    , accepts "spec-mod-1-24" "trees/ident/pkg/demo/top.loc"
    , rejectFixture "spec-mod-1-25" False "the module with no name" "mod-1/anonsame.loc"
    , rejectFixture "spec-mod-1-26" False "can be imported only there" "mod-1/reach-early/main.loc"
    , rejectFixture "spec-mod-1-27" False "failed to import local module" "mod-1/reach-late/main.loc"
    , rejectFixture "spec-mod-1-28" False "can be imported only there" "mod-1/reach-entry/main.loc"
    , acceptFixture "spec-mod-5-1" "mod-5/shadow.loc"
    , rejectFixture "spec-mod-5-2" False "is reached as both" "mod-5/twice.loc"
    , acceptFixture "spec-mod-5-3" "mod-5/once.loc"
    , acceptFixture "spec-mod-5-4" "mod-5/both.loc"
    , rejectFixture "spec-mod-5-5" False "rename the program's module" "mod-5/selfname.loc"
    , acceptFixture "spec-mod-6-1" "mod-6/main.loc"
    , acceptFixture "spec-mod-6-2" "mod-6b/main.loc"
    , acceptFixture "spec-mod-6-3" "mod-6c/main.loc"
    , acceptFixture "spec-mod-7-1" "mod-7/system.loc"
    , acceptFixture "spec-mod-7-2" "mod-7/local.loc"
    , rejectFixture "spec-mod-7-3" False "import .mloc" "mod-7/missing.loc"
    , rejectFixture "spec-mod-7-4" True "import .mloc" "mod-7/missing.loc"
    , rejectFixture "spec-mod-7-5" False "without its library" "mod-7b/spelled.loc"
    , acceptFixture "spec-mod-7-6" "mod-7b/plain.loc"
    , rejectFixture "spec-mod-7-7" False "failed to import module" "mod-7b/fallback.loc"
    , acceptFixture "spec-mod-7-8" "mod-7b/library.loc"
    , rejectFixture "spec-mod-7-9" True "from its directory" "mod-7c/needlocal.loc"
    , acceptFixture "spec-mod-7-10" "mod-7c/uselocal.loc"
    , rejectFixture "spec-pkg-18-1" False "Import cycle" "pkg-18/self/main.loc"
    , acceptFixture "spec-pkg-18-2" "pkg-18/other/main.loc"
    , acceptFixture "spec-pkg-18-3" "state/library/weena/self/main.loc"
    , rejectFixture "spec-pkg-18-4" False "two members are the package 'weena/dup'" "trees/dup/main.loc"
    , accepts "spec-pkg-19-1" "trees/impl/fam-py/test/main.loc"
    , accepts "spec-pkg-19-2" "trees/impl/fam-py/test/via.loc"
    , rejectFixture "spec-pkg-19-3" False "lies below" "trees/carrier/pkg/run.loc"
    , rejectFixtureIn "spec-pkg-19-4" True WorkspaceFound "because it holds the entry file" "trees/fresh/dep/missing.loc"
    , accepts "spec-pkg-19-5" "trees/fresh/top/main.loc"
    , testCase "spec-pkg-19-6" $ do
        let root = "test-suite/fixtures/modules/trees/carrier/pkg"
            file = root <> "/test/main.loc"
        absRoot <- SD.makeAbsolute root
        absFile <- SD.makeAbsolute file
        a <- nestedPackageFile root absFile
        b <- nestedPackageFile absRoot file
        c <- nestedPackageFile ("./" <> root) file
        assertBool "a relative root and an absolute file" (isJust a)
        assertBool "an absolute root and a relative file" (isJust b)
        assertBool "a dotted root" (isJust c)
    , testCase "spec-pkg-22-1" $
        runFixtureWith (\st -> st {stateInstall = True, stateWorkspaceChoice = Just WorkspaceFound}) "trees/inst/top/main.loc" >>= \case
          (Right _, st) -> assertBool "a member was read from its tree" (DM.notMember "weena/fam" (stateWorkingSet st))
          (Left e, _) -> assertFailure $ "expected acceptance, got: " <> show e
    , rejectFixtureIn "spec-pkg-22-2" False WorkspaceFound "Twice" "trees/inst/top/main.loc"
    , accepts "spec-pkg-20-1" "trees/ws/wfam-py/test/main.loc"
    , accepts "spec-pkg-20-2" "trees/ws/use.loc"
    , rejectFixtureIn "spec-pkg-20-3" False WorkspaceOff "failed to import module" "trees/ws/wfam-py/test/main.loc"
    , rejectFixture "spec-pkg-20-4" False "is not a morloc package's" "trees/badmember/main.loc"
    , rejectFixture "spec-pkg-20-5" False "is not known" "trees/badkey/main.loc"
    , testCase "spec-pkg-20-8" $ do
        assertBool "a set holds its members" (globMatch "[ab]*" "alpha")
        assertBool "a set holds nothing else" (not (globMatch "[ab]*" "zeta"))
        assertBool "a later ! is a member" (globMatch "[ab!]x" "!x")
        assertBool "a later ! negates nothing" (not (globMatch "[ab!]*" "zeta"))
        assertBool "a leading ! negates the set" (globMatch "[!ab]*" "zeta")
        assertBool "a negated set refuses its members" (not (globMatch "[!ab]*" "alpha"))
        assertBool "a range holds its span" (globMatch "v[0-9]" "v7")
        assertBool "a hidden name needs a dot in the pattern" (not (globMatch "*" ".git"))
    , acceptFixtureWhere "spec-pkg-20-6" (WorkspaceFile "test-suite/fixtures/modules/trees/ws/morloc-workspace.yaml") "trees/elsewhere/main.loc" (const (return ()))
    , rejectFixture "spec-pkg-20-7" False "failed to import module" "trees/elsewhere/main.loc"
    , acceptFixtureWhere "spec-pkg-21-1" WorkspaceFound "trees/tdeps/tpkg/test/main.loc" $ \st ->
        assertBool "the test suite's dependencies join" (any (DM.member "pytest" . packagePyDeps) (statePackageMeta st))
    , acceptFixtureWhere "spec-pkg-21-2" WorkspaceFound "trees/tdeps/tpkg/main.loc" $ \st ->
        assertBool "a build without the suite has none of them" (not (any (DM.member "pytest" . packagePyDeps) (statePackageMeta st)))
    , rejectFixture "spec-pkg-21-3" False "test-deps" "trees/tdeps/badkey/main.loc"
    , acceptFixtureWhere "spec-mod-23-1" WorkspaceFound "trees/ident/pkg/demo/main.loc" $ \st -> do
        stateProgramPackage st @?= "weena/pkg"
        DM.lookup (MV "weena/pkg.helpers") (stateModulePackages st) @?= Just "weena/pkg"
    , accepts "spec-mod-23-2" "trees/ident/pkg/demo/suffix.loc"
    , acceptFixtureWhere "spec-mod-23-3" WorkspaceFound "trees/ident/pkg/demo/headerless.loc" $ \st ->
        stateProgramPackage st @?= "weena/pkg"
    , rejectFixture "spec-mod-23-4" False "the module of its position, 'weena/pkg.demo.standalone'" "trees/ident/pkg/demo/standalone.loc"
    , rejectFixture "spec-mod-23-5" False "Give it the header 'rootmain'" "trees/ident/rootmain/main.loc"
    , rejectFixture "spec-mod-23-6" False "names the module 'other.thing'" "trees/ident/pkg/demo/dotted.loc"
    , rejectFixture "spec-mod-23-7" False "lies in no such package" "trees/ident/loose/dotted.loc"
    , acceptFixtureWhere "spec-mod-23-8" WorkspaceFound "trees/ident/pkg/demo/counted.loc" $ \st ->
        stateProgramPackage st @?= "weena/pkg"
    , acceptFixtureWhere "spec-mod-23-9" WorkspaceFound "trees/anon/main.loc" $ \st -> do
        stateProgramPackage st @?= "weena/anon"
        DM.lookup (MV "weena/anon.util") (stateModulePackages st) @?= Just "weena/anon"
    , rejectFixture "spec-mod-23-10" False "names no module" "trees/ident/pkg/Scratch.loc"
    , acceptFixtureWhere "spec-mod-23-11" WorkspaceFound "trees/ident/loose/nameless.loc" $ \st -> do
        stateProgramPackage st @?= "local/main"
        stateModuleName st @?= Just (MV "main")
    , rejectFixture "spec-mod-8-1" False "and each would be the same module" "trees/forms/main.loc"
    , reject
        "spec-gen-5-4"
        [r|
        module lib (P, mk)
          record P where
            x :: Int
          mk :: Int -> P
        module main (f)
          import .lib (mk)
          record P where
            y :: Int
          f :: Int -> Int
          f x = x
        |]
    , accept
        "spec-gen-5-5"
        [r|
        module lib (P, mk)
          record P where
            x :: Int
          mk :: Int -> P
        module main (f)
          import .lib (mk)
          record Q where
            y :: Int
          f :: Int -> Int
          f x = x
        |]
    , accept
        "spec-mod-14-1"
        [r|
        module lib (mkP)
          type P = Int
          mkP :: Int -> P
        module main (g)
          import .lib (mkP)
          type P = Str
          g :: Int -> Int
          g x = mkP x
        |]
    , reject
        "spec-mod-14-2"
        [r|
        module lib (mkP)
          type P = Int
          mkP :: Int -> P
        module main (g)
          import .lib (mkP)
          type P = Str
          g :: Int -> Str
          g x = mkP x
        |]
    , reject
        "spec-mod-15-1"
        [r|
        module main (f)
          f :: Foo -> Foo
        |]
    , accept
        "spec-mod-15-2"
        [r|
        module main (f)
          type Foo = Int
          f :: Foo -> Foo
        |]
    , reject
        "spec-mod-16-1"
        [r|
        module lib (P, mkP)
          type P = Int
          mkP :: Int -> P
        module main (f)
          import .lib (P, mkP)
          type P = Str
          f :: Int -> P
          f x = mkP x
        |]
    , accept
        "spec-mod-16-2"
        [r|
        module lib (P, mkP)
          type P = Int
          mkP :: Int -> P
        module main (f)
          import .lib (mkP)
          type P = Str
          f :: Int -> Int
          f x = mkP x
        |]
    , accept
        "spec-mod-19-1"
        [r|
        module lib (f)
          f :: Int -> Int
        module main (g)
          import .lib as Lib
          g :: Int -> Int
          g x = Lib.f x
        |]
    , rejectSaying
        "spec-mod-19-2"
        "capitalized"
        [r|
        module lib (f)
          f :: Int -> Int
        module main (g)
          import .lib as lib
          g :: Int -> Int
          g x = lib.f x
        |]
    , rejectSaying
        "spec-mod-19-3"
        "not a namespace alias"
        [r|
        module lib (f)
          f :: Int -> Int
        module main (g)
          import .lib
          g :: Int -> Int
          g x = Foo.f x
        |]
    , accept
        "spec-mod-19-4"
        [r|
        module lib (Map, size)
          type Map = Int
          size :: Map -> Int
        module main (g)
          import .lib as Map
          import .lib (Map)
          g :: Map -> Map.Map
          g m = Map.size m
        |]
    , rejectSaying
        "spec-mod-19-5"
        "not a namespace alias"
        [r|
        module lib (T)
          type T = Int
        module main (g)
          import .lib
          g :: Foo.T -> Int
        |]
    , accept
        "spec-mod-20-1"
        [r|
        module a (T, mkA)
          type T = Int
          mkA :: Int -> T
        module b (T, mkB)
          type T = Str
          mkB :: Str -> T
        module main (f, g)
          import .a as A
          import .b as B
          f :: Int -> A.T
          f x = A.mkA x
          g :: Str -> B.T
          g x = B.mkB x
        |]
    , rejectSaying
        "spec-mod-20-2"
        "not declared or imported"
        [r|
        module a (T, mkA)
          type T = Int
          mkA :: Int -> T
        module main (f)
          import .a as A
          f :: Int -> T
          f x = A.mkA x
        |]
    , accept
        "spec-mod-20-3"
        [r|
        module lib (Color)
          data Color = Red | Green
        module main (f, g)
          import .lib as L
          f :: L.Color -> Int
          f | L.Red = 1
            | L.Green = 2
          g :: L.Color
          g = L.Red
        |]
    , rejectSaying
        "spec-mod-20-4"
        "is a constructor of 'Shade', not of 'Color'"
        [r|
        module a (Color)
          data Color = Red | Green
        module b (Shade)
          data Shade = Red | Dark
        module main (f)
          import .a as A
          import .b as B
          f :: A.Color -> Int
          f | B.Red = 1
            | A.Green = 2
        |]
    , rejectSaying
        "spec-mod-20-5"
        "Undefined term: Red"
        [r|
        module lib (Color)
          data Color = Red | Green
        module main (f)
          import .lib as L
          f :: L.Color -> Int
          f | Red = 1
            | L.Green = 2
        |]
    , accept
        "spec-mod-20-6"
        [r|
        module lib (Show)
          class Show a where
            show :: a -> Str
        module main (f)
          import .lib as L
          instance L.Show Int where
            show x = "i"
          f :: L.Show a => a -> Str
          f x = L.show x
        |]
    , rejectSaying
        "spec-mod-20-7"
        "Undefined term: show"
        [r|
        module lib (Show)
          class Show a where
            show :: a -> Str
        module main (f)
          import .lib as L
          instance L.Show Int where
            show x = "i"
          f :: Int -> Str
          f x = show x
        |]
    , accept
        "spec-mod-20-8"
        [r|
        module lib (Show)
          class Show a where
            show :: a -> Str
        module main (f)
          import .lib as L
          import .lib (Show)
          instance L.Show Int where
            show x = "i"
          f :: Int -> Str
          f x = show x
        |]
    , accept
        "spec-mod-20-9"
        [r|
        module lib ((<+>))
          infixl 6 <+>
          (<+>) :: Int -> Int -> Int
        module main (f, g)
          import .lib as L
          f :: Int -> Int
          f x = x L.<+> 1 L.<+> 2
          g :: Int -> Int -> Int
          g = (L.<+>)
        |]
    , accept
        "spec-mod-20-10"
        [r|
        module lib (T, mk)
          type T = Int
          mk :: Int -> T
        module main (f)
          import .lib as L
          record R where
            t :: L.T
          f :: Int -> R
          f x = {t = L.mk x}
        |]
    , rejectSaying
        "spec-mod-20-11"
        "only as"
        [r|
        module lib (Show)
          class Show a where
            show :: a -> Str
        module main (f)
          import .lib as L
          f :: Show a => a -> Str
          f x = L.show x
        |]
    , accept
        "spec-mod-20-12"
        [r|
        module lib (fmt)
          fmt :: Int -> Str
        module main (foo)
          import .lib as L
          --' @render --rawest=L.fmt
          foo :: Int -> Int
          foo x = x
        |]
    , rejectSaying
        "spec-mod-20-13"
        "not a namespace alias"
        [r|
        module lib (fmt)
          fmt :: Int -> Str
        module main (foo)
          import .lib
          --' @render --rawest=Q.fmt
          foo :: Int -> Int
          foo x = x
        |]
    , accept
        "spec-mod-20-14"
        [r|
        module lib (T, mk)
          newtype T
          mk :: Int -> T
        module main (f)
          import .lib as L
          type Py => L.T = "int"
          f :: Int -> L.T
          f x = L.mk x
        |]
    , rejectSaying
        "spec-mod-21-1"
        "Undefined term: double"
        [r|
        module h (double)
          double :: Int -> Int
        module mid (*)
          import .h as H
          quad :: Int -> Int
          quad x = H.double (H.double x)
        module main (f)
          import .mid
          f :: Int -> Int
          f x = double x
        |]
    , accept
        "spec-mod-21-2"
        [r|
        module h (double)
          double :: Int -> Int
        module mid (*)
          import .h as H
          quad :: Int -> Int
          quad x = H.double (H.double x)
        module main (f)
          import .mid
          f :: Int -> Int
          f x = quad x
        |]
    , accept
        "spec-mod-22-1"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module b (f)
          f :: Str -> Str
        module main (h)
          import .a hiding (f)
          import .b
          h :: Str -> Str
          h x = f x
        |]
    , rejectSaying
        "spec-mod-22-2"
        "Undefined term: f"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a hiding (f)
          h :: Int -> Int
          h x = f x
        |]
    , rejectSaying
        "spec-mod-22-3"
        "Undefined term: Red"
        [r|
        module a (Color)
          data Color = Red | Green
        module main (h)
          import .a hiding (Color)
          h :: Int -> Int
          h x = (\c -> x) Red
        |]
    , rejectSaying
        "spec-mod-22-4"
        "not declared or imported"
        [r|
        module a (Color, g)
          data Color = Red | Green
          g :: Int -> Int
        module main (h)
          import .a hiding (Color)
          h :: Color -> Int
          h c = 1
        |]
    , accept
        "spec-mod-22-5"
        [r|
        module a (Color)
          data Color = Red | Green
        module main (h)
          import .a hiding (Red)
          h :: Color
          h = Green
        |]
    , rejectSaying
        "spec-mod-22-6"
        "Undefined term: Red"
        [r|
        module a (Color)
          data Color = Red | Green
        module main (h)
          import .a hiding (Red)
          h :: Color
          h = Red
        |]
    , rejectSaying
        "spec-mod-22-7"
        "hides typeclass methods"
        [r|
        module a (Show, g)
          class Show a where
            show :: a -> Str
          g :: Int -> Int
        module main (h)
          import .a hiding (show)
          h :: Int -> Int
          h x = g x
        |]
    , rejectSaying
        "spec-mod-22-8"
        "hides names that module"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a hiding (nope)
          h :: Int -> Int
          h x = g x
        |]
    , rejectSaying
        "spec-mod-22-9"
        "at least one item"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a hiding ()
          h :: Int -> Int
          h x = g x
        |]
    , rejectSaying
        "spec-mod-22-10"
        "hiding"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a (g) hiding (f)
          h :: Int -> Int
          h x = g x
        |]
    , accept
        "spec-mod-22-11"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a as A hiding (f)
          h :: Int -> Int
          h x = A.g x
        |]
    , rejectSaying
        "spec-mod-22-12"
        "Undefined term: A.f"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module main (h)
          import .a as A hiding (f)
          h :: Int -> Int
          h x = A.f x
        |]
    , rejectSaying
        "spec-mod-22-13"
        "not declared or imported"
        [r|
        module a (Show)
          class Show a where
            show :: a -> Str
        module main (h)
          import .a hiding (Show)
          instance Show Int where
            show x = "i"
          h :: Int -> Str
          h x = show x
        |]
    , accept
        "spec-mod-22-14"
        [r|
        module main (hiding)
          hiding :: Int -> Int
          hiding x = x
        |]
    , rejectSaying
        "spec-mod-22-15"
        "Undefined term: f"
        [r|
        module a (f, g)
          f :: Int -> Int
          g :: Int -> Int
        module mid (*)
          import .a hiding (f)
        module main (h)
          import .mid
          h :: Int -> Int
          h x = f x
        |]
    , rejectNaming
        "spec-mod-22-20"
        ["T"]
        []
        [r|
        module a (DNA, Boolean)
          data Boolean = T | F
          data DNA = A | C | G | T
        module main (h)
          import .a hiding (T)
          h :: Boolean
          h = T
        |]
    , accept
        "spec-mod-22-21"
        [r|
        module a (DNA, Boolean)
          data Boolean = T | F
          data DNA = A | C | G | T
        module main (h)
          import .a hiding (T)
          h :: Boolean
          h = F
        |]
    , accept
        "spec-mod-3-2"
        [r|
        module base (Color, name)
          data Color = Red | Blue
          name :: Color -> Int
          name x = 1
        module mid (*)
          import .base (Red, name)
        module main (h)
          import .mid
          h :: Int
          h = name Red
        |]
    , rejectFixture "spec-mod-3-3" False "Leaf" "mod-3-3/main.loc"
    , accept
        "spec-mod-9-1"
        [r|
        module a (X, f)
          data A = X | Y
          f :: A -> Int
          f x = 1
        module main (h)
          import .a (X, f)
          h :: Int
          h = f X
        |]
    , rejectNaming
        "spec-mod-22-22"
        ["X"]
        []
        [r|
        module a (X, Y, f)
          data A = X | Y
          f :: A -> Int
          f x = 1
        module main (h)
          import .a hiding (X)
          h :: Int
          h = f X
        |]
    , accept
        "spec-mod-22-23"
        [r|
        module a (X, Y, f)
          data A = X | Y
          f :: A -> Int
          f x = 1
        module main (h)
          import .a hiding (X)
          h :: Int
          h = f Y
        |]
    , accept
        "spec-mod-12-3"
        [r|
        module a (Boolean)
          data Boolean = T | F
        module b (DNA)
          data DNA = A | C | G | T
        module main (h, k)
          import .a
          import .b
          h :: Boolean
          h = T
          k :: DNA
          k = T
        |]
    , reject
        "spec-rec-4-1"
        [r|
        module main (g)
          record Q where
            num :: Int
            den :: Int
          class Same a where
            same :: a -> a -> Bool
          instance Same Q where
            same a b = True
          g :: Int -> Bool
          g n = same {num = n, den = 2} {num = n, den = 4}
        |]
    , accept
        "spec-rec-4-2"
        [r|
        module main (g)
          record Q where
            num :: Int
            den :: Int
          class Same a where
            same :: a -> a -> Bool
          instance Same Q where
            same a b = True
          g :: Int -> Bool
          g n = same ({num = n, den = 2} :: Q) {num = n, den = 4}
        |]
    ]
