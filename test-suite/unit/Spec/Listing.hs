{-# LANGUAGE OverloadedStrings #-}

module Spec.Listing
  ( listingTests
  ) where

import qualified Data.Text as T
import Morloc.Frontend.Namespace
import Morloc.Listing (Entry (..), Interface (..), moduleInterface)
import qualified Morloc.Monad as MM
import qualified System.Directory as SD
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Spec.Common (emptyConfig)

-- | The interface of a fixture package.
fixtureInterface :: FilePath -> IO Interface
fixtureInterface rel = do
  root <- SD.makeAbsolute "test-suite/fixtures/modules"
  config <- emptyConfig
  ((x, _), _) <-
    MM.runMorlocMonad Nothing 0 config {configLibrary = root <> "/state/library", configState = root <> "/state"} defaultValue
      (moduleInterface (root <> "/" <> rel))
  either (assertFailure . ("interface failed: " <>) . show) return x

rows :: Interface -> [(T.Text, T.Text, T.Text)]
rows i = [(entryKind e, entryName e, entryDecl e) | e <- ifaceEntries i, entryRow e]

-- | Passes when the listed rows are exactly @expected@, in order.
rowsAre :: String -> FilePath -> [(T.Text, T.Text, T.Text)] -> TestTree
rowsAre name rel expected =
  testCase name $ do
    i <- fixtureInterface rel
    let got = rows i
    assertBool ("rows:\n" <> unlines (map show got)) (got == expected)

-- | Passes when the entry of the given kind and name satisfies @check@.
entryWhere :: String -> FilePath -> (T.Text, T.Text) -> (Interface -> Entry -> Assertion) -> TestTree
entryWhere name rel (kind, n) check =
  testCase name $ do
    i <- fixtureInterface rel
    case [e | e <- ifaceEntries i, entryRow e, entryKind e == kind, entryName e == n] of
      [e] -> check i e
      es -> assertFailure ("expected one " <> show (kind, n) <> " entry, found " <> show (length es))

declIs :: T.Text -> Interface -> Entry -> Assertion
declIs d _ e = entryDecl e @?= d

pageIs :: Maybe T.Text -> Interface -> Entry -> Assertion
pageIs d _ e = entryPage e @?= d

docIs :: [T.Text] -> Interface -> Entry -> Assertion
docIs d _ e = entryDoc e @?= d

pkg :: FilePath
pkg = "list/main.loc"

listingTests :: TestTree
listingTests =
  testGroup
    "Listing"
    [ rowsAre "spec-list-14-1" pkg
        [ ("fixity", "<+>", "infixl 6 (<+>)")
        , ("effect", "IO", "effect IO")
        , ("class", "Size", "class Size a")
        , ("method", "size", "class Size a: size :: a -> Int")
        , ("method", "<+>", "class Size a: (<+>) :: a -> a -> a")
        , ("method", "pairSize", "class Size a: pairSize :: Size b => a -> b -> Int")
        , ("instance", "Size", "instance Size Int")
        , ("type", "Shape", "data Shape = Circle Real | Square Real")
        , ("constructor", "Circle", "data Shape: Circle :: Real -> Shape")
        , ("constructor", "Square", "data Shape: Square :: Real -> Shape")
        , ("type", "Pair", "record Pair a {first :: a, second :: ?Int}")
        , ("source", "bump", "source py from \"f.py\" (\"bump_it\" as bump)")
        , ("source", "<.>", "source py from \"f.py\" (\"dot\" as (<.>))")
        , ("source", "shared", "source py from \"f.py\" (\"share\" as shared)")
        , ("term", "bump", "bump :: Int -> <IO> Int")
        , ("term", "total", "total :: Size a => [a] -> Int")
        , ("term", "outer", "outer :: Int")
        , ("term", "simple", "simple")
        , ("term", "signed", "signed :: Int")
        , ("fixity", "<.>", "infixl 5 (<.>)")
        , ("class", "Tally", "class Tally a")
        , ("method", "tally", "class Tally a: tally :: a -> Int")
        , ("method", "weigh", "class Tally a: weigh :: a -> Real")
        , ("instance", "Tally", "instance Tally Shade")
        , ("constructor", "Dark", "data Shade: Dark :: Shade")
        , ("term", "<.>", "(<.>) :: Int -> Int -> Int")
        , ("term", "borrowed", "borrowed :: Int")
        , ("term", "shared", "shared :: Int -> Int")
        ]
    , entryWhere "spec-list-4-1" pkg ("term", "total") (declIs "total :: Size a => [a] -> Int")
    , entryWhere "spec-list-6-1" pkg ("method", "<+>") (declIs "class Size a: (<+>) :: a -> a -> a")
    , entryWhere "spec-list-8-1" pkg ("type", "Pair") (declIs "record Pair a {first :: a, second :: ?Int}")
    , entryWhere "spec-list-9-1" pkg ("type", "Shape") (declIs "data Shape = Circle Real | Square Real")
    , entryWhere "spec-list-10-1" pkg ("instance", "Size") (declIs "instance Size Int")
    , entryWhere "spec-list-5-1" pkg ("term", "simple") (declIs "simple")
    , entryWhere "spec-list-11-1" pkg ("term", "outer") $ \_ e -> do
        entryDecl e @?= "outer :: Int"
        assertBool ("declared in " <> T.unpack (entryModule e)) ("sub" `T.isSuffixOf` entryModule e)
    , testCase "spec-list-11-2" $ do
        i <- fixtureInterface pkg
        let names = [entryName e | e <- ifaceEntries i, entryRow e]
        mapM_ (\n -> assertBool (T.unpack n <> " is listed") (n `notElem` names)) ["inner", "unused", "hidden"]
    , entryWhere "spec-list-12-1" pkg ("term", "total") (docIs ["Sum the sizes", "A detail line that the summary leaves out."])
    , entryWhere "spec-list-15-1" pkg ("term", "total") $ \_ e ->
        entryCode e @?= ["--' Sum the sizes", "--'", "--' A detail line that the summary leaves out.", "total :: Size a => [a] -> Int"]
    , entryWhere "spec-list-12-2" pkg ("term", "outer") (docIs ["The inner value"])
    , entryWhere "spec-list-12-3" pkg ("class", "Size") (docIs ["Measures of size"])
    , entryWhere "spec-list-12-4" pkg ("instance", "Size") (docIs ["Sizes of integers"])
    , entryWhere "spec-list-12-6" pkg ("term", "simple") (docIs ["The plain value"])
    , entryWhere "spec-list-12-7" pkg ("term", "signed") (docIs ["Defined here"])
    , testCase "spec-list-12-5" $ do
        i <- fixtureInterface pkg
        ifaceDoc i @?= ["A small package for listing"]
    , entryWhere "spec-list-15-3" pkg ("term", "simple") $ \i e -> do
        let defs = [d | d <- ifaceEntries i, entryKind d == "definition", entryTarget d == entryTarget e]
        assertBool "the term has a target" (entryTarget e /= Nothing)
        map entryName defs @?= ["plain"]
    , entryWhere "spec-list-15-4" pkg ("method", "weigh") $ \_ e -> do
        entryCode e @?= ["--' Weigh one", "weigh", "  :: a -> Real"]
        assertBool ("line " <> show (entryLine e)) (entryLine e /= Nothing && entryLine e > Just 10)
    , entryWhere "spec-list-11-3" pkg ("constructor", "Dark") (declIs "data Shade: Dark :: Shade")
    , entryWhere "spec-list-15-5" pkg ("class", "Size") $ \_ e ->
        entryCode e @?= ["--' Measures of size", "class Size a where", "  size :: a -> Int", "  (<+>) :: a -> a -> a", "  pairSize :: Size b => a -> b -> Int"]
    , entryWhere "spec-list-15-6" pkg ("instance", "Size") $ \_ e ->
        entryCode e @?= ["--' Sizes of integers", "instance Size Int where", "  size x = x", "  (<+>) x y = x", "  pairSize x y = 0"]
    , entryWhere "spec-list-25-1" pkg ("method", "size") (pageIs (Just "size :: Size a => a -> Int"))
    , entryWhere "spec-list-25-2" pkg ("method", "pairSize") (pageIs (Just "pairSize :: (Size a, Size b) => a -> b -> Int"))
    , testCase "spec-list-22-2" $ do
        i <- fixtureInterface pkg
        let page k n = [entryPage e | e <- ifaceEntries i, entryRow e, entryKind e == k, entryName e == n]
        page "term" "total" @?= [Just "total :: Size a => [a] -> Int"]
        page "class" "Size" @?= [Nothing]
        page "instance" "Size" @?= [Nothing]
        page "constructor" "Circle" @?= [Nothing]
        page "fixity" "<+>" @?= [Nothing]
        page "source" "bump" @?= [Nothing]
        page "effect" "IO" @?= [Nothing]
    , entryWhere "spec-list-27-1" pkg ("type", "Pair") (pageIs (Just "record Pair a"))
    , entryWhere "spec-list-27-2" pkg ("type", "Shape") (pageIs (Just "data Shape = Circle Real | Square Real"))
    , entryWhere "spec-list-15-7" pkg ("type", "Pair") $ \_ e ->
        entryParts e @?= [("first", "a", "The first part"), ("second", "?Int", "")]
    , entryWhere "spec-list-15-8" pkg ("type", "Shape") $ \_ e ->
        entryParts e @?= [("Circle", "Real", ""), ("Square", "Real", "")]
    , testCase "spec-list-26-2" $ do
        i <- fixtureInterface pkg
        let origin k n = [entryOrigin e | e <- ifaceEntries i, entryRow e, entryKind e == k, entryName e == n]
        origin "term" "total" @?= ["declared"]
        origin "instance" "Size" @?= ["declared"]
        origin "source" "bump" @?= ["declared"]
        origin "term" "outer" @?= ["declared"]
        origin "method" "tally" @?= ["declared"]
        origin "term" "borrowed" @?= ["imported"]
        origin "term" "shared" @?= ["implemented"]
    , entryWhere "spec-list-18-1" pkg ("source", "bump") $ \_ e -> do
        entryForeign e @?= Just "bump_it"
        assertBool "path is absolute and names f.py" (maybe False (\p -> take 1 p == "/" && "list/f.py" `T.isSuffixOf` T.pack p) (entryPath e))
    ]
