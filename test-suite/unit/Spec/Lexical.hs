{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Spec.Lexical
  ( lexTests
  ) where

import qualified Data.Text as T
import Data.List (isInfixOf)
import Data.Word (Word8)
import Morloc.Frontend.Lexer (lexMorlocUnlaid)
import Morloc.Frontend.Token (Located (..), Token (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Text.RawString.QQ
import Spec.Common

lexTests :: TestTree
lexTests =
  testGroup
    "LEX"
    [ hashEscapeTests
    , accept
        "spec-lit-5-2"
        [r|
        module main (a, b, c)
        a :: Str
        a = "it\'s \"quoted\""
        b :: Str
        b = '''it\'s'''
        c :: Str
        c = """say \"hi\" and \'bye\'"""
        |]
    , reject
        "spec-lit-5-1"
        [r|
        module main (g)
        g :: Str
        g = "x""
        |]
    , accept
        "spec-lex-4-1"
        [r|
        module main (a, b, c, d, e)
        effect IO
        record R where
          on :: Bool
          n :: Int
        a :: Int -> <IO> R
        a x = do
          {on = True, n = x}
        b :: Int -> <IO> R
        b x = do {on = False, n = x}
        c :: Bool -> <IO> R
        c t = do
          ? t = do
              {on = False, n = 0}
          : do
              {on = True, n = 1}
        d :: Int -> <IO> Int
        d x = do { let y = x; y }
        e :: Int -> <IO> R
        e x = do { let y = x; {on = True, n = y} }
        |]
    , reject
        "spec-lex-4-2"
        [r|
        module main (d)
        effect IO
        d :: Int -> <IO> Int
        d x = do { y = x; y }
        |]
    , accept
        "spec-lex-4-3"
        [r|
        module main (a, b, c, d, e, f, g, h)
        effect IO
        record R where
          on :: Bool
          n :: Int
        source Py from "f.py" ("bump")
        bump :: Int -> <IO> Int
        a :: Int -> (<IO> Int, Int)
        a x = (do bump x, 1)
        b :: Bool -> <IO> Int
        b t = ? t = do bump 0 : do bump 1
        c :: Int -> <IO> Int
        c x = do { k <- bump x; r <- do bump k; r }
        d :: Int -> <IO> Int
        d x = do bump y where y = x
        e :: Int -> (<IO> R, Int)
        e x = (do {on = True, n = x}, 1)
        f :: Int -> <IO> Int
        f y = let a = do bump y in a
        g :: Bool -> Bool -> <IO> Int
        g s t = ? s = do bump 0 ? t = bump 1 : bump 2
        data T = A | B
        h :: T -> <IO> Int
        h | A = do bump 0 | B = bump 1
        |]
    , accept
        "spec-lex-4-4"
        [r|
        module main (a, b)
        effect IO
        record R where
          on :: Bool
          n :: Int
        source Py from "f.py" ("bump")
        bump :: Int -> <IO> Int
        effect Err
        bumpE :: Int -> <IO, Err> Int
        a :: Int -> <IO, Err> Int
        a x = (do bumpE x :: <IO, Err> Int)
        b :: Bool -> Int -> <IO> Int
        b t x = do
          ? t = do bump x
          : bump 0
        |]
    , accept
        "spec-lex-4-6"
        [r|
        effect IO
        source Py from "f.py" ("bump")
        bump :: Int -> <IO> Int
        (do bump 1, 2)
        |]
    , rejectNaming
        "spec-lex-4-5"
        ["unexpected", "further"]
        []
        [r|
        module main (a)
        effect IO
        record R where
          on :: Bool
          n :: Int
        source Py from "f.py" ("bump")
        bump :: Int -> <IO> Int
        a :: Int -> (<IO> Int, Int)
        a x = (do bump x, , 1)
        |]
    , rejectNaming
        "spec-lex-4-7"
        ["reserved"]
        ["further"]
        [r|
        module main (f)
        firstStr :: [Str] -> Str
        --' Count
        --'
        --' @render -r/--raw=firstStr
        f :: Int -> [Str]
        f n = []
        |]
    , rejectNaming
        "spec-lex-4-8"
        ["structt"]
        ["further"]
        [r|
        module main (f)
        record P where
          x :: Int
        record Cpp => P = structt
        f :: Int -> Int
        f x = x
        |]
    , accept
        "spec-src-2-1"
        [r|
        module main (f)
        source Py from "f.py" where
          --' @name plus
          add
        add :: Int -> Int
        f :: Int -> Int
        f x = add x
        |]
    , reject
        "spec-src-2-2"
        [r|
        module main (f)
        source Py from "f.py"
          ( "minus"
          --' @name plus
          , "minus" as add
          )
        add :: Int -> Int
        minus :: Int -> Int
        f :: Int -> Int
        f x = add (minus x)
        |]
    , reject
        "spec-src-2-3"
        [r|
        module main (f)
        source Py from "f.py" where
          --' @name plus
          `and`
        f :: Int -> Int
        f x = x
        |]
    , rejectNaming
        "spec-doc-8-1"
        ["tab", "docstring"]
        []
        (docTabSource "\t")
    , accept
        "spec-doc-8-2"
        (docTabSource " ")
    , accept
        "spec-doc-1-2"
        [r|
        module main (f)
        source Py from "f.py"
          ( "h"
          --' Add two
          , "g"
          )
        g :: Int -> Int
        h :: Int -> Int
        f :: Int -> Int
        f x = g (h x)
        |]
    , reject
        "spec-doc-1-3"
        [r|
        module main (f)
        source Py from "f.py"
          ( "h"
          --' Add two
          ,
          --' Add three
          "g"
          )
        g :: Int -> Int
        h :: Int -> Int
        f :: Int -> Int
        f x = g (h x)
        |]
    , rejectSaying
        "spec-lex-7-1"
        "read a field with"
        [r|
        module main (f)
        f :: Int -> Int
        f x = x.y
        |]
    , rejectSaying
        "spec-lex-7-2"
        "read a field with"
        [r|
        module main (f)
        f :: (Int, Int) -> Int
        f x = x.0
        |]
    , rejectSaying
        "spec-lex-7-3"
        "read a field with"
        [r|
        module main (f)
        record R where
          a :: Int
        g :: Int -> R
        f :: Int -> Int
        f x = (g x).a
        |]
    , rejectSaying
        "spec-lex-7-4"
        "read a field with"
        [r|
        module main (f)
        f :: [Int] -> Int
        f xs = xs.[0]
        |]
    , accept
        "spec-lex-7-5"
        [r|
        module main (f, g)
        f :: (Int, [Int]) -> Int
        f t = .1.[0] t
        g :: (Int, (Int, Int)) -> (Int, Int)
        g t = .(.0, .1.1) t
        |]
    , rejectSaying
        "spec-lex-7-6"
        "names a submodule of the package 'main'"
        [r|
        module main.sub (f)
        f :: Int -> Int
        f x = x
        |]
    , rejectSaying
        "spec-lex-7-7"
        "read a field with"
        [r|
        module main (f)
        f :: [Int] -> Int
        f xs = [1, 2].0
        |]
    , charLiteralTests
    ]

-- | The tokens of a source fragment, or the lexer's refusal.
tokensOf :: String -> Either String [Token]
tokensOf src = case lexMorlocUnlaid "t.loc" (T.pack src) of
  Left e -> Left (show e)
  Right (ts, _, _) -> Right (map locToken ts)

-- | The character literals a fragment lexes to.
charsOf :: String -> Either String [Word8]
charsOf src = (\ts -> [b | TokChar b <- ts]) <$> tokensOf src

-- | What the string tokens of a fragment hold, in order.
textsOf :: String -> Either String [T.Text]
textsOf src = (\ts -> [t | Just t <- map text ts]) <$> tokensOf src
  where
    text = \case
      TokString t -> Just t
      TokStringStart t -> Just t
      TokStringMid t -> Just t
      TokStringEnd t -> Just t
      _ -> Nothing

hashEscapeTests :: TestTree
hashEscapeTests =
  testCase "spec-lit-5-3" $ do
    textsOf "\"a \\#{b} c\"" @?= Right ["a #{b} c"]
    textsOf "\"\\# # #x \\\\\"" @?= Right ["# # #x \\"]
    textsOf "\"\\#{#{x}\\#{y}\"" @?= Right ["#{", "#{y}"]
    textsOf "\"\"\"\n  \\#{b}\n    c #{x}\n  \"\"\"" @?= Right ["#{b}\n  c ", ""]
    either (const (return ())) (assertFailure . show) (textsOf "\"\\q\"")

charLiteralTests :: TestTree
charLiteralTests =
  testGroup
    "LIT-7"
    [ testCase "spec-lit-7-1" $
        mapM_
          (\(src, b) -> charsOf src @?= Right [b])
          [ ("'A'", 65), ("'\\x41'", 65), ("'\\xff'", 255), ("'\\0'", 0), ("'\\''", 39)
          , ("'\\\\'", 92), ("'\\n'", 10), ("'\\r'", 13), ("'\\t'", 9), ("'\233'", 233), ("'\"'", 34)
          ]
    , testCase "spec-lit-7-2" $ do
        mapM_
          (\src -> either (const (return ())) (\ts -> assertFailure (src <> " lexed as " <> show ts)) (tokensOf src))
          ["'\20013'", "'AB'", "''", "'\\x4'", "'\\q'", "'\n'", "'a'b", "'12'", "c = '\\x41"]
        mapM_
          (\(src, why) -> case tokensOf src of
              Left e -> assertBool (src <> ": " <> e) (why `isInfixOf` e)
              Right ts -> assertFailure (src <> " lexed as " <> show ts))
          [ ("'\\q'", "escape is one of")
          , ("'\\x4'", "escape is one of")
          , ("'\\x41B'", "holds one character")
          , ("'\\nA'", "holds one character")
          , ("c = '\\x41", "missing its closing quote")
          , ("'AB'", "holds one character")
          ]
    , testCase "spec-lit-7-3" $ do
        filter isTick <$> tokensOf "['z]" @?= Right [TokTickName "z"]
        any isStr <$> tokensOf "s = '''x'''" @?= Right True
        tokensOf "x' = 'A'" @?= Right [TokLowerName "x'", TokEquals, TokChar 65, TokEOF]
        charsOf "f 'a' 'b'" @?= Right [97, 98]
    , testCase "spec-lex-2-1" $
        mapM_
          (\src -> either (const (return ())) (\ts -> assertFailure (src <> " lexed as " <> show ts)) (tokensOf src))
          ["['a'b]", "['ab']"]
    ]
  where
    isTick TokTickName{} = True
    isTick _ = False
    isStr TokString{} = True
    isStr _ = False

-- | A program whose docstring holds the given separator between two words.
docTabSource :: T.Text -> T.Text
docTabSource sep =
  "module main (f)\n--' Add" <> sep <> "one\nf :: Int -> Int\nf x = x\n"
