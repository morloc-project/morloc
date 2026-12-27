{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Lexer
Description : Hand-written lexer for Morloc with layout token insertion
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Tokenizes morloc source code and inserts virtual layout tokens
({, }, ;) for indentation-sensitive blocks (module bodies, where clauses,
class/instance bodies, do-blocks).
-}
module Morloc.Frontend.Lexer
  ( lexMorloc
  , lexMorlocUnlaid
  , lexMorlocUnlaidFrom
  , insertLayoutWith
  , LexError (..)
  , showLexError
  ) where

import Morloc.Data.Zip (mapIndexed, zipSame)
import Data.Char (digitToInt, isAlpha, isAlphaNum, isDigit, isHexDigit, isLower, isOctDigit, isUpper, ord)
import Data.List (find)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Word (Word8)
import qualified Data.Text as T
import Morloc.Frontend.Token

data LexError = LexError !Pos !String
  deriving (Show, Eq)

showLexError :: LexError -> String
showLexError (LexError pos msg) =
  posFile pos ++ ":" ++ show (posLine pos) ++ ":" ++ show (posCol pos) ++ ": " ++ msg

{- | Lex morloc source code into a token stream with layout tokens inserted,
plus a map from positions to associated docstring lines, and a list of
group annotation tokens (for command group support in export lists).
-}
lexMorloc :: String -> Text -> Either LexError ([Located], Map.Map Pos [Text], [Located])
lexMorloc filename input = do
  (filtered, docMap, groupToks) <- lexMorlocUnlaid filename input
  return (insertLayout filtered, docMap, groupToks)

-- | As 'lexMorloc', before layout: the tokens 'insertLayoutWith' lays out.
lexMorlocUnlaid :: String -> Text -> Either LexError ([Located], Map.Map Pos [Text], [Located])
lexMorlocUnlaid filename = lexMorlocUnlaidFrom (startPos filename) filename

-- | As 'lexMorlocUnlaid', with the first character at the given position.
lexMorlocUnlaidFrom :: Pos -> String -> Text -> Either LexError ([Located], Map.Map Pos [Text], [Located])
lexMorlocUnlaidFrom start filename input = do
  rawTokens <- lexRaw filename (T.unpack input) start
  let rawTokens' = distinguishGetterDots rawTokens
  _ <- rejectChainAfterGroupAccessor rawTokens'
  _ <- rejectGluedDots rawTokens'
  let (docMap, groupToks, filtered) = extractDocstrings rawTokens'
  return (filtered, docMap, groupToks)

-- | Reject the sequence `.(...).<chain>` -- a group accessor with a
-- trailing chained getter. The CST's @CABGroup@ intentionally has no
-- tail slot: a group's siblings are complete accessor bodies, not
-- steps that can be extended by an outer chain. Without this check
-- @.(.a, .b).0 x@ silently reparses as a two-argument setter
-- application (`AppE (.(.a,.b)) [.0, x]`), producing an inscrutable
-- type error at codegen. Reject it up front with a clear syntactic
-- error at the chain dot's position.
rejectChainAfterGroupAccessor :: [Located] -> Either LexError ()
rejectChainAfterGroupAccessor = go []
  where
    -- Stack tracks open parens. Each entry is True if the '(' opened
    -- a group accessor (i.e. was preceded by a getter-dot -- either
    -- TokGetterDot for a whitespace-preceded outer group, or
    -- TokGetterDotChain for a group nested directly after another
    -- accessor step, like the inner '.(' in '.(.(.a, .b), .c)').
    -- Only group-closing ')' forbids a trailing chain-dot; ordinary
    -- parens do not.
    go :: [Bool] -> [Located] -> Either LexError ()
    go _ [] = Right ()
    -- Group opener: '.(' or chained '.(' -- consume both tokens, push True.
    go stk (Located _ dotTok _
              : Located _ TokLParen _
              : rest)
      | isGetterDot dotTok = go (True : stk) rest
    -- Ordinary '(' with no preceding getter-dot.
    go stk (Located _ TokLParen _ : rest) = go (False : stk) rest
    -- ')' closes the innermost paren. If it closed a group and a
    -- chained getter dot follows immediately, reject.
    go (True : _) (Located _ TokRParen _
                    : Located dotPos TokGetterDotChain _
                    : _) =
      Left (LexError dotPos
        "chained getter is not allowed after a group accessor \
        \'.(...)': the group has no tail slot, so patterns like \
        \'.(.a,.b).0' are ambiguous. Reorder as '.(.a.0, .b.0)' \
        \or bind the intermediate value with 'let'.")
    go (_ : stk) (Located _ TokRParen _ : rest) = go stk rest
    -- Stray ')' -- let the parser produce its own diagnostic.
    go [] (Located _ TokRParen _ : rest) = go [] rest
    go stk (_ : rest) = go stk rest

    isGetterDot :: Token -> Bool
    isGetterDot TokGetterDot      = True
    isGetterDot TokGetterDotChain = True
    isGetterDot _                 = False

-- | Reject a '.' written directly against an operand (LEX-7): after a name, a
-- literal or a closing bracket, a dot is neither a getter applied to it nor a
-- composition. Allowed: a getter step continuing an accessor (@.1.[i]@,
-- @.a.b@), a slice bracket followed by a step (@.[i].a@), and the dots of a
-- module name directly after @module@ or @import@ (@import bio/convert.test@).
rejectGluedDots :: [Located] -> Either LexError ()
rejectGluedDots = go Nothing Nothing HeaderNone False []
  where
    go :: Maybe Located -> Maybe Located -> HeaderState -> Bool -> [Bool] -> [Located] -> Either LexError ()
    go _ _ _ _ _ [] = Right ()
    go p2 p1 header closedSlice stk (cur@(Located pos t _) : rest) = do
      let glued = maybe False (\p -> tokenEnd p == pos) p1
          header' = case t of
            TokModule -> HeaderStart
            TokImport -> HeaderStart
            _ -> case header of
              HeaderStart -> HeaderIn
              HeaderIn | glued -> HeaderIn
              _ -> HeaderNone
          isDotTok = t == TokGetterDot || t == TokGetterDotChain || t == TokDot
          continuesAccessor = case (fmap locToken p2, fmap locToken p1) of
            (_, Just TokRBracket) -> closedSlice
            (Just p2t, Just p1t) -> isGetter p2t && isStep p1t
            _ -> False
      case p1 of
        Just prev
          | isDotTok
          , glued
          , header' /= HeaderIn
          , isOperandEnd (locToken prev)
          , not (isGetter t && continuesAccessor) ->
              Left (LexError pos (gluedMessage (locText prev)))
        _ -> Right ()
      let (stk', closed') = case t of
            TokLBracket -> ((maybe False (isGetter . locToken) p1) : stk, False)
            TokRBracket -> case stk of
              (b : bs) -> (bs, b)
              [] -> ([], False)
            _ -> (stk, False)
      go p1 (Just cur) header' closed' stk' rest

    isGetter :: Token -> Bool
    isGetter TokGetterDot = True
    isGetter TokGetterDotChain = True
    isGetter _ = False

    isStep :: Token -> Bool
    isStep (TokLowerName _) = True
    isStep (TokInteger _) = True
    isStep _ = False

    isOperandEnd :: Token -> Bool
    isOperandEnd tok = case tok of
      TokLowerName _ -> True
      TokUpperName _ -> True
      TokInteger _ -> True
      TokFloat _ -> True
      TokString _ -> True
      TokStringEnd _ -> True
      TokTickName _ -> True
      TokChar _ -> True
      TokBacktickName _ -> True
      TokTrue -> True
      TokFalse -> True
      TokNull -> True
      TokInf -> True
      TokNaN -> True
      TokRParen -> True
      TokRBracket -> True
      TokRBrace -> True
      _ -> False

    gluedMessage :: Text -> String
    gluedMessage prev =
      "a '.' written directly after '" <> T.unpack prev <> "' is not allowed: read a field with \
      \'.f x', compose with 'f . g' (spaced), and write a namespace capitalized \
      \('import m as M', then 'M.f')"

data HeaderState = HeaderNone | HeaderStart | HeaderIn
  deriving (Eq)

-- | Distinguish chained getter dots from standalone ones based on position.
-- A TokGetterDot that immediately follows the previous token (no whitespace)
-- becomes TokGetterDotChain, used for accessor chaining like .foo.bar.
-- A TokGetterDot preceded by whitespace stays as-is, parsed as a separate atom.
distinguishGetterDots :: [Located] -> [Located]
distinguishGetterDots [] = []
distinguishGetterDots [x] = [x]
distinguishGetterDots (prev : cur@(Located curPos TokGetterDot _) : rest)
  | tokenEnd prev == curPos
  = prev : distinguishGetterDots (cur { locToken = TokGetterDotChain } : rest)
  | otherwise = prev : distinguishGetterDots (cur : rest)
distinguishGetterDots (x : rest) = x : distinguishGetterDots rest

{- | Extract docstring and group annotation tokens. Docstrings are associated
with the position of the following non-doc token. Group annotation tokens
are returned in order for post-processing.
-}
extractDocstrings :: [Located] -> (Map.Map Pos [Text], [Located], [Located])
extractDocstrings = go [] Map.empty [] []
  where
    go _acc docMap groupToks accToks [] = (docMap, reverse groupToks, reverse accToks)
    go acc docMap groupToks accToks (Located _ (TokDocLine txt) _ : rest) =
      go (acc ++ [txt]) docMap groupToks accToks rest
    go acc docMap groupToks accToks (tok@(Located _ (TokGroupLine _) _) : rest) =
      -- Flush pending docstrings to the group annotation position, then record the group token
      let docMap' = if null acc then docMap else Map.insert (locPos tok) acc docMap
       in go [] docMap' (tok : groupToks) accToks rest
    go acc docMap groupToks accToks (tok@(Located pos _ _) : rest) =
      let docMap' = if null acc then docMap else Map.insert pos acc docMap
       in go [] docMap' groupToks (tok : accToks) rest

-- Raw lexer state
data LexState = LexState
  { lsInput :: !String -- remaining input
  , lsPos :: !Pos -- current position
  , lsTokens :: ![Located] -- accumulated tokens (reversed)
  , lsBracketStack :: ![Bool] -- per-'[' flag: True = getter-bracket (slice
                              -- context), False = list literal / type bracket
  }

-- | True directly inside a slice bracket, where every ':' is a TokColon, so
-- that @.[::-1]@ is not read as the operator @::-@. Any other delimiter
-- opened inside it restores the ordinary operator lexer.
inSliceBracket :: LexState -> Bool
inSliceBracket st = case lsBracketStack st of
  (True : _) -> True
  _ -> False

-- | Lex into raw tokens (no layout processing)
lexRaw :: String -> String -> Pos -> Either LexError [Located]
lexRaw _filename input pos0 = go (LexState input pos0 [] [])
  where
    go :: LexState -> Either LexError [Located]
    go st = case lsInput st of
      [] -> Right (reverse (Located (lsPos st) TokEOF "" : lsTokens st))
      _ -> do
        st' <- lexOne st
        go st'

-- | Lex a single token, advancing the state
lexOne :: LexState -> Either LexError LexState
lexOne st@(LexState input pos toks _) = case input of
  -- Whitespace
  '\n' : rest -> Right st {lsInput = rest, lsPos = nextLine pos}
  c : rest
    | c == ' ' || c == '\t' || c == '\r' ->
        Right st {lsInput = rest, lsPos = advanceCol pos 1}
  -- Block comments {- ... -}
  '{' : '-' : rest -> skipBlockComment (advanceCol pos 2) rest (1 :: Int)
    where
      skipBlockComment p s 0 = Right st {lsInput = s, lsPos = p}
      skipBlockComment p ('{' : '-' : s) n = skipBlockComment (advanceCol p 2) s (n + 1)
      skipBlockComment p ('-' : '}' : s) n = skipBlockComment (advanceCol p 2) s (n - 1)
      skipBlockComment p ('\n' : s) n = skipBlockComment (nextLine p) s n
      skipBlockComment p (_ : s) n = skipBlockComment (advanceCol p 1) s n
      skipBlockComment p [] _ = Left (LexError p "unterminated block comment")

  -- Group annotation comments: --* ...
  '-' : '-' : '*' : rest ->
    let (line, rest') = span (/= '\n') rest
        txt = T.pack line
        len = 3 + length line
     in Right
          st
            { lsInput = rest'
            , lsPos = advanceCol pos len
            , lsTokens = Located pos (TokGroupLine txt) (T.pack ("--*" ++ line)) : toks
            }
  -- Docstring comments: --' ...
  '-' : '-' : '\'' : rest ->
    let (line, rest') = span (/= '\n') rest
        txt = T.pack line
        len = 3 + length line
     in if '\t' `elem` line
          then Left (LexError (advanceCol pos (3 + length (takeWhile (/= '\t') line))) "a docstring may not hold a tab; use spaces")
          else Right
          st
            { lsInput = rest'
            , lsPos = advanceCol pos len
            , lsTokens = Located pos (TokDocLine txt) (T.pack ("--'" ++ line)) : toks
            }
  -- `--` at the start of a token opens a line comment; `--^` is reserved
  '-' : '-' : rest
    | not (null rest) && head rest `elem` ['\'', '^'] ->
        Left (LexError pos "unexpected docstring marker")
    | otherwise ->
        let (_, rest') = span (/= '\n') rest
         in Right st {lsInput = rest', lsPos = advanceCol pos (2 + length (takeWhile (/= '\n') rest))}
  -- Triple-quoted strings
  '\'' : '\'' : '\'' : rest -> lexStringLit pos (Quote "'''" True) rest st
  '"' : '"' : '"' : rest -> lexStringLit pos (Quote "\"\"\"" True) rest st
  -- Backtick-quoted name: `text` -- lexed as a single TokBacktickName
  -- carrying the enclosed text verbatim. Only meaningful in source-item
  -- positions (source declarations); the parser rejects it elsewhere.
  -- Rejects newlines and empty content up front for clear diagnostics.
  '`' : rest ->
    let (body, rest') = span (\c -> c /= '`' && c /= '\n') rest
     in case rest' of
          ('`' : after) ->
            if null body
              then Left (LexError pos "empty backtick-quoted name")
              else
                let name = T.pack body
                    fullTxt = "`" <> name <> "`"
                 in Right st
                      { lsInput = after
                      , lsPos = advanceCol pos (2 + length body)
                      , lsTokens = Located pos (TokBacktickName name) fullTxt : toks
                      }
          _ -> Left (LexError pos "unterminated backtick-quoted name")
  -- A character literal (LIT-7), after the triple quote and before the
  -- tick name it would otherwise begin.
  '\'' : rest
    | Just (_, _, c : _) <- charLiteral rest
    , isAlphaNum c || c == '_' || c == '\'' ->
        Left (LexError pos "a character literal holds one character")
    | Just (b, body, after) <- charLiteral rest ->
        Right st { lsInput = after, lsPos = advanceCol pos (2 + length body)
                 , lsTokens = Located pos (TokChar b) (T.pack ('\'' : body ++ "'")) : toks }
    | Just why <- charLiteralFault rest -> Left (LexError pos why)
  -- Tick-prefix type-level Str literal: 'identifier (e.g. 'x, 'col_name).
  -- The identifier is a morloc identifier without primes, so that 'AB'
  -- is a malformed character literal rather than a tick name.
  '\'' : c : rest | isAlpha c || c == '_' ->
    let (word, rest') = span (\x -> isAlphaNum x || x == '_') (c : rest)
        name = T.pack word
        len = 1 + length word
     in case rest' of
          '\'' : _ -> Left (LexError pos "a character literal holds one character")
          _ -> Right st { lsInput = rest', lsPos = advanceCol pos len
                        , lsTokens = Located pos (TokTickName name) (T.cons '\'' name) : toks }
  -- Double-quoted strings (with interpolation support)
  '"' : rest -> lexStringLit pos (Quote "\"" False) rest st
  -- Numbers: try hex, octal, binary first, then decimal/float
  '0' : 'x' : rest -> lexHexNumber pos rest st
  '0' : 'X' : rest -> lexHexNumber pos rest st
  '0' : 'o' : rest -> lexOctalNumber pos rest st
  '0' : 'O' : rest -> lexOctalNumber pos rest st
  '0' : 'b' : rest -> lexBinaryNumber pos rest st
  '0' : 'B' : rest -> lexBinaryNumber pos rest st
  c : _ | isDigit c -> lexDecNumber pos input st
  -- Delimiters, each pushed on lsBracketStack ('inSliceBracket')
  '(' : rest ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokLParen "(" : toks
        , lsBracketStack = False : lsBracketStack st
        }
  ')' : rest ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokRParen ")" : toks
        , lsBracketStack = drop 1 (lsBracketStack st)
        }
  '[' : rest ->
    -- A '[' immediately following a getter-dot opens a slice bracket. Any
    -- other '[' is a list literal or type bracket and shields like '('.
    let isSlice = case prevSignificantToken toks of
          Just (TokGetterDot, _) -> True
          Just (TokGetterDotChain, _) -> True
          _ -> False
     in Right
          st
            { lsInput = rest
            , lsPos = advanceCol pos 1
            , lsTokens = Located pos TokLBracket "[" : toks
            , lsBracketStack = isSlice : lsBracketStack st
            }
  ']' : rest ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokRBracket "]" : toks
        , lsBracketStack = drop 1 (lsBracketStack st)
        }
  '{' : rest ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokLBrace "{" : toks
        , lsBracketStack = False : lsBracketStack st
        }
  '}' : rest ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokRBrace "}" : toks
        , lsBracketStack = drop 1 (lsBracketStack st)
        }
  ',' : rest -> emit1 TokComma "," rest
  ';' : rest -> emit1 TokSemicolon ";" rest
  -- Underscore: standalone '_' is a hole, '_var' is an identifier
  '_' : c : rest
    | isAlphaNum c || c == '\'' || c == '_' ->
        -- identifier starting with underscore (e.g., _do_5)
        lexIdent pos ('_' : c : rest) st
  '_' : rest ->
    emit1 TokUnderscore "_" rest
  -- Backslash (lambda)
  '\\' : rest -> emit1 TokBackslash "\\" rest
  -- Dot: TokGetterDot when immediately followed by lowercase letter, digit, or '(' (getter/setter),
  -- TokDot otherwise (composition operator, module separator).
  -- When followed by an operator char (e.g., '..' or '.='), falls through to the operator lexer.
  -- When followed by a digit, emit both TokGetterDot and TokInteger to prevent float parsing
  -- (e.g., .1.2 should be getter .1 then getter .2, not getter then float 1.2)
  '.' : c : rest
    | isDigit c ->
        let (digits, rest') = span isDigit (c : rest)
            val = read digits :: Integer
            dotPos = pos
            numPos = advanceCol pos 1
         in Right
              st
                { lsInput = rest'
                , lsPos = advanceCol numPos (length digits)
                , lsTokens =
                    Located numPos (TokInteger val) (T.pack digits)
                      : Located dotPos TokGetterDot "."
                      : toks
                }
  '.' : c : rest
    | isLower c || c == '(' || c == '[' ->
        emit1 TokGetterDot "." (c : rest)
  '.' : c : rest
    | not (isOperatorChar c) ->
        emit1 TokDot "." (c : rest)
  '.' : [] ->
    emit1 TokDot "." []
  -- Bang -- special: ! is the eval-sugar prefix, !! is a chained double eval
  -- But !!! or != etc. are user-defined operators (fall through to operator lexer)
  '!' : '!' : c : rest
    | not (isOperatorChar c) ->
        Right
          st
            { lsInput = c : rest
            , lsPos = advanceCol pos 2
            , lsTokens =
                Located (advanceCol pos 1) TokBang "!"
                  : Located pos TokBang "!"
                  : toks
            }
  '!' : '!' : [] ->
    Right
      st
        { lsInput = []
        , lsPos = advanceCol pos 2
        , lsTokens =
            Located (advanceCol pos 1) TokBang "!"
              : Located pos TokBang "!"
              : toks
        }
  '!' : c : rest
    | not (isOperatorChar c) ->
        emit1 TokBang "!" (c : rest)
  '!' : [] ->
    emit1 TokBang "!" []
  -- Question mark -- standalone ? is guard token, multi-char like ?= are operators
  '?' : c : rest
    | not (isOperatorChar c) ->
        emit1 TokQuestion "?" (c : rest)
  '?' : [] ->
    emit1 TokQuestion "?" []
  -- Pragmas: %inline
  '%' : 'i' : 'n' : 'l' : 'i' : 'n' : 'e' : rest
    | null rest || not (isAlphaNum (head rest) || head rest == '_' || head rest == '\'') ->
        Right st { lsInput = rest, lsPos = advanceCol pos 7
                 , lsTokens = Located pos TokPragmaInline "%inline" : toks }
  -- '@' glued to the end of an operand is an as-pattern: `x@lst` is x, @, lst
  '@' : rest | isAsPatPosition pos toks ->
    emit1 TokAt "@" rest
  -- Intrinsics: @name (@ followed by lowercase letter, at token-start
  -- position: preceded by whitespace or a non-operand-finishing token).
  '@' : c : rest | isLower c ->
    let (word, rest') = span (\x -> isAlphaNum x || x == '\'' || x == '_') (c : rest)
        name = T.pack word
        len = 1 + length word
     in Right st { lsInput = rest', lsPos = advanceCol pos len
                 , lsTokens = Located pos (TokIntrinsic name) (T.cons '@' name) : toks }
  -- Negative numeric literal: '-' then a digit, unless glued to the end of
  -- an operand (`f-1` subtracts, `f -1` applies)
  '-' : c : rest
    | isDigit c, isUnaryDashPosition pos toks ->
        lexNegativeNumber pos (c : rest) st
  -- `-Inf` and `-NaN` in the same position are literals too; NaN has no sign
  '-' : 'I' : 'n' : 'f' : rest
    | isUnaryDashPosition pos toks
    , not (isIdentBodyChar rest) ->
        Right st
          { lsInput = rest
          , lsPos = advanceCol pos 4
          , lsTokens = Located pos TokNegInf "-Inf" : toks
          }
  '-' : 'N' : 'a' : 'N' : rest
    | isUnaryDashPosition pos toks
    , not (isIdentBodyChar rest) ->
        Right st
          { lsInput = rest
          , lsPos = advanceCol pos 4
          , lsTokens = Located pos TokNaN "-NaN" : toks
          }
  -- 'inSliceBracket'
  ':' : rest | inSliceBracket st ->
    Right
      st
        { lsInput = rest
        , lsPos = advanceCol pos 1
        , lsTokens = Located pos TokColon ":" : toks
        }
  -- Operators and reserved operator sequences
  c : rest | isOperatorChar c -> lexOperator pos (c : rest) st
  -- Identifiers and keywords
  c : rest | isAlpha c -> lexIdent pos (c : rest) st

  -- Unknown character
  c : _ -> Left (LexError pos ("unexpected character: " ++ show c))
  [] -> Right st -- handled by go
  where
    emit1 tok txt rest =
      Right
        st
          { lsInput = rest
          , lsPos = advanceCol pos (T.length txt)
          , lsTokens = Located pos tok txt : toks
          }

-- | Lex an identifier or keyword. The first character may be a letter or underscore.
-- An uppercase name immediately followed by '.' and a letter or an operator
-- character (no space) is a namespace qualifier (MOD-19): `M.f` and `M.Red`
-- get a TokNsDot between the names, and `M.<>` is one operator token. The
-- dot after any other name is lexed on its own and checked by
-- 'rejectGluedDots'.
lexIdent :: Pos -> String -> LexState -> Either LexError LexState
lexIdent pos input st =
  let (word, rest) = spanIdent input
      txt = T.pack word
      tok = classifyWord txt
      len = length word
   in case (tok, rest) of
        (TokUpperName _, '.' : c : rest')
          | isOperatorChar c && c /= '.' ->
              let (op, rest'') = span isOperatorChar (c : rest')
                  qtxt = txt <> "." <> T.pack op
               in Right st
                    { lsInput = rest''
                    , lsPos = advanceCol pos (len + 1 + length op)
                    , lsTokens = Located pos (TokOperator qtxt) qtxt : lsTokens st
                    }
        (TokUpperName _, '.' : c : rest')
          | isAlpha c ->
              let dotPos = advanceCol pos len
               in Right st
                    { lsInput = c : rest'
                    , lsPos = advanceCol dotPos 1
                    , lsTokens = Located dotPos TokNsDot "."
                                   : Located pos tok txt
                                   : lsTokens st
                    }
        _ -> Right
              st
                { lsInput = rest
                , lsPos = advanceCol pos len
                , lsTokens = Located pos tok txt : lsTokens st
                }

spanIdent :: String -> (String, String)
spanIdent [] = ([], [])
spanIdent (c : cs)
  | isAlpha c || c == '_' =
      let (rest, remaining) = span (\x -> isAlphaNum x || x == '\'' || x == '_') cs
       in (c : rest, remaining)
  | otherwise = ([], c : cs)

{- | Module component: lowercase start, may contain dashes
We handle dashes in module names in the parser by combining tokens.
The lexer just produces normal identifiers.
-}
classifyWord :: Text -> Token
classifyWord "module" = TokModule
classifyWord "import" = TokImport
classifyWord "export" = TokExport
classifyWord "source" = TokSource
classifyWord "from" = TokFrom
classifyWord "where" = TokWhere
classifyWord "as" = TokAs
classifyWord "True" = TokTrue
classifyWord "False" = TokFalse
classifyWord "type" = TokType
classifyWord "newtype" = TokNewtype
classifyWord "deriving" = TokDeriving
classifyWord "data" = TokData
classifyWord "record" = TokRecord
classifyWord "object" = TokObject
classifyWord "class" = TokClass
classifyWord "instance" = TokInstance
classifyWord "effect" = TokEffect
classifyWord "escapable" = TokEscapable
classifyWord "infixl" = TokInfixl
classifyWord "infixr" = TokInfixr
classifyWord "infix" = TokInfix
classifyWord "match" = TokMatch
classifyWord "let" = TokLet
classifyWord "in" = TokIn
classifyWord "do" = TokDo
classifyWord "Null" = TokNull
classifyWord "Inf" = TokInf
classifyWord "NaN" = TokNaN
classifyWord t
  | isUpper (T.head t) = TokUpperName t
  | otherwise = TokLowerName t

-- | Lex an operator
lexOperator :: Pos -> String -> LexState -> Either LexError LexState
lexOperator pos input st =
  let (opStr, rest) = span isOperatorChar input
      txt = T.pack opStr
      tok = classifyOp txt
      len = length opStr
   in Right
        st
          { lsInput = rest
          , lsPos = advanceCol pos len
          , lsTokens = Located pos tok txt : lsTokens st
          }

classifyOp :: Text -> Token
classifyOp "::" = TokDColon
classifyOp "->" = TokArrow
classifyOp "=>" = TokFatArrow
classifyOp "<-" = TokBind
classifyOp "=" = TokEquals
classifyOp ":" = TokColon
classifyOp "*" = TokStar
classifyOp "-" = TokMinus
classifyOp "|" = TokPipe
classifyOp "<" = TokLAngle
classifyOp ">" = TokRAngle
classifyOp t = TokOperator t

isOperatorChar :: Char -> Bool
isOperatorChar c = c `elem` (":!$%&*+./<=>?@\\^|-~#" :: String)

-- | A string literal's closing delimiter: @"@, @"""@ or @'''@.
data Quote = Quote
  { quoteText :: String
  , quoteMultiline :: Bool
  }

-- | A literal segment between holes: its position and source text.
data Segment = Segment Pos String

-- | Lex a string literal after its opening delimiter. Segments are kept as
-- source text, escapes validated but not decoded; each @#{...}@ hole is
-- lexed as tokens until the brace that closes it. At the closing delimiter
-- a multiline literal is dedented as source text (LIT-5), each hole one
-- character of content, and the escapes are decoded after.
lexStringLit :: Pos -> Quote -> String -> LexState -> Either LexError LexState
lexStringLit start quote input0 st0 = segment (advanceCol start (length delim)) input0 [] []
  where
    delim = quoteText quote

    -- @done@: the segments and holes so far, newest first
    segment :: Pos -> String -> String -> [(Segment, [Located])] -> Either LexError LexState
    segment p s acc done
      | closes s = finish (advanceCol p (length delim)) (drop (length delim) s) (reverse ((Segment p (reverse acc), []) : done))
    segment p ('#' : '{' : rest) acc done = do
      let open = Located p TokInterpOpen "#{"
          inner = st0 {lsInput = rest, lsPos = advanceCol p 2, lsTokens = [open], lsBracketStack = False : lsBracketStack st0}
      (p', rest', hole) <- splice (0 :: Int) inner
      segment p' rest' [] ((Segment p (reverse acc), hole) : done)
    segment p ('\\' : c : rest) acc done
      | c `elem` escapes = segment (advanceCol p 2) rest (c : '\\' : acc) done
      | otherwise = Left (LexError p ("invalid escape sequence \\" ++ [c]))
    segment p ('\n' : rest) acc done
      | quoteMultiline quote = segment (nextLine p) rest ('\n' : acc) done
      | otherwise = Left (LexError p "unterminated string literal (use triple quotes for multi-line strings)")
    segment p (c : rest) acc done = segment (advanceCol p 1) rest (c : acc) done
    segment p [] _ _
      | quoteMultiline quote = Left (LexError p "unterminated multiline string literal")
      | otherwise = Left (LexError p "unterminated string literal")

    -- in a multiline string, a run of more delimiter characters than the
    -- delimiter closes at its end
    closes s
      | quoteMultiline quote = take (length delim) s == delim && take 1 (drop (length delim) s) /= take 1 delim
      | otherwise = take 1 s == delim

    escapes :: String
    escapes = "nrt0\\\"'#"

    -- the hole's tokens, newest first, ending with its closing brace
    splice :: Int -> LexState -> Either LexError (Pos, String, [Located])
    splice depth st = do
      st' <- lexOne st
      let new = takeNew (lsTokens st') (lsTokens st)
      case new of
        [Located q TokRBrace _]
          | depth == 0 -> return (lsPos st', lsInput st', Located q TokInterpClose "}" : drop 1 (lsTokens st'))
        _
          | any ((== TokEOF) . locToken) new || null (lsInput st') ->
              Left (LexError (lsPos st) "unterminated string interpolation")
          | otherwise -> splice (depth + sum (map (braceStep . locToken) new)) st'

    -- the tokens of @after@ above the head of @before@
    takeNew after before = case before of
      (b : _) -> takeWhile (\t -> locPos t /= locPos b || locToken t /= locToken b) after
      [] -> after

    braceStep TokLBrace = 1
    braceStep TokRBrace = -1
    braceStep _ = 0

    finish :: Pos -> String -> [(Segment, [Located])] -> Either LexError LexState
    finish p rest parts =
      let raws = [T.pack r | (Segment _ r, _) <- parts]
          texts = map decodeEscapes (if quoteMultiline quote then dedentSegments raws else raws)
          d = T.pack delim
          lastPart = length parts - 1
          toks = case zipSame parts texts of
            [((Segment _ r, _), t)] -> [Located start (TokString t) (d <> T.pack r <> d)]
            pts -> concat (reverse (mapIndexed emit pts))
          emit i ((Segment q r, hole), t)
            | i == 0 = hole <> [Located start (TokStringStart t) (d <> T.pack r)]
            | i == lastPart = hole <> [Located q (TokStringEnd t) (T.pack r <> d)]
            | otherwise = hole <> [Located q (TokStringMid t) (T.pack r)]
       in Right st0 {lsInput = rest, lsPos = p, lsTokens = toks <> lsTokens st0}

-- | Decode the escapes of a segment already checked by 'lexStringLit'.
decodeEscapes :: Text -> Text
decodeEscapes = T.pack . go . T.unpack
  where
    go ('\\' : c : rest) = decode c : go rest
    go (c : rest) = c : go rest
    go [] = []
    decode 'n' = '\n'
    decode 't' = '\t'
    decode 'r' = '\r'
    decode '0' = '\0'
    decode c = c

-- | True when the next char in @input@ would extend an identifier (i.e. the
-- previous keyword/identifier match is not yet at a word boundary). Used to
-- guard atomic `-Inf` / `-NaN` lexing so `-Information` stays as TokMinus +
-- TokUpperName "Information".
isIdentBodyChar :: String -> Bool
isIdentBodyChar (c : _) = isAlphaNum c || c == '_' || c == '\''
isIdentBodyChar [] = False

-- | Decide whether a '-' at @dashPos@ should be lexed as part of a negative
-- numeric literal rather than as a TokMinus operator. See the call site in
-- 'lexOne' for the rule rationale.
isUnaryDashPosition :: Pos -> [Located] -> Bool
isUnaryDashPosition dashPos toks = case prevSignificantToken toks of
  Nothing -> True
  Just (prev, prevEnd) -> prevEnd /= dashPos || not (isOperandFinishing prev)

-- | Decide whether an '@' at @atPos@ is an as-pattern operator (TokAt) rather
-- than the head of a TokIntrinsic. True when the previous significant token
-- is operand-finishing and its end position is exactly @atPos@ (no whitespace).
isAsPatPosition :: Pos -> [Located] -> Bool
isAsPatPosition atPos toks = case prevSignificantToken toks of
  Nothing -> False
  Just (prev, prevEnd) -> prevEnd == atPos && isOperandFinishing prev

-- | The most recent token, skipping docstrings and group annotations. Returns
-- the token plus the position of the character immediately after its text.
prevSignificantToken :: [Located] -> Maybe (Token, Pos)
prevSignificantToken [] = Nothing
prevSignificantToken (Located _ TokDocLine{} _ : rest) = prevSignificantToken rest
prevSignificantToken (Located _ TokGroupLine{} _ : rest) = prevSignificantToken rest
prevSignificantToken (t@(Located _ tok _) : _) = Just (tok, tokenEnd t)

-- | The position just after a token's source text.
tokenEnd :: Located -> Pos
tokenEnd (Located p _ txt) = T.foldl (\q c -> if c == '\n' then nextLine q else advanceCol q 1) p txt

-- | True for tokens that finish an operand (a complete sub-expression). After
-- such a token, a '-' with no preceding whitespace is binary subtraction.
isOperandFinishing :: Token -> Bool
isOperandFinishing TokInteger{} = True
isOperandFinishing TokFloat{} = True
isOperandFinishing TokString{} = True
isOperandFinishing TokStringEnd{} = True
isOperandFinishing TokLowerName{} = True
isOperandFinishing TokUpperName{} = True
isOperandFinishing TokTickName{} = True
isOperandFinishing TokChar{} = True
isOperandFinishing TokIntrinsic{} = True
isOperandFinishing TokRParen = True
isOperandFinishing TokRBracket = True
isOperandFinishing TokRBrace = True
isOperandFinishing TokRAngle = True
isOperandFinishing TokTrue = True
isOperandFinishing TokFalse = True
isOperandFinishing TokNull = True
isOperandFinishing TokUnderscore = True
isOperandFinishing _ = False

-- | Lex a negative numeric literal. The leading '-' has been peeked but not
-- yet consumed. @input@ is the post-dash text starting with a digit. Dispatches
-- to the standard number lexers from the position of the first digit, then
-- post-processes the emitted token to negate its value, prepend '-' to its
-- text, and shift its position back to the dash.
lexNegativeNumber :: Pos -> String -> LexState -> Either LexError LexState
lexNegativeNumber dashPos input st = do
  let digitPos = advanceCol dashPos 1
      stAtDigit = st { lsPos = digitPos, lsInput = input }
  st' <- dispatchNumber digitPos input stAtDigit
  case lsTokens st' of
    Located _ tok txt : restToks ->
      let tok' = case tok of
            TokInteger v -> TokInteger (negate v)
            TokFloat v -> TokFloat (negate v)
            other -> other
          txt' = T.cons '-' txt
       in Right st' { lsTokens = Located dashPos tok' txt' : restToks }
    [] -> Left (LexError dashPos "internal: number lexer emitted no token")
  where
    dispatchNumber p inp s = case inp of
      '0' : 'x' : rest -> lexHexNumber p rest s
      '0' : 'X' : rest -> lexHexNumber p rest s
      '0' : 'o' : rest -> lexOctalNumber p rest s
      '0' : 'O' : rest -> lexOctalNumber p rest s
      '0' : 'b' : rest -> lexBinaryNumber p rest s
      '0' : 'B' : rest -> lexBinaryNumber p rest s
      _ -> lexDecNumber p inp s

-- | Lex a hexadecimal number after 0x prefix
lexHexNumber :: Pos -> String -> LexState -> Either LexError LexState
lexHexNumber pos input st =
  let (digits, rest) = span isHexDigit input
      (junk, _)      = span isNumLitTail rest
   in if not (null junk)
        then Left (LexError pos ("malformed hexadecimal literal: 0x" ++ digits ++ junk))
        else if null digits
          then Left (LexError pos "expected hexadecimal digits after 0x")
          else
            let val = foldl (\n d -> n * 16 + fromIntegral (hexVal d)) 0 digits
                len = 2 + length digits
                txt = T.pack ("0x" ++ digits)
             in Right
                  st
                    { lsInput = rest
                    , lsPos = advanceCol pos len
                    , lsTokens = Located pos (TokInteger val) txt : lsTokens st
                    }
  where
    hexVal c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | otherwise = 0

-- | Characters that cannot legally follow a numeric literal without an
-- intervening boundary. Used to detect malformed prefixed integers like
-- @0xFOOD@ or @0b2@, where the trailing run would otherwise be silently
-- re-tokenized as an identifier.
isNumLitTail :: Char -> Bool
isNumLitTail c = isAlphaNum c || c == '_'

-- | Lex an octal number after 0o prefix
lexOctalNumber :: Pos -> String -> LexState -> Either LexError LexState
lexOctalNumber pos input st =
  let (digits, rest) = span isOctDigit input
      (junk, _)      = span isNumLitTail rest
   in if not (null junk)
        then Left (LexError pos ("malformed octal literal: 0o" ++ digits ++ junk))
        else if null digits
          then Left (LexError pos "expected octal digits after 0o")
          else
            let val = foldl (\n d -> n * 8 + fromIntegral (fromEnum d - fromEnum '0')) 0 digits
                len = 2 + length digits
                txt = T.pack ("0o" ++ digits)
             in Right
                  st
                    { lsInput = rest
                    , lsPos = advanceCol pos len
                    , lsTokens = Located pos (TokInteger val) txt : lsTokens st
                    }

-- | Lex a binary number after 0b prefix
lexBinaryNumber :: Pos -> String -> LexState -> Either LexError LexState
lexBinaryNumber pos input st =
  let (digits, rest) = span (\c -> c == '0' || c == '1') input
      (junk, _)      = span isNumLitTail rest
   in if not (null junk)
        then Left (LexError pos ("malformed binary literal: 0b" ++ digits ++ junk))
        else if null digits
          then Left (LexError pos "expected binary digits after 0b")
          else
            let val = foldl (\n d -> n * 2 + fromIntegral (fromEnum d - fromEnum '0')) 0 digits
                len = 2 + length digits
                txt = T.pack ("0b" ++ digits)
             in Right
                  st
                    { lsInput = rest
                    , lsPos = advanceCol pos len
                    , lsTokens = Located pos (TokInteger val) txt : lsTokens st
                    }

-- | Lex a decimal integer or float, with optional scientific notation
lexDecNumber :: Pos -> String -> LexState -> Either LexError LexState
lexDecNumber pos input st =
  let (intPart, rest1) = span isDigit input
   in case rest1 of
        -- Float: digits.digits
        '.' : c : rest2
          | isDigit c ->
              let (fracPart, rest3) = span isDigit (c : rest2)
                  (expPart, rest4) = lexExponent rest3
                  numStr = intPart ++ "." ++ fracPart ++ expPart
                  val = read numStr :: Scientific
                  len = length numStr
               in Right
                    st
                      { lsInput = rest4
                      , lsPos = advanceCol pos len
                      , lsTokens = Located pos (TokFloat val) (T.pack numStr) : lsTokens st
                      }
        -- Integer with exponent (e.g., 5e10) -- treated as float
        'e' : _ ->
          let (expPart, rest3) = lexExponent rest1
           in if null expPart
                then mkInt intPart rest1
                else
                  let numStr = intPart ++ expPart
                      val = read numStr :: Scientific
                      len = length numStr
                   in Right
                        st
                          { lsInput = rest3
                          , lsPos = advanceCol pos len
                          , lsTokens = Located pos (TokFloat val) (T.pack numStr) : lsTokens st
                          }
        'E' : _ ->
          let (expPart, rest3) = lexExponent rest1
           in if null expPart
                then mkInt intPart rest1
                else
                  let numStr = intPart ++ expPart
                      val = read numStr :: Scientific
                      len = length numStr
                   in Right
                        st
                          { lsInput = rest3
                          , lsPos = advanceCol pos len
                          , lsTokens = Located pos (TokFloat val) (T.pack numStr) : lsTokens st
                          }
        -- Plain integer
        _ -> mkInt intPart rest1
  where
    mkInt digits rest =
      let val = read digits :: Integer
          len = length digits
       in Right
            st
              { lsInput = rest
              , lsPos = advanceCol pos len
              , lsTokens = Located pos (TokInteger val) (T.pack digits) : lsTokens st
              }

{- | Try to lex a scientific notation exponent (e.g., e10, e-3, E+5)
Returns the exponent string and remaining input. Empty string if no exponent.
-}
lexExponent :: String -> (String, String)
lexExponent ('e' : '+' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'e' : '+' : rest)
        else ("e+" ++ digits, rest')
lexExponent ('e' : '-' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'e' : '-' : rest)
        else ("e-" ++ digits, rest')
lexExponent ('e' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'e' : rest)
        else ("e" ++ digits, rest')
lexExponent ('E' : '+' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'E' : '+' : rest)
        else ("E+" ++ digits, rest')
lexExponent ('E' : '-' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'E' : '-' : rest)
        else ("E-" ++ digits, rest')
lexExponent ('E' : rest) =
  let (digits, rest') = span isDigit rest
   in if null digits
        then ("", 'E' : rest)
        else ("E" ++ digits, rest')
lexExponent rest = ("", rest)

{- | Process a multiline (triple-quoted) string: strip leading/trailing blank
lines and remove common indentation.
-}
processMultilineString :: Text -> Text
processMultilineString txt
  -- Single-line triple-quoted strings must behave identically to single-
  -- quoted strings (apart from allowing inner quotes), so skip the
  -- blank-line and reindent rules unless the raw text actually spans
  -- multiple lines.
  | not (T.any (== '\n') txt) = txt
  | otherwise =
      let stripped = removeTrailingSpace (removeLeadingSpace txt)
       in reindent stripped
  where
    removeLeadingSpace :: Text -> Text
    removeLeadingSpace s = case T.lines s of
      [] -> ""
      (first : rest)
        | T.null (T.strip first) -> T.unlines rest
        | otherwise -> T.unlines (first : rest)

    removeTrailingSpace :: Text -> Text
    removeTrailingSpace s = case T.lines s of
      [] -> ""
      ls
        | T.null (T.strip (last ls)) -> T.unlines (init ls)
        | otherwise -> T.unlines ls

    reindent :: Text -> Text
    reindent s = case T.lines s of
      [] -> ""
      ls ->
        let nonEmpty = filter (not . T.null . T.strip) ls
            spaces = map (T.length . T.takeWhile (== ' ')) nonEmpty
            minSpaces = if null spaces then 0 else minimum spaces
         in T.intercalate "\n" (map (T.drop minSpaces) ls)

-- | 'processMultilineString' over the literal segments around a string's
-- holes, each hole standing for one character absent from every segment.
dedentSegments :: [Text] -> [Text]
dedentSegments segs = T.splitOn (T.singleton hole) (processMultilineString (T.intercalate (T.singleton hole) segs))
  where
    hole = fromMaybe '\xE000' (find (\c -> not (any (T.any (== c)) segs)) ['\xE000' ..])

-- Position helpers
advanceCol :: Pos -> Int -> Pos
advanceCol (Pos l c f) n = Pos l (c + n) f

nextLine :: Pos -> Pos
nextLine (Pos l _ f) = Pos (l + 1) 1 f

--------------------------------------------------------------------
-- Layout token insertion
--------------------------------------------------------------------

{- | Insert virtual braces and semicolons based on indentation.

Layout contexts:
  1. Top-level: the body of a module (or implicit main)
  2. After 'where' keyword (function where, class/instance bodies)
  3. After 'do' keyword

Algorithm (GHC-inspired):
  - When we see a layout keyword (where, do), the next token's column
    defines a new layout context. Emit virtual {.
  - For the top-level, the first declaration's column starts the context.
  - When the next token aligns with the context column, emit ;.
  - When the next token is left of the context column, emit } and pop.
  - Explicit { after a layout keyword enters a non-indentation context,
    except a { opening a record literal after 'do' (LEX-4).
-}
data LayoutContext
  = -- | virtual { at this column
    IndentCtx !Int
  | -- | let-introduced layout context at this column (closed by 'in')
    LetCtx !Int
  | -- | real {, no indentation tracking
    ExplicitCtx
  | -- | open ( or [, no indentation tracking; closed by the matching ) or ]
    ParenCtx
  deriving (Show, Eq)

-- | Is the token a layout keyword (introduces an indented block)?
isLayoutKeyword :: Token -> Bool
isLayoutKeyword TokWhere = True
isLayoutKeyword TokDo = True
isLayoutKeyword TokLet = True
isLayoutKeyword _ = False

insertLayout :: [Located] -> [Located]
insertLayout = insertLayoutWith Map.empty

-- | Layout that also closes, before the token at each position, up to that
-- many implicit blocks innermost on the stack, never the module body: the
-- blocks that token cannot continue (LEX-4).
insertLayoutWith :: Map.Map Pos Int -> [Located] -> [Located]
insertLayoutWith _ [] = []
insertLayoutWith forced toks = beginTopLevel toks
  where
    -- Handle the top-level layout. The top-level body (after module header
    -- or at the start for implicit main) gets a layout context.
    beginTopLevel :: [Located] -> [Located]
    beginTopLevel ts = case ts of
      -- File starts with 'module': skip the header, then start layout
      (Located p TokModule _ : rest) ->
        Located p TokModule "" : skipModuleHeader rest
      -- File starts with something else: implicit main, start layout immediately
      (_ : _) -> startLayoutCtx TokModule [] ts
      [] -> []

    -- Skip past 'module Name (exports)' to find where the body starts.
    -- We need to find the opening '(' of the export list, then track
    -- paren depth to find the matching ')'.
    skipModuleHeader :: [Located] -> [Located]
    skipModuleHeader [] = []
    skipModuleHeader (t@(Located _ TokLParen _) : rest) =
      -- Found the opening ( of exports, now track depth starting at 1
      t : skipExportList 1 rest
    skipModuleHeader (t : rest) = t : skipModuleHeader rest

    -- Track paren depth inside the export list
    skipExportList :: Int -> [Located] -> [Located]
    skipExportList _ [] = []
    skipExportList depth (t@(Located _ TokLParen _) : rest) =
      t : skipExportList (depth + 1) rest
    skipExportList depth (t@(Located _ TokRParen _) : rest)
      | depth <= 1 = t : startLayoutCtx TokModule [] rest -- closing ) of export list
      | otherwise = t : skipExportList (depth - 1) rest
    skipExportList depth (t : rest) = t : skipExportList depth rest

    -- Skip module header during processing (for multi-module files).
    -- Same as skipModuleHeader/skipExportList but preserves existing contexts.
    skipModuleHeaderInBody :: [LayoutContext] -> [Located] -> [Located]
    skipModuleHeaderInBody ctxs [] = closingBraces ctxs []
    skipModuleHeaderInBody ctxs (t@(Located _ TokLParen _) : rest) =
      t : skipExportListInBody ctxs 1 rest
    skipModuleHeaderInBody ctxs (t : rest) = t : skipModuleHeaderInBody ctxs rest

    skipExportListInBody :: [LayoutContext] -> Int -> [Located] -> [Located]
    skipExportListInBody ctxs _ [] = closingBraces ctxs []
    skipExportListInBody ctxs depth (t@(Located _ TokLParen _) : rest) =
      t : skipExportListInBody ctxs (depth + 1) rest
    skipExportListInBody ctxs depth (t@(Located _ TokRParen _) : rest)
      | depth <= 1 = t : startLayoutCtx TokModule ctxs rest
      | otherwise = t : skipExportListInBody ctxs (depth - 1) rest
    skipExportListInBody ctxs depth (t : rest) = t : skipExportListInBody ctxs depth rest

    -- Start a new layout context at the column of the next token
    -- The Token parameter indicates which keyword triggered the context
    -- (TokLet uses LetCtx, others use IndentCtx)
    startLayoutCtx :: Token -> [LayoutContext] -> [Located] -> [Located]
    startLayoutCtx _ ctxs [] = closingBraces ctxs []
    startLayoutCtx _ ctxs [eof@(Located _ TokEOF _)] =
      -- empty body
      Located (locPos eof) TokVLBrace ""
        : Located (locPos eof) TokVRBrace ""
        : closingBraces ctxs [eof]
    -- Empty body immediately followed by another module declaration:
    -- synthesize an empty VLBRACE/VRBRACE pair and process the next
    -- 'module' keyword in the outer context (no new IndentCtx).
    startLayoutCtx _ ctxs (t@(Located _ TokModule _) : rest) =
      Located (locPos t) TokVLBrace ""
        : Located (locPos t) TokVRBrace ""
        : emitToken ctxs t rest
    -- Explicit brace after layout keyword: skip virtual layout, let the
    -- brace be handled as an explicit context by emitToken/process. After
    -- `do`, a brace followed by `name =` opens a record literal, the first
    -- statement of an indented block: no statement begins with `name =`
    -- (LEX-4).
    startLayoutCtx kw ctxs (t@(Located _ TokLBrace _) : rest)
      | not (kw == TokDo && recordLiteralAhead rest) =
          t : process (ExplicitCtx : ctxs) rest
    startLayoutCtx kw ctxs (t : rest)
      | otherwise =
          let col = posCol (locPos t)
              ctx = case kw of
                TokLet -> LetCtx col
                _      -> IndentCtx col
              newCtxs = ctx : ctxs
              vopen = Located (locPos t) TokVLBrace ""
           in -- The first token of a layout block must not get a VSEMI before it
              -- (indentCheck would emit one since col == n). So we handle it
              -- specially, bypassing indentation checking.
              vopen : emitFirstToken newCtxs t rest

    recordLiteralAhead (Located _ (TokLowerName _) _ : Located _ TokEquals _ : _) = True
    recordLiteralAhead _ = False

    -- Emit the first token of a layout block. Like processToken but
    -- without indentation checking (the first token defines the column,
    -- it should not receive a VSEMI).
    emitFirstToken :: [LayoutContext] -> Located -> [Located] -> [Located]
    emitFirstToken ctxs tok rest
      | locToken tok == TokEOF = closingBraces ctxs [tok]
      | Just _ <- Map.lookup (locPos tok) forced = processToken ctxs tok rest
      | otherwise = emitToken ctxs tok rest

    -- Main processing loop
    process :: [LayoutContext] -> [Located] -> [Located]
    process ctxs [] = closingBraces ctxs []
    process ctxs (t : rest) = processToken ctxs t rest

    processToken :: [LayoutContext] -> Located -> [Located] -> [Located]
    processToken ctxs tok rest = case Map.lookup (locPos tok) forced of
      Just k -> closeForced k ctxs
      Nothing -> processToken' ctxs tok rest
      where
        closeForced n (c : cs@(_ : _))
          | n > 0, implicit c = Located (locPos tok) TokVRBrace "" : closeForced (n - 1) cs
        closeForced _ cs = processToken' cs tok rest
        implicit (IndentCtx _) = True
        implicit (LetCtx _) = True
        implicit _ = False

    -- Process a single token with the current context stack
    processToken' :: [LayoutContext] -> Located -> [Located] -> [Located]
    processToken' ctxs tok rest
      -- EOF: close all contexts
      | locToken tok == TokEOF = closingBraces ctxs [tok]
      -- Closing bracket: force-close any layout block (do/let) opened
      -- inside the matching ( or [. Routed here, before indentCheck, so
      -- the bracket itself never triggers a spurious VSEMI. Without this a
      -- do-block used as a parenthesised argument never receives its
      -- virtual close brace and fails to parse.
      | (locToken tok == TokRParen || locToken tok == TokRBracket)
          && ParenCtx `elem` ctxs =
          closeToParen ctxs tok rest
      -- The rest of a string after a hole continues it; the hole is laid
      -- out as an explicit block
      | locToken tok == TokInterpClose = closeToExplicit ctxs tok rest
      | continuesString (locToken tok) = emitToken ctxs tok rest
      -- Regular token: check indentation first (may emit VSEMI/VRBRACE)
      | otherwise = indentCheck ctxs tok rest

    continuesString t = case t of
      TokInterpOpen -> True
      TokStringMid _ -> True
      TokStringEnd _ -> True
      _ -> False

    -- Check indentation of a regular token against the context stack
    indentCheck :: [LayoutContext] -> Located -> [Located] -> [Located]
    indentCheck [] tok rest = emitToken [] tok rest
    indentCheck (ExplicitCtx : ctxs) tok rest = emitToken (ExplicitCtx : ctxs) tok rest
    -- Inside ( or [ with no active layout block: not indentation-sensitive
    indentCheck (ParenCtx : ctxs) tok rest = emitToken (ParenCtx : ctxs) tok rest
    -- 'in' immediately closes a LetCtx regardless of indentation
    indentCheck (LetCtx _ : cs) tok rest
      | locToken tok == TokIn =
          Located (locPos tok) TokVRBrace "" : emitToken cs tok rest
    -- ';' closes a LetCtx so that let-bindings terminate inside explicit-brace blocks
    indentCheck (LetCtx _ : cs) tok rest
      | locToken tok == TokSemicolon =
          Located (locPos tok) TokVRBrace "" : indentCheck cs tok rest
    indentCheck ctxs@(LetCtx n : cs) tok rest
      | col == n && isBlockCloser (locToken tok) =
          Located (locPos tok) TokVRBrace "" : indentCheck cs tok rest
      | col == n =
          Located (locPos tok) TokVSemi "" : emitToken ctxs tok rest
      | col > n =
          emitToken ctxs tok rest
      | otherwise =
          Located (locPos tok) TokVRBrace "" : indentCheck cs tok rest
      where
        col = posCol (locPos tok)
    indentCheck ctxs@(IndentCtx n : cs) tok rest
      | col == n && isBlockCloser (locToken tok) =
          -- 'module' at layout column closes the current block
          Located (locPos tok) TokVRBrace "" : indentCheck cs tok rest
      | col == n =
          -- aligned: emit semicolon before this token
          Located (locPos tok) TokVSemi "" : emitToken ctxs tok rest
      | col > n =
          -- indented further: continuation of previous item
          emitToken ctxs tok rest
      | otherwise =
          -- dedented: close this context, then re-check
          Located (locPos tok) TokVRBrace "" : indentCheck cs tok rest
      where
        col = posCol (locPos tok)

    -- Tokens that close a layout block even when at the same indentation level
    isBlockCloser :: Token -> Bool
    isBlockCloser TokModule = True
    isBlockCloser TokWhere = True
    isBlockCloser _ = False

    -- Emit a token with special handling for keywords
    emitToken :: [LayoutContext] -> Located -> [Located] -> [Located]
    emitToken ctxs tok rest
      -- Module keyword: emit it and skip the header, then start layout
      | locToken tok == TokModule =
          tok : skipModuleHeaderInBody ctxs rest
      -- Layout keywords: emit the keyword, then start a new layout context
      | isLayoutKeyword (locToken tok) =
          tok : startLayoutCtx (locToken tok) ctxs rest
      -- Explicit open brace
      | locToken tok == TokLBrace || locToken tok == TokInterpOpen =
          tok : process (ExplicitCtx : ctxs) rest
      -- Explicit close brace
      | locToken tok == TokRBrace =
          closeToExplicit ctxs tok rest
      -- Open bracket: track nesting so the matching ) or ] can force-close
      -- any layout block opened inside it
      | locToken tok == TokLParen || locToken tok == TokLBracket =
          tok : process (ParenCtx : ctxs) rest
      -- Prefix pragma: suppress VSEMI before the next token
      | locToken tok == TokPragmaInline =
          tok : case rest of
            (next : rest') -> emitFirstToken ctxs next rest'
            [] -> closingBraces ctxs []
      -- Regular token
      | otherwise = tok : process ctxs rest

    -- Close layout contexts until we find an explicit brace context
    closeToExplicit :: [LayoutContext] -> Located -> [Located] -> [Located]
    closeToExplicit (ExplicitCtx : ctxs) tok rest =
      tok : process ctxs rest
    closeToExplicit (IndentCtx _ : ctxs) tok rest =
      Located (locPos tok) TokVRBrace "" : closeToExplicit ctxs tok rest
    closeToExplicit (LetCtx _ : ctxs) tok rest =
      Located (locPos tok) TokVRBrace "" : closeToExplicit ctxs tok rest
    closeToExplicit (ParenCtx : ctxs) tok rest =
      -- a } before the matching ) or ]; drop the bracket marker and keep
      -- looking for the explicit-brace context, let the parser report it
      closeToExplicit ctxs tok rest
    closeToExplicit [] tok rest =
      -- unbalanced }, let the parser report the error
      tok : process [] rest

    -- Close layout contexts until we reach the ParenCtx opened by the
    -- matching ( or [. Mirrors closeToExplicit for explicit braces.
    closeToParen :: [LayoutContext] -> Located -> [Located] -> [Located]
    closeToParen (ParenCtx : ctxs) tok rest =
      tok : process ctxs rest
    closeToParen (IndentCtx _ : ctxs) tok rest =
      Located (locPos tok) TokVRBrace "" : closeToParen ctxs tok rest
    closeToParen (LetCtx _ : ctxs) tok rest =
      Located (locPos tok) TokVRBrace "" : closeToParen ctxs tok rest
    closeToParen (ExplicitCtx : ctxs) tok rest =
      -- a } is missing inside the brackets; let the parser report it
      tok : process ctxs rest
    closeToParen [] tok rest =
      -- unbalanced ) or ], let the parser report the error
      tok : process [] rest

    -- Emit closing braces for all remaining contexts
    closingBraces :: [LayoutContext] -> [Located] -> [Located]
    closingBraces [] rest = rest
    -- A ParenCtx left open at EOF is an unbalanced ( or [; emit no virtual
    -- brace and let the parser report the unbalanced bracket.
    closingBraces (ParenCtx : cs) rest = closingBraces cs rest
    closingBraces (_ : cs) rest =
      let p = case rest of
            (Located pp _ _ : _) -> pp
            [] -> Pos 1 1 ""
       in Located p TokVRBrace "" : closingBraces cs rest

-- | The byte a character literal denotes, its text between the quotes, and
-- the input after its closing quote (LIT-7).
charLiteral :: String -> Maybe (Word8, String, String)
charLiteral input = case input of
  '\\' : 'x' : h1 : h2 : '\'' : after
    | isHexDigit h1 && isHexDigit h2 ->
        Just (fromIntegral (16 * digitToInt h1 + digitToInt h2), ['\\', 'x', h1, h2], after)
  '\\' : e : '\'' : after
    | Just b <- lookup e escapes -> Just (b, ['\\', e], after)
  c : '\'' : after
    | c `notElem` ("\'\\\n" :: String) && ord c <= 0xFF -> Just (fromIntegral (ord c), [c], after)
  _ -> Nothing
  where
    escapes = [('0', 0), ('n', 10), ('r', 13), ('t', 9), ('\\', 92), ('\'', 39)]

-- | Why a quote that opens no character literal is an error, if it is one:
-- an escape or a character the literal cannot hold. A quote before a
-- name is a tick name, and before a third quote a string.
charLiteralFault :: String -> Maybe String
charLiteralFault input = case input of
  '\'' : _ -> Just "a character literal holds one character"
  '\\' : 'x' : h1 : h2 : more
    | isHexDigit h1 && isHexDigit h2 -> Just (afterEscape more)
  '\\' : e : more
    | e `elem` ("0nrt\\'" :: String) -> Just (afterEscape more)
  '\\' : _ -> Just "a character literal escape is one of \\xHH \\0 \\n \\r \\t \\\\ \\'"
  c : '\'' : _ | ord c > 0xFF -> Just "a character literal is at most U+00FF"
  c : more
    | not (isAlpha c || c == '_' || c == '\n')
    , '\'' `elem` takeWhile (/= '\n') more -> Just "a character literal holds one character"
  _ -> Nothing
  where
    unclosed = "a character literal is missing its closing quote"
    afterEscape more
      | '\'' `elem` takeWhile (/= '\n') more = "a character literal holds one character"
      | otherwise = unclosed
