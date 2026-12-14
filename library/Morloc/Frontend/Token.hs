{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Token
Description : Token types shared between the Alex lexer and Happy parser
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io
-}
module Morloc.Frontend.Token
  ( Token (..)
  , Located (..)
  , Pos (..)
  , startPos
  , alexPos
  , showToken
  , posSrcLoc
  ) where

import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Word (Word8)
import qualified Data.Text as T
import Morloc.Namespace.Prim (SrcLoc (..))

-- | Source position: line, column (1-based)
data Pos = Pos
  { posLine :: {-# UNPACK #-} !Int
  , posCol :: {-# UNPACK #-} !Int
  , posFile :: !String
  }
  deriving (Show, Eq, Ord)

-- | Initial position (line 1, column 1) for a given filename.
startPos :: String -> Pos
startPos f = Pos 1 1 f

-- | Build a 'Pos' from the line and column reported by the lexer.
alexPos :: String -> Int -> Int -> Pos
alexPos f l c = Pos l c f

-- | A token annotated with its source position and the matched text
data Located = Located
  { locPos :: !Pos
  , locToken :: !Token
  , locText :: !Text
  }
  deriving (Show, Eq)

data Token
  = -- Layout tokens (inserted by layout processor)

    -- | virtual {
    TokVLBrace
  | -- | virtual }
    TokVRBrace
  | -- | virtual ;
    TokVSemi
  | -- Delimiters

    -- | (
    TokLParen
  | -- | )
    TokRParen
  | -- | [
    TokLBracket
  | -- | ]
    TokRBracket
  | -- | {
    TokLBrace
  | -- | }
    TokRBrace
  | -- | <
    TokLAngle
  | -- | >
    TokRAngle
  | -- Punctuation

    -- | ,
    TokComma
  | -- | ; (explicit)
    TokSemicolon
  | -- | backslash (lambda)
    TokBackslash
  | -- | _
    TokUnderscore
  | -- | !
    TokBang
  | -- | ?
    TokQuestion
  | -- | @ (as-pattern; only emitted when preceded by an identifier
    -- with zero-width gap. When followed by a lowercase letter at
    -- token-start position, the lexer emits TokIntrinsic instead.)
    TokAt
  | -- | . (operator position, e.g., f . g)
    TokDot
  | -- | . (getter prefix, e.g., .name)
    TokGetterDot
  | -- | . (namespace qualifier, no space before dot, e.g., f.map)
    TokNsDot
  | -- | . (chained getter, e.g., the second dot in .foo.bar)
    TokGetterDotChain
  | -- Reserved operators

    -- | =
    TokEquals
  | -- | :
    TokColon
  | -- | ::
    TokDColon
  | -- | ->
    TokArrow
  | -- | =>
    TokFatArrow
  | -- | <-
    TokBind
  | -- | * (only in export context)
    TokStar
  | -- | | (pattern-clause delimiter in `|`-guarded definitions)
    TokPipe
  | -- Keywords
    TokModule
  | TokImport
  | TokExport
  | TokSource
  | TokFrom
  | TokWhere
  | TokAs
  | TokTrue
  | TokFalse
  | TokType
  | TokNewtype
  | TokDeriving
  | TokData
  | TokRecord
  | TokObject
  | TokClass
  | TokInstance
  | TokEffect
  | TokEscapable
  | TokInfixl
  | TokInfixr
  | TokInfix
  | TokMatch
  | TokLet
  | TokIn
  | TokDo
  | TokNull
  | -- Non-finite Real literals (IEEE 754). `-Inf` is lexed as a single
    -- atomic token to keep negative infinity usable from pure morloc
    -- (where `negate` is not in scope), mirroring how the lexer treats
    -- `-1.5` as one token rather than `negate(1.5)`. NaN sign is collapsed
    -- since our wire format has a single "nan" form.
    TokInf
  | TokNegInf
  | TokNaN
  | -- Identifiers and literals

    -- | lowercase identifier
    TokLowerName !Text
  | -- | uppercase identifier
    TokUpperName !Text
  | -- | operator symbol (e.g., +, *, .)
    TokOperator !Text
  | -- | - (needed separately for module names and unary negation)
    TokMinus
  | TokInteger !Integer
  | TokFloat !Scientific
  | -- | plain string (no interpolation)
    TokString !Text
  | -- | start of interpolated string: text before first #{}
    TokStringStart !Text
  | -- | text between #{} in interpolated string
    TokStringMid !Text
  | -- | text after last #{} to closing quote
    TokStringEnd !Text
  | -- | #{ opening interpolation
    TokInterpOpen
  | -- | } closing interpolation
    TokInterpClose
  | -- Docstrings

    -- | --' followed by text
    TokDocLine !Text
  | -- Group annotations

    -- | --* followed by text
    TokGroupLine !Text
  | -- Intrinsics (@name)
    TokIntrinsic !Text
  | -- Type-level Str literal ('name) -- e.g. ['x, 'y] is a List of two
    -- type-level strings. The leading-tick prefix disambiguates from
    -- value-level identifiers and from prime-suffixed identifiers (x').
    TokTickName !Text
  | -- | A character literal ('c', LIT-7): the byte it denotes
    TokChar !Word8
  | -- Backtick-quoted name (`text`) -- marks a foreign source symbol as
    -- an infix operator whose emitted string is the enclosed text. Only
    -- accepted in source-item positions; used to bind keyword-shaped
    -- foreign operators (Python `and`/`or`, R `%in%`, etc.) that neither
    -- 'ldNamePattern' nor 'ldOperatorPattern' would accept.
    TokBacktickName !Text
  | -- Pragmas
    TokPragmaInline
  | -- Special
    TokEOF
  deriving (Show, Eq, Ord)

-- | Human-readable token description for error messages
showToken :: Token -> String
showToken TokVLBrace = "start of indented block"
showToken TokVRBrace = "end of indented block"
showToken TokVSemi = "new declaration"
showToken TokLParen = "'('"
showToken TokRParen = "')'"
showToken TokLBracket = "'['"
showToken TokRBracket = "']'"
showToken TokLBrace = "'{'"
showToken TokRBrace = "'}'"
showToken TokLAngle = "'<'"
showToken TokRAngle = "'>'"
showToken TokComma = "','"
showToken TokSemicolon = "';'"
showToken TokBackslash = "'\\'"
showToken TokUnderscore = "'_'"
showToken TokBang = "'!'"
showToken TokQuestion = "'?'"
showToken TokAt = "'@'"
showToken TokDot = "'.'"
showToken TokGetterDot = "'.'"
showToken TokNsDot = "'.' (namespace)"
showToken TokGetterDotChain = "'.'"
showToken TokEquals = "'='"
showToken TokColon = "':'"
showToken TokDColon = "'::'"
showToken TokArrow = "'->'"
showToken TokFatArrow = "'=>'"
showToken TokBind = "'<-'"
showToken TokStar = "'*'"
showToken TokModule = "'module'"
showToken TokImport = "'import'"
showToken TokExport = "'export'"
showToken TokSource = "'source'"
showToken TokFrom = "'from'"
showToken TokWhere = "'where'"
showToken TokAs = "'as'"
showToken TokTrue = "'True'"
showToken TokFalse = "'False'"
showToken TokType = "'type'"
showToken TokNewtype = "'newtype'"
showToken TokDeriving = "'deriving'"
showToken TokData = "'data'"
showToken TokRecord = "'record'"
showToken TokObject = "'object'"
showToken TokClass = "'class'"
showToken TokInstance = "'instance'"
showToken TokEffect = "'effect'"
showToken TokEscapable = "'escapable'"
showToken TokInfixl = "'infixl'"
showToken TokInfixr = "'infixr'"
showToken TokInfix = "'infix'"
showToken TokMatch = "'match'"
showToken TokLet = "'let'"
showToken TokIn = "'in'"
showToken TokDo = "'do'"
showToken TokNull = "'Null'"
showToken TokInf = "'Inf'"
showToken TokNegInf = "'-Inf'"
showToken TokNaN = "'NaN'"
showToken (TokLowerName n) = "identifier '" ++ T.unpack n ++ "'"
showToken (TokUpperName n) = "type name '" ++ T.unpack n ++ "'"
showToken (TokOperator n) = "operator '" ++ T.unpack n ++ "'"
showToken TokMinus = "'-'"
showToken TokPipe = "'|'"
showToken (TokInteger _) = "integer literal"
showToken (TokFloat _) = "float literal"
showToken (TokString _) = "string literal"
showToken (TokStringStart _) = "string literal"
showToken (TokStringMid _) = "string continuation"
showToken (TokStringEnd _) = "string end"
showToken TokInterpOpen = "'#{'"
showToken TokInterpClose = "'}' (interpolation)"
showToken (TokDocLine _) = "docstring"
showToken (TokGroupLine _) = "group annotation"
showToken (TokIntrinsic n) = "intrinsic '@" ++ T.unpack n ++ "'"
showToken (TokTickName n) = "type-level string \"'" ++ T.unpack n ++ "\""
showToken (TokChar _) = "character literal"
showToken (TokBacktickName n) = "backtick-quoted operator '`" ++ T.unpack n ++ "`'"
showToken TokPragmaInline = "'%inline'"
showToken TokEOF = "end of input"

-- | A lexer position as a source location of one character.
posSrcLoc :: Pos -> SrcLoc
posSrcLoc (Pos l c f) = SrcLoc (if null f then Nothing else Just f) l c l c
