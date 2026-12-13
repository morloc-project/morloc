{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.CST
Description : Concrete syntax tree types for the Happy parser
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Types for the concrete syntax tree produced by the Happy-generated parser
(@Parser.y@). These preserve source spans and syntactic structure before
desugaring into the internal 'Expr' AST.
-}
module Morloc.Frontend.CST
  ( Span (..)
  , Loc (..)
  , HasPos (..)
  , CstDecl (..)
  , CstExpr (..)
  , CstExport (..)
  , CstSigType (..)
  , CstTypeDef (..)
  , DataEntry (..)
  , CstClassHead (..)
  , CstSigItem (..)
  , CstSrcItem (..)
  , CstDoStmt (..)
  , CstAccessorBody (..)
  , CstBracketAxis (..)
  , CstAccessorTail (..)
  , CstIrrefPat (..)
  , CstRefutPat (..)
  , at
  , (<->)
  , valOf
  , spanOf
  ) where

import Data.Word (Word8)
import Data.Text (Text)
import Morloc.Frontend.Token (Located (..), Pos (..))
import Morloc.Namespace.Expr (Associativity (..), Import (..), RealLit (..))
import Morloc.Namespace.Prim
import Morloc.Namespace.Type (Constraint (..), NamType (..), TypeU (..))

-- | Source span: start position to end position
data Span = Span !Pos !Pos
  deriving (Show, Eq)

-- | Span-annotated wrapper
data Loc a = Loc !Span a
  deriving (Show, Eq)

valOf :: Loc a -> a
valOf (Loc _ x) = x

spanOf :: Loc a -> Span
spanOf (Loc s _) = s

-- | Wrap a value at a single token's position
at :: Located -> a -> Loc a
at tok x = Loc (Span p p) x where p = locPos tok

{- | Build a span between any two things that have positions.
Works with Located tokens and Loc-wrapped values.
-}
class HasPos a where
  startPos :: a -> Pos
  endPos :: a -> Pos

instance HasPos Located where
  startPos = locPos
  endPos = locPos

instance HasPos (Loc a) where
  startPos (Loc (Span s _) _) = s
  endPos (Loc (Span _ e) _) = e

instance HasPos Span where
  startPos (Span s _) = s
  endPos (Span _ e) = e

-- | Build a span from a start-positioned thing to an end-positioned thing
(<->) :: (HasPos a, HasPos b) => a -> b -> Span
a <-> b = Span (startPos a) (endPos b)

infixl 5 <->

--------------------------------------------------------------------
-- CST node types
--------------------------------------------------------------------

-- | A declaration: what a module body, a where-block or an instance body
-- holds.
data CstDecl
  = CModE (Maybe Text) CstExport [Loc CstDecl]
  | CImpE Import
  | CSigE EVar CstSigType
  | CAssE EVar [Loc CstExpr] (Loc CstExpr) [Loc CstDecl]
  | CGuardedAssE EVar [Loc CstExpr] [(Loc CstExpr, Loc CstExpr)] (Loc CstExpr) [Loc CstDecl]
  -- Refutable-pattern definition: name, one clause per `|` (each a list of
  -- argument-pattern expressions and a body), shared where-decls. The
  -- patterns are parsed as expressions and narrowed by 'exprToRefutPat'.
  | CRefutAssE EVar [([Loc CstExpr], Loc CstExpr)] [Loc CstDecl]
  | CTypE CstTypeDef
  | CClsE CstClassHead [CstSigItem]
  | CIstE [Constraint] ClassName [TypeU] [Loc CstDecl]
  | CEffE Text Bool  -- ^ effect declaration: label, isEscapable (True = escapable)
  | CFixE Associativity Int [EVar]
  -- A `source` list, whose items name their foreign function
  | CSrcOldE Located (Maybe Text) [CstSrcItem]
  -- A `source` block, whose items may rename theirs with `@name`
  | CSrcNewE Located (Maybe Text) [CstSrcItem]
  deriving (Show, Eq)

data CstExpr
  = CAppE (Loc CstExpr) [Loc CstExpr]
  | CLamE [Loc CstExpr] (Loc CstExpr)
  | CLetE [(Loc CstExpr, Loc CstExpr)] (Loc CstExpr)
  | CBopE (Loc CstExpr) Located (Loc CstExpr)
  | CVarE EVar
  | CIntE Integer
  | CRealE RealLit
  | CStrE Text
  | CLogE Bool
  | CUniE
  | CNullE
  | CLstE [Loc CstExpr]
  | CTupE [Loc CstExpr]
  | CNamE [(Key, Loc CstExpr)]
  | CAnnE (Loc CstExpr) TypeU
  | CDoE [CstDoStmt]
  | CAccessorE CstAccessorBody
  | CInterpE Text [Loc CstExpr] [Text] Text
  | CGuardExprE [(Loc CstExpr, Loc CstExpr)] (Loc CstExpr)
  -- | @match scrutinee | p1 = b1 | p2 = b2@. The clause list has the same
  -- shape as a `|`-definition's, so both lower through the same machinery;
  -- the only difference is that a match binds one scrutinee with a `let`
  -- where a definition abstracts over fresh formals.
  | CMatchE !(Loc CstExpr) [([Loc CstExpr], Loc CstExpr)]
  | CIntrinsicE Text  -- ^ @name intrinsic reference (text is the name without @)
  | CParenE !(Loc CstExpr)  -- ^ parenthesized expression (preserves grouping for BopE chains)
  | CUnderscoreE  -- ^ '_' -- only legal in binding positions, checked in Desugar
  | CAsE EVar (Loc CstExpr)  -- ^ label@expr -- only legal in binding positions, checked in Desugar
  -- Operator sections (Haskell naming: left = left operand given, right = right operand given)
  | CLeftSecE !(Loc CstExpr) !Located  -- ^ (expr op) left section: \x -> expr op x
  | CRightSecE !Located !(Loc CstExpr)  -- ^ (op expr) right section: \x -> x op expr
  | CForceE !(Loc CstExpr) -- ^ '!' e -- eval sugar; hoisted to a fresh do-bind by hoistEvals
  deriving (Show, Eq)

data CstExport
  = CstExportAll !Located
  | CstExportMany [Located]
  deriving (Show, Eq)

data CstSigType = CstSigType
  { cstSigConstraintArgs :: Maybe [(Pos, TypeU)]
  , cstSigArgs :: [(Pos, TypeU)]
  }
  deriving (Show, Eq)

data CstTypeDef
  = CstTypeAlias (Maybe Located) (TVar, [Either (TVar, Kind) TypeU]) (TypeU, Bool)
  | CstNewtype (TVar, [Either (TVar, Kind) TypeU]) TypeU [(Located, Text, [TypeU])]
  -- ^ the classes of its @deriving@ clause, each with its token
  | CstTypeAliasForward (TVar, [Either (TVar, Kind) TypeU])
  | CstNamTypeWhere NamType (TVar, [Either (TVar, Kind) TypeU]) [(Located, Key, TypeU)] [(Located, Text, [TypeU])]
  | CstNamTypeLegacy (Maybe Located) NamType (TVar, [Either (TVar, Kind) TypeU]) (Text, Bool, [TypeU]) [(Located, Key, TypeU)]
  -- | A `data` declaration. Each entry is a constructor: its source
  -- position, its name, and its argument types. Stage 1 accepts only
  -- argument-free constructors; the list is carried so that the arity
  -- check reports at the offending constructor rather than the
  -- declaration, and so payload arms need no grammar change later.
  | CstDataDef (TVar, [Either (TVar, Kind) TypeU]) [(Located, Located, Text, [TypeU])] [(Located, Text, [TypeU])]
  -- ^ Each constructor: the `=` or `|` introducing it (where its docstring
  -- attaches), its own token, its name, and its field types; then the
  -- classes of its @deriving@ clause.
  | CstDataCompose (TVar, [Either (TVar, Kind) TypeU]) [DataEntry] [(Located, Text, [TypeU])]
  -- ^ A `data` declaration that includes other types (COMP-1). Whether it
  -- is an alphabet is known only once its inclusions are expanded.
  | CstAlphabetDef TVar [(Located, Located, Text, Word8)] [(Located, Text, [TypeU])]
  -- ^ A `data` declaration whose every constructor is a name and a
  -- character literal (SUM-8): as 'CstDataDef', each constructor carrying
  -- its symbol's byte in place of field types.
  deriving (Show, Eq)

-- | An entry of a `data` declaration: a constructor (the `=` or `|` before
-- it, its token, its name, and its symbol or field types), or an inclusion
-- (the `..` token, the included type applied to its arguments, and the
-- constructor names it hides).
data DataEntry
  = DataMember Located Located Text (Either Word8 [TypeU])
  | DataInclude Located TypeU [Text]
  deriving (Show, Eq)

data CstClassHead
  = CCHSimple TypeU
  | CCHConstrained TypeU TypeU
  | CCHMultiConstrained [Constraint] TypeU
  deriving (Show, Eq)

-- | An item of a `source` list or block.
data CstSrcItem = CstSrcItem
  { srcItemLeadPos :: [Pos]
  -- ^ separators before the item, whose docstrings are also its own
  , srcItemPos :: Pos
  -- ^ the item's first token
  , srcItemInline :: Bool
  , srcItemBacktick :: Bool
  -- ^ a `-quoted name, emitted verbatim as an infix operator
  , srcItemName :: Text
  -- ^ the foreign name
  , srcItemAlias :: Maybe Text
  -- ^ the morloc name, when it differs
  }
  deriving (Show, Eq)

-- | A class method signature: where its name stands (its docstring attaches
-- there), the name and its type.
data CstSigItem = CstSigItem Pos EVar CstSigType
  deriving (Show, Eq)

data CstDoStmt
  = CstDoBind (Loc CstExpr) (Loc CstExpr)
  | CstDoBare (Loc CstExpr)
  | CstDoLet (Loc CstExpr) (Loc CstExpr)
  deriving (Show, Eq)

-- | Concrete-syntax irrefutable pattern. Every well-typed receiver
-- matches (no literals, no alternatives) -- hence "irrefutable".
-- Built by 'Morloc.Frontend.Desugar.exprToIrrefPat' from an expression
-- appearing in a binding position, then eliminated into 'LetE' chains
-- that use the standard 'Pattern' / 'Selector' accessor infrastructure.
data CstIrrefPat
  = CIPatVar EVar                            -- ^ x
  | CIPatWild                                -- ^ _
  | CIPatTup [Loc CstIrrefPat]               -- ^ (p1, ..., pn), n >= 2
  | CIPatRec [(Key, Loc CstIrrefPat)]        -- ^ {a=p1, b=p2}
  | CIPatAs EVar (Loc CstIrrefPat)           -- ^ label@pat
  deriving (Show, Eq)

-- | Concrete-syntax refutable pattern. Unlike 'CstIrrefPat', it may
-- contain literals, so a well-typed receiver need not match -- hence
-- "refutable". Built by 'Morloc.Frontend.Desugar.exprToRefutPat' from an
-- expression in a `|`-clause, then lowered into a nested 'IfE' cascade of
-- equality tests (Eq's '==') and 'Selector' projections.
--
-- Constructor and list patterns do NOT lower to '=='. A constructor becomes
-- an 'IntrTagTest', which asks only whether the value carries that
-- constructor's tag (see the note on 'IntrTagTest'); a list becomes an
-- 'IntrListLenTest' on its length.
data CstRefutPat
  = CRPatVar EVar                            -- ^ x
  | CRPatWild                                -- ^ _
  | CRPatLit (Loc CstExpr)                   -- ^ literal: 0, 1.5, "s", True
  | CRPatCon EVar [Loc CstRefutPat]          -- ^ a `data` constructor: Red, (Circle r)
  | CRPatTup [Loc CstRefutPat]               -- ^ (p1, ..., pn), n >= 2
  | CRPatRec [(Key, Loc CstRefutPat)]        -- ^ {a=p1, b=p2}
  | CRPatAs EVar (Loc CstRefutPat)           -- ^ label@pat
  | CRPatList [Loc CstRefutPat]              -- ^ [p1, ..., pn], n >= 0
  deriving (Show, Eq)

data CstAccessorBody
  = CABKey Text CstAccessorTail
  | CABIdx Int CstAccessorTail
  | CABGroup [CstAccessorBody]
  | CABBracket [CstBracketAxis] CstAccessorTail
  deriving (Show, Eq)

-- A single axis of a bracket accessor body. v1 only honors length-1 lists; the
-- list shape is preserved so the future tensor/matrix round can extend rank
-- without grammar changes.
data CstBracketAxis
  = BAxIdx (Loc CstExpr)
  | BAxSlice (Maybe (Loc CstExpr))   -- start
             (Maybe (Loc CstExpr))   -- stop
             (Maybe (Loc CstExpr))   -- step
  deriving (Show, Eq)

data CstAccessorTail
  = CATEnd
  | CATSet (Loc CstExpr)
  | CATChain CstAccessorBody
  deriving (Show, Eq)
