{
{-# LANGUAGE OverloadedStrings #-}

module Morloc.Frontend.Parser
  ( readProgram
  , readType
  , PState (..)
  , emptyPState
  ) where

import Morloc.Data.Zip (zip3Prefix, zipWithPrefix)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Morloc.LangRegistry as LR
import qualified Data.Set as Set
import qualified Data.Scientific as DS
import Data.List (sortBy, foldl')
import qualified Data.List as List
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Either (partitionEithers)
import Data.Word (Word8)
import Data.Char (isLower, isUpper)
import Control.Monad (foldM)
import Morloc.Typecheck.Internal (typeUChildren)
import qualified Control.Monad.State.Strict as State
import Morloc.Frontend.Token
import Morloc.Frontend.Lexer (LexError (..), insertLayoutWith, lexMorloc, lexMorlocUnlaid, lexMorlocUnlaidFrom, showLexError)
import Morloc.Frontend.CST
import qualified Morloc.Frontend.CST as CST
import Morloc.Frontend.Desugar (DState(..), D, ParseError(..), showParseError, desugarProgram, desugarExpr)
import Morloc.Namespace.Prim
import Morloc.Namespace.Type
import Morloc.Namespace.Expr
import qualified Morloc.BaseTypes as BT
}

%name parseProgram program
%name parseTypeOnly type_eof
%name parseExprOnly expr_eof

%tokentype { Located }
%monad { P } { (>>=) } { return }
%error { parseError }
%errorhandlertype explist

-- shift/reduce conflicts, all resolved correctly by shift:
-- - 1 from :: type annotation (infix_expr followed by ::)
-- - 2 from app_expr (./- could start new atom or be operators)
-- - 1 from sig_or_ass (LOWER could be param or start of new decl)
-- - 6 from class_constraints (UPPER could be constraint arg or end of constraint)
-- - 3 from original grammar
-- - 4 from accessor_tail (GDOT/= could continue chain or end it)
-- - 2 from guard_clauses ('?' could start guard or be part of next decl)
-- - 1 from guard_expr ('?' in expr could be nested guard_expr or next guard_clause)
-- - 4 from optional type syntax ('?' could start optional type or guard)
-- - 1 from import_module_name (module_comp could be namespace prefix or whole name)
-- - 0 from var_expr qualified name and import 'as' namespace (no new conflicts)
-- - 13 from type-level Nat arithmetic ('+' and '*' in add_type/mul_type rules)
-- - 3 from irrefutable patterns: `_` as atom in atom_expr chain, `@`
--   as-pattern glue, and do-stmt `atom_expr '<-' expr | expr` overlap.
--   All resolve correctly by shift (extend the atom chain / take the
--   bind branch).
-- - 2 from '!' prefix eval-sugar: when an atom_expr chain has seen its
--   current atom and the next token is '!', the parser can either reduce
--   the chain or extend it with a new force_expr atom. Shift is correct
--   (extend the atom chain, so `bar !x` = `bar (!x)`).
-- - 2 from UPPER as an atom_expr (a `data` constructor in expression
--   position): with an atom chain in hand and UPPER next, the parser can
--   reduce the chain or extend it. Shift is correct (extend), so `f Red`
--   is an application. Same class as the '_', '!', '(', '[' and '{' cases
--   above.
-- refut_clauses (`|`-pattern definitions) add no new conflicts: '|' is a
--   reserved token, so `evar_or_op refut_clauses` does not overlap the
--   `evar_or_op atom_exprs` (CAssE) or guard_clauses alternatives.
-- `data` declarations add no new conflicts either, the alternation bar
--   included: '|' is reserved, and every `data` form starts with the
--   keyword.
%expect 104

%token
  VLBRACE    { Located _ TokVLBrace _ }
  VRBRACE    { Located _ TokVRBrace _ }
  VSEMI      { Located _ TokVSemi _ }
  '('        { Located _ TokLParen _ }
  ')'        { Located _ TokRParen _ }
  '['        { Located _ TokLBracket _ }
  ']'        { Located _ TokRBracket _ }
  '{'        { Located _ TokLBrace _ }
  '}'        { Located _ TokRBrace _ }
  '<'        { Located _ TokLAngle _ }
  '>'        { Located _ TokRAngle _ }
  ','        { Located _ TokComma _ }
  '\\'       { Located _ TokBackslash _ }
  '_'        { Located _ TokUnderscore _ }
  '!'        { Located _ TokBang _ }
  '?'        { Located _ TokQuestion _ }
  '@'        { Located _ TokAt _ }
  '.'        { Located _ TokDot _ }
  GDOT       { Located _ TokGetterDot _ }
  NSDOT      { Located _ TokNsDot _ }
  GDOTCHAIN  { Located _ TokGetterDotChain _ }
  '='        { Located _ TokEquals _ }
  '::'       { Located _ TokDColon _ }
  '->'       { Located _ TokArrow _ }
  '=>'       { Located _ TokFatArrow _ }
  '<-'       { Located _ TokBind _ }
  '*'        { Located _ TokStar _ }
  '-'        { Located _ TokMinus _ }
  '|'        { Located _ TokPipe _ }
  ':'        { Located _ TokColon _ }
  'module'   { Located _ TokModule _ }
  'import'   { Located _ TokImport _ }
  'source'   { Located _ TokSource _ }
  'from'     { Located _ TokFrom _ }
  'where'    { Located _ TokWhere _ }
  'as'       { Located _ TokAs _ }
  'True'     { Located _ TokTrue _ }
  'False'    { Located _ TokFalse _ }
  'type'     { Located _ TokType _ }
  'newtype'  { Located _ TokNewtype _ }
  'deriving' { Located _ TokDeriving _ }
  'data'     { Located _ TokData _ }
  'record'   { Located _ TokRecord _ }
  'object'   { Located _ TokObject _ }
  'class'    { Located _ TokClass _ }
  'instance' { Located _ TokInstance _ }
  'effect'   { Located _ TokEffect _ }
  'escapable' { Located _ TokEscapable _ }
  'infixl'   { Located _ TokInfixl _ }
  'infixr'   { Located _ TokInfixr _ }
  'infix'    { Located _ TokInfix _ }
  'match'    { Located _ TokMatch _ }
  'let'      { Located _ TokLet _ }
  'in'       { Located _ TokIn _ }
  'do'       { Located _ TokDo _ }
  'Null'     { Located _ TokNull _ }
  INF        { Located _ TokInf _ }
  NEGINF     { Located _ TokNegInf _ }
  NAN        { Located _ TokNaN _ }
  LOWER      { Located _ (TokLowerName _) _ }
  UPPER      { Located _ (TokUpperName _) _ }
  '+'        { Located _ (TokOperator "+") _ }
  '/'        { Located _ (TokOperator "/") _ }
  '<>'       { Located _ (TokOperator "<>") _ }
  OPERATOR   { Located _ (TokOperator _) _ }
  INTEGER    { Located _ (TokInteger _) _ }
  FLOAT      { Located _ (TokFloat _) _ }
  STRING     { Located _ (TokString _) _ }
  STRSTART   { Located _ (TokStringStart _) _ }
  STRMID     { Located _ (TokStringMid _) _ }
  STREND     { Located _ (TokStringEnd _) _ }
  INTERPOPEN { Located _ TokInterpOpen _ }
  INTERPCLOSE { Located _ TokInterpClose _ }
  INTRINSIC  { Located _ (TokIntrinsic _) _ }
  TICKNAME   { Located _ (TokTickName _) _ }
  CHAR       { Located _ (TokChar $$) _ }
  BACKTICK   { Located _ (TokBacktickName _) _ }
  ';'        { Located _ TokSemicolon _ }
  '%inline'  { Located _ TokPragmaInline _ }
  EOF        { Located _ TokEOF _ }

%%

--------------------------------------------------------------------
-- Program
--------------------------------------------------------------------

program :: { ([Loc CstDecl], Bool) }
  : modules EOF             {% noStrayLabels >> return ($1, False) }
  | top_body EOF            {% noStrayLabels >> return ($1, True) }

-- Standalone entry points with explicit EOF
type_eof :: { TypeU }
  : type EOF                {% noStrayLabels >> return $1 }

expr_eof :: { Loc CstExpr }
  : expr EOF                {% noStrayLabels >> return $1 }

modules :: { [Loc CstDecl] }
  : module                   { [$1] }
  | modules module           { $1 ++ [$2] }

module :: { Loc CstDecl }
  : 'module' module_name '(' exports ')' top_body
      { at $1 (CModE (Just $2) $4 $6) }
  | 'module' '(' exports ')' top_body
      { at $1 (CModE Nothing $3 $5) }

top_body :: { [Loc CstDecl] }
  : VLBRACE top_decls VRBRACE   { $2 }
  | VLBRACE VRBRACE              { [] }
  | '{' top_decls_explicit '}'   { $2 }
  | '{' '}'                      { [] }

top_decls :: { [Loc CstDecl] }
  : top_decl                     { $1 }
  | top_decls VSEMI top_decl     { $1 ++ $3 }

top_decls_explicit :: { [Loc CstDecl] }
  : top_decl                           { $1 }
  | top_decls_explicit ';' top_decl    { $1 ++ $3 }

top_decl :: { [Loc CstDecl] }
  : import_decl       { [$1] }
  | typedef_decl      { [$1] }
  | typeclass_decl    { [$1] }
  | effect_decl       { $1 }
  | instance_decl     { $1 }
  | fixity_decl       { [$1] }
  | source_decl       { $1 False }
  | '%inline' source_decl { $2 True }
  | sig_or_ass        { $1 }

sig_or_ass :: { [Loc CstDecl] }
  : evar_or_op '::' sig_type
      { [at $1 (CSigE (toEVar $1) $3)] }
  | evar_or_op atom_exprs '=' expr opt_where_decls
      { [at $1 (CAssE (toEVar $1) $2 $4 $5)] }
  | evar_or_op atom_exprs guard_clauses ':' expr opt_where_decls
      { [at $1 (CGuardedAssE (toEVar $1) $2 $3 $5 $6)] }
  | evar_or_op refut_clauses opt_where_decls
      { [at $1 (CRefutAssE (toEVar $1) $2 $3)] }

-- Refutable-pattern clauses: `| p1 ... pn = body`, one or more, patterns
-- parsed as expressions (narrowed to patterns in Desugar). Clauses are
-- gathered without a VSEMI separator: the conventional multi-line layout
-- indents continuation clauses deeper than the function name, so the
-- layout processor inserts no VSEMI between them, and the VSEMI that
-- terminates the whole definition separates it from the next top-level
-- declaration (unlike guard_clauses, this list has no `:` terminator, so
-- absorbing a VSEMI here would greedily swallow that separator).
refut_clauses :: { [([Loc CstExpr], Loc CstExpr)] }
  : refut_clause                          { [$1] }
  | refut_clauses refut_clause            { $1 ++ [$2] }

-- A clause body is either a plain expression (`= body`) or a `?`-guard with
-- a mandatory `:` default (`? c1 = b1 ... : default`), mirroring the plain
-- vs guarded function-definition forms above. The guarded body is built as
-- a CGuardExprE -- the same node the standalone `guard_expr` produces -- so
-- desugaring reuses `desugarGuards` unchanged; pattern-bound variables reach
-- the guard through the clause's projection LetE. The VSEMI variant absorbs
-- a layout separator inserted before an aligned `:` (as `guard_expr` does).
refut_clause :: { ([Loc CstExpr], Loc CstExpr) }
  : '|' atom_exprs1 '=' expr              { ($2, $4) }
  | '|' atom_exprs1 guard_clauses ':' expr
      { ($2, Loc (fst (head $3) <-> $5) (CGuardExprE $3 $5)) }
  | '|' atom_exprs1 guard_clauses VSEMI ':' expr
      { ($2, Loc (fst (head $3) <-> $6) (CGuardExprE $3 $6)) }

guard_clauses :: { [(Loc CstExpr, Loc CstExpr)] }
  : guard_clause                          { [$1] }
  | guard_clauses guard_clause            { $1 ++ [$2] }
  -- Absorb layout-inserted VSEMIs between aligned `?`-clauses, e.g. when a
  -- multi-line guard appears as a do-stmt at the do-block's indent column.
  | guard_clauses VSEMI guard_clause      { $1 ++ [$3] }

guard_clause :: { (Loc CstExpr, Loc CstExpr) }
  : '?' expr '=' expr              { ($2, $4) }

--------------------------------------------------------------------
-- Module names
--------------------------------------------------------------------

module_name :: { Text }
  : module_parts             { T.intercalate "." $1 }

module_parts :: { [Text] }
  : module_comp                        { [$1] }
  | module_parts '.' module_comp       { $1 ++ [$3] }
  | module_parts GDOT module_comp      { $1 ++ [$3] }
  | module_parts GDOTCHAIN module_comp { $1 ++ [$3] }

module_comp :: { Text }
  : LOWER                              { getName $1 }
  | module_comp '-' LOWER              { $1 <> "-" <> getName $3 }

--------------------------------------------------------------------
-- Exports
--------------------------------------------------------------------

exports :: { CstExport }
  : '*'                     { CstExportAll $1 }
  | export_list             { CstExportMany $1 }
  | {- empty -}             { CstExportMany [] }

export_list :: { [Located] }
  : export_item                      { [$1] }
  | export_list ',' export_item      { $1 ++ [$3] }

export_item :: { Located }
  : symbol              { $1 }

symbol :: { Located }
  : LOWER               { $1 }
  | '(' operator_name ')' { $2 }
  | '(' '-' ')'          { $2 }
  | '(' '.' ')'          { $2 }
  | UPPER               { $1 }

--------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------

import_decl :: { Loc CstDecl }
  : 'import' import_target import_rest
      {% $3 $1 $2 }

import_target :: { Text }
  : import_module_name               { $1 }
  | GDOT module_name                 { "." <> $2 }

-- What follows the module name: an optional namespace (MOD-19), then a
-- selector or a `hiding` list (MOD-22). `hiding` is a keyword only here.
import_rest :: { Located -> Text -> P (Loc CstDecl) }
  : opt_import_list
      { \kw m -> return (at kw (CImpE (Import (MV m) $1 [] Nothing))) }
  | 'as' UPPER opt_import_list
      { \kw m -> return (at kw (CImpE (Import (MV m) $3 [] (Just (EV (getName $2)))))) }
  | LOWER '(' hiding_items ')'
      { \kw m -> hidingKeyword $1 >> return (at kw (CImpE (Import (MV m) Nothing $3 Nothing))) }
  | 'as' UPPER LOWER '(' hiding_items ')'
      { \kw m -> hidingKeyword $3 >> return (at kw (CImpE (Import (MV m) Nothing $5 (Just (EV (getName $2)))))) }
  | LOWER '(' ')'
      { \_ _ -> hidingKeyword $1 >> emptyHidingError $1 }
  | 'as' UPPER LOWER '(' ')'
      { \_ _ -> hidingKeyword $3 >> emptyHidingError $3 }
  | 'as' LOWER opt_import_list
      { \_ _ -> lowercaseAliasError $2 }

hiding_items :: { [Symbol] }
  : hiding_item                            { [$1] }
  | hiding_items ',' hiding_item           { $1 ++ [$3] }

hiding_item :: { Symbol }
  : LOWER                              { TermSymbol (EV (getName $1)) }
  | '(' operator_name ')'              { TermSymbol (EV (getOp $2)) }
  | '(' '-' ')'                        { TermSymbol (EV "-") }
  | '(' '.' ')'                        { TermSymbol (EV ".") }
  | UPPER                              { TypeSymbol (TV (getName $1)) }

-- | Module names in import context allow an optional namespace prefix: owner/name
import_module_name :: { Text }
  : module_comp '/' module_name      { $1 <> "/" <> $3 }
  | module_name                      { $1 }

opt_import_list :: { Maybe [AliasedSymbol] }
  : {- empty -}                            { Nothing }
  | '(' ')'                                { Just [] }
  | '(' import_items ')'                   { Just $2 }

import_items :: { [AliasedSymbol] }
  : import_item                            { [$1] }
  | import_items ',' import_item           { $1 ++ [$3] }

import_item :: { AliasedSymbol }
  : LOWER                              { AliasedTerm (EV (getName $1)) (EV (getName $1)) }
  | LOWER 'as' LOWER                   { AliasedTerm (EV (getName $1)) (EV (getName $3)) }
  | '(' operator_name ')' 'as' LOWER   { AliasedTerm (EV (getOp $2)) (EV (getName $5)) }
  | '(' operator_name ')'              { AliasedTerm (EV (getOp $2)) (EV (getOp $2)) }
  | '(' '-' ')' 'as' LOWER            { AliasedTerm (EV "-") (EV (getName $5)) }
  | '(' '-' ')'                        { AliasedTerm (EV "-") (EV "-") }
  | '(' '.' ')' 'as' LOWER            { AliasedTerm (EV ".") (EV (getName $5)) }
  | '(' '.' ')'                        { AliasedTerm (EV ".") (EV ".") }
  | UPPER                              { AliasedType (TV (getName $1)) (TV (getName $1)) }
  | UPPER 'as' UPPER                   { AliasedType (TV (getName $1)) (TV (getName $3)) }

--------------------------------------------------------------------
-- Type definitions
--------------------------------------------------------------------

typedef_decl :: { Loc CstDecl }
  : 'type' UPPER '=>' form_typedef_term '=' concrete_rhs
      { at $1 (CTypE (CstTypeAlias (Just $2) $4 $6)) }
  | 'type' LOWER '=>' form_typedef_term '=' concrete_rhs
      { at $1 (CTypE (CstTypeAlias (Just $2) $4 $6)) }
  | 'type' UPPER typedef_params '=' type
      { at $1 (CTypE (CstTypeAlias Nothing (TV (getName $2), $3) ($5, False))) }
  | 'type' UPPER typedef_params
      { at $1 (CTypE (CstTypeAliasForward (TV (getName $2), $3))) }
  | 'type' '(' UPPER typedef_params ')' '=' type
      { at $1 (CTypE (CstTypeAlias Nothing (TV (getName $3), $4) ($7, False))) }
  | 'type' '(' UPPER typedef_params ')'
      { at $1 (CTypE (CstTypeAliasForward (TV (getName $3), $4))) }
  | 'newtype' UPPER typedef_params '=' rep_open type opt_deriving
      {% repClose >> return (at $1 (CTypE (CstNewtype (TV (getName $2), $3) $6 $7))) }
  | 'newtype' '(' UPPER typedef_params ')' '=' rep_open type opt_deriving
      {% repClose >> return (at $1 (CTypE (CstNewtype (TV (getName $3), $4) $8 $9))) }
  -- @newtype X@ / @newtype (X a)@ with no RHS is a built-in primitive
  -- declaration: nominal, opaque, owns its per-language forms. Reuses
  -- 'CstTypeAliasForward' since the desugar is identical
  -- (TypedefPrimitive). The 'newtype' keyword reads better than 'type'
  -- for these declarations because primitives behave structurally like
  -- newtypes (no typeclass inheritance, own per-language forms).
  | 'newtype' UPPER typedef_params
      { at $1 (CTypE (CstTypeAliasForward (TV (getName $2), $3))) }
  | 'newtype' '(' UPPER typedef_params ')'
      { at $1 (CTypE (CstTypeAliasForward (TV (getName $3), $4))) }
  -- A `data` declaration: a closed set of constructors, each with zero or
  -- more argument types.
  | 'data' UPPER typedef_params data_ctors opt_deriving
      {% fmap (at $1 . CTypE) (dataDecl $2 $3 $4 $5) }
  | 'data' '(' UPPER typedef_params ')' data_ctors opt_deriving
      {% fmap (at $1 . CTypE) (dataDecl $3 $4 $6 $7) }
  -- Bind the type to a native form the target language already has, the
  -- same way `type Lang => X = "..."` does.
  | 'data' UPPER '=>' form_typedef_term '=' concrete_rhs
      { at $1 (CTypE (CstTypeAlias (Just $2) $4 $6)) }
  | 'data' LOWER '=>' form_typedef_term '=' concrete_rhs
      { at $1 (CTypE (CstTypeAlias (Just $2) $4 $6)) }
  | nam_type typedef_term 'where' VLBRACE nam_entry_list_loc VRBRACE
      {% checkRecordTypeKeys (fst $1) $5 >> return (at (fst $1) (CTypE (CstNamTypeWhere (snd $1) $2 $5 []))) }
  -- A record's deriving clause precedes its field block.
  | nam_type typedef_term deriving_clause 'where' VLBRACE nam_entry_list_loc VRBRACE
      {% checkRecordTypeKeys (fst $1) $6 >> return (at (fst $1) (CTypE (CstNamTypeWhere (snd $1) $2 $6 $3))) }
  | nam_type typedef_term '=' nam_constructor opt_nam_entries
      {% checkRecordTypeKeys (fst $1) $5 >> return (at (fst $1) (CTypE (CstNamTypeLegacy Nothing (snd $1) $2 $4 $5))) }
  | nam_type UPPER '=>' form_typedef_term '=' nam_constructor opt_nam_entries
      {% checkRecordTypeKeys (fst $1) $7 >> return (at (fst $1) (CTypE (CstNamTypeLegacy (Just $2) (snd $1) $4 $6 $7))) }
  | nam_type LOWER '=>' form_typedef_term '=' nam_constructor opt_nam_entries
      {% checkRecordTypeKeys (fst $1) $7 >> return (at (fst $1) (CTypE (CstNamTypeLegacy (Just $2) (snd $1) $4 $6 $7))) }

nam_type :: { (Located, NamType) }
  : 'record'   { ($1, NamRecord) }
  | 'object'   { ($1, NamObject) }

-- Constructor for a named-type definition (record/object). For the
-- STRING form (a concrete language-specific type), optional positional
-- args may follow (e.g. `"container_t<$1>" a`), parallel to the type-
-- alias `concrete_rhs` syntax. The args are restricted to a non-`{`
-- subset so they don't clash with the `{...}` field-list of
-- `opt_nam_entries`.
nam_constructor :: { (Text, Bool, [TypeU]) }
  : STRING nam_constructor_args   { (getString $1, True, $2) }
  | UPPER                         { (getName $1, False, []) }
  | LOWER                         { (getName $1, False, []) }

-- Each constructor carries the `=` or `|` that introduces it: a docstring
-- written above a constructor sits above that token, which is where the
-- lexer attaches it.
-- Labels in a newtype's representation are kept (DIM-9); others are
-- checked against their signature.
rep_open :: { () }
  : {- empty -}                       {% State.modify (\st -> st { psInRep = True }) }

-- The classes a declaration derives (DERIV-1).
opt_deriving :: { [(Located, Text, [TypeU])] }
  : {- empty -}                       { [] }
  | deriving_clause                   { $1 }

deriving_clause :: { [(Located, Text, [TypeU])] }
  : 'deriving' deriving_entry         { [$2] }
  | 'deriving' '(' deriving_list ')'  { $3 }

deriving_list :: { [(Located, Text, [TypeU])] }
  : deriving_entry                    { [$1] }
  | deriving_list ',' deriving_entry  { $1 ++ [$3] }

-- A class, applied to the types after the derived type (`TotalInto U8`).
deriving_entry :: { (Located, Text, [TypeU]) }
  : qual_upper deriving_args          { ($1, getName $1, $2) }

deriving_args :: { [TypeU] }
  : {- empty -}                       { [] }
  | deriving_args atom_type           { $1 ++ [$2] }

-- A capitalized name, bare or qualified by a namespace (`M.T`, MOD-20).
qual_upper :: { Located }
  : UPPER                             { $1 }
  | UPPER NSDOT UPPER                 { qualify $1 $3 }

data_ctors :: { [DataEntry] }
  : '=' data_entry                { [$2 $1] }
  | data_ctors '|' data_entry     { $1 ++ [$3 $2] }

-- A constructor, or `..T args` with an optional `hiding (C, ...)`
-- (COMP-1, COMP-2). The hiding list parses as two more arguments, the
-- word and a tuple, and is taken apart in 'inclusion'.
data_entry :: { Located -> DataEntry }
  : data_ctor                     { \lead -> let (tok, n, x) = $1 in DataMember lead tok n x }
  | OPERATOR qual_upper data_ctor_args
      {% fmap const (inclusion $1 $2 $3) }

-- A constructor with field types, or an alphabet's symbol (SUM-8).
data_ctor :: { (Located, Text, Either Word8 [TypeU]) }
  : UPPER data_ctor_args          { ($1, getName $1, Right $2) }
  | UPPER CHAR                    { ($1, getName $1, Left $2) }

data_ctor_args :: { [TypeU] }
  : {- empty -}                            { [] }
  | data_ctor_args nam_constructor_arg     { $1 ++ [$2] }

nam_constructor_args :: { [TypeU] }
  : {- empty -}                                  { [] }
  | nam_constructor_args nam_constructor_arg     { $1 ++ [$2] }

-- A restricted atom-type for STRING-constructor positional args. The
-- `{...}` cases of `atom_type` are excluded to avoid a shift/reduce
-- conflict with `opt_nam_entries`.
nam_constructor_arg :: { TypeU }
  : '(' type ')'                  { $2 }
  | '(' type ',' type_list1 ')'   { BT.tupleU ($2 : $4) }
  | '[' type ']'                  { BT.listU $2 }
  | '?' nam_constructor_arg       { OptionalU $2 }
  | qual_upper                    { VarU (TV (getName $1)) }
  | LOWER                         { VarU (TV (getName $1)) }
  | STRING                        { StrLitU (getString $1) }
  | INTEGER                       { NatLitU (getInt $1) }

opt_nam_entries :: { [(Located, Key, TypeU)] }
  : {- empty -}              { [] }
  | '{' nam_entries '}'       { $2 }

lang_token :: { Located }
  : UPPER                    { $1 }
  | LOWER                    { $1 }

typedef_term :: { (TVar, [Either (TVar, Kind) TypeU]) }
  : UPPER typedef_params              { (TV (getName $1), $2) }
  | '(' UPPER typedef_params ')'     { (TV (getName $2), $3) }

-- The type a language form gives a native form to; it may be one imported
-- under a namespace (`type Py => M.T = ...`, MOD-20).
form_typedef_term :: { (TVar, [Either (TVar, Kind) TypeU]) }
  : qual_upper typedef_params         { (TV (getName $1), $2) }
  | '(' qual_upper typedef_params ')' { (TV (getName $2), $3) }

typedef_params :: { [Either (TVar, Kind) TypeU] }
  : {- empty -}                        { [] }
  | typedef_params LOWER               { $1 ++ [Left (TV (getName $2), KindType)] }
  | typedef_params qual_upper          { $1 ++ [Right (VarU (TV (getName $2)))] }
  | typedef_params '(' LOWER '::' UPPER ')'  {% parseKindE $5 >>= \k -> return ($1 ++ [Left (TV (getName $3), k)]) }
  | typedef_params '(' type ')'        { $1 ++ [Right $3] }

nam_entry_loc :: { (Located, Key, TypeU) }
  : LOWER '::' type          { ($1, Key (getName $1), $3) }
  -- `..T args [hiding (f, ...)]` stands for the fields of T (COMP-1)
  | OPERATOR qual_upper data_ctor_args
      {% inclusionParts isLower "field" $1 $2 $3 >>= \(t, hs) -> return ($1, Key "..", encodeFieldInclusion t hs) }

nam_entry_list_loc :: { [(Located, Key, TypeU)] }
  : nam_entry_loc                              { [$1] }
  | nam_entry_list_loc VSEMI nam_entry_loc     { $1 ++ [$3] }

nam_entries :: { [(Located, Key, TypeU)] }
  : nam_entry_loc                          { [$1] }
  | nam_entries ',' nam_entry_loc          { $1 ++ [$3] }

concrete_rhs :: { (TypeU, Bool) }
  : STRING concrete_rhs_args    { (case $2 of { [] -> VarU (TV (getString $1)); ts -> AppU (VarU (TV (getString $1))) ts }, True) }
  | non_string_type             { ($1, False) }

concrete_rhs_args :: { [TypeU] }
  : {- empty -}                       { [] }
  | concrete_rhs_args atom_type       { $1 ++ [$2] }

non_string_type :: { TypeU }
  : non_string_non_fun '->' arrow_rest   { mkArrow $1 $3 }
  | non_string_non_fun            { $1 }

non_string_non_fun :: { TypeU }
  : '<' effect_row '>' non_string_add  {% mkEffectRow $1 $2 >>= \es -> return (mkEffectU es $4) }
  | '<>' non_string_add       { mkEffectU emptyEffectSet $2 }
  | non_string_add            { $1 }

non_string_add :: { TypeU }
  : non_string_add '+' non_string_mul  { NatAddU $1 $3 }
  | non_string_add '-' non_string_mul  { NatSubU $1 $3 }
  | non_string_mul                      { $1 }

non_string_mul :: { TypeU }
  : non_string_mul '*' non_string_app  { NatMulU $1 $3 }
  | non_string_mul '/' non_string_app  { NatDivU $1 $3 }
  | non_string_app                      { $1 }

non_string_app :: { TypeU }
  : non_string_app atom_type  { applyType $1 $2 }
  | non_string_atom           { $1 }

non_string_atom :: { TypeU }
  : '(' ')'                  { BT.unitU }
  | '(' type ')'             { $2 }
  | '(' type ',' type_list1 ')' { BT.tupleU ($2 : $4) }
  | '[' type ']'              { BT.listU $2 }
  | '?' non_string_atom       { OptionalU $2 }
  | qual_upper                { VarU (TV (getName $1)) }
  | LOWER '@' non_fun_type   {% nestedLabel $1 $3 }
  | LOWER                     { VarU (TV (getName $1)) }
  | INTEGER                   { NatLitU (getInt $1) }

--------------------------------------------------------------------
-- Typeclasses
--------------------------------------------------------------------

typeclass_decl :: { Loc CstDecl }
  : 'class' class_head 'where' VLBRACE sig_list VRBRACE
      { at $1 (CClsE $2 $5) }
  | 'class' class_head
      { at $1 (CClsE $2 []) }

-- Effect declarations. An effect is a first-class, declared,
-- importable/exportable entity (like a type or class name). Default is
-- inescapable (safe); `escapable` opts a single effect into being
-- discharge-able by a sourced handler.
--
-- Multiple effects may be declared on one line, comma-separated:
-- `effect IO, Err` desugars to `effect IO` followed by `effect Err`.
-- The `escapable` prefix applies to every name in the list.
effect_decl :: { [Loc CstDecl] }
  : 'effect' effect_name_list
      { map (\n -> at $1 (CEffE (getName n) False)) $2 }
  | 'escapable' 'effect' effect_name_list
      { map (\n -> at $1 (CEffE (getName n) True)) $3 }
  | 'effect' LOWER              {% effectNameError $2 }
  | 'escapable' 'effect' LOWER  {% effectNameError $3 }

-- Comma-separated list of effect names.  All must be UPPER; a LOWER
-- anywhere in the list triggers 'effectNameError' pointing at the
-- offending token.
effect_name_list :: { [Located] }
  : UPPER                            { [$1] }
  | effect_name_list ',' UPPER       { $1 ++ [$3] }
  | effect_name_list ',' LOWER       {% effectNameError $3 }

class_head :: { CstClassHead }
  : app_type '=>' app_type
      { CCHConstrained $1 $3 }
  | '(' class_constraints ')' '=>' app_type
      { CCHMultiConstrained $2 $5 }
  | app_type
      { CCHSimple $1 }

class_constraints :: { [Constraint] }
  : single_constraint                            { [$1] }
  | class_constraints ',' single_constraint      { $1 ++ [$3] }

sig_list :: { [CstSigItem] }
  : signature                     { [$1] }
  | sig_list VSEMI signature      { $1 ++ [$3] }

signature :: { CstSigItem }
  : evar_or_op '::' sig_type
      { CstSigItem (locPos $1) (toEVar $1) $3 }

--------------------------------------------------------------------
-- Instances
--------------------------------------------------------------------

instance_decl :: { [Loc CstDecl] }
  : 'instance' instance_context instance_heads 'where' VLBRACE instance_items VRBRACE
      { [at $1 (CIstE $2 cn ts (concat $6)) | (cn, ts) <- $3] }
  | 'instance' instance_context instance_heads
      { [at $1 (CIstE $2 cn ts []) | (cn, ts) <- $3] }
  | 'instance' instance_heads 'where' VLBRACE instance_items VRBRACE
      { [at $1 (CIstE [] cn ts (concat $5)) | (cn, ts) <- $2] }
  | 'instance' instance_heads
      { [at $1 (CIstE [] cn ts []) | (cn, ts) <- $2] }

-- The constraints an instance's body may assume: @instance Eq a => Eq [a]@.
instance_context :: { [Constraint] }
  : single_constraint '=>'                       { [$1] }
  | '(' class_constraints ')' '=>'               { $2 }

instance_heads :: { [(ClassName, [TypeU])] }
  : qual_upper types1                         { [(ClassName (getName $1), $2)] }
  | instance_heads ',' qual_upper types1      { $1 ++ [(ClassName (getName $3), $4)] }

instance_items :: { [[Loc CstDecl]] }
  : instance_item                        { [$1] }
  | instance_items VSEMI instance_item   { $1 ++ [$3] }

instance_item :: { [Loc CstDecl] }
  : source_decl             { $1 False }
  | '%inline' source_decl   { $2 True }
  | sig_or_ass              { $1 }

--------------------------------------------------------------------
-- Fixity declarations
--------------------------------------------------------------------

fixity_decl :: { Loc CstDecl }
  : 'infixl' INTEGER operator_names
      {% checkFixityPrecedence $2 >> return (at $1 (CFixE InfixL (fromInteger (getInt $2)) $3)) }
  | 'infixr' INTEGER operator_names
      {% checkFixityPrecedence $2 >> return (at $1 (CFixE InfixR (fromInteger (getInt $2)) $3)) }
  | 'infix' INTEGER operator_names
      {% checkFixityPrecedence $2 >> return (at $1 (CFixE InfixN (fromInteger (getInt $2)) $3)) }

operator_names :: { [EVar] }
  : operator_ref                         { [$1] }
  | operator_names ',' operator_ref      { $1 ++ [$3] }

operator_ref :: { EVar }
  : '(' operator_name ')'     { EV (getOp $2) }
  | '(' '-' ')'               { EV "-" }
  | '(' '.' ')'               { EV "." }
  | operator_name              { EV (getOp $1) }
  | '.'                        { EV "." }
  | '-'                        { EV "-" }
  | LOWER                      { EV (getName $1) }

--------------------------------------------------------------------
-- Source declarations
--------------------------------------------------------------------

-- Applied to whether the declaration is marked `%inline`.
source_decl :: { Bool -> [Loc CstDecl] }
  : 'source' lang_token opt_from '(' source_items ')'
      { \inl -> [at $1 (CSrcOldE $2 $3 (map (inlineItem inl) (leadItem (locPos $4) $5)))] }
  | 'source' lang_token opt_from 'where' VLBRACE source_new_items VRBRACE
      { \inl -> [at $1 (CSrcNewE $2 $3 (map (inlineItem inl) $6))] }

opt_from :: { Maybe Text }
  : {- empty -}                    { Nothing }
  | 'from' STRING                  { Just (getString $2) }

source_items :: { [CstSrcItem] }
  : source_item                          { [$1] }
  | source_items ',' source_item         { $1 ++ leadItem (locPos $2) [$3] }

-- An item's docstrings are filed above its first token or above the
-- separator before it.
source_item :: { CstSrcItem }
  : STRING                              { listItem (locPos $1) False (getString $1) Nothing }
  | STRING 'as' LOWER                   { listItem (locPos $1) False (getString $1) (Just (getName $3)) }
  | STRING 'as' UPPER                   { listItem (locPos $1) False (getString $1) (Just (getName $3)) }
  | STRING 'as' source_op               { listItem (locPos $1) False (getString $1) (Just (snd $3)) }
  | source_op                           { listItem (fst $1) False (snd $1) Nothing }
  | source_op 'as' source_op            { listItem (fst $1) False (snd $1) (Just (snd $3)) }
  | source_op 'as' LOWER               { listItem (fst $1) False (snd $1) (Just (getName $3)) }
  | source_op 'as' UPPER               { listItem (fst $1) False (snd $1) (Just (getName $3)) }
  -- Backtick-quoted foreign name: `text` forces the sourced binding to
  -- be treated as an infix operator whose emitted string is <text>.
  -- The alias is required (there is no useful "morloc-side name" for a
  -- keyword like `and`, so the user must supply e.g. `and` as (&&)).
  | BACKTICK 'as' source_op             { listItem (locPos $1) True (getBacktick $1) (Just (snd $3)) }
  | BACKTICK 'as' LOWER                 { listItem (locPos $1) True (getBacktick $1) (Just (getName $3)) }
  | BACKTICK 'as' UPPER                 { listItem (locPos $1) True (getBacktick $1) (Just (getName $3)) }

source_op :: { (Pos, Text) }
  : '(' operator_name ')'              { (locPos $1, getOp $2) }
  | '(' '-' ')'                        { (locPos $1, "-") }
  | '(' '.' ')'                        { (locPos $1, ".") }

source_new_items :: { [CstSrcItem] }
  : source_new_item                          { [$1] }
  | source_new_items VSEMI source_new_item   { $1 ++ [$3] }

source_new_item :: { CstSrcItem }
  : '%inline' source_new_term         { let (b, n, p) = $2 in CstSrcItem [locPos $1] p True b n Nothing }
  | source_new_term                   { let (b, n, p) = $1 in CstSrcItem [] p False b n Nothing }

source_new_term :: { (Bool, Text, Pos) }
  : LOWER                             { (False, getName $1, locPos $1) }
  | '(' operator_name ')'            { (False, getOp $2, locPos $1) }
  | '(' '-' ')'                      { (False, "-", locPos $1) }
  | '(' '.' ')'                      { (False, ".", locPos $1) }
  | BACKTICK                          { (True, getBacktick $1, locPos $1) }

--------------------------------------------------------------------
-- Expressions
--------------------------------------------------------------------

expr :: { Loc CstExpr }
  : let_expr                { $1 }
  | lambda_expr             { $1 }
  | guard_expr              { $1 }
  | match_expr              { $1 }
  | infix_expr              { $1 }
  | infix_expr '::' type    { at $2 (CAnnE $1 $3) }

-- `match scrutinee | p = b ...`: the scrutinee is an infix_expr rather than
-- a full expr so a `let`, lambda or guard cannot silently swallow the
-- clauses; those forms need parentheses. Clause gathering reuses
-- `refut_clauses`, which absorbs no VSEMI, so the layout separator that
-- ends the enclosing statement also ends the match.
match_expr :: { Loc CstExpr }
  : 'match' infix_expr refut_clauses
      { Loc ($1 <-> snd (last $3)) (CMatchE $2 $3) }

guard_expr :: { Loc CstExpr }
  : guard_clauses ':' expr
      { Loc (fst (head $1) <-> $3) (CGuardExprE $1 $3) }
  -- Absorb a layout-inserted VSEMI between the last `?`-clause and the `:`
  -- branch when both are at the same indent inside a do-block (or let).
  | guard_clauses VSEMI ':' expr
      { Loc (fst (head $1) <-> $4) (CGuardExprE $1 $4) }

let_expr :: { Loc CstExpr }
  : 'let' VLBRACE let_bindings VRBRACE 'in' expr
      { at $1 (CLetE $3 $6) }
  | 'let' VLBRACE let_bindings VRBRACE let_expr
      { at $1 (CLetE $3 $5) }
  | 'let' '{' let_bindings_explicit '}' 'in' expr
      { at $1 (CLetE $3 $6) }
  | 'let' '{' let_bindings_explicit '}' let_expr
      { at $1 (CLetE $3 $5) }

let_bindings :: { [(Loc CstExpr, Loc CstExpr)] }
  : let_binding                        { [$1] }
  | let_bindings VSEMI let_binding     { $1 ++ [$3] }

let_bindings_explicit :: { [(Loc CstExpr, Loc CstExpr)] }
  : let_binding                              { [$1] }
  | let_bindings_explicit ';' let_binding    { $1 ++ [$3] }

let_binding :: { (Loc CstExpr, Loc CstExpr) }
  : atom_expr '=' expr                 { ($1, $3) }
  | LOWER guard_clauses ':' expr
      { (at $1 (CVarE (EV (getName $1))), Loc ($1 <-> $4) (CGuardExprE $2 $4)) }

lambda_expr :: { Loc CstExpr }
  : '\\' atom_exprs1 '->' expr
      { at $1 (CLamE $2 $4) }

infix_expr :: { Loc CstExpr }
  : operand                  { $1 }
  | operand operator_name expr
      { at $2 (CBopE $1 $2 $3) }
  | operand '-' expr
      { at $2 (CBopE $1 $2 $3) }
  | operand '.' expr
      { at $2 (CBopE $1 $2 $3) }

operand :: { Loc CstExpr }
  : app_expr                 { $1 }
  -- Prefix unary minus: -x, -(1+x), -(f x) etc. desugar to `negate _`.
  -- Literal forms like -1 are produced as atomic numeric tokens by the lexer
  -- in unary positions, so they do not reach this production. The form `- 1`
  -- (with whitespace between dash and digit) routes through here as well and
  -- becomes `negate 1`.
  | '-' app_expr             { at $1 (CAppE (at $1 (CVarE (EV "negate"))) [$2]) }

app_expr :: { Loc CstExpr }
  : atom_expr                      { $1 }
  | atom_expr atom_exprs1          { Loc ($1 <-> last $2) (CAppE $1 $2) }

atom_exprs1 :: { [Loc CstExpr] }
  : atom_expr                      { [$1] }
  | atom_exprs1 atom_expr          { $1 ++ [$2] }

atom_expr :: { Loc CstExpr }
  : paren_expr                { $1 }
  | getter_expr               { $1 }
  | string_expr               { $1 }
  | bool_expr                 { $1 }
  | num_expr                  { $1 }
  | list_expr                 { $1 }
  | record_expr               { $1 }
  | var_expr                  { $1 }
  | do_expr                   { $1 }
  | null_expr                 { $1 }
  | intrinsic_expr            { $1 }
  | wildcard_expr             { $1 }
  | as_expr                   { $1 }
  | force_expr                { $1 }

-- '!' e -- eval sugar, tight prefix so `bar !x` = `bar (!x)` and `!!x` = `!(!x)`.
force_expr :: { Loc CstExpr }
  : '!' atom_expr             { Loc ($1 <-> $2) (CForceE $2) }

-- Legal only in binding positions; rejected elsewhere in Desugar.
wildcard_expr :: { Loc CstExpr }
  : '_'                       { at $1 CUnderscoreE }

as_expr :: { Loc CstExpr }
  : LOWER '@' atom_expr
      { Loc ($1 <-> $3) (CAsE (EV (getName $1)) $3) }

null_expr :: { Loc CstExpr }
  : 'Null'                    { at $1 CNullE }

intrinsic_expr :: { Loc CstExpr }
  : INTRINSIC                 { at $1 (CIntrinsicE (getIntrinsicName $1)) }

paren_expr :: { Loc CstExpr }
  : '(' ')'                   { at $1 CUniE }
  | '(' operator_name ')'     { at $1 (CVarE (EV (getOp $2))) }
  | '(' '-' ')'               { at $1 (CVarE (EV "-")) }
  | '(' '.' ')'               { at $1 (CVarE (EV ".")) }
  | '(' operator_name expr ')'
      { Loc ($1 <-> $4) (CRightSecE $2 $3) }
  | '(' '.' expr ')'
      { Loc ($1 <-> $4) (CRightSecE $2 $3) }
  | '(' operand operator_name ')'
      { Loc ($1 <-> $4) (CLeftSecE $2 $3) }
  | '(' operand '-' ')'
      { Loc ($1 <-> $4) (CLeftSecE $2 $3) }
  | '(' operand '.' ')'
      { Loc ($1 <-> $4) (CLeftSecE $2 $3) }
  | '(' expr ')'              { Loc ($1 <-> $3) (CParenE $2) }
  | '(' expr ',' expr_list1 ')' { Loc ($1 <-> $5) (CTupE ($2 : $4)) }

expr_list1 :: { [Loc CstExpr] }
  : expr                       { [$1] }
  | expr_list1 ',' expr        { $1 ++ [$3] }

record_expr :: { Loc CstExpr }
  : '{' record_entries '}'    {% checkRecordKeys $2 >> return (Loc ($1 <-> $3) (CNamE $2)) }

record_entries :: { [(Key, Loc CstExpr)] }
  : record_entry                         { [$1] }
  | record_entries ',' record_entry      { $1 ++ [$3] }

record_entry :: { (Key, Loc CstExpr) }
  : LOWER '=' expr                       { (Key (getName $1), $3) }

list_expr :: { Loc CstExpr }
  : '[' ']'                   { Loc ($1 <-> $2) (CLstE []) }
  | '[' expr_list1 ']'        { Loc ($1 <-> $3) (CLstE $2) }

do_expr :: { Loc CstExpr }
  : 'do' VLBRACE do_stmts VRBRACE     { Loc ($1 <-> $4) (CDoE $3) }
  | 'do' '{' do_stmts_explicit '}'    { Loc ($1 <-> $4) (CDoE $3) }

do_stmts :: { [CstDoStmt] }
  : do_stmt                   { $1 }
  | do_stmts VSEMI do_stmt    { $1 ++ $3 }

do_stmts_explicit :: { [CstDoStmt] }
  : do_stmt                              { $1 }
  | do_stmts_explicit ';' do_stmt        { $1 ++ $3 }

do_stmt :: { [CstDoStmt] }
  : atom_expr '<-' expr        { [CstDoBind $1 $3] }
  -- A refutable bind: `Ok x <- e`. The left side parses as an application
  -- so a constructor pattern with fields is expressible; Desugar narrows
  -- it to a pattern and rejects anything that is not one.
  | atom_expr atom_exprs1 '<-' expr
      { [CstDoBind (Loc ($1 <-> last $2) (CAppE $1 $2)) $4] }
  | 'let' VLBRACE let_bindings VRBRACE
      { [CstDoLet p e | (p, e) <- $3] }
  | expr                       { [CstDoBare $1] }

getter_expr :: { Loc CstExpr }
  : GDOT accessor_body      { at $1 (CAccessorE $2) }
  | GDOTCHAIN accessor_body { at $1 (CAccessorE $2) }

accessor_body :: { CstAccessorBody }
  : LOWER accessor_tail                       { CABKey (getName $1) $2 }
  | INTEGER accessor_tail                     { CABIdx (fromInteger (getInt $1)) $2 }
  | '(' grouped_accessors ')'                 { CABGroup $2 }
  | '[' bracket_axes ']' accessor_tail        { CABBracket $2 $4 }

accessor_tail :: { CstAccessorTail }
  : {- empty -}                   { CATEnd }
  | '=' expr                      { CATSet $2 }
  | GDOTCHAIN accessor_body       { CATChain $2 }

grouped_accessors :: { [CstAccessorBody] }
  : grouped_accessor                          { [$1] }
  | grouped_accessors ',' grouped_accessor   { $1 ++ [$3] }

grouped_accessor :: { CstAccessorBody }
  : GDOT accessor_body      { $2 }
  | GDOTCHAIN accessor_body { $2 }

bracket_axes :: { [CstBracketAxis] }
  : bracket_axis                              { [$1] }
  | bracket_axes ',' bracket_axis             { $1 ++ [$3] }

-- Python-style axis: either a single index expression, or a start:stop[:step]
-- slice with every component optional. Each branch is enumerated explicitly to
-- keep the grammar LALR(1)-friendly; epsilon-productions for the slice bounds
-- would force Happy to predict on a one-token lookahead that doesn't tell it
-- whether a leading expr is coming.
bracket_axis :: { CstBracketAxis }
  : expr                              { BAxIdx $1 }
  | expr ':'                          { BAxSlice (Just $1) Nothing Nothing }
  | expr ':' expr                     { BAxSlice (Just $1) (Just $3) Nothing }
  | expr ':' ':'                      { BAxSlice (Just $1) Nothing Nothing }
  | expr ':' ':' expr                 { BAxSlice (Just $1) Nothing (Just $4) }
  | expr ':' expr ':'                 { BAxSlice (Just $1) (Just $3) Nothing }
  | expr ':' expr ':' expr            { BAxSlice (Just $1) (Just $3) (Just $5) }
  | ':'                               { BAxSlice Nothing Nothing Nothing }
  | ':' expr                          { BAxSlice Nothing (Just $2) Nothing }
  | ':' ':'                           { BAxSlice Nothing Nothing Nothing }
  | ':' ':' expr                      { BAxSlice Nothing Nothing (Just $3) }
  | ':' expr ':'                      { BAxSlice Nothing (Just $2) Nothing }
  | ':' expr ':' expr                 { BAxSlice Nothing (Just $2) (Just $4) }

var_expr :: { Loc CstExpr }
  : UPPER NSDOT LOWER         { Loc ($1 <-> $3) (CVarE (EV (getName $1 <> "." <> getName $3))) }
  | LOWER                     { at $1 (CVarE (EV (getName $1))) }
  -- An UPPER name in expression position is a `data` constructor. A
  -- constructor imported under a namespace is spelled `M.Red`, the same
  -- dotted term the namespace gives every other imported name.
  | UPPER NSDOT UPPER         { Loc ($1 <-> $3) (CVarE (EV (getName $1 <> "." <> getName $3))) }
  | UPPER                     { at $1 (CVarE (EV (getName $1))) }

bool_expr :: { Loc CstExpr }
  : 'True'                     { at $1 (CLogE True) }
  | 'False'                    { at $1 (CLogE False) }

num_expr :: { Loc CstExpr }
  : INTEGER                    { at $1 (CIntE (getInt $1)) }
  | FLOAT                      { at $1 (CRealE (RealFinite (getFloat $1))) }
  | INF                        { at $1 (CRealE RealPosInf) }
  | NEGINF                     { at $1 (CRealE RealNegInf) }
  | NAN                        { at $1 (CRealE RealNaN) }

string_expr :: { Loc CstExpr }
  : STRING                     { at $1 (CStrE (getString $1)) }
  | interp_string              { $1 }

interp_string :: { Loc CstExpr }
  : STRSTART interp_body STREND
      { Loc ($1 <-> $3) (CInterpE (getString $1) (fst $2) (snd $2) (getString $3)) }

interp_body :: { ([Loc CstExpr], [Text]) }
  : INTERPOPEN expr INTERPCLOSE
      { ([$2], []) }
  | interp_body STRMID INTERPOPEN expr INTERPCLOSE
      { let (es, ms) = $1 in (es ++ [$4], ms ++ [getString $2]) }

--------------------------------------------------------------------
-- Types
--------------------------------------------------------------------

type :: { TypeU }
  : arrow_rest               { $1 }

-- An arrow chain is one parameter list, parenthesized or not (HOST-4).
fun_type :: { TypeU }
  : non_fun_type '->' arrow_rest   { mkArrow $1 $3 }

arrow_rest :: { TypeU }
  : fun_type                 { $1 }
  | non_fun_type             { $1 }

non_fun_type :: { TypeU }
  : '<' effect_row '>' add_type  {% mkEffectRow $1 $2 >>= \es -> return (mkEffectU es $4) }
  | '<>' add_type             { mkEffectU emptyEffectSet $2 }
  | add_type                  { $1 }

add_type :: { TypeU }
  : add_type '+' mul_type     { NatAddU $1 $3 }
  | add_type '-' mul_type     { NatSubU $1 $3 }
  | mul_type                  { $1 }

mul_type :: { TypeU }
  : mul_type '*' app_type     { NatMulU $1 $3 }
  | mul_type '/' app_type     { NatDivU $1 $3 }
  | app_type                  { $1 }

app_type :: { TypeU }
  : app_type atom_type        { applyType $1 $2 }
  | atom_type                 { $1 }

atom_type :: { TypeU }
  : '(' ')'                  { BT.unitU }
  | '(' type ')'             { $2 }
  | '(' type ',' type_list1 ')' { BT.tupleU ($2 : $4) }
  | '[' type ']'              { BT.listU $2 }
  | '?' atom_type             { OptionalU $2 }
  | '{' '}'                   { RecEmptyU }
  | '{' rec_entries '}'       { foldr (\(k, t) rest -> RecExtendU k t rest) RecEmptyU $2 }
  -- Type-level list literal of Str elements: `['x, 'y]` parses to
  -- ListLitU [StrLitU "x", StrLitU "y"]. Tick-prefix is the disambiguator
  -- between value-level list type `[Int]` (still BT.listU Int) and the
  -- new type-level list literal. TICKNAME is intentionally NOT a
  -- standalone @atom_type@ -- if it were, @[TICKNAME]@ would be
  -- ambiguous between @BT.listU StrLitU@ and @ListLitU [StrLitU]@. Bare
  -- ticks are admitted only at the constraint-argument level
  -- (see @constraint_arg@ below) where the surrounding context rules
  -- out the ambiguity.
  | '[' tick_list1 ']'        { ListLitU $2 }
  | qual_upper                { VarU (TV (getName $1)) }
  | LOWER '@' non_fun_type   {% nestedLabel $1 $3 }
  | LOWER                     { VarU (TV (getName $1)) }
  | STRING                    { StrLitU (getString $1) }
  | INTEGER                   { NatLitU (getInt $1) }

tick_list1 :: { [TypeU] }
  : TICKNAME                          { [StrLitU (getTickName $1)] }
  | tick_list1 ',' TICKNAME           { $1 ++ [StrLitU (getTickName $3)] }

rec_entries :: { [(Text, TypeU)] }
  : rec_entry                              { [$1] }
  | rec_entries ',' rec_entry              { $1 ++ [$3] }

rec_entry :: { (Text, TypeU) }
  : LOWER '=' non_fun_type                 { (getName $1, $3) }
  | LOWER '::' non_fun_type                {% recLiteralColonColonError $1 }

type_list1 :: { [TypeU] }
  : type                      { [$1] }
  | type_list1 ',' type       { $1 ++ [$3] }

types1 :: { [TypeU] }
  : atom_type                  { [$1] }
  | types1 atom_type           { $1 ++ [$2] }

-- An effect row: comma-separated UPPER labels plus at most one LOWER
-- tail variable (validated by 'mkEffectRow'). `<...>` is effects-only;
-- the bare `<a>` existential-hole syntax was removed.
effect_row :: { [Either EffectLabel TVar] }
  : effect_item                     { [$1] }
  | effect_row ',' effect_item      { $1 ++ [$3] }

effect_item :: { Either EffectLabel TVar }
  : UPPER    { Left (getName $1) }
  | LOWER    { Right (TV (getName $1)) }

--------------------------------------------------------------------
-- Constraints and signature types
--------------------------------------------------------------------

sig_type :: { CstSigType }
  : sig_fun_args '=>' sig_fun_args
      {% sigLabels (Just $1) $3 >> return (CstSigType (Just $1) $3) }
  | sig_fun_args
      {% sigLabels Nothing $1 >> return (CstSigType Nothing $1) }

sig_fun_args :: { [(Pos, TypeU)] }
  : pos_non_fun_type '->' sig_fun_args  { $1 : $3 }
  | pos_non_fun_type                     { [$1] }

pos_non_fun_type :: { (Pos, TypeU) }
  : '<' effect_row '>' pos_add_type  {% mkEffectRow $1 $2 >>= \es -> return (locPos $1, mkEffectU es (snd $4)) }
  | '<>' pos_add_type  { (locPos $1, mkEffectU emptyEffectSet (snd $2)) }
  | pos_add_type       { $1 }

pos_add_type :: { (Pos, TypeU) }
  : pos_add_type '+' mul_type  { (fst $1, NatAddU (snd $1) $3) }
  | pos_add_type '-' mul_type  { (fst $1, NatSubU (snd $1) $3) }
  | pos_mul_type                { $1 }

pos_mul_type :: { (Pos, TypeU) }
  : pos_mul_type '*' app_type  { (fst $1, NatMulU (snd $1) $3) }
  | pos_mul_type '/' app_type  { (fst $1, NatDivU (snd $1) $3) }
  | pos_app_type                { $1 }

pos_app_type :: { (Pos, TypeU) }
  : pos_app_type atom_type  { (fst $1, applyType (snd $1) $2) }
  | pos_atom_type            { $1 }

pos_atom_type :: { (Pos, TypeU) }
  : '(' ')'                     { (locPos $1, BT.unitU) }
  | '(' type ')'                { (locPos $1, $2) }
  | '(' type ',' type_list1 ')' { (locPos $1, BT.tupleU ($2 : $4)) }
  | '[' type ']'                { (locPos $1, BT.listU $2) }
  | '?' pos_atom_type            { (locPos $1, OptionalU (snd $2)) }
  | '{' '}'                      { (locPos $1, RecEmptyU) }
  | '{' rec_entries '}'          { (locPos $1, foldr (\(k, t) rest -> RecExtendU k t rest) RecEmptyU $2) }
  | qual_upper                  { (locPos $1, VarU (TV (getName $1))) }
  | LOWER '@' non_fun_type      {% fmap (\t -> (locPos $1, t)) (nestedLabel $1 $3) }
  | LOWER                       { (locPos $1, VarU (TV (getName $1))) }
  | STRING                      { (locPos $1, StrLitU (getString $1)) }
  | INTEGER                     { (locPos $1, NatLitU (getInt $1)) }

single_constraint :: { Constraint }
  : qual_upper types1                    { mkConstraint (getName $1) $2 }

--------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------

operator_name :: { Located }
  : OPERATOR                  { $1 }
  | '<>'                      { $1 }
  | '+'                       { $1 }
  | '*'                       { $1 }
  | '<'                       { $1 }
  | '>'                       { $1 }
  | '/'                       { $1 }

-- An operator name stands where its opening parenthesis does, which is
-- where a docstring above it is filed.
evar_or_op :: { Located }
  : LOWER                     { $1 }
  | '(' operator_name ')'     { $2 { locPos = locPos $1 } }
  | '(' '-' ')'               { $2 { locPos = locPos $1 } }
  | '(' '.' ')'               { $2 { locPos = locPos $1 } }

opt_where_decls :: { [Loc CstDecl] }
  : {- empty -}                               { [] }
  | 'where' VLBRACE where_items VRBRACE       { $3 }
  | 'where' '{' where_items_explicit '}'      { $3 }

where_items :: { [Loc CstDecl] }
  : where_item                      { $1 }
  | where_items VSEMI where_item    { $1 ++ $3 }

where_items_explicit :: { [Loc CstDecl] }
  : where_item                             { $1 }
  | where_items_explicit ';' where_item    { $1 ++ $3 }

where_item :: { [Loc CstDecl] }
  : sig_or_ass                { $1 }

-- Zero-or-more atom_expr for function-def / declaration parameter lists.
atom_exprs :: { [Loc CstExpr] }
  : {- empty -}                          { [] }
  | atom_exprs atom_expr                 { $1 ++ [$2] }

{

--------------------------------------------------------------------
-- Parser monad
--------------------------------------------------------------------

data PState = PState
  { psExpIndex    :: !Int
  , psSourceMap   :: !(Map.Map Int SrcLoc)
  , psModulePath  :: !(Maybe Path)
  , psModuleConfig :: !ModuleConfig
  , psDocMap      :: !(Map.Map Pos [Text])
  , psSourceLines :: ![Text]
  , psLangMap :: !(Map.Map T.Text Lang) -- alias -> Lang for all known languages
  , psProjectRoot :: !(Maybe Path) -- project root (directory of entry-point file)
  , psTermDocs    :: !(Map.Map EVar [Text])
  , psWarnings    :: ![Text] -- docstring warnings accumulated during desugar
  , psModuleDocs  :: !(Map.Map Int ([Text], [[Text]])) -- description and epilogues of each module, by node
  , psStreamElems :: !(Map.Map EVar TypeU) -- @collect batch type per command
  , psOwnModule :: !Bool -- the program's own module, not one of an installed package
  , psInRep :: !Bool -- inside a newtype's representation
  , psLabelSites :: ![(Text, Pos)] -- labels not yet checked against their signature
  , psMatchSites :: !(Map.Map Text MatchSite)
  , psTypeKinds :: !(Map.Map T.Text LR.TypeKinds) -- each language's generated record kinds, by canonical name
  , psDeclDocs :: !(Map.Map Int [Text]) -- prose of class, instance and effect docstrings, by node
  , psMethodLines :: !(Map.Map Int [(EVar, Int)]) -- the line of each method of a class, by node
  }
  deriving (Show)

emptyPState :: PState
emptyPState = PState 1 Map.empty Nothing defaultValue Map.empty [] Map.empty Nothing Map.empty [] Map.empty Map.empty True False [] Map.empty Map.empty Map.empty Map.empty

type P a = State.StateT PState (Either ParseError) a

--------------------------------------------------------------------
-- Token extraction helpers
--------------------------------------------------------------------

getName :: Located -> Text
getName (Located _ (TokLowerName n) _) = n
getName (Located _ (TokUpperName n) _) = n
getName (Located _ _ t) = t

-- | A namespace qualifier and the name it qualifies, as one name token.
qualify :: Located -> Located -> Located
qualify ns name =
  let txt = getName ns <> "." <> getName name
   in Located (locPos ns) (TokUpperName txt) txt

-- | The word before a parenthesized list after an import's module name.
hidingKeyword :: Located -> P ()
hidingKeyword tok
  | getName tok == "hiding" = return ()
  | otherwise = do
      srcLines <- State.gets psSourceLines
      State.lift (Left (ParseError (locPos tok) ("unexpected " ++ showToken (locToken tok)) ["'hiding'", "'as'", "'('"] srcLines True))

emptyHidingError :: Located -> P a
emptyHidingError tok = do
  srcLines <- State.gets psSourceLines
  State.lift (Left (ParseError (locPos tok) "a 'hiding' list names at least one item; drop 'hiding ()' to import everything" [] srcLines False))

lowercaseAliasError :: Located -> P a
lowercaseAliasError tok = do
  srcLines <- State.gets psSourceLines
  let nm = getName tok
      cap = T.unpack (T.toUpper (T.take 1 nm) <> T.drop 1 nm)
  State.lift (Left (ParseError (locPos tok)
    ("a namespace is capitalized: write 'as " ++ cap ++ "' and use it as '" ++ cap ++ ".name'") [] srcLines False))

getInt :: Located -> Integer
getInt (Located _ (TokInteger n) _) = n
getInt _ = 0

getFloat :: Located -> DS.Scientific
getFloat (Located _ (TokFloat d) _) = d
getFloat _ = 0

getString :: Located -> Text
getString (Located _ (TokString s) _) = s
getString (Located _ (TokStringStart s) _) = s
getString (Located _ (TokStringMid s) _) = s
getString (Located _ (TokStringEnd s) _) = s
getString (Located _ _ t) = t

getIntrinsicName :: Located -> Text
getIntrinsicName (Located _ (TokIntrinsic n) _) = n
getIntrinsicName _ = ""

-- Strip the leading tick from a TokTickName payload (the tick is in the
-- raw source text but not in the carried Text value).
getTickName :: Located -> Text
getTickName (Located _ (TokTickName n) _) = n
getTickName _ = ""

-- Payload of a backtick-quoted name (the enclosing backticks are not
-- included). Used only by source-item productions.
getBacktick :: Located -> Text
getBacktick (Located _ (TokBacktickName n) _) = n
getBacktick _ = ""

-- Parse a kind name at a typedef parameter position. Kind identifiers
-- are a fixed vocabulary (Type/Nat/Str/Rec/List/Set); anything else is
-- a source-located parse error. `List` and `Set` default their element
-- kind to Str; the surface form for @(l :: List Nat)@ is not yet
-- implemented.
parseKindE :: Located -> P Kind
parseKindE tok = case getName tok of
  "Type" -> return KindType
  "Nat"  -> return KindNat
  "Str"  -> return KindStr
  "Rec"  -> return KindRec
  "List" -> return (KindList KindStr)
  "Set"  -> return (KindSet KindStr)
  other  -> do
    srcLines <- State.gets psSourceLines
    State.lift (Left (ParseError (locPos tok)
      ("unknown kind " ++ show other
        ++ "; expected one of Type, Nat, Str, Rec, List, Set") [] srcLines False))

-- Build a Constraint, recognising primitive heads (Member / Subset /
-- Disjoint) and routing typeclass-shaped constraints to the existing
-- 'Constraint' constructor. The argument count is checked: if the head
-- is a primitive name with the wrong arity, the constraint is left in
-- the typeclass form, which downstream typecheck will diagnose.
mkConstraint :: Text -> [TypeU] -> Constraint
mkConstraint "Member" [a, s] = CMember a s
mkConstraint "Subset" [a, b] = CSubset a b
mkConstraint "Disjoint" [a, b] = CDisjoint a b
mkConstraint name ts = Constraint (ClassName name) ts

listItem :: Pos -> Bool -> Text -> Maybe Text -> CstSrcItem
listItem p isBacktick name alias = CstSrcItem [] p False isBacktick name alias

inlineItem :: Bool -> CstSrcItem -> CstSrcItem
inlineItem inl x = x {srcItemInline = inl || srcItemInline x}

leadItem :: Pos -> [CstSrcItem] -> [CstSrcItem]
leadItem p (x : rest) = x {srcItemLeadPos = p : srcItemLeadPos x} : rest
leadItem _ [] = []

getOp :: Located -> Text
getOp (Located _ (TokOperator t) _) = t
getOp (Located _ TokMinus _) = "-"
getOp (Located _ TokStar _) = "*"
getOp (Located _ TokDot _) = "."
getOp (Located _ TokLAngle _) = "<"
getOp (Located _ TokRAngle _) = ">"
getOp (Located _ _ t) = t

toEVar :: Located -> EVar
toEVar (Located _ (TokLowerName n) _) = EV n
toEVar (Located _ (TokOperator n) _) = EV n
toEVar (Located _ TokMinus _) = EV "-"
toEVar (Located _ TokStar _) = EV "*"
toEVar (Located _ TokDot _) = EV "."
toEVar (Located _ TokLAngle _) = EV "<"
toEVar (Located _ TokRAngle _) = EV ">"
toEVar _ = EV "?"

--------------------------------------------------------------------
-- Type helper
--------------------------------------------------------------------

applyType :: TypeU -> TypeU -> TypeU
applyType (AppU f args) x = AppU f (args ++ [x])
applyType f x = AppU f [x]

--------------------------------------------------------------------
-- Error handling
--------------------------------------------------------------------

-- | A token the layout pass inserted.
isVirtual :: Token -> Bool
isVirtual t = t == TokVLBrace || t == TokVRBrace || t == TokVSemi

parseError :: ([Located], [String]) -> P a
parseError ([], expected) = do
  srcLines <- State.gets psSourceLines
  path <- State.gets psModulePath
  let endLine = max 1 (length srcLines)
      endCol = 1 + maybe 0 T.length (lastMaybe srcLines)
      lastMaybe xs = if null xs then Nothing else Just (last xs)
  State.lift (Left (ParseError (Pos endLine endCol (maybe "" id path)) "unexpected end of input" expected srcLines False))
parseError (Located pos tok _ : _, expected) = do
  srcLines <- State.gets psSourceLines
  State.lift (Left (ParseError pos ("unexpected " ++ showToken tok) expected srcLines (not (isVirtual tok))))

-- Reject infix precedence outside [0,9]. Caret on the INTEGER token.
checkFixityPrecedence :: Located -> P ()
checkFixityPrecedence tok =
  let n = getInt tok
   in if n < 0 || n > 9
        then do
          srcLines <- State.gets psSourceLines
          State.lift (Left (ParseError (locPos tok)
            ("infix precedence must be in [0,9], got " ++ show n) [] srcLines False))
        else return ()

-- Build an effect-row 'EffectSet' from parsed items: any number of
-- UPPER labels plus at most one LOWER tail variable. More than one
-- effect variable in a row is a parse error (caret on the opening
-- '<'). Empty / single-variable normalization is handled by
-- 'mkEffectU' at the use site.
mkEffectRow :: Located -> [Either EffectLabel TVar] -> P EffectSet
mkEffectRow ltok items =
  let labels = Set.fromList [l | Left l <- items]
      vars = [v | Right v <- items]
   in case vars of
        [] -> return (EffectSet labels)
        [v]
          | Set.null labels -> return (EffectVar v)
          | otherwise -> return (EffectUnion (EffectSet labels) (EffectVar v))
        _ -> do
          srcLines <- State.gets psSourceLines
          State.lift
            ( Left
                ( ParseError
                    (locPos ltok)
                    "an effect row may contain at most one effect variable"
                    []
                    srcLines
                    False
                )
            )

-- Reject duplicate field names in a record literal. Caret on the second
-- occurrence's value position.
checkRecordKeys :: [(Key, Loc CstExpr)] -> P ()
checkRecordKeys = go Set.empty
  where
    go :: Set.Set Key -> [(Key, Loc CstExpr)] -> P ()
    go _ [] = return ()
    go seen ((k, e) : rest)
      | Set.member k seen = do
          srcLines <- State.gets psSourceLines
          State.lift (Left (ParseError (CST.startPos e)
            ("duplicate field in record literal: " ++ T.unpack (unKey k)) [] srcLines False))
      | otherwise = go (Set.insert k seen) rest

-- Reject duplicate field names in a record / object declaration, in either
-- spelling. Caret on the second occurrence's identifier token.
checkRecordTypeKeys :: Located -> [(Located, Key, TypeU)] -> P ()
checkRecordTypeKeys _ = go Set.empty
  where
    go :: Set.Set Key -> [(Located, Key, TypeU)] -> P ()
    go _ [] = return ()
    go seen ((_, Key "..", _) : rest) = go seen rest
    go seen ((tok, k, _) : rest)
      | Set.member k seen = do
          srcLines <- State.gets psSourceLines
          State.lift (Left (ParseError (locPos tok)
            ("duplicate field in record type declaration: " ++ T.unpack (unKey k)) [] srcLines False))
      | otherwise = go (Set.insert k seen) rest

repClose :: P ()
repClose = State.modify (\st -> st { psInRep = False })

-- | A label inside a type: in a newtype's representation it names the
-- parameter that integer holds (DIM-9); elsewhere it is checked once its
-- signature is complete ('sigLabels').
nestedLabel :: Located -> TypeU -> P TypeU
nestedLabel tok t = do
  inRep <- State.gets psInRep
  if inRep
    then return ()
    else State.modify (\st -> st { psLabelSites = (getName tok, locPos tok) : psLabelSites st })
  return (LabeledU (TV (getName tok)) t)

-- | Check the labels of a signature (POLY-3, APP-1): a label may stand only
-- at the root of an argument, or of a parameter of a parenthesized last
-- group, not of the result, and names one argument. Label sites are recorded as their
-- productions reduce, so the walk below lists a signature's labels in that
-- same order (children first, left to right) and pairs them with the sites
-- recorded since the signature began. Earlier sites lie outside any
-- signature.
sigLabels :: Maybe [(Pos, TypeU)] -> [(Pos, TypeU)] -> P ()
sigLabels cs args = do
  sites <- reverse <$> State.gets psLabelSites
  let cargs = fromMaybe [] cs
      start = maybe (Pos 0 0 "") fst (listToMaybe (cargs <> args))
      (stray, mine) = List.partition ((< start) . snd) sites
      walk = map (\v -> (v, False)) (concatMap (labelOrder . snd) cargs)
        <> concat (zipWithPrefix rootLabels (map (== length args) [1 ..]) (map snd args))
      named = scanl (\acc (v, ok) -> if ok then v : acc else acc) [] walk
      -- each bad site, and whether it repeats a label that binds
      bad = [(site, bound) | (site@(v, _), (w, ok), seen) <- zip3Prefix mine walk named, let bound = ok && v == w, not bound || elem v seen]
        <> [(site, False) | site <- drop (length walk) mine]
  case (stray, bad) of
    ((v, p) : _, _) -> labelError v p
    (_, ((v, p), True) : _) -> duplicateLabel v p
    (_, ((v, p), False) : _) -> labelError v p
    _ -> State.modify (\st -> st { psLabelSites = [] })
  where
    below t = map (\v -> (v, False)) (labelOrder t)
    -- isLast: the result, or a parenthesized group standing for the rest
    rootLabels False (LabeledU (TV v) t) = below t <> [(v, True)]
    rootLabels True (FunU ps@(_ : _) r) = concatMap (rootLabels False) ps <> rootLabels True r
    rootLabels _ t = below t

-- | The labels of a type in the order their productions reduce.
labelOrder :: TypeU -> [Text]
labelOrder (LabeledU (TV v) x) = labelOrder x <> [v]
labelOrder t = concatMap labelOrder (typeUChildren t)

-- | A label left in a type outside any signature binds nothing.
noStrayLabels :: P ()
noStrayLabels = do
  sites <- reverse <$> State.gets psLabelSites
  case sites of
    ((v, p) : _) -> labelError v p
    [] -> return ()

duplicateLabel :: Text -> Pos -> P a
duplicateLabel v pos = do
  srcLines <- State.gets psSourceLines
  State.lift (Left (ParseError pos ("the label '" ++ T.unpack v ++ "@' is given twice in this signature; each label names one argument") [] srcLines False))

labelError :: Text -> Pos -> P a
labelError v pos = do
  srcLines <- State.gets psSourceLines
  let msg = "the label '" ++ T.unpack v ++ "@' binds nothing here: a label names one whole"
         ++ " argument of a signature, or a header field of a newtype's representation"
  State.lift (Left (ParseError pos msg [] srcLines False))

-- Reject `{x :: T}` inside type-level record literals. The literal form
-- binds fields with `=` (mirroring morloc's term-level `{x = 3}` record
-- syntax); `::` is reserved for declarations (top-level sigs, named
-- record fields). The caret falls on the field-name token so the error
-- points to the offending entry.
recLiteralColonColonError :: Located -> P a
recLiteralColonColonError nameTok = do
  srcLines <- State.gets psSourceLines
  let msg = "type-level record literals use `=` to bind fields, not `::`\n"
         ++ "  try: {" ++ T.unpack (getName nameTok) ++ " = <type>, ...}\n"
         ++ "  `::` is for declarations (e.g. `x :: Int`, `record R where { x :: Int }`)"
  State.lift (Left (ParseError (locPos nameTok) msg [] srcLines False))

-- Reject an effect declaration whose name is not an uppercase
-- identifier. An effect name is lexed exactly like a type or class
-- name: a single identifier token whose first character is uppercase
-- (and which is not a reserved word). The caret falls on the bad name.
effectNameError :: Located -> P a
effectNameError nameTok = do
  srcLines <- State.gets psSourceLines
  let nm = getName nameTok
      nmS = T.unpack nm
      cap = T.unpack (T.toUpper (T.take 1 nm) <> T.drop 1 nm)
      msg = "Illegal effect name '" ++ nmS ++ "'\n"
         ++ "  The first character must be uppercase\n"
         ++ "  try: `effect " ++ cap ++ "` (or `escapable effect " ++ cap ++ "`)"
  State.lift (Left (ParseError (locPos nameTok) msg [] srcLines False))

--------------------------------------------------------------------
-- Desugar bridge
--------------------------------------------------------------------

toDState :: PState -> DState
toDState ps = DState
  { dsExpIndex = psExpIndex ps
  , dsSourceMap = psSourceMap ps
  , dsDocMap = psDocMap ps
  , dsDocsRead = Set.empty
  , dsModulePath = psModulePath ps
  , dsModuleConfig = psModuleConfig ps
  , dsSourceLines = psSourceLines ps
  , dsLangMap = psLangMap ps
  , dsTypeKinds = psTypeKinds ps
  , dsProjectRoot = psProjectRoot ps
  , dsOwnModule = psOwnModule ps
  , dsTermDocs = psTermDocs ps
  , dsDeclDocs = psDeclDocs ps
  , dsMethodLines = psMethodLines ps
  , dsWarnings = psWarnings ps
  , dsModuleDocs = psModuleDocs ps
  , dsNamespaces = Set.empty
  , dsStreamElems = psStreamElems ps
  , dsMatchSites = psMatchSites ps
  , dsReplayPlans = Map.empty
  , dsCompanions = Map.empty
  , dsParseSlots = Map.empty
  , dsErrorNotes = Map.empty
  }

fromDState :: PState -> DState -> PState
fromDState ps ds = ps
  { psExpIndex = dsExpIndex ds
  , psSourceMap = dsSourceMap ds
  , psTermDocs = dsTermDocs ds
  , psDeclDocs = dsDeclDocs ds
  , psMethodLines = dsMethodLines ds
  , psWarnings = dsWarnings ds
  , psModuleDocs = dsModuleDocs ds
  , psStreamElems = dsStreamElems ds
  , psMatchSites = dsMatchSites ds
  }

-- | Parse tokens laid out to close an implicit block before a token that
-- cannot continue it (LEX-4). On a syntax error at a token of the source,
-- the tokens are laid out again with one more block closed before it, until
-- the parse succeeds or closing another block there changes nothing; the
-- error is then the last attempt's.
parseClosing :: ([Located] -> Either ParseError a) -> [Located] -> Either ParseError a
parseClosing run unlaid = go Map.empty (insertLayoutWith Map.empty unlaid)
  where
    go forced laid = case run laid of
      Right x -> Right x
      Left e
        | peSyntax e
        , forced' <- Map.insertWith (+) (pePos e) 1 forced
        , laid' <- insertLayoutWith forced' unlaid
        , laid' /= laid ->
            go forced' laid'
        | otherwise -> Left e

-- | Run parse + desugar
parseAndDesugar :: PState -> [Located] -> Either ParseError ([ExprI], PState)
parseAndDesugar pstate tokens =
  case State.runStateT (parseProgram tokens) pstate of
    Left err -> Left err
    Right ((cstNodes, isImplicitMain), _parseState) ->
      let dstate = toDState pstate
      in case State.runStateT (desugarProgram isImplicitMain cstNodes) dstate of
        Left err -> Left err
        Right (exprIs, finalDState) ->
          Right (exprIs, fromDState pstate finalDState)

-- | Parse and desugar a single expression
parseAndDesugarExpr :: PState -> [Located] -> Either ParseError (ExprI, PState)
parseAndDesugarExpr pstate tokens =
  case State.runStateT (parseExprOnly tokens) pstate of
    Left err -> Left err
    Right (cstExpr, _parseState) ->
      let dstate = toDState pstate
      in case State.runStateT (desugarExpr cstExpr) dstate of
        Left err -> Left err
        Right (exprI, finalDState) ->
          Right (exprI, fromDState pstate finalDState)

--------------------------------------------------------------------
-- Public API
--------------------------------------------------------------------

readProgram ::
  Maybe MVar ->
  Maybe Path ->
  Text ->
  PState ->
  DAG MVar Import ExprI ->
  Either (Pos, String) (DAG MVar Import ExprI, PState)
readProgram _moduleName modulePath sourceCode pstate dag = do
  let filename = maybe "<expr>" id modulePath
  (tokens, docMap, groupToks) <- case lexMorloc filename sourceCode of
    Left err@(LexError pos _) -> Left (pos, showLexError err)
    Right r -> Right r
  let srcLines = T.lines sourceCode
      pstate' = pstate { psModulePath = modulePath, psDocMap = docMap, psSourceLines = srcLines }
  -- Strategy 1: parse as-is (code with module declarations)
  case parseAndDesugar pstate' tokens of
    Right (result, finalState) -> do
      dag' <- insertModules filename (psSourceMap finalState) dag result
      return (attachGroupAnnotations (psSourceMap finalState) tokens groupToks dag', finalState)
    Left err
      -- An error from desugaring a program that parses as written is its
      -- own; reading the source another way would only hide it.
      | parsesAsIs tokens pstate' -> Left (pePos err, showParseError filename err)
      | otherwise ->
      -- Strategy 2: wrap in module, patch trailing expr as __expr__ assignment.
      let wrappedCode = "module main (*)\n" <> sourceCode
      in case lexMorloc filename wrappedCode of
        Right (wrappedTokens0, wrappedDocMap0, wrappedGroupToks0) ->
          -- positions are moved back up the added header line, so that
          -- they name lines of the file as written
          let up pos = pos { posLine = max 1 (posLine pos - 1) }
              upTok t = t { locPos = up (locPos t) }
              wrappedTokens = map upTok wrappedTokens0
              wrappedGroupToks = map upTok wrappedGroupToks0
              wrappedDocMap = Map.mapKeys up wrappedDocMap0
              pstate'' = pstate' { psDocMap = wrappedDocMap }
          in case parseAndDesugar pstate'' wrappedTokens of
            Right (result, finalState) -> do
              dag' <- insertModules filename (psSourceMap finalState) dag result
              return (attachGroupAnnotations (psSourceMap finalState) wrappedTokens wrappedGroupToks dag', finalState)
            Left _ ->
              case patchForTrailingExpr wrappedTokens of
                Just patchedTokens ->
                  case parseAndDesugar pstate'' patchedTokens of
                    Right (result, finalState) -> do
                      dag' <- insertModules filename (psSourceMap finalState) dag result
                      return (attachGroupAnnotations (psSourceMap finalState) patchedTokens wrappedGroupToks dag', finalState)
                    Left _ -> tryExprFallback tokens pstate' dag filename err
                Nothing -> tryExprFallback tokens pstate' dag filename err
        Left _ -> tryExprFallback tokens pstate' dag filename err
  where
    tryExprFallback tokens' ps dag' filename' origErr =
      let exprTokens = stripLayoutTokens tokens'
      in case parseAndDesugarExpr ps exprTokens of
        Right (exprI, exprState) -> do
          let s = exprState
              i1 = psExpIndex s
              assI = ExprI i1 (AssE (EV "__expr__") exprI [])
              s1 = s { psExpIndex = i1 + 1 }
              i2 = psExpIndex s1
              expI = ExprI i2 (ExpE ExportAll)
              s2 = s1 { psExpIndex = i2 + 1 }
              i3 = psExpIndex s2
              modI = ExprI i3 (ModE (MV "main") [expI, assI])
              finalState = s2 { psExpIndex = i3 + 1 }
              dag'' = Map.insert (MV "main") (modI, []) dag'
          return (dag'', finalState)
        Left _ -> closingBlocks filename' (parsesAsIs tokens' ps) origErr

    -- LEX-4: a block also ends before a token that cannot continue it. Only
    -- a program that no strategy above parses is laid out again, so every
    -- program that parses without closing a block parses as before. A
    -- program that still fails is reported as before, with where parsing
    -- fails once its blocks end when that is further on. An error from
    -- desugaring a program that parses as written is reported alone, since
    -- no layout made its parse fail.
    closingBlocks filename' origParsed origErr =
      case (lexMorlocUnlaid filename' sourceCode, lexMorlocUnlaidFrom (Pos 0 1 filename') filename' ("module main (*)\n" <> sourceCode)) of
        (Right (unlaid, docMap', groupToks'), Right (wunlaid, wdocMap, wgroupToks)) ->
          let ps = pstate { psModulePath = modulePath, psDocMap = docMap', psSourceLines = T.lines sourceCode }
              psW = ps { psDocMap = wdocMap }
              plain laid = (\r -> (r, laid, groupToks')) <$> parseAndDesugar ps laid
              -- the header holds line 0 while it is laid out, so that every
              -- position of the source is its own; it is then read as line 1,
              -- as in the wrapped strategy above
              wrapped laid0 =
                let laid = map onHeaderLine laid0
                    tried l = (\r -> (r, l, wgroupToks)) <$> parseAndDesugar psW l
                in case tried laid of
                  Right x -> Right x
                  Left e1 -> case tried <$> patchForTrailingExpr laid of
                    Just (Right x) -> Right x
                    Just (Left e2) | pePos e2 > pePos e1 -> Left e2
                    _ -> Left e1
          in case parseClosing plain unlaid of
            Right ((result, finalState), laid, groups) -> (\d -> (d, finalState)) <$> withModules (psSourceMap finalState) laid groups result
            Left err1 -> case parseClosing wrapped wunlaid of
              Right ((result, finalState), laid, groups) -> (\d -> (d, finalState)) <$> withModules (psSourceMap finalState) laid groups result
              Left err2 -> report (if pePos err2 > pePos err1 then err2 else err1)
        _ -> report origErr
      where
        report err
          | not origParsed
          , pePos err > pePos origErr =
              Left
                ( pePos origErr
                , showParseError filename' origErr
                    <> "\n\nWhere an indented block ends before a token that cannot continue it,"
                    <> " parsing gets further, and fails here:\n"
                    <> showParseError filename' err
                )
          | otherwise = Left (pePos origErr, showParseError filename' origErr)
        onHeaderLine t
          | posLine (locPos t) == 0 = t {locPos = (locPos t) {posLine = 1}}
          | otherwise = t

    parsesAsIs toks ps = either (const False) (const True) (State.runStateT (parseProgram toks) ps)

    withModules srcMap laid groupToks' result =
      attachGroupAnnotations srcMap laid groupToks' <$> insertModules (maybe "<expr>" id modulePath) srcMap dag result

-- | Add the modules of a file to the DAG under their header names (MOD-1). A
-- name already present, from this file or an earlier one, is a load error
-- (MOD-5): no module replaces another.
insertModules :: String -> Map.Map Int SrcLoc -> DAG MVar Import ExprI -> [ExprI] -> Either (Pos, String) (DAG MVar Import ExprI)
insertModules filename srcMap = foldM add
  where
    add d e@(ExprI i (ModE n es))
      | Map.member n d =
          let pos = maybe (Pos 1 1 filename) (\l -> Pos (srcLocLine l) (srcLocCol l) filename) (Map.lookup i srcMap)
           in Left (pos, "module " <> T.unpack (unMVar n) <> " is declared twice")
      | otherwise =
          let imports = [(importModuleName i', i') | (ExprI _ (ImpE i')) <- es]
           in Right (Map.insert n (e, imports) d)
    add _ _ = Left (Pos 1 1 filename, "expected a module")

patchForTrailingExpr :: [Located] -> Maybe [Located]
patchForTrailingExpr tokens = do
  let tokens' = patchExport tokens
  patchLastStmt tokens'

patchExport :: [Located] -> [Located]
patchExport [] = []
patchExport (t@(Located _ TokLParen _) : Located p TokStar _ : rest) =
  t : Located p (TokLowerName "__expr__") "__expr__" : rest
patchExport (t : rest) = t : patchExport rest

patchLastStmt :: [Located] -> Maybe [Located]
patchLastStmt tokens =
  case findLastTopVSemi tokens 0 0 Nothing of
    Just idx ->
      let (before, after) = splitAt (idx + 1) tokens
          dummyPos = Pos 0 0 "<expr>"
          exprTok = Located dummyPos (TokLowerName "__expr__") "__expr__"
          eqTok = Located dummyPos TokEquals "="
      in Just (before ++ [exprTok, eqTok] ++ after)
    Nothing -> Nothing
  where
    findLastTopVSemi :: [Located] -> Int -> Int -> Maybe Int -> Maybe Int
    findLastTopVSemi [] _ _ lastIdx = lastIdx
    findLastTopVSemi (Located _ TokVLBrace _ : rest) depth pos lastIdx =
      findLastTopVSemi rest (depth + 1) (pos + 1) lastIdx
    findLastTopVSemi (Located _ TokVRBrace _ : rest) depth pos lastIdx =
      findLastTopVSemi rest (max 0 (depth - 1)) (pos + 1) lastIdx
    findLastTopVSemi (Located _ TokVSemi _ : rest) depth pos _
      | depth == 1 = findLastTopVSemi rest depth (pos + 1) (Just pos)
    findLastTopVSemi (_ : rest) depth pos lastIdx =
      findLastTopVSemi rest depth (pos + 1) lastIdx

stripLayoutTokens :: [Located] -> [Located]
stripLayoutTokens = filter (not . isLayoutToken)
  where
    isLayoutToken (Located _ TokVLBrace _) = True
    isLayoutToken (Located _ TokVRBrace _) = True
    isLayoutToken (Located _ TokVSemi _) = True
    isLayoutToken _ = False

readType :: Text -> Either String TypeU
readType typeStr = do
  let initState = emptyPState
  (tokens, _, _) <- case lexMorloc "<type>" typeStr of
    Left err -> Left (showLexError err)
    Right r -> Right r
  (result, _) <- case State.runStateT (parseTypeOnly tokens) initState of
    Left err -> Left (showParseError "<type>" err)
    Right r -> Right r
  return result

-- | Post-process the DAG of a file to attach group annotations from --*
-- tokens. A module's groups are those written between its header and the
-- next.
attachGroupAnnotations :: Map.Map Int SrcLoc -> [Located] -> [Located] -> DAG MVar Import ExprI -> DAG MVar Import ExprI
attachGroupAnnotations _ _ [] dag = dag
attachGroupAnnotations srcMap tokens groupToks dag = Map.map (\(e, es) -> (grouped e, es)) dag
  where
    at pos = (posLine pos, posCol pos)
    headers = [at (locPos t) | t <- tokens, locToken t == TokModule]
    grouped e@(ExprI i _) = case Map.lookup i srcMap of
      Just loc ->
        let start = (srcLocLine loc, srcLocCol loc)
            within t = at (locPos t) >= start && all (at (locPos t) <) (take 1 (filter (> start) headers))
            groupHeaders = parseGroupHeaders (filter within groupToks)
            membership = buildMembership groupHeaders (findExportSymbolPositions (filter within tokens))
            ghdrMap = Map.fromList [(n, d) | (n, d, _) <- groupHeaders]
         in attachToExpr membership ghdrMap e
      Nothing -> e

    attachToExpr :: Map.Map T.Text T.Text -> Map.Map T.Text [T.Text] -> ExprI -> ExprI
    attachToExpr mem ghdrs (ExprI i (ModE m es)) =
      ExprI i (ModE m (map (attachToExpr mem ghdrs) es))
    attachToExpr mem ghdrs (ExprI i (ExpE (ExportMany symbols _))) =
      let groupedSymNames = Map.keysSet mem
          groupNames = nubText [gn | (_, gn) <- Map.toList mem]
          exportGroups =
            [ ExportGroup gn (maybe [] id (Map.lookup gn ghdrs))
                (Set.filter (\(_, sym) -> Map.lookup (symText sym) mem == Just gn) symbols)
            | gn <- groupNames
            ]
          ungrouped = Set.filter (\(_, sym) -> not (Set.member (symText sym) groupedSymNames)) symbols
      in ExprI i (ExpE (ExportMany ungrouped exportGroups))
    attachToExpr _ _ e = e

    nubText :: [T.Text] -> [T.Text]
    nubText [] = []
    nubText (x:xs) = x : nubText (filter (/= x) xs)

    symText :: Symbol -> T.Text
    symText (TermSymbol (EV n)) = n
    symText (TypeSymbol (TV n)) = n
    symText (ClassSymbol (ClassName n)) = n
    symText (CtorSymbol _ (EV n)) = n

-- | Pair a constructor with the token that introduces it.
withLead :: Located -> (Located, Text, a) -> (Located, Located, Text, a)
withLead lead (tok, name, args) = (lead, tok, name, args)


-- | A `data` declaration: an alphabet when every constructor is a name and
-- a character literal, an ordinary `data` type when none is (SUM-8).
dataDecl
  :: Located
  -> [Either (TVar, Kind) TypeU]
  -> [DataEntry]
  -> [(Located, Text, [TypeU])]
  -> P CstTypeDef
dataDecl name params entries ders
  | or [True | DataInclude {} <- entries] =
      return (CstDataCompose (TV (getName name), params) entries ders)
  | otherwise = case partitionEithers [either (Left . (,) c) (Right . (,) c) x | c@(_, _, _, x) <- ctors] of
    ([], fielded) -> return (CstDataDef (TV (getName name), params) [(l, t, n, fs) | ((l, t, n, _), fs) <- fielded] ders)
    (symbols, [])
      | null params -> return (CstAlphabetDef (TV (getName name)) [(l, t, n, b) | ((l, t, n, _), b) <- symbols] ders)
      | otherwise -> parseFail name "an alphabet takes no type parameters"
    (_, ((_, t, _, _), _) : _) -> parseFail t "an alphabet's constructors are each a name and a character literal; this one is not"
  where
    ctors = [(l, t, n, x) | DataMember l t n x <- entries]

-- | An inclusion `..T args [hiding (C, ...)]` in a `data` declaration
-- (COMP-1, COMP-2).
inclusion :: Located -> Located -> [TypeU] -> P DataEntry
inclusion op name args = uncurry (DataInclude op) <$> inclusionParts isUpper "constructor" op name args

-- | The included type, applied to its arguments, and the member names an
-- inclusion hides. The hiding list parses as two more arguments, the word
-- and a tuple (or one name), which are taken apart here.
inclusionParts :: (Char -> Bool) -> String -> Located -> Located -> [TypeU] -> P (TypeU, [Text])
inclusionParts nameCase what op name args
  | getOp op /= ".." = parseFail op ("unexpected " ++ showToken (locToken op))
  | otherwise = case break (== VarU (TV "hiding")) args of
      (targs, []) -> return (applied targs, [])
      (targs, [_, names]) -> case hidden names of
        Just ns -> return (applied targs, ns)
        Nothing -> hidingFail
      _ -> hidingFail
  where
    hidingFail = parseFail op ("'hiding' takes a parenthesized list of " ++ what ++ " names, as in 'hiding (a, b)'")
    t = VarU (TV (getName name))
    applied [] = t
    applied xs = AppU t xs
    memberName (VarU (TV n)) | maybe False (nameCase . fst) (T.uncons n) = Just n
    memberName _ = Nothing
    hidden x@(VarU _) = (: []) <$> memberName x
    hidden (AppU (VarU (TV tup)) xs) | isTupleName tup = mapM memberName xs
    hidden _ = Nothing

parseFail :: Located -> String -> P a
parseFail tok msg = do
  srcLines <- State.gets psSourceLines
  State.lift (Left (ParseError (locPos tok) msg [] srcLines False))

parseGroupHeaders :: [Located] -> [(T.Text, [T.Text], Pos)]
parseGroupHeaders = foldl' accum [] . map extractLine
  where
    extractLine (Located pos (TokGroupLine txt) _) = (pos, stripOne txt)
    extractLine (Located pos _ _) = (pos, T.empty)

    -- consume one leading space after --*, preserve remaining indentation
    stripOne t = T.stripEnd $ case T.uncons t of
      Just (' ', rest) -> rest
      _ -> t

    accum :: [(T.Text, [T.Text], Pos)] -> (Pos, T.Text) -> [(T.Text, [T.Text], Pos)]
    accum gs (pos, line)
      | Just rest <- T.stripPrefix "\\" line = addDesc gs pos (T.stripEnd rest)
      | Just name <- T.stripPrefix "group:" (T.stripStart line) =
          let name' = T.strip name
          in if T.null name'
             then gs ++ [(T.empty, [], pos)]  -- --* group: (no name) = terminator
             else case gs of
               -- last entry has no name yet: set it
               _ | not (null gs), let (n, _, _) = last gs, T.null n ->
                   init gs ++ [let (_, ds, p) = last gs in (name', ds, p)]
               _ -> gs ++ [(name', [], pos)]
      | otherwise = addDesc gs pos line  -- includes blank lines

    addDesc [] pos d = [(T.empty, [d], pos)]  -- no group yet, start unnamed entry
    addDesc gs _ d = init gs ++ [let (n, ds, p) = last gs in (n, ds ++ [d], p)]

findExportSymbolPositions :: [Located] -> [(T.Text, Pos)]
findExportSymbolPositions = findModule
  where
    findModule (Located _ TokModule _ : rest) = findLParen rest
    findModule (_ : rest) = findModule rest
    findModule [] = []

    findLParen (Located _ TokLParen _ : rest) = scanExports 1 rest
    findLParen (Located _ TokStar _ : _) = []
    findLParen (_ : rest) = findLParen rest
    findLParen [] = []

    scanExports :: Int -> [Located] -> [(T.Text, Pos)]
    scanExports 0 _ = []
    scanExports depth (Located _ TokLParen _ : rest) = scanExports (depth + 1) rest
    scanExports depth (Located _ TokRParen _ : rest)
      | depth <= 1 = []
      | otherwise = scanExports (depth - 1) rest
    scanExports depth (Located pos (TokLowerName n) _ : rest) = (n, pos) : scanExports depth rest
    scanExports depth (Located pos (TokUpperName n) _ : rest) = (n, pos) : scanExports depth rest
    scanExports depth (_ : rest) = scanExports depth rest
    scanExports _ [] = []

-- | An arrow from a parameter to what follows it: @a -> (b -> c)@ is
-- @a -> b -> c@.
mkArrow :: TypeU -> TypeU -> TypeU
mkArrow a (FunU args@(_ : _) ret) = FunU (a : args) ret
mkArrow a t = FunU [a] t

buildMembership :: [(T.Text, [T.Text], Pos)] -> [(T.Text, Pos)] -> Map.Map T.Text T.Text
buildMembership groupHeaders exportSyms = Map.fromList
  [ (sym, gname)
  | (sym, symPos) <- exportSyms
  , Just gname <- [findGroup symPos]
  ]
  where
    sortedGroups = sortBy (\(_,_,p1) (_,_,p2) -> compare p1 p2) groupHeaders

    findGroup :: Pos -> Maybe T.Text
    findGroup symPos = case filter (\(_,_,gpos) -> gpos < symPos) (reverse sortedGroups) of
      ((gname,_,_):_)
        | T.null gname -> Nothing  -- empty name = group terminator
        | otherwise -> Just gname
      [] -> Nothing
}
