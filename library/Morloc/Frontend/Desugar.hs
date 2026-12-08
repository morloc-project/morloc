{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Desugar
Description : Transform the concrete syntax tree (CST) into the internal ExprI AST
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Desugars CST nodes produced by the Happy parser into the indexed 'ExprI'
AST used by later compiler passes. Handles: binary operator insertion,
hole-to-lambda expansion, do-notation lowering, string interpolation,
accessor patterns, type quantification, source resolution, and implicit
main wrapping.
-}
module Morloc.Frontend.Desugar
  ( desugarProgram
  , desugarExpr
  , injectTerminalActionsWithSigs
  , expandCollectE
  , DState (..)
  , D
  , ParseError (..)
  , showParseError
  , processArgDocLines
  , isStageableType
  ) where

import Morloc.Data.Zip (indexed, indexedFrom, mapIndexed, zipExact, zipPrefix, zipSame)
import qualified Control.Monad.State.Strict as State
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import Numeric (showHex)
import Data.Word (Word8)
import qualified Morloc.LangRegistry as LR
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (isAlpha, isAsciiLower, isAsciiUpper, isSpace)
import qualified Morloc.BaseTypes as BT
import qualified Morloc.Data.Doc as Doc
import Morloc.Frontend.CST
import Morloc.Frontend.Token hiding (startPos)
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.Type
import Morloc.Typecheck.Internal (headerLabels, labelsIn, typeUChildren, unlabelU)
import Morloc.TypeEval (typeUParts)
import System.FilePath (combine, dropExtension, makeRelative, splitDirectories, takeDirectory)

--------------------------------------------------------------------
-- Desugar state and monad
--------------------------------------------------------------------

data ParseError = ParseError
  { pePos :: !Pos
  , peMsg :: !String
  , peExpected :: ![String]
  , peSourceLines :: ![Text]
  , peSyntax :: !Bool
  -- ^ the parser rejected a token the source holds, not one layout inserted
  }
  deriving (Show)

showParseError :: String -> ParseError -> String
showParseError filename (ParseError pos msg expected srcLines _) =
  let ln = posLine pos
      col = posCol pos
      header = filename ++ ":" ++ show ln ++ ":" ++ show col ++ ": " ++ msg
      context = formatSourceContext srcLines ln col
      expectMsg = case cleanExpected expected of
        [] -> ""
        [x] -> "\n  expected " ++ x
        xs -> "\n  expected one of: " ++ intercalate ", " xs
   in header ++ context ++ expectMsg

formatSourceContext :: [Text] -> Int -> Int -> String
formatSourceContext srcLines ln col
  | ln < 1 || ln > length srcLines = ""
  | otherwise =
      let srcLine = srcLines !! (ln - 1)
          lineNum = show ln
          pad = replicate (length lineNum) ' '
          pointer = replicate (col - 1) ' ' ++ "^"
       in "\n  "
            ++ pad
            ++ " |\n  "
            ++ lineNum
            ++ " | "
            ++ T.unpack srcLine
            ++ "\n  "
            ++ pad
            ++ " | "
            ++ pointer

cleanExpected :: [String] -> [String]
cleanExpected = filter (not . isInternal) . nub . map friendlyName
  where
    isInternal s = s `elem` ["VLBRACE", "VRBRACE", "VSEMI", "EOF"]
    friendlyName "LOWER" = "identifier"
    friendlyName "UPPER" = "type name"
    friendlyName "OPERATOR" = "operator"
    friendlyName "INTEGER" = "integer"
    friendlyName "FLOAT" = "number"
    friendlyName "STRING" = "string"
    friendlyName "STRSTART" = "string"
    friendlyName "STRMID" = "string"
    friendlyName "STREND" = "string"
    friendlyName "INTERPOPEN" = "'#{'"
    friendlyName "INTERPCLOSE" = "'}'"
    friendlyName "GDOT" = "'.'"
    friendlyName s = s

data DState = DState
  { dsExpIndex :: !Int
  , dsSourceMap :: !(Map.Map Int SrcLoc)
  , dsDocMap :: !(Map.Map Pos [Text])
  , dsDocsRead :: !(Set.Set Pos)
    -- ^ The 'dsDocMap' keys some reader looked up; the rest document nothing.
  , dsModulePath :: !(Maybe Path)
  , dsModuleConfig :: !ModuleConfig
  , dsSourceLines :: ![Text]
  , dsLangMap :: !(Map.Map Text Lang) -- alias -> Lang for all known languages
  , dsTypeKinds :: !(Map.Map Text LR.TypeKinds) -- each language's generated record kinds (GEN-2)
  , dsProjectRoot :: !(Maybe Path) -- project root (directory of entry-point file)
  , dsOwnModule :: !Bool -- the program's own module, not one of an installed package
  , dsTermDocs :: !(Map.Map EVar [Text]) -- declaration-level docstrings
  , dsWarnings :: ![Text] -- accumulated docstring warnings, drained by the caller
  , dsModuleDoc :: ![Text] -- module-level description lines
  , dsModuleEpilogues :: ![[Text]] -- epilogue blocks for top-level help
  , dsNamespaces :: !(Set.Set Text)
    -- ^ The `as` alias of every namespaced import in THIS module. A
    -- pattern may name a constructor through such an alias.
  , dsErrorNotes :: !(Map.Map Int Text)
    -- ^ A line prefixed to an error raised at a synthesized expression,
    -- saying which directive it was synthesized from.
  , dsMatchSites :: !(Map.Map Text MatchSite)
    -- ^ The clauses of each pattern match, by its receiver's name.
  , dsStreamElems :: !(Map.Map EVar TypeU)
    -- ^ For each command whose body reaches `@collect`, the batch type
    -- it writes to standard output. Such a command returns `()` at the
    -- morloc level, so nothing downstream can recover what a caller
    -- actually receives from the signature alone.
  , dsReplayPlans :: !(Map.Map (EVar, Text) ReplayPlan)
    -- ^ For each terminal action, keyed by its command and long flag: the
    -- kind of replay entry synthesized, or why there is none.
  , dsCompanions :: !(Map.Map EVar [CompanionRole])
    -- ^ The companions synthesized for each command of the module.
  , dsParseSlots :: !(Map.Map EVar [Int])
    -- ^ For each command whose parse entry saves arguments in a run that
    -- saves its output: those arguments' positions (1-based), in the order
    -- of the entry's trailing slots.
  }
  deriving (Show)

type D a = State.StateT DState (Either ParseError) a

dfail :: Pos -> String -> D a
dfail pos msg = do
  srcLines <- State.gets dsSourceLines
  State.lift (Left (ParseError pos msg [] srcLines False))

dwarn :: [Text] -> D ()
dwarn [] = return ()
dwarn ws = State.modify (\s -> s { dsWarnings = dsWarnings s <> ws })

--------------------------------------------------------------------
-- ID generation with proper spans
--------------------------------------------------------------------

freshIdSpan :: Span -> D Int
freshIdSpan (Span start end) = do
  s <- State.get
  let i = dsExpIndex s
      loc = SrcLoc (Just (posFile start)) (posLine start) (posCol start) (posLine end) (posCol end)
  State.put
    s
      { dsExpIndex = i + 1
      , dsSourceMap = Map.insert i loc (dsSourceMap s)
      }
  return i

freshIdPos :: Pos -> D Int
freshIdPos p = freshIdSpan (Span p p)

-- | A let over these bindings; with none, the body itself.
mkLet :: Span -> [(EVar, ExprI)] -> ExprI -> D ExprI
mkLet _ [] body = return body
mkLet sp bindings body = freshExprSpan sp (LetE bindings body)

-- | A lambda over these parameters (BIND-4); with none, the body itself.
mkLam :: Span -> [EVar] -> ExprI -> D ExprI
mkLam _ [] body = return body
mkLam sp vs body = freshExprSpan sp (LamE vs body)

freshExprSpan :: Span -> Expr -> D ExprI
freshExprSpan sp e = do
  i <- freshIdSpan sp
  return (ExprI i e)

noSrcLoc :: SrcLoc
noSrcLoc = SrcLoc Nothing 0 0 0 0

freshExprFrom :: ExprI -> Expr -> D ExprI
freshExprFrom (ExprI refId _) e = do
  s <- State.get
  let i = dsExpIndex s
      loc = Map.findWithDefault noSrcLoc refId (dsSourceMap s)
  State.put
    s
      { dsExpIndex = i + 1
      , dsSourceMap = Map.insert i loc (dsSourceMap s)
      }
  return (ExprI i e)

srcLocToSpan :: SrcLoc -> Span
srcLocToSpan loc = Span (Pos l1 c1 f) (Pos l2 c2 f)
  where
    f  = maybe "" id (srcLocPath loc)
    l1 = srcLocLine loc
    c1 = srcLocCol loc
    l2 = srcLocEndLine loc
    c2 = srcLocEndCol loc

-- | Look up the source span for a fresh-allocated ExprI id. Falls back
-- to a zero-position span if the id is not in the source map.
posOfExprI :: ExprI -> D Span
posOfExprI (ExprI ident _) = do
  sm <- State.gets dsSourceMap
  return (srcLocToSpan (Map.findWithDefault noSrcLoc ident sm))

--------------------------------------------------------------------
-- Docstring helpers
--------------------------------------------------------------------

lookupDocsAt :: Pos -> D [Text]
lookupDocsAt pos = do
  State.modify (\s -> s {dsDocsRead = Set.insert pos (dsDocsRead s)})
  docMap <- State.gets dsDocMap
  return (Map.findWithDefault [] pos docMap)

-- | The docstring of a class, instance or effect declaration is for readers
-- of the source; nothing prints it.
readerDocs :: Span -> D ()
readerDocs sp = void (lookupDocsAt (startPos sp))

-- | The docstring of an item, filed above the item or above one of the
-- separators before it, with the position to report it at. Two blocks for
-- one item are an error, since neither could be said to win.
lookupItemDocs :: [Pos] -> Pos -> D (Pos, [Text])
lookupItemDocs leads own = do
  found <- mapM (\p -> (,) p <$> lookupDocsAt p) (leads <> [own])
  case [x | x@(_, ls) <- found, not (null ls)] of
    [] -> return (own, [])
    [x] -> return x
    ((p, _) : _) -> dfail p "two docstring blocks above one item; join them into one"

-- Only the program's own modules are warned about: a user cannot fix an
-- installed package, whose author sees the warnings when building it.
warnUnreadDocs :: D ()
warnUnreadDocs = do
  docMap <- State.gets dsDocMap
  readPos <- State.gets dsDocsRead
  ownModule <- State.gets dsOwnModule
  when ownModule $ dwarn
    [ "warning: " <> T.pack (posFile p) <> ":" <> T.pack (show (posLine p)) <> ":" <> T.pack (show (posCol p))
        <> ": the docstring above this token documents nothing and is ignored"
    | p <- Map.keys (Map.withoutKeys docMap readPos)
    ]

-- | Capture declaration-level docstring lines, keyed by term name.
-- Extracts only free description lines (the same way processArgDocLines
-- does via docLines); directives like `@metavar` and `@arg` are
-- intentionally ignored at the declaration level since those describe
-- type-signature interface details.
-- | Register free description lines from a signature preamble under
-- the term name so lookups by name (e.g., resolving a `--' @with`
-- referenced term to its docstring) can find them. Preserves any
-- existing declaration-level entry, since declaration docs take
-- precedence over signature docs elsewhere in the pipeline.
captureSigDescLines :: EVar -> [Text] -> D ()
captureSigDescLines _ [] = return ()
captureSigDescLines name descs = State.modify $ \s ->
  s { dsTermDocs =
        Map.insertWith
          (\_new existing -> existing)  -- keep existing declaration doc
          name
          descs
          (dsTermDocs s)
    }

captureDeclDocs :: Pos -> EVar -> D ()
captureDeclDocs pos name = do
  docs <- lookupDocsAt pos
  vars <- docLinesD pos docs
  case docWith vars of
    (s : _) -> dfail pos . T.unpack $
      "`@with` requires an explicit signature above the definition. "
      <> "Add a `" <> unEVar name <> " :: <type>` line and move the "
      <> "`--' @with` atoms to that signature's docstring. "
      <> "Offending atom: `@with " <> renderWithSpec s <> "`."
    [] -> return ()
  case docEpilogues vars of
    (_ : _) -> dfail pos . T.unpack $
      "`@epilogue` requires an explicit signature above the definition. "
      <> "Add a `" <> unEVar name <> " :: <type>` line and move the "
      <> "`--' @epilogue` block to that signature's docstring."
    [] -> return ()
  case takeWhile (/= "epilogue") [k | DocDirective k _ <- map parseDocKV docs] of
    ks | (k : _) <- [k | k <- ks, k `notElem` ["with", "render"], directiveKnown k] ->
      dfail pos . T.unpack $
        "`@" <> k <> "` describes a command's interface and requires an explicit "
        <> "signature above the definition. Add a `" <> unEVar name
        <> " :: <type>` line and move the docstring to it."
    _ -> return ()
  let descLines = docLines vars
  case descLines of
    [] -> return ()
    _ -> State.modify (\s -> s { dsTermDocs = Map.insert name descLines (dsTermDocs s) })

-- | Result of classifying a single docstring line.
data ParsedDocLine
  = DocDirective !Text !Text  -- `@<key> <value>` (key not yet validated against an allowlist)
  | DocDesc !Text             -- free-form description line (possibly empty)
  deriving (Show)

-- | Classify one `--'` line into a directive or a description.
--
-- Rules:
--  * A single leading space (the conventional space after `--'`) is trimmed
--    from description lines so authors can indent list items with extra
--    spaces. Trailing whitespace is stripped.
--  * A leading backslash (after stripping surrounding whitespace) is an
--    escape: it is consumed and the rest of the line becomes a description
--    line with no directive parsing, so `\@foo` is the prose `@foo`.
--  * A line starting `@<keyword>` is a directive; validation against the
--    allowlist of known directive names is done by the caller. Any other
--    line is prose (DOC-1).
-- | What a docstring line reads as when it is not a directive. Shared with
-- 'parseDocKV' so a line the directive handler does not recognize can be
-- kept exactly as the author wrote it.
docDescLine :: Text -> Text
docDescLine txt = T.stripEnd $ case T.uncons txt of
  Just (' ', rest) -> rest
  _ -> txt

parseDocKV :: Text -> ParsedDocLine
parseDocKV txt =
  let stripped = T.strip txt
      descLine = docDescLine txt
   in case T.uncons stripped of
        Just ('\\', rest) -> DocDesc (T.stripEnd rest)
        Just ('@', rest) ->
          -- `@keyword [args...]` directive (the closed docstring grammar). The
          -- keyword is the first whitespace-delimited token; the rest is its
          -- value. A lone `@` is prose (`\@` escapes a literal leading `@`).
          let (kw, valRest) = T.break isSpace rest
          in if T.null kw
               then DocDesc descLine
               else DocDirective kw (T.strip valRest)
        _ -> DocDesc descLine

-- | Outcome of attempting to parse a CLI-option directive value
-- (the right-hand side of `@arg`, `@true`, `@false`).
data CliOptParse
  = CliOptOk CliOpt
  | -- | The shape matched a short-option form but the option
    -- character is not a POSIX-valid short-flag char (must be an
    -- ASCII letter). Carries the offending character so the caller
    -- can construct a precise diagnostic.
    CliOptShortCharInvalid !Char
  | -- | The text didn't match any recognized CLI-option shape.
    CliOptShapeUnknown

isShortFlagChar :: Char -> Bool
isShortFlagChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

parseCliOpt :: Text -> CliOptParse
parseCliOpt txt = case T.unpack (T.strip txt) of
  '-' : '-' : rest@(_ : _) -> CliOptOk (CliOptLong (T.pack rest))
  '-' : c : '/' : '-' : '-' : rest@(_ : _)
    | isShortFlagChar c -> CliOptOk (CliOptBoth c (T.pack rest))
    | otherwise -> CliOptShortCharInvalid c
  '-' : c : []
    | isShortFlagChar c -> CliOptOk (CliOptShort c)
    | otherwise -> CliOptShortCharInvalid c
  _ -> CliOptShapeUnknown

-- | The long name of a CLI option, if it has one.
cliOptLongName :: CliOpt -> Maybe Text
cliOptLongName (CliOptLong l)   = Just l
cliOptLongName (CliOptBoth _ l) = Just l
cliOptLongName (CliOptShort _)  = Nothing

-- Known directive keys recognized inside argument / signature docstrings.
-- Includes the dotted families (`source`, `form`, `check.<kind>`,
-- `list.source`, `list.form`, `list.check.<kind>`) used by the new
-- CLI-argument shape design; the family heads are listed here for the
-- unknown-key warning even though full keys are dotted.
argDocDirectiveKeys :: [Text]
argDocDirectiveKeys =
  [ "name", "many", "stdin", "unroll", "default", "metavar"
  , "arg", "true", "false", "return"
  , "source", "form", "check.<kind>"
  , "list.source", "list.form", "list.check.<kind>"
  , "with", "render", "parse", "mime", "encoding", "epilogue"
  ]

-- | Whether a docstring key names a directive of an argument or signature.
directiveKnown :: Text -> Bool
directiveKnown k = case T.splitOn "." k of
  (h : _) -> h `elem` ["check", "list", "table"] || h `elem` argDocDirectiveKeys
  [] -> False

-- | Parse and lightly validate a media type (RFC 6838 `type/subtype`, e.g.
-- `image/png`). The media type is authoritative metadata -- it drives how a
-- value's bytes are labeled downstream (MCP content blocks, HTTP
-- Content-Type) -- so a malformed value is rejected rather than silently
-- accepted as prose.
parseMediaType :: Text -> Either Text Text
parseMediaType raw =
  let v = T.strip raw
   in if T.null v
        then Left "empty media type"
        else case T.splitOn "/" v of
          [a, b] | not (T.null a) && not (T.null b) -> Right v
          _ -> Left "expected a media type of the form `type/subtype` (e.g. image/png)"

-- | Parse the value of a `@source` field. OR-chains (`a|b`) are
-- rejected with a targeted error so the user can find the redundant
-- syntax. `auto` was the implicit default in earlier designs and is
-- never written explicitly.
parseSourceAtom :: Text -> Either Text SourceAtom
parseSourceAtom raw = case T.strip raw of
  "inline" -> Right SourceInline
  "file" -> Right SourceFile
  s | T.isInfixOf "|" s ->
        Left $ "OR-chains in `@source` (e.g. `file|inline`) are no longer"
            <> " supported; pick a single value (inline or file)."
    | s == "auto" ->
        Left $ "`@source auto` is not a writable value; auto is the implicit"
            <> " default. Either drop the field or pick `inline` / `file`."
    | otherwise ->
        Left $ "unknown source value '" <> s
            <> "'; expected one of: inline, file."

-- | Parse the value of a `@form` field. The meaningful atoms are
-- `list`, `table`, `bytes`, `bytes-only`, and `packet`. OR-chains are
-- rejected.
parseFormAtom :: Text -> Either Text FormAtom
parseFormAtom raw = case T.strip raw of
  "packet" -> Right FormPacket
  "bytes" -> Right FormBytes
  "bytes-only" -> Right FormBytesOnly
  "list" -> Right FormList
  "table" -> Right FormTable
  s | T.isInfixOf "|" s ->
        Left $ "OR-chains in `@form` (e.g. `packet|bytes`) are no longer"
            <> " supported; pick a single value."
    | s == "auto" ->
        Left $ "`@form auto` is not a writable value; auto is the implicit"
            <> " default. Either drop the field or pick `list`, `table`,"
            <> " `bytes`, `bytes-only`, or `packet`."
    | otherwise ->
        Left $ "unknown form value '" <> s
            <> "'; expected one of: list, table, bytes, bytes-only, packet."

-- | Parse a formatter directive value:
-- @\<flag-spec\> = \<handler\>[(\<arg\>[, \<arg\>]*)] [\<\@modifier\>]*@.
-- @\<flag-spec\>@ is @--long@ or @-x/--long@. Each @\<arg\>@ is a positional
-- @$N@ (1-based), @\@offset@, or @\@value@. Modifiers are @\@default@,
-- @\@stream@, and the fold triple @\@fold=@ \/ @\@init=@ \/ @\@combine=@;
-- @\@offset@ implies @\@stream@. The 'render' flag selects verbatim
-- output (@\@render@) over @-f@-formatted output (@\@with@).
parseWithSpec :: Bool -> Text -> Either Text WithSpec
parseWithSpec render raw =
  case T.breakOn "=" (T.strip raw) of
    (_, "") ->
      Left "expected `<flag-spec>=<handler>[(args)]` (missing `=`)."
    (flagPart, eqRest) -> do
      (short, long) <- parseWithFlagSpec flagPart
      (handler, args, modToks) <- parseHandlerAndMods (T.strip (T.drop 1 eqRest))
      (stream, def, foldMods) <- parseWithMods modToks
      fold <- foldSpecOf foldMods
      return WithSpec { wsShort = short
                      , wsLong = long
                      , wsTerm = EV handler
                      , wsRender = render
                      , wsStream = stream || ArgOffset `elem` args
                      , wsDefault = def
                      , wsArgs = args
                      , wsFold = fold
                      }

-- | Parse a `@parse` directive value: @\<name\>=\<handler\> [.ext ...]@.
parseParseSpec :: Text -> Either Text ParseSpec
parseParseSpec raw =
  case T.breakOn "=" (T.strip raw) of
    (_, "") -> Left "expected `<name>=<handler> [.ext ...]` (missing `=`)."
    (namePart, eqRest) -> do
      let name = T.strip namePart
      checkParseName name
      case T.words (T.drop 1 eqRest) of
        [] -> Left "handler name is empty after `=`."
        (handler : exts) -> do
          unless (isHandlerName handler) $
            Left ("`" <> handler <> "` is not a term name.")
          mapM_ checkParseExt exts
          return ParseSpec {psName = name, psHandler = EV handler, psExts = exts}
  where
    checkParseName n
      | T.null n = Left "format name is empty before `=`."
      | n == "morloc" =
          Left "`morloc` is reserved: `morloc:<path>` loads a morloc value."
      | not (T.all (\c -> isAsciiLower c || isDigitChar c || c == '-') n) =
          Left ("format name `" <> n <> "` may use only lowercase letters, digits and `-`.")
      | otherwise = Right ()
    checkParseExt e
      | T.length e < 2 || T.head e /= '.' =
          Left ("`" <> e <> "` is not a file extension; write it with a leading `.`, e.g. `.fq`.")
      | T.any isAsciiUpper e =
          Left ("extension `" <> e <> "` must be lowercase; extensions match regardless of case.")
      | T.any (\c -> c == '/' || c == ':') e =
          Left ("extension `" <> e <> "` may not contain `/` or `:`.")
      | otherwise = Right ()

-- | Append a `@parse` spec to an argument's earlier ones, rejecting a
-- repeated format name or an extension another format already claims.
addParseSpec :: [ParseSpec] -> ParseSpec -> Either Text [ParseSpec]
addParseSpec prior spec
  | psName spec `elem` map psName prior =
      Left ("format `" <> psName spec <> "` is declared twice on this argument.")
  | otherwise = case [ (e, psName p) | e <- psExts spec, p <- prior, e `elem` psExts p ] ++ dupWithin (psExts spec) of
      ((e, owner) : _) ->
        Left ("extension `" <> e <> "` is already claimed by format `" <> owner <> "` on this argument.")
      [] -> Right (prior ++ [spec])
  where
    dupWithin es = [ (e, psName spec) | Just e <- [firstDuplicate es] ]

-- | Split @\<handler\>[(args)] [mods]@ into the handler identifier, its parsed
-- argument list (empty if no parens), and the raw modifier tokens.
parseHandlerAndMods :: Text -> Either Text (Text, [ArgSource], [Text])
parseHandlerAndMods rest =
  let (ident, after) = spanHandlerName rest
  in if T.null ident
       then Left "term name is empty after `=`."
       else case T.uncons after of
         Just ('(', _) -> do
           (inside, afterParen) <- splitWithParen after
           args <- parseWithArgList inside
           return (ident, args, T.words afterParen)
         _ -> return (ident, [], T.words after)

-- | Extract the text inside a leading @(...)@ and whatever follows the @)@.
splitWithParen :: Text -> Either Text (Text, Text)
splitWithParen t =
  case T.breakOn ")" (T.drop 1 t) of
    (_, "") -> Left "missing `)` in formatter argument list."
    (inside, close) -> Right (inside, T.drop 1 close)

-- | Parse the comma-separated argument list inside a handler call.
parseWithArgList :: Text -> Either Text [ArgSource]
parseWithArgList inside
  | T.null (T.strip inside) = Right []
  | otherwise = mapM parseWithArg (T.splitOn "," inside)

parseWithArg :: Text -> Either Text ArgSource
parseWithArg raw =
  let t = T.strip raw
  in case T.uncons t of
       Just ('$', ds)
         | not (T.null ds), T.all isDigitChar ds ->
             let n = read (T.unpack ds) :: Int
             in if n == 0
                  then Left "positional arguments are 1-based; `$0` is invalid (did you mean `$1`?)."
                  else Right (ArgPos n)
       _ | t == "@offset" -> Right ArgOffset
         | t == "@value"  -> Right ArgValue
         | otherwise -> Left ("unrecognized formatter argument `" <> t
                              <> "`; expected `$N` (N >= 1), `@offset`, or `@value`.")

-- | Fold the trailing modifier tokens into the @\@stream@ and @\@default@
-- flags and the fold terms, the latter kept as an association list so that
-- adding a modifier means extending 'foldModNames' and 'foldSpecOf' and
-- nothing else. The terms stay out of 'WithSpec' until 'foldSpecOf' has
-- checked the triple is complete, so a partial fold is reported against the
-- text the user wrote.
parseWithMods :: [Text] -> Either Text (Bool, Bool, [(Text, Text)])
parseWithMods = go (False, False, [])
  where
    go acc [] = Right acc
    go (s, d, fs) (tok : rest) = case T.breakOn "=" tok of
      ("@stream", "")  -> go (True, d, fs) rest
      ("@default", "") -> go (s, True, fs) rest
      (name, eqRest)
        | name `elem` foldModNames ->
            if T.null eqRest
              -- `@fold = step` splits into three tokens, so the bare name
              -- arrives here and would otherwise read as an unknown modifier.
              then Left (name <> " takes a term, written `" <> name
                         <> "=<term>` with no spaces around `=`.")
              else do
                term <- foldTerm name (T.drop 1 eqRest)
                case lookup name fs of
                  Just _ -> Left ("duplicate `" <> name <> "` modifier.")
                  Nothing -> go (s, d, (name, term) : fs) rest
      _ -> Left ("unknown formatter modifier `" <> tok
                 <> "`; expected `@default`, `@stream`, `@fold=<term>`, "
                 <> "`@init=<term>` or `@combine=<term>`.")

foldModNames :: [Text]
foldModNames = ["@fold", "@init", "@combine"]

-- | Validate the right-hand side of a fold modifier as a bare term name.
foldTerm :: Text -> Text -> Either Text Text
foldTerm name raw
  | T.null raw = Left (name <> " is missing a term name after `=`.")
  | isHandlerName raw = Right raw
  | otherwise =
      Left (name <> " expects a bare term name, but got `" <> raw
            <> "`; a fold term takes no arguments here.")

-- | Assemble the fold triple, requiring all three parts or none.
--
-- All three are required because none can be defaulted: there is no
-- universal empty accumulator to seed a slot with, and no universal way
-- to merge two of them.
foldSpecOf :: [(Text, Text)] -> Either Text (Maybe FoldSpec)
foldSpecOf fs = case (lookup "@fold" fs, lookup "@init" fs, lookup "@combine" fs) of
  (Nothing, Nothing, Nothing) -> Right Nothing
  (Nothing, _, _) ->
    Left ("`@init`/`@combine` describe how a fold is seeded and merged, "
          <> "but this formatter declares no `@fold=<term>`.")
  (Just step, Just ini, Just comb) ->
    Right (Just (FoldSpec (EV step) (EV ini) (EV comb)))
  (Just _, ini, comb) ->
    Left ("`@fold` needs " <> missing <> "; a fold seeds one accumulator "
          <> "per worker and merges them at the end.")
    where
      missing = T.intercalate " and "
        ([ "`@init=<term>`" | isNothing ini ] <> [ "`@combine=<term>`" | isNothing comb ])

isWithIdentChar :: Char -> Bool
isWithIdentChar c = isShortFlagChar c || isDigitChar c || c == '_' || c == '\''

-- | A handler names a term, bare or under a namespace (`M.fmt`, MOD-19).
isHandlerName :: Text -> Bool
isHandlerName t = not (T.null t) && fst (spanHandlerName t) == t

spanHandlerName :: Text -> (Text, Text)
spanHandlerName t =
  let (first, rest) = T.span isWithIdentChar t
   in case T.uncons rest of
        Just ('.', rest')
          | Just (c, _) <- T.uncons first
          , isAsciiUpper c ->
              let (name, after) = T.span isWithIdentChar rest'
               in if T.null name then (first, rest) else (first <> "." <> name, after)
        _ -> (first, rest)

isDigitChar :: Char -> Bool
isDigitChar c = c >= '0' && c <= '9'

parseWithFlagSpec :: Text -> Either Text (Maybe Char, Text)
parseWithFlagSpec txt = case parseCliOpt txt of
  CliOptOk (CliOptLong l)
    | isLongFlagName (T.unpack l) -> Right (Nothing, l)
    | otherwise -> Left (longFlagInvalidMsg (T.unpack l))
  CliOptOk (CliOptBoth c l)
    | isLongFlagName (T.unpack l) -> Right (Just c, l)
    | otherwise -> Left (longFlagInvalidMsg (T.unpack l))
  CliOptOk (CliOptShort _) -> Left
    $ "short-only flag spec is not allowed on `@with`; every terminal "
    <> "action must declare a long form (e.g. `-l/--lines=fmt_lines` "
    <> "or `--lines=fmt_lines`). The long form is what `--help` shows "
    <> "as a stable descriptor."
  CliOptShortCharInvalid c -> Left (shortCharInvalidMsg c)
  CliOptShapeUnknown -> Left
    $ "unrecognized flag spec; expected `-x/--long` or `--long`, e.g. "
    <> "`-l/--lines` or `--csv`."

isLongFlagName :: String -> Bool
isLongFlagName [] = False
isLongFlagName (h : rest) =
  isLongFlagFirst h && all isLongFlagRest rest
  where
    isLongFlagFirst c = c >= 'a' && c <= 'z'
    isLongFlagRest c =
         (c >= 'a' && c <= 'z')
      || (c >= '0' && c <= '9')
      || c == '-'

shortCharInvalidMsg :: Char -> Text
shortCharInvalidMsg c =
  "invalid short option character '" <> T.singleton c
  <> "' in `@with` spec. Short options must be a single ASCII letter "
  <> "(a-z, A-Z); digits are forbidden because they collide with "
  <> "negative-number argv values."

longFlagInvalidMsg :: String -> Text
longFlagInvalidMsg rest =
  "invalid long flag name `--" <> T.pack rest
  <> "` in `@with` spec. Long names must be lowercase-kebab: start "
  <> "with a lowercase letter, then any of [a-z0-9-]."

-- | Parse a check kind + value. Only `path` is recognized in v1.
--
-- Path modes follow the Python `open()` convention adapted to a
-- pre-open filesystem predicate:
--
--   r  = exists and readable       (input file)
--   w  = writable or creatable     (output file; create-or-overwrite)
--   x  = does not exist yet, parent writable (exclusive create)
--   rw = exists, readable, writable (in-place update)
parseCheck :: Text -> Text -> Either Text Check
parseCheck kind raw = case kind of
  "path" -> let v = T.strip raw in
            case v of
              "r"  -> Right (CheckPath (PathPerm "r"))
              "w"  -> Right (CheckPath (PathPerm "w"))
              "x"  -> Right (CheckPath (PathPerm "x"))
              "rw" -> Right (CheckPath (PathPerm "rw"))
              ""   -> Left "path check value is empty; expected one of: r, w, x, rw"
              _    -> Left $ "invalid path mode '" <> v
                          <> "': expected one of: r, w, x, rw"
  k -> Left $ "unknown check kind '" <> k <> "'; v1 supports: path"

-- Known directive keys recognized on `source` declarations.
sourceDocDirectiveKeys :: [Text]
sourceDocDirectiveKeys = ["name", "rsize"]

-- | An unrecognized `@keyword` is a mistake: demoting it to prose without
-- saying so leaves the interface quietly different from the one the author
-- wrote.
unknownDirectiveWarning :: [Text] -> Text -> [Text]
unknownDirectiveWarning knownKeys k = [msg]
  where
    near = [n | n <- knownKeys, withinOneEdit k n]
    msg =
      "warning: docstring directive '" <> k <> "' is not recognized"
      <> (if null near
            then " (recognized: " <> T.intercalate ", " knownKeys <> ")"
            else " (did you mean one of: " <> T.intercalate ", " near <> "?)")
      <> "; if this line was meant as prose, prefix its content with "
      <> "'\\' to suppress this warning"

-- | True when one insertion, deletion, substitution or transposition turns
-- the first word into the second, compared without regard to case.
withinOneEdit :: Text -> Text -> Bool
withinOneEdit a b = go (T.unpack (T.toLower a)) (T.unpack (T.toLower b))
  where
    go xs ys
      | xs == ys = True
      | otherwise = case (xs, ys) of
          ([], zs) -> length zs == 1
          (zs, []) -> length zs == 1
          (x : xt, y : yt)
            | x == y -> go xt yt
            | otherwise ->
                xt == yt
                  || xt == (y : yt)
                  || (x : xt) == yt
                  || (case (xt, yt) of
                        (x2 : xr, y2 : yr) -> x == y2 && x2 == y && xr == yr
                        _ -> False)

-- | Parse a single CLI-option directive value into the
-- [`ArgDocVars`] slot, recording an error when the value is not a flag
-- spec.
applyCliOptDirective ::
  Text -> -- directive key, used in error messages
  Text -> -- raw value text
  ([Text], Maybe CliOpt)
applyCliOptDirective k v = case parseCliOpt v of
  CliOptOk o
    | Just l <- cliOptLongName o, "_" `T.isPrefixOf` l ->
        let msg =
              "invalid long flag name in `@" <> k <> " " <> v <> "`: `--" <> l
              <> "` may not begin with an underscore; leading-underscore names "
              <> "are reserved for compiler-generated argument identifiers."
         in ([msg], Nothing)
    | otherwise -> ([], Just o)
  CliOptShapeUnknown ->
    ( [ "unrecognized flag spec in `@" <> k <> " " <> v <> "`; expected `-x`, "
        <> "`--long` or `-x/--long`, e.g. `-m`, `--max-count` or `-m/--max-count`" ]
    , Nothing )
  CliOptShortCharInvalid c ->
    let msg =
          "invalid short option character in `@" <> k <> " " <> v <> "`: "
          <> "got '" <> T.singleton c <> "'. "
          <> "Short options must use a single ASCII letter "
          <> "(a-z, A-Z); digits are forbidden because they collide "
          <> "with negative number arguments (e.g. '-5'). Use a "
          <> "letter, or a long form such as `--count`."
     in ([msg], Nothing)

-- | Parse the docstring lines of one term, argument, or type. An
-- `@epilogue` directive opens a block: every later line, directive-shaped
-- or not, is kept verbatim in that block until the docstring ends or
-- another `@epilogue` opens the next one. Blank lines survive, so an
-- examples block can be spaced and commented.
processArgDocLines :: [Text] -> ([Text], [Text], ArgDocVars)
processArgDocLines = finalize . foldl step ([], [], defaultValue, Nothing)
  where
    finalize (errs, ws, d, cur) = (errs, ws, closeEpilogue d cur)

    closeEpilogue d Nothing = d
    closeEpilogue d (Just epi) = d {docEpilogues = docEpilogues d <> [epi]}

    step (errs, ws, d, Just epi) line = case parseDocKV line of
      DocDirective "epilogue" _ -> (errs, ws, closeEpilogue d (Just epi), Just [])
      DocDesc v -> (errs, ws, d, Just (epi <> [v]))
      DocDirective _ _ -> (errs, ws, d, Just (epi <> [docDescLine line]))
    step (errs, ws, d, Nothing) line = case parseDocKV line of
      DocDirective "epilogue" _ -> (errs, ws, d, Just [])
      _ -> let (errs', ws', d') = stepDirective (errs, ws, d) line
            in (errs', ws', d', Nothing)

    stepDirective (errs, ws, d) line = case parseDocKV line of
      DocDesc v
        | T.null v -> (errs, ws, d)
        | otherwise -> (errs, ws, d {docLines = docLines d <> [v]})
      DocDirective k v -> case T.splitOn "." k of
        ["name"] -> (errs, ws, d {docName = Just v})
        ["many"] -> boolCase errs ws d k v (\b -> d {docMany = Just b})
        ["stdin"] -> boolCase errs ws d k v (\b -> d {docStdin = Just b})
        ["unroll"] -> boolCase errs ws d k v (\b -> d {docUnroll = Just b})
        ["default"] -> (errs, ws, d {docDefault = Just v})
        ["metavar"] -> (errs, ws, d {docMetavar = Just v})
        ["arg"] ->
          let (es, o) = applyCliOptDirective k v
           in (errs <> es, ws, d {docArg = o})
        ["true"] ->
          let (es, o) = applyCliOptDirective k v
           in (errs <> es, ws, d {docTrue = o})
        ["false"] ->
          let (es, o) = applyCliOptDirective k v
           in (errs <> es, ws, d {docFalse = o})
        ["return"] -> (errs, ws, d {docReturn = Just v})
        ["source"] -> case parseSourceAtom v of
          Right a -> (errs, ws, d {docSource = Just a})
          Left e  -> (errs <> ["in `@source " <> v <> "`: " <> e], ws, d)
        ["form"] -> case parseFormAtom v of
          Right a -> (errs, ws, d {docForm = Just a})
          Left e  -> (errs <> ["in `@form " <> v <> "`: " <> e], ws, d)
        ["check", kind] -> case parseCheck kind v of
          Right c -> (errs, ws, d {docChecks = docChecks d <> [c]})
          Left e  -> (errs <> ["in `@check." <> kind <> " " <> v <> "`: " <> e], ws, d)
        ["list", "source"] -> case parseSourceAtom v of
          Right a -> (errs, ws, d {docListSource = Just a})
          Left e  -> (errs <> ["in `@list.source " <> v <> "`: " <> e], ws, d)
        ["list", "form"] -> case parseFormAtom v of
          Right a -> (errs, ws, d {docListForm = Just a})
          Left e  -> (errs <> ["in `@list.form " <> v <> "`: " <> e], ws, d)
        ["list", "check", kind] -> case parseCheck kind v of
          Right c -> (errs, ws, d {docListChecks = docListChecks d <> [c]})
          Left e  -> (errs <> ["in `@list.check." <> kind <> " " <> v <> "`: " <> e], ws, d)
        ["with"] -> withCase errs ws d False "with" v
        ["render"] -> withCase errs ws d True "render" v
        ["with", "buffer"] -> (errs <> [retiredBufferMsg "with"], ws, d)
        ["render", "buffer"] -> (errs <> [retiredBufferMsg "render"], ws, d)
        ["parse"] -> case parseParseSpec v >>= addParseSpec (docParse d) of
          Right ps -> (errs, ws, d {docParse = ps})
          Left e   -> (errs <> ["in `@parse " <> v <> "`: " <> e], ws, d)
        ["mime"] -> case parseMediaType v of
          Right mt -> (errs, ws, d {docMime = Just mt})
          Left e   -> (errs <> ["in `@mime " <> v <> "`: " <> e], ws, d)
        ["encoding"] -> case T.strip v of
          "base64" -> (errs, ws, d {docEncoding = Just EncodingBase64})
          _ -> (errs <> ["in `@encoding " <> v <> "`: the one encoding is `base64`"], ws, d)
        ("table" : _ : _) ->
          (errs <> ["`@" <> k <> "`: the `@table.` directives are reserved, and none is defined yet"], ws, d)
        _ ->
          let w = unknownDirectiveWarning argDocDirectiveKeys k
           in (errs, ws <> w, d {docLines = docLines d <> [docDescLine line]})

    boolCase errs ws d k v set = case flagValue v of
      Just b -> (errs, ws, set b)
      Nothing ->
        ( errs <> ["in `@" <> k <> " " <> v <> "`: expected `true` or `false`, or no value for true"]
        , ws, d )

    -- Parse one `with`/`render` directive into a WithSpec, appending it to
    -- docWith (or an error to errs).
    withCase errs ws d render kw v =
      case parseWithSpec render v of
        Right ws' -> (errs, ws, d {docWith = docWith d <> [ws']})
        Left e -> (errs <> ["in `@" <> kw <> " " <> v <> "`: " <> e], ws, d)

    -- The `.buffer` suffix is retired; streaming is now the `@stream` modifier.
    retiredBufferMsg kw =
      "`@" <> kw <> ".buffer` is retired; write `@" <> kw
      <> " <flag>=<handler> @stream` (the `@stream` modifier selects per-batch "
      <> "streaming; its absence means whole-list gather)."

-- | Value of a boolean flag directive. A bare `@many` (no value) is True by
-- presence; any value other than true or false is unreadable.
flagValue :: Text -> Maybe Bool
flagValue v = case T.strip v of
  "" -> Just True
  "true" -> Just True
  "True" -> Just True
  "false" -> Just False
  "False" -> Just False
  _ -> Nothing

processModuleDocLines :: [Text] -> ([Text], [Text], [[Text]])
processModuleDocLines lns = finalize (foldl step ([], Nothing, []) lns)
  where
    step (desc, curEpi, epis) line = case parseDocKV line of
      DocDesc v -> case curEpi of
        Nothing -> (desc <> [v], Nothing, epis)
        Just epi -> (desc, Just (epi <> [v]), epis)
      DocDirective k _v -> case k of
        "epilogue" ->
          let epis' = case curEpi of
                Nothing -> epis
                Just epi -> epis <> [epi]
          in (desc, Just [], epis')
        _ ->
          let line' = docDescLine line
          in case curEpi of
            Nothing -> (desc <> [line'], Nothing, epis)
            Just epi -> (desc, Just (epi <> [line']), epis)

    finalize (desc, curEpi, epis) =
      let epis' = case curEpi of
            Nothing -> epis
            Just epi -> epis <> [epi]
      in (warns, desc, epis')

    -- an unknown keyword outside an epilogue, which keeps lines verbatim
    warns = concat (snd (mapAccumL warnLine False lns))
    warnLine inEpi l = case parseDocKV l of
      DocDirective "epilogue" _ -> (True, [])
      DocDirective k _ | not inEpi -> (inEpi, unknownDirectiveWarning ["epilogue"] k)
      _ -> (inEpi, [])

-- | Apply `source`-level docstring directives, returning (errors, warnings,
-- source). Errors are fatal and reported by 'applySourceDocsD'.
--
-- `rsize` values are validated here rather than silently coerced. An
-- unparseable word used to be dropped by 'mapMaybe', so a typo
-- (@\@rsize to@) left the directive empty and the function was called flat --
-- silently producing the very calling convention the directive existed to
-- override. A non-positive value parsed fine and then emitted an empty call
-- group, which failed at run time inside the pool. Both are rejected at the
-- declaration now, where the source position is available.
applySourceDocs :: [Text] -> Source -> ([Text], [Text], Source)
applySourceDocs lns src = foldl step ([], [], src) lns
  where
    step (errs, ws, s) line = case parseDocKV line of
      DocDesc v
        | T.null v -> (errs, ws, s)
        | otherwise -> (errs, ws, s {srcNote = srcNote s <> [v]})
      DocDirective k v -> case k of
        "name" -> (errs, ws, s {srcName = SrcName v})
        "rsize" -> case parseRsize v of
          Left e -> (errs <> [e], ws, s)
          Right ns -> (errs, ws, s {srcRsize = ns})
        _ ->
          let w = unknownDirectiveWarning sourceDocDirectiveKeys k
           in (errs, ws <> w, s {srcNote = srcNote s <> [docDescLine line]})

-- | Parse an `rsize` value: one or more positive integers separated by
-- whitespace. Each is the size of a leading call group; the final group is
-- implicit, which is why a group of zero arguments is meaningless.
parseRsize :: Text -> Either Text [Int]
parseRsize v =
  case T.words v of
    [] -> Left "`@rsize`: expected one or more positive integers, got nothing"
    ws -> mapM parseOne ws
  where
    parseOne w = case reads (T.unpack w) :: [(Int, String)] of
      [(n, "")]
        | n >= 1 -> Right n
        | otherwise ->
            Left $
              "`@rsize`: call-group sizes must be at least 1, got '" <> w
                <> "'. Each value is the number of arguments in one call; a"
                <> " group of zero arguments would emit an empty call."
      _ ->
        Left $
          "`@rsize`: expected a positive integer, got '" <> w
            <> "'. The value is a whitespace-separated list of call-group"
            <> " sizes, e.g. `@rsize 1` or `@rsize 1 1`."

-- | Parse docstring lines, passing warnings on to the caller and failing
-- the compile at @pos@ when a directive value is malformed.
docLinesD :: Pos -> [Text] -> D ArgDocVars
docLinesD pos ls = do
  let (errs, ws, v) = processArgDocLines ls
  dwarn ws
  case errs of
    [] -> return v
    (e : _) -> dfail pos (T.unpack e)

-- | Long names an output action may not take, with the reason.
reservedActionLongs :: [(Text, Text)]
reservedActionLongs =
  [ ("help", "`--help` is always available")
  , ("no-stdout", "`--no-stdout` is available on every command with terminal actions")
  , ("raw", "`raw` names the command's own value when an action is selected by name (HTTP `?render=`, MCP `_render`)")
  ]

-- | Validate signature-preamble `@with` specs: reject duplicate short/
-- long names within one export, reject collisions with reserved
-- command-scope flags (`-h`, `--help`), and reject collisions with the
-- signature's own argument-declared CLI names. The last is important
-- because the nexus registers `@with` flags on the same clap Command
-- as the arg-declared ones; a collision would abort the clap builder.
validateSigWith :: Pos -> [WithSpec] -> [ArgDocVars] -> D ()
validateSigWith pos specs argDocs = do
  let longs = [wsLong s | s <- specs]
      shorts = [c | s <- specs, Just c <- [wsShort s]]
      (argLongs, argShorts) = collectArgCliNames argDocs
      argLongSet = Set.fromList argLongs
      argShortSet = Set.fromList argShorts
  reportIfJust pos (firstDuplicate longs) $ \l ->
    "duplicate `@with` long name `--" <> l
    <> "` in this signature. Each terminal action needs a unique long form."
  reportIfJust pos (firstDuplicate shorts) $ \c ->
    "duplicate `@with` short name `-" <> T.singleton c
    <> "` in this signature. Each terminal action needs a unique short form."
  reportIfAny pos [(s, why) | s <- specs, Just why <- [lookup (wsLong s) reservedActionLongs]] $
    \(s, why) ->
      "`" <> (if wsRender s then "@render" else "@with") <> "` long name `--" <> wsLong s
        <> "` is reserved: " <> why <> "; pick a different long name."
  unless (null specs) $
    reportIfAny pos [l | l <- argLongs, l == "no-stdout"] $ \l ->
      "argument long name `--" <> l
      <> "` collides with a reserved command-scope flag. `--no-stdout` is "
      <> "available on every command with terminal actions; pick a different "
      <> "long name."
  reportIfAny pos [c | c <- shorts, c == 'h'] $ \c ->
    "`@with` short name `-" <> T.singleton c
    <> "` collides with a reserved command-scope flag. `-h` is always "
    <> "available; pick a different short letter."
  reportIfAny pos [l | l <- longs, Set.member l argLongSet] $ \l ->
    "`@with` long name `--" <> l
    <> "` already appears on one of this signature's own argument "
    <> "declarations (via `@arg` / `@true` / `@false`). Pick a different "
    <> "long name for the terminal action."
  reportIfAny pos [c | c <- shorts, Set.member c argShortSet] $ \c ->
    "`@with` short name `-" <> T.singleton c
    <> "` already appears on one of this signature's own argument "
    <> "declarations (via `@arg` / `@true` / `@false`). Pick a different "
    <> "short letter for the terminal action."
  reportIfAny pos (drop 1 [wsLong s | s <- specs, wsDefault s]) $ \l ->
    "`@default` is declared on more than one terminal action in this "
    <> "signature; `--" <> l <> "` is the second. Exactly one action may "
    <> "run when the caller names none."

reportIfAny :: Pos -> [a] -> (a -> Text) -> D ()
reportIfAny _ [] _ = return ()
reportIfAny pos (x : _) f = dfail pos (T.unpack (f x))

reportIfJust :: Pos -> Maybe a -> (a -> Text) -> D ()
reportIfJust _ Nothing _ = return ()
reportIfJust pos (Just x) f = dfail pos (T.unpack (f x))

-- | Extract every long/short CLI name declared by an argument's docstring.
-- Handles the `@arg`, `@true`, `@false` fields (each of which can encode
-- a short-only / long-only / both spec).
collectArgCliNames :: [ArgDocVars] -> ([Text], [Char])
collectArgCliNames vs =
  ( concatMap longsOf slots, concatMap shortsOf slots )
  where
    slots = concatMap (\v -> [docArg v, docTrue v, docFalse v]) vs
    longsOf (Just (CliOptLong l)) = [l]
    longsOf (Just (CliOptBoth _ l)) = [l]
    longsOf _ = []
    shortsOf (Just (CliOptShort c)) = [c]
    shortsOf (Just (CliOptBoth c _)) = [c]
    shortsOf _ = []

firstDuplicate :: Ord a => [a] -> Maybe a
firstDuplicate = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs

-- | Reject any `@with` atom that appears somewhere other than a
-- signature preamble. Used for per-argument docstrings, record-field
-- docstrings, type-alias docstrings, etc. `@with` is command-only.
-- | Collect the docstrings attached to a named-type declaration: the block
-- above the declaration keyword, and the block above each field. Both record
-- spellings go through here, so `record X where` and `record X = X { .. }`
-- generate the same documentation.
namTypeDocs :: Pos -> [(Located, Key, TypeU)] -> D ArgDoc
namTypeDocs declPos locEntries = do
  recDocs <- lookupDocsAt declPos
  recDocVars <- docLinesD declPos recDocs
  rejectDeclDirectivesHere declPos "a record declaration" recDocVars
  rejectEncodingHere declPos "a record declaration" recDocVars
  fieldDocs <-
    mapM
      (\(loc, k, _) -> do
          let p = locPos loc
          dl <- lookupDocsAt p
          fieldDoc <- docLinesD p dl
          rejectDeclDirectivesHere p "a record field" fieldDoc
          return (k, fieldDoc))
      locEntries
  return (ArgDocRec recDocVars fieldDocs)

-- | Collect the docstrings attached to a `data` declaration: the block
-- above the keyword, and the block above each constructor. A constructor
-- takes prose only; the directives that shape a command-line argument
-- belong to the argument, not to one of the values it may hold.
dataTypeDocs :: Pos -> [(Located, Located, Text, [TypeU])] -> D ArgDoc
dataTypeDocs declPos ctors = do
  typeDocs <- lookupDocsAt declPos
  typeVars <- docLinesD declPos typeDocs
  rejectDeclDirectivesHere declPos "a data declaration" typeVars
  rejectEncodingHere declPos "a data declaration" typeVars
  ctorDocs <-
    mapM
      (\(lead, tok, name, _) -> do
          -- The block sits above whichever token starts the constructor's
          -- line: the `=` or `|` in the usual layout, the name itself when
          -- the bar ends the previous line.
          (p, dl) <- lookupItemDocs [locPos lead] (locPos tok)
          vars <- docLinesD p dl
          rejectDirectivesOnCtor p name vars
          return (name, vars))
      ctors
  return (ArgDocData typeVars ctorDocs)

-- | A constructor's docstring may describe it and nothing more.
rejectDirectivesOnCtor :: Pos -> Text -> ArgDocVars -> D ()
rejectDirectivesOnCtor pos name v =
  case [ d | (d, present) <- directives, present ] of
    [] -> return ()
    (d : _) ->
      dfail pos . T.unpack $
        "`@" <> d <> "` is not allowed on constructor `" <> name
          <> "`; a constructor's docstring may only describe it"
  where
    directives =
      [ ("name", isJust (docName v))
      , ("many", isJust (docMany v))
      , ("stdin", isJust (docStdin v))
      , ("unroll", isJust (docUnroll v))
      , ("default", isJust (docDefault v))
      , ("metavar", isJust (docMetavar v))
      , ("arg", isJust (docArg v))
      , ("true", isJust (docTrue v))
      , ("false", isJust (docFalse v))
      , ("return", isJust (docReturn v))
      , ("source", isJust (docSource v))
      , ("form", isJust (docForm v))
      , ("check", not (null (docChecks v)))
      , ("list.source", isJust (docListSource v))
      , ("list.form", isJust (docListForm v))
      , ("list.check", not (null (docListChecks v)))
      , ("with", not (null (docWith v)))
      , ("parse", not (null (docParse v)))
      , ("mime", isJust (docMime v))
      , ("encoding", isJust (docEncoding v))
      , ("epilogue", not (null (docEpilogues v)))
      ]

rejectWithHere :: Pos -> Text -> ArgDocVars -> D ()
rejectWithHere pos ctx v = do
  case docWith v of
    [] -> return ()
    (s : _) -> dfail pos . T.unpack $
      "`@with` is not allowed on " <> ctx
      <> "; it may only appear in a signature preamble (the `--'` "
      <> "lines directly above `name ::`). Offending atom: `@with "
      <> renderWithSpec s <> "`."
  case docEpilogues v of
    [] -> return ()
    _ -> dfail pos . T.unpack $
      "`@epilogue` is not allowed on " <> ctx
      <> "; it may only appear in a signature preamble (the `--'` "
      <> "lines directly above `name ::`) or above `module`."

-- | Reject the directives that belong to a command's signature (`@with`,
-- `@epilogue`, `@parse`) in a docstring that is not part of one.
rejectDeclDirectivesHere :: Pos -> Text -> ArgDocVars -> D ()
rejectDeclDirectivesHere pos ctx v = rejectWithHere pos ctx v >> rejectParseHere pos ctx v

-- | `@encoding` reaches a byte list through a return, a record field or a
-- type alias (WIRE-13); anywhere else it reaches none.
rejectEncodingHere :: Pos -> Text -> ArgDocVars -> D ()
rejectEncodingHere pos ctx v = case docEncoding v of
  Nothing -> return ()
  Just _ -> dfail pos . T.unpack $
    "`@encoding` is not allowed on " <> ctx
      <> "; it may only appear on a return, a record field or a type alias."

-- | `@parse` describes how one command argument is read at the command line,
-- so it belongs only in that argument's docstring.
rejectParseHere :: Pos -> Text -> ArgDocVars -> D ()
rejectParseHere pos ctx v = case docParse v of
  [] -> return ()
  (p : _) -> dfail pos . T.unpack $
    "`@parse` is not allowed on " <> ctx
    <> "; it may only appear in the docstring of a command argument. "
    <> "Offending atom: `@parse " <> psName p <> "=" <> unEVar (psHandler p) <> "`."

renderWithSpec :: WithSpec -> Text
renderWithSpec WithSpec{wsShort = mShort, wsLong = l, wsTerm = EV t, wsFold = mFold} =
  flag <> "=" <> t <> foldMods
  where
    flag = case mShort of
      Just c -> "-" <> T.singleton c <> "/--" <> l
      Nothing -> "--" <> l
    foldMods = case mFold of
      Nothing -> ""
      Just (FoldSpec (EV step) (EV ini) (EV comb)) ->
        " @fold=" <> step <> " @init=" <> ini <> " @combine=" <> comb

-- | D-monad wrapper: apply `source` docstring lines and accumulate warnings.
applySourceDocsD :: Pos -> [Text] -> Source -> D Source
applySourceDocsD pos ls src = do
  let (errs, ws, s) = applySourceDocs ls src
  dwarn ws
  case errs of
    [] -> return s
    (e : _) -> dfail pos (T.unpack e)

--------------------------------------------------------------------
-- Type helpers
--------------------------------------------------------------------

forallWrap :: [TVar] -> TypeU -> TypeU
forallWrap [] t = t
forallWrap (v : vs) t = ForallU v (forallWrap vs t)

-- | Extract LabeledU wrappers from function argument types.
-- Returns a map from nat var name to argument position index,
-- and the type with all LabeledU stripped.
extractLabels :: TypeU -> (Map.Map TVar Int, TypeU)
extractLabels = go
  where
    go (ForallU v t) = let (labels, t') = go t in (labels, ForallU v t')
    go (FunU args ret) =
      let (labels, args') = extractFromArgs 0 args
          ret' = stripLabels ret
       in (labels, FunU args' ret')
    go t = (Map.empty, stripLabels t)

    extractFromArgs :: Int -> [TypeU] -> (Map.Map TVar Int, [TypeU])
    extractFromArgs _ [] = (Map.empty, [])
    extractFromArgs idx (LabeledU v inner : rest) =
      let (labels, rest') = extractFromArgs (idx + 1) rest
       in (Map.insert v idx labels, stripLabels inner : rest')
    extractFromArgs idx (t : rest) =
      let (labels, rest') = extractFromArgs (idx + 1) rest
       in (labels, stripLabels t : rest')

    stripLabels :: TypeU -> TypeU
    stripLabels (LabeledU _ t) = stripLabels t
    stripLabels (ForallU v t) = ForallU v (stripLabels t)
    stripLabels (FunU ts t) = FunU (map stripLabels ts) (stripLabels t)
    stripLabels (AppU t ts) = AppU (stripLabels t) (map stripLabels ts)
    stripLabels (NamU o v ps rs) = NamU o v (map stripLabels ps) [(k, stripLabels t) | (k, t) <- rs]
    stripLabels (EffectU effs t) = EffectU effs (stripLabels t)
    stripLabels (OptionalU t) = OptionalU (stripLabels t)
    stripLabels (OpU op args) = OpU op (map stripLabels args)
    stripLabels (LitU (LRec fs)) = LitU (LRec [(k, stripLabels v) | (k, v) <- fs])
    stripLabels (LitU (LList es)) = LitU (LList (map stripLabels es))
    stripLabels (LitU (LSet es)) = LitU (LSet (map stripLabels es))
    stripLabels (ExistU v (ps, pc) (rs, rc)) = ExistU v (map stripLabels ps, pc) (map (second stripLabels) rs, rc)
    stripLabels t = t

quantifyType :: TypeU -> TypeU
quantifyType t =
  let natVars = collectNatVars t
      strVars = collectStrVars t
      recVars = collectRecVars t
      t1 = promoteNatVars natVars t
      t2 = promoteStrVars strVars t1
      t3 = promoteRecVars recVars t2
      typeVars = nub (collectGenVars t3)
   in forallWrap typeVars t3
  where
    -- Collect type variables (excluding NatVarU/StrVarU which are already promoted)
    collectGenVars :: TypeU -> [TVar]
    collectGenVars (VarU v@(TV name))
      | isTypeVariableName name = [v]
      | otherwise = []
    collectGenVars (ForallU v inner) = filter (/= v) (collectGenVars inner)
    collectGenVars (AppU f args) = collectGenVars f ++ concatMap collectGenVars args
    collectGenVars (FunU args ret) = concatMap collectGenVars args ++ collectGenVars ret
    collectGenVars (NamU _ _ ts entries) = concatMap collectGenVars ts ++ concatMap (collectGenVars . snd) entries
    collectGenVars (EffectU _ inner) = collectGenVars inner
    collectGenVars (OptionalU inner) = collectGenVars inner
    collectGenVars (OpU _ args) = concatMap collectGenVars args
    collectGenVars (LitU (LRec fs)) = concatMap (collectGenVars . snd) fs
    collectGenVars (LitU (LList es)) = concatMap collectGenVars es
    collectGenVars (LitU (LSet es)) = concatMap collectGenVars es
    collectGenVars (LabeledU _ inner) = collectGenVars inner
    collectGenVars _ = []

    -- Collect variables that appear in nat-kinded positions:
    -- Only inside NatAddU, NatMulU, NatSubU, NatDivU.
    -- Typedef-based detection (e.g., Tensor2 params) is handled by refineKinds.
    collectNatVars :: TypeU -> Set.Set TVar
    collectNatVars = go False
      where
        go inNat (VarU v@(TV name))
          | inNat, isTypeVariableName name = Set.singleton v
          | otherwise = Set.empty
        go _ (NatVarU v) = Set.singleton v
        go _ (IntVarU v) = Set.singleton v
        go _ (ForallU _ inner) = go False inner
        go _ (AppU f args) = go False f <> Set.unions (map (go False) args)
        go _ (FunU args ret) = Set.unions (map (go False) args) <> go False ret
        go _ (NamU _ _ ts entries) = Set.unions (map (go False) ts) <> Set.unions (map (go False . snd) entries)
        go _ (EffectU _ inner) = go False inner
        go _ (OptionalU inner) = go False inner
        go _ (NatLitU _) = Set.empty
        go _ (NatAddU a b) = go True a <> go True b
        go _ (NatMulU a b) = go True a <> go True b
        go _ (NatSubU a b) = go True a <> go True b
        go _ (NatDivU a b) = go True a <> go True b
        go _ (StrConcatU a b) = go False a <> go False b
        go inNat (LabeledU _ inner) = go inNat inner
        go _ _ = Set.empty

    -- Collect variables that appear inside StrConcatU (str-kinded operator).
    -- Mirrors collectNatVars; typedef-based detection (e.g., labels in Table
    -- params) is handled by refineKinds. See plans/tables/04-str-solver-scope.md.
    collectStrVars :: TypeU -> Set.Set TVar
    collectStrVars = go False
      where
        go inStr (VarU v@(TV name))
          | inStr, isTypeVariableName name = Set.singleton v
          | otherwise = Set.empty
        go _ (StrVarU v) = Set.singleton v
        go _ (ForallU _ inner) = go False inner
        go _ (AppU f args) = go False f <> Set.unions (map (go False) args)
        go _ (FunU args ret) = Set.unions (map (go False) args) <> go False ret
        go _ (NamU _ _ ts entries) = Set.unions (map (go False) ts) <> Set.unions (map (go False . snd) entries)
        go _ (EffectU _ inner) = go False inner
        go _ (OptionalU inner) = go False inner
        go _ (StrConcatU a b) = go True a <> go True b
        go _ (NatAddU a b) = go False a <> go False b
        go _ (NatMulU a b) = go False a <> go False b
        go _ (NatSubU a b) = go False a <> go False b
        go _ (NatDivU a b) = go False a <> go False b
        go inStr (LabeledU _ inner) = go inStr inner
        go _ _ = Set.empty

    -- Collect variables that appear inside Rec-kinded operators (RecExtendU,
    -- RecUnionU, RecDiffU, RecIntersectU). Mirrors collectStrVars; typedef-
    -- based detection (e.g. `r :: Rec` typedef param) is in refineKinds.
    collectRecVars :: TypeU -> Set.Set TVar
    collectRecVars = go False
      where
        go inRec (VarU v@(TV name))
          | inRec, isTypeVariableName name = Set.singleton v
          | otherwise = Set.empty
        go _ (RecVarU v) = Set.singleton v
        go _ (ForallU _ inner) = go False inner
        go _ (AppU f args) = go False f <> Set.unions (map (go False) args)
        go _ (FunU args ret) = Set.unions (map (go False) args) <> go False ret
        go _ (NamU _ _ ts entries) = Set.unions (map (go False) ts) <> Set.unions (map (go False . snd) entries)
        go _ (EffectU _ inner) = go False inner
        go _ (OptionalU inner) = go False inner
        -- Rec operators put their tail/operand in a Rec-kinded position;
        -- the field-type slot of RecExtendU is regular Type-kinded, so we
        -- only treat the rest-of-rec position as Rec-kinded.
        go _ (RecExtendU _ a b) = go False a <> go True b
        go _ (RecUnionU a b) = go True a <> go True b
        go _ (RecDiffU a _) = go True a
        go _ (RecIntersectU a b) = go True a <> go True b
        go inRec (LabeledU _ inner) = go inRec inner
        go _ _ = Set.empty

-- | Generic VarU -> kind-specific variable promotion. The 'lift' callback
-- replaces a matching 'VarU' with the kind-specific carrier; all other
-- forms recurse uniformly.
promoteVars :: (TVar -> TypeU) -> Set.Set TVar -> TypeU -> TypeU
promoteVars lift vars = go
  where
    go (VarU v)
      | Set.member v vars = lift v
      | otherwise = VarU v
    go (ExistU v (ps, pc) (rs, rc)) = ExistU v (map go ps, pc) (map (second go) rs, rc)
    go (ForallU v t) = ForallU v (go t)
    go (FunU ts t) = FunU (map go ts) (go t)
    go (AppU t ts) = AppU (go t) (map go ts)
    go (NamU o n ps rs) = NamU o n (map go ps) [(k, go t) | (k, t) <- rs]
    go (EffectU effs t) = EffectU effs (go t)
    go (OptionalU t) = OptionalU (go t)
    go (OpU op args) = OpU op (map go args)
    go (LitU (LRec fs)) = LitU (LRec [(k, go v) | (k, v) <- fs])
    go (LitU (LList es)) = LitU (LList (map go es))
    go (LitU (LSet es)) = LitU (LSet (map go es))
    go (LabeledU n t) = LabeledU n (go t)
    go t = t  -- inert: kind-specific vars/voids, LNat, LStr

promoteNatVars :: Set.Set TVar -> TypeU -> TypeU
promoteNatVars = promoteVars NatVarU

promoteRecVars :: Set.Set TVar -> TypeU -> TypeU
promoteRecVars = promoteVars RecVarU

promoteStrVars :: Set.Set TVar -> TypeU -> TypeU
promoteStrVars = promoteVars StrVarU

-- | Why a record's form names a `$i` with no list after it (NATIVE-1). A
-- list's bounds are checked with the type forms' (Restructure).
formSlotProblem :: Lang -> TVar -> [Either (TVar, Kind) TypeU] -> [TypeU] -> Text -> Maybe Text
formSlotProblem l (TV v) vs items form
  | null items && hasSlot =
      Just $
        "the " <> langName l <> " form of " <> v <> " names a $i, but lists nothing after the form for it to name; "
          <> if null vs
            then v <> " takes no parameters, so its form names no $i"
            else "list after the form the parameters its $i name, in that order"
  | otherwise = Nothing
  where
    hasSlot = any (\(c, d) -> c == '$' && isDigitChar d) (T.zip form (T.drop 1 form))

-- | The form a per-language record line gives its record. A bare word is a
-- kind the language defines (GEN-2) and becomes that kind's form; a string
-- is a type the user writes, unless it is a legacy spelling of a kind,
-- which means the kind and is warned about (GEN-3).
recordForm :: Pos -> Lang -> TVar -> Text -> Bool -> D Text
recordForm pos l (TV record) name isString = do
  kinds <- Map.findWithDefault LR.noTypeKinds (langName l) <$> State.gets dsTypeKinds
  let known = Map.toList (LR.tkRecordKinds kinds)
      kindList = T.intercalate ", " (map fst known)
  if isString
    then case [(k, spec) | (k, spec) <- known, name `elem` LR.ksLegacy spec] of
      ((k, spec) : _) -> do
        ownModule <- State.gets dsOwnModule
        when ownModule $ dwarn
          [ "warning: " <> T.pack (posFile pos) <> ":" <> T.pack (show (posLine pos)) <> ":" <> T.pack (show (posCol pos))
              <> ": \"" <> name <> "\" is the old spelling of the " <> langName l <> " record kind `" <> k
              <> "`; write `= " <> k <> "` instead"
          ]
        return (LR.ksForm spec)
      -- `struct` is the form of a record the compiler generates and
      -- marshals itself (GEN-14), so no written type may take it.
      []
        | name == "struct" ->
            dfail pos . T.unpack $
              "\"struct\" is not a " <> langName l <> " type: it is the form of a record a compiled language"
                <> " generates; give " <> record <> " one of " <> langName l <> "'s record kinds ("
                <> kindList <> ") or a string naming a " <> langName l <> " type"
        | otherwise -> return name
    else case lookup name known of
      Just spec -> return (LR.ksForm spec)
      Nothing
        | null known ->
            dfail pos . T.unpack $
              langName l <> " defines no record kinds, so the form of " <> record
                <> " must be a string naming a " <> langName l <> " type"
        | otherwise ->
            dfail pos . T.unpack $
              langName l <> " has no record kind `" <> name <> "`; its kinds are " <> kindList
                <> " (a string names a type you write instead)"

parseLang :: Located -> D Lang
parseLang tok = do
  langs <- State.gets dsLangMap
  case Map.lookup (T.toLower name) langs of
    Just lang -> return lang
    Nothing -> dfail (locPos tok) ("unknown language: " ++ T.unpack name)
  where
    name = getName' tok

getName' :: Located -> Text
getName' (Located _ (TokLowerName n) _) = n
getName' (Located _ (TokUpperName n) _) = n
getName' (Located _ _ t) = t

--------------------------------------------------------------------
-- Constraint extraction
--------------------------------------------------------------------

extractConstraints :: TypeU -> D [Constraint]
-- a parenthesized list of constraints is parsed as a tuple type
extractConstraints (AppU (VarU (TV name)) args)
  | isTupleName name =
      case mapM typeToConstraint args of
        Just cs -> return cs
        Nothing -> dfail (Pos 0 0 "") "invalid constraint syntax"
  | otherwise = return [mkPrimOrClass name args]
extractConstraints (VarU (TV name)) =
  return [mkPrimOrClass name []]
extractConstraints (NamU NamRecord _ _ _) =
  dfail (Pos 0 0 "") "invalid constraint syntax"
extractConstraints t =
  case flattenTupleConstraint t of
    Just cs -> return cs
    Nothing -> dfail (Pos 0 0 "") ("invalid constraint: " ++ show t)

-- | Build a 'Constraint' from a head name and argument list, recognising
-- the primitive set-theoretic constraint forms (Member / Subset /
-- Disjoint) and routing everything else to the typeclass form. Mirrors
-- 'mkConstraint' in the parser; the two converge on the same set of
-- primitive heads so both grammar paths produce the same ADT.
mkPrimOrClass :: Text -> [TypeU] -> Constraint
mkPrimOrClass "Member" [a, s] = CMember a s
mkPrimOrClass "Subset" [a, b] = CSubset a b
mkPrimOrClass "Disjoint" [a, b] = CDisjoint a b
mkPrimOrClass name ts = Constraint (ClassName name) ts

flattenTupleConstraint :: TypeU -> Maybe [Constraint]
flattenTupleConstraint (AppU (VarU (TV name)) args)
  | isTupleName name = mapM typeToConstraint args
  | otherwise = Just [mkPrimOrClass name args]
flattenTupleConstraint (VarU (TV name)) =
  Just [mkPrimOrClass name []]
flattenTupleConstraint _ = Nothing

typeToConstraint :: TypeU -> Maybe Constraint
typeToConstraint (AppU (VarU (TV name)) args) =
  Just (mkPrimOrClass name args)
typeToConstraint (VarU (TV name)) =
  Just (mkPrimOrClass name [])
typeToConstraint _ = Nothing

extractClassDef :: TypeU -> D (ClassName, [TVar])
extractClassDef (AppU (VarU (TV name)) args) = do
  tvs <- mapM typeToTVar args
  return (ClassName name, tvs)
extractClassDef (VarU (TV name)) =
  return (ClassName name, [])
extractClassDef _ = dfail (Pos 0 0 "") "invalid class head"

typeToTVar :: TypeU -> D TVar
typeToTVar (VarU tv) = return tv
typeToTVar _ = dfail (Pos 0 0 "") "expected type variable in class head"

--------------------------------------------------------------------
-- Signature and type construction
--------------------------------------------------------------------

-- | A signature's written arguments, the parameters of a parenthesized last
-- group, and its result. The group's parameters belong to the signature's
-- own argument list (APP-1): @a -> (b -> c)@ is @a -> b -> c@.
sigParts :: [(Pos, TypeU)] -> Maybe ([TypeU], [TypeU], TypeU)
sigParts [] = Nothing
sigParts ts = Just $ case snd (last ts) of
  FunU more@(_ : _) r -> (map snd (init ts), more, r)
  r -> (map snd (init ts), [], r)

argsToType :: [(Pos, TypeU)] -> TypeU
argsToType ts = case sigParts ts of
  Nothing -> BT.unitU
  Just ([], [], r) -> r
  Just (as, more, r) -> FunU (as <> more) r

desugarSigType :: Pos -> CstSigType -> D ([Constraint], [ArgDocVars], TypeU)
desugarSigType _pos (CstSigType (Just constraintArgs) args) = do
  cs <- extractConstraints (argsToType constraintArgs)
  argDocVars <- sigArgDocs args
  return (cs, argDocVars, argsToType args)
desugarSigType _pos (CstSigType Nothing args) = do
  argDocVars <- sigArgDocs args
  return ([], argDocVars, argsToType args)

-- | The docstrings of a signature's arguments and, last, its result. The
-- parameters of a parenthesized last group have none; the group's
-- docstring is the result's.
sigArgDocs :: [(Pos, TypeU)] -> D [ArgDocVars]
sigArgDocs args = do
  docs <- mapM (\(p, _) -> lookupDocsAt p >>= docLinesD p) args
  return $ case (sigParts args, reverse docs) of
    (Just (_, more, _), resultDoc : argDocs) ->
      reverse argDocs <> map (const defaultValue) more <> [resultDoc]
    _ -> docs


resolveSourceFile :: Maybe Path -> Maybe Text -> Maybe Path
resolveSourceFile modulePath srcFile =
  case (modulePath, srcFile) of
    (Just f, Just srcfile') -> Just $ combine (takeDirectory f) (T.unpack srcfile')
    (Just _, Nothing) -> Nothing
    (Nothing, s) -> fmap T.unpack s

--------------------------------------------------------------------
-- Intrinsic resolution
--------------------------------------------------------------------

resolveIntrinsic :: Pos -> Text -> D Intrinsic
resolveIntrinsic pos name = case parseIntrinsic name of
  Just intr -> return intr
  Nothing -> dfail pos ("unknown intrinsic: @" ++ T.unpack name)

--------------------------------------------------------------------
-- Accessor resolution
--------------------------------------------------------------------

data AccessorResult
  = ARGetter Selector
  | ARSetter Selector [ExprI]

buildAccessor :: Span -> CstAccessorBody -> D ExprI
buildAccessor sp body
  | bodyHasBracket body = buildAccessorBracket sp body
  | otherwise = do
      desBody <- desugarAccessorBody body
      result <- resolveBody sp desBody
      case result of
        ARGetter sel -> freshExprSpan sp (PatE (PatternStruct sel))
        ARSetter sel vals -> do
          rejectOverlappingSets sp sel
          patI <- freshExprSpan sp (PatE (PatternStruct sel))
          lamI <- freshIdSpan sp
          let v = EV (".setter_" <> T.pack (show lamI))
          vArg <- freshExprSpan sp (VarE defaultValue v)
          appI <- freshExprSpan sp (AppE patI (vArg : vals))
          return (ExprI lamI (LamE [v] appI))

-- A setter writes each of its paths into one rebuilt value, so no path may
-- lead through another: `.(.home = a, .home.altitude = b)` asks for `home` to
-- be replaced and for a field of it to be replaced at the same time, and there
-- is no reading of that which uses both values. Getters have no such
-- restriction -- naming a field twice there just reads it twice -- so this is
-- checked only where values are assigned.
rejectOverlappingSets :: Span -> Selector -> D ()
rejectOverlappingSets sp sel =
  case [p | p <- paths, q <- paths, p /= q, p `isPrefixOf` q] of
    [] -> return ()
    (p : _) ->
      dfail (startPos sp) $
        "this setter writes to " <> renderPath p <> " and to a field"
          <> " inside it. Set the whole value or its parts, not both."
  where
    paths = ungroup sel
    renderPath = concatMap step
    step (Left i) = "." <> show i
    step (Right k) = "." <> T.unpack k

-- True when any sub-component of the body is a bracket accessor. When True,
-- we use the lambda-based path below: bracket access lowers to function-call
-- chains via Indexable/Sliceable/Functor, which is structurally incompatible
-- with the Selector ADT used by PatternStruct.
bodyHasBracket :: CstAccessorBody -> Bool
bodyHasBracket (CABKey _ t) = tailHasBracket t
bodyHasBracket (CABIdx _ t) = tailHasBracket t
bodyHasBracket (CABGroup bs) = any bodyHasBracket bs
bodyHasBracket (CABBracket _ _) = True

tailHasBracket :: CstAccessorTail -> Bool
tailHasBracket CATEnd = False
tailHasBracket (CATSet _) = False
tailHasBracket (CATChain b) = bodyHasBracket b

-- Lambda-based accessor path. Produces an unapplied function (LamE) whose body
-- chains together selector PatE applications, bracket index/slice/map calls,
-- and group tuple constructions.
buildAccessorBracket :: Span -> CstAccessorBody -> D ExprI
buildAccessorBracket sp body = do
  vId <- freshIdSpan sp
  let v = EV (".bracket_arg_" <> T.pack (show vId))
  vExpr <- freshExprSpan sp (VarE defaultValue v)
  inner <- applyAccessor sp body vExpr
  lamId <- freshIdSpan sp
  return (ExprI lamId (LamE [v] inner))

-- Apply an accessor body to a concrete subject expression. Recursively builds
-- the AppE / TupE / map-LamE chain that the lambda path needs.
applyAccessor :: Span -> CstAccessorBody -> ExprI -> D ExprI
applyAccessor sp (CABKey name tail') subject = do
  applied <- applyKeyPat sp name subject
  applyTail sp tail' applied
applyAccessor sp (CABIdx idx tail') subject = do
  applied <- applyIdxPat sp idx subject
  applyTail sp tail' applied
applyAccessor sp (CABGroup bodies) subject = do
  -- First try to fold the whole group into a single unified-Selector
  -- pattern. This keeps the pattern as ONE first-class object
  -- (instead of a TupE of separate pattern applications), which lets
  -- IFile-aware codegen emit a single walker call and gives any
  -- future pattern-level optimisation an undisturbed AST to work on.
  --
  -- Unification falls back to the legacy TupE form when the group
  -- contains shapes that the unified Selector ADT cannot represent:
  -- mixed-kind siblings (key + index), bracket-headed siblings,
  -- nested groups, or bracket-slice followed by a chain (which
  -- lowers to IntrMap, not a Selector step).
  mUnified <- tryUnifiedGroupSelector sp bodies
  case mUnified of
    Just (sel, runtimeArgs) -> do
      patI <- freshExprSpan sp (PatE (PatternStruct sel))
      freshExprSpan sp (AppE patI (runtimeArgs ++ [subject]))
    Nothing ->
      legacyGroupTupE sp bodies subject
applyAccessor sp (CABBracket axes tail') subject =
  lowerBracket sp axes tail' subject

-- | Fall-back lowering: build a TupE of per-branch accessor
-- applications. Used when 'tryUnifiedGroupSelector' returns Nothing.
legacyGroupTupE :: Span -> [CstAccessorBody] -> ExprI -> D ExprI
legacyGroupTupE sp bodies subject =
  -- Each branch needs its own fresh VarE node referencing the subject
  -- variable. Sharing one ExprI across multiple AppE positions confuses
  -- the typechecker (every ExprI ID is a unique typed position). If
  -- the subject is already a VarE, fresh VarE references to the same
  -- name resolve via name lookup; otherwise we bind it to a let-
  -- variable first.
  case subject of
    ExprI _ (VarE _ subjName) -> do
      parts <- mapM
        (\b -> do
           vExpr <- freshExprSpan sp (VarE defaultValue subjName)
           applyAccessor sp b vExpr)
        bodies
      freshExprSpan sp (TupE parts)
    _ -> do
      vId <- freshIdSpan sp
      let v = EV (".group_subj_" <> T.pack (show vId))
      parts <- mapM
        (\b -> do
           vExpr <- freshExprSpan sp (VarE defaultValue v)
           applyAccessor sp b vExpr)
        bodies
      tupE <- freshExprSpan sp (TupE parts)
      freshExprSpan sp (LetE [(v, subject)] tupE)

-- | Try to combine a list of accessor bodies into ONE unified
-- Selector with sibling tails. Returns 'Just (selector, runtimeArgs)'
-- on success; 'Nothing' if the group can't be unified.
--
-- All siblings must share a head kind (all key, or all index). The
-- sibling tails are independent; they may contain bracket steps,
-- field chains, or any mix thereof.
tryUnifiedGroupSelector
  :: Span
  -> [CstAccessorBody]
  -> D (Maybe (Selector, [ExprI]))
tryUnifiedGroupSelector sp bodies = do
  msibs <- traverse (tryBodyAsSibling sp) bodies
  case sequence msibs of
    Nothing -> return Nothing
    Just sibs -> return (combineSiblings sibs)

-- | Per-sibling extracted shape. A sibling is the head step (field
-- key or index) plus its tail Selector and any runtime arg
-- expressions the tail brings (bracket bounds, in DFS order).
data UnifiedSibling
  = USKey Text Selector [ExprI]
  | USIdx Int Selector [ExprI]

tryBodyAsSibling :: Span -> CstAccessorBody -> D (Maybe UnifiedSibling)
tryBodyAsSibling sp (CABKey k tail') = do
  mTail <- tryTailToSelector sp tail'
  return $ case mTail of
    Just (sel, args) -> Just (USKey k sel args)
    Nothing          -> Nothing
tryBodyAsSibling sp (CABIdx i tail') = do
  mTail <- tryTailToSelector sp tail'
  return $ case mTail of
    Just (sel, args) -> Just (USIdx i sel args)
    Nothing          -> Nothing
tryBodyAsSibling _ (CABBracket _ _) = return Nothing
tryBodyAsSibling _ (CABGroup _)     = return Nothing

-- | Convert an accessor body that lives inside a chain (after a head
-- step) into a Selector + runtime args. Used by 'tryTailToSelector'.
tryBodyToChain :: Span -> CstAccessorBody -> D (Maybe (Selector, [ExprI]))
tryBodyToChain sp (CABKey k tail') = do
  mTail <- tryTailToSelector sp tail'
  return $ case mTail of
    Just (sel, args) -> Just (SelectorKey (k, sel) [], args)
    Nothing          -> Nothing
tryBodyToChain sp (CABIdx i tail') = do
  mTail <- tryTailToSelector sp tail'
  return $ case mTail of
    Just (sel, args) -> Just (SelectorIdx (i, sel) [], args)
    Nothing          -> Nothing
tryBodyToChain sp (CABBracket axes tail') = case axes of
  [BAxIdx eLoc] -> do
    iExpr <- desugarExpr eLoc
    mTail <- tryTailToSelector sp tail'
    return $ case mTail of
      Just (sel, args) -> Just (SelectorBracketIndex sel, iExpr : args)
      Nothing          -> Nothing
  [BAxSlice mStart mStop mStep] -> case tail' of
    CATEnd -> do
      sE <- desugarSliceBound sp mStart
      eE <- desugarSliceBound sp mStop
      pE <- desugarSliceBound sp mStep
      return $ Just (SelectorBracketSlice, [sE, eE, pE])
    -- bracket-slice with a chain tail lowers to IntrMap, not to a
    -- Selector step. Fall back to the legacy lambda path.
    _ -> return Nothing
  _ -> return Nothing
tryBodyToChain _ (CABGroup _) = return Nothing

tryTailToSelector :: Span -> CstAccessorTail -> D (Maybe (Selector, [ExprI]))
tryTailToSelector _ CATEnd          = return $ Just (SelectorEnd, [])
tryTailToSelector _ (CATSet _)      = return Nothing
tryTailToSelector sp (CATChain b)   = tryBodyToChain sp b

-- | Combine unified siblings into a single Selector. Same-kind
-- siblings (all keys, or all indices) compose into the existing
-- multi-sibling 'SelectorKey' / 'SelectorIdx' form. Mixed-kind
-- groups can't be represented and force the caller back to the
-- legacy TupE form.
combineSiblings :: [UnifiedSibling] -> Maybe (Selector, [ExprI])
combineSiblings [] = Nothing
combineSiblings sibs
  | all isKey sibs =
      let pairs   = [(k, s) | USKey k s _ <- sibs]
          allArgs = concat [a | USKey _ _ a <- sibs]
      in case pairs of
        []     -> Nothing
        h : tl -> Just (SelectorKey h tl, allArgs)
  | all isIdx sibs =
      let pairs   = [(i, s) | USIdx i s _ <- sibs]
          allArgs = concat [a | USIdx _ _ a <- sibs]
      in case pairs of
        []     -> Nothing
        h : tl -> Just (SelectorIdx h tl, allArgs)
  | otherwise = Nothing
  where
    isKey USKey{} = True
    isKey _       = False
    isIdx USIdx{} = True
    isIdx _       = False

applyKeyPat :: Span -> Text -> ExprI -> D ExprI
applyKeyPat sp name subject = do
  pat <- freshExprSpan sp (PatE (PatternStruct (SelectorKey (name, SelectorEnd) [])))
  freshExprSpan sp (AppE pat [subject])

applyIdxPat :: Span -> Int -> ExprI -> D ExprI
applyIdxPat sp idx subject = do
  pat <- freshExprSpan sp (PatE (PatternStruct (SelectorIdx (idx, SelectorEnd) [])))
  freshExprSpan sp (AppE pat [subject])

applyTail :: Span -> CstAccessorTail -> ExprI -> D ExprI
applyTail _ CATEnd e = return e
applyTail sp (CATSet _) _ =
  dfail (startPos sp)
    "setters are not supported on accessor chains that contain a bracket"
applyTail sp (CATChain body) e = applyAccessor sp body e

lowerBracket :: Span -> [CstBracketAxis] -> CstAccessorTail -> ExprI -> D ExprI
lowerBracket sp axes tail' subject = case axes of
  [] -> dfail (startPos sp) "empty bracket accessor"
  [BAxIdx eLoc] -> do
    iExpr <- desugarExpr eLoc
    -- Emit a PatternBracketIndex pattern applied to (index, receiver).
    -- The index expression stays at its natural type; codegen inserts
    -- any language-specific cast (e.g. __to_index__) when emitting the
    -- pool call. Keeping the desugar output free of sourced functions
    -- preserves "pure" status for bracket expressions that would
    -- otherwise be evaluable on the nexus.
    indexPat <- freshExprSpan sp (PatE PatternBracketIndex)
    callExpr <- freshExprSpan sp (AppE indexPat [iExpr, subject])
    applyTail sp tail' callExpr
  [BAxSlice mStart mStop mStep] -> do
    sliceCall <- buildSliceCall sp mStart mStop mStep subject
    case tail' of
      CATEnd -> return sliceCall
      CATSet _ ->
        dfail (startPos sp)
          "setters are not supported on slice accessors"
      CATChain bodyTail -> do
        eId <- freshIdSpan sp
        let eName = EV (".bracket_elem_" <> T.pack (show eId))
        eExpr <- freshExprSpan sp (VarE defaultValue eName)
        innerBody <- applyAccessor sp bodyTail eExpr
        lamId <- freshIdSpan sp
        let lamExpr = ExprI lamId (LamE [eName] innerBody)
        -- Emit the implicit map as the IntrMap intrinsic rather than
        -- a name reference to `map`. Going through `VarE "map"` would
        -- require the user's module to import a binding for `map`
        -- (typically Functor's class method via root) -- a silent
        -- dependency the user has no reason to expect from a bracket
        -- accessor. Where a program has an instance, instance resolution
        -- makes it a use of @Functor.map@; where it has none, the nexus
        -- runs it on a list with its Map evaluator branch.
        freshExprSpan sp (IntrinsicE IntrMap [lamExpr, sliceCall])
  _ -> dfail (startPos sp)
         "multi-axis bracket accessors are not supported in v1 (1D lists only)"

buildSliceCall
  :: Span
  -> Maybe (Loc CstExpr)
  -> Maybe (Loc CstExpr)
  -> Maybe (Loc CstExpr)
  -> ExprI
  -> D ExprI
buildSliceCall sp mStart mStop mStep subject = do
  startE <- desugarSliceBound sp mStart
  stopE  <- desugarSliceBound sp mStop
  stepE  <- desugarSliceBound sp mStep
  -- Emit a PatternBracketSlice pattern applied to (start, stop, step,
  -- receiver). The typechecker synthesizes the result type structurally:
  -- a Nat-parameterized container has its outer Nat replaced by
  -- NatVoidU (the wildcard sentinel); otherwise the receiver type is
  -- preserved. The codegen translator emits the appropriate native
  -- slicing operation.
  slicePat <- freshExprSpan sp (PatE PatternBracketSlice)
  freshExprSpan sp (AppE slicePat [startE, stopE, stepE, subject])

-- | Lower a single slice bound. Missing positions become
-- @(Null :: ?Int64)@: annotating the synthetic Null pins every empty
-- slot to a uniform wire schema so the runtime and pool codegen don't
-- need to invent a default. User-supplied bounds stay at their natural
-- type; codegen inserts any language-specific cast (e.g.
-- @__to_index__@) at emit time.
desugarSliceBound :: Span -> Maybe (Loc CstExpr) -> D ExprI
desugarSliceBound sp Nothing = do
  nullExpr <- freshExprSpan sp NullE
  freshExprSpan sp (AnnE nullExpr (OptionalU BT.i64U))
desugarSliceBound _ (Just e) = desugarExpr e

-- Intermediate accessor types (with ExprI values after desugaring)
data IAccessorBody
  = IABKey Text IAccessorTail
  | IABIdx Int IAccessorTail
  | IABGroup [IAccessorBody]

data IAccessorTail
  = IATEnd
  | IATSet ExprI
  | IATChain IAccessorBody

desugarAccessorBody :: CstAccessorBody -> D IAccessorBody
desugarAccessorBody (CABKey name tail') = IABKey name <$> desugarAccessorTail tail'
desugarAccessorBody (CABIdx idx tail') = IABIdx idx <$> desugarAccessorTail tail'
desugarAccessorBody (CABGroup bodies) = IABGroup <$> mapM desugarAccessorBody bodies
desugarAccessorBody (CABBracket _ _) =
  -- buildAccessor dispatches CABBracket through buildAccessorBracket before
  -- calling this; reaching here would be a compiler-internal error.
  dfail (Pos 0 0 "") "internal error: CABBracket in selector-only path"

desugarAccessorTail :: CstAccessorTail -> D IAccessorTail
desugarAccessorTail CATEnd = return IATEnd
desugarAccessorTail (CATSet e) = IATSet <$> desugarExpr e
desugarAccessorTail (CATChain body) = IATChain <$> desugarAccessorBody body

resolveBody :: Span -> IAccessorBody -> D AccessorResult
resolveBody sp (IABKey name tail') = do
  inner <- resolveTail sp tail'
  return (wrapKey name inner)
resolveBody sp (IABIdx idx tail') = do
  inner <- resolveTail sp tail'
  return (wrapIdx idx inner)
resolveBody sp (IABGroup entries) = resolveGroup sp entries

resolveTail :: Span -> IAccessorTail -> D AccessorResult
resolveTail _ IATEnd = return (ARGetter SelectorEnd)
resolveTail _ (IATSet expr) = return (ARSetter SelectorEnd [expr])
resolveTail sp (IATChain body) = resolveBody sp body

wrapKey :: Text -> AccessorResult -> AccessorResult
wrapKey name (ARGetter sel) = ARGetter (SelectorKey (name, sel) [])
wrapKey name (ARSetter sel vals) = ARSetter (SelectorKey (name, sel) []) vals

wrapIdx :: Int -> AccessorResult -> AccessorResult
wrapIdx idx (ARGetter sel) = ARGetter (SelectorIdx (idx, sel) [])
wrapIdx idx (ARSetter sel vals) = ARSetter (SelectorIdx (idx, sel) []) vals

resolveGroup :: Span -> [IAccessorBody] -> D AccessorResult
resolveGroup sp bodies = do
  results <- mapM (resolveBody sp) bodies
  let getters = [s | ARGetter s <- results]
      setterPairs = [(s, vs) | ARSetter s vs <- results]
  case (getters, setterPairs) of
    (gs, []) -> ARGetter <$> mergeSelectors sp gs
    ([], ss) -> do
      sel <- mergeSelectors sp (map fst ss)
      return (ARSetter sel (concatMap snd ss))
    _ -> dfail (startPos sp) "cannot mix getter and setter entries in .()"

-- A group's entries share one level of the receiver, and that level is
-- either a record (named fields) or a tuple (numbered slots). A group
-- naming both asks for a value that is both, which no receiver type can
-- be, so it is a source error rather than an unrepresentable Selector.
mergeSelectors :: Span -> [Selector] -> D Selector
mergeSelectors _ [] = return SelectorEnd
mergeSelectors _ [s] = return s
mergeSelectors sp sels =
  let idxEntries = concat [s : ss | SelectorIdx s ss <- sels]
      keyEntries = concat [s : ss | SelectorKey s ss <- sels]
   in case (idxEntries, keyEntries) of
        (is, []) -> return $ case is of [] -> SelectorEnd; (x : xs) -> SelectorIdx x xs
        ([], (x : xs)) -> return (SelectorKey x xs)
        (is, ks) ->
          dfail (startPos sp) $
            "this selector group names both a record field ("
              <> renderKeys ks
              <> ") and a tuple slot ("
              <> renderIdxs is
              <> "). A group's entries all read the same value, which is"
              <> " either a record or a tuple, never both."
  where
    renderKeys ks = intercalate ", " ["." <> T.unpack k | (k, _) <- ks]
    renderIdxs is = intercalate ", " ["." <> show i | (i, _) <- is]

--------------------------------------------------------------------
-- Irrefutable-pattern desugaring
--------------------------------------------------------------------

-- | Convert an expression appearing in a binding position into an
-- irrefutable pattern. Binding positions (lambda params, function-def
-- args, LHS of let, LHS of do-bind) are parsed as expressions to avoid
-- LALR expr/pat overlap; this converter enforces the pattern subset.
exprToIrrefPat :: Loc CstExpr -> D (Loc CstIrrefPat)
-- A binding position takes a fresh name. A constructor is not one -- it
-- would bind a variable spelled like the constructor, match every input,
-- and silently make the definition total -- and neither is a name from
-- another module.
exprToIrrefPat (Loc sp (CVarE v@(EV n)))
  | not (T.null base) && isUpper (T.head base) =
      dfail (startPos sp) $
        "a constructor (`" ++ T.unpack n ++ "`) cannot be a binding pattern;"
          ++ " match on it with a `|` clause"
  | isJust qual =
      dfail (startPos sp) $
        "a qualified name cannot be a pattern variable: `" ++ T.unpack n ++ "`"
  | otherwise = return (Loc sp (CIPatVar v))
  where
    (qual, base) = splitQualifier n
exprToIrrefPat (Loc sp CUnderscoreE)    = return (Loc sp CIPatWild)
exprToIrrefPat (Loc sp (CAsE v inner))  = do
  inner' <- exprToIrrefPat inner
  return (Loc sp (CIPatAs v inner'))
exprToIrrefPat (Loc _ (CParenE inner))  = exprToIrrefPat inner
exprToIrrefPat (Loc sp (CTupE es))
  | length es < 2 =
      dfail (startPos sp) "tuple pattern requires at least two components"
  | otherwise = do
      ps <- mapM exprToIrrefPat es
      return (Loc sp (CIPatTup ps))
exprToIrrefPat (Loc sp (CNamE entries)) = do
  ps <- mapM (\(k, e) -> do p <- exprToIrrefPat e; return (k, p)) entries
  return (Loc sp (CIPatRec ps))
exprToIrrefPat (Loc sp _) =
  dfail (startPos sp)
    "expected a pattern (variable, '_', tuple, record, or label@pattern) in binding position"

-- | Extend an existing selector chain by one tuple-index step at the tail.
extendSelIdx :: Int -> Selector -> Selector
extendSelIdx i SelectorEnd             = SelectorIdx (i, SelectorEnd) []
extendSelIdx i (SelectorIdx (j, t) ss) = SelectorIdx (j, extendSelIdx i t) ss
extendSelIdx i (SelectorKey (k, t) ss) = SelectorKey (k, extendSelIdx i t) ss
extendSelIdx _ sel                     = sel  -- bracket selectors: not reached from irrefutable-pattern walk

-- | Extend an existing selector chain by one record-key step at the tail.
extendSelKey :: Text -> Selector -> Selector
extendSelKey k SelectorEnd              = SelectorKey (k, SelectorEnd) []
extendSelKey k (SelectorIdx (j, t) ss)  = SelectorIdx (j, extendSelKey k t) ss
extendSelKey k (SelectorKey (k', t) ss) = SelectorKey (k', extendSelKey k t) ss
extendSelKey _ sel                      = sel

-- | Walk an irrefutable pattern to its leaves, collecting
-- (bound-name, chained-selector-from-receiver) pairs. Wildcards contribute
-- no leaves; as-patterns bind the label at the current chain and continue
-- with the inner pattern.
walkIrrefPat :: Loc CstIrrefPat -> Selector -> [(EVar, Selector)]
walkIrrefPat (Loc _ (CIPatVar v))   sel = [(v, sel)]
walkIrrefPat (Loc _ CIPatWild)      _   = []
walkIrrefPat (Loc _ (CIPatAs v p))  sel = (v, sel) : walkIrrefPat p sel
walkIrrefPat (Loc _ (CIPatTup ps))  sel = concat
  [ walkIrrefPat p (extendSelIdx i sel) | (i, p) <- indexed ps ]
walkIrrefPat (Loc _ (CIPatRec kps)) sel = concat
  [ walkIrrefPat p (extendSelKey k sel) | (Key k, p) <- kps ]

-- | Apply a selector chain to a receiver variable. A SelectorEnd chain
-- (as-pattern binding the entire receiver) is realized as a bare VarE
-- reference rather than a PatE application on an empty chain. Shared by
-- irrefutable-leaf projection and refutable-clause equality tests.
selectorApp :: Span -> EVar -> Selector -> D ExprI
selectorApp sp recv SelectorEnd = freshExprSpan sp (VarE defaultValue recv)
selectorApp sp recv sel = do
  subj <- freshExprSpan sp (VarE defaultValue recv)
  patE <- freshExprSpan sp (PatE (PatternStruct sel))
  freshExprSpan sp (AppE patE [subj])

-- | Emit one LetE-style binding per leaf, projecting from 'receiver'.
materializeIrrefLeaves :: Span -> EVar -> [(EVar, Selector)] -> D [(EVar, ExprI)]
materializeIrrefLeaves sp recv = mapM $ \(v, sel) -> (,) v <$> selectorApp sp recv sel

-- | If the desugared expression is a bare VarE, return its name so callers
-- can chain accessors directly on the variable instead of introducing a
-- receiver temp.
asBareVar :: ExprI -> Maybe EVar
asBareVar (ExprI _ (VarE _ v)) = Just v
asBareVar _                    = Nothing

-- | Fresh name for the receiver temp introduced when an irrefutable pattern
-- destructures a non-variable RHS. Also used for _ = rhs to keep the RHS
-- evaluated for effect.
freshIrrefVar :: Span -> D EVar
freshIrrefVar sp = do
  idx <- freshIdSpan sp
  return (EV ("_irref_" <> T.pack (show idx)))

-- | Fresh name for the lambda parameter introduced when a lambda or
-- function-arg is written with an irrefutable pattern rather than a plain
-- variable. Prefix matches the existing 'mlcp_x_' convention used for
-- implicit-main and eta-expansion parameters.
freshIrrefLamParam :: Span -> D EVar
freshIrrefLamParam sp = do
  idx <- freshIdSpan sp
  return (EV ("mlcp_x_" <> T.pack (show idx)))

-- | Given an irrefutable pattern and its already-desugared RHS, produce a
-- flat list of (name, expr) bindings suitable for a LetE. Introduces one
-- fresh temp when the receiver is not already a bare variable. A pattern
-- whose only content is a wildcard still emits a binding so its RHS is
-- evaluated (do-block <- semantics).
desugarIrrefPat :: Loc CstIrrefPat -> ExprI -> D [(EVar, ExprI)]
-- Bare variable pattern: bind rhs directly. No temp, no aliasing, so
-- downstream codegen sees the same shape as pre-pattern let/do-bind.
desugarIrrefPat (Loc _ (CIPatVar v)) rhs = return [(v, rhs)]
desugarIrrefPat p rhs0 = do
  validateIrrefPat p
  let leaves = walkIrrefPat p SelectorEnd
      sp = spanOf p
  (recv, bound) <- case asBareVar rhs0 of
    Just v | not (null leaves), not (hasTuple p) -> return (v, [])
    _ -> do
      tmp <- freshIrrefVar sp
      return (tmp, [(tmp, rhs0)])
  shaped <- shapeBinding p recv
  body <- materializeIrrefLeaves sp recv leaves
  return (bound <> shaped <> body)

-- | A binding that holds a destructuring pattern's shape on its receiver
-- (PAT-1). It is never used: it is there to be checked.
shapeBinding :: Loc CstIrrefPat -> EVar -> D [(EVar, ExprI)]
shapeBinding p recv = case irrefSkeleton p of
  Nothing -> return []
  Just sk -> do
    let sp = spanOf p
    skE <- sk
    recvE <- freshExprSpan sp (VarE defaultValue recv)
    checked <- freshIrrefVar sp
    shapeE <- freshExprSpan sp (IntrinsicE IntrShape [skE, recvE])
    return [(checked, shapeE)]

-- | Desugar an irrefutable pattern into a fresh lambda parameter plus
-- inner projection bindings. Returns (param-name, [(binder, projection)]).
-- The caller is expected to wrap the projection bindings in a LetE around
-- the lambda body.
--
-- The 'usedNames' set holds names free in the lambda body -- leaves whose
-- binder is not used are dropped. This is required because a lambda
-- parameter's type is existential until the lambda is applied; a
-- projection off it (e.g. @b = .1 mlcp_x_N@) picks up an unresolved
-- @_pattern_@ existential in its stored type, and nothing later closes it
-- because @b@ is dead. Codegen then fails with "cannot serialize type:
-- _pattern_N" at export.
desugarIrrefLamParam :: Set.Set EVar -> Loc CstIrrefPat -> D (EVar, [(EVar, ExprI)])
-- Bare variable pattern: use the variable name directly as the lambda
-- parameter. No fresh temp, no let-alias -- preserves the pre-pattern
-- LamE shape that downstream codegen (Express, Realize) expects.
desugarIrrefLamParam _ (Loc _ (CIPatVar v)) = return (v, [])
desugarIrrefLamParam usedNames p = do
  validateIrrefPat p
  let sp = spanOf p
  v <- freshIrrefLamParam sp
  let leaves = walkIrrefPat p SelectorEnd
      usedLeaves = filter (\(n, _) -> Set.member n usedNames) leaves
  bindings <- materializeIrrefLeaves sp v usedLeaves
  return (v, bindings)

-- | Free-variable set of an already-desugared expression. Used to decide
-- which pattern-projection let-bindings a lambda body actually needs.
-- Exhaustive on 'Expr' constructors so a new constructor forces a decision
-- here (missing one silently makes 'desugarIrrefLamParam' drop live bindings).
freeVarsE :: ExprI -> Set.Set EVar
freeVarsE (ExprI _ e) = case e of
  -- Value expressions that carry names
  VarE _ v            -> Set.singleton v
  -- A constructor is a closed value, not a reference to a binding.
  -- A constructor is a closed value; only its arguments can name bindings.
  ConE _ _ _ xs       -> Set.unions (map freeVarsE xs)
  BopE l _ v r        -> Set.unions [freeVarsE l, Set.singleton v, freeVarsE r]
  LstE es             -> Set.unions (map freeVarsE es)
  TupE es             -> Set.unions (map freeVarsE es)
  NamE kes            -> Set.unions (map (freeVarsE . snd) kes)
  AppE f xs           -> Set.union (freeVarsE f) (Set.unions (map freeVarsE xs))
  LamE params body    -> Set.difference (freeVarsE body) (Set.fromList params)
  AnnE inner _        -> freeVarsE inner
  LetE bindings body  ->
    let bound = Set.fromList (map fst bindings)
        rhsFvs = Set.unions (map (freeVarsE . snd) bindings)
    in Set.union (Set.difference (freeVarsE body) bound) rhsFvs
  IfE c t f           -> Set.unions [freeVarsE c, freeVarsE t, freeVarsE f]
  DoBlockE inner      -> freeVarsE inner
  EvalE inner         -> freeVarsE inner
  IntrinsicE _ es     -> Set.unions (map freeVarsE es)
  ParenE inner        -> freeVarsE inner
  AssE _ body wheres  -> Set.union (freeVarsE body) (Set.unions (map freeVarsE wheres))
  IstE _ _ _ _ body   -> Set.unions (map freeVarsE body)
  ModE _ body         -> Set.unions (map freeVarsE body)
  -- Leaf value expressions (no names bound or referenced)
  UniE                -> Set.empty
  NullE               -> Set.empty
  IntE _              -> Set.empty
  RealE _             -> Set.empty
  LogE _              -> Set.empty
  StrE _              -> Set.empty
  PatE _              -> Set.empty
  -- Declaration nodes: only appear at top level, not inside lambda bodies.
  -- Return empty rather than error so that a defensive caller against
  -- unusual desugarings still produces a well-defined FV set.
  ClsE _              -> Set.empty
  EffE _ _            -> Set.empty
  TypE _              -> Set.empty
  ImpE _              -> Set.empty
  ExpE _              -> Set.empty
  SrcE _              -> Set.empty
  SigE _              -> Set.empty
  FixE _              -> Set.empty

-- | Names bound by an irrefutable pattern, each paired with the source
-- position of the leaf that binds it. Wildcards contribute nothing;
-- as-patterns contribute both the label and any names in the inner pattern.
-- Positions let 'validateIrrefPat' caret at the duplicating occurrence;
-- callers who only need names take 'fst'.
irrefPatBoundNames :: Loc CstIrrefPat -> [(Text, Pos)]
irrefPatBoundNames (Loc sp (CIPatVar (EV n)))  = [(n, startPos sp)]
irrefPatBoundNames (Loc _  CIPatWild)          = []
irrefPatBoundNames (Loc sp (CIPatAs (EV n) p)) = (n, startPos sp) : irrefPatBoundNames p
irrefPatBoundNames (Loc _  (CIPatTup ps))      = concatMap irrefPatBoundNames ps
irrefPatBoundNames (Loc _  (CIPatRec kps))     = concatMap (irrefPatBoundNames . snd) kps

-- | Reject an irrefutable pattern that binds the same name twice, e.g.
-- (x, x) = e or {a=x, b=x} = r or x@(x, _) = e. Carets at the second
-- occurrence's source position.
-- | The first name that occurs more than once in a bound-name list,
-- reported at its duplicating position (positions differ per occurrence, so
-- the generic 'firstDuplicate' cannot key on the whole pair). Shared by the
-- irrefutable- and refutable-pattern binder-duplication checks.
firstRepeatedName :: [(Text, Pos)] -> Maybe (Text, Pos)
firstRepeatedName = go Set.empty
  where
    go _ [] = Nothing
    go seen ((x, pos) : xs)
      | Set.member x seen = Just (x, pos)
      | otherwise = go (Set.insert x seen) xs

validateIrrefPat :: Loc CstIrrefPat -> D ()
validateIrrefPat p =
  case firstRepeatedName (irrefPatBoundNames p) of
    Nothing -> return ()
    Just (n, pos) -> dfail pos ("duplicate binder in pattern: " ++ T.unpack n)

--------------------------------------------------------------------
-- Refutable-pattern desugaring (`|`-clauses)
--------------------------------------------------------------------
--
-- A `|`-guarded definition packs every clause into one term (implementation
-- polymorphism forbids Haskell-style per-clause dispatch) and lowers to a
-- lambda over fresh formals whose body is a nested IfE cascade: the first
-- clause whose per-argument tests all pass wins. Literal patterns become
-- Eq's '==' tests (like the '? x == 0' guards); structural patterns reuse
-- the irrefutable-pattern Selector projections. Coverage and redundancy are
-- decided after typing ('Morloc.Frontend.PatternCheck'), from the clauses
-- each match records here.

-- | Convert a `|`-clause argument expression into a refutable pattern,
-- enforcing the pattern subset. Literals are permitted (unlike
exprToRefutPat :: Loc CstExpr -> D (Loc CstRefutPat)
-- An UPPER-cased name in pattern position is a `data` constructor, not a
-- binder. Getting this wrong is silent rather than loud: the name would
-- bind, the clause would match every input, and the arms below it would
-- become unreachable without any error. The case of the name decides, and
-- the name may carry a namespace qualifier (`p.Red`), so the test is on the
-- last component. A qualified lowercase name is rejected outright: it can
-- only mean a term from another module, and a pattern variable is a fresh
-- binder, so there is nothing for the qualifier to refer to.
exprToRefutPat (Loc sp (CVarE v@(EV n)))
  | isCtor = do
      ctor <- qualifiedCtor sp n
      return (Loc sp (CRPatCon ctor []))
  | isJust qual =
      dfail (startPos sp) $
        "a qualified name cannot be a pattern variable: `" ++ T.unpack n ++ "`"
  | otherwise = return (Loc sp (CRPatVar v))
  where
    (qual, base) = splitQualifier n
    isCtor = not (T.null base) && isUpper (T.head base)
-- A constructor applied to patterns, as in `(Circle r)`. The head must be a
-- constructor: an application in pattern position has no other meaning, and
-- reading it as anything else would silently turn a match into a binding.
exprToRefutPat (Loc sp (CAppE (Loc _ (CVarE (EV n))) args))
  | not (T.null base) && isUpper (T.head base) = do
      ctor <- qualifiedCtor sp n
      args' <- mapM exprToRefutPat args
      return (Loc sp (CRPatCon ctor args'))
  where
    (_, base) = splitQualifier n
exprToRefutPat (Loc sp (CAppE _ _)) =
  dfail (startPos sp)
    "only a `data` constructor may be applied in a `|` clause pattern"
exprToRefutPat (Loc sp CUnderscoreE)    = return (Loc sp CRPatWild)
exprToRefutPat lit@(Loc sp (CIntE _))   = return (Loc sp (CRPatLit lit))
exprToRefutPat lit@(Loc sp (CRealE _))  = return (Loc sp (CRPatLit lit))
exprToRefutPat lit@(Loc sp (CStrE _))   = return (Loc sp (CRPatLit lit))
exprToRefutPat lit@(Loc sp (CLogE _))   = return (Loc sp (CRPatLit lit))
exprToRefutPat (Loc sp (CAsE v inner))  = do
  inner' <- exprToRefutPat inner
  return (Loc sp (CRPatAs v inner'))
exprToRefutPat (Loc _ (CParenE inner))  = exprToRefutPat inner
exprToRefutPat (Loc sp (CTupE es))
  | length es < 2 =
      dfail (startPos sp) "tuple pattern requires at least two components"
  | otherwise = do
      ps <- mapM exprToRefutPat es
      return (Loc sp (CRPatTup ps))
exprToRefutPat (Loc sp (CNamE entries)) = do
  ps <- mapM (\(k, e) -> do p <- exprToRefutPat e; return (k, p)) entries
  return (Loc sp (CRPatRec ps))
exprToRefutPat (Loc sp (CLstE es)) = Loc sp . CRPatList <$> mapM exprToRefutPat es
exprToRefutPat (Loc sp _) =
  dfail (startPos sp)
    "expected a pattern (variable, '_', literal, tuple, record, list, or label@pattern) in a `|` clause"

-- | Split a possibly namespace-qualified name into its qualifier and its
-- last component. The grammar produces at most one level (`p.Red`), and a
-- qualifier is always an identifier, so an operator name that happens to
-- contain a dot (`.`, `.|.`) is not a qualified name.
splitQualifier :: Text -> (Maybe Text, Text)
splitQualifier n = case T.breakOnEnd "." n of
  (q, base)
    | T.null q -> (Nothing, n)
    | Just (c, _) <- T.uncons (T.dropEnd 1 q), isAlpha c || c == '_', not (T.null base) ->
        (Just (T.dropEnd 1 q), base)
    | otherwise -> (Nothing, n)

-- | The constructor a pattern names, as written. Its qualifier is checked
-- here against the module's namespaces; which constructor the name denotes
-- is decided by the term it resolves to (see 'buildRefutTagTest').
qualifiedCtor :: Span -> Text -> D EVar
qualifiedCtor sp n = case splitQualifier n of
  (Nothing, base) -> return (EV base)
  (Just q, _) -> do
    aliases <- State.gets dsNamespaces
    if Set.member q aliases
      then return (EV n)
      else dfail (startPos sp) $
        "`" ++ T.unpack q ++ "` is not a namespace alias of any import in this module"
        ++ " (in pattern `" ++ T.unpack n ++ "`)"

-- | A qualified name's qualifier must be a namespace of the module (MOD-19).
checkQualifier :: Span -> Text -> D ()
checkQualifier sp n = case splitQualifier n of
  (Just q, base) -> do
    aliases <- State.gets dsNamespaces
    unless (Set.member q aliases) $
      dfail (startPos sp) $
        "`" ++ T.unpack q ++ "` is not a namespace alias of any import in this module"
          ++ " (in `" ++ T.unpack n ++ "`); to compose, write `"
          ++ T.unpack q ++ " . " ++ T.unpack base ++ "`"
  _ -> return ()

-- | A constructor's own name, without the namespace it was written under.
ctorBase :: EVar -> Text
ctorBase (EV n) = snd (splitQualifier n)

-- | One step of the route from a clause's formal parameter down to a
-- sub-pattern.
--
-- Tuple and record steps are ordinary projections and become a 'Selector'.
-- A constructor-field step cannot: which fields a `data` value has depends
-- on its constructor, so there is no projection to write and none is
-- accepted from surface syntax. It is sound here only because the tag test
-- guarding it has already fixed the constructor.
--
-- A list-element step is not a 'Selector' step either: a bracket selector
-- dispatches through the receiver's Indexable instance, and matching must
-- not depend on one. The length test guarding it puts the index in range.
data RefutStep
  = StepIdx Int
  | StepKey Text
  | StepField EVar Int
  | StepElem Int

-- | A leaf of a refutable-pattern walk: a variable bound at a path from the
-- receiver, or a value to test at one.
data RefutLeaf
  = RBind EVar [RefutStep]
  | RTest (Loc CstExpr) [RefutStep]
  -- | The value at this path must carry this constructor's tag. Kept
  -- distinct from 'RTest' because that lowers to Eq's '==', and an enum has
  -- no Eq instance: a tag test goes through 'IntrTagTest' instead.
  | RTagTest EVar [RefutStep]
  -- | The list at this path must have exactly this many elements.
  | RLenTest Int [RefutStep]

-- | Walk a refutable pattern to its leaves, accumulating the path taken.
-- Mirrors 'walkIrrefPat' but also collects tests.
--
-- Leaves come out in DFS pre-order, which the caller relies on: a tag test
-- must be emitted before anything that projects through the constructor it
-- establishes.
walkRefutPat :: Loc CstRefutPat -> [RefutStep] -> [RefutLeaf]
walkRefutPat (Loc _ (CRPatVar v))    path = [RBind v path]
walkRefutPat (Loc _ CRPatWild)       _    = []
walkRefutPat (Loc _ (CRPatLit e))    path = [RTest e path]
walkRefutPat (Loc _ (CRPatCon v ps)) path =
  RTagTest v path
    : concat [ walkRefutPat p (path <> [StepField (EV (ctorBase v)) i]) | (i, p) <- indexed ps ]
walkRefutPat (Loc _ (CRPatAs v p))   path = RBind v path : walkRefutPat p path
walkRefutPat (Loc _ (CRPatTup ps))   path = concat
  [ walkRefutPat p (path <> [StepIdx i]) | (i, p) <- indexed ps ]
walkRefutPat (Loc _ (CRPatRec kps))  path = concat
  [ walkRefutPat p (path <> [StepKey k]) | (Key k, p) <- kps ]
walkRefutPat (Loc _ (CRPatList ps))  path =
  RLenTest (length ps) path
    : concat [ walkRefutPat p (path <> [StepElem i]) | (i, p) <- indexed ps ]

-- | Build the expression naming the value at a path from the receiver.
--
-- Consecutive projection steps are folded into a single 'Selector' so an
-- ordinary tuple or record pattern emits exactly one getter, as it did
-- before constructor fields existed. A constructor-field step breaks the
-- run, as does a list-element step: each is an intrinsic rather than a
-- projection.
subjectAt :: Span -> EVar -> [RefutStep] -> D ExprI
subjectAt sp recv path = do
  root <- freshExprSpan sp (VarE defaultValue recv)
  go root path
  where
    go acc [] = return acc
    go acc steps = case span isProjection steps of
      ([], StepField ctor i : rest) -> do
        nameE <- freshExprSpan sp (StrE (unEVar ctor))
        idxE <- freshExprSpan sp (IntE (fromIntegral i))
        acc' <- freshExprSpan sp (IntrinsicE IntrCtorField [acc, nameE, idxE])
        go acc' rest
      ([], StepElem i : rest) -> do
        idxE <- freshExprSpan sp (IntE (fromIntegral i))
        acc' <- freshExprSpan sp (IntrinsicE IntrListElem [acc, idxE])
        go acc' rest
      (projs, rest) -> do
        acc' <- applySelector acc (foldl addStep SelectorEnd projs)
        go acc' rest

    isProjection (StepField _ _) = False
    isProjection (StepElem _) = False
    isProjection _ = True

    addStep sel (StepIdx i) = extendSelIdx i sel
    addStep sel (StepKey k) = extendSelKey k sel
    addStep sel (StepField _ _) = sel
    addStep sel (StepElem _) = sel

    applySelector acc SelectorEnd = return acc
    applySelector acc sel = do
      patE <- freshExprSpan sp (PatE (PatternStruct sel))
      freshExprSpan sp (AppE patE [acc])

-- | Names bound by a refutable pattern, paired with the binding position.
refutPatBoundNames :: Loc CstRefutPat -> [(Text, Pos)]
refutPatBoundNames (Loc sp (CRPatVar (EV n)))  = [(n, startPos sp)]
refutPatBoundNames (Loc _  CRPatWild)          = []
refutPatBoundNames (Loc _  (CRPatLit _))       = []
refutPatBoundNames (Loc _  (CRPatCon _ ps))    = concatMap refutPatBoundNames ps
refutPatBoundNames (Loc sp (CRPatAs (EV n) p)) = (n, startPos sp) : refutPatBoundNames p
refutPatBoundNames (Loc _  (CRPatTup ps))      = concatMap refutPatBoundNames ps
refutPatBoundNames (Loc _  (CRPatRec kps))     = concatMap (refutPatBoundNames . snd) kps
refutPatBoundNames (Loc _  (CRPatList ps))     = concatMap refutPatBoundNames ps

-- | Reject a single clause that binds the same name twice (across its
-- several argument patterns), e.g. @f | x x = ...@.
validateRefutClause :: [Loc CstRefutPat] -> D ()
validateRefutClause pats =
  case firstRepeatedName (concatMap refutPatBoundNames pats) of
    Nothing -> return ()
    Just (n, pos) -> dfail pos ("duplicate binder in `|` clause: " ++ T.unpack n)

-- | Build @formal.selector == literal@ as a BopE, exactly as a
-- user-written '==' desugars, so it flows through the standard binop
-- reassociation and Eq-instance resolution.
buildRefutTest :: EVar -> (Loc CstExpr, [RefutStep]) -> D ExprI
buildRefutTest formal (litLoc, path) = do
  let Loc lsp _ = litLoc
  lhs <- subjectAt lsp formal path
  rhs <- desugarExpr litLoc
  opI <- freshIdSpan lsp
  freshExprSpan lsp (BopE lhs opI (EV "==") rhs)

-- | Equality-test and projection-binding contributions of one clause
-- argument pattern against its lambda formal. Dead binders (not free in
-- the clause body) are dropped to avoid leaking an unresolved existential
-- projection off the formal (see 'desugarIrrefLamParam').
refutClauseArg
  :: Set.Set EVar -> EVar -> Loc CstRefutPat -> D ([ExprI], [(EVar, ExprI)])
refutClauseArg usedNames formal p = do
  let leaves = walkRefutPat p []
      binds  = [(v, path) | RBind v path <- leaves, Set.member v usedNames]
  bindings <- mapM (\(v, path) -> (,) v <$> subjectAt (spanOf p) formal path) binds
  -- Tests keep the walk's DFS order rather than being grouped by kind. A
  -- projection through a constructor field is only meaningful once that
  -- constructor's tag test has passed, and the emitted conjunction
  -- short-circuits, so the outer test has to come first.
  tests <- mapM (buildLeafTest formal (spanOf p)) leaves
  return (catMaybes tests, bindings)
  where
    buildLeafTest f _  (RTest e path)    = Just <$> buildRefutTest f (e, path)
    buildLeafTest f sp (RTagTest v path) = Just <$> buildRefutTagTest sp f (v, path)
    buildLeafTest f sp (RLenTest n path) = Just <$> buildRefutLenTest sp f (n, path)
    buildLeafTest _ _  (RBind _ _)       = return Nothing

-- | Lower one constructor pattern to a tag test on the projected value.
--
-- Deliberately not an '==': see 'IntrTagTest'. The constructor is emitted as
-- an ordinary term reference, so it resolves through the same binding the
-- `data` declaration created -- which is what makes a constructor borrowed
-- from another type a type error rather than a silent mismatch.
buildRefutTagTest :: Span -> EVar -> (EVar, [RefutStep]) -> D ExprI
buildRefutTagTest sp formal (ctor, path) = do
  subject <- subjectAt sp formal path
  -- The constructor travels as its NAME, which codegen tests. A reference
  -- to the term the pattern names rides along for the typechecker alone:
  -- the result type of that constructor must be the scrutinee's type, which
  -- is what tells two same-named constructors of different types apart and
  -- rejects one that is not in scope (MOD-20). The typechecker drops it.
  nameE <- freshExprSpan sp (StrE (ctorBase ctor))
  refE <- freshExprSpan sp (VarE defaultValue ctor)
  freshExprSpan sp (IntrinsicE IntrTagTest [subject, nameE, refE])

-- | Lower one list pattern's length test on the projected value. It must
-- precede every element read below it; see 'IntrListLenTest'.
buildRefutLenTest :: Span -> EVar -> (Int, [RefutStep]) -> D ExprI
buildRefutLenTest sp formal (n, path) = do
  subject <- subjectAt sp formal path
  lenE <- freshExprSpan sp (IntE (fromIntegral n))
  freshExprSpan sp (IntrinsicE IntrListLenTest [subject, lenE])

-- | Conjoin per-argument tests into one Bool without duplicating the
-- clause body: @t1 && ... && tn@ as nested IfE returning True/False.
conjoinTests :: Span -> [ExprI] -> D ExprI
conjoinTests sp []       = freshExprSpan sp (LogE True)
conjoinTests _  [t]      = return t
conjoinTests sp (t : ts) = do
  rest  <- conjoinTests sp ts
  false <- freshExprSpan sp (LogE False)
  freshExprSpan sp (IfE t rest false)

-- | Build one clause into (condition, body). The body is wrapped in a
-- LetE of its projection bindings.
buildRefutClause
  :: [EVar] -> ([Loc CstRefutPat], Loc CstExpr) -> D (ExprI, ExprI)
buildRefutClause formals (pats, bodyLoc) = do
  body' <- desugarExpr bodyLoc
  let Loc bsp _ = bodyLoc
  buildRefutClauseFrom formals pats bsp body'

-- | 'buildRefutClause' over a body that is already desugared. A refutable
-- `<-` bind has no CST body to hand over: its continuation is the rest of
-- the do-block, which has been lowered by the time the pattern is known.
buildRefutClauseFrom
  :: [EVar] -> [Loc CstRefutPat] -> Span -> ExprI -> D (ExprI, ExprI)
buildRefutClauseFrom formals pats bsp body' = do
  let usedNames = freeVarsE body'
  contribs <- mapM (\(f, p) -> refutClauseArg usedNames f p) (zipSame formals pats)
  let allTests = concatMap fst contribs
      allBinds = concatMap snd contribs
  cond <- conjoinTests bsp allTests
  clauseBody <- mkLet bsp allBinds body'
  return (cond, clauseBody)

-- | True when a pattern accepts every value of its type, binding only.
refutPatIrrefutable :: Loc CstRefutPat -> Bool
refutPatIrrefutable (Loc _ (CRPatVar _))    = True
refutPatIrrefutable (Loc _ CRPatWild)       = True
refutPatIrrefutable (Loc _ (CRPatAs _ p))   = refutPatIrrefutable p
refutPatIrrefutable (Loc _ (CRPatTup ps))   = all refutPatIrrefutable ps
refutPatIrrefutable (Loc _ (CRPatRec kps))  = all (refutPatIrrefutable . snd) kps
refutPatIrrefutable (Loc _ (CRPatLit _))    = False
refutPatIrrefutable (Loc _ (CRPatCon _ _))  = False
refutPatIrrefutable (Loc _ (CRPatList _))   = False

-- | Record a match for 'Morloc.Frontend.PatternCheck', under the name of
-- its first receiver: one pattern per receiver in each clause.
-- A literal the record cannot name leaves the match unrecorded; the
-- match's cascade then still throws on a value no clause matches.
recordSite :: Bool -> Span -> [EVar] -> [(Span, [(Span, Maybe SitePat)])] -> D ()
recordSite _ _ [] _ = return ()
recordSite total sp (EV v : _) rows = case mapM (traverse (mapM sequence)) rows of
  Nothing -> return ()
  Just rows' -> do
    i <- freshIdSpan sp
    let withId (psp, x) = (,) <$> freshIdSpan psp <*> pure x
    site <- mapM (\(rsp, ps) -> (,) <$> freshIdSpan rsp <*> mapM withId ps) rows'
    State.modify' $ \st ->
      st {dsMatchSites = Map.insert v (MatchSite i site total) (dsMatchSites st)}

clauseSpan :: ([Loc CstRefutPat], Loc CstExpr) -> Span
clauseSpan (Loc sp _ : _, _) = sp
clauseSpan ([], Loc sp _) = sp

siteRefut :: Loc CstRefutPat -> Maybe SitePat
siteRefut (Loc _ pat) = case pat of
  CRPatVar _ -> Just SitePatWild
  CRPatWild -> Just SitePatWild
  CRPatLit lit -> SitePatLit <$> siteLit lit
  CRPatCon v ps -> SitePatCon (ctorBase v) <$> mapM siteRefut ps
  CRPatAs _ p -> siteRefut p
  CRPatTup ps -> SitePatTuple <$> mapM siteRefut ps
  CRPatRec kps -> SitePatRecord <$> mapM (\(k, p) -> (,) k <$> siteRefut p) kps
  CRPatList ps -> SitePatList <$> mapM siteRefut ps
  where
    siteLit (Loc _ e) = case e of
      CIntE n -> Just (SiteInt n)
      CRealE x -> Just (SiteReal x)
      CLogE b -> Just (SiteBool b)
      CStrE t -> Just (SiteStr t)
      _ -> Nothing

-- | The skeleton 'IntrShape' reads a pattern's shape from: a tuple, record
-- or unit literal per position. Nothing for a pattern that destructures
-- nothing.
irrefSkeleton :: Loc CstIrrefPat -> Maybe (D ExprI)
irrefSkeleton (Loc sp pat) = case pat of
  CIPatVar _ -> Nothing
  CIPatWild -> Nothing
  CIPatAs _ p -> irrefSkeleton p
  CIPatTup ps -> Just (mapM part ps >>= freshExprSpan sp . TupE)
  CIPatRec kps -> Just (mapM (\(k, p) -> (,) k <$> part p) kps >>= freshExprSpan sp . NamE)
  where
    part p = fromMaybe (freshExprSpan (spanOf p) UniE) (irrefSkeleton p)

hasTuple :: Loc CstIrrefPat -> Bool
hasTuple (Loc _ pat) = case pat of
  CIPatTup _ -> True
  CIPatAs _ p -> hasTuple p
  CIPatRec kps -> any (hasTuple . snd) kps
  _ -> False

-- | Fold clauses into a right-nested IfE cascade. A last clause that matches
-- every value drops its test; otherwise the cascade ends in a throw, which a
-- clause set proven exhaustive never reaches.
assembleCascade :: Span -> [[Loc CstRefutPat]] -> [(ExprI, ExprI)] -> D ExprI
assembleCascade sp clausePats built
  | lastIsCatchAll = go (init built) (snd (last built))
  | otherwise = go built =<< noMatchBase
  where
    lastIsCatchAll = case clausePats of
      [] -> False
      _  -> all refutPatIrrefutable (last clausePats)

    noMatchBase = do
      msgE <- freshExprSpan sp (StrE "no clause matched the argument")
      freshExprSpan sp (IntrinsicE IntrNoMatch [msgE])

    go [] acc = return acc
    go ((cond, body) : rest) acc = do
      acc' <- go rest acc
      freshExprSpan sp (IfE cond body acc')

-- | Lower `match scrutinee | p = b ...` into a LetE binding the scrutinee
-- and a cascade over it.
--
-- Shares every step with 'desugarRefutClauses' except the last: a
-- definition abstracts over fresh formals, a match binds one. Binding
-- rather than applying a lambda keeps the scrutinee evaluated once and
-- keeps the cascade's tests reading off a plain variable.
desugarMatch
  :: Span -> Loc CstExpr -> [([Loc CstExpr], Loc CstExpr)] -> D ExprI
desugarMatch sp scrutinee clauses = do
  clausePats <- mapM (\(args, body) -> do
                        ps <- mapM exprToRefutPat args
                        return (ps, body)) clauses
  mapM_ checkSingle clausePats
  mapM_ (validateRefutClause . fst) clausePats
  formal <- freshIrrefLamParam sp
  scrutinee' <- desugarExpr scrutinee
  built <- mapM (buildRefutClause [formal]) clausePats
  recordSite True sp [formal] [(clauseSpan c, [(spanOf q, siteRefut q) | q <- ps]) | c@(ps, _) <- clausePats]
  cascade <- assembleCascade sp (map fst clausePats) built
  freshExprSpan sp (LetE [(formal, scrutinee')] cascade)
  where
    checkSingle ([_], _) = return ()
    checkSingle (ps, _) = dfail (startPos sp)
      ("each `match` clause takes exactly one pattern, but this one has "
       ++ show (length ps))

-- | Lower `|`-clauses into a LamE over fresh formals. Callers wrap the
-- result in an AssE with the definition's where-declarations.
desugarRefutClauses
  :: Span -> EVar -> [([Loc CstExpr], Loc CstExpr)] -> D ExprI
desugarRefutClauses sp name clauses = do
  clausePats <- mapM (\(args, body) -> do
                        ps <- mapM exprToRefutPat args
                        return (ps, body)) clauses
  arity <- checkArity (map (length . fst) clausePats)
  mapM_ (validateRefutClause . fst) clausePats
  formals <- mapM (const (freshIrrefLamParam sp)) [1 .. arity]
  built <- mapM (buildRefutClause formals) clausePats
  recordSite True sp formals [(clauseSpan c, [(spanOf q, siteRefut q) | q <- ps]) | c@(ps, _) <- clausePats]
  cascade <- assembleCascade sp (map fst clausePats) built
  mkLam sp formals cascade
  where
    checkArity [] = dfail (startPos sp) "empty `|` definition"
    checkArity (a : rest)
      | all (== a) rest = return a
      | otherwise = dfail (startPos sp)
          ("all `|` clauses of '" ++ T.unpack (unEVar name)
           ++ "' must bind the same number of arguments")

--------------------------------------------------------------------
-- Do-notation desugaring
--------------------------------------------------------------------

-- Look for a '!' (CForceE) at a position that would hoist out of the
-- containing expression. Recurses through non-boundary constructors
-- (application, tuple, list, record, binop, paren, interpolation) and
-- stops at boundaries where the bang would seal locally (lambda,
-- nested do, guard branches, type-ascription subject, nested let,
-- operator sections which desugar to lambdas).
--
-- With @evaluated@ set, the parts of a guard or match that run
-- unconditionally are not boundaries: a bang in a guard's first condition or
-- in a match's scrutinee hoists out of it.
findHoistableBang :: Bool -> Loc CstExpr -> Maybe Pos
findHoistableBang evaluated le@(Loc _ e) = go e
  where
    firstBang :: [Loc CstExpr] -> Maybe Pos
    firstBang = foldr (\x acc -> findHoistableBang evaluated x <|> acc) Nothing

    go (CForceE _) = Just (startPos le)
    go (CAppE f args) = firstBang (f : args)
    go (CTupE es) = firstBang es
    go (CLstE es) = firstBang es
    go (CNamE rs) = firstBang (map snd rs)
    go (CBopE lhs _ rhs) = firstBang [lhs, rhs]
    go (CParenE inner) = findHoistableBang evaluated inner
    go (CGuardExprE ((c, _) : _) _) | evaluated = findHoistableBang evaluated c
    go (CMatchE scrutinee _) | evaluated = findHoistableBang evaluated scrutinee
    go (CInterpE _ es _ _) = firstBang es
    -- Boundaries: any bang inside stays local, so it does not hoist out
    go (CLamE _ _) = Nothing
    go (CDoE _) = Nothing
    go (CGuardExprE _ _) = Nothing
    go (CAnnE _ _) = Nothing
    go (CLetE _ _) = Nothing
    go (CLeftSecE _ _) = Nothing
    go (CRightSecE _ _) = Nothing
    -- Leaves and non-expression constructors: no bang possible here
    go _ = Nothing

-- Every misplaced-'!' diagnostic shares the same clarification about what
-- '!' actually does, so keep it in one place.
bangSemanticsNote :: String
bangSemanticsNote =
  " Note: '!' sequences an effect into the enclosing do-block; it does not discharge it."

-- Rejection of a hoistable '!' at the RHS of a let binding. A bang whose
-- hoist would land above the let makes the surface 'let x = ...' read as
-- pure while the effect fires above it; the fix is to spell the effect as
-- 'x <- expr' inside a do-block. Bangs sealed by an inner boundary (lambda
-- body, nested do, guard branch, type ascription, nested let) are
-- unaffected.
--
-- An expression-level let (@exprLet@) refuses every such bang. A do-block
-- statement let refuses only a bang written directly in its RHS: one in a
-- guard's first condition or a match's scrutinee binds at the enclosing
-- statement (EFF-7).
rejectHoistableBangInLetRhs :: Bool -> Loc CstExpr -> D ()
rejectHoistableBangInLetRhs exprLet e =
  case findHoistableBang exprLet e of
    Nothing -> return ()
    Just bangPos ->
      dfail bangPos $
        "'!' at the RHS of a let: 'let' binds a pure value, so hoisting the effect above the let would make the binding read misleadingly."
        <> " Use a do-block with 'x <- expr' for effectful bindings; a bang inside a lambda body, nested do-block, or guard branch is fine because it stays local."
        <> bangSemanticsNote

-- Desugar a do-block to a let-chain. Non-final bare statements and <- binds
-- are wrapped in EvalE so the typechecker sees them as sequenced effects (pure
-- non-finals are therefore rejected). The final bare statement is returned
-- unwrapped: synthE DoBlockS flattens it when effectful, otherwise the block
-- type is <collected-effects> (type-of-final) and an empty effect set is a
-- subtype of any expected effect set.
desugarDo :: Span -> [CstDoStmt] -> D ExprI
desugarDo sp [] = dfail (startPos sp) "empty do block"
desugarDo _sp [CstDoBare e] = desugarExpr e
desugarDo sp [CstDoBind _ _] = dfail (startPos sp) "do block cannot end with a bind (<-)"
desugarDo sp [CstDoLet _ _] = dfail (startPos sp) "do block cannot end with a let binding"
desugarDo sp (CstDoLet p e : rest) = do
  rejectHoistableBangInLetRhs False e
  p' <- exprToIrrefPat p
  e' <- desugarExpr e
  bindings <- desugarIrrefPat p' e'
  restE <- desugarDo sp rest
  freshExprSpan sp (LetE bindings restE)
desugarDo _sp (CstDoBind _ (Loc rsp (CForceE _)) : _) =
  dfail (startPos rsp) $
    "redundant '!' on the right-hand side of '<-': the bind already sequences the effect."
    <> bangSemanticsNote
desugarDo sp (CstDoBind p e : rest) = do
  rp <- exprToRefutPat p
  if refutPatIrrefutable rp
    then do
      p' <- exprToIrrefPat p
      e' <- desugarExpr e
      forceE <- freshExprSpan sp (EvalE e')
      bindings <- desugarIrrefPat p' forceE
      restE <- desugarDo sp rest
      freshExprSpan sp (LetE bindings restE)
    else do
      -- A refutable bind demands its pattern: `Ok x <- e` says the caller
      -- wants the Ok arm and treats anything else as fatal. That is the
      -- same obligation a bare statement's auto-require carries, arrived
      -- at from the pattern rather than from the type, so it lowers to the
      -- same shape: test, bind the payload, or throw.
      validateRefutClause [rp]
      formal <- freshIrrefLamParam sp
      recordSite False sp [formal] [(spanOf rp, [(spanOf rp, siteRefut rp)])]
      e' <- desugarExpr e
      forceE <- freshExprSpan sp (EvalE e')
      restE <- desugarDo sp rest
      (tests, binds) <- refutClauseArg (freeVarsE restE) formal rp
      cond <- conjoinTests sp tests
      -- Throw the unmatched value itself rather than a bare sentence. For
      -- the common `Ok x <- e` this is what carries the Err arm's message
      -- into the traceback, and it stays useful for any other pattern
      -- because the renderer works off the value's schema.
      -- Throw the unmatched value, rendered. For the common `Ok x <- e`
      -- this is what carries the Err arm's message into the traceback, and
      -- it stays useful for any other pattern because @show works off the
      -- value's schema. @throw itself takes a Str, so the render is
      -- explicit here rather than implicit there.
      subjectE <- freshExprSpan sp (VarE defaultValue formal)
      shownE <- freshExprSpan sp (IntrinsicE IntrShow [subjectE])
      throwE <- freshExprSpan sp (IntrinsicE IntrThrow [shownE])
      trueE <- freshExprSpan sp (LogE True)
      guardE <- freshExprSpan sp (IfE cond trueE throwE)
      guardIdx <- freshIdSpan sp
      let guardVar = EV (BT.doGuardPrefix <> T.pack (show guardIdx))
      -- Three links of the ordinary do-block LetE chain rather than a
      -- cascade: the bind, then a guard whose value nothing reads (its
      -- point is the throw), then the pattern's projections wrapping the
      -- continuation. Keeping the chain shape is what lets the
      -- bang-hoisting pass keep walking -- it recognises a do-block by
      -- this shape, and an interposed IfE would strand a hoisted eval
      -- outside its binding.
      inner <- mkLet sp binds restE
      mid <- freshExprSpan sp (LetE [(guardVar, guardE)] inner)
      freshExprSpan sp (LetE [(formal, forceE)] mid)
desugarDo _sp (CstDoBare (Loc bsp (CForceE _)) : _) =
  dfail (startPos bsp) $
    "redundant '!' on a bare do statement: bare statements already sequence their effect."
    <> bangSemanticsNote
desugarDo sp (CstDoBare e : rest) = do
  idx <- freshIdSpan sp
  let discardVar = EV (BT.doDiscardPrefix <> T.pack (show idx))
  e' <- desugarExpr e
  forceE <- freshExprSpan sp (EvalE e')
  restE <- desugarDo sp rest
  freshExprSpan sp (LetE [(discardVar, forceE)] restE)

--------------------------------------------------------------------
-- Interpolation desugaring
--------------------------------------------------------------------

mkInterpString :: Span -> Text -> [ExprI] -> [Text] -> Text -> D ExprI
mkInterpString sp startText exprs mids endText = do
  let suffixes = mids ++ [endText]
  patI <- freshExprSpan sp (PatE (PatternText startText suffixes))
  freshExprSpan sp (AppE patI exprs)

--------------------------------------------------------------------
-- Implicit main wrapping
--------------------------------------------------------------------

mkImplicitMain :: [ExprI] -> D [ExprI]
mkImplicitMain es = do
  modI <- freshIdPos (Pos 0 0 "")
  return [ExprI modI (ModE (MV "main") es)]

--------------------------------------------------------------------
-- Expression desugaring: Loc CstExpr -> D ExprI
--------------------------------------------------------------------

desugarExpr :: Loc CstExpr -> D ExprI
-- Variables and literals
-- A dotted name is a term reached through a namespaced import, so its
-- qualifier must be the alias of one. The likely mistake otherwise is a
-- composition written without spaces, which the lexer cannot tell apart.
desugarExpr (Loc sp (CVarE v@(EV n))) = do
  checkQualifier sp n
  freshExprSpan sp (VarE defaultValue v)
desugarExpr (Loc sp (CIntE n)) = freshExprSpan sp (IntE n)
desugarExpr (Loc sp (CRealE n)) = freshExprSpan sp (RealE n)
desugarExpr (Loc sp (CStrE s)) = freshExprSpan sp (StrE s)
desugarExpr (Loc sp (CLogE b)) = freshExprSpan sp (LogE b)
desugarExpr (Loc sp CUniE) = freshExprSpan sp UniE
desugarExpr (Loc sp CNullE) = freshExprSpan sp NullE
-- Eval-sugar: '!' e -- pre-hoist marker; the hoistEvals pass rewrites these into
-- fresh do-block binds. Effect propagates outward; nothing is discharged.
desugarExpr (Loc sp (CForceE e)) = do
  e' <- desugarExpr e
  freshExprSpan sp (EvalE e')
-- Intrinsics: eta-expand when under-applied so they behave as first-class functions
desugarExpr (Loc sp (CIntrinsicE name)) = do
  intr <- resolveIntrinsic (startPos sp) name
  etaExpandIntrinsic sp intr []
desugarExpr (Loc sp (CAppE (Loc _ (CIntrinsicE name)) args)) = do
  intr <- resolveIntrinsic (startPos sp) name
  args' <- mapM desugarExpr args
  etaExpandIntrinsic sp intr args'
-- Direct application of an accessor to a subject. Without this case, the
-- general @CAppE@ path below desugars @.a.[0] e@ as @AppE (LamE [bracket_arg]
-- body) [e]@ -- introducing a fresh existential @bracket_arg@ that the
-- typechecker has to merge with @e@'s existential later. When two such
-- accessor-applied chains share a binder in a tuple (e.g.
-- @(.a.[0].0 e, .b.[0] e)@), the per-branch @bracket_arg@s accumulate
-- record-key constraints separately, and the AppU<:AppU subtype rule fails
-- to propagate @f := List@ into both branches. Inlining the application at
-- desugar time keeps a single existential -- the user's binder -- so all
-- record-key constraints accumulate in one place.
desugarExpr (Loc _ (CAppE (Loc accSp (CAccessorE body)) (firstArg : rest)))
  | bodyHasBracket body = do
      argE <- desugarExpr firstArg
      applied <- applyAccessor accSp body argE
      case rest of
        [] -> return applied
        moreArgs -> do
          rest' <- mapM desugarExpr moreArgs
          freshExprFrom applied (AppE applied rest')
-- Compound expressions
desugarExpr (Loc _ (CAppE f args)) = do
  f' <- desugarExpr f
  args' <- mapM desugarExpr args
  freshExprFrom f' (AppE f' args')
desugarExpr (Loc sp (CLamE pats body)) = do
  pats' <- mapM exprToIrrefPat pats
  body' <- desugarExpr body
  buildLamWithIrrefPats sp pats' body'
desugarExpr (Loc sp (CLetE bindings body)) = do
  bindings' <- concatMapM (\(p, e) -> do
    rejectHoistableBangInLetRhs True e
    p' <- exprToIrrefPat p
    e' <- desugarExpr e
    desugarIrrefPat p' e') bindings
  body' <- desugarExpr body
  freshExprSpan sp (LetE bindings' body')
desugarExpr (Loc sp (CParenE inner@(Loc _ CBopE{}))) = do
  inner' <- desugarExpr inner
  freshExprSpan sp (ParenE inner')
desugarExpr (Loc _ (CParenE inner)) = desugarExpr inner
desugarExpr (Loc sp (CLeftSecE lhs opTok)) = do
  idx <- freshIdSpan sp
  let v = EV ("_sect_" <> T.pack (show idx))
  lhs' <- desugarExpr lhs
  vExpr <- freshExprSpan sp (VarE defaultValue v)
  opI <- freshIdSpan (Span (locPos opTok) (locPos opTok))
  bopExpr <- freshExprSpan sp (BopE lhs' opI (tokToEVar opTok) vExpr)
  freshExprSpan sp (LamE [v] bopExpr)
desugarExpr (Loc sp (CRightSecE opTok rhs)) = do
  idx <- freshIdSpan sp
  let v = EV ("_sect_" <> T.pack (show idx))
  rhs' <- desugarExpr rhs
  vExpr <- freshExprSpan sp (VarE defaultValue v)
  opI <- freshIdSpan (Span (locPos opTok) (locPos opTok))
  bopExpr <- freshExprSpan sp (BopE vExpr opI (tokToEVar opTok) rhs')
  freshExprSpan sp (LamE [v] bopExpr)
desugarExpr (Loc _ (CBopE lhs opTok rhs)) = do
  checkQualifier (Span (locPos opTok) (locPos opTok)) (unEVar (tokToEVar opTok))
  lhs' <- desugarExpr lhs
  rhs' <- desugarExpr rhs
  opI <- freshIdSpan (Span (locPos opTok) (locPos opTok))
  freshExprSpan (Span (locPos opTok) (locPos opTok)) (BopE lhs' opI (tokToEVar opTok) rhs')
desugarExpr (Loc sp (CLstE es)) = do
  es' <- mapM desugarExpr es
  freshExprSpan sp (LstE es')
desugarExpr (Loc sp (CTupE es)) = do
  es' <- mapM desugarExpr es
  freshExprSpan sp (TupE es')
desugarExpr (Loc sp (CNamE entries)) = do
  entries' <- mapM (\(k, e) -> do e' <- desugarExpr e; return (k, e')) entries
  freshExprSpan sp (NamE entries')
desugarExpr (Loc sp (CAnnE e t)) = do
  e' <- desugarExpr e
  freshExprSpan sp (AnnE e' (quantifyType t))
desugarExpr (Loc sp (CDoE stmts)) = do
  body <- desugarDo sp stmts
  freshExprSpan sp (DoBlockE body)
desugarExpr (Loc sp (CAccessorE body)) = buildAccessor sp body
desugarExpr (Loc sp (CInterpE startText exprs mids endText)) = do
  exprs' <- mapM desugarExpr exprs
  mkInterpString sp startText exprs' mids endText
desugarExpr (Loc sp (CGuardExprE guards defaultExpr)) = desugarGuards sp guards defaultExpr
desugarExpr (Loc sp (CMatchE scrutinee clauses)) = desugarMatch sp scrutinee clauses

desugarExpr (Loc sp CUnderscoreE) =
  dfail (startPos sp) "'_' is only valid in a binding position (let / do-bind / lambda / function-def arg)"
-- Hook / labeled variable: `label@name` in expression position. The parser
-- produces CAsE for `LOWER '@' atom_expr`; a bare-identifier body here means
-- the user intended a hook (route the call through the labeled manifold
-- group), not an as-pattern.
desugarExpr (Loc sp (CAsE (EV label) (Loc _ (CVarE v)))) = do
  moduleConfig <- State.gets dsModuleConfig
  case Map.lookup label (moduleConfigLabeledGroups moduleConfig) of
    Just config -> freshExprSpan sp (VarE (config { manifoldConfigLabel = Just label }) v)
    Nothing -> dfail (startPos sp)
      ("Undefined label '" ++ T.unpack label
       ++ "': no matching entry in module config labeled-groups")
desugarExpr (Loc sp (CAsE (EV label) _)) = do
  moduleConfig <- State.gets dsModuleConfig
  dfail (startPos sp) $
    if Map.member label (moduleConfigLabeledGroups moduleConfig)
      then "A label goes on the name of a function or a suspension, never on a larger expression; give the expression a name and label that ('"
        ++ T.unpack label ++ "@f x', where 'f' computes it)"
      else "as-pattern '@' is only valid in a binding position"

-- | Wrap an intrinsic in a lambda if it has fewer args than its arity.
-- Fully applied intrinsics pass through as IntrinsicE nodes; an
-- over-applied one is the saturated IntrinsicE applied to the rest (INTR-9). @collect passes
-- through unchanged here (arity 1) so the terminal-action synthesis can see
-- and rewrite it; it is expanded later by 'expandCollectE'.
etaExpandIntrinsic :: Span -> Intrinsic -> [ExprI] -> D ExprI
etaExpandIntrinsic sp intr args = case intrinsicArity intr of
  Nothing -> freshExprSpan sp (IntrinsicE intr args)
  Just arity
    | length args > arity -> do
        -- INTR-9: the saturated intrinsic is applied to the rest
        saturated <- freshExprSpan sp (IntrinsicE intr (take arity args))
        freshExprSpan sp (AppE saturated (drop arity args))
    | length args == arity -> freshExprSpan sp (IntrinsicE intr args)
    | otherwise -> do
        idx <- freshIdSpan sp
        let remaining = arity - length args
            vars = [EV ("_intr_" <> T.pack (show idx) <> "_" <> T.pack (show j)) | j <- [0 .. remaining - 1]]
        varExprs <- mapM (\v -> freshExprSpan sp (VarE defaultValue v)) vars
        intrExpr <- freshExprSpan sp (IntrinsicE intr (args ++ varExprs))
        mkLam sp vars intrExpr

-- | Late pass (after terminal-action synthesis): expand every @collect and
-- @stdout node into a block that owns the stdout stream (STRM-7, STRM-8):
--
-- >  @collect body            @stdout f
-- >  do                       do
-- >    o <- open stdout         o <- open stdout
-- >    body (@write 0 o)        f o
-- >    @closeCollect o          @closeCollect o
--
-- Runs AFTER 'injectTerminalActionsWithSigs' so the synthesis can rewrite the
-- @collect argument (the producer) per `--' @with` flag before it is
-- expanded. Fully recursive over 'Expr' so a @collect nested inside a
-- guarded do-block (the mosm idiom) is still reached. The stdout element
-- type is the command's: @closeCollect gives the block its @Collect a@.
expandCollectE :: ExprI -> D ExprI
expandCollectE self@(ExprI i e) = case e of
  IntrinsicE IntrCollect [body] -> do
    body' <- expandCollectE body
    expandStdoutBlock self $ \oRef -> do
      zeroE <- freshExprFrom self (IntE 0)
      sinkE <- mkWriteSink False self zeroE oRef
      freshExprFrom self (AppE body' [sinkE])
  IntrinsicE IntrStdoutBracket [f] -> do
    f' <- expandCollectE f
    expandStdoutBlock self $ \oRef -> freshExprFrom self (AppE f' [oRef])
  ModE v xs -> ExprI i . ModE v <$> mapM expandCollectE xs
  AssE v b ws -> (\b' ws' -> ExprI i (AssE v b' ws')) <$> expandCollectE b <*> mapM expandCollectE ws
  IstE o cn ctx ts b -> ExprI i . IstE o cn ctx ts <$> mapM expandCollectE b
  LstE es -> ExprI i . LstE <$> mapM expandCollectE es
  TupE es -> ExprI i . TupE <$> mapM expandCollectE es
  NamE kes -> ExprI i . NamE <$> mapM (\(k, x) -> (,) k <$> expandCollectE x) kes
  AppE f xs -> (\f' xs' -> ExprI i (AppE f' xs')) <$> expandCollectE f <*> mapM expandCollectE xs
  LamE ps b -> ExprI i . LamE ps <$> expandCollectE b
  AnnE b t -> (\b' -> ExprI i (AnnE b' t)) <$> expandCollectE b
  LetE bs b -> (\bs' b' -> ExprI i (LetE bs' b'))
                 <$> mapM (\(v, x) -> (,) v <$> expandCollectE x) bs <*> expandCollectE b
  IfE c t f -> (\c' t' f' -> ExprI i (IfE c' t' f'))
                 <$> expandCollectE c <*> expandCollectE t <*> expandCollectE f
  DoBlockE b -> ExprI i . DoBlockE <$> expandCollectE b
  EvalE b -> ExprI i . EvalE <$> expandCollectE b
  IntrinsicE intr es -> ExprI i . IntrinsicE intr <$> mapM expandCollectE es
  ParenE b -> ExprI i . ParenE <$> expandCollectE b
  BopE l p v r -> (\l' r' -> ExprI i (BopE l' p v r')) <$> expandCollectE l <*> expandCollectE r
  _ -> return self

-- | Build the stdout block, inheriting source positions from @ref@ (the
-- original @collect or @stdout node). @use@ builds the statement that
-- writes to the handle it is given.
expandStdoutBlock :: ExprI -> (ExprI -> D ExprI) -> D ExprI
expandStdoutBlock ref use = do
  idx <- freshIdPos (Pos 0 0 "")
  let oVar = EV ("_collect_o_" <> T.pack (show idx))
      dVar = EV ("_do_collect_" <> T.pack (show idx))
  stdoutE <- freshExprFrom ref (IntrinsicE IntrStdout [])
  bindStdout <- freshExprFrom ref (EvalE stdoutE)
  oRef1 <- freshExprFrom ref (VarE defaultValue oVar)
  forceUse <- use oRef1 >>= freshExprFrom ref . EvalE
  oRef2 <- freshExprFrom ref (VarE defaultValue oVar)
  closeE <- freshExprFrom ref (IntrinsicE IntrCloseCollect [oRef2])
  inner2 <- freshExprFrom ref (LetE [(dVar, forceUse)] closeE)
  inner1 <- freshExprFrom ref (LetE [(oVar, bindStdout)] inner2)
  freshExprFrom ref (DoBlockE inner1)

-- | Bind the @Ok@ payload of a fallible intrinsic, throwing on @Err@.
--
-- Synthesized code cannot say `Ok v <- e`: it is built after parsing, so
-- there is no clause to narrow. This assembles what that surface form
-- lowers to -- bind the Try, guard its tag, bind the payload -- keeping
-- the ordinary do-block LetE chain shape the bang-hoisting pass walks.
bindOkFrom :: ExprI -> EVar -> ExprI -> ExprI -> D ExprI
bindOkFrom ref = bindOkWith ref (\tryE -> freshExprFrom ref (IntrinsicE IntrShow [tryE]))

-- | 'bindOkFrom' with the thrown message built from the failed Try.
bindOkWith :: ExprI -> (ExprI -> D ExprI) -> EVar -> ExprI -> ExprI -> D ExprI
bindOkWith ref mkMsg v forcedTry body = do
  idx <- freshIdPos (Pos 0 0 "")
  let tmp = EV ("_ok_try_" <> T.pack (show idx))
      gVar = EV (BT.doDiscardPrefix <> "ok_g_" <> T.pack (show idx))
      subject = freshExprFrom ref (VarE defaultValue tmp)
  s1 <- subject
  okName <- freshExprFrom ref (StrE BT.tryOkCtor)
  cond <- freshExprFrom ref (IntrinsicE IntrTagTest [s1, okName])
  msg <- subject >>= mkMsg
  throwE <- freshExprFrom ref (IntrinsicE IntrThrow [msg])
  trueE <- freshExprFrom ref (LogE True)
  guardE <- freshExprFrom ref (IfE cond trueE throwE)
  s3 <- subject
  okName2 <- freshExprFrom ref (StrE BT.tryOkCtor)
  zeroIdx <- freshExprFrom ref (IntE 0)
  fieldE <- freshExprFrom ref (IntrinsicE IntrCtorField [s3, okName2, zeroIdx])
  inner <- freshExprFrom ref (LetE [(v, fieldE)] body)
  mid <- freshExprFrom ref (LetE [(gVar, guardE)] inner)
  freshExprFrom ref (LetE [(tmp, forcedTry)] mid)

-- | @write 0 o@ eta-expanded to a sink @\\v -> do { @write 0 o v; () }@.
--
-- The write is a BARE do-statement so the auto-require pass guards it: a
-- failed write abandons the run rather than handing the producer a Try it
-- never asked for. Without the wrap the sink's type would be
-- @[a] -> \<IO\> (Try Str ())@ and every user-written producer signature
-- would have to name the Try.
--
-- With @flush@, each write is followed by @flush o@, so every batch is its
-- own sub-packet; @write buffers, and a reader would otherwise see batches
-- merged.
mkWriteSink :: Bool -> ExprI -> ExprI -> ExprI -> D ExprI
mkWriteSink flush ref zeroE oRef = do
  idx <- freshIdPos (Pos 0 0 "")
  let vVar = EV ("_collect_v_" <> T.pack (show idx))
      dVar = EV (BT.doDiscardPrefix <> "collect_w_" <> T.pack (show idx))
      fVar = EV (BT.doDiscardPrefix <> "collect_f_" <> T.pack (show idx))
  vRef <- freshExprFrom ref (VarE defaultValue vVar)
  writeE <- freshExprFrom ref (IntrinsicE IntrSinkWrite [zeroE, oRef, vRef])
  forceWrite <- freshExprFrom ref (EvalE writeE)
  unitE <- freshExprFrom ref UniE
  afterWrite <-
    if flush
      then do
        oRef2 <- freshExprFrom ref (let ExprI _ e = oRef in e)
        flushE <- freshExprFrom ref (IntrinsicE IntrFlush [oRef2])
        forceFlush <- freshExprFrom ref (EvalE flushE)
        freshExprFrom ref (LetE [(fVar, forceFlush)] unitE)
      else return unitE
  bodyE <- freshExprFrom ref (LetE [(dVar, forceWrite)] afterWrite)
  doE <- freshExprFrom ref (DoBlockE bodyE)
  freshExprFrom ref (LamE [vVar] doE)

--------------------------------------------------------------------
-- Top-level declaration desugaring
--------------------------------------------------------------------

-- | Infer a dot-prefixed module name from a file path relative to the project root.
-- e.g., projectRoot=/project, filePath=/project/lib/math/main.loc -> ".lib.math"
inferModuleName :: Path -> Path -> Text
inferModuleName projectRoot filePath =
  let relPath = makeRelative projectRoot filePath
      parts = splitDirectories relPath
      -- Strip .loc extension from the last component
      cleaned = case parts of
        [] -> ["main"]
        _ -> init parts ++ [dropExtension (last parts)]
      -- Strip trailing "main" for directory modules (but not if it's the only component)
      stripped = case cleaned of
        xs | length xs > 1 && last xs == "main" -> init xs
        xs -> xs
  in "." <> T.intercalate "." (map T.pack stripped)

desugarTopLevel :: Loc CstDecl -> D [ExprI]
desugarTopLevel (Loc sp (CModE maybeName export body)) = do
  name <- case maybeName of
    Just n -> return n
    Nothing -> do
      modPath <- State.gets dsModulePath
      projRoot <- State.gets dsProjectRoot
      case (modPath, projRoot) of
        (Just mp, Just pr) -> return (inferModuleName pr mp)
        _ -> dfail (startPos sp) "nameless module requires a file path and project root"
  -- capture module-level docstrings (--' lines before module keyword)
  docs <- lookupDocsAt (startPos sp)
  let (warns, desc, epis) = processModuleDocLines docs
  dwarn warns
  State.modify $ \s -> s
    { dsModuleDoc = desc
    , dsModuleEpilogues = epis
    }
  expExprI <- desugarExport sp export
  bodyExprs <- desugarModuleBody body
  modI <- freshIdSpan sp
  return [ExprI modI (ModE (MV name) (expExprI : bodyExprs))]
desugarTopLevel (Loc sp (CImpE imp)) = do
  e <- freshExprSpan sp (ImpE imp)
  return [e]
desugarTopLevel (Loc sp (CSigE name sigType)) = do
  docs <- lookupDocsAt (startPos sp)
  cmdDoc <- docLinesD (startPos sp) docs
  captureSigDescLines name (docLines cmdDoc)
  (cs, argDocs, t) <- desugarSigType (startPos sp) sigType
  validateSigWith (startPos sp) (docWith cmdDoc) argDocs
  mapM_ (rejectWithHere (startPos sp) "an argument-level docstring") argDocs
  rejectParseHere (startPos sp) "a signature preamble" cmdDoc
  rejectParseHere (startPos sp) "a return value" (last argDocs)
  rejectEncodingHere (startPos sp) "a function's docstring" cmdDoc
  mapM_ (rejectEncodingHere (startPos sp) "an argument's docstring") (drop 1 (reverse argDocs))
  let t' = quantifyType t
      doc = ArgDocSig cmdDoc (init argDocs) (last argDocs)
      (labels, t'') = extractLabels t'
      et = EType t'' (Set.fromList cs) doc labels
  e <- freshExprSpan sp (SigE (Signature name Nothing et))
  return [e]
desugarTopLevel (Loc sp (CAssE name params body whereDecls)) = do
  params' <- mapM exprToIrrefPat params
  lamParams <- bodyLambdaParams body
  checkWhereScope (params' <> lamParams) whereDecls
  captureDeclDocs (startPos sp) name
  body' <- desugarExpr body
  whereDecls' <- concatMapM desugarTopLevel whereDecls
  e <- case params' of
    [] -> freshExprSpan sp (AssE name body' whereDecls')
    ps -> do
      (lam, whereDecls'') <- buildDefWithIrrefPats sp ps body' whereDecls'
      freshExprSpan sp (AssE name lam whereDecls'')
  return [e]
desugarTopLevel (Loc sp (CGuardedAssE name params guards defaultExpr whereDecls)) = do
  params' <- mapM exprToIrrefPat params
  checkWhereScope params' whereDecls
  captureDeclDocs (startPos sp) name
  body' <- desugarGuards sp guards defaultExpr
  whereDecls' <- concatMapM desugarTopLevel whereDecls
  e <- case params' of
    [] -> freshExprSpan sp (AssE name body' whereDecls')
    ps -> do
      (lam, whereDecls'') <- buildDefWithIrrefPats sp ps body' whereDecls'
      freshExprSpan sp (AssE name lam whereDecls'')
  return [e]
desugarTopLevel (Loc sp (CRefutAssE name clauses whereDecls)) = do
  checkWhereScope [] whereDecls
  captureDeclDocs (startPos sp) name
  lam <- desugarRefutClauses sp name clauses
  whereDecls' <- concatMapM desugarTopLevel whereDecls
  e <- freshExprSpan sp (AssE name lam whereDecls')
  return [e]
desugarTopLevel (Loc sp (CTypE td)) = desugarTypeDef sp td
desugarTopLevel (Loc sp (CClsE classHead sigs)) = do
  readerDocs sp
  (cs, cn, vs) <- desugarClassHead classHead
  sigs' <- mapM desugarSigItem sigs
  e <- freshExprSpan sp (ClsE (Typeclass cs cn vs sigs'))
  return [e]
desugarTopLevel (Loc sp (CIstE ctx cn types body)) = do
  readerDocs sp
  bodyExprs <- concatMapM desugarTopLevel body
  e <- freshExprSpan sp (IstE Declared cn ctx (map quantifyType types) bodyExprs)
  return [e]
desugarTopLevel (Loc sp (CEffE lbl esc)) = do
  readerDocs sp
  e <- freshExprSpan sp (EffE lbl esc)
  return [e]
desugarTopLevel (Loc sp (CFixE assoc prec ops)) = do
  e <- freshExprSpan sp (FixE (Fixity assoc prec ops))
  return [e]
desugarTopLevel (Loc sp (CSrcOldE langTok srcFile items)) = do
  lang <- parseLang langTok
  modPath <- State.gets dsModulePath
  let path = resolveSourceFile modPath srcFile
  mapM (mkSource sp lang path True) items
desugarTopLevel (Loc sp (CSrcNewE langTok srcFile nameTuples)) = do
  lang <- parseLang langTok
  modPath <- State.gets dsModulePath
  let path = resolveSourceFile modPath srcFile
  mapM (mkSource sp lang path False) nameTuples

-- | Build a definition's lambda and where-block from its pattern parameters.
-- A name bound by a parameter pattern is in scope wherever a plain parameter
-- would be, which includes the where-block. So when there is a where-block,
-- the pattern's projections become where-bindings of the definition, visible
-- to the body and to every sibling binding; otherwise they wrap the body as
-- in 'buildLamWithIrrefPats'.
buildDefWithIrrefPats :: Span -> [Loc CstIrrefPat] -> ExprI -> [ExprI] -> D (ExprI, [ExprI])
buildDefWithIrrefPats sp ps body [] = do
  lam <- buildLamWithIrrefPats sp ps body
  return (lam, [])
buildDefWithIrrefPats sp ps body wheres = do
  let usedNames = Set.unions (freeVarsE body : map freeVarsE wheres)
  paramResults <- mapM (\p -> (,) p <$> desugarIrrefLamParam usedNames p) ps
  projections <-
    mapM (\(v, rhs) -> freshExprSpan sp (AssE v rhs [])) (concatMap (snd . snd) paramResults)
  shapes <- concat <$> mapM (\(p, (v, _)) -> shapeBinding p v) paramResults
  shaped <- mkLet sp shapes body
  lam <- mkLam sp (map (fst . snd) paramResults) shaped
  return (lam, projections <> wheres)

-- | Build a LamE from a list of irrefutable pattern parameters plus a
-- desugared body. Each pattern becomes a fresh formal, with projection
-- bindings wrapped around the body in a LetE. Unused pattern binders
-- are dropped -- see 'desugarIrrefLamParam' for why.
buildLamWithIrrefPats :: Span -> [Loc CstIrrefPat] -> ExprI -> D ExprI
buildLamWithIrrefPats sp ps body = do
  let bodyFvs = freeVarsE body
  paramResults <- mapM (\p -> (,) p <$> desugarIrrefLamParam bodyFvs p) ps
  let paramNames = map (fst . snd) paramResults
  shapes <- concat <$> mapM (\(p, (v, _)) -> shapeBinding p v) paramResults
  wrapped <- mkLet sp (shapes <> concatMap (snd . snd) paramResults) body
  mkLam sp paramNames wrapped

-- | The parameters of the lambdas a definition's body begins with. They are
-- the definition's parameters as much as those before the `=`.
bodyLambdaParams :: Loc CstExpr -> D [Loc CstIrrefPat]
bodyLambdaParams (Loc _ (CLamE ps b)) = (<>) <$> mapM exprToIrrefPat ps <*> bodyLambdaParams b
bodyLambdaParams (Loc _ (CParenE b)) = bodyLambdaParams b
bodyLambdaParams _ = return []

-- Reject where-clause bindings that shadow a function parameter or
-- duplicate a sibling where-binding, and a second signature for one name
-- (SIG-6). A signature and a binding of one name are expected.
checkWhereScope :: [Loc CstIrrefPat] -> [Loc CstDecl] -> D ()
checkWhereScope params decls = do
  go (Set.fromList (map fst (concatMap irrefPatBoundNames params))) Set.empty decls
  sigs Set.empty decls
  where
    sigs :: Set.Set Text -> [Loc CstDecl] -> D ()
    sigs _ [] = return ()
    sigs seen (d@(Loc _ (CSigE (EV n) _)) : rest)
      | Set.member n seen =
          dfail (startPos d) ("a second signature for " ++ T.unpack n ++ " in one where-clause: a term has one signature")
      | otherwise = sigs (Set.insert n seen) rest
    sigs seen (_ : rest) = sigs seen rest

    go :: Set.Set Text -> Set.Set Text -> [Loc CstDecl] -> D ()
    go _ _ [] = return ()
    go ps seen (d : rest) = case bindingName d of
      Nothing -> go ps seen rest
      Just (n, pos)
        | Set.member n ps ->
            dfail pos ("where-clause binding shadows function parameter: " ++ T.unpack n)
        | Set.member n seen ->
            dfail pos ("duplicate binding in where-clause: " ++ T.unpack n)
        | otherwise -> go ps (Set.insert n seen) rest

    bindingName :: Loc CstDecl -> Maybe (Text, Pos)
    bindingName d@(Loc _ (CAssE (EV n) _ _ _)) = Just (n, startPos d)
    bindingName d@(Loc _ (CGuardedAssE (EV n) _ _ _ _)) = Just (n, startPos d)
    bindingName d@(Loc _ (CRefutAssE (EV n) _ _)) = Just (n, startPos d)
    bindingName _ = Nothing

--------------------------------------------------------------------
-- Guard desugaring
--------------------------------------------------------------------

-- | Desugar guard clauses with an explicit default into nested IfE expressions.
-- ? cond1 = body1 ? cond2 = body2 : defaultBody
-- becomes: IfE cond1 body1 (IfE cond2 body2 defaultBody)
desugarGuards :: Span -> [(Loc CstExpr, Loc CstExpr)] -> Loc CstExpr -> D ExprI
desugarGuards _ [] defaultExpr = desugarExpr defaultExpr
desugarGuards sp ((cond, body) : rest) defaultExpr = do
  cond' <- desugarExpr cond
  body' <- desugarExpr body
  elseE <- desugarGuards sp rest defaultExpr
  freshExprSpan sp (IfE cond' body' elseE)

--------------------------------------------------------------------
-- Export desugaring
--------------------------------------------------------------------

desugarExport :: Span -> CstExport -> D ExprI
desugarExport _ (CstExportAll tok) = do
  i <- freshIdPos (locPos tok)
  return (ExprI i (ExpE ExportAll))
desugarExport sp (CstExportMany locs) = do
  items <- mapM (\tok -> do i <- freshIdPos (locPos tok); return (i, symVal' tok)) locs
  freshExprSpan sp (ExpE (ExportMany (Set.fromList items) []))

symVal' :: Located -> Symbol
symVal' (Located _ (TokLowerName n) _) = TermSymbol (EV n)
symVal' (Located _ (TokUpperName n) _) = TypeSymbol (TV n)
symVal' (Located _ (TokOperator n) _) = TermSymbol (EV n)
symVal' (Located _ TokMinus _) = TermSymbol (EV "-")
symVal' (Located _ TokStar _) = TermSymbol (EV "*")
symVal' (Located _ TokDot _) = TermSymbol (EV ".")
symVal' (Located _ TokLAngle _) = TermSymbol (EV "<")
symVal' (Located _ TokRAngle _) = TermSymbol (EV ">")
symVal' _ = TermSymbol (EV "?")

tokToEVar :: Located -> EVar
tokToEVar (Located _ (TokOperator n) _) = EV n
tokToEVar (Located _ TokMinus _) = EV "-"
tokToEVar (Located _ TokStar _) = EV "*"
tokToEVar (Located _ TokDot _) = EV "."
tokToEVar (Located _ TokLAngle _) = EV "<"
tokToEVar (Located _ TokRAngle _) = EV ">"
tokToEVar _ = EV "?"

--------------------------------------------------------------------
-- Type definition desugaring
--------------------------------------------------------------------

-- | True iff the alias body provides no information beyond a
-- self-reference, optionally wrapped in @?_@. See the call site in
-- @desugarTypeDef@ for the rationale on which shapes count as vacuous
-- and why @[X]@-guarded recursion does not.
isVacuousAlias :: TVar -> [Either (TVar, Kind) TypeU] -> TypeU -> Bool
isVacuousAlias v vs = go
  where
    paramTypes = map (either (VarU . fst) id) vs
    go (VarU v') = v == v'
    go (AppU (VarU v') ps) = v == v' && ps == paramTypes
    go (OptionalU t) = go t
    go _ = False

-- | Reject a `data` constructor whose name another `data` declaration in
-- this module has already taken.
--
-- Constructor names are globally unique, and that is what lets the
-- typechecker read `Red` and know it means `Color` without an annotation or
-- an ambiguity search. Nothing else enforces it: morloc deliberately allows
-- one term name to have several realizations, so the ordinary
-- duplicate-binding machinery treats two constructors named `A` as two
-- implementations of one term rather than as a clash.
--
-- Duplicates WITHIN one declaration are reported by 'desugarTypeDef' with a
-- message that names the type, so they are collapsed here first and only
-- cross-declaration collisions reach this check.
--
-- The rule is deliberately the strict direction: relaxing it later (scoped
-- or qualified constructors) is easy, and tightening it after code depends
-- on shadowing is not.
checkCtorUniqueness :: [Loc CstDecl] -> D ()
checkCtorUniqueness body =
  case firstRepeatedName (concatMap declCtors body) of
    Nothing -> return ()
    Just (name, pos) ->
      dfail pos $
        "Constructor '" ++ T.unpack name ++ "' is already declared by another \
        \`data` type; constructor names must be unique"
  where
    declCtors (Loc _ (CTypE (CstDataDef _ ctors _))) =
      dedupeByName [(name, locPos tok) | (_, tok, name, _) <- ctors]
    declCtors (Loc _ (CTypE (CstAlphabetDef _ syms _))) =
      dedupeByName [(name, locPos tok) | (_, tok, name, _) <- syms]
    declCtors _ = []
    dedupeByName = go Set.empty
      where
        go _ [] = []
        go seen (x@(n, _) : xs)
          | Set.member n seen = go seen xs
          | otherwise = x : go (Set.insert n seen) xs

-- | The Packable instance of a newtype with a representation: @unpack@
-- always (NEWT-7) and @pack@ when the declaration derives Packable
-- (NEWT-8), both representation casts.
derivedPackable :: Span -> TVar -> [Either (TVar, Kind) TypeU] -> TypeU -> Bool -> D [ExprI]
derivedPackable sp v vs t withPack = do
  unpackE <- castMethod "unpack" IntrNewtypeUnwrap
  packE <- if withPack then (: []) <$> castMethod "pack" IntrNewtypeWrap else return []
  inst <- freshExprSpan sp (IstE Derived (ClassName "Packable") [] [quantifyType t, quantifyType (declHead v vs)] (unpackE : packE))
  return [inst]
  where
    castMethod name intr = do
      x <- freshIrrefLamParam sp
      xRef <- freshExprSpan sp (VarE defaultValue x)
      cast <- freshExprSpan sp (IntrinsicE intr [xRef])
      lam <- freshExprSpan sp (LamE [x] cast)
      freshExprSpan sp (AssE (EV name) lam [])

-- | The type a declaration names, applied to its parameters.
declHead :: TVar -> [Either (TVar, Kind) TypeU] -> TypeU
declHead v vs = if null vs then VarU v else AppU (VarU v) (map (either (VarU . fst) id) vs)

-- | The instances a declaration's @deriving@ clause asks for (DERIV-1,
-- DERIV-2). @nullary@ says the declaration is a `data` whose constructors
-- take no arguments, the only kind that derives @TotalInto U8@.
derivedWireInstances :: Span -> Bool -> TVar -> [Either (TVar, Kind) TypeU] -> [(Located, Text, [TypeU])] -> D [ExprI]
derivedWireInstances sp nullary v vs ders = concat <$> mapM one ders
  where
    -- a class may be written under a namespace (`M.Show`); the instance
    -- keeps the written name, which name resolution checks
    one (tok, cls, args) = case (derivedClassBase cls, args) of
      ("TotalInto", [t])
        | t /= BT.u8U ->
            dfail (locPos tok) "'TotalInto' is derivable only into U8, written as U8"
        | not nullary ->
            dfail (locPos tok) $
              "'" ++ T.unpack (unTVar v)
                ++ "' cannot derive 'TotalInto U8': only a data type whose constructors take no arguments can"
        | otherwise -> instInto cls
      ("TotalInto", _) ->
        dfail (locPos tok) "'TotalInto' is derived with one type argument, as 'TotalInto U8'"
      (_, _ : _) ->
        dfail (locPos tok) $ "'" ++ T.unpack cls ++ "' is derived without type arguments; only 'TotalInto U8' takes one"
      ("Packable", []) -> return []
      (base, [])
        | Just methods <- derivedComparisons base -> inst cls [(m, wire w) | (m, w) <- methods]
      ("Show", []) -> inst1 cls "show" IntrShow
      ("Hashable", []) -> inst1 cls "hash" IntrHash
      _ -> notDerivable tok cls

    instInto cls = do
      p <- freshIrrefLamParam sp
      x <- freshExprSpan sp (VarE defaultValue p)
      lam <- freshExprSpan sp (IntrinsicE IntrWireByte [x]) >>= mkLam sp [p]
      ass <- freshExprSpan sp (AssE (EV "into") lam [])
      i <- freshExprSpan sp (IstE Derived (ClassName cls) [] [quantifyType (declHead v vs), BT.u8U] [ass])
      return [i]

    -- each use of a parameter is a node of its own
    wire (WireCall intr swap) x y = do
      args <- sequence (if swap then [y, x] else [x, y])
      freshExprSpan sp (IntrinsicE intr args)
    wire (WireNot w) x y = do
      c <- wire w x y
      t <- freshExprSpan sp (LogE True)
      e <- freshExprSpan sp (LogE False)
      freshExprSpan sp (IfE c e t)

    method2 (name, body) = do
      p1 <- freshIrrefLamParam sp
      p2 <- freshIrrefLamParam sp
      let x = freshExprSpan sp (VarE defaultValue p1)
          y = freshExprSpan sp (VarE defaultValue p2)
      lam <- body x y >>= mkLam sp [p1, p2]
      freshExprSpan sp (AssE (EV name) lam [])
    inst cls methods = do
      asses <- mapM method2 methods
      i <- freshExprSpan sp (IstE Derived (ClassName cls) [] [quantifyType (declHead v vs)] asses)
      return [i]
    inst1 cls name intr = do
      p <- freshIrrefLamParam sp
      x <- freshExprSpan sp (VarE defaultValue p)
      lam <- freshExprSpan sp (IntrinsicE intr [x]) >>= mkLam sp [p]
      ass <- freshExprSpan sp (AssE (EV name) lam [])
      i <- freshExprSpan sp (IstE Derived (ClassName cls) [] [quantifyType (declHead v vs)] [ass])
      return [i]

-- | A derived class's name without its namespace.
derivedClassBase :: Text -> Text
derivedClassBase = snd . T.breakOnEnd "."

-- | Whether a newtype's @deriving@ clause asks for @pack@. Packable is
-- derivable only when the representation determines every parameter
-- (NEWT-8): each occurs in it outside Nat arithmetic and type functions.
newtypeDerives :: TVar -> [Either (TVar, Kind) TypeU] -> TypeU -> [(Located, Text, [TypeU])] -> D Bool
newtypeDerives v vs t ders = or <$> mapM one ders
  where
    one (tok, cls, []) | derivedClassBase cls == "Packable" =
          case [p | Left (p, _) <- vs, not (Set.member p (determinedVars t))] of
            [] -> return True
            ps ->
              dfail (locPos tok) $
                "'" ++ T.unpack (unTVar v) ++ "' cannot derive Packable: its representation does not determine "
                  ++ intercalate ", " ["'" ++ T.unpack (unTVar p) ++ "'" | p <- ps]
    one _ = return False

-- | A label in a newtype's representation (DIM-9) sits on an integer
-- reached through tuple fields alone and names a Nat parameter, each at
-- most once.
checkHeaderLabels :: Pos -> TVar -> [Either (TVar, Kind) TypeU] -> TypeU -> D ()
checkHeaderLabels pos (TV n) vs t = do
  let hs = headerLabels t
      placed = [l | (l, _, _) <- hs]
  mapM_ (\l -> bad l "is not in a tuple field") [l | l <- labelsIn t, l `notElem` placed]
  mapM_ (\l -> bad l ("names no '(" ++ T.unpack (unTVar l) ++ " :: Nat)' parameter")) [l | l <- placed, l `notElem` natParams]
  mapM_ (\(l, _, _) -> bad l "is not on an integer type") [h | h@(_, _, x) <- hs, not (integral x)]
  mapM_ (\l -> bad l "labels more than one field") (take 1 [l | l : later <- tails placed, l `elem` later])
  where
    natParams = [p | Left (p, KindNat) <- vs]
    bad l msg = dfail pos ("in the representation of '" ++ T.unpack n ++ "': the label '" ++ T.unpack (unTVar l) ++ "@' " ++ msg)
    integral (VarU x) = x `elem` [BT.int, BT.i8, BT.i16, BT.i32, BT.i64, BT.uint, BT.u8, BT.u16, BT.u32, BT.u64]
    integral _ = False

notDerivable :: Located -> Text -> D a
notDerivable tok cls =
  dfail (locPos tok) ("cannot derive '" ++ T.unpack cls ++ "'; a declaration may derive Eq, Ord, Show and Hashable, and a newtype also Packable")

-- | The variables a type fixes when it is matched against a value's type:
-- those outside Nat arithmetic, label and type-function positions.
determinedVars :: TypeU -> Set.Set TVar
determinedVars (VarU w) = Set.singleton w
determinedVars (KVarU (w, _)) = Set.singleton w
determinedVars (AppU h ts) = Set.unions (map determinedVars (h : ts))
determinedVars (FunU ts r) = Set.unions (map determinedVars (r : ts))
determinedVars (NamU _ _ ps rs) = Set.unions (map determinedVars (ps <> map snd rs))
determinedVars (OptionalU x) = determinedVars x
determinedVars (EffectU _ x) = determinedVars x
determinedVars _ = Set.empty

desugarTypeDef :: Span -> CstTypeDef -> D [ExprI]
desugarTypeDef sp (CstTypeAlias maybeLangTok (v, vs) (t, isTerminal)) = do
  -- Reject vacuous aliases: bodies that are nothing but the alias's own
  -- self-reference, optionally wrapped in @?_@. The two motivating cases
  -- are @type X = X@ (pure identity, no fixed point beyond X itself) and
  -- @type X = ?X@ (collapses to nothing under the @?(?T) == ?T@
  -- idempotence: every inhabitant is @null@). The parametric forms
  -- @type Foo a = Foo a@ and @type Foo a = ?(Foo a)@ are the same family.
  -- This check happens here -- not in @checkForSelfRecursion@ -- because
  -- by the time we reach Restructure the parser has already lowered
  -- forward declarations (@type Foo@) to the same @VarU Foo@ body, so
  -- the two cases are no longer distinguishable. The list-guarded form
  -- @type X = [X]@ is intentionally accepted: its inhabitants are
  -- nested empty lists, which is a legitimate (if niche) shape.
  -- The vacuity check applies only to GENERAL aliases. In a per-language
  -- form the two sides live in different namespaces: the left is a morloc
  -- type name and the right is a native one, so `type Cpp => Foo = "Foo"`
  -- says "Foo is spelled Foo in C++" rather than "Foo is itself". Binding a
  -- morloc type to a same-named native type is both legal and common --
  -- `record Cpp => Ops = "Ops"` does it already, and only escapes this
  -- check by taking a different clause.
  when (maybeLangTok == Nothing && isVacuousAlias v vs t) $
    dfail (startPos sp) $
      "Type alias '" ++ T.unpack (unTVar v) ++
      "' has a vacuous body: it reduces to a self-reference with no payload"
  lang <- case maybeLangTok of
    Nothing -> return Nothing
    Just tok -> do
      l <- parseLang tok
      return (Just (l, isTerminal))
  docs <- lookupDocsAt (startPos sp)
  docVars <- if null docs then return defaultValue else docLinesD (startPos sp) docs
  rejectDeclDirectivesHere (startPos sp) "a type alias" docVars
  e <- freshExprSpan sp (TypE (ExprTypeE lang v vs t (ArgDocAlias docVars) TypedefAlias))
  return [e]
desugarTypeDef sp (CstNewtype (v, vs) t ders) = do
  when (isVacuousAlias v vs t) $
    dfail (startPos sp) $
      "Newtype '" ++ T.unpack (unTVar v) ++
      "' has a vacuous body: it reduces to a self-reference with no payload"
  docs <- lookupDocsAt (startPos sp)
  docVars <- if null docs then return defaultValue else docLinesD (startPos sp) docs
  rejectDeclDirectivesHere (startPos sp) "a newtype declaration" docVars
  rejectEncodingHere (startPos sp) "a newtype declaration" docVars
  checkHeaderLabels (startPos sp) v vs t
  e <- freshExprSpan sp (TypE (ExprTypeE Nothing v vs t (ArgDocAlias docVars) TypedefNewtype))
  withPack <- newtypeDerives v vs (unlabelU t) ders
  derived <- derivedPackable sp v vs (unlabelU t) withPack
  wire <- derivedWireInstances sp False v vs ders
  return (e : derived <> wire)
desugarTypeDef sp (CstTypeAliasForward (v, vs)) = do
  -- A bare @type Foo@ (no RHS) is a built-in primitive declaration:
  -- the type is recognised by the compiler, has its own per-language
  -- forms in the root-* modules, and is opaque to reduction. The
  -- self-referential body is a structural placeholder so the alias
  -- table still has a uniform shape.
  let t = if null vs then VarU v else AppU (VarU v) (map (either (VarU . fst) id) vs)
  docs <- lookupDocsAt (startPos sp)
  docVars <- if null docs then return defaultValue else docLinesD (startPos sp) docs
  rejectDeclDirectivesHere (startPos sp) "a primitive type declaration" docVars
  rejectEncodingHere (startPos sp) "a primitive type declaration" docVars
  e <- freshExprSpan sp (TypE (ExprTypeE Nothing v vs t (ArgDocAlias docVars) TypedefPrimitive))
  return [e]
desugarTypeDef sp (CstDataDef (v, vs) ctors ders) =
  desugarData sp v vs ctors ders (DataCtors [(name, args) | (_, _, name, args) <- ctors])
-- An alphabet's constructors are ordered by their symbols (SUM-8).
desugarTypeDef sp (CstAlphabetDef v syms ders) = do
  case firstRepeatedName [(T.pack (symbolLiteral b), locPos tok) | (_, tok, _, b) <- syms] of
    Just (sym, pos) ->
      dfail pos $ "Symbol " ++ T.unpack sym ++ " is declared twice in alphabet '" ++ T.unpack (unTVar v) ++ "'"
    Nothing -> return ()
  let sorted = DL.sortOn (\(_, _, _, b) -> b) syms
  desugarData sp v [] [(l, t, n, []) | (l, t, n, _) <- sorted] ders
    (DataAlphabet [(n, b) | (_, _, n, b) <- sorted])
desugarTypeDef sp (CstNamTypeWhere nt (v, vs) locEntries ders) = do
  mapM_ (\tok -> dfail (locPos tok) "only a newtype may derive Packable") [tok | (tok, c, _) <- ders, derivedClassBase c == "Packable"]
  wire <- derivedWireInstances sp False v vs ders
  -- A record / object / table declaration. These types are always
  -- nominal and own their per-language form; they behave structurally
  -- like newtypes (no typeclass inheritance, opaque to reduction). The
  -- general declaration goes into gscope as TypedefNewtype so it is
  -- exempt from Invariant 1 (a record may legally pair with a
  -- @record Cpp => Foo = "..."@ form). An explicit @type SpecialPerson
  -- = Person@ wrapped around a record is still TypedefAlias and would
  -- still trip Invariant 1 if also given a per-language form.
  doc <- namTypeDocs (startPos sp) locEntries
  let entries = [(k, ty) | (_, k, ty) <- locEntries]
      t = NamU nt v (map (either (VarU . fst) id) vs) entries
  e <- freshExprSpan sp (TypE (ExprTypeE Nothing v vs t doc TypedefNewtype))
  return (e : wire)
desugarTypeDef sp (CstNamTypeLegacy maybeLangTok nt (v, vs) (conName, isTerminal, conArgs) locEntries) = do
  -- Legacy form covers both general @record Foo = Constructor ...@
  -- (lang=Nothing, behaves like CstNamTypeWhere -> TypedefNewtype) and
  -- per-language @record Cpp => Foo = "struct"@ (lang=Just, feeds
  -- cscope; reduction relies on TypedefAlias + isTerminal=True to
  -- terminate at the native form, so we keep TypedefAlias there).
  (lang, conName') <- case maybeLangTok of
    Nothing -> return (Nothing, conName)
    Just tok -> do
      l <- parseLang tok
      -- An object's string names its class; `struct` is the one string
      -- that is a form, so it is read as a record's is.
      form <- if nt == NamObject && isTerminal && conName /= "struct"
        then return conName
        else recordForm (startPos sp) l v conName isTerminal
      maybe (return ()) (dfail (startPos sp) . T.unpack) (formSlotProblem l v vs conArgs form)
      return (Just (l, True), form)
  doc <- namTypeDocs (startPos sp) locEntries
  let entries = [(k, ty) | (_, k, ty) <- locEntries]
      con = if T.null conName' then v else TV conName'
      -- If the user supplied explicit args after the constructor string
      -- (e.g. `"container_t<$1>" a`, parallel to the type-alias
      -- concrete_rhs syntax), use those as the body's positional args.
      -- Otherwise, default to the LHS params, which covers the common
      -- case where the macro indices map directly to the declared
      -- parameter order.
      bodyTs = if null conArgs
                 then map (either (VarU . fst) id) vs
                 else conArgs
      t = NamU nt con bodyTs entries
      kind = case maybeLangTok of
        Nothing -> TypedefNewtype  -- general record decl
        Just _  -> TypedefAlias     -- per-language native form (cscope)
  e <- freshExprSpan sp (TypE (ExprTypeE lang v vs t doc kind))
  return [e]

--------------------------------------------------------------------
-- Class/instance desugaring
--------------------------------------------------------------------

-- | A symbol as a character literal would write it.
symbolLiteral :: Word8 -> String
symbolLiteral b
  | b >= 0x21 && b <= 0x7e && b /= 0x27 && b /= 0x5c = ['\'', toEnum (fromIntegral b), '\'']
  | otherwise = "'\\x" ++ (if b < 16 then "0" else "") ++ showHex b "'"

desugarData
  :: Span
  -> TVar
  -> [Either (TVar, Kind) TypeU]
  -> [(Located, Located, Text, [TypeU])]
  -> [(Located, Text, [TypeU])]
  -> DataBody
  -> D [ExprI]
desugarData sp v vs ctors ders dataDecl = do
  mapM_ (\tok -> dfail (locPos tok) "only a newtype may derive Packable") [tok | (tok, c, _) <- ders, derivedClassBase c == "Packable"]
  wire <- derivedWireInstances sp (all (\(_, _, _, fs) -> null fs) ctors) v vs ders
  -- A `data` declaration: a closed set of named alternatives.
  --
  -- An ordinary type's wire tag is the ordinal, so its declaration order is
  -- part of the wire contract; an alphabet's tag is the symbol, and its
  -- constructors arrive here in byte order (SUM-8).
  case firstRepeatedName [ (name, locPos tok) | (_, tok, name, _) <- ctors ] of
    Just (name, pos) ->
      dfail pos $
        "Constructor '" ++ T.unpack name ++ "' is declared twice in type '"
          ++ T.unpack (unTVar v) ++ "'"
    Nothing -> return ()
  -- The command line matches a constructor without regard to case, so two
  -- constructors that differ only in case could not be told apart there.
  -- Nobody writes that shape on purpose; rejecting it is what lets the
  -- matching be total.
  case firstRepeatedName [ (T.toLower name, locPos tok) | (_, tok, name, _) <- ctors ] of
    Just (_, pos) ->
      dfail pos $
        "Type '" ++ T.unpack (unTVar v) ++ "' has two constructors that differ"
          ++ " only in case; a constructor is matched without regard to case on"
          ++ " the command line, so they could not be told apart"
    Nothing -> return ()
  -- The tag is one byte in both wire forms.
  when (length ctors > 256) $
    dfail (startPos sp) $
      "Type '" ++ T.unpack (unTVar v) ++ "' has " ++ show (length ctors)
        ++ " constructors; the limit is 256, so that a tag fits in one byte"
  doc <- dataTypeDocs (startPos sp) ctors
  -- The constructor table lives in the scope body, in the form 'dataBody'
  -- reads back. Reduction stops at the nominal boundary, so this is
  -- carried rather than expanded.
  let entries = [ (name, args) | (_, _, name, args) <- ctors ]
      body = case dataDecl of
        DataCtors cs -> LitU (LList [ LitU (LList (LitU (LStr n) : args)) | (n, args) <- cs ])
        DataAlphabet ss -> LitU (LSet [ LitU (LList [LitU (LNat (fromIntegral b)), LitU (LStr n)]) | (n, b) <- ss ])
      -- The result type a constructor builds: the type applied to its own
      -- parameters, so `Some :: a -> Opt a` rather than `a -> Opt`.
      resultT = case vs of
        [] -> VarU v
        _ -> AppU (VarU v) (map (either (VarU . fst) id) vs)
  typeDecl <- freshExprSpan sp (TypE (ExprTypeE Nothing v vs body doc TypedefEnum))
  -- Each constructor becomes an ordinary top-level term. Making them real
  -- bindings is what gives uniqueness its teeth: a name already bound
  -- collides through the existing duplicate-binding check.
  ctorDecls <- concatMapM (mkCtor sp v resultT) (indexed entries)
  return (typeDecl : ctorDecls <> wire)
  where
    -- A constructor that takes arguments is a FUNCTION into its type, so it
    -- is bound to a lambda that builds the value; one that takes none is
    -- bound to the value itself.
    mkCtor :: Span -> TVar -> TypeU -> (Int, (Text, [TypeU])) -> D [ExprI]
    mkCtor sp' tv resultT (ordinal, (name, argTs)) = do
      let sigT = if null argTs then resultT else FunU argTs resultT
          et = EType (quantifyType sigT) Set.empty
                 (ArgDocSig defaultValue (map (const defaultValue) argTs) defaultValue)
                 Map.empty
      sig <- freshExprSpan sp' (SigE (Signature (EV name) Nothing et))
      params <- mapM (const (freshIrrefLamParam sp')) argTs
      argRefs <- mapM (\p -> freshExprSpan sp' (VarE defaultValue p)) params
      built <- freshExprSpan sp' (ConE tv name ordinal argRefs)
      body <- if null params
                then return built
                else freshExprSpan sp' (LamE params built)
      ass <- freshExprSpan sp' (AssE (EV name) body [])
      return [sig, ass]


desugarClassHead :: CstClassHead -> D ([Constraint], ClassName, [TVar])
desugarClassHead (CCHSimple t) = do
  (cn, vs) <- extractClassDef t
  return ([], cn, vs)
desugarClassHead (CCHConstrained constraintType headType) = do
  cs <- extractConstraints constraintType
  (cn, vs) <- extractClassDef headType
  return (cs, cn, vs)
desugarClassHead (CCHMultiConstrained cs headType) = do
  (cn, vs) <- extractClassDef headType
  return (cs, cn, vs)

desugarSigItem :: CstSigItem -> D Signature
desugarSigItem (CstSigItem pos name sigType) = do
  docs <- lookupDocsAt pos
  cmdDoc <- docLinesD pos docs
  (cs, argDocs, t) <- desugarSigType pos sigType
  mapM_ (rejectDeclDirectivesHere pos "a class method signature") argDocs
  rejectEncodingHere pos "a class method signature" cmdDoc
  mapM_ (rejectEncodingHere pos "a class method signature") argDocs
  let wrappedT = quantifyType t
      (labels, wrappedT') = extractLabels wrappedT
      doc = ArgDocSig cmdDoc (init argDocs) (last argDocs)
      et = EType wrappedT' (Set.fromList cs) doc labels
  return (Signature name Nothing et)

--------------------------------------------------------------------
-- Source desugaring
--------------------------------------------------------------------

-- | A sourced item. An item of a `source` list, and a backtick-quoted item,
-- names its foreign function in the item itself, so `@name` may not rename
-- it.
mkSource :: Span -> Lang -> Maybe Path -> Bool -> CstSrcItem -> D ExprI
mkSource sp lang path isList item = do
  (docPos, docLines') <- lookupItemDocs (srcItemLeadPos item) (srcItemPos item)
  let name = srcItemName item
      baseSrc =
        Source
          { srcName = SrcName name
          , srcLang = lang
          , srcPath = path
          , srcAlias = EV (fromMaybe name (srcItemAlias item))
          , srcLabel = Nothing
          , srcRsize = []
          , srcNote = []
          , srcInline = srcItemInline item
          , srcOperator = False
          , srcBacktick = srcItemBacktick item
          }
  src <- applySourceDocsD docPos docLines' baseSrc
  let foreignName = unSrcName (srcName src)
  when ((isList || srcItemBacktick item) && foreignName /= name) $
    dfail docPos . T.unpack $
      "`@name` cannot rename the foreign function '" <> name
        <> "': an item of a `source` list, or a backtick-quoted item, already names it"
  -- whether a call is infix is decided by Treeify `checkSources`
  freshExprSpan sp (SrcE src)

--------------------------------------------------------------------
-- Program entry point
--------------------------------------------------------------------

-- | The declarations of one module, with or without a `module` header.
desugarModuleBody :: [Loc CstDecl] -> D [ExprI]
desugarModuleBody body = do
  State.modify $ \s -> s
    { dsNamespaces = Set.fromList
        [ unEVar ns | Loc _ (CImpE (Import _ _ _ (Just ns))) <- body ]
    }
  bodyExprs <- concatMapM desugarTopLevel body
  checkCtorUniqueness body
  return bodyExprs

{- | Desugar a list of CST nodes into ExprI nodes.
Handles implicit main wrapping for bare declarations.
-}
desugarProgram :: Bool -> [Loc CstDecl] -> D [ExprI]
desugarProgram isImplicitMain cstNodes = do
  exprIs' <- if isImplicitMain
               then desugarModuleBody cstNodes >>= mkImplicitMain
               else concatMapM desugarTopLevel cstNodes
  warnUnreadDocs
  -- Terminal-action synthesis and @collect expansion run later, in
  -- 'Morloc.Frontend.TerminalActions'.
  return exprIs'

--------------------------------------------------------------------
-- Terminal-action synthesis (`--' @with` docstring atom)
--
-- For each Signature `foo :: ... -> <E>? T` whose docstring preamble
-- carries `--' @with <flag>=<term>` atoms, synthesize an internal
-- top-level binding `mlcp_foo_<long> = \x .. -> <term> (foo x ..)`
-- (or a do-block if `foo` is effectful) and add it to the module's
-- export list. Downstream typechecking, effect merging, and pool
-- codegen handle the composed binding as an ordinary export.
--------------------------------------------------------------------

-- | Synthesize `--' @with` terminal-action commands for one module, given
-- every term signature visible to it.
injectTerminalActionsWithSigs :: Scope -> Map.Map EVar TypeU -> ExprI -> D ExprI
injectTerminalActionsWithSigs scope visibleSigs (ExprI i (ModE mv body)) = do
  rejectReservedMlcpPrefix body
  validateStreamCommands visibleSigs body
  recordStreamElems visibleSigs body
  body' <- expandWithBindings scope visibleSigs body >>= expandParseEntries scope visibleSigs
  return (ExprI i (ModE mv body'))
injectTerminalActionsWithSigs _ _ e = return e

-- | The stdout-source rules (STRM-4, STRM-7, STRM-8), checked on the
-- user's own code before any synthesis, with every visible signature.
validateStreamCommands :: Map.Map EVar TypeU -> [ExprI] -> D ()
validateStreamCommands visibleSigs body = do
  mapM_ checkNames body
  mapM_ checkBracketClose body
  mapM_ checkTypeDecl body
  mapM_ checkTopSig [ (e, v, etype et) | e@(ExprI _ (SigE (Signature v _ et))) <- body ]
  mapM_ checkDefinition [ e | e@(ExprI _ (AssE _ _ _)) <- body ]
  mapM_ checkNestedSigs body
  mapM_ checkHandlers (collectWithSpecs body)
  where
    commands = Map.keysSet (Map.filter returnsCollect visibleSigs)
    sourced = Set.fromList [ srcAlias src | ExprI _ (SrcE src) <- body ]

    failAt e msg = do
      sp <- posOfExprI e
      dfail (startPos sp) msg

    checkTopSig (e, v, t)
      | returnsCollect t = do
          let (args, _) = uncurryU t
          when (any mentionsCollect args) $
            failAt e ("`" <> T.unpack (unEVar v) <> "` takes a `Collect` argument; `Collect` is only a command's result")
          case collectElem t of
            Just a | not (isConcreteType a) ->
              failAt e ("`" <> T.unpack (unEVar v) <> "` streams a generic element type; give `Collect` a concrete type")
            _ -> return ()
          when (Set.member v sourced) $ failAt e
            ("`" <> T.unpack (unEVar v) <> "` is sourced but returns `Collect`;"
             <> " only a morloc command whose body ends in `@collect` or `@stdout` returns `Collect`")
      | mentionsCollect t =
          failAt e ("`" <> T.unpack (unEVar v) <> "` mentions `Collect` other than as its result")
      | otherwise = return ()

    checkDefinition e@(ExprI _ (AssE v _ _))
      | Set.member v commands = unless (directSource e) (failAt e (oneSourceMsg v))
      | containsSource e = failAt e $ case Map.lookup v visibleSigs of
          Nothing -> "`" <> T.unpack (unEVar v) <> "` uses `@collect` or `@stdout` but has no signature;"
                     <> " declare it to return `<IO> (Collect T)`"
          Just _ -> "`@collect` and `@stdout` may only end the body of a command whose signature returns `Collect`;"
                    <> " `" <> T.unpack (unEVar v) <> "` does not. Pass the producer or the handle to a helper instead."
                    <> " `@stdout` takes the function that writes to it: `@stdout (\\o -> ...)`"
      | otherwise = return ()
    checkDefinition _ = return ()

    oneSourceMsg v =
      "every path through `" <> T.unpack (unEVar v) <> "` must end in exactly one `@collect` or `@stdout`,"
      <> " in tail position, or in `@throw`. To stream several producers, call them on one sink inside"
      <> " a single `@collect`"

    -- Signatures below the top level, and class methods, may not mention Collect.
    checkNestedSigs (ExprI _ (AssE _ b ws)) = mapM_ checkLocal (b : ws)
    checkNestedSigs e@(ExprI _ (IstE _ _ _ _ xs))
      | any containsSource xs =
          failAt e "an instance method may not use `@collect` or `@stdout`; only a command returning `Collect` does"
      | otherwise = mapM_ checkLocal xs
    checkNestedSigs e@(ExprI _ (ClsE (Typeclass _ _ _ sigs)))
      | any (\(Signature _ _ et) -> mentionsCollect (etype et)) sigs =
          failAt e "a class method may not return or take `Collect`"
    checkNestedSigs _ = return ()
    checkLocal e@(ExprI _ (SigE (Signature v _ et)))
      | mentionsCollect (etype et) =
          failAt e ("the local `" <> T.unpack (unEVar v) <> "` mentions `Collect`; only a top-level command returns it")
    checkLocal (ExprI _ x) = mapM_ checkLocal (subExprs x)

    -- An alias of Collect would hide it from every rule here, which read
    -- types as written.
    checkTypeDecl e@(ExprI _ (TypE td))
      | mentionsCollect (exprTypeType td) =
          failAt e ("the type `" <> T.unpack (unTVar (exprTypeName td)) <> "` mentions `Collect`;"
                    <> " `Collect` is only written as a command's result")
    checkTypeDecl _ = return ()

    checkHandlers (sigE, _, ws) =
      mapM_ (\h -> when (Set.member h commands) $
                failAt sigE ("the output action handler `" <> T.unpack (unEVar h) <> "` returns `Collect`;"
                             <> " a handler returns a value"))
            (concatMap handlerTerms ws)
    handlerTerms w = wsTerm w : maybe [] (\f -> [fsStep f, fsInit f, fsCombine f]) (wsFold w)

    checkNames e@(ExprI _ (VarE _ v))
      | Set.member v commands =
          failAt e ("`" <> T.unpack (unEVar v) <> "` returns `Collect`, so it is a command and cannot be called from"
                    <> " morloc code; share its producer instead")
    checkNames (ExprI _ x) = mapM_ checkNames (subExprs x)

    checkBracketClose (ExprI _ x) = do
      case x of
        IntrinsicE IntrStdoutBracket [f] | Just (o, b) <- bracketLambda f ->
          mapM_ (\c -> failAt c "the handle of `@stdout` is closed when its body returns; remove this `@close`")
                (take 1 (closesOf o b))
        _ -> return ()
      mapM_ checkBracketClose (subExprs x)
    bracketLambda (ExprI _ (ParenE f)) = bracketLambda f
    bracketLambda (ExprI _ (LamE [o] b)) = Just (o, b)
    bracketLambda _ = Nothing
    closesOf o c@(ExprI _ (IntrinsicE IntrClose [ExprI _ (VarE _ o')])) | o' == o = [c]
    closesOf o (ExprI _ x) = concatMap (closesOf o) (subExprs x)


-- | Whether a type's result, after its arguments and effects, is @Collect a@.
returnsCollect :: TypeU -> Bool
returnsCollect = isJust . collectElem

-- | The element type of a @Collect a@ result.
collectElem :: TypeU -> Maybe TypeU
collectElem t = case valueTypeOf t of
  AppU (VarU v) [a] | v == BT.collectVar -> Just a
  _ -> Nothing

mentionsCollect :: TypeU -> Bool
mentionsCollect (VarU v) = v == BT.collectVar
mentionsCollect t = any mentionsCollect (typeUParts t)

-- | Whether an expression is a stdout source: @collect or @stdout.
isStdoutSource :: Expr -> Bool
isStdoutSource (IntrinsicE IntrStdoutBracket _) = True
isStdoutSource e = isCollectNode e

-- | Whether any stdout source is reachable.
containsSource :: ExprI -> Bool
containsSource = containsBy isStdoutSource

-- | 'directCollect' for any stdout source: a definition whose every path
-- ends in exactly one source in tail position (STRM-4).
directSource :: ExprI -> Bool
directSource = directBy isStdoutSource

-- | Add to the companions synthesized for a command.
recordCompanions :: (EVar, [CompanionRole]) -> D ()
recordCompanions (parent, roles) = State.modify $ \st -> st
  { dsCompanions = Map.insertWith (flip (<>)) parent roles (dsCompanions st) }

-- | Reject any user-declared top-level identifier whose name starts
-- with the reserved `mlcp_` prefix. That prefix is compiler-owned
-- (see 'mangleTerminalName'): 'Frontend/Desugar.synthWithBinding'
-- synthesizes `mlcp_<parent>_<long>` internal commands from
-- @--' @with@ atoms, and 'CodeGenerator/Nexus.isInternalTerminalName'
-- flips a manifest entry to `internal: true` on that prefix alone.
-- Allowing user code to shadow the prefix would let a user-declared
-- term silently disappear from the CLI-visible surface (marked
-- internal in the manifest) or collide with a future synthesized
-- name.
--
-- The check runs before 'expandWithBindings' so the diagnostic
-- caret lands on the user's own SigE/AssE, not on a subsequent
-- synthesized entry.
rejectReservedMlcpPrefix :: [ExprI] -> D ()
rejectReservedMlcpPrefix body =
  case [ (spanI, ev, p) | (spanI, ev) <- binders, p <- ["mlcp_", parseEntryPrefix, replayEntryPrefix], p `T.isPrefixOf` unEVar ev ] of
    ((spanI, ev, p) : _) -> do
      sp <- posOfExprI spanI
      dfail (startPos sp) . T.unpack $
        "identifier `" <> unEVar ev
        <> "` uses the reserved `" <> p <> "` prefix. The prefixes `mlcp_`, "
        <> "`mlcq_` and `mlcr_` are compiler-owned -- they name the internal "
        <> "entry points synthesized from `@with`, `@render` and `@parse` "
        <> "docstring atoms. Rename the identifier so it does not start with "
        <> "any of them."
    [] -> return ()
  where
    binders :: [(ExprI, EVar)]
    binders = concatMap pick body

    pick :: ExprI -> [(ExprI, EVar)]
    pick e@(ExprI _ (SigE (Signature n _ _))) = [(e, n)]
    pick e@(ExprI _ (AssE n _ _)) = [(e, n)]
    pick e@(ExprI _ (SrcE src)) = [(e, srcAlias src)]
    pick _ = []

-- | Record the batch type of every streaming command in the module.
--
-- Runs over the whole module body rather than only over commands
-- carrying a `--' @with` directive, because a bare `@collect` command
-- with no output actions still writes a stream to standard output and
-- still has to be able to say what it writes. Commands whose producer
-- has no reachable signature are simply absent from the map.
recordStreamElems :: Map.Map EVar TypeU -> [ExprI] -> D ()
recordStreamElems visibleSigs body = do
  let found = Map.fromList
        [ (n, BT.listU a)
        | ExprI _ (AssE n _ _) <- body
        , Just a <- [collectElem =<< Map.lookup n visibleSigs]
        ]
  State.modify $ \st ->
    st { dsStreamElems = Map.union found (dsStreamElems st) }

expandWithBindings :: Scope -> Map.Map EVar TypeU -> [ExprI] -> D [ExprI]
expandWithBindings scope visibleSigs body =
  case collectWithSpecs body of
    [] -> return body
    specs -> do
      let plan =
            [ (parent, w, mangle parent (wsLong w), sigExprI)
            | (sigExprI, parent, ws) <- specs
            , w <- ws
            , mangle <- [mangleTerminalName, mangleReplayName]
            ]
      checkMangledCollisions body plan
      -- name -> its AssE node, so the synthesis can inspect/rewrite the
      -- parent body (needed for @collect streaming commands)
      let assMap = Map.fromList [ (n, e) | e@(ExprI _ (AssE n _ _)) <- body ]
      synthesized <- concat <$> mapM (emitFor scope assMap visibleSigs) specs
      let mangleds = [ n | ExprI _ (AssE n _ _) <- synthesized ]
          made = Set.fromList mangleds
      mapM_ recordCompanions
        [ (parent, filter ((`Set.member` made) . companionName parent) roles)
        | (_, parent, ws) <- specs
        , let roles = concat [[RoleAction (wsLong w), RoleReplay (wsLong w)] | w <- ws]
        ]
      body' <- mapM (addToExport mangleds) body
      return (body' ++ synthesized)

-- | Reject synthesized-name collisions before any AssE is emitted.
-- Two conditions:
--   1. Two `@with` declarations produce the same mangled name (e.g.
--      `foo_bar` + `--baz` collides with `foo` + `--bar-baz` after
--      hyphen -> underscore normalization).
--   2. A synthesized name matches an existing top-level user
--      identifier in the same module (any SigE or AssE binder).
-- Either would corrupt the module scope; fail with a caret on the
-- offending `--' @with` line's own signature so the user can locate it.
checkMangledCollisions ::
  [ExprI] ->
  [(EVar, WithSpec, EVar, ExprI)] ->
  D ()
checkMangledCollisions body plan = do
  case firstDuplicateBy (\(_, _, m, _) -> m) plan of
    Just ((parentA, specA, mangled, _), (parentB, specB, _, sigB)) -> do
      sp <- posOfExprI sigB
      dfail (startPos sp) . T.unpack $
        "two `--' @with` declarations produce the same synthesized "
        <> "internal name `" <> unEVar mangled <> "`: "
        <> unEVar parentA <> " " <> renderWithSpec specA
        <> " and " <> unEVar parentB <> " " <> renderWithSpec specB
        <> ". Rename one of the long flags so the mangled names differ."
    Nothing -> return ()
  let userNames = collectTopLevelBinders body
  case find (\(_, _, m, _) -> Set.member m userNames) plan of
    Just (parent, spec, mangled, sigI) -> do
      sp <- posOfExprI sigI
      dfail (startPos sp) . T.unpack $
        "synthesized internal name `" <> unEVar mangled
        <> "` (from " <> unEVar parent <> " " <> renderWithSpec spec
        <> ") collides with an existing top-level identifier in this "
        <> "module. Rename the long flag or the existing identifier."
    Nothing -> return ()

collectTopLevelBinders :: [ExprI] -> Set.Set EVar
collectTopLevelBinders = foldr pick Set.empty
  where
    pick (ExprI _ (SigE (Signature n _ _))) acc = Set.insert n acc
    pick (ExprI _ (AssE n _ _)) acc = Set.insert n acc
    pick _ acc = acc

-- | Return the first pair of entries that agree under the projection,
-- or Nothing if all projected keys are unique.
firstDuplicateBy :: Ord k => (a -> k) -> [a] -> Maybe (a, a)
firstDuplicateBy proj = go Map.empty
  where
    go _ [] = Nothing
    go seen (x : xs) =
      let k = proj x
       in case Map.lookup k seen of
            Just prior -> Just (prior, x)
            Nothing -> go (Map.insert k x seen) xs


collectWithSpecs :: [ExprI] -> [(ExprI, EVar, [WithSpec])]
collectWithSpecs = foldr pick []
  where
    pick e@(ExprI _ (SigE (Signature name _ et))) rest =
      case edocs et of
        ArgDocSig cmdDoc _ _ ->
          case docWith cmdDoc of
            [] -> rest
            ws -> (e, name, ws) : rest
        _ -> rest
    pick _ rest = rest

emitFor :: Scope -> Map.Map EVar ExprI -> Map.Map EVar TypeU -> (ExprI, EVar, [WithSpec]) -> D [ExprI]
emitFor scope assMap sigMap (sigExprI, parentName, specs) = do
  sp <- posOfExprI sigExprI
  pt <- maybe (dfail (startPos sp) "internal: a `@with` parent has no visible signature") return
          (Map.lookup parentName sigMap)
  let arity = sigArity pt
      isEff = returnIsEffectful pt
      mAss = Map.lookup parentName assMap
      mElem = collectElem pt
  mapM_ (validateWithSpec sp parentName arity (isJust mElem)) specs
  case (mAss, mElem) of
    (Just assI, Just elemT) -> do
      -- Streaming command (STRM-7). An action applies to everything the
      -- command streams, so it runs on a fresh run of the command when its
      -- every path ends in a @collect, whose sink the action is composed
      -- into ('directCollect'); otherwise (a @stdout body) it runs on the
      -- staged stream.
      directs <- if directCollect assI
        then mapM (synthStreamingBinding sp parentName assI sigMap (BT.listU elemT)) specs
        else return []
      mapM_ (\w -> recordPlan w (Replayed (collectKind w))) specs
      replays <- mapM (synthCollectReplay sp parentName pt (BT.listU elemT) elemT sigMap) specs
      return (directs ++ replays)
    _ -> do
      directs <- mapM (synthWithBinding sp parentName arity isEff) specs
      let valueT = valueTypeOf pt
      if isStageableType scope valueT
        then do
          mapM_ (\w -> recordPlan w (Replayed KindValue)) specs
          replays <- mapM (synthValueReplay sp parentName pt valueT) specs
          return (directs ++ replays)
        else do
          mapM_ (\w -> recordPlan w (NotReplayed KindValue unstageableValueReason)) specs
          return directs
  where
    recordPlan :: WithSpec -> ReplayPlan -> D ()
    recordPlan w plan = State.modify $ \st -> st
      { dsReplayPlans = Map.insert (parentName, wsLong w) plan (dsReplayPlans st) }
    collectKind w
      | isJust (wsFold w) = KindFold
      | wsStream w = KindStream
      | otherwise = KindGather
    unstageableValueReason =
      "its command returns a value that cannot be saved to a file (it holds a function or a stream handle)"

-- | The value a command produces, after all its arguments and effects.
valueTypeOf :: TypeU -> TypeU
valueTypeOf = peel . snd . uncurryU . peel
  where
    peel (ForallU _ t) = peel t
    peel (EffectU _ t) = peel t
    peel t = t

-- | Whether a value can be staged to a file and read back by another
-- process: no functions, suspensions or handles anywhere in it, including
-- inside the types it names.
isStageableType :: Scope -> TypeU -> Bool
isStageableType scope = not . anyPartOf scope unstageable
  where
    unstageable t = case t of
      FunU _ _ -> True
      EffectU _ _ -> True
      VarU v -> v `elem` [BT.ifileVar, BT.istreamVar, BT.ostreamVar, BT.collectVar]
      _ -> False

-- | Whether a part of a type satisfies a test, looking through the
-- definitions the scope holds for every type name it reaches (aliases,
-- newtypes, records). A name's arguments and its definition are both
-- searched, so the answer does not depend on substitution.
anyPartOf :: Scope -> (TypeU -> Bool) -> TypeU -> Bool
anyPartOf scope p t0 = go Set.empty [t0]
  where
    go _ [] = False
    go seen (t : rest)
      | p t = True
      | otherwise = case t of
          VarU v
            | Set.member v seen -> go seen rest
            | otherwise -> go (Set.insert v seen)
                ([b | (_, b, _, _, _) <- Map.findWithDefault [] v scope] <> rest)
          AppU h ts -> go seen (h : ts <> rest)
          _ -> go seen (typeUChildren t <> rest)

-- | True iff every @collect of a streaming definition is in tail position
-- of the body and every way the body can end is one of them, so each run
-- streams from exactly one @collect and its value is the command's value.
-- Composing an action into every sink then applies it to everything the
-- command streams, exactly once. Tail positions are the body under its
-- leading lambdas, a let or do body, the body of an immediately applied
-- lambda, and both branches of an if (a match lowers to nested ifs).
directCollect :: ExprI -> Bool
directCollect = directBy isCollectNode

isCollectNode :: Expr -> Bool
isCollectNode (IntrinsicE IntrCollect _) = True
isCollectNode _ = False

-- | Whether a definition's every path ends in exactly one site, as judged
-- by @isSite@, in tail position.
directBy :: (Expr -> Bool) -> ExprI -> Bool
directBy isSite (ExprI _ (AssE _ body wheres)) =
  not (any (containsBy isSite) wheres) && and (sitesBy isSite True b) && endsInBy isSite b
  where
    b = stripSpine body
    stripSpine (ExprI _ (LamE _ x)) = stripSpine x
    stripSpine e = e
directBy _ _ = False

containsBy :: (Expr -> Bool) -> ExprI -> Bool
containsBy isSite (ExprI _ e) = isSite e || any (containsBy isSite) (subExprs e)

-- | Whether every way out of an expression ends in a site, or abandons
-- the run with @throw (which streams nothing on any path).
endsInBy :: (Expr -> Bool) -> ExprI -> Bool
endsInBy isSite (ExprI _ e) = case e of
  _ | isSite e -> True
  IntrinsicE i _ | isThrowIntrinsic i -> True
  AppE (ExprI _ (IntrinsicE i _)) _ | isThrowIntrinsic i -> True
  LetE _ b -> endsInBy isSite b
  DoBlockE b -> endsInBy isSite b
  EvalE b -> endsInBy isSite b
  ParenE b -> endsInBy isSite b
  AnnE b _ -> endsInBy isSite b
  AppE f _ | Just b <- appliedLambdaBody f -> endsInBy isSite b
  IfE _ t f -> endsInBy isSite t && endsInBy isSite f
  _ -> False

-- | One flag per site in an expression: whether it is in tail position,
-- given whether the expression itself is.
sitesBy :: (Expr -> Bool) -> Bool -> ExprI -> [Bool]
sitesBy isSite d (ExprI _ e) = case e of
  IntrinsicE _ as | isSite e -> d : concatMap (sitesBy isSite False) as
  LetE bs b -> concatMap (sitesBy isSite False . snd) bs ++ sitesBy isSite d b
  DoBlockE b -> sitesBy isSite d b
  EvalE b -> sitesBy isSite d b
  ParenE b -> sitesBy isSite d b
  AnnE b _ -> sitesBy isSite d b
  AppE f xs | Just b <- appliedLambdaBody f ->
    sitesBy isSite d b ++ concatMap (sitesBy isSite False) xs
  IfE c t f -> sitesBy isSite False c ++ sitesBy isSite d t ++ sitesBy isSite d f
  _ -> concatMap (sitesBy isSite False) (subExprs e)

-- | The body of the function in an application, when it is a lambda.
appliedLambdaBody :: ExprI -> Maybe ExprI
appliedLambdaBody (ExprI _ (LamE _ b)) = Just b
appliedLambdaBody (ExprI _ (ParenE f)) = appliedLambdaBody f
appliedLambdaBody _ = Nothing

-- | The immediate subexpressions of an expression.
subExprs :: Expr -> [ExprI]
subExprs e = case e of
  ModE _ xs -> xs
  AssE _ b ws -> b : ws
  IstE _ _ _ _ b -> b
  LstE es -> es
  TupE es -> es
  NamE kes -> map snd kes
  AppE f xs -> f : xs
  LamE _ b -> [b]
  AnnE b _ -> [b]
  LetE bs b -> map snd bs ++ [b]
  IfE c t f -> [c, t, f]
  DoBlockE b -> [b]
  EvalE b -> [b]
  IntrinsicE _ es -> es
  ConE _ _ _ es -> es
  ParenE b -> [b]
  BopE l _ _ r -> [l, r]
  _ -> []

-- | The replay entry of an action on a streaming command. The command's
-- staged output is an ordinary stream file whose frames are its batches.
-- A gathering action reads it whole, as the list or as an @IFile@; a
-- per-batch or folding action replays it frame by frame.
synthCollectReplay ::
  Span -> EVar -> TypeU -> TypeU -> TypeU -> Map.Map EVar TypeU -> WithSpec -> D ExprI
synthCollectReplay sp parentName pt batchT elemT sigMap spec
  | wsStream spec || isJust (wsFold spec) =
      synthStreamingReplay sp parentName pt batchT elemT sigMap spec
  | otherwise =
      let useIFile = maybe False (payloadParamIsIFile (wsArgs spec)) (Map.lookup (wsTerm spec) sigMap)
          inputT = if useIFile then AppU (VarU BT.ifileVar) [batchT] else batchT
      in synthValueReplay sp parentName pt inputT spec

-- | The parent argument positions a handler refers to with `$N`, ascending.
referencedPositions :: [ArgSource] -> [Int]
referencedPositions srcs = Set.toList (Set.fromList [n | ArgPos n <- srcs])

-- | Synthesize the replay entry that applies the handler once to the
-- command's whole staged output, given as a value of @inputT@. It takes the
-- parent arguments the handler refers to, then the output.
--
-- > mlcr_<parent>_<long> = \x_i .. v -> handler <args> v
synthValueReplay :: Span -> EVar -> TypeU -> TypeU -> WithSpec -> D ExprI
synthValueReplay sp parentName pt inputT WithSpec{wsLong = long, wsTerm = tTerm, wsArgs = argSrcs} = do
  let lamVars = replayParams pt
      v = EV "mlcr_v"
  vRef <- freshExprSpan sp (VarE defaultValue v)
  handlerArgs <- buildHandlerArgs sp lamVars vRef argSrcs
  tRef <- freshExprSpan sp (VarE defaultValue tTerm)
  body <- freshExprSpan sp (AppE tRef handlerArgs)
  finishReplay sp parentName pt long argSrcs lamVars (v, inputT) body

-- | Synthesize the replay entry of a per-batch or folding action on a
-- streaming command: the action's usual @collect composition, with a
-- producer that replays the staged stream. Each frame of the staged stream
-- is one batch, so the handler sees the producer's batch boundaries.
--
-- > mlcr_<parent>_<long> = \x_i .. s -> <wrap> (@collect (\k -> @replay s k))
synthStreamingReplay ::
  Span -> EVar -> TypeU -> TypeU -> TypeU -> Map.Map EVar TypeU -> WithSpec -> D ExprI
synthStreamingReplay sp parentName pt batchT elemT sigMap
  WithSpec { wsLong = long
           , wsTerm = tTerm
           , wsRender = render
           , wsArgs = argSrcs
           , wsFold = mFold
           } = do
  let lamVars = replayParams pt
      s = EV "mlcr_s"
      k = EV "mlcr_k"
      sinkT = FunU [batchT] (EffectU ioEffectSet BT.unitU)
      producerT = FunU [sinkT] (EffectU ioEffectSet BT.unitU)
  sRef <- freshExprSpan sp (VarE defaultValue s)
  kRef <- freshExprSpan sp (VarE defaultValue k)
  replayE <- freshExprSpan sp (IntrinsicE IntrReplay [sRef, kRef])
  producer <- freshExprSpan sp (LamE [k] replayE)
  producerAnn <- freshExprSpan sp (AnnE producer producerT)
  collectE <- freshExprSpan sp (IntrinsicE IntrCollect [producerAnn])
  body <- case mFold of
    Just fs -> composeFoldIntoCollect lamVars argSrcs fs tTerm collectE
    Nothing -> do
      recordHandlerStreamOf sigMap tTerm (mangleReplayName parentName long)
      composeHandlerIntoCollect render lamVars argSrcs tTerm collectE
  finishReplay sp parentName pt long argSrcs lamVars
    (s, AppU (VarU BT.istreamVar) [elemT]) body

-- | One name per parent argument. A replay entry binds only those its
-- handler refers to; the rest are never mentioned.
replayParams :: TypeU -> [EVar]
replayParams pt = [EV ("mlcr_x_" <> T.pack (show i)) | i <- [1 .. sigArity pt]]

-- | Bind a replay entry's parameters (the referenced parent arguments, then
-- the staged input), pin each to its declared type where that is concrete,
-- and name the entry.
finishReplay ::
  Span -> EVar -> TypeU -> Text -> [ArgSource] -> [EVar] -> (EVar, TypeU) -> ExprI -> D ExprI
finishReplay sp parentName pt long argSrcs lamVars (input, inputT) body = do
  let argTys = fst (uncurryU pt)
      refs = referencedPositions argSrcs
      params = [(lamVars !! (n - 1), argTys !! (n - 1)) | n <- refs] ++ [(input, inputT)]
  pinned <- foldr pin (return body) [(p, t) | (p, t) <- params, isConcreteType t]
  lam <- mkLam sp (map fst params) pinned
  freshExprSpan sp (AssE (mangleReplayName parentName long) lam [])
  where
    pin (p, t) mBody = do
      b <- mBody
      pRef <- freshExprSpan sp (VarE defaultValue p)
      annP <- freshExprSpan sp (AnnE pRef t)
      freshExprSpan sp (LetE [(p, annP)] b)

-- | Reject a formatter spec whose positional `$N` is out of range, or whose
-- `@stream`/`@offset` is used on a command that does not stream (no reachable
-- `@collect`). Runs before synthesis, while the user's original text is still
-- recoverable from the spec (never surfaces as a namer-map error downstream).
validateWithSpec :: Span -> EVar -> Int -> Bool -> WithSpec -> D ()
validateWithSpec sp parentName arity isCollect
  WithSpec{wsLong = long, wsStream = stream, wsArgs = args, wsFold = mFold} = do
  mapM_ checkPos args
  -- `wsStream` already absorbs "@offset implies @stream" at parse time.
  when (stream && not isCollect) $ dfail (startPos sp) streamMsg
  when (isJust mFold && not isCollect) $ dfail (startPos sp) foldNoCollectMsg
  when (isJust mFold && stream) $ dfail (startPos sp) foldStreamMsg
  where
    parent = T.unpack (unEVar parentName)
    lg = T.unpack long
    checkPos (ArgPos n)
      | n < 1 || n > arity = dfail (startPos sp) (posMsg n)
      | otherwise = return ()
    checkPos _ = return ()
    posMsg n =
      "formatter `--" <> lg <> "` on `" <> parent <> "` references `$"
      <> show n <> "`, but the command takes " <> show arity
      <> " argument(s) (valid: $1.." <> show arity <> ")."
    streamMsg =
      "formatter `--" <> lg <> "` uses `@stream`/`@offset`, but `" <> parent
      <> "` does not stream its output (its signature does not return `Collect`)."
    foldNoCollectMsg =
      "formatter `--" <> lg <> "` declares `@fold`, but `" <> parent
      <> "` does not stream its output (its signature does not return `Collect`); there "
      <> "is nothing to fold over."
    foldStreamMsg =
      "formatter `--" <> lg <> "` combines `@fold` with `@stream`/`@offset`. "
      <> "`@stream` emits one result per batch; `@fold` emits one result for "
      <> "the whole stream. Pick one."

-- | True iff the declared whole-form handler takes the payload as an
-- @IFile [a]@: the parameter at the payload's position ('orderPayloadArg')
-- has head @IFile@. Selects random-access presentation over a materialized
-- @[a]@ list. Peels leading @ForallU@ quantifiers.
payloadParamIsIFile :: [ArgSource] -> TypeU -> Bool
payloadParamIsIFile srcs = go
  where
    payloadAt = length (takeWhile (/= ArgValue) (orderPayloadArg srcs))
    go (ForallU _ t) = go t
    go (FunU ts _) = case drop payloadAt ts of
      (arg : _) -> isIFileHead arg
      [] -> False
    go _ = False
    isIFileHead (AppU (VarU v) _) = v == BT.ifileVar
    isIFileHead _ = False


-- | Synthesize a `--' @with` flag command for a streaming (@collect) parent.
-- Reuses the parent's body (re-indexed with fresh ids to avoid annotation
-- collisions), rewriting every @collect node per flag:
--
--   * `.buffer` (streaming, constant memory): compose the handler into the
--     @collect sink so it runs once per batch --
--     @@collect producer ==> @collect (\\sink -> producer (\\c -> sink (t c)))@.
--     The stream element type becomes the handler's per-batch output.
--
--   * no-suffix `with`/`render` (whole list): gather the producer's stream to a
--     temp file, then apply the handler once to the complete data -- as a
--     materialized `[a]` (via @load) or, when the handler takes `IFile [a]`, as
--     a random-access IFile. The command returns the handler's result, which
--     the nexus formats per `-f` (or emits verbatim for `render`).
synthStreamingBinding :: Span -> EVar -> ExprI -> Map.Map EVar TypeU -> TypeU -> WithSpec -> D ExprI
synthStreamingBinding sp parentName assI sigMap batchT
  WithSpec { wsLong = long
           , wsTerm = tTerm
           , wsRender = render
           , wsStream = stream
           , wsArgs = argSrcs
           , wsFold = mFold
           }
  | Just fs <- mFold =
      -- `@fold` : the stream is folded into one accumulator and the handler
      -- is applied to it once. Unlike the gather below, nothing round-trips
      -- through a file, so the element type stays pinned by the producer's
      -- own sink and peak memory does not grow with the stream.
      --
      -- The entry emits once, like the gather, so no stream element type is
      -- recorded for it: what a caller receives is the entry's own return.
      withParentBody $ \ps -> composeFoldIntoCollect ps argSrcs fs tTerm
  | stream =
      -- `@stream` : per-batch. `with`  handler `... [a] -> [b]` -> sink (handler .. c)
      --             (nexus formats `[b]`); `render` handler `... [a] -> Str` ->
      --             sink [handler .. c] (one Str per batch, emitted verbatim).
      -- `@offset` in argSrcs binds `off <- @tell` and places it in the arg list.
      do
        -- What the synthesized entry writes per batch is the handler's own
        -- result. Record it here, where the handler's signature is in
        -- scope, so the entry can report what a caller receives rather than
        -- the `()` it returns.
        recordHandlerStreamOf sigMap tTerm (mangleTerminalName parentName long)
        withParentBody $ \ps -> composeHandlerIntoCollect render ps argSrcs tTerm
  | otherwise =
      -- whole-list gather-then-apply. `IFile [a] -> b` handlers get random access;
      -- `[a] -> b` handlers get a materialized list. `with` returns a typed value
      -- the nexus formats per `-f`; `render` returns the handler's final bytes,
      -- emitted verbatim. Synthesis is identical -- only the manifest `render`
      -- flag differs.
      let useIFile = maybe False (payloadParamIsIFile argSrcs) (Map.lookup tTerm sigMap)
      in withParentBody $ \ps -> composeWholeIntoCollect useIFile batchT ps argSrcs tTerm
  where
    -- Every local binder already has a unique name ('Rename.renameLocals'), so
    -- nothing placed at a @collect site can be captured. `$N` names the Nth
    -- parameter of the body's leading lambdas.
    withParentBody rewrite = case assI of
      ExprI _ (AssE _ bodyExpr wheres) -> do
        let levels = lambdaSpine bodyExpr
            spine = concat levels
        mapM_ (checkArgRef (length spine)) argSrcs
        bodyExpr' <- rewrite spine bodyExpr >>= pinParentArgTypes
        freshExprSpan sp (AssE (mangleTerminalName parentName long) bodyExpr' wheres)
      _ -> dfail (startPos sp) "internal: streaming `@with` parent is not an AssE"

    checkArgRef nSpine (ArgPos n)
      | n > nSpine = argRefError n $
          "its definition binds only " <> T.pack (show nSpine)
          <> " parameter(s); name the parameter in the definition."
    checkArgRef _ _ = return ()

    argRefError n reason = dfail (startPos sp) . T.unpack $
      "formatter `--" <> long <> "` on `" <> unEVar parentName
      <> "` references `$" <> T.pack (show n) <> "`, but " <> reason

    -- The synthesized command duplicates the parent body rather than calling the
    -- parent (the @collect sink must be rewritten in place), so it carries no
    -- signature and the parent's argument types would be re-inferred from use.
    -- A record argument then infers to an anonymous structural record, and
    -- codegen emits the generic `Record` type instead of the declared named type
    -- (e.g. a `record Cpp => Opts = "struct"` argument becomes an undefined
    -- `Record`, failing to compile). Pin each concrete argument to its declared
    -- type with an inline annotation (`let p = (p :: T) in ..`), supplying the
    -- type the parent signature would have. Polymorphic arguments are left
    -- unpinned (nothing to resolve, and a rigid annotation would over-constrain).
    pinParentArgTypes = pinSpine (maybe [] (fst . uncurryU) (Map.lookup parentName sigMap))
      where
        pinSpine argTys (ExprI i (LamE params inner)) = do
          let (here, rest) = splitAt (length params) argTys
              pins = [(p, t) | (p, t) <- zipPrefix params here, isConcreteType t]
          inner' <- pinSpine rest inner
          inner'' <- foldr pin (return inner') pins
          return (ExprI i (LamE params inner''))
        pinSpine _ other = return other

        pin (p, t) mBody = do
          body <- mBody
          pRef <- freshExprSpan sp (VarE defaultValue p)
          annP <- freshExprSpan sp (AnnE pRef t)
          freshExprSpan sp (LetE [(p, annP)] body)

-- | Record what a per-batch entry writes to standard output: the handler's
-- declared return, once per batch. Absent when the handler has no reachable
-- signature, in which case the entry says nothing rather than claiming its
-- `()`.
recordHandlerStreamOf :: Map.Map EVar TypeU -> EVar -> EVar -> D ()
recordHandlerStreamOf sigMap tTerm name = case returnOf =<< Map.lookup tTerm sigMap of
  Nothing -> return ()
  Just rt -> State.modify $ \st ->
    st { dsStreamElems = Map.insert name rt (dsStreamElems st) }
  where
    returnOf t = case peel t of
      FunU _ r -> Just (peel r)
      _ -> Nothing
    peel (ForallU _ t) = peel t
    peel (EffectU _ t) = peel t
    peel t = t

-- | The parameter lists of a definition's leading lambdas, outermost first.
lambdaSpine :: ExprI -> [[EVar]]
lambdaSpine (ExprI _ (LamE ps b)) = ps : lambdaSpine b
lambdaSpine _ = []

-- | True iff a type mentions no generic (lowercase) type variable, i.e. it is a
-- fully concrete monotype that can be pinned with an inline annotation. Used by
-- the terminal-action synthesis to decide which duplicated-body arguments to
-- re-annotate with their declared types.
isConcreteType :: TypeU -> Bool
isConcreteType = go
  where
    go (VarU (TV name)) = not (isTypeVariableName name)
    go (ForallU _ _) = False
    go ExistU {} = False
    go (KVarU _) = False
    go (ListVarU _) = False
    go (SetVarU _) = False
    go (AppU f args) = go f && all go args
    go (FunU args ret) = all go args && go ret
    go (NamU _ _ ts es) = all go ts && all (go . snd) es
    go (EffectU _ inner) = go inner
    go (OptionalU inner) = go inner
    go (OpU _ args) = all go args
    go (LabeledU _ inner) = go inner
    go (LitU (LRec fs)) = all (go . snd) fs
    go (LitU (LList es)) = all go es
    go (LitU (LSet es)) = all go es
    go (LitU _) = True
    go (VoidU _) = True
    go ListVoidU = True
    go SetVoidU = True

-- | Deep-copy an expression with fresh ids (each synthesized command is
-- typechecked independently of the parent), rewriting every @collect node's
-- argument via @wrap self expandedArg@. Both the per-batch and whole-list
-- handler synthesis share this traversal, differing only in @wrap@.
rewriteCollectWith :: (ExprI -> ExprI -> D ExprI) -> ExprI -> D ExprI
rewriteCollectWith wrap = go
  where
    go self@(ExprI _ e) = case e of
      IntrinsicE IntrCollect [arg] -> do
        arg' <- go arg
        wrap self arg'
      ModE v xs -> mapM go xs >>= freshExprFrom self . ModE v
      AssE v b ws -> do { b' <- go b; ws' <- mapM go ws; freshExprFrom self (AssE v b' ws') }
      IstE o cn ctx ts b -> mapM go b >>= freshExprFrom self . IstE o cn ctx ts
      LstE es -> mapM go es >>= freshExprFrom self . LstE
      TupE es -> mapM go es >>= freshExprFrom self . TupE
      NamE kes -> mapM (\(k, x) -> (,) k <$> go x) kes >>= freshExprFrom self . NamE
      AppE f xs -> do { f' <- go f; xs' <- mapM go xs; freshExprFrom self (AppE f' xs') }
      LamE ps b -> go b >>= freshExprFrom self . LamE ps
      AnnE b t -> do { b' <- go b; freshExprFrom self (AnnE b' t) }
      LetE bs b -> do
        bs' <- mapM (\(v, x) -> (,) v <$> go x) bs
        b' <- go b
        freshExprFrom self (LetE bs' b')
      IfE c t f -> do { c' <- go c; t' <- go t; f' <- go f; freshExprFrom self (IfE c' t' f') }
      DoBlockE b -> go b >>= freshExprFrom self . DoBlockE
      EvalE b -> go b >>= freshExprFrom self . EvalE
      IntrinsicE intr es -> mapM go es >>= freshExprFrom self . IntrinsicE intr
      ParenE b -> go b >>= freshExprFrom self . ParenE
      BopE l p v r -> do { l' <- go l; r' <- go r; freshExprFrom self (BopE l' p v r') }
      _ -> freshExprFrom self e

-- | Rewrite every @collect node into a per-batch streaming do-block that
-- applies @handler@ to each batch before writing it to @stdout, in constant
-- memory. The handler is baked directly into the @write call rather than
-- routed through a wrapping sink lambda: a bare @@write@ intrinsic application
-- performs its effect in tail position, whereas @\\c -> sink (handler c)@
-- (an applied sink /variable/) does not typecheck as an effectful sink.
composeHandlerIntoCollect :: Bool -> [EVar] -> [ArgSource] -> EVar -> ExprI -> D ExprI
composeHandlerIntoCollect singletonWrap params argSrcs handler =
  rewriteCollectWith $ \self arg' -> wrapPerBatchCollect singletonWrap params argSrcs handler self arg'

-- | Rewrite every @collect in a body into the folding form.
composeFoldIntoCollect :: [EVar] -> [ArgSource] -> FoldSpec -> EVar -> ExprI -> D ExprI
composeFoldIntoCollect params argSrcs fs handler =
  rewriteCollectWith $ \self arg' -> wrapFoldCollect params argSrcs fs handler self arg'

-- | Build the fold do-block for one @collect arg@:
--
-- > do  b <- @fold init step combine
-- >            (\h -> do { _ <- arg (\c -> do { _ <- @foldput step h c; () }); () })
-- >     handler b
--
-- Each put steps its thread's slot; @fold combines the slots (fold.md).
-- @init@, @step@ and @combine@ obey FOLD-7.
wrapFoldCollect :: [EVar] -> [ArgSource] -> FoldSpec -> EVar -> ExprI -> ExprI -> D ExprI
wrapFoldCollect params argSrcs (FoldSpec step ini comb) handler ref collectArg = do
  idx <- freshIdPos (Pos 0 0 "")
  let nm base = EV (base <> T.pack (show idx))
      hV = nm "_fold_h_"
      bV = nm "_fold_b_"
      cV = nm "_fold_c_"
      var v = freshExprFrom ref (VarE defaultValue v)
      discard d e = do
        force <- freshExprFrom ref (EvalE e)
        unitE <- freshExprFrom ref UniE
        body <- freshExprFrom ref (LetE [(EV (BT.doDiscardPrefix <> d <> T.pack (show idx)), force)] unitE)
        freshExprFrom ref (DoBlockE body)
  handlerRef <- var handler
  sink <- do
    putE <- sequence [var step, var hV, var cV] >>= freshExprFrom ref . IntrinsicE IntrFoldPut
    blk <- discard "fold_p_" putE
    freshExprFrom ref (LamE [cV] blk)
  producer <- do
    app <- freshExprFrom ref (AppE collectArg [sink])
    blk <- discard "fold_g_" app
    freshExprFrom ref (LamE [hV] blk)
  foldBind <- do
    args <- sequence [var ini, var step, var comb]
    e <- freshExprFrom ref (IntrinsicE IntrFold (args <> [producer]))
    freshExprFrom ref (EvalE e)
  appArgs <- buildStreamArgs ref params Nothing bV argSrcs
  handlerApp <- freshExprFrom ref (AppE handlerRef appArgs)
  t1 <- freshExprFrom ref (LetE [(bV, foldBind)] handlerApp)
  freshExprFrom ref (DoBlockE t1)

-- | Rewrite every @collect node into a whole-list gather-then-apply: gather the
-- producer's stream to a temp file, then apply the handler once to the complete
-- data. When @useIFile@ the handler receives a random-access @IFile [a]@;
-- otherwise it receives a materialized @[a]@ (via @load).
composeWholeIntoCollect ::
  Bool -> TypeU -> [EVar] -> [ArgSource] -> EVar -> ExprI -> D ExprI
composeWholeIntoCollect useIFile batchT params argSrcs handler =
  rewriteCollectWith $ \self arg' -> wrapWholeCollect useIFile batchT params argSrcs self handler arg'

-- | Build the whole-list gather-and-apply do-block for one @collect arg@.
-- For a @[a] -> b@ handler:
--
-- > do  xs <- @gather (\g -> do { _ <- arg (\v -> @gatherput g v); () })
-- >     handler xs
--
-- For an @IFile [a] -> b@ handler the stream goes through a temp file:
--
-- > do  path <- @tmpfile          -- registered for removal at end of call
-- >     o    <- @open path         -- OStream a
-- >     _    <- arg (@write 0 o)   -- gather the producer's stream to the file
-- >     _    <- @close o           -- final footer -> IFile-readable
-- >     f    <- @open path         -- IFile [a]
-- >     r    <- handler f
-- >     _    <- @close f
-- >     _    <- @close path        -- unlink the temp file
-- >     r
wrapWholeCollect ::
  Bool -> TypeU -> [EVar] -> [ArgSource] -> ExprI -> EVar -> ExprI -> D ExprI
wrapWholeCollect False batchT params argSrcs ref handler collectArg = do
  idx <- freshIdPos (Pos 0 0 "")
  let nm base = EV (base <> T.pack (show idx))
      gV  = nm "_whole_g_"
      vV  = nm "_whole_v_"
      xsV = nm "_whole_xs_"
      g1  = EV (BT.doDiscardPrefix <> "whole_p_" <> T.pack (show idx))
      g2  = EV (BT.doDiscardPrefix <> "whole_w_" <> T.pack (show idx))
  handlerRef <- freshExprFrom ref (VarE defaultValue handler)
  -- \v -> do { _ <- @gatherput g v; () }
  sinkE <- do
    gRef <- freshExprFrom ref (VarE defaultValue gV)
    vRef <- freshExprFrom ref (VarE defaultValue vV)
    putE <- freshExprFrom ref (IntrinsicE IntrGatherPut [gRef, vRef])
    forcePut <- freshExprFrom ref (EvalE putE)
    unitE <- freshExprFrom ref UniE
    body <- freshExprFrom ref (LetE [(g2, forcePut)] unitE)
    blk <- freshExprFrom ref (DoBlockE body)
    freshExprFrom ref (LamE [vV] blk)
  -- \g -> do { _ <- arg sink; () }
  fnE <- do
    app <- freshExprFrom ref (AppE collectArg [sinkE])
    forceApp <- freshExprFrom ref (EvalE app)
    unitE <- freshExprFrom ref UniE
    body <- freshExprFrom ref (LetE [(g1, forceApp)] unitE)
    blk <- freshExprFrom ref (DoBlockE body)
    freshExprFrom ref (LamE [gV] blk)
  gatherBind <- do
    gE <- freshExprFrom ref (IntrinsicE IntrGather [fnE])
    freshExprFrom ref (EvalE gE)
  appArgs <- buildStreamArgs ref params Nothing xsV argSrcs
  handlerApp <- freshExprFrom ref (AppE handlerRef appArgs)
  pinned <- pinGathered batchT ref xsV id handlerApp
  t1 <- freshExprFrom ref (LetE [(xsV, gatherBind)] pinned)
  freshExprFrom ref (DoBlockE t1)
wrapWholeCollect True batchT params argSrcs ref handler collectArg = do
  idx <- freshIdPos (Pos 0 0 "")
  let nm base = EV (base <> T.pack (show idx))
      pathV = nm "_whole_path_"
      oV    = nm "_whole_o_"
      fV    = nm "_whole_f_"
      rV    = nm "_whole_r_"
      g1    = nm "_whole_g1_"
      g2    = nm "_whole_g2_"
      g3    = nm "_whole_g3_"
      g4    = nm "_whole_g4_"
  handlerRef <- freshExprFrom ref (VarE defaultValue handler)
  -- path <- @tmpfile
  tmpBind <- do
    t <- freshExprFrom ref (IntrinsicE IntrTmpfile [])
    freshExprFrom ref (EvalE t)
  -- o <- @open path
  openOBind <- do
    p <- freshExprFrom ref (VarE defaultValue pathV)
    o <- freshExprFrom ref (IntrinsicE IntrOpen [p])
    freshExprFrom ref (EvalE o)
  -- _ <- arg (@write 0 o)
  gatherBare <- do
    oref <- freshExprFrom ref (VarE defaultValue oV)
    zeroE <- freshExprFrom ref (IntE 0)
    sinkE <- mkWriteSink False ref zeroE oref
    app <- freshExprFrom ref (AppE collectArg [sinkE])
    freshExprFrom ref (EvalE app)
  -- _ <- @close o
  closeOBare <- do
    oref <- freshExprFrom ref (VarE defaultValue oV)
    c <- freshExprFrom ref (IntrinsicE IntrClose [oref])
    freshExprFrom ref (EvalE c)
  -- _ <- @close path  (unlink the registered temp file)
  let unlinkBare = do
        p <- freshExprFrom ref (VarE defaultValue pathV)
        u <- freshExprFrom ref (IntrinsicE IntrClose [p])
        freshExprFrom ref (EvalE u)
  openFBind <- do
    p <- freshExprFrom ref (VarE defaultValue pathV)
    o <- freshExprFrom ref (IntrinsicE IntrOpen [p])
    freshExprFrom ref (EvalE o)
  handlerBind <- do
    appArgs <- buildStreamArgs ref params Nothing fV argSrcs
    app <- freshExprFrom ref (AppE handlerRef appArgs)
    freshExprFrom ref (EvalE app)
  closeFBare <- do
    fref <- freshExprFrom ref (VarE defaultValue fV)
    c <- freshExprFrom ref (IntrinsicE IntrClose [fref])
    freshExprFrom ref (EvalE c)
  unlink <- unlinkBare
  rRef <- freshExprFrom ref (VarE defaultValue rV)
  t1 <- freshExprFrom ref (LetE [(g4, unlink)] rRef)
  t2 <- freshExprFrom ref (LetE [(g3, closeFBare)] t1)
  t3 <- freshExprFrom ref (LetE [(rV, handlerBind)] t2)
  t3' <- pinGathered batchT ref fV (\a -> AppU (VarU BT.ifileVar) [a]) t3
  tailE <- bindOkFrom ref fV openFBind t3'
  b1 <- freshExprFrom ref (LetE [(g2, closeOBare)] tailE)
  b2 <- freshExprFrom ref (LetE [(g1, gatherBare)] b1)
  b3 <- bindOkFrom ref oV openOBind b2
  b4 <- bindOkFrom ref pathV tmpBind b3
  freshExprFrom ref (DoBlockE b4)

-- | Tie the gathered value to what the command streams.
--
-- The stream leaves through a file and comes back through @load or
-- @open, and both are polymorphic: their element type is inferred from
-- whatever reads them, which is the handler. The command's signature
-- (`Collect a`, STRM-7) is what closes the loop, and `wrap` says how the
-- handler sees the stream: as the list itself, or behind an @IFile@.
pinGathered :: TypeU -> ExprI -> EVar -> (TypeU -> TypeU) -> ExprI -> D ExprI
pinGathered batchT ref v wrap body = do
  vRef <- freshExprFrom ref (VarE defaultValue v)
  annV <- freshExprFrom ref (AnnE vRef (wrap batchT))
  freshExprFrom ref (LetE [(v, annV)] body)

-- | Build the per-batch streaming do-block that replaces a @collect arg@:
--
-- > do  o <- @stdout
-- >     _ <- arg (\c -> @write 0 o (emit (handler c)))
-- >     @close o
--
-- @emit v@ is @v@ (`with`) or @[v]@ (`render`, so a per-batch @Str@ becomes a
-- @[Str]@ stream element). When @offset@, the handler additionally receives
-- the current element offset (via @tell) as its first argument, and the write
-- becomes the tail of a per-batch do-block:
-- @\\c -> do { off <- @tell; @write 0 o (emit (handler off c)) }@.
-- The @write is baked directly into the inner sink (not routed through a sink
-- lambda parameter) so its effect performs in tail position.
wrapPerBatchCollect :: Bool -> [EVar] -> [ArgSource] -> EVar -> ExprI -> ExprI -> D ExprI
wrapPerBatchCollect singletonWrap params argSrcs handler ref collectArg = do
  idx <- freshIdPos (Pos 0 0 "")
  let oVar = EV ("_pb_o_" <> T.pack (show idx))
      cVar = EV ("_pb_c_" <> T.pack (show idx))
      dVar = EV ("_pb_d_" <> T.pack (show idx))
      offset = ArgOffset `elem` argSrcs
  handlerRef <- freshExprFrom ref (VarE defaultValue handler)
  -- o <- @stdout
  bindStdout <- do
    s <- freshExprFrom ref (IntrinsicE IntrStdout [])
    freshExprFrom ref (EvalE s)
  -- the per-batch write of the emitted handler output; the batch is `cVar`,
  -- `$N` index into `params`, and `@offset` (if used) is bound from `@tell`.
  (writeE, offBind) <-
    if offset
      then do
        offidx <- freshIdPos (Pos 0 0 "")
        let offVar = EV ("_pb_off_" <> T.pack (show offidx))
        tellE <- freshExprFrom ref (IntrinsicE IntrTell [])
        forceTell <- freshExprFrom ref (EvalE tellE)
        appArgs <- buildStreamArgs ref params (Just offVar) cVar argSrcs
        app <- freshExprFrom ref (AppE handlerRef appArgs)
        w <- mkEmitWrite singletonWrap ref oVar app
        return (w, Just (offVar, forceTell))
      else do
        appArgs <- buildStreamArgs ref params Nothing cVar argSrcs
        app <- freshExprFrom ref (AppE handlerRef appArgs)
        w <- mkEmitWrite singletonWrap ref oVar app
        return (w, Nothing)
  innerBody <- case offBind of
    Just (offVar, forceTell) -> do
      letE <- freshExprFrom ref (LetE [(offVar, forceTell)] writeE)  -- off <- @tell; @write ..
      freshExprFrom ref (DoBlockE letE)
    Nothing -> return writeE
  innerSink <- freshExprFrom ref (LamE [cVar] innerBody)            -- \c -> ...
  -- _ <- arg (\c -> ...)
  prodBare <- do
    app <- freshExprFrom ref (AppE collectArg [innerSink])
    freshExprFrom ref (EvalE app)
  -- @close o
  closeE <- do
    oRef <- freshExprFrom ref (VarE defaultValue oVar)
    freshExprFrom ref (IntrinsicE IntrClose [oRef])
  inner2 <- freshExprFrom ref (LetE [(dVar, prodBare)] closeE)
  inner1 <- freshExprFrom ref (LetE [(oVar, bindStdout)] inner2)
  freshExprFrom ref (DoBlockE inner1)

-- | @@write 0 o emit@, where @emit@ is @value@ (`with`) or @[value]@ (`render`,
-- boxing a per-batch @Str@ into a @[Str]@ stream element).
-- The write is a BARE do-statement so the auto-require pass guards it, for
-- the same reason 'mkWriteSink' wraps its own: the synthesized sink must
-- keep the type the user's handler signature declares, and a failed write
-- must abandon the run rather than become a Try nobody reads.
mkEmitWrite :: Bool -> ExprI -> EVar -> ExprI -> D ExprI
mkEmitWrite singletonWrap ref oVar value = do
  emitted <- if singletonWrap
               then freshExprFrom ref (LstE [value])
               else return value
  oRef <- freshExprFrom ref (VarE defaultValue oVar)
  zeroE <- freshExprFrom ref (IntE 0)
  idx <- freshIdPos (Pos 0 0 "")
  writeE <- freshExprFrom ref (IntrinsicE IntrSinkWrite [zeroE, oRef, emitted])
  forceWrite <- freshExprFrom ref (EvalE writeE)
  unitE <- freshExprFrom ref UniE
  let dVar = EV (BT.doDiscardPrefix <> "emit_w_" <> T.pack (show idx))
  bodyE <- freshExprFrom ref (LetE [(dVar, forceWrite)] unitE)
  freshExprFrom ref (DoBlockE bodyE)

-- | Synthesize the composed internal command for one `--' @with`
-- atom on a parent signature. Emits only an @AssE@; parent per-arg
-- docstrings are re-injected downstream in
-- 'CodeGenerator/Nexus.inheritParentArgDocs'. A @SigE@ here would
-- need a return type not knowable at desugar time.
synthWithBinding :: Span -> EVar -> Int -> Bool -> WithSpec -> D ExprI
synthWithBinding sp parentName arity isEff
  WithSpec{wsLong = long, wsTerm = tTerm, wsArgs = argSrcs} = do
  let mangled = mangleTerminalName parentName long
      lamVars = [EV ("mlcp_x_" <> T.pack (show idx)) | idx <- [1..arity]]
  fooRef <- freshExprSpan sp (VarE defaultValue parentName)
  argRefs <- mapM (\v -> freshExprSpan sp (VarE defaultValue v)) lamVars
  fooApp <-
    if arity == 0
      then return fooRef
      else freshExprSpan sp (AppE fooRef argRefs)
  tRef <- freshExprSpan sp (VarE defaultValue tTerm)
  body <-
    if isEff
      then do
        let z = EV "mlcp_z"
        forceE <- freshExprSpan sp (EvalE fooApp)
        zRef <- freshExprSpan sp (VarE defaultValue z)
        handlerArgs <- buildHandlerArgs sp lamVars zRef argSrcs
        tApp <- freshExprSpan sp (AppE tRef handlerArgs)
        letE <- freshExprSpan sp (LetE [(z, forceE)] tApp)
        freshExprSpan sp (DoBlockE letE)
      else do
        handlerArgs <- buildHandlerArgs sp lamVars fooApp argSrcs
        freshExprSpan sp (AppE tRef handlerArgs)
  wrapped <-
    if arity == 0
      then return body
      else freshExprSpan sp (LamE lamVars body)
  freshExprSpan sp (AssE mangled wrapped [])

--------------------------------------------------------------------
-- `@parse` entry synthesis
--
-- A command whose arguments declare `@parse` formats gets one internal entry
-- per target: the command itself and each of its `@with`/`@render` commands.
-- The entry takes, in place of each parseable argument, one Bool per format
-- (which format the nexus selected, at most one true), the path it was
-- given, the argument as the nexus loaded it when no format was selected (a
-- packet held as bytes), and for a stream argument the path to stage the
-- stream at. It reads each parseable argument, in argument order, then
-- calls the target:
--
-- > mlcq_<target> = \... -> do
-- >   v_i <- ? sel_i_1 = <read tok_i with the first format's handler>
-- >          ...
-- >          : @unpack pkt_i
-- >   <target> a_1 .. a_n
--------------------------------------------------------------------

-- | How a parseable argument's value is produced by its handlers.
data ParseArgKind
  = ParseValue TypeU        -- ^ handler @Str -> <IO> T@, the argument's type
  | ParseOptional TypeU     -- ^ an optional argument @?T@: handler @Str -> <IO> T@
  | ParseStream Bool TypeU  -- ^ @IStream a@ (False) or @IFile [a]@ (True):
                            --   handler @Str -> ([a] -> <IO> ()) -> <IO> ()@

expandParseEntries :: Scope -> Map.Map EVar TypeU -> [ExprI] -> D [ExprI]
expandParseEntries scope visibleSigs body =
  case [ (e, name, cmdDoc, argDocs) | e@(ExprI _ (SigE (Signature name _ et))) <- body
                                    , ArgDocSig cmdDoc argDocs _ <- [edocs et]
                                    , any (not . null . docParse) argDocs ] of
    [] -> return body
    cmds -> do
      entries <- concat <$> mapM synthCmd cmds
      let names = [ n | ExprI _ (AssE n _ _) <- entries ]
      body' <- mapM (addToExport names) body
      return (body' ++ entries)
  where
    userNames = collectTopLevelBinders body

    synthCmd (sigE, name, cmdDoc, argDocs) = do
      sp <- posOfExprI sigE
      let pos = startPos sp
      pt <- maybe (dfail pos "internal: a `@parse` command has no visible signature") return
              (Map.lookup name visibleSigs)
      let (params, result) = uncurryU pt
          quantified = forallVars pt
      paramDocs <- maybe
        (dfail pos "internal: a `@parse` command's argument docstrings do not match its arguments")
        return
        (zipExact params argDocs)
      docKinds <- mapM (\(p, d) -> (,) d <$> classifyParseArg pos name quantified p d) paramDocs
      let kinds = map snd docKinds
          kindAt n = join (lookup n (indexedFrom 1 kinds))
      -- The command consumes a streamed argument as it reads it, so an
      -- action cannot be handed the same stream.
      case [ (w, n)
           | w <- docWith cmdDoc
           , ArgPos n <- wsArgs w
           , Just (ParseStream False _) <- [kindAt n]
           ] of
        ((w, n) : _) -> dfail pos . T.unpack $
          "the action `--" <> wsLong w <> "` of `" <> unEVar name
          <> "` refers with `$" <> T.pack (show n) <> "` to a streamed `@parse` argument,"
          <> " which the command consumes as it reads it. An action cannot refer to"
          <> " a streamed `@parse` argument."
        [] -> return ()
      -- A streamed argument's channel is released when the command
      -- returns, so no stream may leave in its result.
      when (any (== Just True) [isStreamed <$> k | k <- kinds] && anyPartOf scope (== VarU BT.istreamVar) result) $
        dfail pos . T.unpack $
          "`" <> unEVar name <> "` reads a stream with `@parse` and returns a stream;"
          <> " a parsed stream cannot leave the command. Save it to a file with"
          <> " `@write` and return the path instead."
      -- A streaming command whose actions run only on its staged output
      -- has no fresh-run action entries to parse arguments for.
      let targets = filter (\t -> t == name || Set.member t userNames)
                      (parseEntryTargets name cmdDoc argDocs)
      case find ((`Set.member` userNames) . parseEntryName) targets of
        Just t -> dfail pos . T.unpack $
          "synthesized internal name `" <> unEVar (parseEntryName t)
          <> "` collides with a top-level identifier."
        Nothing -> return ()
      recordCompanions
        (name, [RoleParse Nothing | name `elem` targets]
               <> [ RoleParse (Just (wsLong w))
                  | w <- docWith cmdDoc
                  , mangleTerminalName name (wsLong w) `elem` targets ])
      -- In a run that saves the command's output, the command's own entry
      -- saves each parsed value an action refers to (see 'saveSlot'). A
      -- parsed `IFile` is the file its parser writes, which the nexus saves.
      let slots = Set.toList (Set.fromList
            [ n - 1
            | w <- docWith cmdDoc
            , ArgPos n <- wsArgs w
            , Just k <- [kindAt n]
            , not (isStagedFile k)
            ])
      unless (null slots) $ State.modify $ \st -> st
        { dsParseSlots = Map.insert name (map (+ 1) slots) (dsParseSlots st) }
      mapM (\t -> synthParseEntry sp name docKinds (if t == name then slots else []) t) targets

    forallVars (ForallU v t) = v : forallVars t
    forallVars _ = []

    isStreamed (ParseStream False _) = True
    isStreamed _ = False

    isStagedFile (ParseStream True _) = True
    isStagedFile _ = False


-- | Classify one argument of a `@parse` command. Nothing for an argument
-- without formats.
classifyParseArg :: Pos -> EVar -> [TVar] -> TypeU -> ArgDocVars -> D (Maybe ParseArgKind)
classifyParseArg pos (EV cmd) quantified t d
  | null (docParse d) = return Nothing
  | otherwise = do
      when (any (\v -> Set.member (VarU v) (free t)) quantified) $
        reject "its type has a type variable, so no handler can produce it"
      when (docMany d == Just True) $ reject "`@many` arguments cannot be parsed"
      when (docUnroll d == Just True) $ reject "`@unroll` arguments cannot be parsed"
      when (docForm d == Just FormList) $ reject "`@form list` arguments cannot be parsed"
      when (docForm d == Just FormTable) $ reject "`@form table` arguments cannot be parsed"
      when (isJust (docTrue d) || isJust (docFalse d)) $ reject "flags cannot be parsed"
      Just <$> case t of
        OptionalU inner
          | isStr inner -> reject strMsg
          | isJust (streamOf inner) -> reject "an optional stream cannot be parsed"
          | otherwise -> return (ParseOptional inner)
        _ | isStr t -> reject strMsg
          | Just k <- streamOf t -> k
          | otherwise -> return (ParseValue t)
  where
    reject :: Text -> D a
    reject msg = dfail pos . T.unpack $
      "`@parse` on an argument of `" <> cmd <> "`: " <> msg <> "."
    strMsg = "the argument is a `Str`, so a handler would receive the string it produces"
    isStr (VarU v) = v == BT.str
    isStr _ = False
    streamOf (AppU (VarU v) [a])
      | v == BT.istreamVar = Just (return (ParseStream False a))
      | v == BT.ifileVar = Just $ case a of
          AppU (VarU l) [e] | l == BT.list -> return (ParseStream True e)
          _ -> reject "an `IFile` argument must be `IFile [a]` to be parsed"
      | v == BT.ostreamVar = Just (reject "an `OStream` argument cannot be parsed")
    streamOf _ = Nothing

-- | Synthesize the `@parse` entry for one target.
synthParseEntry :: Span -> EVar -> [(ArgDocVars, Maybe ParseArgKind)] -> [Int] -> EVar -> D ExprI
synthParseEntry sp cmd args slots target = do
  let groups = mapIndexed paramGroup args
  targetRef <- varE target
  argRefs <- mapM (varE . snd) groups
  call0 <- if null argRefs then return targetRef else expr (AppE targetRef argRefs)
  saves <- mapM saveSlot slots
  call <- foldrM (\b acc -> expr (LetE [b] acc)) call0 saves
  let numbered = indexed args
      (streams, values) = partition (isChannel . snd) numbered
  -- Value arguments are parsed first, so a failure among them starts no
  -- producer. Each streamed argument's producer then runs concurrently with
  -- the target.
  bodyE <- if null streams
    then foldM bindParsed call (reverse numbered)
    else do
      settled <- settleStreams (map fst streams) call
      withStreams <- foldM bindParsed settled (reverse streams)
      foldM bindParsed withStreams (reverse values)
  doE <- expr (DoBlockE bodyE)
  let lamVars = concatMap fst groups ++ concat [[var i "ws", var i "wp"] | i <- slots]
  lamE <- if null lamVars then return doE else expr (LamE lamVars doE)
  expr (AssE (parseEntryName target) lamE [])
  where
    expr = freshExprSpan sp
    varE v = expr (VarE defaultValue v)
    var :: Int -> Text -> EVar
    var i part = EV (parseEntryPrefix <> part <> "_" <> T.pack (show i))

    -- the entry's parameters standing for argument i, and the variable
    -- holding its value when the target is called
    paramGroup i (_, Nothing) = ([var i "x"], var i "x")
    paramGroup i (d, Just kind) =
      let sels = [ var i ("s" <> T.pack (show k)) | k <- [0 .. length (docParse d) - 1] ]
          stage = case kind of
            ParseStream True _ -> [var i "g"]
            _ -> []
       in (sels ++ [var i "t", var i "p"] ++ stage, var i "v")

    isChannel (_, Just (ParseStream False _)) = True
    isChannel _ = False

    -- Save parsed argument i to the path in its slot when the slot's flag is
    -- set, before the target runs. A failed save fails the run.
    saveSlot i = do
      flag <- varE (var i "ws")
      path <- varE (var i "wp")
      value <- varE (var i "v")
      level <- expr (IntE 0)
      saveE <- expr (IntrinsicE IntrSave [level, path, value]) >>= expr . EvalE
      unitE <- expr UniE
      let errOf tryE = do
            errName <- expr (StrE BT.tryErrCtor)
            zeroIdx <- expr (IntE 0)
            expr (IntrinsicE IntrCtorField [tryE, errName, zeroIdx])
          okV = EV (BT.doDiscardPrefix <> parseEntryPrefix <> "wok_" <> T.pack (show i))
      checked <- bindOkWith saveE errOf okV saveE unitE
      thenE <- expr (DoBlockE checked)
      elseE <- expr UniE >>= expr . DoBlockE
      forced <- expr (IfE flag thenE elseE) >>= expr . EvalE
      return (EV (BT.doDiscardPrefix <> parseEntryPrefix <> "w_" <> T.pack (show i)), forced)

    -- Run the target, then settle every streamed argument in argument
    -- order (each settle releases its channel, so all run before any
    -- failure is raised). A parse failure the target read wins; otherwise
    -- the target's own failure is re-raised as it was caught.
    settleStreams is call = do
      let rV = EV (parseEntryPrefix <> "r")
          okV = EV (parseEntryPrefix <> "ok")
          zV i = EV (parseEntryPrefix <> "z_" <> T.pack (show i))
          okZ i = EV (BT.doDiscardPrefix <> parseEntryPrefix <> "zok_" <> T.pack (show i))
          rawMsg tryE = do
            errName <- expr (StrE BT.tryErrCtor)
            zeroIdx <- expr (IntE 0)
            expr (IntrinsicE IntrCtorField [tryE, errName, zeroIdx])
      ref <- varE rV
      callDo <- expr (DoBlockE call)
      tryCall <- expr (IntrinsicE IntrTry [callDo]) >>= expr . EvalE
      settles <- forM is $ \i -> do
        s <- varE (var i "v") >>= \h -> expr (IntrinsicE IntrSettle [h])
        e <- expr (DoBlockE s)
        t <- expr (IntrinsicE IntrTry [e]) >>= expr . EvalE
        return (zV i, t)
      result <- varE okV
      checkedR <- varE rV >>= \r -> bindOkWith ref rawMsg okV r result
      checked <- foldrM
        (\i acc -> varE (zV i) >>= \z -> bindOkWith ref rawMsg (okZ i) z acc)
        checkedR is
      foldrM (\b acc -> expr (LetE [b] acc)) checked ((rV, tryCall) : settles)

    bindParsed rest (_, (_, Nothing)) = return rest
    bindParsed rest (i, (d, Just kind)) = do
      unpackE <- varE (var i "p") >>= \p -> expr (IntrinsicE IntrUnpack [p])
      chain <- foldM
        (\elseE (k, ps) -> do
            c <- varE (var i ("s" <> T.pack (show k)))
            readE <- readWith i kind k ps
            expr (IfE c readE elseE))
        unpackE
        (reverse (indexed (docParse d)))
      forced <- expr (EvalE chain)
      expr (LetE [(var i "v", forced)] rest)

    -- read argument i with format k: a do-block of type <IO> T
    readWith i kind k ps = do
      let note = "in `@parse " <> psName ps <> "=" <> unEVar (psHandler ps)
                 <> "` on argument " <> T.pack (show (i + 1)) <> " of `" <> unEVar cmd <> "`:"
          fresh e = do
            x@(ExprI ix _) <- expr e
            State.modify (\st -> st { dsErrorNotes = Map.insert ix note (dsErrorNotes st) })
            return x
          nm part = EV (parseEntryPrefix <> part <> "_" <> T.pack (show i) <> "_" <> T.pack (show k))
          lets bs e = foldrM (\b acc -> fresh (LetE [b] acc)) e bs
          -- the handler failure frame, from the Err of a failed Try
          failMsg tryE = do
            errName <- fresh (StrE BT.tryErrCtor)
            zeroIdx <- fresh (IntE 0)
            errMsg <- fresh (IntrinsicE IntrCtorField [tryE, errName, zeroIdx])
            pat <- fresh (PatE (PatternText (parseFailurePrefix i) [parseFailureSuffix]))
            fresh (AppE pat [errMsg])
          openStage = do
            g <- varE (var i "g")
            o <- fresh (IntrinsicE IntrOpen [g])
            fresh (EvalE o)
      hRef <- fresh (VarE defaultValue (psHandler ps))
      tok <- fresh (VarE defaultValue (var i "t"))
      case kind of
        ParseStream False a -> do
          -- A channel, and its producer started on it: the handler run on
          -- the channel's writing end, which it closes once the handler
          -- succeeds.
          let (oV, rV, cV) = (nm "o", nm "r", nm "h")
              closeV = EV (BT.doDiscardPrefix <> unEVar (nm "c"))
              okV = EV (BT.doDiscardPrefix <> unEVar (nm "e"))
              spawnV = EV (BT.doDiscardPrefix <> unEVar (nm "w"))
              handlerT = FunU [BT.strU, FunU [BT.listU a] (EffectU ioEffectSet BT.unitU)]
                              (EffectU ioEffectSet BT.unitU)
              streamT = AppU (VarU BT.istreamVar) [a]
          hAnn <- fresh (AnnE hRef handlerT)
          oRef <- fresh (VarE defaultValue oV)
          zeroE <- fresh (IntE 0)
          sink <- mkWriteSink True hRef zeroE oRef
          tryBind <- fresh (AppE hAnn [tok, sink]) >>= fresh . IntrinsicE IntrTry . (: []) >>= fresh . EvalE
          closeO <- fresh (VarE defaultValue oV) >>= fresh . IntrinsicE IntrClose . (: []) >>= fresh . EvalE
          unitE <- fresh UniE
          rRef <- fresh (VarE defaultValue rV)
          producer <- lets [(closeV, closeO)] unitE
            >>= bindOkWith hRef failMsg okV rRef
            >>= lets [(rV, tryBind)]
            >>= fresh . DoBlockE
            >>= fresh . LamE [oV]
          chan <- fresh (IntrinsicE IntrChannel [])
            >>= \c -> fresh (AnnE c (EffectU ioEffectSet streamT))
            >>= fresh . EvalE
          spawnE <- fresh (VarE defaultValue cV)
            >>= \c -> fresh (IntrinsicE IntrSpawn [c, producer])
            >>= fresh . EvalE
          cRet <- fresh (VarE defaultValue cV) >>= \c -> fresh (AnnE c streamT)
          fresh . DoBlockE =<< lets [(cV, chan), (spawnV, spawnE)] cRet
        ParseStream isFile a -> do
          let (oV, rV, sV) = (nm "o", nm "r", nm "h")
              closeV = EV (BT.doDiscardPrefix <> unEVar (nm "c"))
              okV = EV (BT.doDiscardPrefix <> unEVar (nm "e"))
              handlerT = FunU [BT.strU, FunU [BT.listU a] (EffectU ioEffectSet BT.unitU)]
                              (EffectU ioEffectSet BT.unitU)
              openedT = if isFile then AppU (VarU BT.ifileVar) [BT.listU a]
                                  else AppU (VarU BT.istreamVar) [a]
          hAnn <- fresh (AnnE hRef handlerT)
          oRef <- fresh (VarE defaultValue oV)
          zeroE <- fresh (IntE 0)
          sink <- mkWriteSink True hRef zeroE oRef
          tryBind <- fresh (AppE hAnn [tok, sink]) >>= fresh . IntrinsicE IntrTry . (: []) >>= fresh . EvalE
          closeO <- fresh (VarE defaultValue oV) >>= fresh . IntrinsicE IntrClose . (: []) >>= fresh . EvalE
          -- the stream is read back from the stage once the producer succeeded
          sPinned <- do
            sRef <- fresh (VarE defaultValue sV)
            pinned <- fresh (VarE defaultValue sV) >>= \s1 -> fresh (AnnE s1 openedT)
            fresh (LetE [(sV, pinned)] sRef)
          readBack <- openStage >>= \o -> bindOkFrom hRef sV o sPinned
          rRef <- fresh (VarE defaultValue rV)
          checked <- bindOkWith hRef failMsg okV rRef readBack
          body <- lets [(rV, tryBind), (closeV, closeO)] checked
          openO <- openStage
          fresh . DoBlockE =<< bindOkFrom hRef oV openO body
        _ -> do
          let rV = nm "r"
              vV = nm "v"
              (resultT, wrapOpt) = case kind of
                ParseOptional t -> (t, True)
                ParseValue t -> (t, False)
          hAnn <- fresh (AnnE hRef (FunU [BT.strU] (EffectU ioEffectSet resultT)))
          tryBind <- fresh (AppE hAnn [tok]) >>= fresh . IntrinsicE IntrTry . (: []) >>= fresh . EvalE
          result <- do
            v <- fresh (VarE defaultValue vV)
            if wrapOpt then fresh (AnnE v (OptionalU resultT)) else return v
          rRef <- fresh (VarE defaultValue rV)
          checked <- bindOkWith hRef failMsg vV rRef result
          fresh . DoBlockE =<< lets [(rV, tryBind)] checked

-- | A handler failure travels to the nexus as a thrown message framed by
-- these markers: @\x01<argument index>\x1f<message>\x02@. The nexus finds the
-- frame anywhere in the error text a pool returns, since each pool wraps a
-- message in its own context.
parseFailurePrefix :: Int -> Text
parseFailurePrefix i = "\x01" <> T.pack (show i) <> "\x1f"

parseFailureSuffix :: Text
parseFailureSuffix = "\x02"

-- | Order a formatter handler's argument sources for application: the payload
-- ('ArgValue') is appended last unless the user placed it explicitly, so an
-- empty list becomes @[ArgValue]@ (the handler applied to the payload alone).
orderPayloadArg :: [ArgSource] -> [ArgSource]
orderPayloadArg srcs
  | ArgValue `elem` srcs = srcs
  | otherwise            = srcs <> [ArgValue]

-- | Build a formatter handler's applied-argument list, given how to render each
-- 'ArgSource'. The payload ordering is shared ('orderPayloadArg'); the bare and
-- streaming synthesis paths differ only in the renderer (fresh-id source,
-- positional binder, and whether '@offset' is available).
buildArgs :: (ArgSource -> D ExprI) -> [ArgSource] -> D [ExprI]
buildArgs render = mapM render . orderPayloadArg

-- | Bare-path renderer: 'ArgPos' n references the (n-1)th of the synthesized
-- lambda's positional params; 'ArgValue' is the pre-built payload; '@offset' is
-- invalid outside the streaming path.
buildHandlerArgs :: Span -> [EVar] -> ExprI -> [ArgSource] -> D [ExprI]
buildHandlerArgs sp lamVars valueExpr = buildArgs render
  where
    render (ArgPos n) = freshExprSpan sp (VarE defaultValue (lamVars !! (n - 1)))
    render ArgValue = return valueExpr
    render ArgOffset =
      dfail (startPos sp)
        "internal: `@offset` is not valid in a non-streaming formatter"

-- | Streaming-path renderer: the payload and offset are named 'EVar's already
-- bound in the surrounding do-block. 'ArgPos' n references the parent's
-- (n-1)th parameter, 'ArgValue' the payload @valueVar@, 'ArgOffset' the @tell
-- binding @mOffVar@.
buildStreamArgs :: ExprI -> [EVar] -> Maybe EVar -> EVar -> [ArgSource] -> D [ExprI]
buildStreamArgs ref params mOffVar valueVar = buildArgs render
  where
    render (ArgPos n) = case drop (n - 1) params of
      (p : _) -> freshExprFrom ref (VarE defaultValue p)
      [] -> dfail (Pos 0 0 "") "internal: `$N` beyond the parent's parameters"
    render ArgValue = freshExprFrom ref (VarE defaultValue valueVar)
    render ArgOffset = case mOffVar of
      Just off -> freshExprFrom ref (VarE defaultValue off)
      Nothing -> dfail (Pos 0 0 "") "internal: `@offset` used without an offset binding"

-- | Add the given mangled symbols to a module's ExportMany. Fresh IDs
-- are allocated per symbol. ExportAll needs no update (it already
-- covers every top-level definition).
addToExport :: [EVar] -> ExprI -> D ExprI
addToExport mangleds (ExprI i (ExpE (ExportMany syms groups))) = do
  newItems <- mapM
    (\ev -> do fid <- freshIdPos (Pos 0 0 ""); return (fid, TermSymbol ev))
    mangleds
  let syms' = Set.union syms (Set.fromList newItems)
  return (ExprI i (ExpE (ExportMany syms' groups)))
addToExport _ e = return e

-- | Whether a command's result, after all of its arguments, is a suspension.
returnIsEffectful :: TypeU -> Bool
returnIsEffectful t = case snd (uncurryU t) of
  EffectU _ _ -> True
  _ -> False

-- | The number of arguments a command takes, however its type groups them.
sigArity :: TypeU -> Int
sigArity = length . fst . uncurryU

--------------------------------------------------------------------
-- Utility
--------------------------------------------------------------------

-- concatMapM is imported from Morloc.Internal via Morloc.Namespace.Prim
