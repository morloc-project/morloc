{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Docstrings
Description : Generate CLI help text and argument documentation for exported functions
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Processes docstring annotations from type signatures into the final
'MDoc' records used by the nexus for @--help@ output, including argument
names, default values, metavars, and CLI option flags.
-}
module Morloc.CodeGenerator.Docstrings
  ( processDocstrings
  , argLocPrefix
  -- * Published argument keys
  , argKey
  , cliOptKey
  -- * CLI shape validation
  , ArgShape (..)
  , StrShape (..)
  , ListPipeline (..)
  , LineFileMode (..)
  , BytesVariant (..)
  , InlineBytesVariant (..)
  , validateArgShape
  , validateCmdArg
  , resolveNestedTypes
  , fieldEncodings
  , returnEncoding
  , shapeName
  , underOptional
  ) where

import Morloc.Data.Zip (indexedFrom, zipSame, zipWithSame, zipWithSameM)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Morloc.BaseTypes as MBT
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Serial (WireScalar (..), WireShape (..), isFixedWidthShape)
import Morloc.Data.Doc
import Data.Word (Word8)
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE

-- Most of the transmogrification of docstrings occurs in the parser, but there
-- are some limitations there since the types are not yet known. If a type in a
-- function signature is labeled as `unrolled: true`, then the standard
-- positional argument should be replaced with a group of arguments for every
-- field in the record. But the type signature for the function will have only
-- the name of the type, not the details.
--
-- In addition to unrolling arguments, docstring information can be inherited
-- even for non-record types. The main use case for this is defining a type that
-- has a description and short/long option terms that are reused across function
-- signatures.
--
-- This top-level function collects docstring info and passes it to `processArgDoc`
processDocstrings ::
  AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a, CmdDocSet)
processDocstrings e@(AnnoS (Idx i t) _ _) = do
  sgmap <- MM.gets stateSignatures
  argdoc <- case GMap.lookup i sgmap of
    (GMapJust (Monomorphic (TermTypes (Just et) _ _))) -> return $ edocs et
    (GMapJust (Polymorphic _ _ et)) -> return $ edocs et
    _ -> case t of
      (FunT ts _) -> return $ ArgDocSig defaultValue (take (length ts) (repeat defaultValue)) defaultValue
      _ -> return $ ArgDocAlias defaultValue
  -- Declaration-level docstrings take precedence over signature docstrings
  -- for the command-level description.
  declDocs <- lookupDeclDocs i
  let argdoc' = case declDocs of
        [] -> argdoc
        ls -> overrideCmdDocLines ls argdoc
  doc <- processArgDoc i t argdoc'
  return (e, doc)

-- | Look up the declaration-level docstring for the term at a given index.
-- Returns an empty list if no declaration docstring exists.
lookupDeclDocs :: Int -> MorlocMonad [Text]
lookupDeclDocs i = do
  nameMap <- MM.gets stateName
  case Map.lookup i nameMap of
    Nothing -> return []
    Just name -> do
      termDocs <- MM.gets stateTermDocs
      return $ Map.findWithDefault [] name termDocs

-- | Override the command-level docLines while preserving all other docstring
-- fields (argument docs, return docs, metavars, etc.).
overrideCmdDocLines :: [Text] -> ArgDoc -> ArgDoc
overrideCmdDocLines ls (ArgDocSig cmd args ret) =
  ArgDocSig (cmd { docLines = ls }) args ret
overrideCmdDocLines ls (ArgDocRec vars fields) =
  ArgDocRec (vars { docLines = ls }) fields
overrideCmdDocLines ls (ArgDocAlias vars) =
  ArgDocAlias (vars { docLines = ls })
overrideCmdDocLines ls (ArgDocData vars ctors) =
  ArgDocData (vars { docLines = ls }) ctors

-- | A "In <module>:<function>, " prefix used to locate a faulty argument
-- in diagnostics. Falls back gracefully when the module or term name is
-- unavailable at this stage.
argLocPrefix :: Int -> MorlocMonad MDoc
argLocPrefix i = do
  mmod <- MM.gets stateModuleName
  mfun <- Map.lookup i <$> MM.gets stateName
  return $ case (mmod, mfun) of
    (Just m, Just f) -> "In " <> pretty m <> ":" <> pretty f <> ", "
    (Just m, Nothing) -> "In module " <> pretty m <> ", "
    (Nothing, Just f) -> "In " <> pretty f <> ", "
    (Nothing, Nothing) -> ""

-- | Expand every named type inside a type, not only the one at its head.
--
-- 'reduceArgDoc' walks the head so a docstring written on an alias
-- reaches the use site, and stops there on purpose: docstring
-- inheritance has no sensible meaning for a name buried inside a list,
-- and two different records in one tuple would both claim the slot.
--
-- Type resolution has no such problem, and needs to go all the way
-- down. A record reached through a list is exactly as opaque to a
-- caller as one at the head -- more so, since it is the shape they will
-- actually be handed -- and a transparent alias nested inside a tuple
-- names a shape the help then never defines.
--
-- A record keeps its name: expanding it to a 'NamT' attaches the field
-- layout while still printing as @Hit@, which is what a caller wants to
-- read once the fields are defined beneath the argument list. A
-- transparent alias has no name worth keeping and becomes its target.
resolveNestedTypes :: Type -> MorlocMonad Type
resolveNestedTypes = go []
  where
    lookupName :: TVar -> MorlocMonad (Maybe [([Either (TVar, Kind) TypeU], TypeU, ArgDoc, Bool, TypedefKind)])
    lookupName v = Map.lookup v <$> MM.getGeneralScope

    go :: [Text] -> Type -> MorlocMonad Type
    go seen t = case t of
      VarT v
        | render (pretty v) `elem` seen -> return t
        | otherwise -> do
            entry <- lookupName v
            let seen' = render (pretty v) : seen
            case entry of
              -- Record-newtype: attach the layout, keep the name.
              (Just [(_, typeOf -> parent@(NamT _ _ _ _), _, _, TypedefNewtype)]) ->
                go seen' parent
              -- Other newtypes, primitives and `data` types are opaque by
              -- design: there is no parent to walk into.
              (Just [(_, _, _, _, TypedefNewtype)]) -> return t
              (Just [(_, _, _, _, TypedefPrimitive)]) -> return t
              (Just [(_, _, _, _, TypedefEnum)]) -> return t
              (Just [(_, typeOf -> parent, _, _, TypedefAlias)]) -> go seen' parent
              _ -> return t
      AppT f as -> do
        as' <- mapM (traverse (go seen)) as
        entry <- case f of
          VarT v | render (pretty v) `notElem` seen -> lookupName v
          _ -> return Nothing
        case (f, entry) of
          -- A parameterized alias is applied by substituting the arguments
          -- into its body, which is then resolved like a type written in
          -- place: `Pair Int` with `type Pair a = (a, a)` is `(Int, Int)`.
          (VarT v, Just [(vs, body, _, _, TypedefAlias)])
            | length vs == length as' ->
                -- substituted before erasure, so a Nat or Str argument
                -- reaches the body (DIM-8)
                go (render (pretty v) : seen)
                  (typeOf (instantiateParams [(p, argU x) | (p, x) <- paramPairs vs as'] body))
          _ -> bindNamed <$> go seen f <*> pure as'
      FunT as b -> FunT <$> mapM (go seen) as <*> go seen b
      NamT o v ps fields -> do
        let seen' = render (pretty v) : seen
        ps' <- mapM (traverse (go seen')) ps
        fields' <- mapM (\(k, ft) -> (,) k <$> go seen' ft) fields
        return (NamT o v ps' fields')
      EffectT es b -> EffectT es <$> go seen b
      OptionalT b -> OptionalT <$> go seen b
      _ -> return t

    -- Resolving the head of an application yields a named type's
    -- declaration, which is generic: its slots still hold the parameters
    -- it was declared with. Binding the arguments there is what makes an
    -- applied record print as it was written, `Box Int`, rather than as
    -- an application of a generic head to an argument, `(Box a) Int`.
    --
    -- The field layout is deliberately left generic. It is the type's
    -- definition, emitted once per name and showing where each parameter
    -- goes, and an applied definition cannot be inverted -- the instance
    -- is recorded per use site by the rendered type and the wire schema.
    bindNamed (NamT o v ps fields) as
      | length ps == length as = NamT o v as fields
    bindNamed f as = AppT f as

-- dispatch docstring info for each argument to `processArgDoc`
processArgDoc :: Int -> Type -> ArgDoc -> MorlocMonad CmdDocSet
processArgDoc i (FunT ts t) (ArgDocSig cmddoc argdocs0 retdoc) = do
  -- one doc per argument of the type: missing ones default, extras are dropped
  let argdocs = take (length ts) (argdocs0 <> repeat defaultValue)
  reduced <- zipWithSameM (reduceArgDoc i) ts (map ArgDocAlias argdocs)
  resolved <- mapM (\(t0, a) -> (\t' -> (t', a)) <$> resolveNestedTypes t0) reduced
  loc <- argLocPrefix i
  validateCommandLevelDirectives loc cmddoc
  mapM_ (rejectAuthoredMime loc) (cmddoc : retdoc : argdocs)
  cmdargs <-
    sequence
      [ makeCmdArg (loc <> "argument #" <> pretty n) t' a'
      | (n, (t', a')) <- indexedFrom 1 resolved
      ]
  validateManyOrdering loc cmdargs
  validateFlagRevCollisions loc cmdargs
  validatePositionalNames loc cmdargs
  -- After the two per-category checks: they leave collisions that cross
  -- categories, which are just as fatal to the machine-readable views.
  validateArgKeys loc cmdargs
  validateStdinArg loc cmdargs
  validateOptionalOrdering loc cmdargs
  (t0, retdoc') <- reduceArgDoc i t (ArgDocAlias retdoc)
  t' <- resolveNestedTypes t0
  return $
    CmdDocSet
      { cmdDocDesc = docLines cmddoc
      , cmdDocName = docName cmddoc
      , cmdDocArgs = cmdargs
      , cmdDocRet = (t', getReturnDesc retdoc' (docReturn cmddoc))
      , cmdDocRetMime = getReturnMime retdoc'
      , cmdDocRetEncoding = docEncoding (argDocTop retdoc')
      , cmdDocTerminals = docWith cmddoc
      , cmdDocEpilogues = docEpilogues cmddoc
      }
processArgDoc i t (ArgDocSig cmddoc [] retdoc) = do
  loc <- argLocPrefix i
  validateCommandLevelDirectives loc cmddoc
  mapM_ (rejectAuthoredMime loc) [cmddoc, retdoc]
  (t', retdoc') <- reduceArgDoc i t (ArgDocAlias retdoc)
  return $
    CmdDocSet
      { cmdDocDesc = docLines cmddoc
      , cmdDocName = docName cmddoc
      , cmdDocArgs = []
      , cmdDocRet = (t', getReturnDesc retdoc' (docReturn cmddoc))
      , cmdDocRetMime = getReturnMime retdoc'
      , cmdDocRetEncoding = docEncoding (argDocTop retdoc')
      , cmdDocTerminals = docWith cmddoc
      , cmdDocEpilogues = docEpilogues cmddoc
      }
processArgDoc i t (ArgDocAlias r) = do
  loc <- argLocPrefix i
  validateCommandLevelDirectives loc r
  rejectAuthoredMime loc r
  -- A nullary command's return type is still an alias chain that may carry a
  -- `@mime` (e.g. `logo :: PNG`). Reduce it so the media type is inherited
  -- and the reported type is the one the caller actually receives; a
  -- transparent alias names nothing a CLI user can act on.
  (t', r') <- reduceArgDoc i t (ArgDocAlias r)
  return $
    CmdDocSet
      { cmdDocDesc = docLines r
      , cmdDocName = docName r
      , cmdDocArgs = []
      , cmdDocRet = (t', [])
      , cmdDocRetMime = getReturnMime r'
      , cmdDocRetEncoding = docEncoding (argDocTop r')
      , cmdDocTerminals = []
      , cmdDocEpilogues = docEpilogues r
      }
processArgDoc i t r = do
  (t', r') <- reduceArgDoc i t r
  case (t', r') of
    (NamT _ _ _ ts, ArgDocRec args entries) -> do
      loc <- argLocPrefix i
      validateCommandLevelDirectives loc args
      cmdargs <-
        sequence
          [ makeCmdArg (loc <> "field " <> pretty k) ty (ArgDocAlias dv)
          | ((k, ty), (_, dv)) <- zipSame ts entries
          ]
      return $
        CmdDocSet
          { cmdDocDesc = docLines args
          , cmdDocName = docName args
          , cmdDocArgs = cmdargs
          , cmdDocRet = (t', [])
          , cmdDocRetMime = Nothing
          , cmdDocRetEncoding = Nothing
          , cmdDocTerminals = []
          , cmdDocEpilogues = []
          }
    _ -> MM.throwCompilerBug "Expected a record type with docstrings but found a non-record type"

-- | Reject argument-only directives that appear at the command /
-- function level (i.e. on the docstring lines above `name ::`
-- instead of inside the signature next to a specific type). Without
-- this check the directive is silently dropped: `@many`
-- above a function only affects the command's metadata record,
-- never any argument, so the user's intent never reaches the
-- manifest.
validateCommandLevelDirectives :: MDoc -> ArgDocVars -> MorlocMonad ()
validateCommandLevelDirectives loc r =
  mapM_ check
    [ ("many",        isJust (docMany r))
    , ("unroll",      isJust (docUnroll r))
    , ("default",     isJust (docDefault r))
    , ("metavar",     isJust (docMetavar r))
    , ("arg",         isJust (docArg r))
    , ("true",        isJust (docTrue r))
    , ("false",       isJust (docFalse r))
    , ("source",      isJust (docSource r))
    , ("form",        isJust (docForm r))
    , ("check",       not (null (docChecks r)))
    , ("list.source", isJust (docListSource r))
    , ("list.form",   isJust (docListForm r))
    , ("list.check",  not (null (docListChecks r)))
    ]
  where
    check :: (Text, Bool) -> MorlocMonad ()
    check (name, True) = MM.throwRejected $
      loc <> "docstring directive '" <> pretty name <> "' cannot be used"
        <> " to describe a function; it applies to a specific argument and"
        <> " must appear inside the signature."
    check (_, False) = return ()

-- | `@mime` attaches a media type to a TYPE; it is meaningless on a function,
-- argument, or return signature (where it is silently ignored -- only a return
-- type's `@mime` is consumed, via 'reduceArgDoc'). Reject the misplacement so it
-- is a clear error rather than a no-op.
rejectAuthoredMime :: MDoc -> ArgDocVars -> MorlocMonad ()
rejectAuthoredMime loc r = case docMime r of
  Just _ -> MM.throwRejected $
    loc <> "docstring directive '@mime' can only be attached to a type"
      <> " definition, not to a function, argument, or return."
  Nothing -> return ()

-- | The `@encoding` a signature's return carries, written on it or through
-- its type's aliases.
returnEncoding :: Int -> EType -> MorlocMonad (Maybe JsonEncoding)
returnEncoding i et = case edocs et of
  ArgDocSig _ _ retdoc -> do
    let rt = case typeOf (etype et) of
          FunT _ r -> r
          r -> r
    (_, d) <- reduceArgDoc i rt (ArgDocAlias retdoc)
    return (docEncoding (argDocTop d))
  _ -> return Nothing

-- | The record fields JSON writers give another form (WIRE-13): each field
-- whose docstring, or whose type's alias chain, carries `@encoding`.
fieldEncodings :: Int -> TVar -> MorlocMonad [(Key, JsonEncoding)]
fieldEncodings i v = do
  scope <- MM.getGeneralScope
  case Map.lookup v scope of
    Just [(_, typeOf -> NamT _ _ _ fields, ArgDocRec _ rs, _, TypedefNewtype)] -> do
      let fieldEncoding (k, t) (_, r) = do
            (_, d) <- reduceArgDocFrom (Set.singleton v) i t (ArgDocAlias r)
            return (k, docEncoding (argDocTop d))
      encs <- zipWithSameM fieldEncoding fields rs
      return [(k, e) | (k, Just e) <- encs]
    Just (_ : _ : _) -> MM.throwRejected $ "Multiple definitions for record '" <> pretty (unTVar v) <> "'"
    _ -> return []

getReturnDesc :: ArgDoc -> Maybe Text -> [Text]
getReturnDesc _ (Just ret) = [ret]
getReturnDesc (ArgDocRec r _) _ = docLines r
getReturnDesc (ArgDocSig r _ _) _ = docLines r
getReturnDesc (ArgDocAlias r) _ = docLines r
getReturnDesc (ArgDocData r _) _ = docLines r

-- | The media type of a return value, inherited from a `@mime`-annotated
-- return type alias by 'reduceArgDoc'. Nothing when the return type carries
-- no media type.
getReturnMime :: ArgDoc -> Maybe Text
getReturnMime (ArgDocRec r _) = docMime r
getReturnMime (ArgDocSig r _ _) = docMime r
getReturnMime (ArgDocAlias r) = docMime r
getReturnMime (ArgDocData r _) = docMime r

reduceArgDoc :: Int -> Type -> ArgDoc -> MorlocMonad (Type, ArgDoc)
reduceArgDoc = reduceArgDocFrom Set.empty

-- | The walk proper, carrying the record names already entered. A record
-- may hold itself through an optional field, and a cycle walked here would
-- never end: a name met again is left as it stands, its documentation
-- having been collected the first time.
reduceArgDocFrom :: Set.Set TVar -> Int -> Type -> ArgDoc -> MorlocMonad (Type, ArgDoc)
reduceArgDocFrom seen i t@(VarT v) arg
  | Set.member v seen = return (t, arg)
  | otherwise = do
  scope <- MM.getGeneralScope
  case Map.lookup v scope of
    -- Record-newtype: declared via @record Foo where { ... }@. The body
    -- is a 'NamU' carrying the record-level and field-level
    -- docstrings; non-record newtypes are opaque (their docstring is
    -- their own). Walk into the NamU so the CLI flag derivation sees
    -- the per-field @arg:@/@metavar:@/@default:@ directives.
    (Just [(_, typeOf -> parentType@(NamT _ _ _ _), parentArg, _, TypedefNewtype)]) ->
      inheritArgDoc arg parentArg >>= reduceArgDocFrom (Set.insert v seen) i parentType
    -- Newtype and primitive boundaries otherwise stop inheritance:
    -- their docstring is their own, the wire-parent's (if any) is not
    -- consulted.
    (Just [(_, _, _, _, TypedefNewtype)]) -> return (t, arg)
    (Just [(_, _, _, _, TypedefPrimitive)]) -> return (t, arg)
    -- A `data` type's scope body is its constructor table, not a parent
    -- type, so reduction stops here; but its own docstring, and its
    -- constructors', reach the use site the way a record's fields' do.
    (Just [(_, _, parentArg, _, TypedefEnum)]) -> do
      arg' <- inheritArgDoc arg parentArg
      return (t, arg')
    (Just [(_, typeOf -> parentType, parentArg, _, TypedefAlias)]) ->
      inheritArgDoc arg parentArg >>= reduceArgDocFrom (Set.insert v seen) i parentType
    (Just _) -> MM.throwRejected $ "Multiple definitions for type alias '" <> pretty (unTVar v) <> "'"
    Nothing -> return (t, arg)
  where
    inheritArgDoc :: ArgDoc -> ArgDoc -> MorlocMonad ArgDoc
    inheritArgDoc (ArgDocAlias r1) (ArgDocAlias r2) = do
      checkMimeConflict r1 r2
      return $ ArgDocAlias (inheritArgDocVars r1 r2)
    inheritArgDoc (ArgDocAlias r1) (ArgDocRec r2 rs) = do
      checkMimeConflict r1 r2
      return $ ArgDocRec (inheritArgDocVars r1 r2) rs
    inheritArgDoc (ArgDocAlias r1) (ArgDocData r2 cs) = do
      checkMimeConflict r1 r2
      return $ ArgDocData (inheritArgDocVars r1 r2) cs
    inheritArgDoc _ _ = MM.throwRejected $ "Cannot inherit docstrings for type alias '" <> pretty (unTVar v) <> "'"

    -- A media type is authoritative: a single value cannot be labeled two
    -- ways. If the use site (accumulated across an alias chain) and the alias
    -- definition both declare a media type and they DIFFER, that is a
    -- contradiction and must fail, not be resolved first-wins.
    checkMimeConflict :: ArgDocVars -> ArgDocVars -> MorlocMonad ()
    checkMimeConflict r1 r2 = case (docMime r1, docMime r2) of
      (Just a, Just b)
        | a /= b -> MM.throwRejected $
            "Conflicting media types for type alias '" <> pretty (unTVar v)
              <> "': '" <> pretty a <> "' and '" <> pretty b <> "'"
      _ -> return ()

reduceArgDocFrom seen i (NamT o v ps (map snd -> ts)) (ArgDocRec arg rs) = do
  -- A field's reduced doc keeps whatever shape its type gave it (a `data`
  -- field carries its constructors, a record field its own fields); the
  -- entry keeps the field-level variables from any of them.
  let reduceField t (k, r) = do
        (t', d) <- reduceArgDocFrom (Set.insert v seen) i t (ArgDocAlias r)
        return ((k, t'), (k, argDocTop d))
  entries <- zipWithSameM reduceField ts rs
  return (NamT o v ps (map fst entries), ArgDocRec arg (map snd entries))
-- An alias applied to types inherits as a bare alias does (DOC-3); its
-- body, with the arguments in place, is reduced for the aliases it names.
reduceArgDocFrom seen i t@(AppT (VarT v) _) (ArgDocAlias r)
  | Set.member v seen = return (t, ArgDocAlias r)
  | otherwise = do
      scope <- MM.getGeneralScope
      case (Map.lookup v scope, TE.expandHeadOnly scope (type2typeu t)) of
        (Just [(_, _, ArgDocAlias parent, _, TypedefAlias)], Just body) -> do
          case (docMime r, docMime parent) of
            (Just a, Just b)
              | a /= b -> MM.throwRejected $
                  "Conflicting media types for type alias '" <> pretty (unTVar v)
                    <> "': '" <> pretty a <> "' and '" <> pretty b <> "'"
            _ -> return ()
          (_, d) <- reduceArgDocFrom (Set.insert v seen) i (typeOf body) (ArgDocAlias (inheritArgDocVars r parent))
          return (t, ArgDocAlias (argDocTop d))
        _ -> return (t, ArgDocAlias r)
-- An argument that may be omitted is documented as the type it holds.
reduceArgDocFrom seen i (OptionalT t) arg = do
  (t', arg') <- reduceArgDocFrom seen i t arg
  return (OptionalT t', arg')
-- An effectful value is documented as the value it gives.
reduceArgDocFrom seen i (EffectT es t) arg = do
  (t', arg') <- reduceArgDocFrom seen i t arg
  return (EffectT es t', arg')
reduceArgDocFrom _ _ t r = return (t, r)

-- | The variables at the top of any docstring shape.
argDocTop :: ArgDoc -> ArgDocVars
argDocTop (ArgDocAlias r) = r
argDocTop (ArgDocRec r _) = r
argDocTop (ArgDocData r _) = r
argDocTop (ArgDocSig r _ _) = r

makeCmdArg :: MDoc -> Type -> ArgDoc -> MorlocMonad CmdArg
makeCmdArg loc recType@(NamT _ _ _ rs) (ArgDocRec arg entries) = do
  -- Set the metavar default for groups to the record type name
  let typedEntries = zipWithSame (\(k, t) (_, r) -> (k, (t, r))) rs entries
  resolveArgDocVars loc typedEntries recType arg
makeCmdArg loc t (ArgDocRec r _) = resolveArgDocVars loc [] t r
makeCmdArg loc t (ArgDocAlias r) = resolveArgDocVars loc [] t r
makeCmdArg loc t (ArgDocData r ctors)
  | docUnroll r == Just True && not (null (docParse r)) =
      MM.throwRejected $ loc <> " has `@parse`, but an `@unroll` argument cannot be parsed."
  | docUnroll r == Just True = resolveAlt loc t r ctors
  | otherwise = resolveArgDocVars loc [] t r
makeCmdArg _ _ (ArgDocSig _ _ _) = MM.throwRejected "Illegal functional CLI parameter"

resolveArgDocVars :: MDoc -> [(Key, (Type, ArgDocVars))] -> Type -> ArgDocVars -> MorlocMonad CmdArg
resolveArgDocVars loc rs t r
  -- `@parse` reads one value from one path; an argument spread over several
  -- options, or a Bool flag, has no single token to read.
  | not (null (docParse r)) && not (null rs) && docUnroll r == Just True =
      MM.throwRejected $ loc <> " has `@parse`, but an `@unroll` argument cannot be parsed."
  | not (null (docParse r)) && t == VarT MBT.bool =
      MM.throwRejected $ loc <> " has `@parse`, but a Bool argument cannot be parsed."
  -- `@stdin` marks an optional positional that reads stdin when
  -- omitted. It is positional-only and cannot double as an option/flag
  -- or carry a default; those combinations are rejected here so the
  -- error points at the directive rather than a downstream shape clash.
  | isStdin
      && (isJust (docArg r) || isJust (docTrue r) || isJust (docFalse r)) =
      MM.throwRejected $
        loc <> " has `@stdin`, which marks a positional argument; it"
          <> " cannot also carry `@arg`/`@true`/`@false` (those make it an"
          <> " option or flag)."
  | isStdin && docMany r == Just True =
      MM.throwRejected $
        loc <> " cannot combine `@stdin` with `@many`."
  | isStdin && isJust (docDefault r) =
      MM.throwRejected $
        loc <> " cannot combine `@stdin` with `@default`; a stdin"
          <> " positional already defaults to reading stdin when omitted."
  | isStdin && t == VarT MBT.bool =
      MM.throwRejected $
        loc <> " has `@stdin` on a Bool argument; a stdin positional"
          <> " reads a path or the stdin sentinel and must be Str-shaped."
  -- `@default` only makes sense on a flag (true:/false:) or an
  -- option (arg:). On a bare positional it is rejected. An
  -- unrolled record group is exempt: each field carries its own
  -- directives.
  | isJust (docDefault r)
      && isNothing (docArg r)
      && isNothing (docTrue r)
      && isNothing (docFalse r)
      && not (not (null rs) && docUnroll r == Just True) =
      MM.throwRejected $
        loc
          <> " is given a default value, but a positional argument takes"
          <> " its value from the command line and cannot take defaults."
          <> " Either remove the `@default` line, or move the argument off"
          <> " the command line by adding an `@arg` docstring entry"
          <> " (e.g. `@arg -f/--flag`)."
  -- list-of-elements (many) and per-field unroll describe
  -- incompatible CLI shapes for the same slot.
  | docMany r == Just True && docUnroll r == Just True =
      MM.throwRejected $
        loc <> " cannot combine `@many` with `@unroll`."
  | docUnroll r == Just False = resolvePos t r |>> CmdArgPos
  | length rs > 0 && docUnroll r == Just True = resolveGrp loc t r rs
  | t == VarT MBT.bool = resolveFlagCmdArg loc r
  -- Any non-Bool typed argument with `@arg` becomes an option;
  -- `resolveOpt` errors if no `@default` accompanies it.
  | isJust (docArg r) = resolveOpt loc t r |>> CmdArgOpt
  | otherwise = resolvePos t r |>> CmdArgPos
  where
    isStdin = docStdin r == Just True

-- | Unroll a `data`-typed argument into one option per constructor.
--
-- The constructors' field types come from the declaration, since the
-- docstring carries only names and prose. The argument may be left off
-- when its type is optional (the value is then null) or when it declares a
-- default; otherwise exactly one arm is required.
resolveAlt :: MDoc -> Type -> ArgDocVars -> [(Text, ArgDocVars)] -> MorlocMonad CmdArg
resolveAlt loc t r ctorDocs = do
  when (docMany r == Just True) $
    MM.throwRejected $ loc <> " cannot combine `@many` with `@unroll`."
  when (isJust (docArg r)) $
    MM.throwRejected $
      loc <> " cannot combine `@arg` with `@unroll` on a `data` argument;"
        <> " the constructors are the options."
  when (docStdin r == Just True) $
    MM.throwRejected $ loc <> " cannot combine `@stdin` with `@unroll`."
  -- The value is assembled from the arms, so nothing reads a token for the
  -- argument as a whole and the shape directives have nothing to act on.
  when (isJust (docSource r) || isJust (docForm r)
          || not (null (docChecks r)) || isJust (docListSource r)
          || isJust (docListForm r) || not (null (docListChecks r))) $
    MM.throwRejected $
      loc <> ": `@source`, `@form` and `@check` do not apply to an"
        <> " unrolled `data` argument; each constructor's values are read as"
        <> " arguments of their own types"
  scope <- MM.gets stateGeneralTypedefs
  let (isOpt, tv) = case t of
        OptionalT (VarT v) -> (True, Just v)
        VarT v -> (False, Just v)
        _ -> (False, Nothing)
  table <- case tv >>= TE.dataCtors scope . TE.whnf scope . VarU of
    Just cs -> return cs
    Nothing ->
      MM.throwRejected $
        loc <> ": `@unroll` on a `data` argument needs the type's declaration"
          <> " in scope, and `" <> pretty (render (pretty t)) <> "` has none"
  def <- traverse (canonicalCtorDefault t) (docDefault r)
  let docsOf c = fromMaybe defaultValue (lookup c ctorDocs)
      arms =
        [ AltArm
            { altArmCtor = c
            , altArmLong = MT.toLower c
            , altArmFields = map typeOf fieldTs
            , altArmDesc = docLines (docsOf c)
            }
        | (c, fieldTs) <- table
        ]
  -- An arm's option is spelled by its constructor, so a constructor whose
  -- name is one the command line already owns would be unreachable.
  case [altArmCtor a | a <- arms, altArmLong a `elem` reservedLongs] of
    (c : _) ->
      MM.throwRejected $
        loc <> ": constructor `" <> pretty c <> "` would become the option `--"
          <> pretty (MT.toLower c) <> "`, which the command line reserves;"
          <> " rename the constructor"
    [] -> return ()
  return . CmdArgAlt $
    AltDocSet
      { altDocType = t
      , altDocDesc = docLines r
      , altDocName = docName r
      , altDocMetavar = fromMaybe (makeOptMeta t) (docMetavar r)
      , altDocRequired = not isOpt && isNothing def
      , altDocDefault = def
      , altDocArms = arms
      }

resolveGrp :: MDoc -> Type -> ArgDocVars -> [(Key, (Type, ArgDocVars))] -> MorlocMonad CmdArg
resolveGrp loc recType@(NamT _ v _ _) arg argEntries = do
  entries <- mapM resolveRecDocVars argEntries
  return . CmdArgGrp $
    RecDocSet
      { recDocType = recType
      , recDocDesc = docLines arg
      , recDocMetavar = fromMaybe (unTVar v) (docMetavar arg)
      , recDocOpt = docArg arg
      , recDocEntries = entries
      }
  where
    resolveRecDocVars ::
      (Key, (Type, ArgDocVars)) -> MorlocMonad (Key, Either ArgFlagDocSet ArgOptDocSet)
    resolveRecDocVars (k, (t, r))
      | t == VarT MBT.bool = do
          eitherFlag <- resolveFlag (loc <> ", field " <> pretty (unKey k)) r
          case eitherFlag of
            (Right flag) -> return $ (k, Left flag)
            (Left _) -> MM.throwRejected $
              loc <> ", field " <> pretty (unKey k) <> ": non-optional field found in unrolled record"
      | not (null (docParse r)) = MM.throwCompilerBug $
          loc <> ", field " <> pretty (unKey k)
            <> ": a field of an unrolled record carries `@parse`, which the frontend refuses"
      | otherwise = do
          opt <- resolveOpt (loc <> ", field " <> pretty (unKey k)) t r
          return (k, Right opt)
resolveGrp loc _ _ _ = MM.throwRejected $
  loc <> ": cannot unroll a non-record type into CLI argument groups"

-- resolve a boolean into either a flag option or a positional
resolveFlag :: MDoc -> ArgDocVars -> MorlocMonad (Either ArgPosDocSet ArgFlagDocSet)
resolveFlag loc r = do
  -- `@metavar` only makes sense on something with a value. A Bool
  -- positional carries an implicit BOOL metavar; an actual flag
  -- carries none. Reject the latter before constructing the flag.
  when (isJust (docMetavar r) && hasAnyFlagDirective) $
    MM.throwRejected $
      loc <> ": `@metavar` is not allowed on a Bool flag because flags have no value."
        <> " Remove the `@metavar` directive."
  -- A Bool flag's CLI shape is encoded by `@true` / `@false`, not
  -- `@arg`. Reject before the (Nothing, Nothing, Nothing) case
  -- below silently produces a Bool positional and drops the
  -- directive.
  when (isJust (docArg r) && isNothing (docTrue r) && isNothing (docFalse r)) $
    MM.throwRejected $
      loc <> ": a Bool argument cannot use `@arg`. Use `@true <opt>`"
        <> " (default false, the flag turns it on) or `@false <opt>`"
        <> " (default true, the flag turns it off) instead."
  case (docTrue r, docFalse r, (==) "true" <$> docDefault r) of
    -- if no default value is given, make default based on given args
    -- e.g., true: -v/--verbose
    (Just rt, Nothing, Nothing) -> flag rt Nothing False
    -- e.g., false: -q/--quit
    (Nothing, Just rf, Nothing) -> flag rf Nothing True
    -- e.g., true: -v/--verbose
    --       false: -q/--quit
    (Just rt, Just rf, Nothing) -> flag rt (Just rf) False
    -- set default to TRUE
    (Nothing, Just rf, Just True) -> flag rf Nothing True
    (Just rt, Just rf, Just True) -> flag rf (Just rt) True
    -- set default to FALSE
    (Just rt, Nothing, Just False) -> flag rt Nothing False
    (Just rt, Just rf, Just False) -> flag rt (Just rf) False
    -- Noop: the only declared direction agrees with the default,
    -- so flipping the flag would never change the value.
    (Just rt, Nothing, Just True) -> MM.throwRejected $
      loc <> ": `@true " <> pretty (makeArg rt) <> "` combined with `@default true`"
        <> " is a no-op -- supplying the flag never changes the value."
        <> " Remove `@default true` (let the flag turn true on from a false default),"
        <> " or replace `@true` with `@false` (the flag will turn the true default off)."
    (Nothing, Just rf, Just False) -> MM.throwRejected $
      loc <> ": `@false " <> pretty (makeArg rf) <> "` combined with `@default false`"
        <> " is a no-op -- supplying the flag never changes the value."
        <> " Remove `@default false` (let the flag turn false on from a true default),"
        <> " or replace `@false` with `@true` (the flag will turn the false default off)."
    -- handle positional with a given default
    (Nothing, Nothing, Just _) -> MM.throwRejected "Positional argument with default"
    -- handle positional
    (Nothing, Nothing, Nothing) ->
      return . Left $
        ArgPosDocSet
          { argPosDocType = VarT MBT.bool
          , argPosDocName = docName r
          , argPosDocDesc = docLines r
          , argPosDocMetavar = docMetavar r <|> Just "BOOL"
          , argPosDocMany = False
          , argPosDocStdin = False
          , argPosDocSource = docSource r
          , argPosDocForm = docForm r
          , argPosDocChecks = docChecks r
          , argPosDocListSource = docListSource r
          , argPosDocListForm = docListForm r
          , argPosDocListChecks = docListChecks r
          , argPosDocParse = []
          }
  where
    -- "any flag-like directive" -- true/false/default. If none is set
    -- and only metavar: is given, we'd fall through to the Bool
    -- positional branch, where the BOOL metavar IS meaningful. So the
    -- error only fires when the arg actually wants to be a flag.
    hasAnyFlagDirective =
      isJust (docTrue r) || isJust (docFalse r) || isJust (docDefault r) || isJust (docArg r)
    flag :: CliOpt -> Maybe CliOpt -> Bool -> MorlocMonad (Either ArgPosDocSet ArgFlagDocSet)
    flag opt rev def =
      return . Right $
        ArgFlagDocSet
          { argFlagDocDesc = docLines r
          , argFlagDocOpt = opt
          , argFlagDocOptRev = rev
          , argFlagDocDefault = if def then "true" else "false"
          }

resolveFlagCmdArg :: MDoc -> ArgDocVars -> MorlocMonad CmdArg
resolveFlagCmdArg loc r = do
  eitherFlag <- resolveFlag loc r
  case eitherFlag of
    (Right flag) -> return . CmdArgFlag $ flag
    (Left pos) -> return . CmdArgPos $ pos

resolveOpt :: MDoc -> Type -> ArgDocVars -> MorlocMonad ArgOptDocSet
resolveOpt loc t r = do
  let many = docMany r == Just True
  case (docArg r, docDefault r) of
    (Nothing, _) -> MM.throwRejected $ loc <> ": a field of an unrolled record needs an `@arg` naming its option"
    (Just opt, Nothing)
      -- `many` options without an explicit default fall back to "[]".
      | many -> makeOpt many opt "[]"
      | otherwise ->
          MM.throwRejected $
            loc <> ": optional argument " <> pretty (makeArg opt)
              <> " must be given a default value"
    (Just opt, Just def) -> do
      def' <- canonicalCtorDefault t def
      makeOpt many opt def'
  where
    makeOpt many opt def = return $
      ArgOptDocSet
        { argOptDocType = t
        , argOptDocDesc = docLines r
        , argOptDocMetavar = fromMaybe (makeOptMeta t) (docMetavar r)
        , argOptDocMany = many
        , argOptDocArg = opt
        , argOptDocDefault = def
        , argOptDocSource = docSource r
        , argOptDocForm = docForm r
        , argOptDocChecks = docChecks r
        , argOptDocListSource = docListSource r
        , argOptDocListForm = docListForm r
        , argOptDocListChecks = docListChecks r
        , argOptDocParse = docParse r
        }

-- | The long spellings the command line keeps for itself; an arm may not
-- take one, since the built-in wins and the arm can never be given.
reservedLongs :: [Text]
reservedLongs = ["help", "version"]

-- | A `data`-typed option may give its default as the bare constructor
-- name, matched without regard to case, the way the value is typed on the
-- command line. Only an argument-free constructor is a value on its own; a
-- payload-bearing one is left as written, for the JSON check to name. The
-- stored default is the constructor's own spelling as a JSON string, which
-- is what every reader of the manifest expects.
canonicalCtorDefault :: Type -> Text -> MorlocMonad Text
canonicalCtorDefault t def = do
  scope <- MM.gets stateGeneralTypedefs
  let bare = MT.strip def
      ctorsOf = TE.dataCtors scope . TE.whnf scope . VarU
      ctors = case t of
        VarT v -> ctorsOf v
        OptionalT (VarT v) -> ctorsOf v
        _ -> Nothing
  return $ case ctors of
    Just table
      | not (MT.isPrefixOf "\"" bare)
      , [c] <- [c | (c, []) <- table, MT.toLower c == MT.toLower bare] -> "\"" <> c <> "\""
    _ -> def

makeArg ::
  CliOpt ->
  Text -- argument string, such as "-h/--help"
makeArg (CliOptShort s) = "-" <> MT.singleton s
makeArg (CliOptLong l) = "--" <> l
makeArg (CliOptBoth s l) = "-" <> MT.singleton s <> "/--" <> l

makeOptMeta :: Type -> Text
makeOptMeta (UnkT v) = unTVar v
makeOptMeta (VarT v) = unTVar v
makeOptMeta (FunT _ _) = "FUN" -- illegal, but who's watching?
makeOptMeta (AppT (VarT v) _) = unTVar v
makeOptMeta (AppT _ _) = "VAL" -- weird stuff, choose your own metadata
makeOptMeta (NamT _ v _ _) = unTVar v
makeOptMeta (EffectT _ t) = "<E>" <> makeOptMeta t
makeOptMeta (OptionalT t) = "?" <> makeOptMeta t

resolvePos :: Type -> ArgDocVars -> MorlocMonad ArgPosDocSet
resolvePos t r = do
  let many = docMany r == Just True
      stdin = docStdin r == Just True
      -- A stdin positional reads a path (or the stdin sentinel); it is a
      -- readable file, so imply `@check.path r` when the user gave no explicit
      -- path check. An explicit user check wins. The Str-shape requirement is
      -- enforced by the check.path validation.
      hasPathCheck = any isPathCheck (docChecks r)
      checks
        | stdin && not hasPathCheck = docChecks r <> [CheckPath (PathPerm "r")]
        | otherwise = docChecks r
  -- The @name validity/uniqueness check runs centrally in
  -- `validatePositionalNames` (over the whole arg list), so every positional
  -- construction path is covered, not just this one.
  return $
    ArgPosDocSet
      { argPosDocType = t
      , argPosDocName = docName r
      , argPosDocDesc = docLines r
      , argPosDocMetavar = docMetavar r
      , argPosDocMany = many
      , argPosDocStdin = stdin
      , argPosDocSource = docSource r
      , argPosDocForm = docForm r
      , argPosDocChecks = checks
      , argPosDocListSource = docListSource r
      , argPosDocListForm = docListForm r
      , argPosDocListChecks = docListChecks r
      , argPosDocParse = docParse r
      }
  where
    isPathCheck (CheckPath _) = True

-- Validate that within a function's argument list, at most one
-- positional carries `@many`, and it is the LAST positional
-- (options and flags may follow without issue, but no second
-- positional may appear after it -- clap requires variadic
-- positionals to occupy the final positional slot).
validateManyOrdering :: MDoc -> [CmdArg] -> MorlocMonad ()
validateManyOrdering loc = go False
  where
    go :: Bool -> [CmdArg] -> MorlocMonad ()
    go _ [] = return ()
    go seenMany (CmdArgPos r : rest)
      | seenMany && argPosDocMany r =
          MM.throwRejected $
            loc <> "more than one positional declares `@many`; at most one is allowed."
      | seenMany =
          MM.throwRejected $
            loc <> "a positional declaring `@many` is not the last positional;"
              <> " variadic positionals must occupy the final positional slot."
      | otherwise = go (argPosDocMany r) rest
    go seenMany (_ : rest) = go seenMany rest

-- Validate that within a function's argument list, at most one
-- positional carries `@stdin`, and it is the LAST positional
-- (options and flags may follow). clap forbids an optional positional
-- preceding a required one, and the stdin sentinel is injected only for
-- a trailing omission, so a stdin positional must occupy the final
-- positional slot.
validateStdinArg :: MDoc -> [CmdArg] -> MorlocMonad ()
validateStdinArg loc cmdargs = do
  let stdinCount = length [() | CmdArgPos r <- cmdargs, argPosDocStdin r]
  when (stdinCount > 1) $
    MM.throwRejected $
      loc <> "more than one positional declares `@stdin`; at most one"
        <> " argument may read from stdin."
  go False cmdargs
  where
    go :: Bool -> [CmdArg] -> MorlocMonad ()
    go _ [] = return ()
    go seenStdin (CmdArgPos r : rest)
      | seenStdin =
          MM.throwRejected $
            loc <> "a positional follows the `@stdin` positional;"
              <> " the stdin argument must be the last positional."
      | otherwise = go (argPosDocStdin r) rest
    go seenStdin (_ : rest) = go seenStdin rest

-- An optional positional may be left off the command line, and a missing
-- argument can only be the last one: with fewer tokens than slots there is no
-- rule saying which slot a token filled. So every positional after an optional
-- one must itself be droppable. clap leaves the opposite arrangement
-- unspecified rather than rejecting it, which would make the mis-parse silent.
validateOptionalOrdering :: MDoc -> [CmdArg] -> MorlocMonad ()
validateOptionalOrdering loc = go False
  where
    droppable :: ArgPosDocSet -> Bool
    droppable r = argPosDocStdin r || case argPosDocType r of
      OptionalT _ -> True
      _ -> False

    go :: Bool -> [CmdArg] -> MorlocMonad ()
    go _ [] = return ()
    go seen (CmdArgPos r : rest)
      | seen && not (droppable r) =
          MM.throwRejected $
            loc <> "a required positional follows an optional one."
              <> " An optional argument may be omitted, and an omitted argument"
              <> " is necessarily the last, so every positional after one must"
              <> " be optional too. Either reorder the arguments, or give this"
              <> " one an `@arg` docstring entry to make it an option."
      | otherwise = go (seen || droppable r) rest
    go seen (_ : rest) = go seen rest

-- Reject positional `@name`s that are invalid or collide within a subcommand.
-- A `@name` becomes the positional's property in the MCP tool schema, so a
-- leading `_` (the reserved namespace of the default `_1`/`_2` keys and the
-- MCP `_render` selector) or a duplicate would collide downstream. Runs on the
-- assembled arg list, so it covers every positional construction path.
-- | The name an argument is known by wherever the interface is consumed by a
-- program: the JSON help, the MCP tool schema, and the named form of an HTTP
-- call. Computed once, here, and published in the manifest as the @key@ field
-- so no consumer has to invent one -- deriving it independently is how
-- @--json-help@ and @--mcp-tools@ came to publish different names for one
-- argument.
--
-- An option or flag is named by its long spelling, falling back to its short.
-- A positional has no name of its own unless the author gave it one with
-- @\@name@, so it is keyed by its 1-based position. Neither a metavar nor the
-- morloc parameter name can serve: a metavar describes a type (@FILE@,
-- @COUNT@) and repeats as soon as a command takes two files, and a parameter
-- name may be dropped by eta-reduction and differs between implementations of
-- one signature.
--
-- The leading underscore is reserved -- 'validatePositionalNames' rejects a
-- @\@name@ that starts with one -- so a generated key can never collide with
-- an author's.
cliOptKey :: CliOpt -> Text
cliOptKey (CliOptLong l) = l
cliOptKey (CliOptBoth _ l) = l
cliOptKey (CliOptShort c) = MT.singleton c

-- | The published key of one argument. @n@ is its 1-based index among the
-- positionals, and is ignored by every other kind.
argKey :: Int -> CmdArg -> Text
argKey n (CmdArgPos r) = fromMaybe ("_" <> MT.show' n) (argPosDocName r)
argKey _ (CmdArgOpt r) = cliOptKey (argOptDocArg r)
argKey _ (CmdArgFlag r) = cliOptKey (argFlagDocOpt r)
-- A group is keyed only when it also carries an aggregate option to accept the
-- whole record; when it is unrolled the fields are the only thing a caller
-- addresses, and each carries its own key. The name matches the record type so
-- a caller reading the glossary can find it.
argKey _ (CmdArgGrp r) = MT.toLower (render (pretty (recDocType r)))
-- An unrolled `data` is one value to every caller but the command line, so
-- it is keyed by its `@name` or its type -- the type it holds, not the
-- optional an omittable argument wraps it in.
argKey _ (CmdArgAlt r) = fromMaybe (MT.toLower (render (pretty (unwrapOpt (altDocType r))))) (altDocName r)
  where
    unwrapOpt (OptionalT t) = t
    unwrapOpt t = t

-- | Every key one subcommand publishes, paired with a description of where it
-- came from for the diagnostic. Mirrors what the machine-readable views
-- advertise: a group contributes its own key only in the whole-record form,
-- and its fields contribute theirs either way.
publishedKeys :: [CmdArg] -> [(Text, Text)]
publishedKeys cmdargs = go 1 cmdargs
  where
    go _ [] = []
    go n (a : rest) = entries n a <> go (nextPos n a) rest

    nextPos n (CmdArgPos _) = n + 1
    nextPos n _ = n

    entries n a@(CmdArgPos _) = [(argKey n a, "positional " <> MT.show' n)]
    entries n a@(CmdArgOpt _) = [(argKey n a, "option `--" <> argKey n a <> "`")]
    entries n a@(CmdArgFlag _) = [(argKey n a, "flag `--" <> argKey n a <> "`")]
    entries n a@(CmdArgGrp r) =
      [ (argKey n a, "record argument `" <> argKey n a <> "`")
      | isJust (recDocOpt r) ]
      <> [ (unKey k, "field `" <> unKey k <> "` of record `" <> argKey n a <> "`")
         | (k, _) <- recDocEntries r ]
    -- An unrolled `data` is addressed by its arms on the command line and
    -- by its own key everywhere else.
    entries n a@(CmdArgAlt r) =
      (argKey n a, "unrolled `data` argument `" <> argKey n a <> "`")
        : [ (altArmLong arm, "constructor `" <> altArmCtor arm <> "` of `" <> argKey n a <> "`")
          | arm <- altDocArms r ]

-- | Reject two arguments of one subcommand that would publish the same key.
--
-- 'validatePositionalNames' and 'validateFlagRevCollisions' each police one
-- category; a key collides across categories too -- a positional @\@name
-- title@ against a record field @title@, or against a short-only option -- and
-- the reserved @_render@ selector is in the same namespace. Left unchecked the
-- MCP builder fails closed and drops the whole command from the tool surface
-- with only a note on stderr, so the author loses a tool and is never told why.
validateArgKeys :: MDoc -> [CmdArg] -> MorlocMonad ()
validateArgKeys loc cmdargs = do
  let keys = ("_render", "the output-projection selector") : publishedKeys cmdargs
      grouped = Map.fromListWith (++) [(k, [src]) | (k, src) <- keys]
      dups = [(k, srcs) | (k, srcs) <- Map.toList grouped, length srcs > 1]
  case dups of
    [] -> return ()
    ((k, srcs) : _) ->
      MM.throwRejected $
        loc <> "'" <> pretty k <> "' is the interface name of both "
          <> hsep (punctuate " and" (map pretty (reverse srcs)))
          <> ". Every argument of a subcommand must be named distinctly, "
          <> "because one name is how a JSON, MCP or HTTP caller addresses "
          <> "it; rename one with `@name`."

validatePositionalNames :: MDoc -> [CmdArg] -> MorlocMonad ()
validatePositionalNames loc cmdargs = do
  let names = [nm | CmdArgPos r <- cmdargs, Just nm <- [argPosDocName r]]
  case filter (MT.isPrefixOf "_") names of
    (nm : _) ->
      MM.throwRejected $
        loc <> ": positional @name '" <> pretty nm <> "' may not start with '_' "
          <> "(reserved for the default _1/_2 argument keys and the MCP render selector)"
    [] -> return ()
  let dups =
        [ nm
        | (nm, cnt) <- Map.toList (Map.fromListWith (+) [(n, 1 :: Int) | n <- names])
        , cnt > 1
        ]
  case dups of
    (nm : _) ->
      MM.throwRejected $
        loc <> ": positional @name '" <> pretty nm
          <> "' is declared more than once; names must be unique within a subcommand."
    [] -> return ()

-- Reject collisions between option / flag long-form names within a
-- single subcommand. Without this check, two flags that happen to
-- share a long name (e.g. one's `@false --no-foo` matches another's
-- `@arg --no-foo`) fail downstream in clap with an opaque
-- duplicate-argument message instead of pointing at the source.
validateFlagRevCollisions :: MDoc -> [CmdArg] -> MorlocMonad ()
validateFlagRevCollisions loc cmdargs = do
  let longs = concatMap collect cmdargs
      grouped = Map.fromListWith (++) [(n, [src]) | (n, src) <- longs]
      dups = [(n, srcs) | (n, srcs) <- Map.toList grouped, length srcs > 1]
  case dups of
    [] -> return ()
    ((name, srcs) : _) ->
      MM.throwRejected $
        loc <> ": option long name '--" <> pretty name
          <> "' is declared by " <> hsep (punctuate "," (map pretty srcs))
          <> ". Long-form names must be unique within a subcommand."
  where
    collect :: CmdArg -> [(Text, Text)]
    collect (CmdArgOpt r)  = [(n, "@arg") | n <- longOf (argOptDocArg r)]
    collect (CmdArgFlag r) =
         [(n, mainSrc r) | n <- longOf (argFlagDocOpt r)]
      ++ [(n, revSrc r)  | rev <- maybe [] (:[]) (argFlagDocOptRev r), n <- longOf rev]
    collect (CmdArgGrp r) =
         concatMap (collect . CmdArgOpt)  [opt | (_, Right opt) <- recDocEntries r]
      ++ concatMap (collect . CmdArgFlag) [fl  | (_, Left  fl)  <- recDocEntries r]
    collect (CmdArgAlt r) = [(altArmLong arm, "@unroll") | arm <- altDocArms r]
    collect (CmdArgPos _)  = []

    -- The main and reverse halves of a flag come from `@true` or
    -- `@false` depending on which side of the default the user
    -- declared first. Naming the directive in the error keeps
    -- diagnostics actionable.
    mainSrc r = if argFlagDocDefault r == "true" then "@false" else "@true"
    revSrc  r = if argFlagDocDefault r == "true" then "@true"  else "@false"

    longOf :: CliOpt -> [Text]
    longOf (CliOptShort _)   = []
    longOf (CliOptLong l)    = [l]
    longOf (CliOptBoth _ l)  = [l]

-- ======================================================================
-- CLI shape validation
-- ======================================================================
--
-- After type checking, every CLI argument has a wire schema (e.g.
-- `s`, `aj`, `t2js`) and a bag of docstring fields (literal/source/
-- form/checks/list.*). 'validateArgShape' folds those into an
-- 'ArgShape' value: every constructor encodes exactly one legal
-- configuration, so downstream emit code does not need to re-check
-- coherence.

-- | Bytes-family form atoms (`@form bytes`, `@form bytes-only`,
-- `@form packet`) on a fixed-width-scalar array.
data BytesVariant = Bytes | BytesOnly | Packet
  deriving (Eq, Show)

-- | The two variants legal for the `@source inline + form:` ASCII
-- shortcut on `[UInt8]`. `Packet` is excluded by construction.
data InlineBytesVariant = IbBytes | IbBytesOnly
  deriving (Eq, Show)

-- | Per-line dispatch under `@form list + list.source: file`.
data LineFileMode
  = LfmAuto                       -- ^ list.form: auto (default)
  | LfmPacket                     -- ^ list.form: packet (strict)
  | LfmBytes InlineBytesVariant   -- ^ list.form: bytes / bytes-only
  deriving (Eq, Show)

-- | Per-line interpretation under `@form list`.
data ListPipeline
  = LpInlineBare                  -- ^ each line is the bare element value
  | LpInlineCheck PathPerm        -- ^ each line is a Str path; perms checked
  | LpFile LineFileMode           -- ^ each line is a path; opened per mode
  deriving (Eq, Show)

-- | The Str-specific shape variants.
data StrShape
  = StrDefault                    -- ^ Str default: argv is the literal value
  | StrFile                       -- ^ source: file: file contents become the Str
  | StrCheckPath PathPerm         -- ^ check.path on inline argv
  deriving (Eq, Show)

-- | Validated CLI shape. Every constructor encodes one legal
-- configuration; invalid combinations are unrepresentable.
data ArgShape
  = AsScalarPrim
      -- ^ Non-Str scalar primitive. argv is parsed bare; no modifiers.
  | AsStr StrShape
      -- ^ Str with its three variants.
  | AsOtherCompound
      -- ^ Tuple, record, map: no modifiers; default classifier handles
      --   JSON inline or file path.
  | AsListDefault
      -- ^ List type, no modifiers: JSON inline OR auto-classified
      --   file path.
  | AsListMany
      -- ^ `@many` on a list. Multiple argv tokens, each parsed
      --   as the element type. Mutex with every shape modifier.
  | AsListBytes BytesVariant
      -- ^ Fixed-width-scalar array with `@form bytes`/`bytes-only`/
      --   `packet`. Always file-borne.
  | AsListLines ListPipeline
      -- ^ `@form list` with per-line dispatch.
  | AsTable
      -- ^ `@form table` on a `Table` or a list of records: a headed
      --   table read from a file or stdin (CLI-13). The element types
      --   are checked against the 'SerialAST'.
  deriving (Eq, Show)

-- | A type's name as an error message gives it, from its wire shape.
shapeName :: WireShape -> Text
shapeName (WScalar WBool) = "Bool"
shapeName (WScalar WBigInt) = "Int"
shapeName (WScalar WNull) = "Null"
shapeName (WScalar (WSInt n)) = "I" <> MT.show' (8 * n)
shapeName (WScalar (WUInt n)) = "U" <> MT.show' (8 * n)
shapeName (WScalar (WFloat 8)) = "Real"
shapeName (WScalar (WFloat n)) = "F" <> MT.show' (8 * n)
shapeName WStr = "Str"
shapeName WIFile = "IFile"
shapeName WEnum = "an enum"
shapeName (WAlphabet _) = "an alphabet symbol"
shapeName (WList s) = "a list of " <> shapeName s
shapeName WTable = "Table"
shapeName WCompound = "a tuple, record or constructor"
shapeName (WOptional s) = "an optional " <> shapeName s

-- | A list of `U8`, or an alphabet sequence: one item, read whole (CLI-21).
isByteList :: WireShape -> Bool
isByteList (WList (WScalar (WUInt 1))) = True
isByteList (WList (WAlphabet _)) = True
isByteList _ = False

-- | Optional types take the rules of what they hold.
underOptional :: WireShape -> WireShape
underOptional (WOptional s) = s
underOptional s = s

-- | Validate the docstring fields on a positional or optional arg against
-- its wire shape. The schema text appears only in error messages.
validateArgShape :: WireShape -> Text -> Bool -> ArgDocVars -> Either Text ArgShape
validateArgShape shape schema many docs
  | many = validateMany shape schema docs
  | otherwise = case underOptional shape of
      WScalar _ -> validateScalarPrim schema docs
      WStr      -> validateStr docs
      WAlphabet _ -> validateSymbols schema False docs
      WList (WAlphabet _) -> validateSymbols schema True docs
      WList e   -> validateList schema e docs
      _         -> validateOtherCompound shape schema docs

validateMany :: WireShape -> Text -> ArgDocVars -> Either Text ArgShape
validateMany shape schema docs = do
  if not (isList shape)
    then Left $ "`@many` requires a list-typed argument (wire schema"
              <> " starting with `a`); got `" <> schema <> "`."
    else do
      when' (isByteList (underOptional shape)) $
        "`@many` reads several items, but a byte list or alphabet sequence (wire schema `" <> schema
          <> "`) is one item (CLI-21); take a list of them for several."
      let banIf b name = if b then Left (name <> " is not allowed with `@many`.") else Right ()
      banIf (docSource docs /= Nothing)      "`@source`"
      banIf (docForm docs /= Nothing)        "`@form`"
      banIf (not (null (docChecks docs)))    "`@check.*`"
      banIf (docListSource docs /= Nothing)  "`@list.source`"
      banIf (docListForm docs /= Nothing)    "`@list.form`"
      banIf (not (null (docListChecks docs))) "`@list.check.*`"
      Right AsListMany

-- | An alphabet value or sequence (CLI-22). Its token is its symbols; a file
-- it reads holds the raw symbols. A symbol position takes no `@form` and no
-- `@check`; a sequence read from a file may take a bytes-family `@form`.
validateSymbols :: Text -> Bool -> ArgDocVars -> Either Text ArgShape
validateSymbols schema isSeq docs = do
  when' (not (null (docChecks docs))) $
    "`@check.*` does not apply to an alphabet argument (wire schema `" <> schema <> "`)."
  when' (hasAnyListField docs) $
    "`@list.*` fields do not apply to an alphabet argument (wire schema `" <> schema <> "`)."
  case (docSource docs, docForm docs) of
    (_, Nothing) -> Right (if isSeq then AsListDefault else AsOtherCompound)
    (Just SourceFile, Just FormBytes) | isSeq -> Right (AsListBytes Bytes)
    (Just SourceFile, Just FormBytesOnly) | isSeq -> Right (AsListBytes BytesOnly)
    (Just SourceFile, Just FormPacket) -> Right (AsListBytes Packet)
    (Just SourceFile, Just _) | not isSeq -> Left $
      "a single alphabet value is read from a file of its raw symbol by `@source file` alone;"
        <> " `@form bytes` is for an alphabet sequence (wire schema `" <> schema <> "`)."
    (_, Just FormList) | isSeq -> Left $
      "`@form list` reads one item per line, but an alphabet sequence (wire schema `" <> schema
        <> "`) is one item (CLI-21); take a list of sequences for one sequence per line."
    (_, Just _) -> Left $
      "a token of symbols takes no `@form` (CLI-22); a file of raw symbols is read with `@source file`"
        <> " (wire schema `" <> schema <> "`)."

-- | The symbols of a `@form list` line that is an alphabet value or sequence.
lineSymbols :: WireShape -> Maybe [Word8]
lineSymbols s = case underOptional s of
  WAlphabet syms -> Just syms
  WList (WAlphabet syms) -> Just syms
  _ -> Nothing

-- | Non-Str scalars accept no shape modifiers.
validateScalarPrim :: Text -> ArgDocVars -> Either Text ArgShape
validateScalarPrim schema docs = do
  let banIf b name = if b then Left
        ("`" <> name <> "` is not allowed on a non-`Str` scalar primitive"
         <> " (wire schema `" <> schema <> "`).") else Right ()
  banIf (docSource docs /= Nothing)       "@source"
  banIf (docForm docs /= Nothing)         "@form"
  banIf (not (null (docChecks docs)))     "@check.*"
  banIf (docListSource docs /= Nothing)   "@list.source"
  banIf (docListForm docs /= Nothing)     "@list.form"
  banIf (not (null (docListChecks docs))) "@list.check.*"
  Right AsScalarPrim

-- | Str: default inline, or `@source file`, or `@check.path <perm>`.
-- The three are mutually exclusive.
validateStr :: ArgDocVars -> Either Text ArgShape
validateStr docs = do
  when' (docForm docs /= Nothing) $
    "`@form` is not allowed on `Str`. With `@source file` the runtime"
    <> " sniffs packet magic and falls back to raw UTF-8 text; UTF-8's"
    <> " structural constraints make the sniff collision-free."
  when' (docListSource docs /= Nothing) $
    "`@list.source` is not allowed on a `Str` argument."
  when' (docListForm docs /= Nothing) $
    "`@list.form` is not allowed on a `Str` argument."
  when' (not (null (docListChecks docs))) $
    "`@list.check.*` is not allowed on a `Str` argument."
  case (docSource docs, docChecks docs) of
    (Nothing,           [])             -> Right (AsStr StrDefault)
    (Just SourceInline, [])             -> Right (AsStr StrDefault)
    (Just SourceFile,   [])             -> Right (AsStr StrFile)
    (Nothing,           [CheckPath p])  -> Right (AsStr (StrCheckPath p))
    (Just SourceInline, [CheckPath p])  -> Right (AsStr (StrCheckPath p))
    (Just SourceFile,   [CheckPath _])  -> Left
      "`@check.path` requires the argv to be the literal path; it cannot be combined with `@source file`."
    (_, (_:_:_))                        -> Left
      "multiple `@check.*` fields on one argument are not supported in v1."

-- | List arguments: a JSON / file default, a bytes-family form, or
-- `@form list`.
validateList :: Text -> WireShape -> ArgDocVars -> Either Text ArgShape
validateList schema elemS docs = do
  when' (not (null (docChecks docs))) $
    "`@check.path` requires a `Str` argument; got wire schema `" <> schema <> "`."
  case (docSource docs, docForm docs) of
    (Nothing, Nothing) ->
      if hasAnyListField docs
        then Left "`@list.*` fields are only meaningful when `@form list` is set."
        else Right AsListDefault
    (Just SourceInline, Nothing) ->
      if hasAnyListField docs
        then Left "`@list.*` fields are only meaningful when `@form list` is set."
        else Right AsListDefault
    (Just SourceInline, Just FormList) -> Left
      "`@source inline` is contradictory with `@form list`; splitting a single argv string on newlines is not meaningful. Use `@source file` (or omit `@source`)."
    (_, Just FormTable) -> tableArm docs
    (_, Just FormList)
      | isByteList (WList elemS) -> Left $
          "`@form list` reads one item per line, but a byte list (wire schema `" <> schema
            <> "`) is one item (CLI-21); take `[[U8]]` for one byte list per line."
      | Just syms <- lineSymbols elemS -> do
          when' (10 `elem` syms) $
            "`@form list` splits on newlines, but the alphabet of `" <> schema
              <> "` has a newline as a symbol."
          when' (maybe False (/= SourceInline) (docListSource docs) || docListForm docs /= Nothing
                   || not (null (docListChecks docs))) $
            "a line of symbols is read only inline; it takes no `@list.*` directive (CLI-22)."
          Right (AsListLines LpInlineBare)
      | otherwise -> AsListLines <$> validateLinesPipeline elemS docs
    (mSrc, Just FormBytes)     -> bytesArm elemS mSrc Bytes docs
    (mSrc, Just FormBytesOnly) -> bytesArm elemS mSrc BytesOnly docs
    (mSrc, Just FormPacket)    -> bytesArm elemS mSrc Packet docs
    (Just SourceFile, Nothing) -> Left $
      "`@source file` on a list argument requires an explicit `@form`"
      <> " (`@form list`, `@form bytes`, `@form bytes-only`, or `@form packet`)."

bytesArm
  :: WireShape -> Maybe SourceAtom -> BytesVariant -> ArgDocVars
  -> Either Text ArgShape
bytesArm elemS mSrc variant docs = do
  when' (hasAnyListField docs) $
    "`@list.*` fields are only meaningful when `@form list` is set."
  case (mSrc, variant) of
    (Just SourceInline, Bytes)     -> Left inlineBytes
    (Just SourceInline, BytesOnly) -> Left inlineBytes
    (Just SourceInline, Packet)    -> Left
      "`@source inline` is not compatible with `@form packet`; packets are always file-borne."
    (_, _) ->
      if isFixedWidthShape elemS
        then Right (AsListBytes variant)
        else Left $
          "`@form " <> showVariant variant <> "` requires every list element"
          <> " to be a fixed-width scalar (Bool, sized Int/UInt, sized Float)."
          <> " The elements here are " <> shapeName elemS <> "."
  where
    inlineBytes =
      "`@source inline` with `@form " <> showVariant variant <> "` is not supported:"
        <> " `@form " <> showVariant variant <> "` reads a file's bytes. Give a byte list"
        <> " on the command line as a JSON list or a base64 string (WIRE-12), or take"
        <> " `Str` for text."

showVariant :: BytesVariant -> Text
showVariant Bytes      = "bytes"
showVariant BytesOnly  = "bytes-only"
showVariant Packet     = "packet"

-- | Validate the per-line pipeline under `@form list`. Returns the
-- 'ListPipeline' or a one-sentence error.
validateLinesPipeline :: WireShape -> ArgDocVars -> Either Text ListPipeline
validateLinesPipeline elemS docs =
  case (docListSource docs, docListForm docs, docListChecks docs) of
    (Nothing,           Nothing,            [])             -> defaultPipeline elemS docs
    (Just SourceInline, Nothing,            [])             -> defaultPipeline elemS docs
    (Nothing,           Just FormList,      _)              -> Left
      "`@list.form list` is not allowed -- nested list files are forbidden."
    (Just SourceInline, Just FormList,      _)              -> Left
      "`@list.form list` is not allowed -- nested list files are forbidden."
    (Just SourceFile,   Just FormList,      _)              -> Left
      "`@list.form list` is not allowed -- nested list files are forbidden."
    (Just SourceFile,   Nothing,            [])             -> Right (LpFile LfmAuto)
    (Just SourceFile,   Just FormPacket,    [])             -> Right (LpFile LfmPacket)
    (Just SourceFile,   Just FormBytes,     [])             -> bytesLineFile elemS IbBytes
    (Just SourceFile,   Just FormBytesOnly, [])             -> bytesLineFile elemS IbBytesOnly
    (Nothing,           Nothing,            [CheckPath p])  -> inlineCheck elemS p
    (Just SourceInline, Nothing,            [CheckPath p])  -> inlineCheck elemS p
    (_,                 Just FormPacket,    _)              -> Left
      "`@list.form packet` requires `@list.source file`."
    (_,                 Just FormBytes,     _)              -> Left
      "`@list.form bytes` requires `@list.source file`."
    (_,                 Just FormBytesOnly, _)              -> Left
      "`@list.form bytes-only` requires `@list.source file`."
    _ -> Left "unsupported `@list.*` combination."
  where
    defaultPipeline _ _ = Right LpInlineBare
    inlineCheck es p
      | es == WStr = Right (LpInlineCheck p)
      | otherwise  = Left $
          "`@list.check.path` requires a list-of-`Str` element type; the elements here are "
          <> shapeName es <> "."
    bytesLineFile es variant
      | isFixedWidthShape (leaf es) = Right (LpFile (LfmBytes variant))
      | otherwise = Left $
          "`@list.form bytes`/`bytes-only` requires every leaf to be a fixed-width scalar; the elements here are "
          <> shapeName es <> "."
    leaf (WList x) = x
    leaf x = x

-- | `@form table`: a file or stdin, never inline, with no other shape
-- modifier.
tableArm :: ArgDocVars -> Either Text ArgShape
tableArm docs = do
  when' (docSource docs /= Nothing)
    "`@source` is not used with `@form table`; a table argument is always a path, or `-` for stdin."
  when' (not (null (docChecks docs))) "`@check.*` is not allowed with `@form table`."
  when' (hasAnyListField docs) "`@list.*` fields are not allowed with `@form table`."
  Right AsTable

-- | Tuples, records, maps: no shape modifiers. A `Table` may take
-- `@form table`.
validateOtherCompound :: WireShape -> Text -> ArgDocVars -> Either Text ArgShape
validateOtherCompound shape schema docs
  | docForm docs == Just FormTable && shape == WTable = tableArm docs
  | otherwise = do
  let banIf b name = if b then Left
        ("`" <> name <> "` is not allowed on this compound type (wire schema `"
         <> schema <> "`).") else Right ()
  banIf (docSource docs /= Nothing)       "@source"
  banIf (docForm docs /= Nothing)         "@form"
  banIf (not (null (docChecks docs)))     "@check.*"
  banIf (docListSource docs /= Nothing)   "@list.source"
  banIf (docListForm docs /= Nothing)     "@list.form"
  banIf (not (null (docListChecks docs))) "@list.check.*"
  Right AsOtherCompound

isList :: WireShape -> Bool
isList (WList _) = True
isList _ = False

when' :: Bool -> Text -> Either Text ()
when' True  msg = Left msg
when' False _   = Right ()

hasAnyListField :: ArgDocVars -> Bool
hasAnyListField docs =
  docListSource docs /= Nothing
  || docListForm docs /= Nothing
  || not (null (docListChecks docs))

-- | Flags, groups and unrolled `data` arguments have no shape of their own.
validateCmdArg :: WireShape -> Text -> CmdArg -> Either Text (Maybe ArgShape)
validateCmdArg shape schema (CmdArgPos r) =
  Just <$> validateArgShape shape schema (argPosDocMany r) (argDocVarsFromPos r)
validateCmdArg shape schema (CmdArgOpt r) =
  Just <$> validateArgShape shape schema (argOptDocMany r) (argDocVarsFromOpt r)
validateCmdArg _ _ (CmdArgFlag _) = Right Nothing
validateCmdArg _ _ (CmdArgGrp _)  = Right Nothing
validateCmdArg _ _ (CmdArgAlt _)  = Right Nothing

-- | Project the shape-relevant docstring fields out of an
-- 'ArgPosDocSet'. The other fields (metavar, description, etc.) are
-- consulted at JSON-emit time but are irrelevant to shape validation.
argDocVarsFromPos :: ArgPosDocSet -> ArgDocVars
argDocVarsFromPos r = defaultValue
  { docSource       = argPosDocSource r
  , docForm         = argPosDocForm r
  , docChecks       = argPosDocChecks r
  , docListSource   = argPosDocListSource r
  , docListForm     = argPosDocListForm r
  , docListChecks   = argPosDocListChecks r
  }

argDocVarsFromOpt :: ArgOptDocSet -> ArgDocVars
argDocVarsFromOpt r = defaultValue
  { docSource       = argOptDocSource r
  , docForm         = argOptDocForm r
  , docChecks       = argOptDocChecks r
  , docListSource   = argOptDocListSource r
  , docListForm     = argOptDocListForm r
  , docListChecks   = argOptDocListChecks r
  }
