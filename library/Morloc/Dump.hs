{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Dump
Description : `morloc dump`: a program at one compiler stage, for reading
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Runs the compiler to a stage and renders what it holds there: the parsed
main module, the typed trees, the placement of each command, or the pool
manifolds (model/language/dump.md). The pool stages run the path `morloc make`
runs, up to the pool sources, so what they show is what is built.
-}
module Morloc.Dump
  ( DumpStage (..)
  , DumpOpts (..)
  , DumpResult (..)
  , stageNames
  , stageName
  , readStage
  , dump
  ) where

import Control.Monad.Except (catchError)
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Morloc (Emitted (..), emitRealized, realizeTyped, resolveEnvPrefix, typecheckParsed)
import Morloc.CodeGenerator.Emit (TranslateFn)
import Morloc.CodeGenerator.Grammars.Translator.PseudoCode (PoolCounts (..), PseudoStyle (..), flatList, flatRecord, flatTuple, pseudocodeManifolds)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Realize (treeName)
import qualified Morloc.Data.DAG as DAG
import Morloc.Data.Doc
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Data.Text as MT
import qualified Morloc.Frontend.API as F
import Morloc.Frontend.Rename (displayName)
import Morloc.Frontend.Restructure (resolveOperators)
import qualified Morloc.Monad as MM
import Morloc.ProgramBuilder.Build (discardStagingDir, withStagingCleanup)
import Morloc.Typecheck.Internal (prettySignature, prettyTypeU)
import System.Directory (getCurrentDirectory)
import System.FilePath (isAbsolute, joinPath, makeRelative, normalise, splitDirectories)

-- | The stages a dump can stop at, in pipeline order (DUMP-1).
data DumpStage = StageParse | StageTypes | StagePlacement | StagePools
  deriving (Eq, Ord, Show, Enum, Bounded)

stageNames :: [(String, DumpStage)]
stageNames = [("parse", StageParse), ("types", StageTypes), ("placement", StagePlacement), ("pools", StagePools)]

readStage :: String -> Maybe DumpStage
readStage s = lookup s stageNames

stageName :: DumpStage -> MDoc
stageName s = maybe "?" pretty (lookup s [(v, k) | (k, v) <- stageNames])

data DumpOpts = DumpOpts
  { dumpStage :: DumpStage
  , dumpTerms :: [T.Text]
  -- ^ the terms to show, with what they reach (DUMP-3); all when empty
  , dumpLang :: Maybe T.Text
  -- ^ the pool language to show (DUMP-8)
  , dumpAst :: Bool
  -- ^ name the compiler's constructors and node ids (DUMP-9)
  }

-- | The stage shown, its rendering, and the failure that stopped the
-- compiler before the stage asked for, if one did (DUMP-2).
data DumpResult = DumpResult
  { resultStage :: DumpStage
  , resultDoc :: MDoc
  , resultFailure :: Maybe MorlocError
  }

attempt :: MorlocMonad a -> MorlocMonad (Either MorlocError a)
attempt x = (Right <$> x) `catchError` (return . Left)

-- | DUMP-2: run to the stage asked for; on a failure, render the last stage
-- that was reached and return the failure with it.
dump :: TranslateFn -> DumpOpts -> Maybe Path -> Code -> MorlocMonad DumpResult
dump translateFn opts path code = do
  cwd <- liftIO getCurrentDirectory
  MM.modify (\s -> s {stateCostCheck = Just []})
  parsed <- attempt (F.parse path code)
  case parsed of
    Left e -> return (DumpResult StageParse mempty (Just e))
    Right dag
      | dumpStage opts == StageParse -> finish StageParse (renderParse cwd opts dag) Nothing
      | otherwise -> do
          typed <- attempt (typecheckParsed dag)
          case typed of
            Left e -> do
              -- the state at the failure locates its error
              failedAt <- MM.get
              doc <- fallback (renderParse cwd opts dag)
              MM.put failedAt
              return (DumpResult StageParse doc (Just e))
            Right ts
              | dumpStage opts == StageTypes -> finish StageTypes (renderTypes cwd (localDefs dag) opts ts) Nothing
              | otherwise -> do
                  recorded <- liftIO (newIORef [])
                  let recording lang srcs ms = do
                        liftIO (modifyIORef' recorded ((lang, ms) :))
                        translateFn lang srcs ms
                  emitted <-
                    attempt . withStagingCleanup $ do
                      resolveEnvPrefix
                      e <- realizeTyped ts >>= emitRealized recording
                      discardStagingDir
                      return e
                  case emitted of
                    Left e -> finish StageTypes (fallback (renderTypes cwd (localDefs dag) opts ts)) (Just e)
                    Right em
                      | dumpStage opts == StagePlacement -> finish StagePlacement (renderPlacement cwd (localDefs dag) opts ts em) Nothing
                      | otherwise -> do
                          pools <- reverse <$> liftIO (readIORef recorded)
                          finish StagePools (renderPools opts em pools) Nothing
  where
    finish stage rendering failure = do
      doc <- rendering
      return (DumpResult stage doc failure)
    -- a stage shown in place of a failed one must not replace the failure
    -- with its own, such as a term only the failed stage has
    fallback rendering = either (const mempty) id <$> attempt rendering

---------------------------------------------------------------------------
-- shared rendering

-- | A line of a tree view: its columns, then the lines below it.
data Node = Node [MDoc] [Node]

-- | Indent each level by two spaces. With @aligned@, the first column
-- (indentation included) and each later one but the last are padded to the
-- widest of their kind, the first to at most 40 characters.
renderNodes :: Bool -> [Node] -> MDoc
renderNodes aligned ns = vsep (map row rows)
  where
    rows = concatMap (flatten 0) ns
    flatten :: Int -> Node -> [[T.Text]]
    flatten d (Node cols kids) = case map render cols of
      (c : cs) -> (T.replicate (2 * d) " " <> c : cs) : concatMap (flatten (d + 1)) kids
      [] -> concatMap (flatten (d + 1)) kids
    widths = case foldr (\r acc -> longest (map T.length (allButLast r)) acc) [] rows of
      (w : ws) -> min 40 w : ws
      [] -> []
    allButLast r = take (length r - 1) r
    longest (a : as) (b : bs) = max a b : longest as bs
    longest as [] = as
    longest [] bs = bs
    row r
      | aligned = pretty (T.stripEnd (T.intercalate "  " (pad r widths)))
      | otherwise = pretty (T.stripEnd (T.intercalate " " r))
    pad (c : cs@(_ : _)) (w : ws) = T.justifyLeft w ' ' c : pad cs ws
    pad cs _ = cs

-- | A path as the reader knows it: relative to the working directory when
-- it is under it, otherwise its last two components.
showPath :: FilePath -> FilePath -> T.Text
showPath cwd p =
  let r = makeRelative cwd p
   in T.pack $ if isAbsolute r then joinPath (lastTwo (splitDirectories p)) else normalise r
  where
    lastTwo xs = drop (length xs - 2) xs

locOf :: FilePath -> MorlocState -> Int -> Maybe MDoc
locOf cwd st i = do
  loc <- Map.lookup i (stateSourceMap st)
  p <- srcLocPath loc
  return (pretty (showPath cwd p) <> ":" <> pretty (srcLocLine loc))

-- | Each term the main module defines, in a `where` block included, by
-- name: the index of its definition, else of its signature.
type Defs = Map.Map T.Text Int

localDefs :: DAG MVar Import ExprI -> Defs
localDefs dag = case [n | r <- DAG.roots dag, Just n <- [DAG.lookupNode r dag]] of
  (ExprI _ (ModE _ es) : _) -> Map.union (Map.fromList (concatMap defined es)) (Map.fromList (concatMap signed es))
  _ -> Map.empty
  where
    defined (ExprI i (AssE v _ ws)) = (unEVar v, i) : concatMap defined ws
    defined _ = []
    signed (ExprI i (SigE (Signature v _ _))) = [(unEVar v, i)]
    signed (ExprI _ (AssE _ _ ws)) = concatMap signed ws
    signed _ = []

-- | Where a named term is defined.
defLoc :: FilePath -> MorlocState -> Defs -> Maybe EVar -> Maybe MDoc
defLoc cwd st defs v = v >>= \n -> Map.lookup (unEVar (displayName n)) defs >>= locOf cwd st

name' :: EVar -> MDoc
name' = pretty . unEVar . displayName

-- | Refuse a term the program does not have, naming those it has (DUMP-3).
checkTerms :: [T.Text] -> [T.Text] -> MorlocMonad ()
checkTerms wanted known =
  case [t | t <- wanted, t `notElem` known] of
    [] -> return ()
    missing ->
      MM.throwRejected $
        "no term named" <+> hsep (punctuate "," (map (squotes . pretty) missing))
          <> "; the terms are" <+> hsep (punctuate "," (map pretty known))

selected :: DumpOpts -> T.Text -> Bool
selected opts n = null (dumpTerms opts) || n `elem` dumpTerms opts

---------------------------------------------------------------------------
-- parse

-- | DUMP-4: the main module with its operators grouped. Grouping runs on
-- the side: the state is restored after it, so the stages that follow
-- number their nodes as a build does.
renderParse :: FilePath -> DumpOpts -> DAG MVar Import ExprI -> MorlocMonad MDoc
renderParse cwd opts dag = do
  saved <- MM.get
  grouped <- attempt (resolveOperators dag)
  st <- MM.get
  MM.put saved
  let roots = case grouped of
        Right g -> [n | r <- DAG.roots g, Just n <- [DAG.lookupNode r g]]
        Left _ -> [n | r <- DAG.roots dag, Just n <- [DAG.lookupNode r dag]]
  case roots of
    (ExprI _ (ModE m es) : _) -> do
      let named = concatMap declNames es
      checkTerms (dumpTerms opts) (unique named)
      let keep d = null (dumpTerms opts) || any (`elem` dumpTerms opts) (declNames d)
          decls = filter keep es
      return $
        if dumpAst opts
          then renderNodes False (map astExprI decls)
          else vsep ((if null (dumpTerms opts) then ["module" <+> pretty m] else []) <> map (decl cwd st) decls)
    _ -> return mempty

declNames :: ExprI -> [T.Text]
declNames (ExprI _ e) = case e of
  SigE (Signature v _ _) -> [unEVar v]
  AssE v _ _ -> [unEVar v]
  SrcE src -> [unEVar (srcAlias src)]
  _ -> []

decl :: FilePath -> MorlocState -> ExprI -> MDoc
decl cwd st (ExprI i e) = case e of
  SigE (Signature v _ et) -> at (pretty v <+> "::" <+> prettySignature (Set.toList (econs et)) (enatLabels et) (etype et))
  AssE v body wheres ->
    vsep $
      at (pretty v <+> "=" <+> expr body)
        : [indent 2 (vsep ("where" : map (indent 2 . decl cwd st) wheres)) | not (null wheres)]
  SrcE src ->
    at $
      "source" <+> pretty (srcLang src)
        <> maybe "" (\p -> " from" <+> dquotes (pretty (showPath cwd p))) (srcPath src)
        <+> dquotes (pretty (srcName src))
        <> (if unSrcName (srcName src) == unEVar (srcAlias src) then "" else " as" <+> pretty (srcAlias src))
  TypE (ExprTypeE conc v vs t _ kind) ->
    at $
      keyword <+> maybe "" (\(l, _) -> pretty l <> " ") conc <> hsep (pretty v : map param vs)
        <+> "=" <+> body
    where
      keyword = case (t, kind) of
        (NamU {}, _) -> "record"
        (_, TypedefNewtype) -> "newtype"
        (_, TypedefEnum) -> "data"
        _ -> "type"
      param (Left (p, _)) = pretty p
      param (Right p) = parens (prettyTypeU p)
      body = case t of
        NamU _ _ _ rs | not (null rs) -> flatRecord [pretty k <+> "::" <+> prettyTypeU x | (k, x) <- rs]
        _ -> prettyTypeU t
  ExpE (ExportMany symbols _) -> at ("export" <+> flatTuple (map (pretty . snd) (Set.toList symbols)))
  IstE _ cls _ ts body ->
    vsep (at ("instance" <+> pretty cls <+> hsep (map (parens . prettyTypeU) ts)) : map (indent 2 . decl cwd st) body)
  _ -> at (pretty e)
  where
    at d = maybe d (\l -> d <+> "--" <+> l) (locOf cwd st i)

-- | An expression, every application parenthesized (DUMP-4).
expr :: ExprI -> MDoc
expr (ExprI _ e) = case e of
  VarE _ v -> pretty v
  AppE f xs -> parens (hsep (map expr (f : xs)))
  LamE vs b -> parens ("\\" <> hsep (map pretty vs) <+> "->" <+> expr b)
  BopE a _ op b -> parens (expr a <+> pretty op <+> expr b)
  AnnE x t -> parens (expr x <+> "::" <+> prettyTypeU t)
  LetE bs body -> parens ("let" <+> hsep (punctuate ";" [pretty v <+> "=" <+> expr x | (v, x) <- bs]) <+> "in" <+> expr body)
  LstE xs -> flatList (map expr xs)
  TupE xs -> flatTuple (map expr xs)
  NamE rs -> flatRecord [pretty k <+> "=" <+> expr x | (k, x) <- rs]
  ConE _ n _ [] -> pretty n
  ConE _ n _ xs -> parens (hsep (pretty n : map expr xs))
  IfE c t f -> parens ("if" <+> expr c <+> "then" <+> expr t <+> "else" <+> expr f)
  DoBlockE x -> "do" <+> braces (expr x)
  EvalE x -> "!" <> expr x
  IntrinsicE intr xs -> parens (hsep (("@" <> pretty (intrinsicName intr)) : map expr xs))
  ParenE x -> expr x
  RealE x -> pretty (showRealLit x)
  IntE x -> pretty x
  LogE x -> if x then "True" else "False"
  StrE x -> dquotes (pretty x)
  UniE -> "()"
  NullE -> "Null"
  PatE p -> pretty p
  _ -> pretty e

astExprI :: ExprI -> Node
astExprI (ExprI i e) = Node [label <+> "#" <> pretty i] (map astExprI kids)
  where
    (label, kids) = case e of
      ModE m es -> ("ModE" <+> pretty m, es)
      AssE v x ws -> ("AssE" <+> pretty v, x : ws)
      VarE _ v -> ("VarE" <+> pretty v, [])
      AppE f xs -> ("AppE", f : xs)
      LamE vs b -> ("LamE" <+> hsep (map pretty vs), [b])
      BopE a _ op b -> ("BopE" <+> pretty op, [a, b])
      AnnE x t -> ("AnnE" <+> prettyTypeU t, [x])
      LetE bs b -> ("LetE" <+> hsep (map (pretty . fst) bs), map snd bs <> [b])
      LstE xs -> ("LstE", xs)
      TupE xs -> ("TupE", xs)
      NamE rs -> ("NamE" <+> hsep (map (pretty . fst) rs), map snd rs)
      ConE _ n _ xs -> ("ConE" <+> pretty n, xs)
      IfE c t f -> ("IfE", [c, t, f])
      DoBlockE x -> ("DoBlockE", [x])
      EvalE x -> ("EvalE", [x])
      IntrinsicE intr xs -> ("IntrinsicE @" <> pretty (intrinsicName intr), xs)
      ParenE x -> ("ParenE", [x])
      IstE _ cls _ _ body -> ("IstE" <+> pretty cls, body)
      RealE x -> ("RealE" <+> pretty (showRealLit x), [])
      IntE x -> ("IntE" <+> pretty x, [])
      LogE x -> ("LogE" <+> pretty (show x), [])
      StrE x -> ("StrE" <+> dquotes (pretty x), [])
      UniE -> ("UniE", [])
      NullE -> ("NullE", [])
      PatE p -> ("PatE" <+> pretty p, [])
      SigE (Signature v _ et) -> ("SigE" <+> pretty v <+> "::" <+> prettyTypeU (etype et), [])
      SrcE src -> ("SrcE" <+> pretty (srcLang src) <+> pretty (srcName src) <+> "as" <+> pretty (srcAlias src), [])
      ImpE imp -> ("ImpE" <+> pretty (importModuleName imp), [])
      ExpE _ -> ("ExpE", [])
      TypE _ -> ("TypE", [])
      ClsE _ -> ("ClsE", [])
      EffE lbl _ -> ("EffE" <+> pretty lbl, [])
      FixE _ -> ("FixE", [])

---------------------------------------------------------------------------
-- types

type TypedTree = AnnoS (Indexed TypeU) Many Int

-- | The name of a root tree.
rootName :: MorlocState -> Int -> Maybe EVar
rootName st i = treeName (stateName st) (stateRecursionTargets st) i

renderTypes :: FilePath -> Defs -> DumpOpts -> [TypedTree] -> MorlocMonad MDoc
renderTypes cwd defs opts ts = do
  st <- MM.get
  let named = [(n, t) | t@(AnnoS (Idx i _) _ _) <- ts, Just n <- [rootName st i]]
  checkTerms (dumpTerms opts) [unEVar (displayName n) | (n, _) <- named]
  return . renderNodes False $
    [typedRoot cwd defs st opts n t | (n, t) <- named, selected opts (unEVar (displayName n))]

typedRoot :: FilePath -> Defs -> MorlocState -> DumpOpts -> EVar -> TypedTree -> Node
typedRoot cwd defs st opts n t@(AnnoS (Idx i ty) _ e)
  | dumpAst opts = astTyped t
  | otherwise = Node [hsep ([name' n, "::", signature] <> maybe [] (\l -> ["--" <+> l]) (defLoc cwd st defs (Just n)))] (typedBody defs st e)
  where
    signature = case GMap.lookup i (stateSignatures st) of
      GMapJust (Monomorphic (TermTypes (Just et) _ _)) -> prettySignature (Set.toList (econs et)) (enatLabels et) (etype et)
      _ -> prettyTypeU ty

-- | The body of a root: the definition its export names, unwrapped.
typedBody :: Defs -> MorlocState -> ExprS (Indexed TypeU) Many Int -> [Node]
typedBody defs st (VarS _ m) | [x] <- toList m = typedNodes defs st x
typedBody defs st e = concat (foldExprS (\x -> [typedNodes defs st x]) e)

typedNodes :: Defs -> MorlocState -> TypedTree -> [Node]
typedNodes defs st (AnnoS (Idx _ t) _ e) = case e of
  AppS f xs
    | Just (v, ft, alts) <- named f -> [Node [typed (name' v) ft <> altLangs alts] (concatMap (local v) alts <> concatMap go xs)]
    | AnnoS (Idx _ ft) _ (CallS v) <- f -> [Node [typed ("call" <+> name' v) ft] (concatMap go xs)]
    | otherwise -> [Node ["apply ::" <+> prettyTypeU t] (go f <> concatMap go xs)]
  VarS v m -> let alts = toList m in [Node [typed (name' v) t <> altLangs alts] (concatMap (local v) alts)]
  ExeS (SrcCall (Idx _ src)) -> [Node [typed (name' (srcAlias src)) t <+> brackets (pretty (srcLang src))] []]
  BndS v -> [Node [typed (name' v) t] []]
  LetBndS v -> [Node [typed (name' v) t] []]
  CallS v -> [Node ["call" <+> name' v] []]
  LamS vs b -> [Node ["\\" <> hsep (map name' vs) <+> "->"] (go b)]
  LetS v x b -> Node ["let" <+> name' v <+> "="] (go x) : go b
  LabelS _ x -> go x
  RealS _ x -> leaf (pretty (showRealLit x))
  IntS _ x -> leaf (pretty x)
  LogS x -> leaf (if x then "True" else "False")
  StrS x -> leaf (dquotes (pretty x))
  UniS -> leaf "()"
  NullS -> leaf "Null"
  _ -> [Node [typed (pretty (kindOf e)) t] (concat (foldExprS (\x -> [go x]) e))]
  where
    go = typedNodes defs st
    leaf d = [Node [typed d t] []]
    typed d ty = d <+> "::" <+> prettyTypeU ty
    named (AnnoS (Idx _ ft) _ (VarS v m)) = Just (v, ft, toList m)
    named (AnnoS (Idx _ ft) _ (ExeS (SrcCall (Idx j src)))) = Just (srcAlias src, ft, [AnnoS (Idx j ft) j (ExeS (SrcCall (Idx j src)))])
    named _ = Nothing
    altLangs :: [TypedTree] -> MDoc
    altLangs alts = case unique [maybe "morloc" (render . pretty . srcLang) (altSource a) | a <- alts] of
      [] -> ""
      ls -> " " <> brackets (hsep (map pretty ls))
    -- a definition in the main module is shown where it is used; the
    -- library's are referenced by name only (DUMP-5)
    local v a
      | Nothing <- altSource a, Map.member (unEVar (displayName v)) defs = go a
      | otherwise = []

altSource :: AnnoS g f c -> Maybe Source
altSource (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) = Just src
altSource _ = Nothing

-- | What a node with no name of its own is.
kindOf :: ExprS g f c -> T.Text
kindOf e = case e of
  AppS {} -> "apply"
  PatS _ _ _ app -> render (pretty (patAppPattern app))
  LamS {} -> "lambda"
  LstS {} -> "list"
  TupS {} -> "tuple"
  NamS {} -> "record"
  ConS _ n _ _ -> n
  LetS {} -> "let"
  IfS {} -> "if"
  DoBlockS {} -> "do"
  EvalS {} -> "eval"
  CoerceS {} -> "coerce"
  IntrinsicS intr _ -> "@" <> intrinsicName intr
  LabelS {} -> "label"
  ShapeS {} -> "shape"
  ChoiceS _ v _ -> unEVar (displayName v)
  VarS v _ -> unEVar (displayName v)
  BndS v -> unEVar (displayName v)
  LetBndS v -> unEVar (displayName v)
  CallS v -> "call " <> unEVar (displayName v)
  ExeS (SrcCall (Idx _ src)) -> unEVar (displayName (srcAlias src))
  RealS _ x -> T.pack (showRealLit x)
  IntS _ x -> MT.show' x
  LogS x -> if x then "True" else "False"
  StrS x -> "\"" <> x <> "\""
  UniS -> "()"
  NullS -> "Null"

-- | The constructor of a node with its payload, and its children (DUMP-9).
astParts :: (Foldable f) => ExprS g f c -> (MDoc, [AnnoS g f c])
astParts e = (label, foldExprS (: []) e)
  where
    label = case e of
      UniS -> "UniS"
      NullS -> "NullS"
      BndS v -> "BndS" <+> pretty v
      VarS v xs -> "VarS" <+> pretty v <+> brackets (pretty (length xs) <+> "alternatives")
      AppS {} -> "AppS"
      PatS _ _ _ app -> "PatS" <+> pretty (patAppPattern app)
      LamS vs _ -> "LamS" <+> hsep (map pretty vs)
      LstS {} -> "LstS"
      TupS {} -> "TupS"
      NamS rs -> "NamS" <+> hsep (map (pretty . fst) rs)
      RealS _ x -> "RealS" <+> pretty (showRealLit x)
      IntS _ x -> "IntS" <+> pretty x
      LogS x -> "LogS" <+> pretty (show x)
      StrS x -> "StrS" <+> dquotes (pretty x)
      ConS _ n _ _ -> "ConS" <+> pretty n
      ExeS (SrcCall (Idx _ src)) -> "ExeS" <+> pretty (srcLang src) <+> pretty (srcName src)
      LetS v _ _ -> "LetS" <+> pretty v
      LetBndS v -> "LetBndS" <+> pretty v
      CallS v -> "CallS" <+> pretty v
      IfS {} -> "IfS"
      DoBlockS {} -> "DoBlockS"
      EvalS {} -> "EvalS"
      CoerceS {} -> "CoerceS"
      IntrinsicS intr _ -> "IntrinsicS @" <> pretty (intrinsicName intr)
      LabelS {} -> "LabelS"
      ShapeS {} -> "ShapeS"
      ChoiceS _ v _ -> "ChoiceS" <+> pretty v

astTyped :: TypedTree -> Node
astTyped (AnnoS (Idx i t) _ e) =
  let (label, kids) = astParts e
   in Node [label <+> "#" <> pretty i <+> "::" <+> prettyTypeU t] (map astTyped kids)

---------------------------------------------------------------------------
-- placement

type PoolTree = AnnoS (Indexed Type) One (Indexed Lang)

type NexusTree = AnnoS (Indexed Type) One ()

-- | Each command in export order: its pool tree, its nexus-evaluated tree,
-- or, for a generic export, its typed tree (DUMP-6); then the pool trees of
-- the helpers they call.
renderPlacement :: FilePath -> Defs -> DumpOpts -> [TypedTree] -> Emitted -> MorlocMonad MDoc
renderPlacement cwd defs opts typed em = do
  st <- MM.get
  let nameOf i = unEVar . displayName <$> rootName st i
      exports = Set.fromList (stateExports st)
      isCommand (AnnoS (Idx i _) _ _) = Set.member i exports
      -- a command's tree is rooted at an export index; every other pool tree
      -- is a helper, even one whose name matches a command's
      byName ts = Map.fromListWith (\_ old -> old) [(n, t) | t@(AnnoS (Idx i _) _ _) <- ts, isCommand t, Just n <- [nameOf i]]
      exportNames = unique [n | i <- stateExports st, Just n <- [nameOf i]]
      pools = byName (emittedPoolTrees em)
      nexus = byName (emittedNexusTrees em)
      generic = byName typed
      helpers = filter (not . isCommand) (emittedPoolTrees em)
      known = unique (exportNames <> [n | AnnoS (Idx i _) _ _ <- helpers, Just n <- [nameOf i]])
  checkTerms (dumpTerms opts) known
  let rootOf n = case (Map.lookup n pools, Map.lookup n nexus, Map.lookup n generic) of
        (Just t, _, _) -> poolRoot cwd defs st opts t
        (_, Just t, _) -> nexusRoot cwd defs st opts t
        (_, _, Just t@(AnnoS (Idx i _) _ _)) -> [typedRoot cwd defs st opts (maybe (EV n) id (rootName st i)) t]
        _ -> []
      wanted = filter (selected opts) exportNames
      wantedTrees = [t | n <- wanted, Just t <- [Map.lookup n pools]]
      wantedHelpers = [t | not (null (dumpTerms opts)), t <- helpers, Just n <- [nameOf (rootIndex t)], selected opts n]
      seeds = concatMap treeCalls wantedTrees <> concat [treeCalls t | n <- wanted, Just t <- [Map.lookup n nexus]] <> concatMap treeCalls wantedHelpers
      reached = Set.fromList (map rootIndex wantedHelpers) <> reachableHelpers st seeds helpers
      inSet (AnnoS (Idx i _) _ _) = Set.member i reached
      shownHelpers = [t | t <- helpers, null (dumpTerms opts) || inSet t]
      body = concatMap rootOf wanted <> concatMap (poolRoot cwd defs st opts) shownHelpers
      shown = wantedTrees <> shownHelpers
      langs = unique [l | t <- shown, Idx _ l <- collectIdx t]
      crossings = sum (map countCrossings shown)
      footer =
        [ "pools" <+> hsep (map pretty langs) <> ";" <+> "crossings" <+> pretty crossings
        | not (dumpAst opts), not (null shown)
        ]
      checks = maybe [] (map pretty) (stateCostCheck st)
  return (vsep ([renderNodes (not (dumpAst opts)) body] <> footer <> checks))

collectIdx :: AnnoS g One c -> [c]
collectIdx (AnnoS _ c e) = c : concat (foldExprS (\x -> [collectIdx x]) e)

rootIndex :: AnnoS (Indexed Type) f c -> Int
rootIndex (AnnoS (Idx i _) _ _) = i

-- | The names a tree calls.
treeCalls :: AnnoS g One c -> [EVar]
treeCalls (AnnoS _ _ e) = case e of
  CallS v -> [v]
  VarS v (One x) -> v : treeCalls x
  _ -> concat (foldExprS (\x -> [treeCalls x]) e)

-- | The helper trees reached from a set of called names, transitively, by
-- the names their recursive calls use.
reachableHelpers :: MorlocState -> [EVar] -> [PoolTree] -> Set.Set Int
reachableHelpers st seeds helpers = go Set.empty seeds
  where
    byName = Map.fromList [(v, t) | t@(AnnoS (Idx i _) _ _) <- helpers, Just v <- [rootName st i]]
    go seen [] = seen
    go seen (v : vs) = case Map.lookup v byName of
      Just t@(AnnoS (Idx i _) _ _)
        | not (Set.member i seen) -> go (Set.insert i seen) (treeCalls t <> vs)
      _ -> go seen vs

countCrossings :: PoolTree -> Int
countCrossings = go Nothing
  where
    go parent (AnnoS _ (Idx _ l) e) =
      (if maybe False (/= l) parent then 1 else 0) + sum (foldExprS (\x -> [go (Just l) x]) e)

poolRoot :: FilePath -> Defs -> MorlocState -> DumpOpts -> PoolTree -> [Node]
poolRoot cwd defs st opts t@(AnnoS (Idx i ty) (Idx _ l) _)
  | dumpAst opts = [astPool t]
  | otherwise =
      [ Node
          [ maybe "?" name' (rootName st i)
          , pretty l
          , hsep (["::", pretty ty] <> maybe [] (\loc -> ["--" <+> loc]) (defLoc cwd st defs (rootName st i)))
          ]
          (placementNodes cwd (Just l) t)
      ]

astPool :: PoolTree -> Node
astPool (AnnoS (Idx i t) (Idx _ l) e) =
  let (label, kids) = astParts e
   in Node [label <+> "#" <> pretty i <+> "::" <+> pretty t <+> brackets (pretty l)] (map astPool kids)

nexusRoot :: FilePath -> Defs -> MorlocState -> DumpOpts -> NexusTree -> [Node]
nexusRoot cwd defs st opts t@(AnnoS (Idx i ty) _ _)
  | dumpAst opts = [astNexus t]
  | otherwise =
      [ Node
          [ maybe "?" name' (rootName st i)
          , "nexus"
          , hsep (["::", pretty ty] <> maybe [] (\loc -> ["--" <+> loc]) (defLoc cwd st defs (rootName st i)))
          ]
          (nexusNodes t)
      ]
  where
    nexusNodes (AnnoS _ _ e) = case e of
      AppS f xs | Just v <- callName f -> Node [name' v, "nexus"] (concatMap nexusNodes xs) : []
      VarS v (One x) -> [Node [name' v, "nexus"] (nexusNodes x)]
      ExeS (SrcCall (Idx _ src)) -> [Node [name' (srcAlias src), "nexus"] []]
      CallS v -> [Node ["call" <+> name' v, "nexus"] []]
      _ -> concat (foldExprS (\x -> [nexusNodes x]) e)

astNexus :: NexusTree -> Node
astNexus (AnnoS (Idx i t) _ e) =
  let (label, kids) = astParts e
   in Node [label <+> "#" <> pretty i <+> "::" <+> pretty t] (map astNexus kids)

callName :: AnnoS g One c -> Maybe EVar
callName (AnnoS _ _ (VarS v _)) = Just v
callName (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) = Just (srcAlias src)
callName (AnnoS _ _ (CallS v)) = Just (EV ("call " <> unEVar v))
callName _ = Nothing

-- | One line per named call, in the language its implementation runs in;
-- an unnamed node is listed only where its language differs from the line
-- above it. A line in another language than its parent names the crossing
-- and the type that crosses (DUMP-6).
placementNodes :: FilePath -> Maybe Lang -> PoolTree -> [Node]
placementNodes cwd = go
  where
    go :: Maybe Lang -> PoolTree -> [Node]
    go parent (AnnoS (Idx _ ty) (Idx _ lang) e) = case e of
      AppS f@(AnnoS (Idx _ fty) (Idx _ headLang) _) xs
        | Just v <- callName f ->
            [Node (columns headLang (name' v) (impl f) fty) (concatMap (go (Just headLang)) (definition f <> xs))]
      VarS v (One body) -> [Node (columns lang (name' v) (impl body) ty) (concatMap (go (Just lang)) (definition' body))]
      ExeS (SrcCall (Idx _ src)) -> [Node (columns lang (name' (srcAlias src)) (srcDoc src) ty) []]
      CallS v -> [Node (columns lang ("call" <+> name' v) [] ty) []]
      LetBndS v | moved -> [Node (columns lang (name' v) [] ty) []]
      BndS v | moved -> [Node (columns lang (name' v) [] ty) []]
      _ | moved -> [Node (columns lang (pretty (kindOf e)) [] ty) (concat (foldExprS (\x -> [go (Just lang) x]) e))]
      _ -> concat (foldExprS (\x -> [go (Just lang) x]) e)
      where
        moved = maybe False (/= lang) parent
        columns l n detail t =
          let crossing = case parent of
                Just p | p /= l -> [pretty p <> "->" <> pretty l <+> "::" <+> pretty t]
                _ -> []
           in [n, pretty l, concatWith (\a b -> a <> "  " <> b) (detail <> crossing)]

    impl (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) = srcDoc src
    impl (AnnoS _ _ (VarS _ (One x))) = impl x
    impl _ = []

    srcDoc src =
      [ hsep $
          maybe [] (\p -> [pretty (showPath cwd p)]) (srcPath src)
            <> [pretty (srcName src) | unSrcName (srcName src) /= unEVar (srcAlias src)]
      ]

    definition (AnnoS _ _ (VarS _ (One body))) = definition' body
    definition _ = []

    definition' (AnnoS _ _ (ExeS _)) = []
    definition' body = [body]

---------------------------------------------------------------------------
-- pools

-- | Each pool's manifolds as the translator receives them (DUMP-7), with a
-- count of the conversions shown.
renderPools :: DumpOpts -> Emitted -> [(Lang, [SerialManifold])] -> MorlocMonad MDoc
renderPools opts em pools = do
  st <- MM.get
  let exports = stateExports st
      treeIds = exports <> [i | AnnoS (Idx i _) _ _ <- emittedPoolTrees em]
      names = Map.fromList [(i, unEVar (displayName v)) | i <- treeIds, Just v <- [rootName st i]]
      known = unique (Map.elems names)
  checkTerms (dumpTerms opts) known
  case dumpLang opts of
    Just l | l `notElem` [langNameText lang | (lang, _) <- pools] ->
      MM.throwRejected $ "the program has no" <+> pretty l <+> "pool; its pools are" <+> hsep (map (pretty . fst) pools)
    _ -> return ()
  let wantedIds = Set.fromList [i | (i, n) <- Map.toList names, n `elem` dumpTerms opts]
      byId = Map.fromListWith (<>) [(i, [m]) | (_, ms) <- pools, m@(SerialManifold i _ _ _ _) <- ms]
      reached = closure byId wantedIds
      keep (SerialManifold i _ _ _ _) = null (dumpTerms opts) || Set.member i reached
      style = if dumpAst opts then PseudoAst else PseudoClean
      shownPools =
        [ (lang, kept)
        | (lang, ms) <- pools
        , maybe True (== langNameText lang) (dumpLang opts)
        , let kept = filter keep ms
        , not (null kept)
        ]
      rendered = [(lang, pseudocodeManifolds style names ms) | (lang, ms) <- shownPools]
      total = mconcat [c | (_, (_, c)) <- rendered]
      footer =
        [ "serialize" <+> pretty (countSerialize total) <> ", deserialize" <+> pretty (countDeserialize total)
            <> ", foreign calls" <+> pretty (countForeignCalls total)
        | not (null rendered)
        ]
  return $ vsep ([vsep ["pool" <+> pretty lang, indent 2 doc] | (lang, (doc, _)) <- rendered] <> footer)
  where
    langNameText = render . pretty

-- | The manifold ids reachable from a set, through every call a manifold
-- makes, across pools.
closure :: Map.Map Int [SerialManifold] -> Set.Set Int -> Set.Set Int
closure byId start = go start (Set.toList start)
  where
    go seen [] = seen
    go seen (i : is) =
      let refs = concatMap manifoldRefs (Map.findWithDefault [] i byId)
          new = [r | r <- refs, not (Set.member r seen)]
       in go (foldr Set.insert seen new) (new <> is)

manifoldRefs :: SerialManifold -> [Int]
manifoldRefs = runIdentity . foldWithSerialManifoldM ops
  where
    ops =
      FoldWithManifoldM
        { opFoldWithSerialManifoldM = \_ m@(SerialManifold_ i _ _ _ _) -> return (i : foldlSM (<>) [] m)
        , opFoldWithNativeManifoldM = \_ m@(NativeManifold_ i _ _ _ _) -> return (i : foldlNM (<>) [] m)
        , opFoldWithSerialExprM = \_ e -> return (ownS e <> foldlSE (<>) [] e)
        , opFoldWithNativeExprM = \_ e -> return (ownN e <> foldlNE (<>) [] e)
        , opFoldWithSerialArgM = \_ a -> return (foldlSA (<>) [] a)
        , opFoldWithNativeArgM = \_ a -> return (foldlNA (<>) [] a)
        }
    ownS (AppPoolS_ _ (PoolCall mid _ _ _) _) = [mid]
    ownS (AppRecS_ _ mid _) = [mid]
    ownS (AppForeignRecS_ _ mid _ _) = [mid]
    ownS _ = []
    ownN (AppExeN_ _ (RecCallP mid _) _) = [mid]
    ownN (ExeN_ _ (RecCallP mid _)) = [mid]
    ownN _ = []
