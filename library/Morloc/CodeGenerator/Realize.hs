{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Realize
Description : Select concrete implementations for each polymorphic call site
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

When a term has multiple candidate implementations (different languages,
different source files), this pass selects the best one at each call site
based on language affinity and minimizing cross-language transitions. The
result is a fully-realized tree where every node has exactly one
implementation.
-}
module Morloc.CodeGenerator.Realize
  ( realityCheck
  , removeVarS
  , placeNormalized
  , evidenceProblem
  , treeName
  , instanceLanguages
  ) where

import Data.Foldable (toList)
import Morloc.Data.Zip (indexed, zip3Same, zipSame)
import Morloc.CodeGenerator.Serial (containsEffectT, containsFunT)
import Morloc.CodeGenerator.Value (etaParts, isValue, isValueWith)
import Morloc.CodeGenerator.HostProvenance (HostLimit (..), planHostFunctions, sameTermSources)
import Morloc.CodeGenerator.LambdaEval (reindexTree)
import Morloc.Frontend.Namespace (newIndex)
import Morloc.Frontend.Rename (displayName)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc
import Morloc.Data.Map (Map)
import qualified Morloc.Data.Map as Map
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import qualified Data.Set as Set
import Data.Graph (SCC (..), stronglyConnComp)
import qualified Data.List as List
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import qualified Morloc.LangRegistry as LR
import qualified Morloc.CodeGenerator.Infer as Infer
import qualified Morloc.BaseTypes as BT
import qualified Morloc.Frontend.Instances as FI
import qualified Morloc.TypeEval as TE
import Morloc.Typecheck.Internal (getterMethods, indexMethods, prettyConstraint, sliceMethods)

-- | How the cost check report names a node that has no name of its own.
nodeKind :: ExprS g f c -> MT.Text
nodeKind e = case e of
  AppS {} -> "application"
  PatS {} -> "application"
  LamS {} -> "lambda"
  LstS {} -> "list"
  TupS {} -> "tuple"
  NamS {} -> "record"
  ConS _ n _ _ -> n
  LetS {} -> "let"
  IfS {} -> "if"
  DoBlockS {} -> "do"
  EvalS {} -> "eval"
  CoerceS {} -> "cast"
  IntrinsicS {} -> "intrinsic"
  LabelS {} -> "label"
  VarS v _ -> unEVar (displayName v)
  BndS v -> unEVar (displayName v)
  LetBndS v -> unEVar (displayName v)
  CallS v -> "call " <> unEVar (displayName v)
  ExeS (SrcCall (Idx _ src)) -> unEVar (displayName (srcAlias src))
  _ -> "value"

-- | Why no language can run a bracket step.
data PatPlacementError
  = PatMethodMissing FI.MissingMethod
  | -- | The receiver's instance and the bounds' casts share no language.
    PatNoCommonLanguage (Evidence, [Lang]) [(Evidence, [Lang])]
  | -- | A bound's cast is written only in morloc, which no pool calls here.
    PatBoundByBody Evidence

-- | An instance and the languages it can be called in, for a message.
served :: (Evidence, [Lang]) -> MDoc
served (ev, ls) = evidenceName ev <+> "runs only in" <+> hsep (punctuate "," (map pretty ls))

-- | An instance, for a message.
evidenceName :: Evidence -> MDoc
evidenceName ev = case ev of
  EvInstance key _ _ -> "the instance" <+> prettyConstraint (FI.keyConstraint key)
  _ -> "its evidence"

-- | The languages a step served by an instance can run in: those whose pools
-- can call the selected instances. Only a pool can call one, so the step leaves
-- the nexus (PAT-5), unless the receiver is a list on the wire and native
-- list access does what the instance does.
instanceLanguages :: Path -> Scope -> InstanceEnv -> Indexed Type -> PatEvidence -> PatApp a -> Either PatPlacementError [Lang]
instanceLanguages library scope env (Idx _ ft) pev app = case (ft, app, patReceiver pev) of
  (FunT (_ : r : _) _, PatIndex _ _, Just ev) -> onReceiver indexMethods r ev
  (FunT (_ : _ : _ : r : _) _, PatSlice {}, Just ev) -> onReceiver sliceMethods r ev
  (FunT ins _, PatGet _ bs _, Just ev) | r : _ <- drop (length bs) ins -> onReceiver getterMethods r ev
  _ -> Right []
  where
    onReceiver methods r ev = case FI.evidenceMethod methods ev of
      Just m
        | isList (TE.wireParentRoot scope (type2typeu r)) && FI.nativeServes library env ev m -> Right []
        | otherwise -> do
            ls <- langsOf ev m
            let bevs = [b | Just b <- patBounds pev]
            bounds <- zipSame bevs <$> mapM (\b -> langsOf b (EV "__to_index__")) bevs
            case [b | (b, []) <- bounds, FI.methodHasBody env b (EV "__to_index__")] of
              b : _ -> Left (PatBoundByBody b)
              [] -> case [l | l <- ls, all ((l `elem`) . snd) bounds] of
                []
                  | not (null ls) && not (null bounds) && all (not . null . snd) bounds ->
                      Left (PatNoCommonLanguage (ev, ls) bounds)
                common -> Right common
      Nothing -> Right []
    isList t = extractKey t == BT.list
    langsOf ev m = case FI.methodImpls FI.usePolicy env ev m of
      Right impls -> Right (unique [srcLang src | ImplSource _ (Idx _ src) <- impls])
      Left e -> Left (PatMethodMissing e)

realityCheck ::
  -- | one AST forest for each command exported from main
  [AnnoS (Indexed Type) Many Int] ->
  MorlocMonad
    ( [AnnoS (Indexed Type) One ()]
    , [AnnoS (Indexed Type) One (Indexed Lang)]
    )
realityCheck es = do
  mapM_ checkEvidence es
  names <- MM.gets stateSpecNames
  let isSpec (AnnoS _ _ (VarS v _)) = Set.member v names
      isSpec _ = False
      (specs, roots) = List.partition isSpec es
  -- shared specializations first, each scored once, in the order their uses
  -- need them (a specialization's own shared references come before it)
  (tables, finishers) <- foldM scoreSpec (Map.empty, Map.empty) specs
  -- select a single instance at each node of each exported tree, and
  -- separate unrealized (general) trees from realized ones
  (gASTs0, rASTs00) <-
    mapM (\e -> realize tables noPins e >>= \(_, finish) -> finish Nothing) roots
      |>> partitionEithers
  rASTs0 <- realizeDemanded finishers rASTs00
  let takesFunction = Set.fromList [v | AnnoS (Idx _ (FunT ts _)) _ (VarS v _) <- specs, any containsFunT ts]
  gASTs1 <- nexusDemanded finishers takesFunction gASTs0

  -- Extract non-exported recursive helpers into their own rASTs.
  -- This must happen before removeVarS so we can find the VarS wrappers.
  rASTs1 <- extractRecursiveHelpers rASTs0

  -- Now dissolve remaining (non-recursive) VarS wrappers
  let gASTs = map removeVarS gASTs1
      rASTs = map (headInBody . removeVarS) rASTs1

  return (gASTs, rASTs)

type Scored = AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])

-- | Finish realizing a scored tree, with the language of the context it is
-- used in (or none, for a root).
type Finisher =
  Maybe Lang ->
  MorlocMonad (Either (AnnoS (Indexed Type) One ()) (AnnoS (Indexed Type) One (Indexed Lang)))

-- | Score a shared specialization once: its table serves every use.
scoreSpec ::
  (Map EVar [(Lang, Score)], Map EVar Finisher) ->
  AnnoS (Indexed Type) Many Int ->
  MorlocMonad (Map EVar [(Lang, Score)], Map EVar Finisher)
scoreSpec (tables, finishers) spec@(AnnoS _ _ (VarS v _)) = do
  (AnnoS _ (Idx _ scores) _, finish) <- realize tables noPins spec
  return (Map.insert v scores tables, Map.insert v finish finishers)
scoreSpec acc _ = return acc

-- | Realize each shared specialization once per language its uses demand,
-- and point each use at its copy. A use's language is the one its call was
-- given; the copy is named by the language its root lands in, so uses that
-- land alike share one copy. Copies are realized as their own uses are
-- found, until none is new (the specializations form no cycle).
realizeDemanded ::
  Map EVar Finisher ->
  [AnnoS (Indexed Type) One (Indexed Lang)] ->
  MorlocMonad [AnnoS (Indexed Type) One (Indexed Lang)]
realizeDemanded finishers trees0
  | Map.null finishers = return trees0
  | otherwise = do
      (named, copies) <- loop Map.empty Map.empty [] (concatMap demands trees0)
      return (map (renameUses named) (trees0 <> copies))
  where
    demands t = [(v, l) | AnnoS _ (Idx _ l) (CallS v) <- annoNodes t, Map.member v finishers]
    loop named _ copies [] = return (named, copies)
    loop named landed copies (d@(v, l) : ds)
      | Map.member d named = loop named landed copies ds
      | otherwise = case Map.lookup v finishers of
          Nothing -> loop named landed copies ds
          Just finish -> finish (Just l) >>= \r -> case r of
            Left _ -> MM.throwCompilerBug $ "a shared specialization has no language:" <+> pretty v
            Right tree@(AnnoS _ (Idx _ l') _) -> case Map.lookup (v, l') landed of
              Just name -> loop (Map.insert d name named) landed copies ds
              Nothing -> do
                let name = EV (unEVar v <> "@" <> langName l')
                    firstCopy = not (any ((== v) . fst) (Map.keys landed))
                copy@(AnnoS (Idx gi _) _ _) <- renameRoot name <$> if firstCopy then return tree else reindexOne tree
                MM.modify' (\st -> st {stateRecursionTargets = Map.insert name gi (stateRecursionTargets st)})
                loop (Map.insert d name named) (Map.insert (v, l') name landed) (copies <> [copy]) (ds <> demands copy)
    renameUses named = go
      where
        go (AnnoS g c@(Idx _ l) (CallS v))
          | Just name <- Map.lookup (v, l) named = AnnoS g c (CallS name)
        go (AnnoS g c e) = AnnoS g c (mapExprS go e)

-- | The calls of shared specializations in trees the nexus evaluates. The
-- nexus calls a first-order one by name: its copy with no language joins
-- the trees as a named function ('stateNamedGasts'). The nexus holds no
-- function values, so one that takes a function is copied into each call
-- instead, as a term is expanded in place.
nexusDemanded ::
  Map EVar Finisher ->
  Set.Set EVar ->
  [AnnoS (Indexed Type) One ()] ->
  MorlocMonad [AnnoS (Indexed Type) One ()]
nexusDemanded finishers takesFunction trees0
  | Map.null finishers = return trees0
  | otherwise = do
      namedRef <- MM.liftIO (newIORef Map.empty)
      copiesRef <- MM.liftIO (newIORef [])
      finishedRef <- MM.liftIO (newIORef Map.empty)
      -- each specialization is finished once; every use takes a fresh copy
      let pure' v = do
            finished <- MM.liftIO (readIORef finishedRef)
            tree <- case (Map.lookup v finished, Map.lookup v finishers) of
              (Just g, _) -> return g
              (_, Nothing) -> MM.throwCompilerBug $ "no shared specialization" <+> pretty v
              (_, Just finish) -> finish Nothing >>= \r -> case r of
                Left g -> MM.liftIO (modifyIORef finishedRef (Map.insert v g)) >> return g
                Right _ -> MM.throwCompilerBug $ "a shared specialization called by the nexus has a language:" <+> pretty v
            reindexWith return tree
          rewrite (AnnoS g c e) = case e of
            CallS v
              | Map.member v finishers ->
                  if Set.member v takesFunction
                    then pure' v >>= rewrite . removeVarS
                    else do
                      done <- MM.liftIO (readIORef namedRef)
                      case Map.lookup v done of
                        Just name -> return (AnnoS g c (CallS name))
                        Nothing -> do
                          let name = EV (unEVar v <> "@nexus")
                          MM.liftIO (modifyIORef namedRef (Map.insert v name))
                          -- a copy of its own: a pool may hold another
                          copy@(AnnoS (Idx ri _) _ _) <- renameRoot name <$> (pure' v >>= rewrite)
                          MM.modify' (\st -> st {stateNamedGasts = Map.insert ri name (stateNamedGasts st)})
                          MM.liftIO (modifyIORef copiesRef (<> [copy]))
                          return (AnnoS g c (CallS name))
            _ -> AnnoS g c <$> mapExprSM rewrite e
      trees <- mapM rewrite trees0
      copies <- MM.liftIO (readIORef copiesRef)
      return (trees <> copies)

-- | The realize objective (COST-1), compared lexicographically: whether any
-- part is unrealizable; crossings between pools at each depth, the
-- deepest first (COST-4); changes of language within one pool; calls in each
-- language by preference rank, the least preferred first (COST-16); and the
-- number of calls, so a sourced implementation beats a definition that makes
-- several. The lists are indexed from 0.
data Score = Score
  { scoreUnrealizable :: !Int
  , scoreCrossings :: ![Int] -- ^ by depth, depth 0 first
  , scoreSwitches :: !Int
  , scorePreference :: ![Int] -- ^ calls by preference rank, most preferred first
  , scoreSize :: !Int
  }
  deriving (Show)

instance Eq Score where
  a == b = compare a b == EQ

instance Ord Score where
  compare (Score u1 c1 w1 p1 z1) (Score u2 c2 w2 p2 z2) =
    compare u1 u2 <> lastFirst c1 c2 <> compare w1 w2 <> lastFirst p1 p2 <> compare z1 z2
    where
      lastFirst xs ys =
        let n = max (length xs) (length ys)
            pad zs = reverse (zs <> replicate (n - length zs) 0)
         in compare (pad xs) (pad ys)

instance Semigroup Score where
  Score u1 c1 w1 p1 z1 <> Score u2 c2 w2 p2 z2 =
    Score (u1 + u2) (addLevels c1 c2) (w1 + w2) (addLevels p1 p2) (z1 + z2)

instance Monoid Score where
  mempty = Score 0 [] 0 [] 0

addLevels :: [Int] -> [Int] -> [Int]
addLevels (x : xs) (y : ys) = x + y : addLevels xs ys
addLevels xs [] = xs
addLevels [] ys = ys

-- | A score counted @k@ deeper: only its crossings move.
deeper :: Int -> Score -> Score
deeper k sc
  | k <= 0 || null (scoreCrossings sc) = sc
  | otherwise = sc {scoreCrossings = replicate k 0 <> scoreCrossings sc}

-- | One call of a sourced function in a language (COST-1 rules 2 and 3).
callScore :: LangRegistry -> Lang -> Score
callScore registry l =
  mempty
    { scorePreference = replicate (LR.registryPreference registry (langName l)) 0 <> [1]
    , scoreSize = 1
    }

-- | A scored child as its parent sees it: its type, whether code
-- generation always builds it in its parent's language, how much deeper
-- than its parent it is (COST-4), and its table.
data Kid = Kid Type Bool Int [(Lang, Score)]

kidTable :: Kid -> [(Lang, Score)]
kidTable (Kid _ _ _ table) = table

-- | A node collapse places in its parent's language whatever it costs:
-- a constructor application, and a container of function values
-- ('collapseElement').
pinnedToParent :: ExprS (Indexed Type) f a -> Bool
pinnedToParent ConS {} = True
pinnedToParent (LabelS _ (AnnoS _ _ e)) = pinnedToParent e
pinnedToParent e = isFunctionalData e

-- | A let or a conditional whose value is a function built beneath it. A
-- function value does not cross between languages, so the node is placed in
-- its parent's language wherever its table offers that.
carriesFunction :: Type -> ExprS g f a -> Bool
carriesFunction (FunT _ _) (LetS _ _ _) = True
carriesFunction (FunT _ _) (IfS _ _ _) = True
carriesFunction _ _ = False

-- State for the realize scoring algorithm
data RState = RState
  { rLangs :: [Lang]
  -- | The arguments of the application whose head is being scored, each
  -- with its type and table, for the head's lambda to bind.
  , rApplied :: [(Type, [(Lang, Score)])]
  -- | A lambda parameter bound to a function value: the table of that value.
  , rBndVars :: Map EVar [(Lang, Score)]
  -- | A let-bound variable: the table of a reference to it when its value
  -- is or holds a function, 'Nothing' for data, whose references are free.
  , rLetVars :: Map EVar (Maybe [(Lang, Score)])
  -- | When rescoring a placement collapse built: the language of every node
  -- it kept ('Nothing' for a language-free one), so each table is cut to
  -- the choice made and each term to the implementation chosen.
  , rForced :: Maybe (Map Int (Maybe Lang))
  -- | When rescoring: every language the built placement uses.
  , rForcedLangs :: [Lang]
  -- | The names called beneath each node.
  , rBelow :: Map Int (Set.Set EVar)
  -- | When rescoring: for each reference collapse gave a copy, the
  -- languages of that copy's nodes.
  , rCopies :: Map Int (Map Int (Maybe Lang))
  -- | The definition of each let-bound name in scope.
  , rLetDefs :: Map EVar (AnnoS (Indexed Type) Many Int)
  }

emptyRState =
  RState
    { rLangs = []
    , rApplied = []
    , rBndVars = Map.empty
    , rLetVars = Map.empty
    , rForced = Nothing
    , rForcedLangs = []
    , rBelow = Map.empty
    , rCopies = Map.empty
    , rLetDefs = Map.empty
    }

-- | Beta-reduce literal-lambda-head applications, @(\\v -> body) arg@, on the
-- ambiguous @Many@ tree BEFORE scoring. Only applications whose head is a literal
-- 'LamS' are reduced (never a @VarS (Many ..)@ head, which may mix a reducible
-- lambda and an irreducible source call and so must wait for the Many->One
-- collapse, cf. 'Morloc.CodeGenerator.LambdaEval'). Reduction is restricted to
-- parameters used AT MOST ONCE, making substitution a pure move (no cloning, no
-- reindexing): this cannot bloat and needs no fresh indices. Multiply-used
-- redexes are left for the post-collapse 'applyLambdas'.
--
-- A point-free composition chain @id . id . ..@ desugars to nested
-- singly-used literal-lambda redexes that collapse here to a single
-- @\\x -> x@, so the scorer sees the chain's calls rather than its
-- plumbing.
normalizePop1 ::
  (EVar -> Maybe Int) ->
  AnnoS (Indexed Type) Many Int ->
  MorlocMonad (AnnoS (Indexed Type) Many Int)
-- empty lambda, no args left: unwrap
normalizePop1 sp (AnnoS g1 _ (AppS (AnnoS _ _ (LamS [] (AnnoS _ c2 e))) [])) =
  normalizePop1 sp (AnnoS g1 c2 e)
-- empty lambda with remaining args (over-application): unwrap the spent layer
normalizePop1 sp (AnnoS g1 c1 (AppS (AnnoS _ _ (LamS [] body)) es@(_ : _))) =
  normalizePop1 sp (AnnoS g1 c1 (AppS body es))
-- beta-reduce one parameter. A value used at most once is substituted (a pure
-- move). An argument that is not a value is evaluated once at the application,
-- so a data argument is bound by a let; a function- or suspension-typed one is
-- left for 'applyLambdas'.
normalizePop1 sp
  ( AnnoS
      i1@(Idx i1n i1t)
      tb1
      ( AppS
          (AnnoS (Idx i2 (FunT (tv : tas) tb2)) c (LamS (v : vs) e2))
          (e1 : es)
        )
    )
    | valueArg && countRefsMany v e2 <= 1 =
        normalizePop1 sp $ residual (substFreeBnd v e1 e2)
    | not valueArg && not (isFunT tv) && not (isEffT tv) = do
        e1' <- normalizePop1 sp e1
        letIx <- newIndex i1n
        body <- normalizePop1 sp (residual (rebindFreeBnd v e2))
        return (AnnoS (Idx letIx i1t) tb1 (LetS v e1' body))
  where
    valueArg = isValueWith sp e1
    residual body =
      AnnoS i1 tb1 $ AppS (AnnoS (Idx i2 (FunT tas tb2)) c (LamS vs body)) es
    isFunT (FunT _ _) = True
    isFunT _ = False
    -- a suspension's own arguments are bound by 'applyLambdas' before the
    -- suspension is shared ('hoistThunkArgs')
    isEffT (EffectT _ _) = True
    isEffT _ = False
-- application to no args: unwrap
normalizePop1 sp (AnnoS g1 _ (AppS (AnnoS _ c2 e) [])) =
  normalizePop1 sp (AnnoS g1 c2 e)
-- every other node (incl. multiply-used or Many-headed applications): recurse
normalizePop1 sp (AnnoS g c e) = AnnoS g c <$> mapExprSM (normalizePop1 sp) e

-- | Count free @BndS@/@LetBndS@ references to @v@, stopping at any binder that
-- shadows @v@. Mirrors 'Morloc.CodeGenerator.LambdaEval.countRefs' for the @Many@
-- tree so counting and 'substFreeBnd' agree on exactly which sites they touch.
countRefsMany :: EVar -> AnnoS (Indexed Type) Many Int -> Int
countRefsMany v = go
  where
    go (AnnoS _ _ (BndS v')) | v == v' = 1
    go (AnnoS _ _ (LetBndS v')) | v == v' = 1
    go (AnnoS _ _ (LamS vs _)) | v `elem` vs = 0
    go (AnnoS _ _ (LetS v' e1 _)) | v == v' = go e1
    go (AnnoS _ _ e) = getSum (foldExprS (Sum . go) e)

-- | Replace every free reference to @v@ with @r@, stopping at shadowing binders.
-- Callers guarantee at most one free occurrence, so this is a pure move (the
-- reference is replaced in place; nothing is cloned or reindexed).
substFreeBnd ::
  EVar ->
  AnnoS (Indexed Type) Many Int ->
  AnnoS (Indexed Type) Many Int ->
  AnnoS (Indexed Type) Many Int
substFreeBnd v r = go
  where
    go (AnnoS _ _ (BndS v')) | v == v' = r
    go (AnnoS _ _ (LetBndS v')) | v == v' = r
    go e0@(AnnoS _ _ (LamS vs _)) | v `elem` vs = e0
    -- a non-recursive let shadows v in its body, not in its right-hand side
    go (AnnoS g c (LetS v' e1 e2)) | v == v' = AnnoS g c (LetS v' (go e1) e2)
    go (AnnoS g c e) = AnnoS g c (mapExprS go e)

-- | Rebind every free lambda-bound reference to @v@ as a let-bound one, for a
-- parameter turned into a @let@.
rebindFreeBnd :: EVar -> AnnoS (Indexed Type) Many Int -> AnnoS (Indexed Type) Many Int
rebindFreeBnd v = go
  where
    go (AnnoS g c (BndS v')) | v == v' = AnnoS g c (LetBndS v)
    go e0@(AnnoS _ _ (LamS vs _)) | v `elem` vs = e0
    go (AnnoS g c (LetS v' e1 e2)) | v == v' = AnnoS g c (LetS v' (go e1) e2)
    go (AnnoS g c e) = AnnoS g c (mapExprS go e)

{- | Choose a single concrete implementation. In the future, this component
may be one of the more complex components of the morloc compiler. It will
probably need to be implemented using an optimizing SMT solver. It will
also need benchmarking data from all the implementations and possibly
statistical info describing inputs.
-}
realize ::
  Map EVar [(Lang, Score)] ->
  Pins ->
  AnnoS (Indexed Type) Many Int ->
  MorlocMonad (Scored, Finisher)
realize tables pins s0 = do
  registry <- MM.gets stateLangRegistry
  -- A term that calls nothing sourced has no language of its own and is
  -- evaluated by the nexus. That evaluator has no name to call a function
  -- by -- it knows only the variables a lambda binds -- so a term that
  -- calls itself cannot run there and must be given a pool. The languages
  -- offered are those the program declares concrete types for, which are
  -- the pools it can build; one of them is chosen by the ordinary scoring,
  -- so the choice follows whatever else the term touches.
  --
  -- A replay entry that drives a saved stream frame by frame (@replay) needs
  -- a pool for the same reason: only a pool can call its sink per frame. Its
  -- command streams from a sourced producer, so the program has a pool.
  specNames <- MM.gets stateSpecNames
  let AnnoS (Idx i0 _) _ _ = s0
      selfCalling = anyCallS (not . (`Set.member` specNames)) s0
      replays = anyIntrinsicS IntrReplay s0
  standalone <- isJust <$> MM.gets stateStandalone
  langs <-
    if selfCalling || replays
      then do
        scopes <- MM.gets stateConcreteTypedefs
        case unique (map (LR.poolOf registry) (Map.keys scopes)) of
          []
            | selfCalling && standalone ->
                MM.throwSourcedError i0 $
                  "this function calls itself, and a function that calls itself needs a"
                    <+> "language to run in. Import a Rust module (`import root-rust`) to give"
                    <+> "the program one."
            | selfCalling ->
                MM.throwSourcedError i0 $
                  "this function calls itself, and a function that calls itself needs a"
                    <+> "language to run in: the nexus evaluates an expression but cannot"
                    <+> "call a function by name. Import a language module (`import"
                    <+> "root-py`, `root-cpp`, ...) to give the program a pool."
            | otherwise ->
                MM.throwCompilerBugAt i0 "a replay entry in a program with no pool language"
          ls -> return ls
      else return []
  realizeWithRegistry registry tables pins langs s0

-- | CLS-2, CLS-16: a method use reaches realization with the evidence of
-- the one instance its use selected, never a signature's assumption, and
-- with only implementations selected for that instance.
checkEvidence :: AnnoS (Indexed Type) Many Int -> MorlocMonad ()
checkEvidence root = do
  GMap idmap sigmap <- MM.gets stateSignatures
  let methodClass i = case Map.lookup i idmap >>= (`Map.lookup` sigmap) of
        Just (Polymorphic cls _ _) -> Just cls
        _ -> Nothing
  sequence_
    [ MM.throwCompilerBugAt gi $ "realize: the use of" <+> squotes (pretty v) <+> problem
    | AnnoS (Idx gi _) ci (VarS v (Many evs alts@(_ : _))) <- annoNodes root
    , Just problem <- [evidenceProblem (methodClass ci) evs (map fst alts)]
    ]

-- | What is wrong with a use, given the class of the method it uses (if its
-- signature is a method's), its evidence, and the instance each of its
-- implementations was selected for.
evidenceProblem :: Maybe ClassName -> [Evidence] -> [Maybe InstanceKey] -> Maybe MDoc
evidenceProblem sigClass evs tags
  | any givenIn evs = Just "carries a signature's constraint as its evidence"
  | not (null [() | EvNames _ <- evs]) = Just "carries names as its evidence"
  | otherwise = case unique (maybeToList sigClass <> map ikClass (catMaybes tags)) of
      [] -> Nothing
      [cls] -> case unique [maybe (Left ()) Right (evidenceInstance ev) | ev <- evs, evidenceClass ev == Just cls] of
        [Left ()] | all isNothing tags -> Nothing
        [Right key] | all (== Just key) tags -> Nothing
        [] -> Just "has no instance"
        [_] -> Just "has an implementation not selected for its instance"
        _ -> Just "has the evidence of several instances"
      _ -> Just "has implementations of several classes"
  where
    givenIn (EvGiven _) = True
    givenIn (EvInstance _ _ ctx) = any givenIn ctx
    givenIn (EvDerived _ _) = False
    givenIn (EvNames _) = False
    evidenceClass (EvInstance k _ _) = Just (ikClass k)
    evidenceClass (EvDerived c _) = Just c
    evidenceClass (EvGiven _) = Nothing
    evidenceClass (EvNames _) = Nothing

sameImplementation :: Source -> Source -> Bool
sameImplementation sa sb = srcLang sa == srcLang sb && srcPath sa == srcPath sb && srcName sa == srcName sb

-- | The source an implementation calls, if it is a source call.
sourceOf :: AnnoS g f c -> Maybe Source
sourceOf (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) = Just src
sourceOf (AnnoS _ _ (LabelS _ y)) = sourceOf y
sourceOf _ = Nothing

-- | What a boundary from one language to another costs: nothing within a
-- language, a switch within a pool, one crossing between pools (COST-3).
boundaryScore :: LangRegistry -> Lang -> Lang -> Score
boundaryScore registry l1 l2
  | l1 == l2 = mempty
  | LR.coLocated registry l1 l2 = mempty {scoreSwitches = 1}
  | otherwise = mempty {scoreCrossings = [1]}

-- | What collapse knows about the tree around a node: the enclosing
-- recursive heads, outermost first, each with its language (see
-- 'pickLanguage'), and the let-bound values in scope that a reference in
-- another language gets its own copy of, each with its scored definition
-- and the language its let was placed in; and, for each reference given a
-- copy, the language collapse chose for each node of the definition there.
data Ctx = Ctx
  { ctxHeads :: [(EVar, Lang)]
  , ctxCopies :: Map EVar (Scored, Lang)
  , ctxCopyLog :: IORef (Map Int (Map Int (Maybe Lang)))
  , ctxFolds :: Map EVar Lang
  -- ^ fold handles in scope, each with its fold's language
  }

-- | Languages a tree must keep when it is placed. @pinHeads@ are recursive
-- functions, each with its language, a node calling one is placed in (see
-- 'pickLanguage'); @pinWork@ is the language the root's manifold is built
-- in: a root lambda's body's, else the root's own. @pinCheck@ names the
-- tree in a COST-11 check of its placement; without it there is no check.
-- @pinHost@ gives, by c index, the language of each node that holds or
-- receives a function made by host code (HOST-9).
data Pins = Pins
  { pinHeads :: [(EVar, Lang)]
  , pinWork :: Maybe Lang
  , pinCheck :: Maybe MT.Text
  , pinHost :: Map Int HostLimit
  }

noPins :: Pins
noPins = Pins [] Nothing Nothing Map.empty

-- | Score a tree, returning the scored tree and how to finish it: a shared
-- specialization is scored once and finished once per language it is used in.
-- @tables@ holds the score of each shared specialization a call may name.
realizeWithRegistry ::
  LangRegistry ->
  Map EVar [(Lang, Score)] ->
  Pins ->
  [Lang] ->
  AnnoS (Indexed Type) Many Int ->
  MorlocMonad (Scored, Finisher)
realizeWithRegistry registry tables pins seedLangs s00 = do
  -- a copy of a let-bound value (collapseCopy) is built where it is used,
  -- so no binder between the let and the use may rebind a name it captures
  s0 <- renameShadowing Map.empty s00
  -- Normalize language-invariant (literal-lambda-head) redexes before scoring.
  let sp = stagePoints s0
  s0' <- normalizePop1 (`Map.lookup` sp) s0
  scored <- scoreAnnoS (rootState s0') s0'
  return (scored, finish s0' scored)
  where
    -- the names called beneath each node, for 'onCycle'
    callsBelow :: AnnoS (Indexed Type) Many Int -> Map Int (Set.Set EVar)
    callsBelow = snd . go
      where
        go (AnnoS _ i e) =
          let kids = map go (foldExprS (: []) e)
              own = case e of
                CallS v -> Set.singleton v
                _ -> Set.empty
              names = Set.unions (own : map fst kids)
           in (names, Map.insert i names (Map.unions (map snd kids)))

    -- the function parameters of a pool tree's root lambda are values of
    -- the language its manifold is built in, where a call of one runs
    rootState s = emptyRState {rLangs = seedLangs, rApplied = rootParams s, rBelow = callsBelow s}
    rootParams (AnnoS (Idx _ (FunT ts _)) _ (LamS _ _)) | Just l <- pinWork pins = [(t, [(l, mempty)]) | t <- ts]
    rootParams _ = []

    finish s0' scored0 ctx = do
      hostCulprit scored0
      scored <- maybe (return scored0) (pinRoot scored0) (pinWork pins)
      hostCulprit scored
      copyLog <- MM.liftIO (newIORef Map.empty)
      e@(AnnoS g li x) <- collapseAnnoS (Ctx (pinHeads pins) Map.empty copyLog Map.empty) ctx scored
      copies <- MM.liftIO (readIORef copyLog)
      checkPlacement copies s0' scored ctx e
      case (li, ctx) of
        -- language-free code used from a pool runs in that pool, as it
        -- would inlined there
        (Idx i Nothing, Just l) -> propagateDown (AnnoS g (Idx i (Just l)) x) |>> Right
        (Idx _ Nothing, Nothing) -> makeGAST e |>> Left
        _ -> propagateDown e |>> Right

    gIdx (Idx gi _) = gi

    -- A placement that cannot be realized because code that must run with a
    -- function made by host code cannot run in its host's language is
    -- refused at the deepest such node (HOST-9).
    hostCulprit :: Scored -> MorlocMonad ()
    hostCulprit scored
      | Map.null (pinHost pins) = return ()
      | all ((> 0) . scoreUnrealizable . snd) (scoresOf scored), not (null (scoresOf scored)) =
          case reverse (List.sortOn fst (culprits (0 :: Int) scored)) of
            ((_, (gi, doc)) : _) -> MM.throwSourcedError gi doc
            [] -> return ()
      | otherwise = return ()
      where
        -- a node that cannot be placed while each of its children can is
        -- where the failure starts; it is reported here only if that node
        -- is limited to a host's language
        culprits d (AnnoS (Idx gi _) (Idx ci tbl) ex) =
          [ (d, (gi, doc))
          | Just (HostLimit _ doc) <- [Map.lookup ci (pinHost pins)]
          , stuck tbl
          , not (any (\(AnnoS _ (Idx _ kt) _) -> stuck kt) (foldExprS (: []) ex))
          ]
            <> concat (foldExprS (\y -> [culprits (d + 1) y]) ex)
        stuck tbl = not (null tbl) && all ((> 0) . scoreUnrealizable . snd) tbl

    -- the root's manifold is built in the given language
    pinRoot :: Scored -> Lang -> MorlocMonad Scored
    pinRoot (AnnoS g c (LamS vs body)) l = AnnoS g c . LamS vs <$> pinTable body l
    pinRoot root l = pinTable root l

    pinTable :: Scored -> Lang -> MorlocMonad Scored
    pinTable (AnnoS g (Idx j ss) e) l =
      case [(l', sc) | (l', sc) <- ss, l' == l] of
        -- language-free code costs nothing anywhere
        [] | null ss -> return (AnnoS g (Idx j [(l, mempty)]) e)
        []
          | Just (HostLimit _ doc) <- Map.lookup j (pinHost pins) -> MM.throwSourcedError (gIdx g) doc
          | otherwise -> MM.throwCompilerBugAt j $ "a pool tree's manifold cannot be placed in" <+> pretty l <> ", where it is built; it can be placed in" <+> list (map (pretty . fst) ss)
        ss' -> return (AnnoS g (Idx j ss') e)

    -- COST-11: the placement collapse built costs what the scorer found
    -- least. When the check is wanted ('stateCostCheck') with verbosity, the
    -- tree is scored again with every node cut to its chosen language and
    -- implementation, and a difference is listed with the placement.
    checkPlacement copies s0' scored ctx e = do
      wanted <- MM.gets stateCostCheck
      verbosity <- MM.gets stateVerbosity
      case (pinCheck pins, wanted) of
        (Just label, Just prior) | verbosity > 0 -> do
          -- a node collapsed at two sites into different languages is
          -- left unforced
          let kept = Map.fromListWith (\a b -> if a == b then a else Nothing) [(i, l) | Idx i l <- collectIdx e]
          rescored <- scoreAnnoS (rootState s0') {rForced = Just kept, rForcedLangs = unique (catMaybes (concatMap Map.elems (kept : Map.elems copies))), rCopies = copies} s0'
          let best tbl = case (ctx, tbl) of
                (_, []) -> Nothing
                (Just l, _) -> Just (reachFrom l tbl)
                (Nothing, _) -> Just (minimum (map snd tbl))
              optimum = best (scoresOf scored)
              built = best (scoresOf rescored)
              site = label <> maybe "" (\l -> " used from " <> render (pretty l)) ctx
          when (optimum /= built) $
            MM.modify' $ \st ->
              st { stateCostCheck = Just (prior <> ["cost check failed for " <> site
                     <> ": built " <> renderScore built <> ", least " <> renderScore optimum
                     <> offenders kept scored <> origins kept scored rescored]) }
        _ -> return ()

    -- the nodes collapse put in a language their table does not offer
    offenders :: Map Int (Maybe Lang) -> AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) -> MT.Text
    offenders kept t = case take 3 (go t) of
      [] -> ""
      xs -> "; off-table: " <> MT.intercalate ", " xs
      where
        go :: AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) -> [MT.Text]
        go (AnnoS _ (Idx i tbl) ex) =
          [ nodeKind ex <> " in " <> render (pretty l) <> " not " <> render (pretty (map fst tbl))
          | Just (Just l) <- [Map.lookup i kept], not (null tbl), l `notElem` map fst tbl
          ] <> concat (foldExprS (\y -> [go y]) ex)

    -- the deepest nodes whose cost in their chosen language changed when
    -- rescored: where the difference starts
    origins :: Map Int (Maybe Lang) -> Scored -> Scored -> MT.Text
    origins kept a b =
      let tabA = nodeTables a
          tabB = nodeTables b
          diffs =
            [ (d, i, k, l, sa, sb)
            | (i, (d, k, ta)) <- Map.toList tabA
            , Just (Just l) <- [Map.lookup i kept]
            , Just (_, _, tb) <- [Map.lookup i tabB]
            , let sa = lookup l ta
            , let sb = lookup l tb
            , sa /= sb
            ]
          deepest = take 4 (reverse (List.sortOn (\(d, _, _, _, _, _) -> d) diffs))
       in case deepest of
            [] -> ""
            xs -> "; origins: " <> MT.intercalate ", " [k <> "@" <> MT.pack (show i) <> " " <> render (pretty l) <> " " <> renderScore sa <> " -> " <> renderScore sb | (_, i, k, l, sa, sb) <- xs]
      where
        nodeTables :: Scored -> Map Int (Int, MT.Text, [(Lang, Score)])
        nodeTables = Map.fromList . go (0 :: Int)
        go d (AnnoS _ (Idx i tbl) ex) = (i, (d, nodeKind ex, tbl)) : concat (foldExprS (\y -> [go (d + 1) y]) ex)

    renderScore :: Maybe Score -> MT.Text
    renderScore Nothing = "nothing"
    renderScore (Just (Score u c w p z))
      | u > 0 = "unrealizable"
      | otherwise =
          "crossings " <> MT.pack (show c) <> ", switches " <> MT.pack (show w)
            <> ", calls by preference " <> MT.pack (show p) <> ", size " <> MT.pack (show z)

    collectIdx :: AnnoS g One c -> [c]
    collectIdx (AnnoS _ c ex) = c : concat (foldExprS (\y -> [collectIdx y]) ex)

    -- \| Depth first pass calculating scores for each language. Alternates with
    -- scoresSExpr.
    scoreAnnoS ::
      RState ->
      AnnoS (Indexed Type) Many Int ->
      MorlocMonad (AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]))
    scoreAnnoS rstat0 (AnnoS gi@(Idx gidx t) ci e) = do
      -- The arguments of an application reach only the lambdas its head
      -- binds them with ('boundArgs' follows the same chain).
      let rstat = if passesApplied e then rstat0 else rstat0 {rApplied = []}
      (e', Idx ci' table) <- scoreExpr rstat (atNodeType t e, ci)
      -- An operation that belongs to no language runs where its context
      -- puts it, but only in a language that can hold what it computes.
      held <- maybe (return table) (\(j, ts) -> holding j ts table) (heldTypes gidx e t)
      table' <- onHost ci gidx t e (onCycle (rBelow rstat) ci e held)
      -- a term's table holds, for each language, its chosen implementation
      -- reached from there; only the implementation is forced
      let forced = case e of
            VarS {} -> table'
            _ -> forcedTable rstat ci' table'
      return $ AnnoS gi (Idx ci' forced) e'

    -- COST-15: a node that calls a function on a recursion cycle around it
    -- runs in that cycle's pool, as collapse places it ('pickLanguage').
    -- An application of a sourced head is placed by its sources instead.
    onCycle :: Map Int (Set.Set EVar) -> Int -> ExprS (Indexed Type) Many Int -> [(Lang, Score)] -> [(Lang, Score)]
    onCycle _ _ (AppS f _) table | isSourcedMany f = table
    onCycle below i _ table = case [l | (w, l) <- pinHeads pins, Set.member w (Map.findWithDefault Set.empty i below)] of
      [] -> table
      (l : _) -> case [(l', sc) | (l', sc) <- table, LR.coLocated registry l l'] of
        [] | null table -> table
        [] -> [(l, noScore)]
        kept -> kept

    -- COST-15: a node holding or receiving a function made by host code
    -- runs in that host's language (HOST-9). A node that only combines its
    -- children (a let, a conditional, a container) can run there whatever
    -- its children's languages, reaching them across boundaries; a call
    -- runs where its function does.
    onHost :: Int -> Int -> Type -> ExprS (Indexed Type) Many Int -> [(Lang, Score)] -> MorlocMonad [(Lang, Score)]
    onHost i gidx t e table = case Map.lookup i (pinHost pins) of
      Nothing -> return table
      Just (HostLimit l _) -> case [x | x@(l', _) <- table, l' == l] of
        [] | null table -> return table
        []
          | combines e -> do
              canHold <- maybe (return True) (\(j, ts) -> elem l . map fst <$> holding j ts [(l, mempty)]) (heldTypes gidx e t)
              return [(l, if canHold then reachFrom l table else noScore)]
        [] -> return [(l, noScore)]
        kept -> return kept
      where
        -- a let binding a function lives at its home; a newtype cast is
        -- placed by the languages that can convert it
        combines x = case x of
          LetS _ (AnnoS (Idx _ bt) _ _) _ -> not (holdsCallable bt)
          IfS {} -> True
          LstS {} -> True
          TupS {} -> True
          NamS {} -> True
          DoBlockS {} -> True
          _ -> False

    -- A table cut to the language collapse chose for its node, when
    -- rescoring. A choice the table does not offer (a lambda built in its
    -- parent's language around a body placed elsewhere) costs reaching the
    -- table from there.
    forcedTable :: RState -> Int -> [(Lang, Score)] -> [(Lang, Score)]
    forcedTable _ _ [] = []
    forcedTable rstat i table = case rForced rstat >>= Map.lookup i of
      Just (Just l) -> case [x | x@(l', _) <- table, l' == l] of
        [] -> [(l, reachFrom l table)]
        kept -> kept
      _ -> table

    -- The languages of @table@ that can hold values of types @ts@ (codegen
    -- finds each a concrete type there). When none of them can, the
    -- program's other pool languages that can are offered instead, each at
    -- the table's cost plus the crossing to it. A table with no language
    -- (a tree the nexus evaluates) is left alone, and so is one where no
    -- pool language can hold the value: its error is reported where the
    -- value is written out.
    holding :: Int -> [Type] -> [(Lang, Score)] -> MorlocMonad [(Lang, Score)]
    holding _ _ [] = return []
    holding i ts table = do
      able <- ableLangs i ts (map fst table)
      return $ case (able, [x | x@(l, _) <- table, l `elem` able]) of
        ([], _) -> table
        (_, []) -> [(l, reachFrom l table) | l <- able]
        (_, kept) -> kept

    -- The language a language-free computation placed in context @l@ runs
    -- in: @l@ if it can hold the values the computation works on, else the
    -- pool language that can, cheapest to reach from @l@; @l@ if none can.
    holdingLang :: Int -> [Type] -> Lang -> MorlocMonad Lang
    holdingLang i ts l = do
      able <- ableLangs i ts [l]
      return $ case able of
        _ | l `elem` able -> l
        [] -> l
        _ -> snd (snd (minimum [(boundaryScore registry l l', preferred l') | l' <- able]))

    -- Of these languages and the program's pool languages, those in which
    -- codegen finds a concrete type for each of @ts@.
    ableLangs :: Int -> [Type] -> [Lang] -> MorlocMonad [Lang]
    ableLangs i ts langs = do
      scopes <- MM.gets stateConcreteTypedefs
      let candidates = unique (langs <> map (LR.poolOf registry) (Map.keys scopes))
      filterM (\l -> and <$> mapM (Infer.canHoldType True l i) ts) candidates

    -- The types a language-free computation works on, for one that is.
    heldTypes :: Int -> ExprS (Indexed Type) f c -> Type -> Maybe (Int, [Type])
    -- A function value a let binds is held natively where the let runs;
    -- data can pass through a pool as a packet it never reads.
    heldTypes _ (LetS _ (AnnoS (Idx j boundT) _ _) _) _
      | holdsCallable boundT = Just (j, [boundT])
    heldTypes gidx e t = (,) gidx <$> case e of
      PatS (Idx _ ft) _ _ _ -> Just (componentTypes ft)
      -- a call of a function value runs wherever it is placed
      AppS (AnnoS (Idx _ ft) _ (BndS _)) _ -> Just (componentTypes ft)
      AppS (AnnoS (Idx _ ft) _ (LetBndS _)) _ -> Just (componentTypes ft)
      LstS _ -> Just [t]
      TupS _ -> Just [t]
      NamS _ -> Just [t]
      _ -> Nothing

    -- what an operation of this type computes on: its inputs and result
    componentTypes :: Type -> [Type]
    componentTypes (FunT ins out) = ins <> [out]
    componentTypes ty = [ty]

    -- \| Alternates with scoresAnnoS, finds the best score for each language at
    -- application nodes.
    scoreExpr ::
      RState ->
      (ExprS (Indexed Type) Many Int, Int) ->
      MorlocMonad (ExprS (Indexed Type) Many (Indexed [(Lang, Score)]), Indexed [(Lang, Score)])
    scoreExpr rstat (LstS xs, i) = do
      (xs', best) <- componentsOf (LstS xs) rstat xs
      return (LstS xs', orAmbient i rstat best)
    scoreExpr rstat (TupS xs, i) = do
      (xs', best) <- componentsOf (TupS xs) rstat xs
      return (TupS xs', orAmbient i rstat best)
    scoreExpr rstat (NamS rs, i) = do
      (xs, best) <- componentsOf (NamS rs) rstat (map snd rs)
      return (NamS (zipSame (map fst rs) xs), orAmbient i rstat best)
    scoreExpr rstat (LamS vs x, i) = do
      x' <- scoreAnnoS (updateRState vs rstat) x
      return (LamS vs x', Idx i (scoresOf x'))
    -- Each argument is scored once, before the head, so a lambda the head
    -- binds it to refers to its table rather than scoring it again at every
    -- use. A function argument the head's lambda binds is priced where the
    -- body calls it (COST-4); every other argument is priced here. A lambda
    -- handed to a function is built in that function's language, so the
    -- arguments are scored in the head's languages when they are known (its
    -- sources, or the function value a parameter or let holds): a call
    -- there on a parameter the host supplies stays with the host.
    scoreExpr rstat (AppS f xs, i) = do
      let argLangs = case f of
            AnnoS _ _ (BndS v) | Just table <- Map.lookup v (rBndVars rstat) -> map fst table
            AnnoS _ _ (LetBndS v) | Just (Just table) <- Map.lookup v (rLetVars rstat) -> map fst table
            _ -> sourceLangs f
      xs' <- mapM (scoreAnnoS rstat {rLangs = argLangs, rApplied = []}) xs
      let args = [(t, scoresOf x') | x'@(AnnoS (Idx _ t) _ _) <- xs']
          bound = boundArgs f
          pairss =
            [ (if loopsOver f then runsDeeper else id) (kid x')
            | (k, x'@(AnnoS (Idx _ t) _ _)) <- indexed xs'
            , not (k < bound && isCallableType t)
            ]
      -- A head has no ambient language: it is placed by its own
      -- implementations. One with none (a call on a function parameter
      -- bound to no table, a recursive call) lives where the expression
      -- holding it lives.
      f' <- scoreAnnoS rstat {rLangs = [], rApplied = args} f
      let headTable = case scoresOf f' of
            [] -> [(l, mempty) | l <- rLangs rstat]
            table -> table
      return (AppS f' xs', Idx i (scoreApp headTable pairss))
    scoreExpr rstat (PatS fg fi ev app, i) = do
      xs' <- traverse (scoreAnnoS rstat {rLangs = [], rApplied = []}) app
      scope <- MM.getGeneralScope
      env <- MM.gets stateInstances
      library <- MM.asks configLibrary
      let ambient = [(l, mempty) | l <- rLangs rstat]
      headTable <- case instanceLanguages library scope env fg ev app of
        Right [] -> return ambient
        Right ls -> return [(l, callScore registry l) | l <- ls]
        Left (PatMethodMissing (FI.MethodOmitted key m)) ->
          MM.throwSourcedError fi $
            "The instance" <+> prettyConstraint (FI.keyConstraint key) <+> "selected here gives no implementation of"
              <+> squotes (pretty m) <> ", which this step calls"
        Left (PatMethodMissing (FI.NotAnInstance e)) -> MM.throwCompilerBugAt fi $ "a pattern's evidence is not an instance:" <+> viaShow e
        Left (PatBoundByBody b) ->
          MM.throwSourcedError fi $
            "In this bracket step," <+> evidenceName b <+> "implements '__to_index__' by a morloc body, which a bracket bound cannot call."
              <+> "Give it a source in the language of the step"
        Left (PatNoCommonLanguage rcv bounds) ->
          MM.throwSourcedError fi $
            "This bracket step has no language to run in:" <+> hsep (punctuate ";" (map served (List.nub (rcv : bounds))))
      return (PatS fg (Idx fi []) ev xs', Idx i (scoreApp headTable (map kid (toList xs'))))
    -- non-recursive expressions
    -- A literal is built wherever it is used (COST-11).
    scoreExpr _ (UniS, i) = return (UniS, Idx i [])
    scoreExpr _ (NullS, i) = return (NullS, Idx i [])
    scoreExpr rstat (VarS v (Many ev xs), i) = do
      (xs', best) <- scoreAlternatives v rstat xs
      return (VarS v (Many ev xs'), Idx i best)
    -- A parameter bound to no function value is data the caller passes
    -- in, read wherever it is used (COST-3).
    scoreExpr rstat (BndS v, i) = do
      case Map.lookup v (rBndVars rstat) of
        Just scores -> return (BndS v, Idx i scores)
        Nothing -> return (BndS v, Idx i [])
    scoreExpr _ (ExeS x@(SrcCall (Idx _ src)), i) = return (ExeS x, Idx i [(srcLang src, callScore registry (srcLang src))])
    scoreExpr _ (RealS si x, i) = return (RealS si x, Idx i [])
    scoreExpr _ (IntS si x, i) = return (IntS si x, Idx i [])
    scoreExpr _ (LogS x, i) = return (LogS x, Idx i [])
    scoreExpr _ (StrS x, i) = return (StrS x, Idx i [])
    -- a constructor with no fields is built wherever it is used, at no cost
    scoreExpr _ (ConS tv n j [], i) = return (ConS tv n j [], Idx i [])
    scoreExpr rstat (ConS tv n j xs, i) = do
      (xs', best) <- scorePinnedComponents rstat xs
      return (ConS tv n j xs', orAmbient i rstat best)
    scoreExpr rstat (LetS v e1 e2, i) = do
      e10 <- scoreAnnoS rstat {rApplied = []} e1
      -- A data value is read where its let runs, or carried into a subtree
      -- in another pool as one of the free variables that subtree's single
      -- boundary passes (COST-3), so a reference to it adds nothing of its
      -- own. A value holding a function that computes nothing to build gets
      -- its own copy in each language a reference is in ('collapseCopy'), so a
      -- reference carries one use of the value from its own language and the
      -- let nothing. Any other function value is built once, at its home (its
      -- definition's least language), and every reference reaches it there.
      let callable = holdsCallable (annoType e10)
          copied = callable && copyable e10
          home = if callable && not copied then minBy (\(l, sc) -> (sc, preferred l)) (scoresOf e10) else Nothing
          e1' = maybe e10 (\h -> withTable [h] e10) home
          rhs = scoresOf e1'
          langs = unique (map fst rhs <> rLangs rstat)
          refTable
            | Just (h, _) <- home = [(l, boundaryScore registry l h) | l <- unique (h : langs)]
            | null rhs = []
            | otherwise = [(l, reachFrom l rhs) | l <- langs]
          ref = if callable then Just refTable else Nothing
          rstat' = rstat {rLetVars = Map.insert v ref (rLetVars rstat), rLetDefs = Map.insert v e1 (rLetDefs rstat)}
      e2' <- scoreAnnoS rstat' e2
      -- Score the chain like an application: the binding's RHS and the body
      -- both contribute, with cross-language penalties applied per-lang. A
      -- function that is not copied lives where its let is, so the let is
      -- placed at its home.
      best0 <- scoreAround (annoType e2') (if copied then [kid e2'] else [kid e1', kid e2'])
      let best = case home of
            Nothing -> best0
            Just (h, _) -> case [(l, sc) | (l, sc) <- best0, LR.coLocated registry l h] of
              [] -> [(h, noScore)]
              kept -> kept
      return (LetS v e1' e2', Idx i best)
    -- when rescoring, a reference given a copy costs that copy as built
    scoreExpr rstat (LetBndS v, i)
      | Just chosen <- Map.lookup i (rCopies rstat)
      , Just def <- Map.lookup v (rLetDefs rstat) = do
          copy <- scoreAnnoS rstat {rForced = Just chosen, rApplied = []} def
          let table = scoresOf copy
          return (LetBndS v, Idx i [(l, reachFrom l table) | not (null table), l <- unique (map fst table <> rForcedLangs rstat)])
    scoreExpr rstat (LetBndS v, i) =
      case Map.lookup v (rLetVars rstat) of
        Just Nothing -> return (LetBndS v, Idx i [])
        Just (Just scs@(_ : _)) -> return (LetBndS v, Idx i scs)
        _ -> return (LetBndS v, zipLang i rstat)
    scoreExpr rstat (CallS v, i) = case Map.lookup v tables of
      -- a shared specialization costs what it costs in each language
      Just table -> return (CallS v, Idx i table)
      Nothing -> return (CallS v, zipLang i rstat)
    scoreExpr rstat (IfS c t e, i) = do
      c' <- scoreAnnoS rstat c
      t' <- scoreAnnoS rstat t
      e' <- scoreAnnoS rstat e
      -- Combine the condition and both branches like an application (each
      -- sub-result must be produced in the chosen language, with cross-language
      -- penalties), NOT a per-language min across all three concatenated: a bare
      -- 'minPairs' lets a language-agnostic branch (e.g. a base case that just
      -- returns a parameter, score 0 in every language) mask the real cost of a
      -- heavy branch (e.g. a cross-pool recursive loop body), collapsing the
      -- manifold's language choice to an arbitrary tiebreak. Mirrors 'LetS'.
      best <- scoreAround (annoType t') [kid c', kid t', kid e']
      return (IfS c' t' e', Idx i best)
    scoreExpr rstat (DoBlockS x, i) = do
      x' <- scoreAnnoS rstat x
      return (DoBlockS x', Idx i (scoresOf x'))
    scoreExpr rstat (EvalS x, i) = do
      x' <- scoreAnnoS rstat x
      return (EvalS x', Idx i (scoresOf x'))
    scoreExpr rstat (CoerceS c@(CoerceNewtype dir target) x, i) = do
      x' <- scoreAnnoS rstat x
      let childScores = scoresOf x'
      (candidates, allowed) <- castLangs (castHead dir target (annoType x')) (rLangs rstat <> map fst childScores)
      let best = case allowed of
            [] -> [(l, noScore) | l <- candidates]
            _ -> scoreApp [(l, mempty) | l <- allowed] [kid x']
      return (CoerceS c x', Idx i best)
    scoreExpr rstat (CoerceS c x, i) = do
      x' <- scoreAnnoS rstat x
      return (CoerceS c x', Idx i (scoresOf x'))
    scoreExpr rstat (LabelS k x, i) = do
      x' <- scoreAnnoS rstat x
      return (LabelS k x', Idx i (scoresOf x'))
    -- A gather follows its consumer: reaching its producer counts below
    -- every crossing, so a consumer in another language takes the stream
    -- through a file rather than as one value.
    scoreExpr rstat (IntrinsicS IntrGather [f], i) = do
      f' <- scoreAnnoS rstat f
      scopes <- MM.gets stateConcreteTypedefs
      let k = kid f'
          langs = unique (rLangs rstat <> map fst (kidTable k) <> map (LR.poolOf registry) (Map.keys scopes))
          best
            | null (kidTable k) = [(l, mempty) | l <- rLangs rstat]
            | otherwise = [(l, soften (reachKid l k)) | l <- langs]
      return (IntrinsicS IntrGather [f'], Idx i best)
    -- A fold follows its step, where its slots are held natively. Its
    -- producer puts once per batch (F4), so reaching it counts as a
    -- gather's producer does: below every crossing.
    scoreExpr rstat (IntrinsicS IntrFold xs, i) = do
      xs' <- mapM (scoreAnnoS rstat) xs
      let (held, producer) = splitAt 3 (map kid xs')
          reach l = mconcat [soften (reachKid l k) | k <- producer, not (null (kidTable k))]
          base
            | all (null . kidTable) held = [(l, mempty) | l <- rLangs rstat]
            | otherwise = scoreApp [] held
          best = [(l, s <> reach l) | (l, s) <- base]
      return (IntrinsicS IntrFold xs', Idx i best)
    scoreExpr rstat (IntrinsicS intr xs, i) = do
      xs' <- mapM (scoreAnnoS rstat) xs
      let Idx _ langScores = zipLang i rstat
          best = case xs' of
            [] -> langScores
            _ -> scoreApp [] (map kid xs')
      return (IntrinsicS intr xs', Idx i best)

    -- The cost of an application in each language of its head: the head's
    -- own cost plus reaching each argument from there. An argument with no
    -- candidates carries no language information, so it costs nothing and
    -- constrains nothing; a head with none takes its arguments' languages.
    scoreApp :: [(Lang, Score)] -> [Kid] -> [(Lang, Score)]
    scoreApp scores kids
      | null placed = scores
      | null scores = scoreApp [(l, mempty) | l <- unique (concatMap (map fst . kidTable) placed)] kids
      | otherwise = [(l1, s1 <> mconcat (map (reachKid l1) placed)) | (l1, s1) <- scores]
      where
        placed = filter (not . null . kidTable) kids

    soften :: Score -> Score
    soften (Score u c w p z) = Score u [] (w + sum c) p z

    -- A function or suspension passed to a sourced function, or to a shared
    -- specialization whose body is placed on its own, may be called many
    -- times per call: it is one deeper (COST-4).
    runsDeeper :: Kid -> Kid
    runsDeeper (Kid t pinned n table)
      | isCallableType t || isEffect t = Kid t pinned (n + 1) table
      where
        isEffect (EffectT _ _) = True
        isEffect _ = False
    runsDeeper kd = kd

    loopsOver :: AnnoS (Indexed Type) Many c -> Bool
    loopsOver f = sourcedHead f || callHead f
      where
        callHead (AnnoS _ _ (CallS _)) = True
        callHead (AnnoS _ _ (LabelS _ x)) = callHead x
        callHead _ = False

    -- The head of an application is sourced in every implementation, seen
    -- through labels and casts.
    sourcedHead :: AnnoS (Indexed Type) Many c -> Bool
    sourcedHead (AnnoS _ _ e) = case e of
      ExeS (SrcCall _) -> True
      VarS _ xs@(Many _ (_ : _)) -> all sourcedHead xs
      LabelS _ x -> sourcedHead x
      CoerceS _ x -> sourcedHead x
      _ -> False

    -- The sources of a head's implementations.
    headSources :: AnnoS (Indexed Type) Many c -> [Source]
    headSources (AnnoS _ _ e) = case e of
      ExeS (SrcCall (Idx _ src)) -> [src]
      VarS _ ys -> concatMap headSources ys
      LabelS _ x -> headSources x
      CoerceS _ x -> headSources x
      _ -> []

    -- A child scored, for its parent to reach.
    kid :: AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) -> Kid
    kid x@(AnnoS (Idx _ t) _ e) = Kid t (pinnedToParent e || carriesFunction t e) 0 (scoresOf x)

    -- Reaching a child from its parent's language: from the cheapest
    -- language for it, across a boundary, unless it is always built in its
    -- parent's language and priced there.
    reachKid :: Lang -> Kid -> Score
    reachKid l (Kid _ pinned n table)
      | pinned, Just sc <- lookup l table = deeper n sc
      | otherwise = deeper n (reachFrom l table)

    updateRState :: [EVar] -> RState -> RState
    updateRState [] rstat = rstat
    updateRState vs rstat@(RState _ [] bound _ _ _ _ _ _) =
      rstat {rBndVars = foldr Map.delete bound vs}
    updateRState (v : vs) rstat@(RState _ ((t, table) : ps) bound _ _ _ _ _ _) =
      updateRState vs $
        rstat
          { rApplied = ps
          , rBndVars = if isCallableType t then Map.insert v table bound else Map.delete v bound
          }

    -- How many leading arguments of an application its head's lambda binds:
    -- the fewest any implementation binds, a sourced one binding none.
    boundArgs :: AnnoS (Indexed Type) Many c -> Int
    boundArgs (AnnoS _ _ e) = case e of
      LamS vs body -> length vs + boundArgs body
      VarS _ (Many _ ys@(_ : _)) -> minimum (map (boundArgs . snd) ys)
      LetS _ _ body -> boundArgs body
      LabelS _ x -> boundArgs x
      CoerceS _ x -> boundArgs x
      _ -> 0

    -- The nodes through which an application's arguments reach the lambdas
    -- of its head.
    passesApplied :: ExprS g f c -> Bool
    passesApplied e = case e of
      LamS {} -> True
      VarS {} -> True
      LetS {} -> True
      LabelS {} -> True
      CoerceS {} -> True
      _ -> False

    -- A table, or the ambient languages for a node that has none.
    orAmbient :: Int -> RState -> [(Lang, Score)] -> Indexed [(Lang, Score)]
    orAmbient i rstat [] = zipLang i rstat
    orAmbient i _ table = Idx i table

    -- The languages a head is sourced in.
    sourceLangs :: AnnoS (Indexed Type) Many c -> [Lang]
    sourceLangs = unique . map srcLang . headSources

    zipLang :: Int -> RState -> Indexed [(Lang, Score)]
    zipLang i (rLangs -> langs) = Idx i [(l, mempty) | l <- langs]

    scoresOf :: AnnoS a Many (Indexed [(Lang, Score)]) -> [(Lang, Score)]
    scoresOf (AnnoS _ (Idx _ xs) _) = minPairs xs

    -- The implementations of term @v@: one is chosen, so each language costs
    -- its cheapest implementation reached from there. A recursive
    -- implementation runs its body many times per call (COST-14).
    scoreAlternatives ::
      EVar ->
      RState ->
      [(Maybe InstanceKey, AnnoS (Indexed Type) Many Int)] ->
      MorlocMonad ([(Maybe InstanceKey, AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]))], [(Lang, Score)])
    scoreAlternatives v rstat xs00 = do
      -- rescoring a placement keeps only the implementation collapse chose
      xs0 <- case rForced rstat of
        Nothing -> return xs00
        Just kept -> case [x | x@(_, AnnoS _ j _) <- xs00, Map.member j kept] of
          [] -> MM.throwCompilerBug $ "rescoring a placement: no implementation of" <+> pretty v <+> "was built"
          chosen -> return chosen
      xs1 <- mapM (traverse (fmap repeated . scoreAnnoS rstat)) xs0
      let pairs = minPairs (concat [xs' | (_, AnnoS _ (Idx _ xs') _) <- xs1])
      -- rescoring keeps one implementation, but the term is still reached
      -- from every language the placement uses
      let langs = unique (map fst pairs <> rForcedLangs rstat)
      return (xs1, [(l1, reachFrom l1 pairs) | not (null pairs), l1 <- langs])
      where
        repeated x@(AnnoS g (Idx j ss) e)
          | containsCallS v x = AnnoS g (Idx j [(l, deeper 1 sc) | (l, sc) <- ss]) e
          | otherwise = x

    -- The components of a list, tuple or record: all of them are built, so
    -- each is priced like an argument (COST-11).
    scoreComponents ::
      RState ->
      [AnnoS (Indexed Type) Many Int] ->
      MorlocMonad ([AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])], [(Lang, Score)])
    scoreComponents rstat xs0 = do
      xs1 <- mapM (scoreAnnoS rstat) xs0
      return (xs1, scoreApp [] (map kid xs1))

    -- The components of a constructor or of a container of function values,
    -- which collapse builds in its parent's language: priced from every
    -- language the parent may be in, so the parent finds its own.
    scorePinnedComponents ::
      RState ->
      [AnnoS (Indexed Type) Many Int] ->
      MorlocMonad ([AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])], [(Lang, Score)])
    scorePinnedComponents rstat xs0 = do
      xs1 <- mapM (scoreAnnoS rstat) xs0
      langs <- programLangs
      let kids = map kid xs1
          heads = unique (langs <> rLangs rstat <> concatMap (map fst . kidTable) kids)
      return (xs1, if all (null . kidTable) kids then [] else scoreApp [(l, mempty) | l <- heads] kids)

    componentsOf container
      | isFunctionalData container = scorePinnedComponents
      | otherwise = scoreComponents

    -- The cost of a let or a conditional of the given type from its parts.
    -- One whose value is a function is built in its parent's language
    -- ('carriesFunction'), so it is priced from every language that may be.
    scoreAround :: Type -> [Kid] -> MorlocMonad [(Lang, Score)]
    scoreAround (FunT _ _) kids | any (not . null . kidTable) kids = do
      langs <- programLangs
      return (scoreApp [(l, mempty) | l <- unique (langs <> concatMap (map fst . kidTable) kids)] kids)
    scoreAround _ kids = return (scoreApp [] kids)

    programLangs :: MorlocMonad [Lang]
    programLangs = do
      scopes <- MM.gets stateConcreteTypedefs
      return (unique (map (LR.poolOf registry) (Map.keys scopes)))

    -- The cheapest way to have a value from @table@ in language @l@.
    reachFrom :: Lang -> [(Lang, Score)] -> Score
    reachFrom l table = minimum [sc <> boundaryScore registry l l2 | (l2, sc) <- table]

    -- COST-16: a language's place in the preference order, then the
    -- language itself, for ties between equal scores
    preferred :: Lang -> (Int, Lang)
    preferred l = (LR.registryPreference registry (langName l), l)

    -- The enclosing recursive heads, outermost first, each with the
    -- language it was placed in. A node with a back-edge to one of them
    -- beneath it is placed in that head's language (see 'pickLanguage').
    collapseAnnoS ::
      Ctx ->
      Maybe Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    collapseAnnoS = collapseNode True

    -- The head of an application is not a value: a lambda there is applied
    -- in place, so a named one keeps its own choice.
    collapseHead ::
      Ctx ->
      Maybe Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    collapseHead = collapseNode False

    collapseNode ::
      Bool ->
      Ctx ->
      Maybe Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    collapseNode asValue heads l1 (AnnoS gi@(Idx gidx gt) ci0 e0) = do
      l1' <- case (l1, heldTypes gidx e0 gt) of
        (Just l, Just (j, ts)) -> Just <$> holdingLang j ts l
        _ -> return l1
      let AnnoS _ ci e = case l1' of
            Just l | asValue -> pinNamedLambda l (AnnoS gi ci0 e0)
            _ -> AnnoS gi ci0 e0
      (e', ci'') <- collapseExpr heads gi l1' (e, ci)
      -- moved away from its context, a language-free computation keeps the
      -- language it was moved to rather than inheriting its context's again
      let ci' = case ci'' of
            Idx i Nothing | l1' /= l1 -> Idx i l1'
            _ -> ci''
      -- Explainability: at high verbosity, record each node's language decision
      -- (its index, the parent/incoming language, and the language chosen). The
      -- exact tree-DP makes this a faithful, per-node account of "why this pool".
      let Idx idx mlang = ci'
      MM.sayVVV $
        "realize: node" <+> pretty idx
          <+> ("parent=" <> maybe "general" pretty l1)
          <+> ("chose=" <> maybe "general" pretty mlang)
          <+> ("table=" <> tableDoc ci0)
      return (AnnoS gi ci' e')

    tableDoc :: Indexed [(Lang, Score)] -> MDoc
    tableDoc (Idx _ ss) =
      list [pretty l <> ":" <> pretty (renderScore (Just sc)) | (l, sc) <- ss]

    -- A wrapping cast converts to the type its node is realized at; the
    -- target the typechecker recorded may still hold the newtype's
    -- parameters.
    atNodeType t (CoerceS (CoerceNewtype Wrap _) x) = CoerceS (CoerceNewtype Wrap (type2typeu t)) x
    atNodeType _ x = x

    -- The newtype a cast converts: the argument's type when unwrapping, the
    -- result's when wrapping.
    castHead :: CastDir -> TypeU -> Type -> TypeU
    castHead Unwrap _ argT = type2typeu argT
    castHead Wrap target _ = target

    -- These languages with the program's pool languages, and those of them
    -- where a cast of newtype type @n@ changes no value: no form is declared
    -- there for @n@ (NEWT-7).
    castLangs :: TypeU -> [Lang] -> MorlocMonad ([Lang], [Lang])
    castLangs n langs = do
      scopes <- MM.gets stateConcreteTypedefs
      let candidates = unique (langs <> map (LR.poolOf registry) (Map.keys scopes))
      gscope <- MM.getGeneralScope
      allowed <- filterM (\l -> (\cs -> not (TE.declaresFormAt cs gscope n)) <$> MM.getConcreteScope l) candidates
      return (candidates, allowed)

    -- A placement that cannot be realized, above every one that can.
    noScore :: Score
    noScore = mempty {scoreUnrealizable = 1}

    -- | The general type an annotated expression carries.
    annoType :: AnnoS (Indexed Type) f c -> Type
    annoType (AnnoS (Idx _ t) _ _) = t

    cost ::
      Maybe Lang -> -- parent language (if given)
      Lang -> -- child lang (should always be given if we are working from scored pairs)
      Score -> -- score
      Score
    cost (Just l1) l2 score = score <> boundaryScore registry l1 l2
    cost _ _ score = score

    collapseExpr ::
      Ctx ->
      Indexed Type ->
      Maybe Lang -> -- the language of the parent expression (if Nothing, then this is a GAST)
      (ExprS (Indexed Type) Many (Indexed [(Lang, Score)]), Indexed [(Lang, Score)]) ->
      MorlocMonad (ExprS (Indexed Type) One (Indexed (Maybe Lang)), Indexed (Maybe Lang))

    collapseExpr _ _ _ (VarS v (Many _ []), Idx i _) =
      MM.throwSourcedError i $ "No implementation found for" <+> squotes (pretty (displayName v))
    -- Select one implementation for the given term: the least by COST-1,
    -- ties going to the preferred language (COST-16). A method's
    -- implementations are the selected instance's (CLS-2). Two different
    -- sources still tied are an error; other ties are interchangeable
    -- (REAL-1) and the least by 'implOrderWith' is taken.
    collapseExpr heads (Idx gidx _) l1 (VarS v (unMany -> xs), Idx i _) = do
      configs <- MM.gets stateManifoldConfig
      let implOrder = implOrderWith configs
          minXs =
            map snd . List.sortOn fst $
              [ (implOrder x, x)
              | x <- minsBy (\(AnnoS _ (Idx _ ss) _) -> minimumMay [(cost l1 l2 s, fst (preferred l2)) | (l2, s) <- ss]) xs
              ]
      (x, lang) <- case (minXs, List.nubBy sameImplementation (mapMaybe sourceOf minXs)) of
        ([], _) -> MM.throwSourcedError i $ "No implementation found for" <+> squotes (pretty (displayName v))
        (y : _, srcs)
          | length srcs <= 1 -> warnArbitrary configs minXs >> handleOne y
          | otherwise ->
              MM.throwSourcedError i $
                "Ambiguous implementations of" <+> squotes (pretty (displayName v)) <> ":"
                  <> "\n" <> indent 2 (vsep (map describe srcs))
                  <> "\nEach is placed equally well (COST-1). Remove all but one from scope,"
                  <+> "by importing fewer modules."
      return (VarS v (One x), Idx i lang)
      where
        -- A tie between implementations that differ, one of them the
        -- program's own, makes an arbitrary choice the author can remove.
        warnArbitrary :: Map Int ManifoldConfig -> [AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])] -> MorlocMonad ()
        warnArbitrary configs tied = do
          own <- MM.gets stateOwnFiles
          srcMap <- MM.gets stateSourceMap
          let isOwn (AnnoS _ (Idx ci _) _) = maybe False (`Set.member` own) (Map.lookup ci srcMap >>= srcLocPath)
              distinct = length (List.group (map (implOrderWith configs) tied))
          when (distinct > 1 && any isOwn tied) . MM.warnAt i $
            squotes (pretty (displayName v)) <+> "has" <+> pretty distinct
              <+> "implementations placed equally well (COST-1); one is chosen arbitrarily."
              <+> "Remove the others, or hide imported ones."

        describe :: Source -> MDoc
        describe src = pretty (srcLang src) <+> pretty (srcName src) <+> maybe "" (\pth -> "from" <+> pretty pth) (srcPath src)

        handleOne ::
          AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
          MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)), Maybe Lang)
        handleOne x@(AnnoS _ (Idx ci ss) e) = do
          newLang <-
            if isFunctionalData e
              then return l1
              else pickLanguage heads l1 [x] ss
          declOf <- MM.gets stateDeclOf
          case (newLang, Map.lookup ci declOf) of
            (Just l, Just d) -> MM.modify' (\s -> s {stateRealizedDecl = Map.insert (gidx, l) d (stateRealizedDecl s)})
            _ -> return ()
          -- A term whose expansion refers back to itself is a recursive
          -- head: everything beneath it down to the back-edge follows its
          -- language.
          let heads' = case newLang of
                Just l | containsCallS v x -> heads {ctxHeads = ctxHeads heads ++ [(v, l)]}
                _ -> heads
          x' <- collapseAnnoS heads' newLang x
          return (x', newLang)

    -- Propagate downwards
    -- A lambda is a value built where it appears, so it lives in its
    -- parent's language; only its body chooses, and a call the body makes
    -- elsewhere is an ordinary crossing there. The scores of a lambda are
    -- its body's, so the parent's choice already accounts for the body.
    collapseExpr heads _ l1 (LamS vs x, Idx i ss) = do
      lang <- case l1 of
        Just _ -> return l1
        Nothing -> pickLanguage heads l1 [x] ss
      x' <- collapseAnnoS heads lang x
      return (LamS vs x', Idx i lang)
    collapseExpr heads (Idx gidx gt) l1 (AppS f xs, Idx i ss) = do
      -- A sourced function runs where it is sourced; only a call whose
      -- head is defined in morloc can follow a recursive head's language.
      lang <- if isSourcedMany f then chooseLanguage l1 ss else pickLanguage heads l1 (f : xs) ss
      case (f, lang) of
        -- a copy that is called is bound to a name, then called: a lambda
        -- applied in place is not lowered
        (AnnoS fg (Idx fi _) (LetBndS v), Just l)
          | Just (rhs, lv) <- Map.lookup v (ctxCopies heads)
          , lv /= l -> do
              copy <- collapseCopy heads fi l rhs
              xs' <- mapM (collapseAnnoS heads lang) xs
              v' <- (\k -> EV (unEVar (displayName v) <> "`c" <> MT.show' k)) <$> MM.getCounter
              gk <- newIndex gidx
              k <- newIndex i
              let call = AnnoS (Idx gk gt) (Idx k lang) (AppS (AnnoS fg (Idx fi lang) (LetBndS v')) xs')
              j <- newIndex i
              return (LetS v' copy call, Idx j lang)
        _ -> do
          f' <- collapseHead heads lang f
          xs' <- mapM (if isSourceHead f' then collapseCarried heads lang else collapseAnnoS heads lang) xs
          return (AppS f' xs', Idx i lang)
    collapseExpr heads _ l1 (PatS fg (Idx fi _) ev app, Idx i ss) = do
      lang <- pickLanguage heads l1 (toList app) ss
      app' <- traverse (collapseAnnoS heads lang) app
      return (PatS fg (Idx fi lang) ev app', Idx i lang)
    -- Propagate data
    collapseExpr heads _ l1 (e@(LstS xs), Idx i ss) = do
      lang <- if isFunctionalData e then return l1 else pickLanguage heads l1 xs ss
      xs' <- mapM (collapseElement heads e lang) xs
      return (LstS xs', Idx i lang)
    collapseExpr heads _ l1 (e@(TupS xs), Idx i ss) = do
      lang <- if isFunctionalData e then return l1 else pickLanguage heads l1 xs ss
      xs' <- mapM (collapseElement heads e lang) xs
      return (TupS xs', Idx i lang)
    collapseExpr heads _ l1 (e@(NamS rs), Idx i ss) = do
      lang <- if isFunctionalData e then return l1 else pickLanguage heads l1 (map snd rs) ss
      rs' <- mapM (traverse (collapseElement heads e lang)) rs
      return (NamS rs', Idx i lang)
    -- collapse leaf expressions
    collapseExpr _ _ _ (ExeS x@(SrcCall (Idx _ src)), Idx i _) = return (ExeS x, Idx i (Just (srcLang src)))
    collapseExpr _ _ lang (BndS v, Idx i _) = return (BndS v, Idx i lang)
    collapseExpr _ _ lang (UniS, Idx i _) = return (UniS, Idx i lang)
    collapseExpr _ _ lang (NullS, Idx i _) = return (NullS, Idx i lang)
    collapseExpr _ _ lang (RealS si x, Idx i _) = return (RealS si x, Idx i lang)
    collapseExpr _ _ lang (IntS si x, Idx i _) = return (IntS si x, Idx i lang)
    collapseExpr _ _ lang (LogS x, Idx i _) = return (LogS x, Idx i lang)
    collapseExpr _ _ lang (StrS x, Idx i _) = return (StrS x, Idx i lang)
    collapseExpr heads _ lang (ConS tv n j xs, Idx i _) = do
      xs' <- mapM (collapseAnnoS heads lang) xs
      return (ConS tv n j xs', Idx i lang)
    collapseExpr heads (Idx _ gt) l1 (LetS v e1 e2, Idx i ss) = do
      let carried = carriedTo l1 gt (LetS v e1 e2) ss
      lang <- if carried then return l1 else pickLanguage heads l1 [e1, e2] ss
      e1' <- collapseAnnoS heads lang e1
      let inner = case lang of
            Just l | copyable e1 && holdsCallable (annoType e1) -> heads {ctxCopies = Map.insert v (e1, l) (ctxCopies heads)}
            _ -> heads {ctxCopies = Map.delete v (ctxCopies heads)}
      e2' <- (if carried then collapseCarried else collapseAnnoS) inner lang e2
      return (LetS v e1' e2', Idx i lang)
    -- a reference in another language than its let gets a copy built here
    collapseExpr heads _ (Just lang) (LetBndS v, Idx ri _)
      | Just (rhs, l) <- Map.lookup v (ctxCopies heads)
      , l /= lang = do
          AnnoS _ ci e <- collapseCopy heads ri lang rhs
          return (e, ci)
    collapseExpr _ _ lang (LetBndS v, Idx i _) = return (LetBndS v, Idx i lang)
    collapseExpr _ _ lang (CallS v, Idx i _) = return (CallS v, Idx i lang)
    collapseExpr heads (Idx _ gt) l1 (IfS c t e, Idx i ss) = do
      let carried = carriedTo l1 gt (IfS c t e) ss
          arm = if carried then collapseCarried else collapseAnnoS
      lang <- if carried then return l1 else pickLanguage heads l1 [c, t, e] ss
      c' <- collapseAnnoS heads lang c
      t' <- arm heads lang t
      e' <- arm heads lang e
      return (IfS c' t' e', Idx i lang)
    collapseExpr heads _ l1 (DoBlockS x, Idx i ss) = do
      lang <- pickLanguage heads l1 [x] ss
      x' <- collapseAnnoS heads lang x
      return (DoBlockS x', Idx i lang)
    collapseExpr heads _ l1 (EvalS x, Idx i ss) = do
      lang <- pickLanguage heads l1 [x] ss
      x' <- collapseAnnoS heads lang x
      return (EvalS x', Idx i lang)
    -- Every path that gives a cast its language comes through here: the
    -- choice (including a recursion head's) must be one where the newtype
    -- has no form of its own (NEWT-7), else the cheapest one that is.
    collapseExpr heads _ l1 (CoerceS c@(CoerceNewtype dir target) x, Idx i ss) = do
      picked <- pickLanguage heads l1 [x] ss
      let n = castHead dir target (annoType x)
          -- a cast given no language of its own runs in its parent's
          effective = maybe l1 Just picked
      (_, allowed) <- castLangs n (maybe [] pure effective <> map fst ss)
      lang <- case effective of
        Just l
          | l `notElem` allowed ->
              case [(l2, s) | (l2, s) <- ss, l2 `elem` allowed] of
                [] ->
                  MM.throwSourcedError i $
                    "Cannot convert between" <+> squotes (pretty n)
                      <+> "and its representation in" <+> pretty l
                      <> ":" <+> pretty n <+> "has a" <+> pretty l
                      <+> "form of its own, and no language without one is available."
                usable -> chooseLanguage l1 usable
        _ -> return picked
      x' <- collapseAnnoS heads lang x
      return (CoerceS c x', Idx i lang)
    collapseExpr heads _ l1 (CoerceS c x, Idx i ss) = do
      lang <- pickLanguage heads l1 [x] ss
      x' <- collapseAnnoS heads lang x
      return (CoerceS c x', Idx i lang)
    collapseExpr heads _ l1 (LabelS k x, Idx i ss) = do
      lang <- pickLanguage heads l1 [x] ss
      x' <- collapseAnnoS heads lang x
      return (LabelS k x', Idx i lang)
    -- A put runs where its fold's slots are (FOLD-1).
    collapseExpr heads _ l1 (IntrinsicS IntrFold [ini, step, comb, f], Idx i ss) = do
      lang <- pickLanguage heads l1 [ini, step, comb] ss
      held <- mapM (collapseAnnoS heads lang) [ini, step, comb]
      let heads' = case (lang, f) of
            (Just l, AnnoS _ _ (LamS [h] _)) -> heads {ctxFolds = Map.insert h l (ctxFolds heads)}
            _ -> heads
      f' <- collapseAnnoS heads' lang f
      return (IntrinsicS IntrFold (held <> [f']), Idx i lang)
    collapseExpr heads _ _ (IntrinsicS IntrFoldPut xs@[_, AnnoS _ _ (BndS h), _], Idx i _)
      | Just l <- Map.lookup h (ctxFolds heads) = do
          xs' <- mapM (collapseAnnoS heads (Just l)) xs
          return (IntrinsicS IntrFoldPut xs', Idx i (Just l))
    collapseExpr heads _ l1 (IntrinsicS intr xs, Idx i ss) = do
      lang <- pickLanguage heads l1 xs ss
      xs' <- mapM (collapseAnnoS heads lang) xs
      return (IntrinsicS intr xs', Idx i lang)

    -- An element of a container. A container holding function values sits
    -- in its parent's language, and so does each function value it holds:
    -- a closure is homed with the container that carries it and reaches
    -- any other pool from inside its body. Its body is collapsed as usual,
    -- so a call it makes elsewhere becomes an ordinary crossing there.
    -- A function value handed straight to a sourced function is carried the
    -- same way: the host's pool holds the callable it is given.
    collapseElement ::
      Ctx ->
      ExprS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      Maybe Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    collapseElement heads container lang x
      | isFunctionalData container = collapseCarried heads lang x
      | otherwise = collapseAnnoS heads lang x

    collapseCarried ::
      Ctx ->
      Maybe Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    -- a conditional choosing a function value: each branch is carried
    collapseCarried heads lang (AnnoS g@(Idx _ t) (Idx i _) (IfS c a b))
      | isCallableType t = do
          c' <- collapseAnnoS heads lang c
          a' <- collapseCarried heads lang a
          b' <- collapseCarried heads lang b
          return (AnnoS g (Idx i lang) (IfS c' a' b'))
    -- a sourced function exists only in its source's language
    collapseCarried heads lang x
      | isSourceLeaf x = collapseAnnoS heads lang x
    collapseCarried heads lang x@(AnnoS (Idx _ t) _ e)
      | isCallableType t, not (isNewtypeCast e), not (isLet e) = do
          AnnoS g (Idx i _) e' <- collapseAnnoS heads lang x
          return (AnnoS g (Idx i lang) e')
      | otherwise = collapseAnnoS heads lang x

    -- A let that cannot be carried runs where the function it binds lives
    -- (COST-11), and the lambda it yields was placed there with it.
    isLet :: ExprS g f c -> Bool
    isLet (LetS _ _ _) = True
    isLet _ = False

    -- Whether a node of this type and table is built in language @l1@, its
    -- parent's, for the function value it carries.
    carriedTo :: Maybe Lang -> Type -> ExprS g f a -> [(Lang, Score)] -> Bool
    carriedTo l1 t e ss = carriesFunction t e && maybe False (`elem` map fst ss) l1

    -- A named function used as a value is a lambda reached through its
    -- name, so like an inline lambda it is built in its parent's language;
    -- only its body chooses. Its scores are cut to that language, priced as
    -- its body's cheapest placement reached from there.
    pinNamedLambda ::
      Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])
    pinNamedLambda lang x@(AnnoS g (Idx i ss) e) = case e of
      LamS _ _ -> AnnoS g (Idx i (pinScores ss)) e
      VarS v alts
        | any isNamedLambda alts ->
            AnnoS g (Idx i (pinScores ss)) (VarS v (fmap (pinNamedLambda lang) alts))
      _ -> x
      where
        pinScores ss0 = case minimumMay [cost (Just lang) l2 s2 | (l2, s2) <- ss0] of
          Nothing -> ss0
          Just s -> [(lang, s)]

    isSourceLeaf :: AnnoS g Many c -> Bool
    isSourceLeaf (AnnoS _ _ (ExeS (SrcCall _))) = True
    isSourceLeaf (AnnoS _ _ (LabelS _ x)) = isSourceLeaf x
    isSourceLeaf _ = False

    -- A copy of a let-bound value for the reference at index @ref@ in
    -- language @l@: its definition collapsed again as used from @l@, with
    -- fresh indices. The languages chosen are logged for the COST-11 check.
    collapseCopy ::
      Ctx ->
      Int ->
      Lang ->
      AnnoS (Indexed Type) Many (Indexed [(Lang, Score)]) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed (Maybe Lang)))
    collapseCopy heads ref l rhs = do
      copy <- collapseAnnoS heads (Just l) rhs
      let chosen = Map.fromListWith (\a b -> if a == b then a else Nothing) [(i, cl) | Idx i cl <- collectIdx copy]
      MM.liftIO (modifyIORef (ctxCopyLog heads) (Map.insert ref chosen))
      reindexTree copy >>= mapAnnoSCM (\(Idx ci cl) -> (`Idx` cl) <$> newIndex ci)

    -- A value that may be built again wherever it is used: evaluating it
    -- computes nothing, and it carries no label, which names one manifold.
    copyable :: AnnoS (Indexed Type) Many c -> Bool
    copyable x = isValue x && not (hasLabel x)
      where
        hasLabel (AnnoS _ _ (LabelS _ _)) = True
        hasLabel (AnnoS _ _ e) = any hasLabel (foldExprS (: []) e)

    -- A node with its table replaced.
    withTable :: [(Lang, Score)] -> AnnoS g f (Indexed [(Lang, Score)]) -> AnnoS g f (Indexed [(Lang, Score)])
    withTable table (AnnoS g (Idx j _) e) = AnnoS g (Idx j table) e

    isNamedLambda :: AnnoS g Many c -> Bool
    isNamedLambda (AnnoS _ _ (LamS _ _)) = True
    isNamedLambda (AnnoS _ _ (VarS _ alts)) = any isNamedLambda alts
    isNamedLambda _ = False

    -- The head of an application, before collapse, is a sourced function
    -- however it is named: every alternative of the term is a source call.
    isSourcedMany :: AnnoS (Indexed Type) Many c -> Bool
    isSourcedMany (AnnoS _ _ (ExeS (SrcCall _))) = True
    isSourcedMany (AnnoS _ _ (VarS _ xs)) = not (null xs) && all isSourcedMany xs
    isSourcedMany _ = False

    -- The head of an application is a sourced function, reached directly or
    -- through the term that names it.
    isSourceHead :: AnnoS (Indexed Type) One (Indexed (Maybe Lang)) -> Bool
    isSourceHead (AnnoS _ _ (ExeS (SrcCall _))) = True
    isSourceHead (AnnoS _ _ (VarS _ (One x))) = isSourceHead x
    isSourceHead _ = False

    -- A cast keeps the language chosen for it (NEWT-7); it is not carried
    -- into its container's.
    isNewtypeCast :: ExprS g f c -> Bool
    isNewtypeCast (CoerceS (CoerceNewtype _ _) _) = True
    isNewtypeCast _ = False

    chooseLanguage :: Maybe Lang -> [(Lang, Score)] -> MorlocMonad (Maybe Lang)
    chooseLanguage l1 ss =
      case minBy (\(l2, s2) -> (s2, preferred l2)) [(l2, cost l1 l2 s2) | (l2, s2) <- ss] of
        Nothing -> return Nothing
        (Just (l3, _)) -> return (Just l3)

    -- The language of a node, given the recursive heads enclosing it. A
    -- node with a back-edge to one of them beneath it takes that head's
    -- language: a recursion whose cycle crosses pools cannot lower to a
    -- loop, and every level of it then nests a foreign call that parks a
    -- worker in each pool, so its depth is bounded by workers rather than
    -- memory. Kept in one pool, the cycle lowers to a loop whose foreign
    -- primitives are a bounded number of calls per step. The outermost
    -- head wins, so nested cycles agree; a candidate hosted in the head's
    -- pool serves as well as the head's own language. A scorer cannot
    -- decide this, since a back-edge scores nothing in every language.
    pickLanguage ::
      Ctx ->
      Maybe Lang ->
      [AnnoS (Indexed Type) Many (Indexed [(Lang, Score)])] ->
      [(Lang, Score)] ->
      MorlocMonad (Maybe Lang)
    pickLanguage heads l1 xs ss =
      case [l | (w, l) <- ctxHeads heads, any (containsCallS w) xs] of
        (l : _) -> return (Just (hostedWith l))
        [] -> chooseLanguage l1 ss
      where
        hostedWith l = case minBy (\(l2, s) -> (s, preferred l2)) [(l2, s) | (l2, s) <- ss, LR.coLocated registry l l2] of
          Just (l2, _) -> l2
          Nothing -> l

    minBy :: (Ord b) => (a -> b) -> [a] -> Maybe a
    minBy _ [] = Nothing
    minBy _ [x] = Just x
    minBy f (x1 : rs) = case minBy f rs of
      Nothing -> Just x1
      (Just x2) -> if f x1 <= f x2 then Just x1 else Just x2

    minsBy :: (Ord b) => (a -> b) -> [a] -> [a]
    minsBy _ [] = []
    minsBy f (x : xs) = snd $ minsBy' (f x, [x]) xs
      where
        minsBy' (best, grp) [] = (best, grp)
        minsBy' (best, grp) (y : ys) = minsBy' (newSet (f y)) ys
          where
            newSet newScore
              | newScore == best = (best, y : grp)
              | newScore < best = (newScore, [y])
              | otherwise = (best, grp)

    -- find the lowest cost function for each key
    -- the groupSort function will never yield an empty value for vs, so `minimum` is safe
    minPairs :: (Ord a, Ord b) => [(a, b)] -> [(a, b)]
    minPairs = map (second minimum) . groupSort

    propagateDown ::
      AnnoS (Indexed Type) One (Indexed (Maybe Lang)) ->
      MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
    propagateDown (AnnoS _ (Idx i Nothing) _) =
      MM.throwCompilerBugAt i "language not resolved for this node (unexpected Nothing in propagateDown)"
    propagateDown e@(AnnoS _ (Idx _ (Just lang0)) _) = f lang0 e
      where
        f ::
          Lang ->
          AnnoS (Indexed Type) One (Indexed (Maybe Lang)) ->
          MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
        -- an inherited language, for a computation that can run there
        f lang (AnnoS g@(Idx gidx gt) (Idx i Nothing) e') = do
          lang' <- maybe (return lang) (\(j, ts) -> holdingLang j ts lang) (heldTypes gidx e' gt)
          f lang' (AnnoS g (Idx i (Just lang')) e')
        f _ (AnnoS g (Idx i (Just lang)) e') = do
          e'' <- case e' of
            (AppS x xs) -> AppS <$> f lang x <*> mapM (f lang) xs
            (PatS fg (Idx fi _) ev app) -> PatS fg (Idx fi lang) ev <$> traverse (f lang) app
            (LamS vs x) -> LamS vs <$> f lang x
            (LstS xs) -> LstS <$> mapM (f lang) xs
            (TupS xs) -> TupS <$> mapM (f lang) xs
            (NamS rs) -> NamS <$> mapM (traverse (f lang)) rs
            UniS -> return UniS
            NullS -> return NullS
            (VarS v (One x)) -> VarS v . One <$> f lang x
            (BndS v) -> return (BndS v)
            (RealS si x) -> return (RealS si x)
            (IntS si x) -> return (IntS si x)
            (LogS x) -> return (LogS x)
            (StrS x) -> return (StrS x)
            (ConS tv n j xs) -> ConS tv n j <$> mapM (f lang) xs
            (ExeS x) -> return (ExeS x)
            (LetS v e1 e2) -> LetS v <$> f lang e1 <*> f lang e2
            (LetBndS v) -> return (LetBndS v)
            (CallS v) -> return (CallS v)
            (IfS c t elseE) -> IfS <$> f lang c <*> f lang t <*> f lang elseE
            (DoBlockS x) -> DoBlockS <$> f lang x
            (EvalS x) -> EvalS <$> f lang x
            (CoerceS c x) -> CoerceS c <$> f lang x
            (LabelS k x) -> LabelS k <$> f lang x
            (IntrinsicS intr xs) -> IntrinsicS intr <$> mapM (f lang) xs
          return (AnnoS g (Idx i lang) e'')

{- | This function is called on trees that contain no language-specific
components.  "GAST" refers to General Abstract Syntax Tree. The most common
GAST case, and the only one that is currently supported, is a expression
that merely rearranges data structures without calling any functions. Here
are a few examples:

 Constant values and containters (currently supported):
 f1 = 5
 f2 = [1,2,3]

 Variable values and containers (coming soon):
 f3 x = x

 f4 x = [1,2,x]

 Combinations of transformations on containers (possible, but not coming soon):
 f5 :: forall a b . (a, b) -> (b, a)
 f6 (x,y) = (y,x)

The idea could be elaborated into a full-fledged language.
-}
makeGAST ::
  AnnoS (Indexed Type) One (Indexed (Maybe Lang)) -> MorlocMonad (AnnoS (Indexed Type) One ())
makeGAST = mapAnnoSCM (\(Idx _ _) -> return ())

-- | Place languages on pool trees again after normalization (LambdaEval), so the placement is decided on the shape code
-- generation lowers. Each tree is scored and collapsed again with the same
-- cost model; its root keeps its language (the manifold's identity), a root
-- lambda's body the language its manifold is built in, and a sourced call
-- its source's. The trees on one recursion cycle are placed in one pool. A
-- call of another tree costs what that tree's language does.
placeNormalized :: [AnnoS (Indexed Type) One (Indexed Lang)] -> MorlocMonad [AnnoS (Indexed Type) One (Indexed Lang)]
placeNormalized trees0 = do
  (trees, hostLimits) <- treeTargets trees0 >>= \target -> planHostFunctions target trees0
  registry <- MM.gets stateLangRegistry
  nameMap <- MM.gets stateName
  recTargets <- MM.gets stateRecursionTargets
  target <- treeTargets trees
  let rootLang = Map.fromList [(i, l) | AnnoS (Idx i _) (Idx _ l) _ <- trees]
      calledNames = [(i, unique [(v, j) | AnnoS _ _ (CallS v) <- annoNodes t, Just j <- [target v]]) | t@(AnnoS (Idx i _) _ _) <- trees]
      -- a node calling a function on a recursion cycle through its tree is
      -- placed in the tree's language, so the back-edge stays in its pool
      namesOnCycle =
        Map.fromList
          [ (i, names)
          | CyclicSCC members <- stronglyConnComp [(i, i, unique (map snd vs)) | (i, vs) <- calledNames]
          , let names = unique [v | (_, vs) <- calledNames, (v, j) <- vs, j `elem` members]
          , i <- members
          ]
      cycleHeads i l = [(v, l) | v <- Map.findWithDefault [] i namesOnCycle]
      -- a call of another tree is a call of its manifold, from any pool
      langs = unique [l | t <- trees, AnnoS _ (Idx _ l) _ <- annoNodes t]
      callTable =
        Map.fromList
          [ (v, [(l, boundaryScore registry l lt) | l <- langs])
          | (_, vs) <- calledNames
          , (v, j) <- vs
          , Just lt <- [Map.lookup j rootLang]
          ]
      place t@(AnnoS (Idx i _) (Idx _ l0) e) = do
        let work = case e of
              LamS _ (AnnoS _ (Idx _ lb) _) -> lb
              _ -> l0
            label = maybe ("tree " <> MT.show' i) (unEVar . displayName) (treeName nameMap recTargets i)
            limits = Map.findWithDefault Map.empty i hostLimits
        opened <- reopenSources limits (unrealized t)
        (_, finish) <- realize callTable (Pins (cycleHeads i work) (Just work) (Just label) limits) opened
        placed <- removeVarS <$> (finish (Just l0) >>= either (const (MM.throwCompilerBugAt i "a pool tree was placed in no language")) return)
        sequence_
          [ MM.throwCompilerBugAt gi $ "a node holding a function made by host code was placed in" <+> pretty l <+> "rather than" <+> pretty lh
          | AnnoS (Idx gi _) (Idx ci l) _ <- annoNodes placed
          , Just (HostLimit lh _) <- [Map.lookup ci limits]
          , l /= lh
          ]
        return placed
  mapM place trees

-- | A sourced call that must run in the language of a function made by host
-- code it is given may take its term's source in that language instead of
-- the one first chosen (HOST-9): its head offers every source of the term
-- with the same call groups. Only a call whose result holds no function,
-- and whose callbacks are given none, is offered, so where the functions
-- around it were made does not depend on the choice.
reopenSources :: Map Int HostLimit -> AnnoS (Indexed Type) Many Int -> MorlocMonad (AnnoS (Indexed Type) Many Int)
reopenSources limits n@(AnnoS g ci e)
  | Map.null limits = return n
  | otherwise = AnnoS g ci <$> case e of
      AppS f@(AnnoS fg@(Idx fgi ft) _ (ExeS (SrcCall isrc@(Idx _ src)))) xs
        | Map.member ci limits
        , FunT ins out <- ft
        , not (holdsCallable out)
        , not (any givenFunction ins) -> do
            others <- sameTermSources isrc
            alts <- mapM (\s -> (\gi k -> AnnoS (Idx gi ft) k (ExeS (SrcCall s))) <$> newIndex fgi <*> MM.getCounter) others
            xs' <- mapM (reopenSources limits) xs
            hd <-
              if null alts
                then return f
                else (\k -> AnnoS fg k (VarS (srcAlias src) (Many [] (map ((,) Nothing) (f : alts))))) <$> MM.getCounter
            return (AppS hd xs')
      _ -> mapExprSM (reopenSources limits) e
  where
    givenFunction (FunT ps _) = any holdsCallable ps
    givenFunction _ = False

-- | The pool tree a call of each name reaches.
treeTargets :: [AnnoS (Indexed Type) One (Indexed Lang)] -> MorlocMonad (EVar -> Maybe Int)
treeTargets trees = do
  nameMap <- MM.gets stateName
  recTargets <- MM.gets stateRecursionTargets
  let roots = Set.fromList [i | AnnoS (Idx i _) _ _ <- trees]
      byName = Map.fromList [(n, i) | (i, n) <- Map.toList nameMap, Set.member i roots]
  return $ \v -> case Map.lookup v byName of
    Just i -> Just i
    Nothing -> case Map.lookup v recTargets of
      Just i | Set.member i roots -> Just i
      _ -> Nothing

-- | The name a pool tree is called by: a shared specialization's copy or a
-- recursive helper by the name its callers use, else its term's name.
treeName :: Map Int EVar -> Map EVar Int -> Int -> Maybe EVar
treeName names recs i = case [v | (v, j) <- Map.toList recs, j == i] of
  (v : _) -> Just v
  [] -> Map.lookup i names

-- | Give every binder that rebinds a name already in scope a fresh name,
-- through its scope, so that no name is bound twice on any path from the
-- root. One pass: @names@ maps each name in scope to what it is now called.
renameShadowing :: Map EVar EVar -> AnnoS g Many c -> MorlocMonad (AnnoS g Many c)
renameShadowing names (AnnoS g c e) = AnnoS g c <$> case e of
  BndS v -> return (BndS (Map.findWithDefault v v names))
  LetBndS v -> return (LetBndS (Map.findWithDefault v v names))
  LamS vs b -> do
    vs' <- mapM fresh vs
    LamS vs' <$> renameShadowing (foldr (uncurry Map.insert) names (zipSame vs vs')) b
  LetS v a b -> do
    a' <- renameShadowing names a
    v' <- fresh v
    LetS v' a' <$> renameShadowing (Map.insert v v' names) b
  _ -> mapExprSM (renameShadowing names) e
  where
    fresh v
      | Map.member v names = (\k -> EV (unEVar (displayName v) <> "`r" <> MT.show' k)) <$> MM.getCounter
      | otherwise = return v

-- | A realized tree as the scorer takes it: every term with its one
-- implementation, no language.
unrealized :: AnnoS (Indexed Type) One (Indexed Lang) -> AnnoS (Indexed Type) Many Int
unrealized (AnnoS g (Idx i _) e) = AnnoS g i $ case e of
  UniS -> UniS
  NullS -> NullS
  BndS v -> BndS v
  VarS v (One x) -> VarS v (Many [] [(Nothing, unrealized x)])
  AppS f xs -> AppS (unrealized f) (map unrealized xs)
  PatS fg (Idx fi _) ev app -> PatS fg fi ev (fmap unrealized app)
  LamS vs x -> LamS vs (unrealized x)
  LstS xs -> LstS (map unrealized xs)
  TupS xs -> TupS (map unrealized xs)
  NamS rs -> NamS [(k, unrealized x) | (k, x) <- rs]
  RealS j x -> RealS j x
  IntS j x -> IntS j x
  LogS x -> LogS x
  StrS x -> StrS x
  ConS v n k xs -> ConS v n k (map unrealized xs)
  ExeS x -> ExeS x
  LetS v a b -> LetS v (unrealized a) (unrealized b)
  LetBndS v -> LetBndS v
  CallS v -> CallS v
  IfS a b c -> IfS (unrealized a) (unrealized b) (unrealized c)
  DoBlockS x -> DoBlockS (unrealized x)
  EvalS x -> EvalS (unrealized x)
  CoerceS co x -> CoerceS co (unrealized x)
  IntrinsicS intr xs -> IntrinsicS intr (map unrealized xs)
  LabelS k x -> LabelS k (unrealized x)

-- | The order in which tied implementations are chosen (COST-1): sources
-- first, then by 'implKey'.
implOrderWith :: Map Int ManifoldConfig -> AnnoS g Many c -> (Bool, [MT.Text])
implOrderWith configs x = (isNothing (sourceOf x), implKey configs x)

-- | An implementation's structure, independent of where it is written:
-- local names become the position of their binder, a term is its written
-- name followed by its own implementations, and a source is its language,
-- name and file, and a label is its configuration. Each node states its
-- arity, so distinct structures give distinct keys.
implKey :: Map Int ManifoldConfig -> AnnoS g Many c -> [MT.Text]
implKey configs = go (0 :: Int, Map.empty)
  where
    go env (AnnoS _ _ e) = case e of
      UniS -> ["unit"]
      NullS -> ["null"]
      BndS v -> local env v
      VarS v (Many _ alts) -> ["var", name v, count alts] <> concat (List.sort (map (go env . snd) alts))
      AppS f xs -> ["app", count xs] <> go env f <> concatMap (go env) xs
      PatS _ _ _ app -> ["pat", render (pretty (patAppPattern app)), count (toList app)] <> concatMap (go env) (toList app)
      LamS vs x -> ["lam", count vs] <> go (bind vs env) x
      LstS xs -> ["list", count xs] <> concatMap (go env) xs
      TupS xs -> ["tuple", count xs] <> concatMap (go env) xs
      NamS rs -> ["record", count rs] <> concat [unKey k : go env x | (k, x) <- rs]
      RealS _ x -> ["real", MT.show' x]
      IntS _ x -> ["int", MT.show' x]
      LogS x -> ["bool", MT.show' x]
      StrS x -> ["str", x]
      ConS t n _ xs -> ["con", MT.show' t, n, count xs] <> concatMap (go env) xs
      ExeS (SrcCall (Idx _ src)) -> ["source", MT.show' (srcLang src), MT.show' (srcName src), MT.show' (srcPath src)]
      LetS v a b -> "let" : go env a <> go (bind [v] env) b
      LetBndS v -> local env v
      CallS v -> ["call", name v]
      IfS a b c -> "if" : concatMap (go env) [a, b, c]
      DoBlockS x -> "do" : go env x
      EvalS x -> "eval" : go env x
      CoerceS c x -> ["coerce", MT.show' c] <> go env x
      IntrinsicS intr xs -> ["intrinsic", MT.show' intr, count xs] <> concatMap (go env) xs
      LabelS k x -> ["label", MT.show' ((\c -> c {manifoldConfigLabelIdx = Nothing}) <$> Map.lookup k configs)] <> go env x
    name = unEVar . displayName
    count :: [a] -> MT.Text
    count = MT.show' . length
    bind vs (n, m) = (n + length vs, foldr (\(k, v) -> Map.insert v (n + k)) m (indexed vs))
    local (_, m) v = case Map.lookup v m of
      Just k -> ["local", MT.show' k]
      Nothing -> ["free", name v]

removeVarS :: AnnoS g One c -> AnnoS g One c
removeVarS (AnnoS g1 _ (VarS _ (One (AnnoS _ c2 x)))) = removeVarS (AnnoS g1 c2 x)
removeVarS (AnnoS g c e) = AnnoS g c (mapExprS removeVarS e)

-- | Lift each non-exported self-recursive @where@-bound helper into its own
-- top-level rAST (Johnsson-style super-combinator conversion). Runs before
-- 'removeVarS' so the free-variable walker can see through 'VarS' wrappers.
extractRecursiveHelpers ::
  [AnnoS (Indexed Type) One (Indexed Lang)] ->
  MorlocMonad [AnnoS (Indexed Type) One (Indexed Lang)]
extractRecursiveHelpers rASTs = do
  exports <- MM.gets stateExports
  -- Each rAST is processed independently. Two exports may reuse the same
  -- @where@-bound name for unrelated helpers with different captures; a
  -- global capture map keyed by 'EVar' would conflate them.
  perTree <- mapM (processTree (Set.fromList exports)) rASTs
  let (modifiedList, helperListsPerTree) = unzip perTree
  return (modifiedList ++ concat helperListsPerTree)

processTree ::
  Set.Set Int ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad
    ( AnnoS (Indexed Type) One (Indexed Lang)
    , [AnnoS (Indexed Type) One (Indexed Lang)]
    )
processTree exportSet tree = do
  (modifiedE, helpersE) <- extractFromRoot exportSet tree
  (modified0, helpers0) <- addStageEntries modifiedE helpersE
  let captureMap = closeFreeVars helpers0
  MM.modify' (\st -> st {stateRecStages = Map.mapWithKey
    (\v (k, sv, n) -> (k, sv, maybe n length (Map.lookup v captureMap))) (stateRecStages st)})
  modified1 <- rewriteCalls captureMap modified0
  -- a let-bound value a helper captures becomes one of its parameters
  let helpers0' = [ (v, letToParam (Set.fromList (map fst (Map.findWithDefault [] v captureMap))) t)
                  | (v, t) <- helpers0 ]
  helpers1  <- mapM (\(v, t) -> (,) v <$> rewriteCalls captureMap t) helpers0'
  let helpers2 = map (uncurry (widenHelperLam captureMap)) helpers1
  return (modified1, helpers2)

-- | The first stage point of each recursive term defined in a tree, by the
-- name its back-edges use: the number of parameters of a definition whose
-- body does work before the lambda it returns.
stagePoints :: AnnoS (Indexed Type) Many Int -> Map EVar Int
stagePoints = go
  where
    go (AnnoS _ _ e) = case e of
      VarS v (unMany -> alts) ->
        Map.unions (Map.fromList [ (v, length vs) | a <- alts, Just vs <- [staged v a] ] : map go alts)
      _ -> Map.unions (foldExprS (\x -> [go x]) e)
    staged v (AnnoS (Idx _ (FunT ts _)) _ (LamS vs body@(AnnoS _ _ be)))
      | length vs < length ts
      , notLam be
      , anyCallS (== v) body =
          Just vs
    staged _ _ = Nothing
    notLam (LamS _ _) = False
    notLam _ = True

-- | A recursive helper whose body does work before the lambda it returns
-- (a stage point after its first @k@ parameters) gets a second entry, the
-- /stage entry/, taking those @k@ parameters, running the work once, and
-- returning the closure. A partial application of the helper to exactly @k@
-- arguments calls the stage entry; a full application calls the helper.
addStageEntries ::
  AnnoS (Indexed Type) One (Indexed Lang) ->
  [(EVar, AnnoS (Indexed Type) One (Indexed Lang))] ->
  MorlocMonad
    ( AnnoS (Indexed Type) One (Indexed Lang)
    , [(EVar, AnnoS (Indexed Type) One (Indexed Lang))]
    )
addStageEntries modified helpers = do
  staged <- sequence
    [ do
        let stageV = EV (unEVar v <> "@stage")
            stageT = FunT (take k ts) (FunT (drop k ts) r)
        AnnoS (Idx gi' _) c' e' <- reindexOne t
        let AnnoS (Idx source _) _ _ = t
        MM.modify' (\st -> st
          { stateName = Map.insert gi' stageV (stateName st)
          , stateNameSource = Map.insert gi' source (stateNameSource st)
          })
        return (v, stageV, k, stageT, AnnoS (Idx gi' stageT) c' e')
    | (v, t@(AnnoS (Idx _ (FunT ts r)) _ (LamS vs body))) <- helpers
    , let k = length vs
    , k < length ts
    , not (isLamBody body)
    ]
  MM.modify' (\st -> st {stateRecStages = Map.union (Map.fromList [(v, (k, sv, 0)) | (v, sv, k, _, _) <- staged]) (stateRecStages st)})
  let rewriteAll x = foldr (\(v, sv, k, st, _) acc -> rewritePartialCalls v sv k st acc) x staged
      helpers' = [(v, rewriteAll t) | (v, t) <- helpers]
      stages = [(sv, rewriteAll t) | (_, sv, _, _, t) <- staged]
  return (rewriteAll modified, helpers' ++ stages)
  where
    isLamBody (AnnoS _ _ (LamS _ _)) = True
    isLamBody _ = False

-- | A partial application of recursive helper @v@ to its first @k@
-- arguments (written by the typechecker as @\vs -> v pre vs@, or applied
-- directly) becomes a call of its stage entry @stageV@.
rewritePartialCalls ::
  EVar -> EVar -> Int -> Type ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  AnnoS (Indexed Type) One (Indexed Lang)
rewritePartialCalls v stageV k stageT = go
  where
    go n@(AnnoS g c e) = case partialCall n of
      Just (hi, hc, args) -> AnnoS g c (AppS (AnnoS (Idx hi stageT) hc (CallS stageV)) (map go args))
      Nothing -> AnnoS g c (mapExprS go e)
    partialCall n@(AnnoS _ _ e)
      | Just (AnnoS (Idx hi _) hc (CallS v'), pre) <- etaParts n, v' == v, length pre == k = Just (hi, hc, pre)
      | AppS (AnnoS (Idx hi _) hc (CallS v')) xs <- e, v' == v, length xs == k = Just (hi, hc, xs)
      | otherwise = Nothing

-- | A copy of a tree with fresh indices carrying the state of those they copy.
reindexOne ::
  AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
reindexOne = reindexWith (\(Idx ci l) -> (`Idx` l) <$> newIndex ci)

-- | A copy with fresh general indices, and concrete annotations remade by
-- the given function.
reindexWith :: (c -> MorlocMonad c) -> AnnoS (Indexed Type) One c -> MorlocMonad (AnnoS (Indexed Type) One c)
reindexWith f (AnnoS (Idx gi t) c e) = do
  gi' <- newIndex gi
  c' <- f c
  AnnoS (Idx gi' t) c' <$> mapExprSM (reindexWith f) e

-- | A root lambda's manifold is built in its body's language (the body is
-- the manifold's code; the lambda is only its parameters), so the root is
-- annotated with that language. A shared specialization realized for a
-- caller in one language can place its body in another.
headInBody :: AnnoS g One (Indexed Lang) -> AnnoS g One (Indexed Lang)
headInBody (AnnoS g (Idx ci _) (LamS vs body)) =
  let body'@(AnnoS _ (Idx _ lang) _) = headInBody body
   in AnnoS g (Idx ci lang) (LamS vs body')
headInBody t = t

-- | A tree whose root term is renamed.
renameRoot :: EVar -> AnnoS g One c -> AnnoS g One c
renameRoot name (AnnoS g c (VarS _ x)) = AnnoS g c (VarS name x)
renameRoot _ t = t

-- | Walk an rAST, replacing every self-recursive @VarS v (One child)@ with
-- a bare @CallS v@ back-edge and returning the extracted body separately.
-- Extraction still recurses into 'child' so nested helpers are hoisted too.
extractFromTree ::
  Set.Set Int ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad
    ( AnnoS (Indexed Type) One (Indexed Lang)
    , [(EVar, AnnoS (Indexed Type) One (Indexed Lang))]
    )
extractFromTree exports (AnnoS g@(Idx gi t) c e) = do
  (e', helpers) <- extractExpr exports e
  case (e, e') of
    -- A reference that now names an extracted helper: Treeify gave the
    -- reference the index of the definition it copied, which is the helper's
    -- manifold, so the reference takes an index of its own.
    (VarS _ _, CallS _) -> do
      gi' <- newIndex gi
      return (AnnoS (Idx gi' t) c e', helpers)
    _ -> return (AnnoS g c e', helpers)

-- | 'extractFromTree' at the root of a tree, whose index names it (an
-- export) and so is kept.
extractFromRoot ::
  Set.Set Int ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad
    ( AnnoS (Indexed Type) One (Indexed Lang)
    , [(EVar, AnnoS (Indexed Type) One (Indexed Lang))]
    )
extractFromRoot exports (AnnoS g c e) = do
  (e', helpers) <- extractExpr exports e
  return (AnnoS g c e', helpers)

extractExpr ::
  Set.Set Int ->
  ExprS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad
    ( ExprS (Indexed Type) One (Indexed Lang)
    , [(EVar, AnnoS (Indexed Type) One (Indexed Lang))]
    )
extractExpr exports (VarS v (One child@(AnnoS (Idx midx _) _ _)))
  | not (Set.member midx exports) && containsCallS v child = do
      -- Rename to @v@midx@ so each hoisted helper is uniquely addressable
      -- in Express.lookupRecursiveTarget's EVar-keyed reverse map, even
      -- when two exports share the same source name for their helpers.
      let newV = EV (unEVar v <> MT.pack ("@" <> show midx))
      (child', innerHelpers) <- extractFromTree exports child
      -- a helper hoisted from inside this one may call back to it (mutual
      -- recursion), so its back-edges are renamed with this one's
      let renamedChild = renameCallS v newV child'
          innerHelpers' = [(w, renameCallS v newV h) | (w, h) <- innerHelpers]
      MM.modify' (\s -> s { stateName = Map.insert midx newV (stateName s) })
      return (CallS newV, (newV, renamedChild) : innerHelpers')
extractExpr exports (VarS v (One child)) = do
  (child', helpers) <- extractFromTree exports child
  return (VarS v (One child'), helpers)
extractExpr exports (AppS f xs) = do
  (f', fHelpers) <- extractFromTree exports f
  results <- mapM (extractFromTree exports) xs
  let (xs', xHelperLists) = unzip results
  return (AppS f' xs', fHelpers ++ concat xHelperLists)
extractExpr exports (PatS fg fc ev app) = do
  results <- traverse (extractFromTree exports) app
  return (PatS fg fc ev (fmap fst results), concatMap snd results)
extractExpr exports (LamS vs e) = do
  (e', helpers) <- extractFromTree exports e
  return (LamS vs e', helpers)
extractExpr exports (LstS xs) = do
  results <- mapM (extractFromTree exports) xs
  let (xs', helperLists) = unzip results
  return (LstS xs', concat helperLists)
extractExpr exports (TupS xs) = do
  results <- mapM (extractFromTree exports) xs
  let (xs', helperLists) = unzip results
  return (TupS xs', concat helperLists)
extractExpr exports (NamS rs) = do
  results <- mapM (traverse (extractFromTree exports)) rs
  return (NamS [(k, v) | (k, (v, _)) <- results], concatMap (snd . snd) results)
extractExpr exports (LetS v e1 e2) = do
  (e1', h1) <- extractFromTree exports e1
  (e2', h2) <- extractFromTree exports e2
  return (LetS v e1' e2', h1 ++ h2)
extractExpr exports (IfS c t e) = do
  (c', h1) <- extractFromTree exports c
  (t', h2) <- extractFromTree exports t
  (e', h3) <- extractFromTree exports e
  return (IfS c' t' e', h1 ++ h2 ++ h3)
extractExpr exports (DoBlockS e) = do
  (e', helpers) <- extractFromTree exports e
  return (DoBlockS e', helpers)
extractExpr exports (EvalS e) = do
  (e', helpers) <- extractFromTree exports e
  return (EvalS e', helpers)
extractExpr exports (CoerceS c e) = do
  (e', helpers) <- extractFromTree exports e
  return (CoerceS c e', helpers)
extractExpr exports (LabelS k e) = do
  (e', helpers) <- extractFromTree exports e
  return (LabelS k e', helpers)
extractExpr exports (IntrinsicS intr es) = do
  results <- mapM (extractFromTree exports) es
  let (es', helperLists) = unzip results
  return (IntrinsicS intr es', concat helperLists)
extractExpr _ e = return (e, [])

-- | Free BndS occurrences in a tree, keyed by name, valued by the type at
-- the leaf. Respects LamS/LetS binders. Recurses through VarS so a captured
-- variable reachable only via a non-recursive where-bound value (dissolved
-- later by 'removeVarS') is still visible.
collectFreeBnds ::
  Set.Set EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  Map EVar Type
collectFreeBnds = go
  where
    go bs (AnnoS (Idx _ t) _ (BndS v))
      | Set.member v bs = Map.empty
      | otherwise       = Map.singleton v t
    go bs (AnnoS (Idx _ t) _ (LetBndS v))
      | Set.member v bs = Map.empty
      | otherwise       = Map.singleton v t
    go bs (AnnoS _ _ (LamS vs body)) = go (Set.union bs (Set.fromList vs)) body
    go bs (AnnoS _ _ (LetS v e1 e2)) = Map.union (go bs e1) (go (Set.insert v bs) e2)
    go bs (AnnoS _ _ e)              = foldExprS (go bs) e

-- | Read the free let-bound variables @vs@ as lambda parameters.
letToParam ::
  Set.Set EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  AnnoS (Indexed Type) One (Indexed Lang)
letToParam vs0 = go vs0
  where
    go vs n@(AnnoS g c e)
      | Set.null vs = n
      | otherwise = case e of
          LetBndS v | Set.member v vs -> AnnoS g c (BndS v)
          LamS xs body -> AnnoS g c (LamS xs (go (Set.difference vs (Set.fromList xs)) body))
          LetS v e1 e2 -> AnnoS g c (LetS v (go vs e1) (go (Set.delete v vs) e2))
          _ -> AnnoS g c (mapExprS (go vs) e)

-- | The helper calls in a tree, each with the variables bound around it
-- inside the tree.
callSitesIn ::
  Set.Set EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  [(EVar, Set.Set EVar)]
callSitesIn helperNames = go Set.empty
  where
    go bs (AnnoS _ _ (CallS v))
      | Set.member v helperNames = [(v, bs)]
      | otherwise = []
    go bs (AnnoS _ _ (LamS vs body)) = go (Set.union bs (Set.fromList vs)) body
    go bs (AnnoS _ _ (LetS v e1 e2)) = go bs e1 ++ go (Set.insert v bs) e2
    go bs (AnnoS _ _ e) = foldExprS (go bs) e

-- | Info for each helper, precomputed once so 'closeFreeVars' doesn't
-- re-walk each body per lookup.
data HelperInfo = HelperInfo
  { hiParams  :: Set.Set EVar     -- ^ outer LamS binders
  , hiBodyFV  :: Map EVar Type    -- ^ FVs of the body (LamS/LetS-respecting)
  , hiCalls   :: [(EVar, Set.Set EVar)]
    -- ^ helper calls, each with the variables bound around it in the body
  }

helperInfo ::
  Set.Set EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  HelperInfo
helperInfo helperNames tree = HelperInfo
  { hiParams  = case tree of AnnoS _ _ (LamS vs _) -> Set.fromList vs; _ -> Set.empty
  , hiBodyFV  = collectFreeBnds Set.empty tree
  , hiCalls   = callSitesIn helperNames tree
  }

-- | Least fixed point of the capture equation over the helper call graph.
-- For each helper name, returns the stable-ordered list of captured
-- @(name, type)@ pairs it must be lifted with.
--
-- >   cap(h) = FV(body(h)) + sum { cap(h') - bound(site) : site calls h' in h }
--
-- where @bound(site)@ is what the helper binds around that call (its own
-- parameters included): a variable a callee captures from a scope inside the
-- caller is passed at the call, not captured by the caller.
closeFreeVars ::
  [(EVar, AnnoS (Indexed Type) One (Indexed Lang))] ->
  Map EVar [(EVar, Type)]
closeFreeVars helpers =
  let helperNames = Set.fromList (map fst helpers)
      infos = [ (v, helperInfo helperNames t) | (v, t) <- helpers ]
      step acc = Map.fromList
        [ (v, Map.unions (hiBodyFV info : [ Map.withoutKeys (Map.findWithDefault Map.empty h acc) bound
                                          | (h, bound) <- hiCalls info ]))
        | (v, info) <- infos ]
      fixpoint acc =
        let acc' = step acc
         in if Map.map Map.keysSet acc' == Map.map Map.keysSet acc then acc' else fixpoint acc'
      closed = fixpoint (Map.fromList [ (v, Map.empty) | (v, _) <- infos ])
   in Map.map Map.toAscList closed

-- | Widen a helper's outer LamS/FunT by prepending its captured parameters.
-- The body was already rewritten by 'rewriteCalls'; injected LamS binders
-- shadow any outer name collision via the source-language's lexical rules.
widenHelperLam ::
  Map EVar [(EVar, Type)] ->
  EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  AnnoS (Indexed Type) One (Indexed Lang)
widenHelperLam captureMap v tree =
  case Map.findWithDefault [] v captureMap of
    []       -> tree
    captured -> injectLam captured tree
  where
    injectLam captured (AnnoS (Idx gi t) c (LamS vs body)) =
      let (names, types) = unzip captured
      in AnnoS (Idx gi (widenFunType t types)) c (LamS (names ++ vs) body)
    injectLam _ other = other

-- | Prepend argument types to the FunT input list, recursing through any
-- surrounding EffectT layers so nested @\<E1\> \<E2\> (T -> U)@ widens
-- correctly.
widenFunType :: Type -> [Type] -> Type
widenFunType (FunT ins out) extra    = FunT (extra ++ ins) out
widenFunType (EffectT effs inner) extra = EffectT effs (widenFunType inner extra)
widenFunType t _ = t

-- | Rewrite every application of a widened helper to supply its captured
-- arguments, and eta-expand every bare CallS at a value position so
-- downstream Express always sees a fully-applied call. No-op when
-- @captureMap@ is empty (common case: no helpers extracted).
rewriteCalls ::
  Map EVar [(EVar, Type)] ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
rewriteCalls captureMap tree
  | Map.null captureMap = return tree
  | otherwise           = walk Set.empty tree
  where
    -- Injected BndS references an outer-scope variable that lives in the
    -- caller's language ('c'), not the callee's ('fc'); Express handles
    -- any cross-language transition at the callee.
    -- @lets@: the let-bound names in scope, which a call site passes as
    -- 'LetBndS'; any other captured name is a parameter here
    walk lets (AnnoS g c (AppS (AnnoS (Idx fi fT) fc (CallS v)) xs))
      | Just captured <- Map.lookup v captureMap
      , not (null captured) = do
          xs' <- mapM (walk lets) xs
          injected <- mapM (mkCapturedBnd lets c) captured
          let widenedT = widenFunType fT (map snd captured)
              headA = AnnoS (Idx fi widenedT) fc (CallS v)
          return $ AnnoS g c (AppS headA (injected ++ xs'))

    walk lets (AnnoS (Idx gi t) c (CallS v))
      | Just captured <- Map.lookup v captureMap
      , not (null captured) =
          etaExpandCallS (`Set.member` lets) gi t c v captured

    walk lets (AnnoS g c (LetS v e1 e2)) = do
      e1' <- walk lets e1
      e2' <- walk (Set.insert v lets) e2
      return (AnnoS g c (LetS v e1' e2'))
    walk lets (AnnoS g c (LamS vs body)) =
      AnnoS g c . LamS vs <$> walk (Set.difference lets (Set.fromList vs)) body
    walk lets (AnnoS g c e) = AnnoS g c <$> mapExprSM (walk lets) e

    mkCapturedBnd :: Set.Set EVar -> Indexed Lang -> (EVar, Type) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
    mkCapturedBnd lets c (name, t) = do
      gi <- MM.getCounter
      return $ AnnoS (Idx gi t) c (if Set.member name lets then LetBndS name else BndS name)

-- | Turn a bare @CallS v@ at value position into
--
-- >   \y1..ym. v X_1 .. X_k y1 .. ym
--
-- The outer AnnoS holds the caller-visible type (pre-lift signature); only
-- the inner @CallS@ carries the widened FunT for Express's arg-list sizing.
-- The outer index must be freshly allocated: Treeify writes @AnnoS gi gi@
-- at reference sites, so the CallS's own @gi@ is already claimed by the
-- extracted helper's manifold.
etaExpandCallS ::
  (EVar -> Bool) ->
  Int ->
  Type ->
  Indexed Lang ->
  EVar ->
  [(EVar, Type)] ->
  MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
etaExpandCallS isLet gi t c v captured = do
  let (visibleIns, visibleOut, wrapEffect) = peelFunT t
      arity = length visibleIns
  freshNames  <- replicateM arity freshLamVar
  freshBndGis <- replicateM arity MM.getCounter
  capturedGis <- replicateM (length captured) MM.getCounter
  callGi      <- MM.getCounter
  appGi       <- MM.getCounter
  -- the lambda stands where the call was, and carries that index's state
  lamGi       <- newIndex gi
  let widenedT = widenFunType t (map snd captured)
      forwardBnds =
        [ AnnoS (Idx bgi ty) c (BndS n)
        | (bgi, n, ty) <- zip3Same freshBndGis freshNames visibleIns
        ]
      capturedBnds =
        [ AnnoS (Idx cgi ty) c (if isLet n then LetBndS n else BndS n)
        | (cgi, (n, ty)) <- zipSame capturedGis captured
        ]
      callHead = AnnoS (Idx callGi widenedT) c (CallS v)
      appNode  = AnnoS (Idx appGi (wrapEffect visibleOut)) c
                       (AppS callHead (capturedBnds ++ forwardBnds))
  return $ AnnoS (Idx lamGi t) c (LamS freshNames appNode)
  where
    -- Peel every EffectT layer off @t@'s return, returning a reconstructor
    -- that re-attaches them so the inner AppS's carried type still reports
    -- the caller's effect stack.
    peelFunT (FunT ins out) = (ins, out, id)
    peelFunT (EffectT effs inner) =
      let (ins, out, wrap) = peelFunT inner
      in (ins, out, EffectT effs . wrap)
    peelFunT other = ([], other, id)

freshLamVar :: MorlocMonad EVar
freshLamVar = do
  i <- MM.getCounter
  return (EV (MT.pack ("$eta_" <> show i)))

-- | Does the tree contain a @CallS target@ anywhere?
-- | True if any 'CallS' back-edge in the tree names a variable satisfying @p@.
anyCallS :: (Foldable f) => (EVar -> Bool) -> AnnoS g f c -> Bool
anyCallS p = getAny . foldAnnoS check
  where
    check (AnnoS _ _ (CallS v)) = Any (p v)
    check _                     = Any False

anyIntrinsicS :: (Foldable f) => Intrinsic -> AnnoS g f c -> Bool
anyIntrinsicS intr = getAny . foldAnnoS check
  where
    check (AnnoS _ _ (IntrinsicS i _)) = Any (i == intr)
    check _                            = Any False

containsCallS :: (Foldable f) => EVar -> AnnoS g f c -> Bool
containsCallS target = anyCallS (== target)

-- | Rewrite every @CallS old@ target to @CallS new@.
renameCallS ::
  EVar -> EVar ->
  AnnoS (Indexed Type) One (Indexed Lang) ->
  AnnoS (Indexed Type) One (Indexed Lang)
renameCallS old new = go
  where
    go (AnnoS g c (CallS v)) | v == old = AnnoS g c (CallS new)
    go (AnnoS g c e)                    = AnnoS g c (mapExprS go e)

-- Check if this expression is a data structure that contains a function
-- value (a suspension among them). If so, the data structure is in the
-- same language as the parent, and so is each function value it holds
-- ('collapseElement'): a closure crosses a pool boundary as a value of its
-- home pool, and that pool is the one the container is built in.
isFunctionalData :: ExprS (Indexed Type) f a -> Bool
isFunctionalData (LstS xs) = any isFunctionalDataAnnoS xs
isFunctionalData (TupS xs) = any isFunctionalDataAnnoS xs
isFunctionalData (NamS (map snd -> xs)) = any isFunctionalDataAnnoS xs
isFunctionalData _ = False

isFunctionalDataAnnoS :: AnnoS (Indexed Type) f a -> Bool
isFunctionalDataAnnoS (AnnoS (Idx _ t) _ e) = isCallableType t || isFunctionalData e

-- | A function or a suspension.
isCallableType :: Type -> Bool
isCallableType (FunT _ _) = True
isCallableType (EffectT _ _) = True
isCallableType _ = False

holdsCallable :: Type -> Bool
holdsCallable t = containsFunT t || containsEffectT t
