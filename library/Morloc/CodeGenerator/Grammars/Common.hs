{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Grammars.Common
Description : Shared codegen utilities: manifold inversion, naming, pool doc merging
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Provides 'invertSerialManifold' (the preprocessing step that all translators
run), 'PoolDocs' (the accumulator for the lowering fold), naming convention
helpers, and the fold framework ('FoldRules', 'foldWithSerialManifoldM').
-}
module Morloc.CodeGenerator.Grammars.Common
  ( invertSerialManifold
  , capturesNothing
  , foldFnPositions
  , serialManifoldArgsBound
  , sealLoop
  , D (..)
  , renameNE
  , renameSE
  , renameNEWith
  , renameSEWith
  , nativeTrivialVar
  , serialTrivialVar
  , PoolDocs (..)
  , Chain (..)
  , ChainKind (..)
  , ChainDocs (..)
  , Guards (..)
  , mergePoolDocs
  , setPoolExpr
  , clearDerived

    -- * Naming conventions
  , svarNamer
  , nvarNamer
  , helperNamer
  , argNamer
  , manNamer
  , patternSetter
  , walkSelectorBrackets

    -- * Record collection/unification
  , recordsInType
  , poolPrivateNote
  , encodeModulePath
  , poolPrivateNoteName
  , typesDependenciesName
  , poolTypesWith
  , poolNativeTypes
  , intrinsicValueTypes
  , collectRecordsWhere
  , recursiveRecord
  , recordNameOf
  , refersTo
  , mergeVariantOccurrences
  , mergeEnumOccurrences
  , typeFileTree
  , fileTree
  , isIdentifier

    -- * Dispatch extraction
  , DispatchEntry (..)
  , extractLocalDispatch
  , extractRemoteDispatch
  , collectClosureManifolds
  , leafManifolds
  , collectSerializedClosures
  , collectPapplySites
  , StageEntry (..)
  , stageTableEntries
  , papplyHeadSigs
  , crossingClosures
  , serialClosuresOf
  , serialClosuresOutsideVariants
  , hasClosureOutsideNodes
  , hasClosure
  , convertingVariants
  , fieldConverts
  , closureSerialASTs
  , allSerialASTs
  , collectSerialObjects
  , serialObjectsOfAST
  , variantWireArms
  , computeClosureSchemas
  , closureSchemaTexts
  , orNativeType
  , collectLogLabels
  , collectManifoldIds
  , hasManifoldLabel
  , isForeignCalleeForm

    -- * Utilities
  , provideClosure
  , makeManifoldIndexer
  , renderPoolDocs
  , makeManifoldDebugInfoLookup
  , makeTraceLabelLookup
  ) where

import Morloc.Data.Zip (indexed, zipSame, zipWithSameM)
import Morloc.Frontend.Rename (displayName)
import qualified Control.Monad.State as CMS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.List.NonEmpty (NonEmpty)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Serial (Unpacked, closedLayer, containsFunF, generatedObject, isSerializable, serialAstToNativeType, serialAstToType, makeWireSerialAST, wireSchemaOf, unpackedAsTypeF, wireNodes)
import Morloc.Data.Doc
import Morloc.Data.Text (Text)
import qualified Morloc.Data.Text as MT
import Morloc.Monad (Identity, Index, newIndex, runIdentity, runIndexFrom)
import qualified Morloc.Monad as MM

-- Stores pieces of code made while building a pool
data PoolDocs = PoolDocs
  { poolCompleteManifolds :: [MDoc]
  -- ^ completely generated manifolds
  , poolExpr :: MDoc
  -- ^ the inplace expression
  , poolPriorLines :: [MDoc]
  -- ^ lines to precede the returned expression
  , poolPriorExprs :: [MDoc]
  -- ^ expressions that should precede this manifold, may include helper
  -- functions or imports
  , poolReturnFlag :: Bool
  -- ^ True when this pool's expression is at the manifold's return
  -- position. ReturnS_/ReturnN_ handlers set this rather than applying
  -- lcReturn directly, so that intermediate constructs (let-wrappers
  -- that rebind the body's expression to a temp) can still treat the
  -- expression as a value. lowerManifold applies lcReturn when the
  -- flag is set, right before passing the body to lcMakeFunction.

  , poolLent :: Maybe MDoc
  -- ^ The value lent or owned (OWN-8, OWN-10) that 'poolExpr' reads owned,
  -- for a read that holds it as it is
  , poolThunk :: Maybe (TypeF, [MDoc], MDoc)
  -- ^ The type, statements and result of the do-block thunk 'poolExpr' is,
  -- for a caller that builds the thunk with another capture
  , poolChain :: Maybe ChainDocs
  -- ^ The chain these docs were lowered from, of one short-circuit operator
  -- (EMIT-4) or of guards (EMIT-5), so that an enclosing chain of the same
  -- kind extends it rather than nesting it.
  }

-- | A chain of one short-circuit operator (EMIT-4): the operands of its
-- first run, then its rungs, each the statements of an operand and the run
-- of operands that follows them.
data Chain = Chain
  { chainAnd :: Bool
  , chainHead :: NonEmpty MDoc
  , chainRungs :: Seq.Seq ([MDoc], NonEmpty MDoc)
  }

-- | A chain of guards (EMIT-5): the first test with its arm, then rungs,
-- each the statements of a test, the test and its arm, and the arm taken
-- when no test holds.
data Guards = Guards
  { guardsFirst :: (MDoc, NativeExpr, PoolDocs)
  , guardsRungs :: Seq.Seq ([MDoc], MDoc, NativeExpr, PoolDocs)
  , guardsElse :: (NativeExpr, PoolDocs)
  }

data ChainKind = ShortChain Chain | GuardChain Guards

-- | A chain and how its docs hold it. 'cdPre' are the statements before
-- the chain, 'cdPreBound' the lets among them that the rest of the chain
-- is in the scope of, 'cdRungNames' the locals its rungs read and
-- 'cdNames' the locals it reads anywhere. Docs whose expression or prior
-- lines differ from 'cdExpr', 'cdLineCount' and 'cdPre' have been changed
-- since, and are an ordinary operand.
data ChainDocs = ChainDocs
  { cdChain :: ChainKind
  , cdPre :: [MDoc]
  , cdPreBound :: Set.Set Int
  , cdRungNames :: Set.Set Int
  , cdNames :: Set.Set Int
  , cdExpr :: Text
  , cdLineCount :: Int
  }

instance Defaultable PoolDocs where
  defaultValue =
    PoolDocs
      { poolCompleteManifolds = []
      , poolExpr = ""
      , poolPriorLines = []
      , poolPriorExprs = []
      , poolReturnFlag = False
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }

-- | Docs with another expression: what was derived from the old one is
-- dropped.
setPoolExpr :: MDoc -> PoolDocs -> PoolDocs
setPoolExpr x d = (clearDerived d) {poolExpr = x}

-- | Docs without the fields derived from their expression ('poolLent',
-- 'poolThunk'), for an update that replaces it.
clearDerived :: PoolDocs -> PoolDocs
clearDerived d = d {poolLent = Nothing, poolThunk = Nothing}

{- | Merge a series of pools, keeping prior lines, expression and manifolds, but
merging bodies with a function. For example, merge all elements in a list and
process the poolExpr variables into list syntax in the given language.
-}
mergePoolDocs :: ([MDoc] -> MDoc) -> [PoolDocs] -> PoolDocs
mergePoolDocs f ms =
  PoolDocs
    { poolCompleteManifolds = concatMap poolCompleteManifolds ms
    , poolExpr = f (map poolExpr ms)
    , poolPriorLines = concatMap poolPriorLines ms
    , poolPriorExprs = concatMap poolPriorExprs ms
    , poolReturnFlag = any poolReturnFlag ms
    , poolLent = Nothing
    , poolThunk = Nothing
    , poolChain = Nothing
    }

-- | Split a call's arguments into successive call groups according to the
-- source's `rsize` directive. Each value is the size of one leading group; the
-- final group is whatever remains, so it is never written.
--
-- Total by construction: a group size that cannot be honoured leaves the
-- remaining arguments in one final group rather than failing. The real
-- rejection is 'checkRsizeArity', which runs in the monad where a legible
-- error can be raised; this function is the pure renderer and must not be the
-- thing that decides a program is invalid.
provideClosure :: Source -> [a] -> [[a]]
provideClosure src args0 = f (srcRsize src) args0
  where
    f [] args = [args]
    f (n : ns) args
      | n < length args = take n args : f ns (drop n args)
      | otherwise = [args]

-- | The names of the locals generated code declares, each under the
-- language's reserved prefix (its manifold prefix), so that no sourced
-- function can share one; a manifold is the prefix and a number, a local
-- the prefix and a letter.
svarNamer :: MT.Text -> Int -> MDoc
svarNamer p i = pretty p <> "s" <> viaShow i

nvarNamer :: MT.Text -> Int -> MDoc
nvarNamer p i = pretty p <> "n" <> viaShow i

helperNamer :: MT.Text -> Int -> MDoc
helperNamer p i = pretty p <> "helper" <> viaShow i

argNamer :: (HasTypeM t) => MT.Text -> Arg t -> MDoc
argNamer p (Arg i (typeMof -> Native _)) = nvarNamer p i
argNamer p (Arg i (typeMof -> Function _ _)) = nvarNamer p i
argNamer p (Arg i _) = svarNamer p i

-- create a name for a manifold based on a unique id
manNamer :: Int -> MDoc
manNamer i = "m" <> viaShow i

renderPoolDocs :: PoolDocs -> MDoc
renderPoolDocs e = vsep . punctuate line $ poolPriorExprs e <> poolCompleteManifolds e

-- The surround rules control the setting of manifold ids across the recursion
makeManifoldIndexer :: (Monad m) => m Int -> (Int -> m ()) -> SurroundManifoldM m sm nm se ne sr nr
makeManifoldIndexer getId putId =
  defaultValue
    { surroundSerialManifoldM = surroundSM
    , surroundNativeManifoldM = surroundNM
    }
  where
    -- \| Run a computation in a child manifold, manage manifold indices
    descend childManifoldIndex x f = do
      originalManifoldIndex <- getId
      putId childManifoldIndex
      x' <- f x
      putId originalManifoldIndex
      return x'

    surroundSM f sm@(SerialManifold i _ _ _ _) = descend i sm f

    surroundNM f nm@(NativeManifold i _ _ _) = descend i nm f

patternSetter ::
  (TypeF -> [MDoc] -> MDoc) -> -- make a tuple from a type and list of elements
  (TypeF -> [((Key, TypeF), MDoc)] -> MDoc) -> -- make a record from a type and its fields with their elements
  (TypeF -> MDoc -> Int -> MDoc) -> -- access an element in a tuple
  (TypeF -> MDoc -> Text -> MDoc) -> -- access an element in a record
  (TypeF -> Text -> MDoc -> MDoc) -> -- store a CHANGED value in a record's field
  (TypeF -> MDoc -> [Either Int Text] -> MDoc -> MDoc) -> -- keep an UNCHANGED element, given its aggregate's type and expression, its path from the receiver, and its accessor
  MDoc -> -- initial data variable name
  TypeF -> -- data type
  Selector -> -- selection pattern
  [MDoc] -> -- ordered arguments substituted at set sites
  MDoc -- the returned data structure with a new spine that reuses unchanged fields
patternSetter makeTuple makeRecord accessTuple accessRecord store keep dat0 t0 s0 args0 =
  setter [] dat0 t0 (zipSame (ungroup s0) args0)
  where
    -- A value belongs to the field the author named it at, not to the next
    -- declared field that happens to be mentioned. 'ungroup' enumerates the
    -- selector's leaf paths in written order, which is the order the
    -- desugarer concatenated the values in, so zipping the two pairs each
    -- value with its own path once and for all. The rebuild still walks the
    -- DECLARED fields, because a record literal is positional in at least one
    -- member; what changed is that a field now looks up its value instead of
    -- consuming whatever is next.
    --
    -- Carrying paths rather than a shrinking argument list also settles the
    -- case of two sets under one field: `.home.altitude` and `.home.latitude`
    -- reach `home` as two paths and both survive the descent, where matching
    -- the field name against one selector entry could only ever honour the
    -- first of them.
    setter :: [Either Int Text] -> MDoc -> TypeF -> [([Either Int Text], MDoc)] -> MDoc
    setter at dat1 t1 ps = case [v | ([], v) <- ps] of
      -- A path with no steps left names this node itself, so the node is
      -- replaced outright. Written twice, the later write wins, which is what
      -- the type checker and the nexus evaluator both already do.
      (_ : _) -> last [v | ([], v) <- ps]
      [] -> case t1 of
        (AppF _ ts1) ->
          makeTuple t1
            [ rebuild t1 dat1 (at <> [Left i]) (accessTuple t1 dat1 i) t id (into (Left i) ps)
            | (i, t) <- indexed (tyArgs ts1)
            ]
        (NamF _ _ _ rs1) ->
          makeRecord t1
            [ (r, rebuild t1 dat1 (at <> [Right k]) (accessRecord t1 dat1 k) t (store t1 k) (into (Right k) ps))
            | r@(Key k, t) <- rs1
            ]
        -- Every path was checked against the receiver's type when the setter
        -- was typed, so a step into something with no fields means an
        -- upstream invariant was violated rather than a user error.
        _ -> error "patternSetter: a set path descends into a type with no fields"

    -- A field nobody wrote to keeps its value; one that was written is rebuilt
    -- from the paths that reach it.
    rebuild t1 dat1 at dat _ _ [] = keep t1 dat1 at dat
    rebuild _ _ at dat t put ps = put (setter at dat t ps)

    into :: Either Int Text -> [([Either Int Text], MDoc)] -> [([Either Int Text], MDoc)]
    into k ps = [(rest, v) | (step : rest, v) <- ps, step == k]

-- | Walk a 'Selector' that may contain bracket steps, emitting per-language
-- source for each step and threading the bracket runtime args in DFS order.
-- Returns the produced expression and the unconsumed bracket args. The five
-- renderers supply the only per-language differences (field/index access,
-- bracket index/slice receiver form, and the multi-sibling group wrapper); the
-- traversal and arg-threading are shared. Used by both the C++ and Rust
-- getter-chain lowering.
walkSelectorBrackets ::
  (r -> Text -> r) ->        -- record key step: receiver -> key -> receiver
  (r -> Int -> r) ->         -- tuple index step: receiver -> index -> receiver
  (b -> r -> r) ->           -- bracket index: index-arg -> receiver -> expr
  (b -> b -> b -> r -> r) -> -- bracket slice: start stop step receiver -> expr
  ([r] -> r) ->              -- multi-sibling group: results -> expr
  r -> [b] -> Selector -> (r, [b])
walkSelectorBrackets keyStep idxStep bracketIndex bracketSlice groupStep = go
  where
    go rcv brs SelectorEnd = (rcv, brs)
    go rcv brs (SelectorKey (k, sub) []) = go (keyStep rcv k) brs sub
    go rcv brs (SelectorIdx (i, sub) []) = go (idxStep rcv i) brs sub
    go rcv (idx : rest) (SelectorBracketIndex sub) = go (bracketIndex idx rcv) rest sub
    go _ [] (SelectorBracketIndex _) =
      error "walkSelectorBrackets: ran out of bracket runtime args for a bracket-index step"
    go rcv (start : stop : step : rest) SelectorBracketSlice =
      (bracketSlice start stop step rcv, rest)
    go _ _ SelectorBracketSlice =
      error "walkSelectorBrackets: ran out of bracket runtime args for a bracket-slice step"
    go rcv brs (SelectorKey hd others) =
      groupWalk [\b -> go (keyStep rcv k) b sub | (k, sub) <- hd : others] brs
    go rcv brs (SelectorIdx hd others) =
      groupWalk [\b -> go (idxStep rcv i) b sub | (i, sub) <- hd : others] brs

    -- A multi-sibling group: each sibling walks from the shared receiver,
    -- threading the bracket args left-to-right through the siblings in order,
    -- then wrap the results.
    groupWalk steps brs =
      let (results, finalBrs) =
            foldl (\(acc, b) step -> let (out, b') = step b in (acc ++ [out], b')) ([], brs) steps
       in (groupStep results, finalBrs)

-- Represents the dependency of a on previously bound expressions
data D a = D a [(Int, Either SerialExpr NativeExpr)]

instance Functor D where
  fmap f (D a ds) = D (f a) ds

-- | The dependencies of the parts of one expression, in the order they
-- run. Pure work runs in any order (EVAL-2); a part that keeps a local runs
-- after the parts that keep none, so a read of the local, or of a local
-- referring into it, comes first and the keeping read may move it (OWN-2).
-- A part bound across languages, or one that forces a suspension, leaves the
-- order as the parts give it. The head of a dependency list runs last.
orderedDeps :: [D (Maybe NativeExpr)] -> [(Int, Either SerialExpr NativeExpr)]
orderedDeps parts
  | any (any isSerial . getDeps) parts || any rkForces sums = concatMap getDeps parts
  | otherwise = concatMap getDeps (keepers <> rest)
  where
    isSerial (_, Left _) = True
    isSerial _ = False
    summary (D e ds) = foldMap readsKeeps (maybe id (:) e [ne | (_, Right ne) <- ds])
    sums = map summary parts
    tagged = zipSame parts sums
    flags = [not (Set.null (rkKeeps r)) | r <- sums]
    keepers = [p | ((p, _), True) <- zipSame tagged flags]
    rest = [p | ((p, _), False) <- zipSame tagged flags]

argExpr :: NativeArg -> Maybe NativeExpr
argExpr (NativeArgExpr e) = Just e
argExpr _ = Nothing

-- | The locals an expression may keep -- one named as an element of a value
-- it builds, an argument of a call that is not sourced, a conditional's
-- result, or a capture -- and the local it is, if it is one.
data ReadsKeeps = ReadsKeeps {rkKeeps :: Set.Set Int, rkVar :: Maybe Int, rkForces :: Bool}

instance Semigroup ReadsKeeps where
  ReadsKeeps a _ f <> ReadsKeeps b _ g = ReadsKeeps (a <> b) Nothing (f || g)

instance Monoid ReadsKeeps where
  mempty = ReadsKeeps Set.empty Nothing False

readsKeeps :: NativeExpr -> ReadsKeeps
readsKeeps = runIdentity . foldNativeExprM ops
  where
    ops =
      FoldManifoldM
        { opSerialManifoldM = \(SerialManifold_ _ _ form _ _) -> return (captures form)
        , opNativeManifoldM = \(NativeManifold_ _ _ _ form _) -> return (captures form)
        , opSerialExprM = \node -> return (foldlSE (<>) mempty node)
        , opNativeExprM = \node -> return $ case node of
            LetVarN_ _ i _ _ -> ReadsKeeps Set.empty (Just i) False
            BndVarN_ _ i _ _ -> ReadsKeeps Set.empty (Just i) False
            EvalN_ _ x -> x {rkForces = True}
            AppExeN_ _ (SrcCallP _ _) xs -> mconcat xs
            ListN_ _ _ xs -> held xs
            TupleN_ _ xs -> held xs
            RecordN_ _ _ _ kvs -> held (map snd kvs)
            VariantN_ _ _ _ xs -> held xs
            AppExeN_ _ _ xs -> held xs
            IfN_ _ _ c a b -> c <> held [a, b]
            NativeLetN_ _ _ a b -> (a <> b) {rkVar = rkVar b}
            CoerceN_ _ _ x -> x
            DebugWrapN_ _ _ _ x -> x
            _ -> foldlNE (<>) mempty node
        , opSerialArgM = \node -> return (foldlSA (<>) mempty node)
        , opNativeArgM = \node -> return $ case node of
            NativeArgExpr_ ne -> ne
            NativeArgManifold_ nm -> nm
        }
    held xs = let r = mconcat xs in r {rkKeeps = rkKeeps r <> Set.fromList [i | Just i <- map rkVar xs]}
    captures form = let cs = Set.fromList [i | Arg i _ <- manifoldContext form] in ReadsKeeps cs Nothing False

unD :: D a -> a
unD (D a _) = a

getDeps :: D a -> [(Int, Either SerialExpr NativeExpr)]
getDeps (D _ d) = d

-- | Seal a loop body: every leaf's work stays inside the iteration. The
-- native lets a continue's values or a base's value depend on become loop
-- lets in front of the leaf, in the order they run (each value in turn, a
-- value's own lets in dependency order), so each is a step of its own
-- (OWN-2); a let two values share is bound once. A leaf that depends on a
-- serial let, or whose lets bind one index to two right-hand sides, keeps
-- its lets inside its values.
sealLoop :: (Dependable b) => LoopBody (D NativeExpr) (D SerialExpr) (D b) -> LoopBody NativeExpr SerialExpr b
sealLoop body = case body of
  LoopIf g t e -> LoopIf (weave g) (sealLoop t) (sealLoop e)
  LoopNLetB i bd r k -> LoopNLetB i bd (weave r) (sealLoop k)
  LoopSLet i r k -> LoopSLet i (weave r) (sealLoop k)
  LoopContinue ds -> floated (concatMap (reverse . getDeps . snd) ds) (LoopContinue (map (fmap unD) ds)) (LoopContinue (map (fmap weave) ds))
  LoopBase d -> floated (reverse (getDeps d)) (LoopBase (unD d)) (LoopBase (weave d))
  where
    floated deps leaf fallback = case mapM native deps of
      Just lets
        | null (duplicates (map fst once)) -> foldr (\(i, ne) k -> loopNLet i ne k) leaf once
        where
          once = nubOrdOn (\(i, ne) -> (i, show ne)) lets
      _ -> fallback
    native (i, Right ne) = Just (i, ne)
    native (_, Left _) = Nothing

-- | The arguments of a fold intrinsic that are its step and combine, each
-- with the parameters the fold hands it as values it owns (COPY-7).
foldFnPositions :: Intrinsic -> [(Int, [Int])]
foldFnPositions intr
  | intr `elem` [IntrFold, IntrFoldFile] = [(1, [0]), (2, [0, 1])]
  | intr == IntrFoldPut = [(0, [0])]
  | otherwise = []

-- | A function value's manifold that takes no context.
capturesNothing :: ManifoldForm c b -> Bool
capturesNothing ManifoldPass {} = True
capturesNothing (ManifoldPart [] _) = True
capturesNothing _ = False

class Dependable a where
  weave :: D a -> a
  atomize :: a -> [(Int, Either SerialExpr NativeExpr)] -> Index (D a)
  isAtomic :: a -> Bool

instance Dependable NativeExpr where
  weave (D x ((i, Left se) : deps)) = weave $ D (SerialLetN i se x) deps
  weave (D x ((i, Right ne) : deps)) = weave $ D (nativeLetN i ne x) deps
  weave (D x []) = x

  atomize e deps
    | isAtomic e = return $ D e deps
    | otherwise = do
        i <- newIndex
        return $ D (letVarN (typeFof e) i KeptRead) ((i, Right e) : deps)

  isAtomic (AppExeN _ _ _) = False
  isAtomic (PatN _ _) = False
  isAtomic ManN {} = False
  isAtomic SerialLetN {} = False
  isAtomic NativeLetN {} = False
  isAtomic ListN {} = False
  isAtomic TupleN {} = False
  isAtomic RecordN {} = False
  isAtomic IfN {} = False
  isAtomic _ = True

instance Dependable SerialExpr where
  weave (D x ((i, Left se) : deps)) = weave $ D (SerialLetS i se x) deps
  weave (D x ((i, Right ne) : deps)) = weave $ D (nativeLetS i ne x) deps
  weave (D x []) = x

  atomize e deps
    | isAtomic e = return $ D e deps
    | otherwise = do
        i <- newIndex
        t <- case typeMof e of
          Passthrough -> return Nothing
          (Serial ft) -> return $ Just ft
          _ -> return Nothing
        -- _ -> error "This type must be serialized"
        return $ D (LetVarS t i) ((i, Left e) : deps)

  isAtomic (LetVarS _ _) = True
  isAtomic (BndVarS _ _) = True
  isAtomic (ReturnS _) = True
  isAtomic (SerializeS _ _) = True
  isAtomic _ = False

-- ---------------------------------------------------------------------------
-- Variable index substitution [old/new]
--
-- When a let-binding has a trivial RHS (just a variable reference), we
-- eliminate it by substituting the bound index throughout the body and
-- remaining deps.  Since variable indices appear in many AST positions
-- (variable refs, binding sites, manifold parameter forms, pool call
-- descriptors, LocalCallP executable refs), the substitution must
-- reach all of them.
-- ---------------------------------------------------------------------------

-- | Detect a trivial native variable reference.
nativeTrivialVar :: NativeExpr -> Maybe Int
nativeTrivialVar (LetVarN _ j _) = Just j
nativeTrivialVar (BndVarN _ j _) = Just j
nativeTrivialVar _ = Nothing

-- | Detect a trivial serial variable reference.
serialTrivialVar :: SerialExpr -> Maybe Int
serialTrivialVar (LetVarS _ j) = Just j
serialTrivialVar (BndVarS _ j) = Just j
serialTrivialVar _ = Nothing

-- | Substitute variable index [old/new] throughout a NativeExpr.
renameNE :: Int -> Int -> NativeExpr -> NativeExpr
renameNE = renameNEWith False

-- | Substitute variable index [old/new] throughout a SerialExpr.
renameSE :: Int -> Int -> SerialExpr -> SerialExpr
renameSE = renameSEWith False

-- | The substitution; with 'True', a manifold whose caller variables become
-- one takes that variable once ('renameFormWith').
renameNEWith :: Bool -> Int -> Int -> NativeExpr -> NativeExpr
renameNEWith merged old new = go where
  se = renameSEWith merged old new
  nm' = renameNMWith merged old new
  ri i = if i == old then new else i
  go (ManN nm) = ManN (nm' nm)
  go (AppExeN t exe args) = AppExeN t (renameExe old new exe) (map goA args)
  go (PatN t app) = PatN t (fmap goA app)
  go (ReturnN ne) = ReturnN (go ne)
  go (SerialLetN i s ne) = SerialLetN (ri i) (se s) (go ne)
  go (NativeLetBN i bd ne1 ne2) = NativeLetBN (ri i) bd (go ne1) (go ne2)
  go (LetVarON t i r o) = LetVarON t (ri i) r o
  go (BndVarON t i r o) = BndVarON t (ri i) r o
  go (DeserializeN t s x) = DeserializeN t s (se x)
  go (ExeN t exe) = ExeN t (renameExe old new exe)
  go (ListN v t nes) = ListN v t (map go nes)
  go (TupleN v xs) = TupleN v (map go xs)
  go (RecordN o v ps rs) = RecordN o v ps (map (second go) rs)
  go e@(LogN _ _) = e
  go e@(RealN _ _) = e
  go e@(IntN _ _) = e
  go e@(StrN _ _) = e
  go e@(EnumN _ _ _) = e
  go (VariantN t n i xs) = VariantN t n i (map go xs)
  go e@(NullN _) = e
  go (DoBlockN t ne) = DoBlockN t (go ne)
  go (EvalN t ne) = EvalN t (go ne)
  go (DebugWrapN t m args ne) = DebugWrapN t m [(Arg (ri i) at, sa) | (Arg i at, sa) <- args] (go ne)
  go (CoerceN c t ne) = CoerceN c t (go ne)
  go (IfNC t cm c th el) = IfNC t cm (go c) (go th) (go el)
  go (IntrinsicN t intr msch nes) = IntrinsicN t intr msch (map go nes)
  go (MapOptionalN t wt src ne) = MapOptionalN t wt src (go ne)
  go (WireToNativeN t s intr sch nes) = WireToNativeN t s intr sch (map go nes)
  go (NativeToWireN t s ne) = NativeToWireN t s (go ne)
  go (LoopNS t sl starts body) = LoopNS t sl (map (\(i, e) -> (ri i, go e)) starts) (trimap go se go body)
  goA (NativeArgManifold nm) = NativeArgManifold (nm' nm)
  goA (NativeArgExpr ne) = NativeArgExpr (go ne)

renameSEWith :: Bool -> Int -> Int -> SerialExpr -> SerialExpr
renameSEWith merged old new = go where
  ne' = renameNEWith merged old new
  sm' = renameSMWith merged old new
  ri i = if i == old then new else i
  go (ManS sm) = ManS (sm' sm)
  go (AppPoolS t p args) = AppPoolS t (renamePoolCall old new p) (map goA args)
  go (AppRecS t m es) = AppRecS t m (map go es)
  go (AppForeignRecS t m s es) = AppForeignRecS t m s (map go es)
  go (CacheBodyS t resSa lbl m args body) = CacheBodyS t resSa lbl m (map raPair args) (go body)
  go (DebugWrapS t m args body) = DebugWrapS t m (map raPair args) (go body)
  go (ReturnS se) = ReturnS (go se)
  go (SerialLetS i se1 se2) = SerialLetS (ri i) (go se1) (go se2)
  go (NativeLetBS i bd ne se) = NativeLetBS (ri i) bd (ne' ne) (go se)
  go (LetVarS mt i) = LetVarS mt (ri i)
  go (BndVarS mt i) = BndVarS mt (ri i)
  go (SerializeS s ne) = SerializeS s (ne' ne)
  go (LoopS t ids body) = LoopS t (map ri ids) (trimap ne' go go body)
  goA (SerialArgManifold sm) = SerialArgManifold (sm' sm)
  goA (SerialArgExpr se) = SerialArgExpr (go se)
  raPair (Arg i t, sa) = (Arg (ri i) t, sa)

renameNMWith :: Bool -> Int -> Int -> NativeManifold -> NativeManifold
renameNMWith merged old new (NativeManifoldM m lang md form body) =
  NativeManifoldM m lang md (renameFormWith merged old new form) (renameNEWith merged old new body)

renameSMWith :: Bool -> Int -> Int -> SerialManifold -> SerialManifold
renameSMWith merged old new (SerialManifold m lang form hf body) =
  SerialManifold m lang (renameFormWith merged old new form) hf (renameSEWith merged old new body)

-- | Rename one variable in a manifold's form. With 'True', caller variables
-- (a full form's arguments, a partial form's context) that become one are
-- passed once, in both the forms either had: they are passed by id, so the
-- callers follow. Bound and passed parameters are positional and fixed by
-- the function's type, so they are left for 'checkDistinctParameters'.
renameFormWith :: Bool -> Int -> Int -> ManifoldForm (Or a b) c -> ManifoldForm (Or a b) c
renameFormWith merged old new form = case form of
  ManifoldPass args -> ManifoldPass (map ra args)
  ManifoldFull args -> ManifoldFull (callers (map ra args))
  ManifoldPart ctx bnd -> ManifoldPart (callers (map ra ctx)) (map ra bnd)
  where
    ra (Arg i t) = Arg (if i == old then new else i) t
    callers args
      | merged = [Arg i (foldr1 mergeOr [t | Arg j t <- args, j == i]) | i <- nubOrd [i | Arg i _ <- args]]
      | otherwise = args
    mergeOr (LR a b) _ = LR a b
    mergeOr _ (LR a b) = LR a b
    mergeOr (L a) (R b) = LR a b
    mergeOr (R b) (L a) = LR a b
    mergeOr x _ = x

renamePoolCall :: Int -> Int -> PoolCall -> PoolCall
renamePoolCall old new (PoolCall mid sock rform args) =
  PoolCall mid sock rform (map ra args)
  where
    ra (Arg i t) = Arg (if i == old then new else i) t

renameExe :: Int -> Int -> ExecutableExpressionPool -> ExecutableExpressionPool
renameExe old new (LocalCallP i) = LocalCallP (if i == old then new else i)
renameExe old new (PapplyP i) = PapplyP (if i == old then new else i)
renameExe _ _ other = other

renameDeps :: Int -> Int -> [(Int, Either SerialExpr NativeExpr)]
           -> [(Int, Either SerialExpr NativeExpr)]
renameDeps old new = map f where
  ri i = if i == old then new else i
  f (i, Left se) = (ri i, Left (renameSEWith True old new se))
  f (i, Right ne) = (ri i, Right (renameNEWith True old new ne))

-- | Tag every serial variable that names one of its manifold's arguments as
-- 'BndVarS'. A foreign call's body, and a trivial let renamed to an
-- argument, refer to the argument as a 'LetVarS'; translators key on
-- 'BndVarS' to copy an argument packet that is returned (see 'lcDupPacket').
-- A serial let ('SerialLetS', 'SerialLetN', 'LoopSLet') of the same index
-- hides the argument in its body.
serialManifoldArgsBound :: SerialManifold -> SerialManifold
serialManifoldArgsBound (SerialManifold m lang form headForm body) =
  SerialManifold m lang form headForm (argsBoundS (formArgSet form) body)

nativeManifoldArgsBound :: NativeManifold -> NativeManifold
nativeManifoldArgsBound (NativeManifoldM m lang md form body) =
  NativeManifoldM m lang md form (argsBoundN (formArgSet form) body)

formArgSet :: ManifoldForm a b -> Set.Set Int
formArgSet = Set.fromList . abilist const const

argsBoundS :: Set.Set Int -> SerialExpr -> SerialExpr
argsBoundS a e0 = case e0 of
  ManS sm -> ManS (serialManifoldArgsBound sm)
  AppPoolS t p sargs -> AppPoolS t p (map argS sargs)
  AppRecS t m es -> AppRecS t m (map (argsBoundS a) es)
  AppForeignRecS t m sock es -> AppForeignRecS t m sock (map (argsBoundS a) es)
  CacheBodyS t resSa lbl m cargs body -> CacheBodyS t resSa lbl m cargs (argsBoundS a body)
  DebugWrapS t m cargs body -> DebugWrapS t m cargs (argsBoundS a body)
  ReturnS e -> ReturnS (argsBoundS a e)
  SerialLetS i e1 e2 -> SerialLetS i (argsBoundS a e1) (argsBoundS (Set.delete i a) e2)
  NativeLetBS i bd ne e -> NativeLetBS i bd (argsBoundN a ne) (argsBoundS a e)
  LetVarS t i
    | Set.member i a -> BndVarS t i
    | otherwise -> e0
  BndVarS _ _ -> e0
  SerializeS sa ne -> SerializeS sa (argsBoundN a ne)
  LoopS t ids body -> LoopS t ids (argsBoundLoop a argsBoundS body)
  where
    argS (SerialArgManifold sm) = SerialArgManifold (serialManifoldArgsBound sm)
    argS (SerialArgExpr e) = SerialArgExpr (argsBoundS a e)

argsBoundN :: Set.Set Int -> NativeExpr -> NativeExpr
argsBoundN a e0 = case e0 of
  AppExeN t exe xs -> AppExeN t exe (map argN xs)
  PatN t app -> PatN t (fmap argN app)
  ManN nm -> ManN (nativeManifoldArgsBound nm)
  ReturnN e -> ReturnN (go e)
  SerialLetN i se e -> SerialLetN i (argsBoundS a se) (argsBoundN (Set.delete i a) e)
  NativeLetBN i bd e1 e2 -> NativeLetBN i bd (go e1) (go e2)
  LetVarN {} -> e0
  BndVarN {} -> e0
  DeserializeN t sa se -> DeserializeN t sa (argsBoundS a se)
  ExeN {} -> e0
  ListN v t es -> ListN v t (map go es)
  TupleN v es -> TupleN v (map go es)
  RecordN o v ps rs -> RecordN o v ps (map (second go) rs)
  LogN {} -> e0
  RealN {} -> e0
  IntN {} -> e0
  StrN {} -> e0
  EnumN {} -> e0
  VariantN t n i es -> VariantN t n i (map go es)
  NullN {} -> e0
  DoBlockN t e -> DoBlockN t (go e)
  EvalN t e -> EvalN t (go e)
  DebugWrapN t m cargs e -> DebugWrapN t m cargs (go e)
  CoerceN c t e -> CoerceN c t (go e)
  IfNC t cm c x y -> IfNC t cm (go c) (go x) (go y)
  IntrinsicN t intr msch es -> IntrinsicN t intr msch (map go es)
  MapOptionalN t wt src e -> MapOptionalN t wt src (go e)
  WireToNativeN t s intr sch es -> WireToNativeN t s intr sch (map go es)
  NativeToWireN t s e -> NativeToWireN t s (go e)
  LoopNS t sl starts body -> LoopNS t sl (map (second go) starts) (argsBoundLoop a argsBoundN body)
  where
    go = argsBoundN a
    argN (NativeArgManifold nm) = NativeArgManifold (nativeManifoldArgsBound nm)
    argN (NativeArgExpr e) = NativeArgExpr (go e)

-- | How a variable is bound where a wrap names it: as a packet, as a native
-- value, or both (a context argument passed in both forms).
data Bound = BoundSerial | BoundNative | BoundBoth

-- | Give each argument a debug or cache wrap names the form it is bound in
-- at the wrap. A wrap is lowered where its manifold's body ends up, and a
-- manifold written in place in its caller's body names variables the
-- caller bound, in the caller's forms. A debug argument bound nowhere in
-- reach, or holding a function, which has no wire form, is left out of the
-- dump.
wrapArgForms :: SerialManifold -> SerialManifold
wrapArgForms = goSM Map.empty
  where
    goSM env (SerialManifold m lang form hf body) =
      SerialManifold m lang form hf (goS (formEnv bindSerial form env) body)
    goNM env (NativeManifoldM m lang md form body) =
      NativeManifoldM m lang md form (goN (formEnv (const BoundNative) form env) body)

    formEnv :: (b -> Bound) -> ManifoldForm (Or TypeS TypeF) b -> Map.Map Int Bound -> Map.Map Int Bound
    formEnv bound form env =
      Map.union (Map.fromList (abilist (\i c -> (i, ctx c)) (\i b -> (i, bound b)) form)) env
    ctx (L _) = BoundSerial
    ctx (R _) = BoundNative
    ctx (LR _ _) = BoundBoth
    bindSerial _ = BoundSerial

    goS env e0 = case e0 of
      ManS sm -> ManS (goSM env sm)
      AppPoolS t p sargs -> AppPoolS t p (map (argS env) sargs)
      AppRecS t m es -> AppRecS t m (map (goS env) es)
      AppForeignRecS t m sock es -> AppForeignRecS t m sock (map (goS env) es)
      CacheBodyS t resSa lbl m cargs body -> CacheBodyS t resSa lbl m (map (cacheArg env) cargs) (goS env body)
      DebugWrapS t m cargs body -> DebugWrapS t m (mapMaybe (debugArg env) cargs) (goS env body)
      ReturnS e -> ReturnS (goS env e)
      SerialLetS i e1 e2 -> SerialLetS i (goS env e1) (goS (Map.insert i BoundSerial env) e2)
      NativeLetBS i bd ne e -> NativeLetBS i bd (goN env ne) (goS (Map.insert i BoundNative env) e)
      LetVarS {} -> e0
      BndVarS {} -> e0
      SerializeS sa ne -> SerializeS sa (goN env ne)
      LoopS t ids body -> LoopS t ids (goLoop (natives ids env) goS body)

    goN env e0 = case e0 of
      AppExeN t exe xs -> AppExeN t exe (map (argN env) xs)
      PatN t app -> PatN t (fmap (argN env) app)
      ManN nm -> ManN (goNM env nm)
      ReturnN e -> ReturnN (goN env e)
      SerialLetN i se e -> SerialLetN i (goS env se) (goN (Map.insert i BoundSerial env) e)
      NativeLetBN i bd e1 e2 -> NativeLetBN i bd (goN env e1) (goN (Map.insert i BoundNative env) e2)
      DeserializeN t sa se -> DeserializeN t sa (goS env se)
      ListN v t es -> ListN v t (map (goN env) es)
      TupleN v es -> TupleN v (map (goN env) es)
      RecordN o v ps rs -> RecordN o v ps (map (second (goN env)) rs)
      VariantN t n i es -> VariantN t n i (map (goN env) es)
      DoBlockN t e -> DoBlockN t (goN env e)
      EvalN t e -> EvalN t (goN env e)
      DebugWrapN t m cargs e -> DebugWrapN t m (mapMaybe (debugArg env) cargs) (goN env e)
      CoerceN c t e -> CoerceN c t (goN env e)
      IfNC t cm c x y -> IfNC t cm (goN env c) (goN env x) (goN env y)
      IntrinsicN t intr msch es -> IntrinsicN t intr msch (map (goN env) es)
      MapOptionalN t wt src e -> MapOptionalN t wt src (goN env e)
      WireToNativeN t s intr sch es -> WireToNativeN t s intr sch (map (goN env) es)
      NativeToWireN t s e -> NativeToWireN t s (goN env e)
      LoopNS t sl starts body -> LoopNS t sl (map (second (goN env)) starts) (goLoop (natives (map fst starts) env) goN body)
      _ -> e0

    goLoop :: Map.Map Int Bound -> (Map.Map Int Bound -> b -> b) -> LoopBody NativeExpr SerialExpr b -> LoopBody NativeExpr SerialExpr b
    goLoop env base body = case body of
      LoopIf c x y -> LoopIf (goN env c) (goLoop env base x) (goLoop env base y)
      LoopNLetB i bd ne rest -> LoopNLetB i bd (goN env ne) (goLoop (Map.insert i BoundNative env) base rest)
      LoopSLet i se rest -> LoopSLet i (goS env se) (goLoop (Map.insert i BoundSerial env) base rest)
      LoopBase x -> LoopBase (base env x)
      LoopContinue nes -> LoopContinue (map (fmap (goN env)) nes)

    natives ids env = foldr (\i -> Map.insert i BoundNative) env ids

    argS env (SerialArgManifold sm) = SerialArgManifold (goSM env sm)
    argS env (SerialArgExpr e) = SerialArgExpr (goS env e)
    argN env (NativeArgManifold nm) = NativeArgManifold (goNM env nm)
    argN env (NativeArgExpr e) = NativeArgExpr (goN env e)

    -- the argument in the form it is bound in, where it is bound
    rebind env (Arg i tm, sa) = case (Map.lookup i env, tm) of
      (Just BoundNative, Serial tf) -> Just (Arg i (Native tf), sa)
      (Just BoundSerial, Native tf) -> Just (Arg i (Serial tf), sa)
      (Just _, _) -> Just (Arg i tm, sa)
      (Nothing, _) -> Nothing

    debugArg env a@(Arg _ tm, _) = case tm of
      Serial tf | containsFunF tf -> Nothing
      Native tf | containsFunF tf -> Nothing
      Serial _ -> rebind env a
      Native _ -> rebind env a
      _ -> Nothing

    cacheArg env a = fromMaybe a (rebind env a)

argsBoundLoop ::
  Set.Set Int ->
  (Set.Set Int -> b -> b) ->
  LoopBody NativeExpr SerialExpr b ->
  LoopBody NativeExpr SerialExpr b
argsBoundLoop a base body = case body of
  LoopIf c x y -> LoopIf (argsBoundN a c) (argsBoundLoop a base x) (argsBoundLoop a base y)
  LoopNLetB i bd ne rest -> LoopNLetB i bd (argsBoundN a ne) (argsBoundLoop a base rest)
  LoopSLet i se rest -> LoopSLet i (argsBoundS a se) (argsBoundLoop (Set.delete i a) base rest)
  LoopBase x -> LoopBase (base a x)
  LoopContinue nes -> LoopContinue (map (fmap (argsBoundN a)) nes)

-- | The fresh variables it binds are numbered from @next@, which must be
-- above every index in the manifold; it returns the next unused index.
invertSerialManifold :: Int -> SerialManifold -> (SerialManifold, Int)
invertSerialManifold next sm0 =
  let (sm, next') = runIndexFrom next (unD <$> foldSerialManifoldM fm sm0)
   in (wrapArgForms (serialManifoldArgsBound sm), next')
  where
    fm =
      FoldManifoldM
        { opSerialManifoldM = invertSerialManifoldM
        , opNativeManifoldM = invertNativeManifoldM
        , opSerialExprM = invertSerialExprM
        , opNativeExprM = invertNativeExprM
        , opSerialArgM = invertSerialArgM
        , opNativeArgM = invertNativeArgM
        }

    invertSerialManifoldM :: SerialManifold_ (D SerialExpr) -> Index (D SerialManifold)
    invertSerialManifoldM (SerialManifold_ m lang form headForm se) = do
      return (D (SerialManifold m lang form headForm (weave se)) [])

    invertNativeManifoldM :: NativeManifold_ (D NativeExpr) -> Index (D NativeManifold)
    invertNativeManifoldM (NativeManifold_ m lang _ form (weave -> ne)) = do
      return (D (nativeManifold m lang form ne) [])

    invertSerialExprM ::
      SerialExpr_ (D SerialManifold) (D SerialExpr) (D NativeExpr) (D SerialArg) (D NativeArg) ->
      Index (D SerialExpr)
    invertSerialExprM (ManS_ (D sm lets)) = return $ D (ManS sm) lets
    invertSerialExprM (AppPoolS_ t pool serialArgs) = do
      let serialArgs' = map unD serialArgs
          deps = concatMap getDeps serialArgs
      atomize (AppPoolS t pool serialArgs') deps
    invertSerialExprM (ReturnS_ (D se lets)) = return $ D (ReturnS se) lets
    invertSerialExprM (SerialLetS_ i (D se1 lets1) (D se2 lets2))
      | Just j <- serialTrivialVar se1 =
          return $ D (renameSEWith True i j se2) (renameDeps i j lets2 <> lets1)
      | otherwise =
          return $ D se2 (lets2 <> ((i, Left se1) : lets1))
    invertSerialExprM (NativeLetS_ i _ (D ne1 lets1) (D se2 lets2))
      | Just j <- nativeTrivialVar ne1 =
          return $ D (renameSEWith True i j se2) (renameDeps i j lets2 <> lets1)
      | otherwise =
          return $ D se2 (lets2 <> ((i, Right ne1) : lets1))
    invertSerialExprM (LetVarS_ t i) = atomize (LetVarS t i) []
    invertSerialExprM (BndVarS_ t i) = atomize (BndVarS t i) []
    invertSerialExprM (AppRecS_ t mid serialExprs) = do
      let serialExprs' = map unD serialExprs
          deps = concatMap getDeps serialExprs
      atomize (AppRecS t mid serialExprs') deps
    invertSerialExprM (AppForeignRecS_ t mid socket serialExprs) = do
      let serialExprs' = map unD serialExprs
          deps = concatMap getDeps serialExprs
      atomize (AppForeignRecS t mid socket serialExprs') deps
    invertSerialExprM (CacheBodyS_ t resSa lbl mid args (D body lets)) =
      -- KEEP the body's let-bindings INSIDE the cache wrap by
      -- weaving them around the body before returning. If we used
      -- 'atomize' instead, the lets (carrying the deserialization +
      -- computation shared by every call of this manifold) would be
      -- hoisted to the enclosing scope and run unconditionally,
      -- defeating the cache hit's purpose. 'weave' produces the
      -- correct let nesting (head of list = innermost = earliest in
      -- Python statement order).
      return $ D (CacheBodyS t resSa lbl mid args (weave (D body lets))) []
    invertSerialExprM (DebugWrapS_ t mid args (D body lets)) =
      -- KEEP let-bindings INSIDE the debug wrap so they're inside the
      -- try-frame. If the body's deserialization itself throws, we
      -- still want the catch block to fire and record the frame.
      return $ D (DebugWrapS t mid args (weave (D body lets))) []
    invertSerialExprM (SerializeS_ s (D ne lets)) = atomize (SerializeS s ne) lets
    -- SEAL the loop ('sealLoop'): each leaf's let-bindings stay inside the
    -- iteration and ZERO deps propagate upward ('D ... []'). Per-iteration
    -- work (guards, bases, continue values, and any 'LoopSLet'/'LoopNLet' RHS)
    -- must never be atomized/hoisted above the loop, where it would run once
    -- on a stale first-iteration value. No loop-invariant hoisting here by
    -- design.
    invertSerialExprM (LoopS_ t ids bodyD) =
      return $ D (LoopS t ids (sealLoop bodyD)) []

    invertNativeExprM ::
      NativeExpr_ (D NativeManifold) (D SerialExpr) (D NativeExpr) (D SerialArg) (D NativeArg) ->
      Index (D NativeExpr)
    invertNativeExprM (AppExeN_ t exe nativeArgs) = do
      let nativeArgs' = map unD nativeArgs
          deps = orderedDeps (map (fmap argExpr) nativeArgs)
      atomize (AppExeN t exe nativeArgs') deps
    invertNativeExprM (PatN_ t app) = do
      atomize (PatN t (fmap unD app)) (concatMap getDeps app)
    invertNativeExprM (ManN_ (D nm lets)) = atomize (ManN nm) lets
    invertNativeExprM (ReturnN_ (D ne lets)) = atomize (ReturnN ne) lets
    -- Eliminate trivial let-bindings where the RHS is just a variable
    -- reference, e.g. "let i = j" becomes substitution [i/j] in body.
    -- This avoids redundant assignments like "n7 = n8" in generated code.
    invertNativeExprM (SerialLetN_ i (D se1 lets1) (D ne2 lets2))
      | Just j <- serialTrivialVar se1 =
          return $ D (renameNEWith True i j ne2) (renameDeps i j lets2 <> lets1)
      | otherwise =
          return $ D ne2 (lets2 <> ((i, Left se1) : lets1))
    invertNativeExprM (NativeLetN_ i _ (D ne1 lets1) (D ne2 lets2))
      | Just j <- nativeTrivialVar ne1 =
          return $ D (renameNEWith True i j ne2) (renameDeps i j lets2 <> lets1)
      | otherwise =
          return $ D ne2 (lets2 <> ((i, Right ne1) : lets1))
    invertNativeExprM (LetVarN_ t i r o) = atomize (LetVarON t i r o) []
    invertNativeExprM (BndVarN_ t i r o) = atomize (BndVarON t i r o) []
    invertNativeExprM (DeserializeN_ t s (D se lets)) = atomize (DeserializeN t s se) lets
    invertNativeExprM (ExeN_ t x) = atomize (ExeN t x) []
    invertNativeExprM (ListN_ v t nes) = atomize (ListN v t (map unD nes)) (orderedDeps (map (fmap Just) nes))
    invertNativeExprM (TupleN_ v xs) = atomize (TupleN v (map unD xs)) (orderedDeps (map (fmap Just) xs))
    invertNativeExprM (RecordN_ o v ps rs) = atomize (RecordN o v ps (map (second unD) rs)) (orderedDeps (map (fmap Just . snd) rs))
    invertNativeExprM (LogN_ v x) = atomize (LogN v x) []
    invertNativeExprM (RealN_ v x) = atomize (RealN v x) []
    invertNativeExprM (IntN_ v x) = atomize (IntN v x) []
    invertNativeExprM (StrN_ v x) = atomize (StrN v x) []
    invertNativeExprM (EnumN_ v n i) = atomize (EnumN v n i) []
    invertNativeExprM (VariantN_ v n i xs) =
      atomize (VariantN v n i (map unD xs)) (orderedDeps (map (fmap Just) xs))
    invertNativeExprM (NullN_ v) = atomize (NullN v) []
    -- keep dependencies inside suspend so thunk body stays lazy
    invertNativeExprM (DoBlockN_ t (D ne lets)) = return $ D (DoBlockN t (weave (D ne lets))) []
    -- as 'DebugWrapS_': the lets stay inside the try-frame
    invertNativeExprM (DebugWrapN_ t mid args (D ne lets)) = atomize (DebugWrapN t mid args (weave (D ne lets))) []
    invertNativeExprM (EvalN_ t (D ne lets)) = atomize (EvalN t ne) lets
    -- coercion is transparent: pass through like EvalN
    invertNativeExprM (CoerceN_ c t (D ne lets)) = atomize (CoerceN c t ne) lets
    -- keep dependencies inside if branches (like suspend)
    -- In a conditional with a Bool literal arm (a short-circuit form, BASE-3)
    -- a part that binds a value only to return it is that value, so the
    -- translator can write the language's own operator. Elsewhere the let
    -- stays: a projection bound by one may be moved rather than copied.
    invertNativeExprM (IfN_ t _ (D condNe condLets) (D thenNe thenLets) (D elseNe elseLets)) =
      let c = weave (D condNe condLets)
          a = weave (D thenNe thenLets)
          b = weave (D elseNe elseLets)
       in atomize (if isLit a || isLit b then ifN t (part c) (part a) (part b) else ifN t c a b) []
      where
        isLit LogN {} = True
        isLit _ = False
        part (NativeLetN i rhs (LetVarN _ j _)) | i == j = rhs
        part e = e
    invertNativeExprM (IntrinsicN_ t intr msch nes0) =
      atomize (IntrinsicN t intr msch (map unD nes)) (concatMap getDeps nes)
      where
        -- A fold calls a step or combine that captures nothing by its
        -- name, so the closure stays where the fold can see it (COPY-7).
        positions = map fst (foldFnPositions intr)
        nes = [if k `elem` positions then atFold d else d | (k, d) <- zip [0 :: Int ..] nes0]
        atFold (D (LetVarN _ i _) ((j, Right m@(ManN (NativeManifold _ _ form _))) : deps))
          | i == j, capturesNothing form = D m deps
        atFold d = d
    invertNativeExprM (MapOptionalN_ t wt src (D ne lets)) =
      atomize (MapOptionalN t wt src ne) lets
    invertNativeExprM (WireToNativeN_ t s intr sch nes) =
      atomize (WireToNativeN t s intr sch (map unD nes)) (concatMap getDeps nes)
    invertNativeExprM (NativeToWireN_ t s (D ne lets)) =
      atomize (NativeToWireN t s ne) lets
    -- A native loop is sealed like a serial one (see 'LoopS_'): per-iteration
    -- work stays inside its leaves. Its initializers run once, before the
    -- loop, so their dependencies go outward.
    invertNativeExprM (LoopN_ t _ starts bodyD) =
      atomize
        (loopN t (map (second unD) starts) (sealLoop bodyD))
        (concatMap (getDeps . snd) starts)

    invertSerialArgM :: SerialArg_ (D SerialManifold) (D SerialExpr) -> Index (D SerialArg)
    invertSerialArgM (SerialArgManifold_ (D sm deps)) = return $ D (SerialArgManifold sm) deps
    invertSerialArgM (SerialArgExpr_ (D se deps)) = return $ D (SerialArgExpr se) deps

    invertNativeArgM :: NativeArg_ (D NativeManifold) (D NativeExpr) -> Index (D NativeArg)
    invertNativeArgM (NativeArgManifold_ (D nm deps)) = return $ D (NativeArgManifold nm) deps
    invertNativeArgM (NativeArgExpr_ (D ne deps)) = return $ D (NativeArgExpr ne) deps

-- | A module path as one identifier part, distinct for distinct paths:
-- each component is preceded by its length.
encodeModulePath :: [Text] -> Text
encodeModulePath = MT.concat . map (\c -> MT.pack (show (MT.length c)) <> "_" <> c)

-- | The note a pool leaves beside its generated type files naming the
-- generated records it defines only for itself (GEN-10), which `morloc
-- types` reports and does not write.
poolPrivateNote :: [Text] -> [DirTree Code]
poolPrivateNote [] = []
poolPrivateNote names = [File poolPrivateNoteName (Code (MT.unlines names))]

poolPrivateNoteName :: String
poolPrivateNoteName = "pool-private.txt"

-- | The file, beside a language's generated types, listing the
-- dependencies (TOML lines) a build of them outside the pool needs.
typesDependenciesName :: String
typesDependenciesName = "dependencies.toml"

-- | Every occurrence of a record, generated or user-mapped, anywhere in a
-- type, the arguments a type carries included: its name, those arguments
-- and its fields.
recordsInType :: TypeF -> [(FVar, [ArgF], [(Key, TypeF)])]
recordsInType t = case t of
  NamF NamTable _ ps rs -> concatMap recordsInType (tyArgs ps <> map snd rs)
  NamF _ v ps rs -> (v, ps, rs) : concatMap recordsInType (tyArgs ps <> map snd rs)
  FunF ts r -> concatMap recordsInType (r : ts)
  AppF h ts -> concatMap recordsInType (h : tyArgs ts)
  OptionalF x -> recordsInType x
  EnumF _ ps _ -> concatMap recordsInType (tyArgs ps)
  VariantF _ ps as -> concatMap recordsInType (tyArgs ps <> concatMap snd as)
  _ -> []


-- | The values intrinsics may marshal: the arguments and results of every
-- one but those that read no value. Collecting a type no intrinsic writes
-- costs an unused marshaller; missing one leaves a value with none.
intrinsicValueTypes :: SerialManifold -> [TypeF]
intrinsicValueTypes = unique . runIdentity . foldWithSerialManifoldM fm
  where
    fm = defaultValue {opFoldWithNativeExprM = nativeExpr, opFoldWithSerialExprM = \_ e -> return (foldlSE (<>) [] e)}
    -- An argument converted to its wire form carries its serial form,
    -- which the pool's serial forms already include ('allSerialASTs'); its
    -- type is the unpacked view, which is not a native type.
    nativeExpr (IntrinsicN t intr _ args) e
      | marshals intr = return $ foldlNE (<>) (t : [typeFof a | a <- args, not (convertedToWire a)]) e
    nativeExpr _ e = return $ foldlNE (<>) [] e
    convertedToWire (NativeToWireN {}) = True
    convertedToWire _ = False
    marshals intr = intr /= IntrDatafile

-- | 'poolTypes', with a serialized value's type taken by the given
-- projection.
poolTypesWith :: (SerialAST -> Unpacked) -> SerialManifold -> [TypeF]
poolTypesWith unpacked = poolTypesBy (\s -> [unpackedAsTypeF (unpacked s)])

-- | The native types of a manifold's expressions: 'poolTypesWith' without
-- the serialized forms.
poolNativeTypes :: SerialManifold -> [TypeF]
poolNativeTypes = poolTypesBy (const [])

poolTypesBy :: (SerialAST -> [TypeF]) -> SerialManifold -> [TypeF]
poolTypesBy serialTypes = unique . runIdentity . foldWithSerialManifoldM fm
  where
    fm = defaultValue {opFoldWithNativeExprM = nativeExpr, opFoldWithSerialExprM = serialExpr}
    nativeExpr _ (DeserializeN_ t s xs) = return $ t : serialTypes s <> xs
    nativeExpr efull e = return $ foldlNE (<>) [typeFof efull] e
    serialExpr _ (SerializeS_ s xs) = return $ serialTypes s <> xs
    serialExpr _ e = return $ foldlSE (<>) [] e

-- | Every occurrence of a record whose concrete name passes the test, with
-- the manifold it occurs in and its fields there.
collectRecordsWhere :: (Text -> Bool) -> SerialManifold -> [(FVar, Int, [(Key, TypeF)])]
collectRecordsWhere wanted e0@(SerialManifold i0 _ _ _ _) =
  unique $ CMS.evalState (surroundFoldSerialManifoldM manifoldIndexer fm e0) i0
  where
    fm = defaultValue {opFoldWithNativeExprM = nativeExpr, opFoldWithSerialExprM = serialExpr}

    manifoldIndexer = makeManifoldIndexer CMS.get CMS.put

    nativeExpr _ (DeserializeN_ t s xs) = do
      manifoldIndex <- CMS.get
      let tRecs = seekRecs manifoldIndex t
          sRecs = seekRecs manifoldIndex (unpackedAsTypeF (serialAstToType s))
      return $ xs <> tRecs <> sRecs
    nativeExpr efull e = do
      manifoldIndex <- CMS.get
      let newRecs = seekRecs manifoldIndex (typeFof efull)
      return $ foldlNE (<>) newRecs e

    serialExpr _ (SerializeS_ s xs) = do
      manifoldIndex <- CMS.get
      return $ seekRecs manifoldIndex (unpackedAsTypeF (serialAstToType s)) <> xs
    serialExpr _ e = return $ foldlSE (<>) [] e

    seekRecs :: Int -> TypeF -> [(FVar, Int, [(Key, TypeF)])]
    seekRecs m (NamF _ v@(FV _ (CV c)) ps rs) | wanted c = [(v, m, rs)] <> concatMap (seekRecs m) (tyArgs ps <> map snd rs)
    seekRecs m (NamF _ _ ps rs) = concatMap (seekRecs m) (tyArgs ps <> map snd rs)
    seekRecs m (FunF ts t) = concatMap (seekRecs m) (t : ts)
    seekRecs m (AppF t ts) = concatMap (seekRecs m) (t : tyArgs ts)
    seekRecs _ (UnkF _) = []
    seekRecs _ (VarF _) = []
    seekRecs m (OptionalF t) = seekRecs m t
    -- A back-reference contributes nothing new: the record it names
    -- is already visited at the NamF site that introduced the cycle.
    seekRecs _ (RecF _ _) = []
    seekRecs m (EnumF _ ps _) = concatMap (seekRecs m) (tyArgs ps)
    seekRecs m (VariantF _ ps as) = concatMap (seekRecs m) (tyArgs ps <> concatMap snd as)


-- | The record a type names, as itself, a back-reference to it, or a
-- variable of its name.
recordNameOf :: TypeF -> Maybe TVar
recordNameOf t = case t of
  NamF _ (FV g _) _ _ -> Just g
  RecF (FV g _) _ -> Just g
  VarF (FV g _) -> Just g
  _ -> Nothing

-- | Whether a type names the given record ('recordNameOf').
refersTo :: TVar -> TypeF -> Bool
refersTo g t = recordNameOf t == Just g

-- | Whether a generated record's fields refer back to the record itself,
-- anywhere in their types: such a record is a handle to its fields (CPP-6).
recursiveRecord :: TVar -> [(Key, TypeF)] -> Bool
recursiveRecord self fields = any (mentions . snd) fields
  where
    mentions t = refersTo self t || case t of
      NamF _ _ ps rs -> any mentions (tyArgs ps) || any (mentions . snd) rs
      FunF as r -> any mentions (r : as)
      AppF h as -> mentions h || any mentions (tyArgs as)
      OptionalF x -> mentions x
      VariantF _ ps as -> any mentions (tyArgs ps) || any (any mentions . snd) as
      RecF _ ps -> any mentions (tyArgs ps)
      _ -> False

-- | The files of generated type definitions (GEN-6) as a directory tree
-- below the language's types directory: each package's file at its path
-- under @mlc/types@, with the given extension.
typeFileTree :: String -> [([Text], Text)] -> [DirTree Code]
typeFileTree ext files = [Dir "mlc" [Dir "types" (fileTree [(init p <> [last p <> MT.pack ext], t) | (p@(_ : _), t) <- files])]]

-- | Files, each at its path of directories, as a directory tree.
fileTree :: [([Text], Text)] -> [DirTree Code]
fileTree fs =
  [File (MT.unpack c) (Code t) | ([c], t) <- fs]
    <> [ Dir (MT.unpack c) (fileTree [(rest, t) | (c' : rest@(_ : _), t) <- fs, c' == c])
       | c <- unique [c | (c : _ : _, _) <- fs]
       ]

-- | Whether a name is an ASCII identifier: a letter or underscore, then
-- letters, digits and underscores.
isIdentifier :: Text -> Bool
isIdentifier t = case MT.uncons t of
  Just (c, rest) -> (isAsciiLetter c || c == '_') && MT.all (\x -> isAsciiLetter x || (x >= '0' && x <= '9') || x == '_') rest
  Nothing -> False
  where
    isAsciiLetter x = (x >= 'a' && x <= 'z') || (x >= 'A' && x <= 'Z')


-- | Merge every occurrence of one `data` type in a pool into the one
-- declaration to emit. Each occurrence lists the type's arms in declaration
-- order (an arm's position is its wire tag), with each arm's field types as
-- written and as the backend renders them. Occurrences must list the same
-- arms in the same order and render each arm's fields alike, or the one
-- declaration could not serve both sites. The result carries the payload of
-- the first occurrence.
mergeVariantOccurrences ::
  Text ->
  [(b, [(Text, ([a], [Text]))])] ->
  Either Text (b, [(Text, [a])])
mergeVariantOccurrences name occs = case occs of
  [] -> Left $ "the `data` type " <> name <> " has no occurrence"
  ((b, o) : os) -> (,) b . map (\(c, (w, _)) -> (c, w)) <$> foldM mergeOccurrence o (map snd os)
  where
    mergeOccurrence as bs
      | map fst as /= map fst bs =
          Left $
            "the `data` type " <> name <> " has occurrences listing different constructors: ("
              <> spell (map fst as) <> ") and (" <> spell (map fst bs) <> ")"
      | otherwise = zipWithSameM pick as bs
    pick (c, (xs, rx)) (_, (_, ry))
      | rx == ry = Right (c, (xs, rx))
      | otherwise =
          Left $
            "the `data` type " <> name <> " is used with two field types for its constructor "
              <> c <> ": (" <> spell rx <> ") and (" <> spell ry <> ")"
    spell = MT.intercalate ", "

-- | The arms of one argument-free `data` type, from its occurrences in a
-- pool, each of which lists the declared arms with their wire tags.
mergeEnumOccurrences :: Text -> [EnumArms] -> Either Text (Maybe EnumArms)
mergeEnumOccurrences _ [] = Right Nothing
mergeEnumOccurrences name (o : os) = case filter (/= o) os of
  [] -> Right (Just o)
  (other : _) ->
    Left $
      "the `data` type " <> name <> " has occurrences listing different constructors: ("
        <> spellArms o <> ") and (" <> spellArms other <> ")"
  where
    spellArms (EnumTags ns) = MT.intercalate ", " ns
    spellArms (EnumSymbols ss) = MT.intercalate ", " [n <> " " <> MT.pack (show b) | (n, b) <- ss]


-- | Collect every manifold ID reachable from the given top-level segments.
-- Walks both SerialManifold and NativeManifold spines (a 'SerialExpr'
-- may contain @ManS@ wrapping a nested 'SerialManifold'; a 'NativeExpr'
-- may contain @ManN@ wrapping a 'NativeManifold'). The result is the set
-- of IDs for which 'lcMakeFunction' will emit a @def mN(...)@ in the pool
-- source -- used to filter the log-labels map so we don't reference IDs
-- that have no corresponding function.
collectManifoldIds :: [SerialManifold] -> Set.Set Int
collectManifoldIds = Set.unions . map (runIdentity . foldSerialManifoldM ops)
  where
    ops =
      defaultValue
        { opSerialManifoldM = \full@(SerialManifold_ i _ _ _ _) ->
            return (Set.insert i (foldlSM mappend mempty full))
        , opNativeManifoldM = \full@(NativeManifold_ i _ _ _ _) ->
            return (Set.insert i (foldlNM mappend mempty full))
        }

-- | Derive a (manifold-id -> log-label) map from 'stateManifoldConfig':
-- the manifolds whose label asks for @log: true@.
collectLogLabels ::
  Map.Map Int ManifoldConfig ->
  Map.Map Int Text
collectLogLabels =
  Map.mapMaybeWithKey
    ( \_ cfg -> case manifoldConfigLog cfg of
        Just True -> manifoldConfigLabel cfg
        _ -> Nothing
    )

-- | True iff @idx@ has a user-labeled 'ManifoldConfig'. Used to decide
-- whether a call site needs to become a manifold for the label to attach.
hasManifoldLabel :: Int -> MorlocMonad Bool
hasManifoldLabel idx = do
  mconfig <- MM.gets (Map.lookup idx . stateManifoldConfig)
  return $ case mconfig of
    Just cfg -> isJust (manifoldConfigLabel cfg)
    Nothing -> False

-- | True for the foreign-callable side of a cross-pool dispatch. Used by
-- codegen to skip the log wrap there -- the caller pool's wrap measures
-- the full call (socket round-trip included); wrapping the callee would
-- log the same call twice.
isForeignCalleeForm :: Maybe HeadManifoldForm -> Bool
isForeignCalleeForm (Just HeadManifoldFormLocalForeign) = True
isForeignCalleeForm _ = False

-- | A dispatch table entry: manifold ID, argument count, optional log label.
-- The log label is populated when the source binding carries a YAML config
-- with @log: true@; at codegen time it routes the dispatch through a
-- timing/start-done shim emitted in the pool source.
data DispatchEntry = DispatchEntry
  { dispatchId :: Int
  , dispatchArgCount :: Int
  , dispatchLogLabel :: Maybe Text
  }
  deriving (Show, Eq, Ord)

{- | Extract local dispatch entries from serial manifolds.
Skips manifolds marked as remote workers. The label map (mid -> label) is
populated from 'stateManifoldConfig' for manifolds whose 'ManifoldConfig'
has @log: true@.
-}
extractLocalDispatch :: Map.Map Int Text -> [SerialManifold] -> [DispatchEntry]
extractLocalDispatch labels ms =
  [dispatchEntry labels m | m@(SerialManifold _ _ _ hf _) <- ms, hf /= HeadManifoldFormRemoteWorker]

-- | The remote dispatch entries of a pool: the job-side entries of the
-- remote calls whose callee lives in this pool. The label map carries the
-- same role as in 'extractLocalDispatch'.
extractRemoteDispatch :: Map.Map Int Text -> [SerialManifold] -> [DispatchEntry]
extractRemoteDispatch labels ms =
  [dispatchEntry labels m | m@(SerialManifold _ _ _ HeadManifoldFormRemoteWorker _) <- ms]

dispatchEntry :: Map.Map Int Text -> SerialManifold -> DispatchEntry
dispatchEntry labels (SerialManifold i _ form _ _) =
  DispatchEntry i (sum (abilist (\_ _ -> 1) (\_ _ -> 1) form)) (Map.lookup i labels)

-- | Collect every NESTED closure manifold (a 'ManifoldPart'/'ManifoldPass'
-- with non-empty bound args) from a manifold tree. Such closures are
-- materialized as standalone defs but live inside a parent manifold's body, so
-- they never appear in the top-level '[SerialManifold]' list. Used to give each
-- closure a cross-language dispatch entry (a defunctionalized closure applied in
-- another pool calls back home via @foreign_call(mid)@). The custom fold keeps
-- the ORIGINAL 'NativeManifold' (not just the folded body) so callers can read
-- its form and 'typeFof'.
collectClosureManifolds :: SerialManifold -> [NativeManifold]
collectClosureManifolds = runIdentity . surroundFoldSerialManifoldM defaultValue fw
  where
    fw :: FoldWithManifoldM Identity [NativeManifold] [NativeManifold] [NativeManifold] [NativeManifold] [NativeManifold] [NativeManifold]
    fw =
      defaultValue
        { opFoldWithNativeManifoldM = \orig folded ->
            let NativeManifold_ _ _ _ form child = folded
             in return $
                  if isClosureForm form then orig : child else child
        }

-- | The leaves among the manifolds nested in the given ones (STATE-5): a
-- native manifold whose body calls no generated function except through a
-- closure. A serial manifold, which a dispatch calls, is never a leaf. A nested manifold that is not a closure, a recursive
-- call, and any use of a local function, a partial application or a
-- recursive entry are calls; a closure is not, since it is a boundary, and
-- a sourced function is not.
leafManifolds :: [SerialManifold] -> Set.Set Int
leafManifolds = Set.unions . map (fst . runIdentity . surroundFoldSerialManifoldM defaultValue fw)
  where
    fw :: FoldWithManifoldM Identity Leaves Leaves Leaves Leaves Leaves Leaves
    fw =
      defaultValue
        { opFoldWithSerialManifoldM = \_ (SerialManifold_ _ _ form _ (inner, _)) -> return (inner, Any (not (isClosureForm form)))
        , opFoldWithNativeManifoldM = \_ (NativeManifold_ m _ _ form body) -> return (manifold m form body)
        , opFoldWithSerialExprM = \_ folded ->
            return $ case folded of
              AppRecS_ _ _ xs -> mconcat xs <> (mempty, Any True)
              AppForeignRecS_ _ _ _ xs -> mconcat xs <> (mempty, Any True)
              _ -> foldlSE (<>) mempty folded
        , opFoldWithNativeExprM = \_ folded ->
            return $ case folded of
              AppExeN_ _ exe xs -> mconcat xs <> generated exe
              ExeN_ _ exe -> generated exe
              _ -> foldlNE (<>) mempty folded
        }
    generated (SrcCallP _ _) = mempty
    generated _ = (mempty, Any True)
    manifold m form (inner, Any calls) =
      (if calls then inner else Set.insert m inner, Any (not (isClosureForm form)))

type Leaves = (Set.Set Int, Any)

-- | Every 'SerialClosure' AST that is serialized (reified across a language
-- boundary) anywhere in the given manifold. A closure value only needs its
-- reify machinery when it actually crosses -- i.e. when it reaches a
-- 'SerializeS' site as (or containing) a 'SerialClosure'. Collecting these lets
-- a translator give the fat/registered closure representation only to closures
-- that can cross, and leave purely-local closures in their cheap native form.
collectSerializedClosures :: SerialManifold -> [SerialAST]
collectSerializedClosures = runIdentity . surroundFoldSerialManifoldM defaultValue fw
  where
    fw :: FoldWithManifoldM Identity [SerialAST] [SerialAST] [SerialAST] [SerialAST] [SerialAST] [SerialAST]
    fw =
      defaultValue
        { opFoldWithSerialExprM = \_ folded ->
            return $ case folded of
              SerializeS_ s child -> serialClosuresOf s <> child
              _ -> foldlSE (<>) mempty folded
        }

-- | All 'SerialClosure' nodes reachable within a 'SerialAST' (e.g. a list or
-- record of closures crossing together, not only a bare closure).
serialClosuresOf :: SerialAST -> [SerialAST]
serialClosuresOf = closuresWithin True

-- | As 'serialClosuresOf', without descending into a variant.
serialClosuresOutsideVariants :: SerialAST -> [SerialAST]
serialClosuresOutsideVariants = closuresWithin False

-- | Whether a field of a generated record is not written as it is held: it
-- holds a packed value or a closure outside any record that converts itself
-- (GEN-14).
fieldConverts :: SerialAST -> Bool
fieldConverts fa = not (isSerializable fa) || hasClosureOutsideNodes fa

-- | The serial forms a pool's closures carry: captured, bound and result.
closureSerialASTs :: Map.Map k ([SerialAST], [SerialAST], SerialAST) -> [SerialAST]
closureSerialASTs t = [a | (cs, bs, r) <- Map.elems t, a <- cs <> bs <> [r]]

-- | Whether a value holds a closure outside any node that converts its own
-- fields: a `data` type's arms, and a generated record (GEN-14).
hasClosureOutsideNodes :: SerialAST -> Bool
hasClosureOutsideNodes s = case s of
  SerialClosure {} -> True
  SerialVariant {} -> False
  _ | generatedObject s -> False
    | otherwise -> any hasClosureOutsideNodes (serialChildren s)

-- | Whether a value holds a closure anywhere.
hasClosure :: SerialAST -> Bool
hasClosure s = case s of
  SerialClosure {} -> True
  _ -> any hasClosure (serialChildren s)

closuresWithin :: Bool -> SerialAST -> [SerialAST]
closuresWithin intoVariants s = wireNodes descend isClosure [s]
  where
    descend x = intoVariants || not (isVariant x)

isClosure :: SerialAST -> Bool
isClosure SerialClosure {} = True
isClosure _ = False

isVariant :: SerialAST -> Bool
isVariant SerialVariant {} = True
isVariant _ = False

-- | Every 'SerialObject' (record) reachable at a (de)serialization site in the
-- manifold, as (record FVar, fields). Retains the enclosing FVar and each field
-- Key (which 'serialClosuresOf' discards), so a static backend can recover a
-- record's field ASTs -- e.g. a closure field's 'SerialClosure' wire schemas --
-- at struct-generation time, from the manifolds it already has (no
-- 'makeSerialAST'/'MorlocMonad'). Covers both serialize ('SerializeS') and
-- deserialize ('DeserializeN') sites, and records nested in an outer aggregate.
collectSerialObjects :: SerialManifold -> [(FVar, [(Key, SerialAST)])]
collectSerialObjects = concatMap serialObjectsOfAST . allSerialASTs

-- | The arms of every payload-bearing @data@ type that crosses in these
-- manifolds or in a closure's wire forms, keyed by the type's rendered name.
variantWireArms ::
  Monad m =>
  (TypeF -> m MDoc) ->
  Map.Map Int ([SerialAST], [SerialAST], SerialAST) ->
  [SerialManifold] ->
  m (Map.Map Text [(Text, [SerialAST])])
variantWireArms renderType closureAsts es =
  Map.fromListWith (const id) <$> mapM keyed variants
  where
    variants = [(sv, as) | sv@(SerialVariant _ _ _ _ as@(_ : _)) <- serialVariantsOf (wireASTs closureAsts es)]
    keyed (sv, as) = (\n -> (render n, as)) <$> renderType (unpackedAsTypeF (serialAstToType sv))

-- | The `data` types an occurrence of which has an arm field that does not
-- write as it is held: a template of one is marshalled at each instance.
convertingVariants :: Map.Map Int ([SerialAST], [SerialAST], SerialAST) -> [SerialManifold] -> Set.Set TVar
convertingVariants closureAsts es =
  Set.fromList [gv | SerialVariant _ (FV gv _) _ _ as <- serialVariantsOf (wireASTs closureAsts es), any (any fieldConverts . snd) as]

-- | Every serial form a pool writes or reads, its closures' included.
wireASTs :: Map.Map Int ([SerialAST], [SerialAST], SerialAST) -> [SerialManifold] -> [SerialAST]
wireASTs closureAsts es = concatMap allSerialASTs es <> concat [cs <> bs <> [r] | (cs, bs, r) <- Map.elems closureAsts]

-- | Every payload-bearing variant the wire forms reach, closure signatures
-- included, each with its arms closed under it.
serialVariantsOf :: [SerialAST] -> [SerialAST]
serialVariantsOf roots = map closedLayer (wireNodes (const True) armed roots)
  where
    armed x = case x of
      SerialVariant _ _ _ _ (_ : _) -> True
      _ -> False

allSerialASTs :: SerialManifold -> [SerialAST]
allSerialASTs = runIdentity . surroundFoldSerialManifoldM defaultValue fw
  where
    fw :: FoldWithManifoldM Identity [SerialAST] [SerialAST] [SerialAST] [SerialAST] [SerialAST] [SerialAST]
    fw =
      defaultValue
        { opFoldWithSerialExprM = \_ folded ->
            return $ case folded of
              SerializeS_ s child -> s : child
              -- A cached or traced call writes its result and its arguments.
              CacheBodyS_ _ resSa _ _ args child -> resSa : map snd args <> child
              DebugWrapS_ _ _ args child -> map snd args <> child
              _ -> foldlSE (<>) mempty folded
        , opFoldWithNativeExprM = \_ folded ->
            return $ case folded of
              DeserializeN_ _ s child -> s : child
              WireToNativeN_ _ s _ _ children -> s : concat children
              DebugWrapN_ _ _ args child -> map snd args <> child
              NativeToWireN_ _ s child -> s : child
              _ -> foldlNE (<>) mempty folded
        }

-- | A staged closure, keyed by its flat entry's manifold id in the stage
-- table every pool carries.
data StageEntry = StageEntry
  { seContext :: Int
  -- ^ the number of context arguments (the flat and stage entries share them)
  , seSplit :: Int
  -- ^ the first stage point: the arguments the stage entry takes
  , seStage :: Int
  -- ^ the stage entry's manifold id
  }

-- | The program's stage table.
stageTableEntries :: MorlocMonad (Map.Map Int StageEntry)
stageTableEntries = do
  entries <- MM.gets stateStageEntries
  ctx <- MM.gets stateStageContext
  return $ Map.fromList
    [(f, StageEntry n k st) | (f, (k, st)) <- Map.toAscList entries, Just n <- [Map.lookup f ctx]]

-- | The signatures of the function values the manifolds partially apply
-- ('PapplyP'), rendered by @sigOf@ from argument and result types.
papplyHeadSigs :: Monad m => ([TypeF] -> TypeF -> m Text) -> [SerialManifold] -> m (Set.Set Text)
papplyHeadSigs sigOf es =
  Set.fromList <$> sequence [sigOf (as ++ rins) out | (as, FunF rins out) <- concatMap collectPapplySites es]

-- | Keep in the closure table only closures whose signature (rendered by
-- @sigOf@, the backend's native callable type) can cross a boundary: it
-- reaches a serialize site, or is closed over by a closure that crosses (its
-- captures are reified with it), or is the function a crossing partial
-- application applies, or is the stage entry or result of a crossing staged
-- closure (another pool may partially apply it). The fixed point is over
-- signatures, as serialize sites are matched, so it may keep a closure that
-- never crosses but never drops one that does.
crossingClosures ::
  Monad m =>
  ([TypeF] -> TypeF -> m Text) ->
  Map.Map Int StageEntry ->
  [SerialManifold] ->
  Map.Map Int v ->
  m (Map.Map Int v)
crossingClosures sigOf stageTable es closureTable = do
  seeds <- Set.fromList <$> sequence
    [ sigOf (map serialAstToNativeType ins) (serialAstToNativeType out)
    | SerialClosure ins out <- concatMap collectSerializedClosures es ]
  spawned <- sequence
    [ sigOf ins out | FunF ins out <- concatMap collectSpawnedProducers es ]
  papplies <- sequence
    [ (,) <$> sigOf rins out <*> sigOf (as ++ rins) out
    | (as, FunF rins out) <- concatMap collectPapplySites es ]
  entries <- mapM entry
    [ nm | nm@(NativeManifold i _ _ _) <- concatMap collectClosureManifolds es
         , Map.member i closureTable ]
  let close sigs =
        let sigs' = Set.unions
              [ sigs
              , Set.fromList (concat [cs | (_, sig, cs) <- entries, Set.member sig sigs])
              , Set.fromList [h | (res, h) <- papplies, Set.member res sigs]
              ]
         in if Set.size sigs' == Set.size sigs then sigs else close sigs'
      crossingSigs = close (seeds <> Set.fromList spawned)
      crossing = Set.fromList [i | (i, sig, _) <- entries, Set.member sig crossingSigs]
  return $ Map.filterWithKey (\i _ -> Set.member i crossing) closureTable
  where
    -- a closure manifold: its signature, and the signatures that cross with it
    entry nm@(NativeManifold i _ form _) = do
      let bnds = [t | Arg _ t <- manifoldBound form]
          out = case typeFof nm of
            FunF _ o -> o
            o -> o
      sig <- sigOf bnds out
      capSigs <- sequence
        [sigOf ins o | Arg _ c <- manifoldContext form, Just (FunF ins o) <- [orNativeType c]]
      stageSigs <- case Map.lookup i stageTable of
        Just se ->
          let k = seSplit se
           in sequence [sigOf (take k bnds) (FunF (drop k bnds) out), sigOf (drop k bnds) out]
        Nothing -> return []
      return (i, sig, capSigs <> stageSigs)

-- | The types of the producers handed to @spawn, which reifies them so
-- their home pool's dispatch can run them.
collectSpawnedProducers :: SerialManifold -> [TypeF]
collectSpawnedProducers = runIdentity . surroundFoldSerialManifoldM defaultValue fw
  where
    fw :: FoldWithManifoldM Identity [TypeF] [TypeF] [TypeF] [TypeF] [TypeF] [TypeF]
    fw =
      defaultValue
        { opFoldWithNativeExprM = \orig folded ->
            let here = case orig of
                  IntrinsicN _ IntrSpawn _ [_, f] -> [typeFof f]
                  _ -> []
             in return (here <> foldlNE (<>) mempty folded)
        }

-- | Every partial application of a local function value ('PapplyP') in the
-- manifold, as the applied arguments' types and the result type (the
-- function of the remaining arguments).
collectPapplySites :: SerialManifold -> [([TypeF], TypeF)]
collectPapplySites = runIdentity . surroundFoldSerialManifoldM defaultValue fw
  where
    fw :: FoldWithManifoldM Identity [([TypeF], TypeF)] [([TypeF], TypeF)] [([TypeF], TypeF)] [([TypeF], TypeF)] [([TypeF], TypeF)] [([TypeF], TypeF)]
    fw =
      defaultValue
        { opFoldWithNativeExprM = \orig folded ->
            let here = case orig of
                  AppExeN t (PapplyP _) xs -> [(map argType xs, t)]
                  _ -> []
             in return (here <> foldlNE (<>) mempty folded)
        }
    argType (NativeArgExpr e) = typeFof e
    argType (NativeArgManifold nm) = typeFof nm

-- | Every record node in a wire form, with its fields. A record reached only
-- through a closure's captured or bound arguments -- one that no manifold
-- serializes directly -- is found here too, which is what a backend needs to
-- know it must emit that record's marshalling.
serialObjectsOfAST :: SerialAST -> [(FVar, [(Key, SerialAST)])]
serialObjectsOfAST ast = [(v, rs) | SerialObject _ _ v _ rs <- map closedLayer (wireNodes (const True) isObject [ast])]
  where
    isObject x = case x of
      SerialObject {} -> True
      _ -> False

-- | For each nested closure in the given manifolds, compute its serial wire
-- schemas: the captured (context) arg schemas, the bound (remaining) arg
-- wire forms, and the result wire form. Keyed by the closure's manifold id.
-- The native def takes @captured ++ bound@ in that order. These drive both
-- the home-pool serial dispatch wrapper (decode captured ++ bound -> call the
-- native closure -> encode result) and the reify path (encode only the
-- captured values into the wire tuple). A form that is itself a closure (an
-- argument or result of function type, a suspension among them) is rendered
-- by each language as a closure codec rather than a schema string.
computeClosureSchemas ::
  Lang -> [SerialManifold] -> MorlocMonad (Map.Map Int ([SerialAST], [SerialAST], SerialAST))
computeClosureSchemas lang sms =
  Map.fromList <$> mapM one (filter isNativeContext (concatMap collectClosureManifolds sms))
  where
    -- Only closures whose ENTIRE rendered signature is native are the
    -- reify/reflect kind this machinery serializes: the closure-body dispatch
    -- wrapper deserializes each argument packet and calls the native manifold.
    -- Any non-native parameter -- a 'Serial'/'Passthrough' arg (rendered as a
    -- raw packet pointer), including the serial half of an 'LR' arg that
    -- 'typeMofForm' expands into a serial+native pair -- means the manifold is a
    -- cross-language HOF argument handled by the pre-existing serial path, not a
    -- native closure to reify; a wrapper for it would mismatch those parameters.
    isNativeContext (NativeManifold _ _ form _) = all isNativeArg (typeMofForm form)
    isNativeArg (Arg _ (Native _)) = True
    -- A captured or bound function value (a closure, a suspension among
    -- them) is native too; it crosses reified inside this closure's tuple.
    isNativeArg (Arg _ (Function _ _)) = True
    isNativeArg _ = False

    one nm@(NativeManifold i _ form _) = do
      let ctxTs = [t | Arg _ o <- manifoldContext form, Just t <- [orNativeType o]]
          bndTs = [t | Arg _ t <- manifoldBound form]
          resT = case typeFof nm of
            FunF _ out -> out
            other -> other
      capAsts <- mapM (makeWireSerialAST i lang) ctxTs
      bndAsts <- mapM (makeWireSerialAST i lang) bndTs
      resAst <- makeWireSerialAST i lang resT
      return (i, (capAsts, bndAsts, resAst))

-- | A closure table entry rendered as plain wire schemas: captured, bound,
-- result. For a member whose runtime reads schema strings only.
closureSchemaTexts :: ([SerialAST], [SerialAST], SerialAST) -> Either MorlocError ([Text], [Text], Text)
closureSchemaTexts (caps, bnds, res) = (,,) <$> mapM schemaText caps <*> mapM schemaText bnds <*> schemaText res
  where
    schemaText s = wsConcrete <$> wireSchemaOf s

-- | The native ('R'/'LR') type carried by a context arg, or 'Nothing' for a
-- serial-only ('L') arg. Used by the closure passes to pull the captured
-- values' native types out of a manifold's context.
orNativeType :: Or TypeS TypeF -> Maybe TypeF
orNativeType (R t) = Just t
orNativeType (LR _ t) = Just t
orNativeType (L _) = Nothing

-- | The trace label of a manifold outside @--debug@ (DIAG-5): the name of
-- the morloc function it is a call of, and the source position of that
-- function's definition: the one realized in this pool's language. 'Nothing'
-- for a manifold that is not a call of a named function, which a trace does
-- not list.
makeTraceLabelLookup :: Lang -> MorlocMonad (Int -> Maybe (Text, Text))
makeTraceLabelLookup lang = do
  nameMap <- MM.gets stateName
  srcMap <- MM.gets stateSourceMap
  GMap idmap _ <- MM.gets stateSignatures
  nameSource <- MM.gets stateNameSource
  defSite <- MM.gets stateDefinitionSite
  realized <- MM.gets stateRealizedDecl
  let definition i = case (Map.lookup (i, lang) realized, Map.lookup i nameSource) of
        (Just d, _) -> Just d
        (_, Just j) | j /= i -> definition j
        _ -> Map.lookup i idmap >>= (`Map.lookup` defSite)
      position i = maybe "" id (definition i >>= (`Map.lookup` srcMap) >>= renderSrcLocForDebug)
  return $ \i -> case sanitizeManifoldName . unEVar . displayName <$> Map.lookup i nameMap of
    Just n | not (MT.null n) -> Just (n, position i)
    _ -> Nothing

-- | The @--debug@ trace label of every manifold: the morloc name it carries,
-- or else the sourced function it calls, and its call site, or for an
-- exported head (which has no call site) its definition (DIAG-5). Each
-- translator snapshots it once during 'LowerConfig' setup; an empty string
-- means the runtime omits that part.
makeManifoldDebugInfoLookup :: Lang -> MorlocMonad (Int -> (Text, Text))
makeManifoldDebugInfoLookup lang = do
  nameMap <- MM.gets stateName
  calleeMap <- MM.gets stateDebugCallee
  srcMap <- MM.gets stateSourceMap
  exports <- Set.fromList <$> MM.gets stateExports
  traceLabel <- makeTraceLabelLookup lang
  let shown = sanitizeManifoldName . unEVar . displayName
      name i = maybe "" shown (Map.lookup i nameMap <|> Map.lookup i calleeMap)
      callSite i = maybe "" id (Map.lookup i srcMap >>= renderSrcLocForDebug)
      position i = case traceLabel i of
        Just (_, def) | Set.member i exports && not (MT.null def) -> def
        _ -> callSite i
  return $ \i -> (name i, position i)
