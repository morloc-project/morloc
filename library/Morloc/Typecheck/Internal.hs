{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.Typecheck.Internal
Description : Shared typechecking machinery (unification, substitution, context)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Exports typechecking primitives shared between the frontend general
typechecker ('Morloc.Frontend.Typecheck') and any backend-specific
typecheckers: unification, context operations, substitution, fresh
variable generation, and type quantification\/unquantification.
-}
module Morloc.Typecheck.Internal
  ( (+>)
  , (++>)
  , slotSpacing

    -- * accessing state
  , newvar
  , tvarname
  , newvarRich
  , evarname
  , qualify
  , unqualify
  , headTVar
  , instanceArgHead
  , BracketReceiver (..)
  , bracketRule
  , classifyBracketReceiver
  , emptyGamma

    -- * Typeclasses
  , Applicable (..)
  , GammaIndexLike (..)

    -- * manipulating context
  , access1
  , access2
  , solveExist
  , solveExistWith
  , lookupU
  , lookupE
  , cacheSolved
  , cut
  , substitute
  , rename
  , renameEType
  , renameKindedVars
  , renameWithMap
  , cleanTypeName
  , prettyTypeU
  , prettySignature
  , prettyTypeUPair
  , isAtomicType
  , isNatExpr
  , isStrExpr
  , isRecExpr
  , isListExpr
  , isSetExpr
  , prettyConstraint
  , occursCheck
  , toExistential
  , gammaContextList
  , gammaTrimAfter

    -- * Packable wire-form lookup
  , instantiateAll
  , indexMethods
  , patternAccessibleMethod
  , structuralMethods
  , sliceMethods
  , getterMethods
  , boundMethods
  , functorMapMethod

    -- * selectors
  , selectorType
  , selectorGetter
  , selectorSetter

    -- * subtyping
  , subtype
  , expandStructuralAliases
  , expandTransparentAliases
  , structuralAliasesIn
  , structuralAliasHead
  , typeUChildren
  , mapTypeUChildren
  , unlabelU
  , headerLabels
  , labelsIn
  , traverseTypeUChildren
  , isSubtypeOf2
  , isSubtypeOfOpen
  , recheckDeferred
  , settleDeferred
  , openRigidGamma
  , openVars
  , natDeferred
  , fixedSlot
  , typeUToNatExpr
  , natExprToTypeU
  , natPositions
  , natPositionExpr
  , opaqueNats
  , opaqueSizes

    -- * primitive constraint discharge (Stage 9 of the tables refactor)
  , reduceConstraint
  , dischargeConstraints
  , normaliseSet

    -- * nat label helpers
  , collectNatVarNames
  , collectStrVarNames
  , collectRecVarNames
  , collectListVarNames
  , collectEffVarNames
  , collectEffLabels
  , applyEff

    -- * effect propagation helpers
  , topLevelEffects
  , wrapTerminalEffects

    -- * debugging
  , seeGamma
  -- debugging
  , enter
  , insetSay
  , leave
  , peak
  , peakGen
  , seeType
  ) where

import Morloc.Data.Zip (indexed, zipExact, zipPrefix, zipSame)
import qualified Data.List
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Morloc.BaseTypes as BT
import Morloc.Data.Doc
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import Morloc.Namespace.Expr
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.Namespace.Type
import qualified Morloc.Typecheck.NatSolver as NS
import qualified Morloc.Typecheck.StrSolver as SS
import qualified Morloc.Typecheck.RecSolver as RS
import qualified Morloc.Typecheck.ListSolver as LS
import qualified Morloc.Typecheck.SetSolver as SetS
import qualified Morloc.TypeEval as TE

qualify :: [TVar] -> TypeU -> TypeU
qualify vs t = foldr (\v -> ForallU v) t vs

-- | A context with nothing in it, for ordinary inference.
emptyGamma :: Gamma
emptyGamma =
  Gamma
    { gammaCounter = 0, gammaSlot = 0, gammaContext = IntMap.empty, gammaExist = Map.empty, gammaAnn = Map.empty
    , gammaSolved = Map.empty, gammaDeferred = [], gammaDeferredAt = Map.empty, gammaKindSubs = Map.empty
    , gammaEffSubs = Map.empty, gammaConstraints = [], gammaWanteds = [], gammaNestedUses = [], gammaAssumedConstraints = Nothing
    , gammaIntVals = Map.empty, gammaPendingNumLits = [], gammaPositionalReceivers = Set.empty
    , gammaRigid = Nothing, gammaRigidNats = Set.empty, gammaRigidSlots = Set.empty, gammaRigidDomain = [], gammaLabelVars = Map.empty, gammaObserved = Set.empty, gammaDefinitionLambda = Nothing, gammaScoped = Map.empty, gammaUnfolded = Set.empty
    }

-- | The type constructor at the head of a type, if it has one.
headTVar :: TypeU -> Maybe TVar
headTVar (VarU v) = Just v
headTVar (AppU t _) = headTVar t
headTVar (NamU _ v _ _) = Just v
headTVar (ForallU _ t) = headTVar t
headTVar _ = Nothing

-- | The head of argument @pos@ of an instance method's type: the
-- container an instance of a class over a type constructor is for.
instanceArgHead :: Int -> EType -> Maybe TVar
instanceArgHead pos et = case snd (unqualify (etype et)) of
  FunU args _ -> listToMaybe (drop pos args) >>= headTVar
  _           -> Nothing

-- | What may serve a bracket step's receiver, in the order tried: a
-- user-declared walker over the structural classes.
indexMethods, sliceMethods, getterMethods, boundMethods, structuralMethods :: [ArgMethod]
indexMethods = [patternAccessibleMethod, indexableMethod]
sliceMethods = patternAccessibleMethod : sliceableMethods
structuralMethods = indexableMethod : sliceableMethods
getterMethods = [patternAccessibleMethod]
boundMethods = [ArgMethod (ClassName "IndexLike") (EV "__to_index__") 0]

indexableMethod :: ArgMethod
indexableMethod = ArgMethod (ClassName "Indexable") (EV "__access_index__") 1

sliceableMethods :: [ArgMethod]
sliceableMethods =
  [ ArgMethod (ClassName "Sliceable") (EV "__get_slice__") 3
  , ArgMethod (ClassName "SliceableDim") (EV "__get_slice_dim__") 3
  ]

functorMapMethod :: ArgMethod
functorMapMethod = ArgMethod (ClassName "Functor") (EV "map") 1

patternAccessibleMethod :: ArgMethod
patternAccessibleMethod = ArgMethod (ClassName "PatternAccessible") (EV BT.extractPatternMethod) 2

-- | PAT-5: for a bracket step, what its receiver needs (for diagnostics),
-- the receiver's position in the step's function type, and the instance
-- methods, with their receiver positions, that can supply it.
bracketRule :: Pattern -> Maybe (MDoc, Int, [ArgMethod])
bracketRule PatternBracketIndex = Just ("an Indexable", 1, indexMethods)
bracketRule PatternBracketSlice = Just ("a Sliceable or SliceableDim", 3, sliceMethods)
bracketRule _ = Nothing

data BracketReceiver
  = ReceiverUndetermined -- ^ nothing has fixed the receiver yet (POLY-6)
  | ReceiverNative       -- ^ a list, or an IFile over a bracketable type
  | ReceiverInstance     -- ^ reached through an instance of the step's classes
  | ReceiverNone
  deriving (Eq, Show)

-- | PAT-5: classify a bracket step's receiver, given the containers the
-- step's instances are for. The alias chain is walked outermost first, so
-- the first list, IFile or instance head found decides.
classifyBracketReceiver :: Scope -> [TVar] -> TypeU -> BracketReceiver
classifyBracketReceiver scope heads rcv = case appHead rcv of
  ExistU {} -> ReceiverUndetermined
  _ -> go (TE.aliasChain scope rcv)
  where
    appHead (AppU t _) = appHead t
    appHead t = t
    go [] = ReceiverNone
    go (t : ts) = case headTVar t of
      Just v
        | v == BT.list -> ReceiverNative
        | v == BT.ifileVar -> case t of
            AppU _ (inner : _)
              | classifyBracketReceiver scope heads inner /= ReceiverNone -> ReceiverNative
            _ -> ReceiverNone
        | v `elem` heads -> ReceiverInstance
      _ -> go ts

unqualify :: TypeU -> ([TVar], TypeU)
unqualify (ForallU v (unqualify -> (vs, t))) = (v : vs, t)
unqualify t = ([], t)

toExistential :: Gamma -> TypeU -> (Gamma, TypeU)
toExistential g0 (unqualify -> (vs0, t0)) = f g0 vs0 t0
  where
    f g [] t = (g, t)
    f g (v : vs) t =
      let (g', newVar) = newvar ("cls_" <> unTVar v <> "_") g
       in f g' vs (substituteTVar v newVar t)

class Applicable a where
  apply :: Gamma -> a -> a

----------------------------------------------------------------------
-- Cross-kind function reduction (Stage 9)
----------------------------------------------------------------------

-- | Walk a Rec extension chain and collect (key, type) fields. Returns
-- Nothing if the chain doesn't terminate cleanly in RecEmptyU (free
-- row variable, unsolved Rec operator).
collectGroundRec :: TypeU -> Maybe [(Text, TypeU)]
collectGroundRec RecEmptyU = Just []
collectGroundRec (RecExtendU k t rest) = ((k, t):) <$> collectGroundRec rest
collectGroundRec _ = Nothing

-- | Reduce @Keys r@ when @r@ is a ground Rec. Returns a SetLitU of the
-- key names; otherwise leaves the form symbolic for solver-time deferral.
reduceKeys :: TypeU -> TypeU
reduceKeys r = case collectGroundRec r of
  Just fs -> SetLitU [StrLitU k | (k, _) <- fs]
  Nothing -> KeysU r

-- | Reduce @ListToSet l@ when @l@ is a ground list literal.
reduceListToSet :: TypeU -> TypeU
reduceListToSet (ListLitU es) = SetLitU (dedupSorted es)
  where
    dedupSorted = go . map normalise
    normalise t = t
    go [] = []
    go (x:xs) = x : go (filter (/= x) xs)
reduceListToSet l = ListToSetU l

-- | Reduce @Size c@ when @c@ is ground.
reduceSize :: TypeU -> TypeU
reduceSize (ListLitU es) = NatLitU (toInteger (length es))
reduceSize (SetLitU es) = NatLitU (toInteger (length es))
reduceSize SetEmptyU = NatLitU 0
reduceSize r@(RecExtendU _ _ _) = case collectGroundRec r of
  Just fs -> NatLitU (toInteger (length fs))
  Nothing -> SizeU r
reduceSize RecEmptyU = NatLitU 0
reduceSize c = SizeU c

-- | Reduce @ProjectField r f@ when both are ground.
reduceProjectField :: TypeU -> TypeU -> TypeU
reduceProjectField r (StrLitU name) = case collectGroundRec r of
  Just fs -> case lookup name fs of
    Just t -> t
    Nothing -> ProjectFieldU r (StrLitU name)
  Nothing -> ProjectFieldU r (StrLitU name)
reduceProjectField r f = ProjectFieldU r f

-- | Reduce @Singleton k v@ when the key is a Str literal: a one-field
-- Rec extension of the empty Rec. Defers when the key is still a
-- variable.
reduceRecSingleton :: TypeU -> TypeU -> TypeU
reduceRecSingleton (StrLitU k) v = RecExtendU k v RecEmptyU
reduceRecSingleton k v = RecSingletonU k v

-- | Extract a list of ground Str literals from a TypeU, if possible.
-- Returns Just on a fully-ground @ListLitU@ of @StrLitU@ values, Nothing
-- otherwise.
collectGroundStrList :: TypeU -> Maybe [Text]
collectGroundStrList (ListLitU es) = traverse asStrLit es
  where
    asStrLit (StrLitU s) = Just s
    asStrLit _ = Nothing
collectGroundStrList _ = Nothing

-- | Reduce @r # l@ to a Rec containing only the fields of @r@ whose
-- names appear in @l@. Both operands must be ground; otherwise leaves
-- the form symbolic.
--
-- Result fields follow the order of @l@, not of @r@: a projection is
-- also a reordering, and the runtime kernels behave that way already
-- (pyarrow's @t.select(names)@ and the C++ column gather both emit the
-- requested order). A key of @l@ absent from @r@ contributes nothing;
-- the Subset constraint emitted alongside is what rejects it.
-- Keep the first occurrence of each key. A Rec cannot hold a field twice, so
-- a repeated key in a projection list must not build one.
nubOrd' :: [Text] -> [Text]
nubOrd' = go Set.empty
  where
    go _ [] = []
    go seen (k : ks)
      | Set.member k seen = go seen ks
      | otherwise = k : go (Set.insert k seen) ks

reduceRecRestrict :: TypeU -> TypeU -> TypeU
reduceRecRestrict r l = case (collectGroundRec r, collectGroundStrList l) of
  (Just fs, Just keys) ->
    let kept = [(k, t) | k <- nubOrd' keys, Just t <- [lookup k fs]]
    in foldr (\(k, t) rest -> RecExtendU k t rest) RecEmptyU kept
  _ -> RecRestrictU r l

-- | Reduce @r - l@ to a Rec containing every field of @r@ whose name is
-- not in @l@. Drop-of-absent is benign (no constraint required).
reduceRecDiffList :: TypeU -> TypeU -> TypeU
reduceRecDiffList r l = case (collectGroundRec r, collectGroundStrList l) of
  (Just fs, Just keys) ->
    let kept = [(k, t) | (k, t) <- fs, k `notElem` keys]
    in foldr (\(k, t) rest -> RecExtendU k t rest) RecEmptyU kept
  _ -> RecDiffListU r l

-- | Reduce @r1 + r2@ when both are ground Recs to a single literal Rec.
-- Conflicting keys (same name on both sides with different types) are
-- preserved as-is in the symbolic form so the existing RecSolver
-- contradiction path produces a clear error. When one side is symbolic
-- (a row variable, etc.) the form stays @RecUnionU@.
reduceRecUnion :: TypeU -> TypeU -> TypeU
reduceRecUnion a b = case (collectGroundRec a, collectGroundRec b) of
  (Just fa, Just fb)
    | not anyOverlap ->
        foldr (\(k, t) rest -> RecExtendU k t rest) RecEmptyU (fa ++ fb)
    where
      keysA = map fst fa
      keysB = map fst fb
      anyOverlap = any (`elem` keysB) keysA
  _ -> RecUnionU a b

----------------------------------------------------------------------
-- Generic constraint discharge (Stage 9)
----------------------------------------------------------------------

-- | Reduce a primitive constraint to one of three outcomes:
--
-- - @Right Nothing@: discharged (constraint is satisfied).
-- - @Right (Just c)@: still defers; @c@ is the reduced form to keep
--   in the gamma queue. The reduced form is at least as
--   informative as the input.
-- - @Left msg@: contradicts; constraint cannot be satisfied.
--
-- Typeclass constraints ('Constraint cls ts') aren't handled here -
-- they pass through unchanged and are left for the typeclass-discharge
-- machinery elsewhere.
reduceConstraint :: Constraint -> Either Text (Maybe Constraint)
reduceConstraint c@(Constraint _ _) = Right (Just c)
reduceConstraint (CMember a s) = case (a, normaliseSet s) of
  (_, SetEmptyU) -> Left "Member: element required in empty set"
  (StrLitU x, SetLitU es)
    | StrLitU x `elem` es -> Right Nothing
    | all isStrLit es -> Left ("Member: '" <> x <> "' not in literal set")
    | otherwise -> Right (Just (CMember a (SetLitU es)))
  (_, s') -> Right (Just (CMember a s'))
  where
    isStrLit (StrLitU _) = True
    isStrLit _ = False
reduceConstraint (CSubset a b) = case (normaliseSet a, normaliseSet b) of
  (SetEmptyU, _) -> Right Nothing
  (SetLitU [], _) -> Right Nothing
  (SetLitU es, SetLitU bs)
    | all (`elem` bs) es -> Right Nothing
    | all isStrLit es && all isStrLit bs ->
        let missing = [e | e <- es, e `notElem` bs]
        in Left ("Subset: literal set missing " <> showStrLits missing)
    | otherwise -> Right (Just (CSubset (SetLitU es) (SetLitU bs)))
  (a', b') -> Right (Just (CSubset a' b'))
  where
    isStrLit (StrLitU _) = True
    isStrLit _ = False
    showStrLits xs = MT.intercalate ", " ["'" <> n <> "'" | StrLitU n <- xs]
reduceConstraint (CDisjoint a b) = case (normaliseSet a, normaliseSet b) of
  (SetEmptyU, _) -> Right Nothing
  (_, SetEmptyU) -> Right Nothing
  (SetLitU [], _) -> Right Nothing
  (_, SetLitU []) -> Right Nothing
  (SetLitU as, SetLitU bs)
    | any isStrLit overlap ->
        Left ("Disjoint: shared element(s) " <> showStrLits overlap)
    | null overlap && all isStrLit as && all isStrLit bs -> Right Nothing
    | otherwise -> Right (Just (CDisjoint (SetLitU as) (SetLitU bs)))
    where
      overlap = [x | x <- as, x `elem` bs]
  (a', b') -> Right (Just (CDisjoint a' b'))
  where
    isStrLit (StrLitU _) = True
    isStrLit _ = False
    showStrLits xs = MT.intercalate ", " ["'" <> n <> "'" | StrLitU n <- xs]

-- | Aggressive ground-form normalisation for set expressions only.
-- Non-set inputs return unchanged. Used by constraint reduction to
-- canonicalise both sides before structural checks.
normaliseSet :: TypeU -> TypeU
normaliseSet SetEmptyU = SetEmptyU
normaliseSet (SetLitU es) = SetLitU (dedupOrdered es)
  where
    dedupOrdered = go []
    go acc [] = reverse acc
    go acc (x:xs) = if x `elem` acc then go acc xs else go (x:acc) xs
normaliseSet (SetUnionU a b) = case (normaliseSet a, normaliseSet b) of
  (SetEmptyU, x) -> x
  (x, SetEmptyU) -> x
  (SetLitU as, SetLitU bs) ->
    let combined = as ++ [x | x <- bs, x `notElem` as]
    in SetLitU combined
  (a', b') -> SetUnionU a' b'
normaliseSet (SetInterU a b) = case (normaliseSet a, normaliseSet b) of
  (SetEmptyU, _) -> SetEmptyU
  (_, SetEmptyU) -> SetEmptyU
  (SetLitU as, SetLitU bs) | all isStrLitE (as <> bs) -> SetLitU [x | x <- as, x `elem` bs]
  (a', b') -> SetInterU a' b'
normaliseSet (SetDiffU a b) = case (normaliseSet a, normaliseSet b) of
  (SetEmptyU, _) -> SetEmptyU
  (x, SetEmptyU) -> x
  (SetLitU as, SetLitU bs) | all isStrLitE (as <> bs) -> SetLitU [x | x <- as, x `notElem` bs]
  (a', b') -> SetDiffU a' b'
normaliseSet t = t

isStrLitE :: TypeU -> Bool
isStrLitE (StrLitU _) = True
isStrLitE _ = False

-- | Walk gammaConstraints, discharging each obligation against the final
-- substitution. The algorithm has three outcomes per constraint:
--
--   1. @apply g c@ then @reduceConstraint@ returns 'Right Nothing'
--      (fully decided as true): drop it.
--   2. Returns 'Left msg' (contradiction): the whole pass fails with
--      the first contradiction.
--   3. Returns 'Right (Just c')' (still deferred - typically because a
--      row variable, list variable, etc., is not yet ground): the
--      constraint is checked against @gammaAssumedConstraints@. If
--      @c'@ is identical (after applying gamma) to one of the
--      assumptions, the obligation is "subsumed" by what the current
--      function's signature already declared, and we drop it.
--      Otherwise we either keep it for a later pass (if the algorithm
--      is being run mid-typecheck) or report it as an unsolved-
--      constraint error (if we are at end-of-typecheck).
--
-- Constraint propagation algorithm. A function body is allowed to use
-- any constraint that the function's signature has declared. When the
-- body invokes another function whose signature carries an obligation,
-- the obligation is renamed to fresh per-call names and queued. After
-- the body's gamma has solved everything that *can* be solved at this
-- function's level, a leftover obligation is one of two things:
--
--   * Equivalent (after apply) to a declared assumption - meaning the
--     caller has already promised this. We discharge it: the obligation
--     is the caller's promise.
--   * Not equivalent to anything - meaning the body needs more than the
--     signature declares. That is a real error: the user must add the
--     missing constraint to the function's @=>@ clause (or change the
--     body so the constraint is no longer needed).
--
-- This is essentially the same shape as Haskell's "missing class
-- constraint" diagnostic, restricted to morloc's primitive Member /
-- Subset / Disjoint forms. Equivalence is structural after gamma
-- application - two constraints are subsumed when their applied forms
-- are exactly @==@. We do not attempt logical implication (e.g.,
-- @CSubset a b /\ CSubset b c => CSubset a c@); subsumption is the
-- conservative-but-decidable approximation.
dischargeConstraints :: Scope -> Gamma -> Either MDoc Gamma
dischargeConstraints scope g = case go (gammaConstraints g) [] of
  Left msg -> Left (pretty msg)
  Right kept -> Right (g { gammaConstraints = kept })
  where
    -- | An obligation is subsumed by an assumption when the two are
    -- structurally equal after applying the same gamma to both. The
    -- assumption already had gamma applied (via @apply g a@), so the
    -- obligation must be applied symmetrically before comparison.
    -- @Nothing@ in the assumption slot (top-level had no signature)
    -- means there are no assumptions to subsume against.
    assumed :: [Constraint]
    assumed = case gammaAssumedConstraints g of
      Just cs -> map (apply g) cs
      Nothing -> []

    -- | A constraint @c@ is subsumed iff @c == a@ for some assumption
    -- @a@. Direct equality is sufficient because both sides have
    -- already been ground out by gamma application.
    subsumed :: Constraint -> Bool
    subsumed c = c `elem` assumed

    -- A constraint can name a type alias -- `Subset {"b"} (Keys Cols)`
    -- comes from `Restrict Cols ['b]`. The set reducers work on literals,
    -- so the alias has to be expanded first or the constraint can never
    -- discharge.
    expandC c = case c of
      Constraint n ts -> Constraint n (map expandT ts)
      CMember a b -> CMember (expandT a) (expandT b)
      CSubset a b -> CSubset (expandT a) (expandT b)
      CDisjoint a b -> CDisjoint (expandT a) (expandT b)
    expandT t = maybe t id (TE.reduceTypeLeaves scope t)

    go [] acc = Right (reverse acc)
    -- apply, then expand aliases, then apply again: the second pass is
    -- what lets `Keys` reduce now that its operand is a literal record.
    go (c:cs) acc = case reduceConstraint (apply g (expandC (apply g c))) of
      Left msg -> Left msg
      Right Nothing -> go cs acc
      Right (Just c')
        | subsumed c' -> go cs acc
        | otherwise   -> go cs (c':acc)

----------------------------------------------------------------------

-- | Substitute solved effect variables from 'gammaEffSubs' through an
-- effect set, then normalize. Mirrors the NatVarU 'apply' lookup but for
-- the EffectVar namespace; recurses so a tail solved to another open row
-- is fully expanded.
applyEff :: Gamma -> EffectSet -> EffectSet
applyEff g = normalizeEffectSet . go
  where
    go e@(EffectSet _) = e
    go (EffectVar v) = case Map.lookup v (gammaEffSubs g) of
      Just e -> go e
      Nothing -> EffectVar v
    go (EffectUnion a b) = EffectUnion (go a) (go b)

-- | Top-level effects of a type, or the empty set if not an EffectU.
topLevelEffects :: TypeU -> EffectSet
topLevelEffects (EffectU effs _) = effs
topLevelEffects _ = emptyEffectSet

-- | Wrap the terminal output of a (possibly curried) function type with
-- effects. For a non-function type, wraps directly. Uses 'mkEffectU' so
-- an empty set is a no-op and nested EffectU flatten.
wrapTerminalEffects :: EffectSet -> TypeU -> TypeU
wrapTerminalEffects effs (FunU as b) = FunU as (wrapTerminalEffects effs b)
wrapTerminalEffects effs t           = mkEffectU effs t

-- | Apply a context to a type (See Dunfield Figure 8).
instance Applicable TypeU where
  -- [G]a = a
  apply g (VarU v) =
    -- FIXME: very wrong - only works because of my renaming scheme
    case lookupU v g of
      (Just t') -> t'
      Nothing -> VarU v
  apply g (NatVarU v) = case Map.lookup (v, KindNat) (gammaKindSubs g) of
    Just t -> t
    Nothing -> NatVarU v
  apply g (IntVarU v) = case Map.lookup (v, KindInt) (gammaKindSubs g) of
    Just t -> t
    Nothing -> IntVarU v
  -- [G](A->B) = ([G]A -> [G]B)
  apply g (FunU ts t) = FunU (map (apply g) ts) (apply g t)
  apply g (AppU t ts) = case apply g t of
    -- A partial-applied existential solution gets substituted into an
    -- AppU head (@f -> AppU Vector [n]@ plus outer @AppU f [a]@),
    -- producing a nested @AppU (AppU Vector [n]) [a]@. Re-flatten to
    -- the canonical shape so downstream code (codegen, weave,
    -- evaluateStep) only ever sees the flat form.
    AppU h innerArgs -> AppU h (innerArgs ++ map (apply g) ts)
    t' -> AppU t' (map (apply g) ts)
  -- [G]ForallU a.a = forall a. [G]a
  apply g (ForallU v a) =
    -- FIXME: VERY WRONG
    case lookupU v g of
      (Just _) -> apply g a
      Nothing -> ForallU v (apply g a)
  -- [G[a=t]]a = [G[a=t]]t
  apply g (ExistU v (ts, tc) (rs, rc)) =
    case lookupU v g of
      -- FIXME: this seems problematic - do I keep the previous parameters or the new ones?
      (Just t') -> apply g t' -- reduce an existential; strictly smaller term
      Nothing -> ExistU v (map (apply g) ts, tc) (map (second (apply g)) rs, rc)
  apply g (NamU o n ps rs) = NamU o n (map (apply g) ps) [(k, apply g t) | (k, t) <- rs]
  apply g (EffectU effs t) = mkEffectU (applyEff g effs) (apply g t)
  apply g (OptionalU t) = OptionalU (apply g t)
  apply _ t@(NatLitU _) = t
  apply g (NatAddU a b) = NatAddU (apply g a) (apply g b)
  apply g (NatMulU a b) = NatMulU (apply g a) (apply g b)
  apply g (NatSubU a b) = NatSubU (apply g a) (apply g b)
  apply g (NatDivU a b) = NatDivU (apply g a) (apply g b)
  apply _ t@NatVoidU = t
  apply g (StrVarU v) = case Map.lookup (v, KindStr) (gammaKindSubs g) of
    Just t -> apply (g {gammaKindSubs = Map.delete (v, KindStr) (gammaKindSubs g)}) t
    Nothing -> StrVarU v
  apply _ t@(StrLitU _) = t
  apply g (StrConcatU a b) = StrConcatU (apply g a) (apply g b)
  apply _ t@StrVoidU = t
  apply g (RecVarU v) = case Map.lookup (v, KindRec) (gammaKindSubs g) of
    Just t -> apply (g {gammaKindSubs = Map.delete (v, KindRec) (gammaKindSubs g)}) t
    Nothing -> RecVarU v
  apply _ t@RecEmptyU = t
  apply g (RecExtendU k a b) = RecExtendU k (apply g a) (apply g b)
  apply g (RecUnionU a b) = reduceRecUnion (apply g a) (apply g b)
  -- A literal key list matches 'RecDiffU', which is more specific than the
  -- 'RecDiffListU' clause below, so the reduction has to happen here too.
  -- Recursing without reducing would leave every ground @r - f@ symbolic.
  apply g (RecDiffU a ks) =
    reduceRecDiffList (apply g a) (LitU (LList (map (LitU . LStr) ks)))
  apply g (RecIntersectU a b) = RecIntersectU (apply g a) (apply g b)
  apply g (RecRestrictU a b) = reduceRecRestrict (apply g a) (apply g b)
  apply g (RecDiffListU a b) = reduceRecDiffList (apply g a) (apply g b)
  apply _ t@RecVoidU = t
  -- List- and Set-kinded variables look up under (KindList KindStr) and
  -- (KindSet KindStr) respectively, matching how their solutions are
  -- inserted by the list/set solvers.
  apply g (ListVarU v) = case Map.lookup (v, KindList KindStr) (gammaKindSubs g) of
    Just t -> apply (g {gammaKindSubs = Map.delete (v, KindList KindStr) (gammaKindSubs g)}) t
    Nothing -> ListVarU v
  apply g (ListLitU es) = ListLitU (map (apply g) es)
  apply g (ListAppU a b) = ListAppU (apply g a) (apply g b)
  apply _ t@ListVoidU = t
  apply g (SetVarU v) = case Map.lookup (v, KindSet KindStr) (gammaKindSubs g) of
    Just t -> apply (g {gammaKindSubs = Map.delete (v, KindSet KindStr) (gammaKindSubs g)}) t
    Nothing -> SetVarU v
  apply _ t@SetEmptyU = t
  apply g (SetLitU es) = SetLitU (map (apply g) es)
  apply g (SetUnionU a b) = SetUnionU (apply g a) (apply g b)
  apply g (SetInterU a b) = SetInterU (apply g a) (apply g b)
  apply g (SetDiffU a b) = SetDiffU (apply g a) (apply g b)
  apply _ t@SetVoidU = t
  -- Cross-kind functions: recurse into operands first, then attempt
  -- ground-form reduction. When the operand is fully ground these
  -- reduce to a concrete value of the result kind; otherwise they
  -- stay symbolic and propagate.
  apply g (KeysU r) = reduceKeys (apply g r)
  apply g (ListToSetU l) = reduceListToSet (apply g l)
  apply g (SizeU c) = reduceSize (apply g c)
  apply g (ProjectFieldU r f) = reduceProjectField (apply g r) (apply g f)
  apply g (RecSingletonU k v) = reduceRecSingleton (apply g k) (apply g v)
  apply g (LabeledU n t) = LabeledU n (apply g t)

instance Applicable EType where
  apply g e =
    e
      { etype = apply g (etype e)
      , econs = Set.map (applyConstraint g) (econs e)
      }
    where
      applyConstraint g' (Constraint cls ts) = Constraint cls (map (apply g') ts)
      applyConstraint g' (CMember a s) = CMember (apply g' a) (apply g' s)
      applyConstraint g' (CSubset a b) = CSubset (apply g' a) (apply g' b)
      applyConstraint g' (CDisjoint a b) = CDisjoint (apply g' a) (apply g' b)

instance Applicable Constraint where
  apply g (Constraint cls ts) = Constraint cls (map (apply g) ts)
  apply g (CMember a s) = CMember (apply g a) (apply g s)
  apply g (CSubset a b) = CSubset (apply g a) (apply g b)
  apply g (CDisjoint a b) = CDisjoint (apply g a) (apply g b)

instance Applicable Gamma where
  apply g1 g2 =
    g2
      { gammaContext = IntMap.map f (gammaContext g2)
      , gammaSolved = Map.map (apply g1) (gammaSolved g2)
      , gammaKindSubs = Map.map (apply g1) (gammaKindSubs g2)
      , gammaEffSubs = Map.map (applyEff g1) (gammaEffSubs g2)
      , gammaConstraints = map (apply g1) (gammaConstraints g2)
      , gammaWanteds = [w {wPred = apply g1 (wPred w)} | w <- gammaWanteds g2]
      }
    where
      f :: GammaIndex -> GammaIndex
      f (AnnG v t) = AnnG v (apply g1 t)
      f (ExistG v (ps, pc) (rs, rc)) = ExistG v (map (apply g1) ps, pc) (map (second (apply g1)) rs, rc)
      f (SolvedG v t) = SolvedG v (apply g1 t)
      f x = x

class GammaIndexLike a where
  index :: a -> GammaIndex

instance GammaIndexLike GammaIndex where
  index = id

instance GammaIndexLike TypeU where
  index (ExistU t (ts, tc) (rs, rc)) = ExistG t (ts, tc) (rs, rc)
  index t = error $ "Can only index ExistT, found: " <> show t

instance GammaIndexLike TVar where
  index v = ExistG v ([], Open) ([], Open)

-- | Slot spacing between consecutive entries added by (+>).
-- Leaves room for solveExistWith to insert entries in between, and for
-- nested articulations to subdivide that room again.
slotSpacing :: Int
slotSpacing = 2 ^ (32 :: Int)

-- | Prepend an entry to the context (newest position).
(+>) :: (GammaIndexLike a) => Gamma -> a -> Gamma
(+>) g x =
  let gi = index x
      s = gammaSlot g
  in g { gammaSlot = s + slotSpacing
       , gammaContext = IntMap.insert s gi (gammaContext g)
       , gammaExist = case gi of
           ExistG v _ _ -> Map.insert v s (gammaExist g)
           _ -> gammaExist g
       , gammaAnn = indexAnn s gi (gammaAnn g)
       }

-- | Add multiple entries: last element of list becomes newest (highest slot).
(++>) :: (GammaIndexLike a) => Gamma -> [a] -> Gamma
(++>) g xs = foldl' (+>) g xs

isSubtypeOf2 :: Scope -> TypeU -> TypeU -> Bool
isSubtypeOf2 scope a b = case subtype scope a b emptyGamma of
  (Left _) -> False
  (Right _) -> True

-- | Like 'isSubtypeOf2', but with the existentials of both sides declared so
-- the comparison may solve them. 'isSubtypeOf2' starts from an empty gamma,
-- where an existential has no entry and so can never be instantiated: a type
-- that is only partly determined fails against every candidate. That is the
-- right answer for a test of "are these already compatible" and the wrong one
-- for "could this candidate apply", which is what instance selection asks.
isSubtypeOfOpen :: Scope -> TypeU -> TypeU -> Bool
isSubtypeOfOpen scope a b =
  let exists = [t | t@ExistU{} <- Set.toList (Set.union (free a) (free b))]
      (g1, b') = openForalls b (emptyGamma ++> exists)
   in case subtype scope a b' g1 of
        (Left _) -> False
        (Right _) -> True

-- | Replace every leading universal with an existential. The ordinary
-- subtype rule keeps a universal on the RIGHT rigid, which is correct for
-- "is this as general as that" and wrong for "could this apply here": the
-- occurrence type of a class method is its own most general form until
-- something downstream pins it, and no instance is ever a subtype of that.
openForalls :: TypeU -> Gamma -> (Gamma, TypeU)
openForalls (ForallU v t) g = openForalls (substitute v t) (g +> v)
openForalls t g = (g, t)

-- | Subtype-compare two types after exhausting any 'type'-alias reduction.
-- 'newtype' is opaque to 'reduceType' (returns Nothing), so two distinct
-- newtypes -- or a newtype vs. its wire-parent -- are nominally distinct
-- and fail to compare here. Transparent 'type' aliases substitute through
-- freely, so an alias chain collapses to its base before structural
-- comparison resumes.
subtypeEvaluated :: Scope -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
subtypeEvaluated scope t1 t2 g = case (TE.reduceType scope t1, TE.reduceType scope t2) of
  (Just t1', _) -> subtype scope t1' t2 g
  (_, Just t2') -> subtype scope t1 t2' g
  _ -> Left $ "Cannot compare types" <+> pretty t1 <+> "and" <+> pretty t2

subtypeError :: TypeU -> TypeU -> MDoc -> Either MDoc a
subtypeError t1 t2 msg =
  Left $
    "Subtype error:" <+> msg
      <> "\n  "
      <> prettyTypeU t1 <+> "<:" <+> prettyTypeU t2

-- | Bind an effect-row tail variable to an effect set in 'gammaEffSubs'.
-- Mirrors nat-variable solving (occurs-check, then insert). The set is
-- reduced through the current gamma first so we never store a stale or
-- self-referential row.
solveEff :: TVar -> EffectSet -> Gamma -> Either MDoc Gamma
solveEff v s g =
  let s' = applyEff g s
   in if v `elem` effectSetVars s'
        then
          Left $
            "Infinite effect row:" <+> pretty v
              <+> "occurs in" <+> prettyEffectSet s'
        else Right g {gammaEffSubs = Map.insert v s' (gammaEffSubs g)}

-- | Subtype/unify two effect rows for @\<e1\> i1 \<: \<e2\> i2@. An
-- effect row carries at most one tail variable. A closed row uses
-- subsumption (label subset: fewer effects are usable where more are
-- expected); an open row solves its tail variable so the rows agree.
-- The empty row is a row like any other and is included in every row.
-- Once the rows are reconciled, recurse on the carried inner types.
subtypeEffRows ::
  Scope -> EffectSet -> EffectSet -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
subtypeEffRows scope e1 e2 i1 i2 g =
  let e1' = applyEff g e1
      e2' = applyEff g e2
      (l1, vs1) = effectSetParts e1'
      (l2, vs2) = effectSetParts e2'
      lhs = EffectU e1' i1
      rhs = EffectU e2' i2
      recurse g' = subtype scope (apply g' i1) (apply g' i2) g'
      -- Effect-coverage failure message. The subtype code has no
      -- MorlocMonad access, so it cannot look up per-label
      -- escapability. `checkEffectCoverage` in Typecheck.hs produces
      -- a richer, escapability-aware version of this message for the
      -- coverage-check path; here we keep the general fixes.
      missingMsg missing =
        "body performs effect(s)"
          <+> renderEffectLabels missing
          <+> "not in the declared type."
          <+> "Fix by declaring the missing effect(s) in the signature."
          <> if Set.member "Err" missing
               then
                 "\n  Escapable effects may alternatively be handled locally"
                 <+> "with a handler function;"
                 <+> "@catch specifically discharges Err."
               else ""
   in case (Set.toList vs1, Set.toList vs2) of
        -- closed <: closed : effect subsumption
        ([], []) ->
          if Set.isSubsetOf l1 l2
            then subtype scope i1 i2 g
            else
              subtypeError lhs rhs (missingMsg (Set.difference l1 l2))
        -- left open <: closed : l1 must fit, solve the tail to the remainder
        ([t1], []) ->
          if Set.isSubsetOf l1 l2
            then solveEff t1 (EffectSet (Set.difference l2 l1)) g >>= recurse
            else
              subtypeError lhs rhs (missingMsg (Set.difference l1 l2))
        -- closed <: right open : the labels the right row does not name
        -- must come from its tail, so solve the tail to that remainder. The
        -- remainder is a lower bound on the tail; when it is empty (the left
        -- row is <> or already covered) there is nothing to record, and the
        -- tail stays open for a later constraint to solve.
        ([], [t2]) ->
          let remainder = Set.difference l1 l2
           in if Set.null remainder
                then recurse g
                else solveEff t2 (EffectSet remainder) g >>= recurse
        -- open <: open
        ([t1], [t2])
          -- shared tail variable: the tails cancel, subsumption on labels
          | t1 == t2 ->
              if Set.isSubsetOf l1 l2
                then subtype scope i1 i2 g
                else
                  subtypeError lhs rhs (missingMsg (Set.difference l1 l2))
          -- distinct tails: solve the left tail to (l2 \ l1) | t2
          | Set.isSubsetOf l1 l2 ->
              solveEff
                t1
                (unionEffectSet (EffectSet (Set.difference l2 l1)) (EffectVar t2))
                g
                >>= recurse
          | otherwise ->
              subtypeError lhs rhs (missingMsg (Set.difference l1 l2))
        -- more than one tail variable in a row is unsupported
        _ ->
          subtypeError lhs rhs
            "an effect row may contain at most one effect variable"
  where
    renderEffectLabels s
      | Set.null s = "<>"
      | otherwise = "<" <> hcat (punctuate ", " (map pretty (Set.toList s))) <> ">"

-- Nat expression helpers for SOP-based comparison
isNatExpr :: TypeU -> Bool
isNatExpr (NatVarU _) = True
isNatExpr (IntVarU _) = True
isNatExpr (NatLitU _) = True
isNatExpr (NatAddU _ _) = True
isNatExpr (NatMulU _ _) = True
isNatExpr (NatSubU _ _) = True
isNatExpr (NatDivU _ _) = True
isNatExpr NatVoidU = True
isNatExpr _ = False

typeUToNatExpr :: TypeU -> Maybe NS.NatExpr
typeUToNatExpr (NatVarU v) = Just (NS.NatVar v)
typeUToNatExpr (IntVarU v) = Just (NS.IntVar v)
typeUToNatExpr (NatLitU n) = Just (NS.NatLit n)
typeUToNatExpr (NatAddU a b) = NS.NatAdd <$> typeUToNatExpr a <*> typeUToNatExpr b
typeUToNatExpr (NatMulU a b) = NS.NatMul <$> typeUToNatExpr a <*> typeUToNatExpr b
typeUToNatExpr (NatSubU a b) = NS.NatSub <$> typeUToNatExpr a <*> typeUToNatExpr b
typeUToNatExpr (NatDivU a b) = NS.NatDiv <$> typeUToNatExpr a <*> typeUToNatExpr b
typeUToNatExpr (VarU v) = Just (NS.NatVar v)
typeUToNatExpr (ExistU v _ _) = Just (NS.NatVar v)
typeUToNatExpr _ = Nothing

-- | The Nat expressions that fill a position of a type: each arithmetic
-- node whose parent is not arithmetic.
natPositions :: TypeU -> [TypeU]
natPositions t = case t of
  OpU op _ | op `elem` [OpNatAdd, OpNatSub, OpNatMul, OpNatDiv] -> [t]
  -- An Int fills only a Nat position, so it must be a natural there.
  IntVarU _ -> [t]
  _ -> concatMap natPositions (typeUChildren t)

-- | A Nat position as an expression for its KIND-4 check: like
-- 'typeUToNatExpr', but a size (@Size r@), which has no arithmetic form, is
-- an opaque natural named for it, so that the position is still checked.
natPositionExpr :: TypeU -> Maybe NS.NatExpr
natPositionExpr t = case t of
  SizeU _ -> Just (NS.NatVar (TV (opaquePrefix <> MT.pack (show t))))
  NatAddU a b -> NS.NatAdd <$> natPositionExpr a <*> natPositionExpr b
  NatMulU a b -> NS.NatMul <$> natPositionExpr a <*> natPositionExpr b
  NatSubU a b -> NS.NatSub <$> natPositionExpr a <*> natPositionExpr b
  NatDivU a b -> NS.NatDiv <$> natPositionExpr a <*> natPositionExpr b
  _ -> typeUToNatExpr t

-- | The opaque naturals of an expression from 'natPositionExpr'. They stand
-- for any value, so a check holds them rigid.
opaqueNats :: NS.NatExpr -> Set.Set TVar
opaqueNats = Set.filter (\(TV v) -> opaquePrefix `MT.isPrefixOf` v) . NS.freeNatVars

opaquePrefix :: MT.Text
opaquePrefix = "#opaque "

-- | The sizes within @ts@ by the name of the opaque natural each stands as.
opaqueSizes :: [TypeU] -> Map.Map TVar TypeU
opaqueSizes ts = Map.fromList [(TV (opaquePrefix <> MT.pack (show s)), s) | t <- ts, s@(SizeU _) <- universe t]
  where
    universe t = t : concatMap universe (typeUChildren t)

-- | Replace each opaque natural named for a size within @ts@ by that size.
restoreOpaque :: [TypeU] -> TypeU -> TypeU
restoreOpaque ts = go
  where
    sizes = opaqueSizes ts
    go t = case t of
      NatVarU v | Just s <- Map.lookup v sizes -> s
      _ -> mapTypeUChildren go t

natExprToTypeU :: NS.NatExpr -> TypeU
natExprToTypeU (NS.NatLit n) = NatLitU n
natExprToTypeU (NS.NatVar v) = NatVarU v
natExprToTypeU (NS.IntVar v) = IntVarU v
natExprToTypeU (NS.NatAdd a b) = NatAddU (natExprToTypeU a) (natExprToTypeU b)
natExprToTypeU (NS.NatMul a b) = NatMulU (natExprToTypeU a) (natExprToTypeU b)
natExprToTypeU (NS.NatSub a b) = NatSubU (natExprToTypeU a) (natExprToTypeU b)
natExprToTypeU (NS.NatDiv a b) = NatDivU (natExprToTypeU a) (natExprToTypeU b)

-- | True iff the TypeU is a Str-kinded expression (literal, variable, or
-- concat of those). Used to gate which deferred constraints are sent to the
-- StrSolver. See plans/tables/04-str-solver-scope.md.
isStrExpr :: TypeU -> Bool
isStrExpr (StrVarU _) = True
isStrExpr (StrLitU _) = True
isStrExpr (StrConcatU _ _) = True
isStrExpr StrVoidU = True
isStrExpr _ = False

typeUToStrExpr :: TypeU -> Maybe SS.StrExpr
typeUToStrExpr (StrVarU v) = Just (SS.StrVar v)
typeUToStrExpr (StrLitU s) = Just (SS.StrLit s)
typeUToStrExpr (StrConcatU a b) = SS.StrConcat <$> typeUToStrExpr a <*> typeUToStrExpr b
typeUToStrExpr _ = Nothing

strExprToTypeU :: SS.StrExpr -> TypeU
strExprToTypeU (SS.StrLit s) = StrLitU s
strExprToTypeU (SS.StrVar v) = StrVarU v
strExprToTypeU (SS.StrConcat a b) = StrConcatU (strExprToTypeU a) (strExprToTypeU b)

-- | Insert solved Str-variable assignments into the kind-tagged
-- gamma map. Mirrors applyNatSolutions but the StrSolver only ever
-- produces ground assignments (per memo 04), so there is no
-- existential-vs-StrVar dispatch.
-- | Record a kind variable's solution, resolved through the solutions
-- already recorded. One that resolves to the variable itself closes a cycle
-- (a solver equating two variables both ways) and is dropped, so the
-- variables stay equal.
insertKindSub :: Kind -> (TVar -> TypeU) -> TVar -> TypeU -> Gamma -> Gamma
insertKindSub k varU v t g = case apply g t of
  t' | t' == varU v -> g
     | otherwise -> g {gammaKindSubs = Map.insert (v, k) t' (gammaKindSubs g)}

applyStrSolutions :: Map.Map TVar SS.StrExpr -> Gamma -> Gamma
applyStrSolutions subs g0 = foldl insertSub g0 (Map.toList subs)
  where
    insertSub g (v, se) = insertKindSub (KindStr) StrVarU v (strExprToTypeU se) g

-- | True iff the TypeU is a Rec-kinded expression (variable, empty,
-- extension, union, difference, intersection). Mirrors isNatExpr/isStrExpr.
isRecExpr :: TypeU -> Bool
isRecExpr (RecVarU _) = True
isRecExpr RecEmptyU = True
isRecExpr (RecExtendU _ _ _) = True
isRecExpr (RecUnionU _ _) = True
isRecExpr (RecDiffU _ _) = True
isRecExpr (RecIntersectU _ _) = True
isRecExpr (RecRestrictU _ _) = True
isRecExpr (RecDiffListU _ _) = True
isRecExpr (RecSingletonU _ _) = True
isRecExpr RecVoidU = True
isRecExpr _ = False

typeUToRecExpr :: TypeU -> Maybe RS.RecExpr
typeUToRecExpr (RecVarU v) = Just (RS.RecVar v)
typeUToRecExpr RecEmptyU = Just RS.RecEmpty
typeUToRecExpr (RecExtendU k t rest) = RS.RecExtend k t <$> typeUToRecExpr rest
typeUToRecExpr (RecUnionU a b) = RS.RecUnion <$> typeUToRecExpr a <*> typeUToRecExpr b
typeUToRecExpr (RecDiffU a ks) = (\a' -> RS.RecDiff a' ks) <$> typeUToRecExpr a
typeUToRecExpr (RecIntersectU a b) = RS.RecIntersect <$> typeUToRecExpr a <*> typeUToRecExpr b
typeUToRecExpr _ = Nothing

recExprToTypeU :: RS.RecExpr -> TypeU
recExprToTypeU (RS.RecVar v) = RecVarU v
recExprToTypeU RS.RecEmpty = RecEmptyU
recExprToTypeU (RS.RecExtend k t rest) = RecExtendU k t (recExprToTypeU rest)
recExprToTypeU (RS.RecUnion a b) = RecUnionU (recExprToTypeU a) (recExprToTypeU b)
recExprToTypeU (RS.RecDiff a ks) = RecDiffU (recExprToTypeU a) ks
recExprToTypeU (RS.RecIntersect a b) = RecIntersectU (recExprToTypeU a) (recExprToTypeU b)

-- | A kind solver's bindings, checked against the Str, Rec and List
-- variables of the signatures whose bodies are being checked, which stand for
-- every value of their kind (POLY-1). The bindings from such a variable are
-- followed through other variables: when they end at a variable, every
-- variable on the way is bound to it instead; when they end at anything
-- else, or pass another such variable, the body fixes it, and it is
-- returned.
pinSlots :: Gamma -> (e -> Maybe TVar) -> (TVar -> e) -> Map.Map TVar e -> Either TVar (Map.Map TVar e)
pinSlots g asVar var subs0 = foldM pin subs0 (filter (`Set.member` fixed) (Map.keys subs0))
  where
    fixed = gammaRigidSlots g
    pin subs v = follow (Set.singleton v) [v] v
      where
        follow seen chain w = case Map.lookup w subs of
          Nothing -> settle chain
          Just e -> case asVar e of
            Just u
              | Set.member u seen -> settle chain
              | otherwise -> follow (Set.insert u seen) (u : chain) u
            Nothing -> Left v
        settle chain
          | any (\x -> x /= v && Set.member x fixed) chain = Left v
          | otherwise = Right (foldr (\x acc -> if x == v then Map.delete x acc else Map.insert x (var v) acc) subs chain)

-- | The message for a variable 'pinSlots' refuses, by the name the
-- signature gave it.
fixedSlot :: TVar -> MDoc
fixedSlot (TV v) =
  "the body fixes" <+> squotes (pretty (MT.takeWhile (/= '@') v)) <> ", a variable of the signature, which the body must accept at every value"

strVar :: SS.StrExpr -> Maybe TVar
strVar (SS.StrVar v) = Just v
strVar _ = Nothing

recVar :: RS.RecExpr -> Maybe TVar
recVar (RS.RecVar v) = Just v
recVar _ = Nothing

listVar :: LS.ListExpr -> Maybe TVar
listVar (LS.ListVar v) = Just v
listVar _ = Nothing

setVar :: SetS.SetExpr -> Maybe TVar
setVar (SetS.SetVar v) = Just v
setVar _ = Nothing

-- | Insert solved Rec-tail variable assignments into the kind-tagged gamma map.
applyRecSolutions :: Map.Map TVar RS.RecExpr -> Gamma -> Gamma
applyRecSolutions subs g0 = foldl insertSub g0 (Map.toList subs)
  where
    insertSub g (v, re) = insertKindSub (KindRec) RecVarU v (recExprToTypeU re) g

-- | True iff the TypeU is a List-kinded expression. Mirrors isRecExpr.
isListExpr :: TypeU -> Bool
isListExpr (ListVarU _) = True
isListExpr (ListLitU _) = True
isListExpr (ListAppU _ _) = True
isListExpr ListVoidU = True
isListExpr _ = False

typeUToListExpr :: TypeU -> Maybe LS.ListExpr
typeUToListExpr (ListVarU v) = Just (LS.ListVar v)
typeUToListExpr (ListLitU es) = Just (LS.ListLit es)
typeUToListExpr (ListAppU a b) = LS.ListApp <$> typeUToListExpr a <*> typeUToListExpr b
typeUToListExpr _ = Nothing

listExprToTypeU :: LS.ListExpr -> TypeU
listExprToTypeU (LS.ListVar v) = ListVarU v
listExprToTypeU (LS.ListLit es) = ListLitU es
listExprToTypeU (LS.ListApp a b) = ListAppU (listExprToTypeU a) (listExprToTypeU b)

-- | Insert solved List-tail variable assignments into the kind-tagged gamma map.
applyListSolutions :: Map.Map TVar LS.ListExpr -> Gamma -> Gamma
applyListSolutions subs g0 = foldl insertSub g0 (Map.toList subs)
  where
    insertSub g (v, le) = insertKindSub (KindList KindStr) ListVarU v (listExprToTypeU le) g

-- | True iff the TypeU is a Set-kinded expression. Mirrors isRecExpr.
isSetExpr :: TypeU -> Bool
isSetExpr (SetVarU _) = True
isSetExpr SetEmptyU = True
isSetExpr (SetUnionU _ _) = True
isSetExpr (SetInterU _ _) = True
isSetExpr (SetDiffU _ _) = True
isSetExpr SetVoidU = True
isSetExpr _ = False

typeUToSetExpr :: TypeU -> Maybe SetS.SetExpr
typeUToSetExpr (SetVarU v) = Just (SetS.SetVar v)
typeUToSetExpr SetEmptyU = Just SetS.SetEmpty
typeUToSetExpr (SetUnionU a b) = SetS.SetUnion <$> typeUToSetExpr a <*> typeUToSetExpr b
typeUToSetExpr (SetInterU a b) = SetS.SetInter <$> typeUToSetExpr a <*> typeUToSetExpr b
typeUToSetExpr (SetDiffU a b) = SetS.SetDiff <$> typeUToSetExpr a <*> typeUToSetExpr b
typeUToSetExpr _ = Nothing

setExprToTypeU :: SetS.SetExpr -> TypeU
setExprToTypeU (SetS.SetVar v) = SetVarU v
setExprToTypeU SetS.SetEmpty = SetEmptyU
setExprToTypeU (SetS.SetLit []) = SetEmptyU
setExprToTypeU (SetS.SetLit (x:xs)) = SetUnionU (setExprToTypeU (SetS.SetLit xs)) (singletonU x)
  where
    singletonU = SetUnionU SetEmptyU
setExprToTypeU (SetS.SetUnion a b) = SetUnionU (setExprToTypeU a) (setExprToTypeU b)
setExprToTypeU (SetS.SetInter a b) = SetInterU (setExprToTypeU a) (setExprToTypeU b)
setExprToTypeU (SetS.SetDiff a b) = SetDiffU (setExprToTypeU a) (setExprToTypeU b)

-- | Insert solved Set-tail variable assignments into the kind-tagged gamma map.
applySetSolutions :: Map.Map TVar SetS.SetExpr -> Gamma -> Gamma
applySetSolutions subs g0 = foldl insertSub g0 (Map.toList subs)
  where
    insertSub g (v, se) = insertKindSub (KindSet KindStr) SetVarU v (setExprToTypeU se) g

-- | Record solutions of Nat equations; @ints@ names the variables of the
-- equations that are Int-kinded, and @restore@ turns the opaque naturals
-- of 'natPositionExpr' back into the types they stand for.
applyNatSolutions :: Set.Set TVar -> (TypeU -> TypeU) -> Map.Map TVar NS.NatExpr -> Gamma -> Either MDoc Gamma
applyNatSolutions ints restore subs g0 = foldM applySub g0 (Map.toList subs)
  where
    applySub g (v, ne) =
      let t = restore (natExprToTypeU ne)
          k = if Set.member v ints then KindInt else KindNat
      -- Try solving as existential first; fall back to a kind-tagged
      -- variable's solution in the gamma map.
      in case solveExist v t g of
           Right (Just g') -> Right g'
           Right Nothing ->
             Right g { gammaKindSubs = Map.insert (v, k) t (gammaKindSubs g) }
           Left err -> Left err

-- | Compare the deferred equations other than Nat equations again under the
-- solutions the others give, until a round settles none: each is decided
-- with every other's solution in force, never alone. A contradiction comes
-- back with its equation; what is still deferred is undecided. Each
-- equation deferred again keeps the term it arose at.
settleDeferred :: Scope -> Gamma -> Either (Maybe Int, MDoc) Gamma
settleDeferred scope = go
  where
    go g = do
      let (nats, others) = Data.List.partition natDeferred (gammaDeferred g)
          forms h ps = Set.fromList [(apply h a, apply h b) | (a, b) <- ps]
      g' <- foldM again g {gammaDeferred = nats} others
      let left = filter (not . natDeferred) (gammaDeferred g')
      if null left || forms g' left == forms g others then return g' else go g'
    again acc p@(t1, t2) =
      let site = Map.lookup p (gammaDeferredAt acc)
       in case subtype scope t1 t2 acc {gammaDeferred = []} of
            Left err -> Left (site, err)
            Right acc' ->
              let added = gammaDeferred acc'
                  at = case site of
                    Just i -> foldr (\q -> Map.insertWith (\_ old -> old) q i) (gammaDeferredAt acc') added
                    Nothing -> gammaDeferredAt acc'
               in Right acc' {gammaDeferred = added <> gammaDeferred acc, gammaDeferredAt = at}

-- | Whether a deferred equation is between Nat positions, decided by the
-- Nat procedure (DIM-7) rather than by the kind solvers.
natDeferred :: (TypeU, TypeU) -> Bool
natDeferred (a, b) = isJust (natPositionExpr a) && isJust (natPositionExpr b)

-- | Re-check deferred kind constraints after all existentials are solved.
-- Applies the final gamma to each deferred pair, classifies as a Nat, Str,
-- Rec, List, or Set expression, and re-solves via the appropriate solver.
--
-- Returns 'Left' on contradiction (or on a constraint that classifies as
-- none of the recognised kinds -- a compiler-side classifier bug), and
-- 'Right' with the still-deferred pairs the solver could not decide.
recheckDeferred :: Gamma -> Either MDoc [(TypeU, TypeU)]
recheckDeferred g = foldM check [] (gammaDeferred g)
  where
    check acc (t1, t2) =
      let t1' = apply g t1
          t2' = apply g t2
      in case (natPositionExpr t1', natPositionExpr t2') of
           (Just ne1, Just ne2) ->
             case NS.solveNatFixing (opaqueNats ne1 <> opaqueNats ne2) ne1 ne2 of
               Right _ -> Right acc
               Left NS.Contradiction ->
                 let (d1, d2) = prettyTypeUPair t1' t2'
                 in Left $ "Nat constraint mismatch (deferred):"
                      <+> d1 <+> "~" <+> d2
               Left (NS.Deferred _) -> Right ((t1', t2') : acc)
           _ -> case (typeUToStrExpr t1', typeUToStrExpr t2') of
             (Just se1, Just se2) ->
               case SS.solveStr se1 se2 of
                 Right _ -> Right acc
                 Left (SS.StrContradiction s1 s2) ->
                   Left $ "Str constraint mismatch (deferred):"
                     <+> dquotes (pretty s1) <+> "vs" <+> dquotes (pretty s2)
                 Left SS.StrDeferred -> Right ((t1', t2') : acc)
             _ -> case (typeUToRecExpr t1', typeUToRecExpr t2') of
               (Just re1, Just re2) ->
                 case RS.solveRec re1 re2 of
                   -- The rows align. Field types are Type-kinded, so they do
                   -- not belong on this list: the caller reports anything left
                   -- here as an undecidable *kind* constraint. They are
                   -- reconciled by subtype where the equation first arose; a
                   -- constraint only reaches the recheck because it deferred
                   -- there, and this function has no Scope to re-run subtype
                   -- with.
                   Right _ -> Right acc
                   Left (RS.RecContradiction msg) ->
                     Left $ "Rec constraint mismatch (deferred):" <+> pretty msg
                   Left (RS.RecMalformed msg) ->
                     Left $ "Rec malformed (deferred):" <+> pretty msg
                   Left RS.RecDeferred -> Right ((t1', t2') : acc)
               _ -> case (typeUToListExpr t1', typeUToListExpr t2') of
                 (Just le1, Just le2) ->
                   case LS.solveList le1 le2 of
                     Right _ -> Right acc
                     Left (LS.ListContradiction msg) ->
                       Left $ "List constraint mismatch (deferred):" <+> pretty msg
                     Left LS.ListDeferred -> Right ((t1', t2') : acc)
                 _ -> case (typeUToSetExpr t1', typeUToSetExpr t2') of
                   (Just xe1, Just xe2) ->
                     case SetS.solveSet xe1 xe2 of
                       Right _ -> Right acc
                       Left (SetS.SetContradiction msg) ->
                         Left $ "Set constraint mismatch (deferred):" <+> pretty msg
                       Left SetS.SetDeferred -> Right ((t1', t2') : acc)
                   -- Neither side classifies as any recognised kind
                   -- expression; this is a classifier bug.
                   _ -> let (d1, d2) = prettyTypeUPair t1' t2' in
                        Left $ vsep
                          [ "unclassifiable deferred constraint:" <+> d1 <+> "~" <+> d2
                          , "  neither side reduces to a Nat, Str, Rec, List, or Set expression."
                          ]

-- | Recognize a closed anonymous record type in either representation it
-- reaches subtyping in: the ground @RecExtendU@ chain built by the
-- @{k = T}@ type syntax (an unreduced @OpU OpRecExtend@), or the reduced
-- @LitU (LRec ...)@ literal. Returns the flat field list, or Nothing for
-- an open row (RecExtendU chain ending in a row variable) or any non-record.
asClosedRec :: TypeU -> Maybe [(Text, TypeU)]
asClosedRec (LitU (LRec fs))     = Just fs
asClosedRec r@(RecExtendU _ _ _) = collectGroundRec r
asClosedRec _                    = Nothing

-- | A closed anonymous record rendered in the @NamU NamRecord@ form that
-- record construction, field accessors, and nominal @record@/@object@ types
-- all use. Mirrors the ground-level @typeOf@ bridge (LRec -> NamT NamRecord).
closedRecToNamU :: [(Text, TypeU)] -> TypeU
closedRecToNamU fs = NamU NamRecord anonRecordVar [] [(Key k, t) | (k, t) <- fs]

-- | The two forms an anonymous closed record is bridged against: a nominal
-- record (@NamU@) or a record-key existential (@ExistU@, from construction
-- or a @.field@ accessor). @asClosedRec@ never matches either, so a bridge
-- arm can never re-fire on the type it just normalized to.
isNamOrExist :: TypeU -> Bool
isNamOrExist NamU{}   = True
isNamOrExist ExistU{} = True
isNamOrExist _        = False

-- | type 1 is more polymorphic than type 2 (Dunfield Figure 9)
subtype :: Scope -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
-- A solved existential that carries slots or keys stands for its solution.
-- Its own slots and keys are checked against the solution's first, so that
-- a copy made before the solve keeps its constraints. Bare existentials
-- keep their own rules, which also refine a solution to a more specific
-- alias.
subtype scope t1 t2 g
  | Just (comps, t1') <- solvedStructure t1 = comps g >>= subtype scope t1' t2
  | Just (comps, t2') <- solvedStructure t2 = comps g >>= subtype scope t1 t2'
  where
    solvedStructure (ExistU v (ps, pc) (rs, _))
      | not (null ps && null rs), isJust (lookupU v g) =
          let sol = apply g (ExistU v ([], Open) ([], Open))
           in Just (componentsAgainst ps pc rs sol, sol)
    solvedStructure _ = Nothing
    componentsAgainst ps pc rs sol g0 = do
      let (solPs, solRs) = case sol of
            ExistU _ (ps', _) (rs', _) -> (ps', rs')
            AppU _ ps' -> (ps', [])
            NamU _ _ _ rs' -> ([], rs')
            _ -> ([], [])
      -- An open parameter list names the first of the solution's parameters;
      -- a closed one names them all.
      when (length ps > length solPs || (pc == Closed && length ps /= length solPs)) $
        subtypeError t1 t2 "Parameter type mismatch"
      g1 <- foldM (\gx (p, q) -> subtype scope (apply gx p) (apply gx q) gx) g0 (zipPrefix ps solPs)
      foldM
        (\gx (k, p) -> case (lookup k solRs, sol) of
            (Just q, _) -> subtype scope (apply gx p) (apply gx q) gx
            (Nothing, NamU {}) -> missingField sol (ExistU (TV "_") ([], Open) (rs, Open)) k
            (Nothing, _) -> return gx)
        g1
        rs
-- A closed anonymous record meeting a NamU record or a record-key
-- existential (from construction / a `.field` accessor) is the same record
-- in a different representation. Normalize it to the NamU form so the
-- existing record and instantiate arms unify it exactly as they do a
-- nominal record. Only bridges against NamU/ExistU; record-vs-record,
-- row variables (RecVarU), and the row algebra keep their existing paths.
-- Must precede the generic InstantiateL/R arms, which would otherwise hand
-- a raw row record to 'instantiate' (which only understands NamU records).
subtype scope t1 t2 g | isNamOrExist t2, Just fs <- asClosedRec t1 = subtype scope (closedRecToNamU fs) t2 g
subtype scope t1 t2 g | isNamOrExist t1, Just fs <- asClosedRec t2 = subtype scope t1 (closedRecToNamU fs) g
-- NatVarU: identical nat variables are equal; different ones fall to isNatExpr path
subtype _ (NatVarU v1) (NatVarU v2) g
  | v1 == v2 = return g
subtype _ (IntVarU v1) (IntVarU v2) g
  | v1 == v2 = return g
-- A transparent alias is its expansion (ALIAS-1). When the heads differ and
-- one is an alias, unfold it a step before any rule below takes the types
-- apart; a structural rule would otherwise bind part of an alias
-- application, as @f := Model k@ in @Model k Int <: f a@. Existentials are
-- left to the instantiation rules, which solve them to the type as written.
subtype scope t1 t2 g
  | not (isExist t1)
  , not (isExist t2)
  , typeHead t1 /= typeHead t2
  , Just (t1', t2') <- unfoldDifferingAlias scope t1 t2 =
      viaUnfold scope (t1, t2) t1' t2' g
-- VarU vs VarT
subtype scope t1@(VarU a1) t2@(VarU a2) g
  -- If everything is the same, do nothing
  --
  -- ----------------------------------------- <:Var
  --  G[a] |- a_l <: a_l -| G[a]
  | a1 == a2 = return g
  | otherwise = subtypeEvaluated scope t1 t2 g
subtype scope a@ExistU {} b@ExistU {} g
  --
  -- ----------------------------------------- <:Exvar
  --  G[E.a] |- E.a <: E.a -| G[E.a]
  | a == b = return g
  -- ----------------------------------------- <:InstantiateL/<:InstantiateR
  --  G[E.a] |- Ea <: Ea -| G[E.a]
  | otherwise = instantiate scope a b g
-- formally, an `Ea notin FV(G)` check should be done here, but since the
-- types involved are all existentials, it will always pass, so I omit
-- it.

-- EffectU: row-unifying covariant subtyping. Closed rows use subsumption
-- (<E1> T1 <: <E2> T2 when E1 is a subset of E2); an open row solves its
-- single tail variable in gammaEffSubs to make the rows agree. See
-- 'subtypeEffRows'. The empty row is a row: @<> T <: <E> T@ for every E.
subtype scope (EffectU e1 i1) (EffectU e2 i2) g = subtypeEffRows scope e1 e2 i1 i2 g
-- A suspension is a value like any other, so it instantiates a type
-- variable. Against any other non-suspension type it is a mismatch: a
-- suspension is not its result, and only running it (a do-block bind)
-- yields one.
subtype scope t1@(EffectU _ _) t2@(ExistU _ ([], _) _) g =
  occursCheck t2 t1 "InstantiateR" >> instantiate scope t1 t2 g
subtype _ t1@(EffectU _ _) t2 _ =
      subtypeError t1 t2 $
        "an effectful value cannot be used where a non-effectful type is"
          <+> "expected; bind it in a do-block first (x <- e) and pass"
          <+> "the bound value, e.g. `do { x <- e ; f x }` instead of"
          <+> "`f e`"
-- OptionalU: covariant subtyping
subtype scope (OptionalU t1) (OptionalU t2) g = subtype scope t1 t2 g
--  g1 |- B1 <: A1 -| g2
--  g2 |- [g2]A2 <: [g2]B2 -| g3
-- ----------------------------------------- <:-->
--  g1 |- A1 -> A2 <: B1 -> B2 -| g3
--
-- function subtypes are *contravariant* with respect to the input, that is,
-- the subtypes are reversed so we have b1<:a1 instead of a1<:b1.
--
-- Apply context between each argument subtype check so that solved
-- existentials propagate to later arguments. This is necessary when a
-- forall-bound variable appears in multiple argument positions (e.g.,
-- (==) :: c -> c -> Bool passed to fold).
subtype scope (FunU as1 ret1) (FunU as2 ret2) g0
  | Just (params, (r1, r2)) <- alignFun (as1, ret1) (as2, ret2) = do
      -- Contravariant parameters (b <: a), applying context between each
      g1 <- foldlM (\g (a, b) -> subtype scope (apply g b) (apply g a) g) g0 params
      subtype scope (apply g1 r1) (apply g1 r2) g1
  | otherwise = subtypeError (FunU as1 ret1) (FunU as2 ret2) "a suspension, which takes no arguments, is not a function"

--  g1 |- A1 <: B1
-- ----------------------------------------- <:App
--  g1 |- A1 A2 <: B1 B2 -| g2
--  unparameterized types are the same as VarT, so subtype on that instead
subtype scope t1@(AppU v1@(ExistU _ _ _) vs1) t2@(AppU v2 vs2) g
  | length vs1 == length vs2 = zipSubtype t1 t2 scope (v1 : vs1) (v2 : vs2) g
  | length vs1 < length vs2
  , let k = length vs2 - length vs1
        (vs2prefix, vs2suffix) = splitAt k vs2
        partial = AppU v2 vs2prefix
  = do
      g1 <- subtype scope v1 partial g
      zipSubtype t1 t2 scope vs1 vs2suffix g1
  | otherwise = subtypeEvaluated scope t1 t2 g
subtype scope t1@(AppU v1 vs1) t2@(AppU v2@(ExistU _ _ _) vs2) g
  | length vs1 == length vs2 = zipSubtype t1 t2 scope (v1 : vs1) (v2 : vs2) g
  | length vs1 > length vs2
  , let k = length vs1 - length vs2
        (vs1prefix, vs1suffix) = splitAt k vs1
        partial = AppU v1 vs1prefix
  = do
      g1 <- subtype scope partial v2 g
      zipSubtype t1 t2 scope vs1suffix vs2 g1
  | otherwise = subtypeEvaluated scope t1 t2 g
subtype scope t1@(AppU v1 vs1) t2@(AppU v2 vs2) g
  -- Flatten nested AppU heads: instantiating a partial-applied class
  -- type (e.g. `Functor (Vector n)`) over a method signature `f a`
  -- substitutes the @Vector n@ form for `f`, producing @AppU (AppU
  -- Vector [n]) [a]@. Other sites (parser, alias expansion) build the
  -- canonical flat shape @AppU Vector [n, a]@. Normalise to the flat
  -- form before structural comparison so the two shapes compare equal.
  | AppU h1 inner1 <- v1, let t1' = AppU h1 (inner1 ++ vs1)
  , t1' /= t1
  = subtype scope t1' t2 g
  | AppU h2 inner2 <- v2, let t2' = AppU h2 (inner2 ++ vs2)
  , t2' /= t2
  = subtype scope t1 t2' g
  -- Two applications of one alias are related exactly when their unfoldings
  -- are (ALIAS-12). Their arguments are not compared pairwise: an alias may
  -- use a parameter contravariantly, under arithmetic, or not injectively,
  -- and matching arguments would solve a variable the unfoldings leave
  -- open. Arguments that are one type are the cheap common case.
  | v1 == v2, isAliasHead v1 =
      if map (apply g) vs1 == map (apply g) vs2
          || map (canonical . apply g) vs1 == map (canonical . apply g) vs2
        then return g
        else case (unfoldAlias scope t1, unfoldAlias scope t2) of
          (Just t1', Just t2') -> viaUnfold scope (t1, t2) t1' t2' g
          _ | length vs1 == length vs2 -> zipSubtype t1 t2 scope vs1 vs2 g
          _ -> subtypeError t1 t2 "Cannot unfold the alias"
  | v1 == v2 && length vs1 == length vs2 = zipSubtype t1 t2 scope vs1 vs2 g
  -- Concrete-side type aliases for nat-parameterised types (e.g.
  -- `type Cpp => Vector (n :: Nat) a = "mlc::Tensor1<$1>" a`) drop Nat
  -- args from the C++ template -- the morloc-side has [n, a] but the
  -- concrete head only takes [a]. When comparing AppUs with the same
  -- head, retry after filtering Nat args from both sides.
  | v1 == v2
  , let vs1' = filter (not . isNatExpr) vs1
        vs2' = filter (not . isNatExpr) vs2
  , length vs1' == length vs2' && length vs1' /= length vs1
  = zipSubtype t1 t2 scope vs1' vs2' g
  | otherwise = subtypeEvaluated scope t1 t2 g
  where
    isAliasHead (VarU v) = TE.isTransparentAlias scope v
    isAliasHead _ = False
    canonical = expandTransparentAliases scope . TE.flattenApp
-- Records are nominal: a named record is its name and its parameters, so
-- same-fielded records are distinct and a phantom parameter is compared. The
-- anonymous forms (the generic Record and a closed row bridged to Rec) match
-- any record with the same fields in the same order. An object is a native
-- class, not a record, so no anonymous form matches it.
subtype scope t1@(NamU k1 v1 ps1 rs1) t2@(NamU k2 v2 ps2 rs2) g
  | v1 == BT.record || v2 == BT.record, null rs1, null rs2 = return g
  | isAnonymousRecord v1 || isAnonymousRecord v2
  , NamObject `elem` [k1, k2] = subtypeError t1 t2 "An object is not an anonymous record"
  | isAnonymousRecord v1 || isAnonymousRecord v2 = subtypeFields t1 t2 scope rs1 rs2 g
  | v1 /= v2 = subtypeError t1 t2 "Record names differ"
  | otherwise =
      zipSubtype t1 t2 scope ps1 ps2 g >>= subtypeFields t1 t2 scope rs1 rs2
--  Ea not in FV(a)
--  g1[Ea] |- A <=: Ea -| g2
-- ----------------------------------------- <:InstantiateR
--  g1[Ea] |- A <: Ea -| g2
subtype scope a b@(ExistU _ ([], _) _) g = occursCheck b a "InstantiateR" >> instantiate scope a b g
--  Ea not in FV(a)
--  g1[Ea] |- Ea <=: A -| g2
-- ----------------------------------------- <:InstantiateL
--  g1[Ea] |- Ea <: A -| g2
subtype scope a@(ExistU _ ([], _) _) b g = occursCheck a b "InstantiateL" >> instantiate scope a b g
subtype scope a@(AppU _ _) b@(ExistU _ _ _) g = subtype scope b a g
-- ExistU carrying record-key constraints (e.g. from `.field x`) against
-- a concrete NamU: forward to `instantiate`, which has the
-- key-matching logic. Without this, the subtype dispatch falls
-- through to "Type mismatch" whenever a getter is applied to a value
-- whose type already unfolded to a record (typically after the
-- alias-reduction clause below fires for `LL a` -> `NamU LL [...]`).
subtype scope t1@(NamU _ _ _ _) t2@(ExistU _ _ ((_:_), _)) g =
  occursCheck t1 t2 "InstantiateR" >> instantiate scope t1 t2 g
subtype scope t1@(ExistU _ _ ((_:_), _)) t2@(NamU _ _ _ _) g =
  occursCheck t1 t2 "InstantiateL" >> instantiate scope t1 t2 g
-- If the right side is an applied type alias, reduce it one step
-- before the arity / record-key rules below try to match against the
-- raw constructor.
--
-- Two recursive-typedef cases want this:
--
--   record LL a where { v :: a; tail :: ?LL }       (NamU body)
--   type LL a = (a, ?LL)                            (tuple body)
--
-- Both produce a use site like `x :: LL a` where `.tail x` or `.1 x`
-- generates an ExistU carrying a field/index constraint. Subtyping
-- that ExistU against the un-reduced `AppU (VarU "LL") [a]` finds the
-- alias's parameter list (length 1) doesn't match the
-- constraint's slot count (2 for a tuple) and the record-keys path
-- requires an empty rs. After one reduction step `LL a` becomes the
-- alias body (either a NamU the existing NamU/ExistU instantiate
-- handles, or a tuple-shaped AppU whose arity matches), and the
-- pre-existing rules close out the check.
--
-- Termination: TE.reduceType returns Nothing when no progress is
-- possible, and recursive references inside the body are protected by
-- the bnd-set in TypeEval.generalTransformType. Each call here makes
-- one step of progress, so this doesn't loop.
subtype scope t1@(ExistU _ _ _) t2@(AppU (VarU v) _) g1
  | Map.member v scope
  , Just t2' <- TE.reduceType scope t2 =
      subtype scope t1 t2' g1
subtype scope t1@(ExistU v1 (ps1, pc1) rs@([], _)) t2@(AppU _ ps2) g1
  -- slots closed to keys come only from tuple getters and setters
  | not (null ps1)
  , snd rs == Closed
  , NotTuple <- classifyTupleShape scope t2 =
      subtypeError t1 t2 $ case t2 of
        AppU (VarU (TV "List")) _ ->
          "an index selector requires a tuple or record, got a list. Use 'head' or '!!' for list access."
        _ -> "an index selector requires a tuple or record"
  -- if the existential is closed and the parameter length is not equal, die
  | pc1 == Closed && length ps1 /= length ps2 =
      subtypeError t1 t2 "InstantiateL - Expected equal number of type parameters"
  -- if the exsistential is open and it has fewer parameters, extend the
  -- parameter list and retry
  | pc1 == Open && length ps1 < length ps2 = do
      let (ps1', _) = extendList ps1 ps2
      subtype scope (ExistU v1 (ps1', pc1) rs) t2 g1
  -- existential built by selectorType (`_pattern_*`) has one slot per
  -- selector index, so this mismatch means an index getter overran the
  -- tuple it was applied to.
  | length ps1 > length ps2
  , MT.isPrefixOf "_pattern_" (unTVar v1) =
      subtypeError t1 t2 $ "tuple arity" <+> pretty (length ps2)
        <+> "required, index" <+> pretty (length ps1 - 1) <+> "given"
  | length ps1 > length ps2 =
      subtypeError t1 t2 "InstantiateL - too many parameters in left existential"
  -- otherwise, do the thing
  | otherwise = do
      g2 <- foldM (\g (p1, p2) -> subtype scope p1 p2 g) g1 (zipSame ps1 ps2)
      solveExist v1 t2 g2 >>= maybe (return g2) return

--  g1,>Ea,Ea |- [Ea/x]A <: B -| g2,>Ea,g3
-- ----------------------------------------- <:ForallL
--  g1 |- Forall x . A <: B -| g2
--
subtype scope (ForallU v a) b g0 = subtype scope (substitute v a) b (g0 +> v)
-- NOTE: I am deviating from the rules here by not cutting. It is not
-- necessary to do so since I rewrote all qualifiers to be globally unique.
-- Also, when I cut here I lose my only link to v, and that caused `map fst`
-- to not compile.

--  g1,a |- A <: B -| g2,a,g3
-- ----------------------------------------- <:ForallR
--  g1 |- A <: Forall a. B -| g2
subtype scope a (ForallU v b) g = subtype scope a b (g +> VarG v) >>= cut (VarG v)
-- NatVoidU is the erased-phantom-Nat sentinel; it is wildcard-compatible
-- with any Nat expression. This mirrors the PartialOrd instance and is
-- needed for subtyping at the codegen boundary, where unweaved TypeFs
-- carry NatVoidU on positions that were erased during weaving (e.g.
-- unresolved opaque output dims). Match before the generic Nat-expression
-- branch so we short-circuit without sending NatVoidU to typeUToNatExpr.
subtype _ NatVoidU t g | isNatExpr t = return g
subtype _ t NatVoidU g | isNatExpr t = return g
-- Nat expressions: compare via SOP normalization (handles commutativity,
-- associativity, and cross-form equality like 2+3 ~ 5)
subtype _ t1 t2 g
  | isNatExpr t1 && isNatExpr t2 || sizeAgainstNat =
      let t1' = apply g t1
          t2' = apply g t2
          -- Checking a body against its signature, the signature's Nat and
          -- Int variables stand for every value and are never solved
          -- (POLY-7); an equation only they could satisfy is deferred.
          -- A size is an opaque natural: never solved, and restored in
          -- any solution that names it. A label whose value is known only
          -- at run time is never solved either (DIM-3).
          fixed opaque = case gammaRigid g of
            Just _ -> gammaRigidNats g <> gammaObserved g <> opaque
            Nothing -> gammaObserved g <> opaque
      in case (natPositionExpr t1', natPositionExpr t2') of
           (Just ne1, Just ne2) ->
             let opaque = opaqueNats ne1 <> opaqueNats ne2
              in case NS.solveNatFixing (fixed opaque) ne1 ne2 of
               Right subs
                 | Map.null subs -> return g
                 | otherwise -> applyNatSolutions (NS.intVars ne1 <> NS.intVars ne2) (restoreOpaque [t1', t2']) subs g
               Left NS.Contradiction -> subtypeError t1 t2 "Nat constraint mismatch"
               Left (NS.Deferred _) -> return g { gammaDeferred = (t1', t2') : gammaDeferred g }
           _ -> subtypeError t1 t2 "Cannot compare Nat expressions"
  where
    -- A size met with Nat arithmetic or a Nat variable is compared as an
    -- opaque natural; a size met with a literal or a size keeps its own
    -- rules, which constrain the row.
    sizeAgainstNat = case (t1, t2) of
      (SizeU _, x) -> natFormed x
      (x, SizeU _) -> natFormed x
      _ -> False
    natFormed x = case x of
      NatVarU _ -> True
      IntVarU _ -> True
      OpU op _ -> op `elem` [OpNatAdd, OpNatSub, OpNatMul, OpNatDiv]
      _ -> False
-- StrVoidU is the erased phantom Str slot; it is compatible with any Str
-- expression. Mirrors the NatVoidU rule above.
subtype _ StrVoidU t g | isStrExpr t = return g
subtype _ t StrVoidU g | isStrExpr t = return g
-- Str expressions: compare via literal equality after normalization
-- (handles concat-of-literals folding). Variables defer per memo 04.
subtype _ t1 t2 g
  | isStrExpr t1 && isStrExpr t2 =
      let t1' = apply g t1
          t2' = apply g t2
      in case (typeUToStrExpr t1', typeUToStrExpr t2') of
           (Just se1, Just se2) ->
             case SS.solveStr se1 se2 of
               Right subs0 -> case pinSlots g strVar SS.StrVar subs0 of
                 Left v -> subtypeError t1 t2 (fixedSlot v)
                 Right subs
                   | Map.null subs -> return g
                   | otherwise -> return (applyStrSolutions subs g)
               Left (SS.StrContradiction _ _) ->
                 subtypeError t1 t2 "Str constraint mismatch"
               Left SS.StrDeferred ->
                 return g { gammaDeferred = (t1', t2') : gammaDeferred g }
           _ -> subtypeError t1 t2 "Cannot compare Str expressions"
-- RecVoidU is the erased phantom Rec slot; compatible with any Rec
-- expression. Mirrors the NatVoidU and StrVoidU rules above.
subtype _ RecVoidU t g | isRecExpr t = return g
subtype _ t RecVoidU g | isRecExpr t = return g
-- Rec expressions: compare via the Rec solver, which canonicalizes
-- structural ops (extend, union, diff, intersect) and aligns ground
-- field maps. See plans/tables/10-rec-solver-decidability.md.
subtype scope t1 t2 g
  | isRecExpr t1 && isRecExpr t2 =
      let t1' = apply g t1
          t2' = apply g t2
      in case (typeUToRecExpr t1', typeUToRecExpr t2') of
           (Just re1, Just re2) ->
             case RS.solveRec re1 re2 of
               Right sol -> case pinSlots g recVar RS.RecVar (RS.recSubs sol) of
                 Left v -> subtypeError t1 t2 (fixedSlot v)
                 -- The solver aligns the rows; the field types it matched
                 -- may still need unifying (one side can be an existential),
                 -- and only subtype can do that.
                 Right subs ->
                   let g' = if Map.null subs then g else applyRecSolutions subs g
                    in foldM (\gAcc (a, b) -> subtype scope a b gAcc) g' (RS.recFieldEqs sol)
               Left (RS.RecContradiction msg) ->
                 subtypeError t1 t2 ("Rec constraint mismatch: " <> pretty msg)
               Left (RS.RecMalformed msg) ->
                 subtypeError t1 t2 ("Rec malformed: " <> pretty msg)
               Left RS.RecDeferred ->
                 return g { gammaDeferred = (t1', t2') : gammaDeferred g }
           -- A Rec operator whose operand is a type alias cannot be turned
           -- into a RecExpr, because the alias is still a bare variable.
           -- Expand aliases in place and retry; `reduceTypeLeaves` descends
           -- into the operator's arguments, which `reduceType` (head-only)
           -- does not. Each retry strictly reduces, so this terminates.
           _ -> case (TE.reduceTypeLeaves scope t1', TE.reduceTypeLeaves scope t2') of
                  (Nothing, Nothing) ->
                    subtypeError t1 t2 "Cannot compare Rec expressions"
                  (m1, m2) ->
                    subtype scope (maybe t1' id m1) (maybe t2' id m2) g
-- ListVoidU is the erased phantom List slot; compatible with any List
-- expression. Mirrors RecVoidU / StrVoidU.
subtype _ ListVoidU t g | isListExpr t = return g
subtype _ t ListVoidU g | isListExpr t = return g
-- List expressions: dispatch to ListSolver. Canonical form flattens
-- ListAppU into chunk sequences; equality strips matching prefixes
-- and suffixes, solving a single residual variable when possible.
subtype _ t1 t2 g
  | isListExpr t1 && isListExpr t2 =
      let t1' = apply g t1
          t2' = apply g t2
      in case (typeUToListExpr t1', typeUToListExpr t2') of
           (Just le1, Just le2) ->
             case LS.solveList le1 le2 of
               Right subs0 -> case pinSlots g listVar LS.ListVar subs0 of
                 Left v -> subtypeError t1 t2 (fixedSlot v)
                 Right subs
                   | Map.null subs -> return g
                   | otherwise -> return (applyListSolutions subs g)
               Left (LS.ListContradiction msg) ->
                 subtypeError t1 t2 ("List constraint mismatch: " <> pretty msg)
               Left LS.ListDeferred ->
                 return g { gammaDeferred = (t1', t2') : gammaDeferred g }
           _ -> subtypeError t1 t2 "Cannot compare List expressions"
-- SetVoidU is the erased phantom Set slot; compatible with any Set
-- expression. Mirrors RecVoidU / ListVoidU.
subtype _ SetVoidU t g | isSetExpr t = return g
subtype _ t SetVoidU g | isSetExpr t = return g
-- Set expressions: dispatch to SetSolver.
subtype _ t1 t2 g
  | isSetExpr t1 && isSetExpr t2 =
      let t1' = apply g t1
          t2' = apply g t2
      in case (typeUToSetExpr t1', typeUToSetExpr t2') of
           (Just se1, Just se2) ->
             case SetS.solveSet se1 se2 of
               Right subs0 -> case pinSlots g setVar SetS.SetVar subs0 of
                 Left v -> subtypeError t1 t2 (fixedSlot v)
                 Right subs
                   | Map.null subs -> return g
                   | otherwise -> return (applySetSolutions subs g)
               Left (SetS.SetContradiction msg) ->
                 subtypeError t1 t2 ("Set constraint mismatch: " <> pretty msg)
               Left SetS.SetDeferred ->
                 return g { gammaDeferred = (t1', t2') : gammaDeferred g }
           _ -> subtypeError t1 t2 "Cannot compare Set expressions"
-- Two applications of the same type-level operator. A kind-specific operator
-- (Nat, Str, Rec, List, Set) has already been routed to its solver above, so
-- what reaches here is Type-kinded -- today that is ProjectField. The
-- operator is a function on types, so equal arguments give equal results;
-- without this rule even a reflexive `ProjectField r f <: ProjectField r f`
-- falls through, and no function over "any table with a pop column" can be
-- given a body in morloc.
subtype scope t1@(OpU o1 as1) t2@(OpU o2 as2) g
  | o1 == o2, Just ops <- zipExact as1 as2 =
      foldM (\gAcc (a, b) -> subtype scope a b gAcc) g ops
  | otherwise = subtypeError t1 t2 "Type operator mismatch"
-- An applied alias meeting a type of another shape, such as the record it
-- names, is compared through its expansion.
subtype scope t1 t2@(AppU _ _) g
  | Just t2' <- reduceAliasHead scope t2 = subtype scope t1 t2' g
subtype scope t1@(AppU _ _) t2 g
  | Just t1' <- reduceAliasHead scope t1 = subtype scope t1' t2 g
-- note that these need to be evaluated AFTER all the existentials
subtype scope t1@(VarU _) t2 g = subtypeEvaluated scope t1 t2 g
subtype scope t1 t2@(VarU _) g = subtypeEvaluated scope t1 t2 g
-- fall through
subtype _ a b _ = subtypeError a b "Type mismatch fall through"

-- | Compare a pair through the unfoldings @t1'@ and @t2'@ of its aliases.
-- The pair is assumed while its unfoldings are compared, so meeting it again
-- inside that comparison closes a cycle through recursive aliases, and the
-- pair holds. The assumption ends with the comparison.
--
-- A failure is reported on the pair as written (ALIAS-5): a reason that
-- names only the unfolded parts is replaced by it, a more specific reason is
-- kept beneath it, and a failure already reported on an alias pair further
-- in stands as it is.
viaUnfold :: Scope -> (TypeU, TypeU) -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
viaUnfold scope (w1, w2) t1' t2' g
  | Set.member pair assumed = return g
  | otherwise =
      case subtype scope t1' t2' g {gammaUnfolded = Set.insert pair assumed} of
        Right g' -> Right g' {gammaUnfolded = assumed}
        Left e
          | not (sameShape (expanded t1') (expanded t2')) -> Left written
          | aliasMismatchPrefix `MT.isPrefixOf` render e -> Left e
          | otherwise -> Left (written <> line <> e)
  where
    -- ALIAS-5: a mismatch at this position is reported as written; one
    -- inside it, as the inner position was written.
    expanded = expandAliasHead scope . TE.flattenApp . apply g
    sameShape a b = case (a, b) of
      (AppU (VarU x) xs, AppU (VarU y) ys) -> x == y && length xs == length ys
      (FunU xs _, FunU ys _) -> length xs == length ys
      (NamU _ x _ _, NamU _ y _ _) -> x == y
      (EffectU _ _, EffectU _ _) -> True
      (OptionalU _, OptionalU _) -> True
      _ -> False
    assumed = gammaUnfolded g
    pair = (apply g w1, apply g w2)
    written = pretty aliasMismatchPrefix <+> prettyTypeU w1 <+> "and" <+> prettyTypeU w2

aliasMismatchPrefix :: MT.Text
aliasMismatchPrefix = "Cannot compare the types"


-- | The head of a type with nested applications flattened.
typeHead :: TypeU -> Maybe TVar
typeHead = TE.headName . TE.flattenApp

isExist :: TypeU -> Bool
isExist ExistU {} = True
isExist _ = False

-- | One step of the transparent alias heading either type, the left first.
unfoldDifferingAlias :: Scope -> TypeU -> TypeU -> Maybe (TypeU, TypeU)
unfoldDifferingAlias scope t1 t2 = case (unfoldAlias scope t1, unfoldAlias scope t2) of
  (Just t1', _) -> Just (t1', t2)
  (_, Just t2') -> Just (t1, t2')
  _ -> Nothing

-- | One step of the transparent alias heading a type.
unfoldAlias :: Scope -> TypeU -> Maybe TypeU
unfoldAlias scope t = case TE.headName t' of
  Just v | TE.isTransparentAlias scope v -> TE.expandHeadOnly scope t'
  _ -> Nothing
  where
    t' = TE.flattenApp t

-- | One reduction step of a type whose head is an alias in scope. Nothing for
-- anything else, including a rigid variable head.
reduceAliasHead :: Scope -> TypeU -> Maybe TypeU
reduceAliasHead scope t = case TE.headName t of
  Just v | Map.member v scope -> TE.reduceType scope t
  _ -> Nothing

-- | Reduce a type's alias head until the head is not an alias. Each step is
-- bounded by the scope size, so mutually recursive aliases cannot spin.
expandAliasHead :: Scope -> TypeU -> TypeU
expandAliasHead scope = go (Map.size scope + 1)
  where
    go 0 t = t
    go n t = maybe t (go (n - 1 :: Int)) (reduceAliasHead scope t)

-- | Expand, at any depth, every alias that @step@ expands at a type's head.
-- Arguments are expanded before the alias they are passed to, so only the
-- alias's own body can meet the alias again; there it is left in place.
expandAliasesWith :: (TypeU -> Maybe (TVar, TypeU)) -> TypeU -> TypeU
expandAliasesWith step = go Set.empty
  where
    go seen t =
      let t' = mapTypeUChildren (go seen) t
       in case step t' of
            Just (v, body) | not (Set.member v seen) -> go (Set.insert v seen) body
            _ -> t'

-- | Arrow, effect and optional types have no per-language form: every
-- stage after the typechecker reads them by their shape. An alias naming one is
-- therefore expanded wherever it occurs. Other aliases keep their names. A
-- recursive one is left in place and 'structuralAliasesIn' reports it.
expandStructuralAliases :: Scope -> TypeU -> TypeU
expandStructuralAliases = expandAliasesWith . structuralAliasHead

-- | Expand every transparent alias in a type, stopping at newtypes, records
-- and primitives. A type carried out of the module that declared it keeps its
-- meaning even where that module's aliases are not in scope.
expandTransparentAliases :: Scope -> TypeU -> TypeU
expandTransparentAliases scope =
  expandAliasesWith (\t -> (,) <$> TE.headName t <*> TE.expandHeadOnly scope t)

-- | The aliases in a type that 'expandStructuralAliases' would expand.
structuralAliasesIn :: Scope -> TypeU -> [TVar]
structuralAliasesIn scope t = case structuralAliasHead scope t of
  Just (v, _) -> [v]
  Nothing -> concatMap (structuralAliasesIn scope) (typeUChildren t)

-- | The alias heading a type, and the arrow, effect or optional type, or the
-- argument of another kind (ALIAS-11: @type D = 3@), it names. Expanded
-- before code generation, so no later pass sees such an alias.
structuralAliasHead :: Scope -> TypeU -> Maybe (TVar, TypeU)
structuralAliasHead scope t = do
  v <- TE.headName t
  case expandAliasHead scope t of
    t'@(FunU _ _) -> Just (v, t')
    t'@(EffectU _ _) -> Just (v, t')
    t'@(OptionalU _) -> Just (v, t')
    t' | isJust (kindOfU t') -> Just (v, t')
    _ -> Nothing

-- | Apply an action to each immediate child type. An application's head is
-- not a child: alone it names an unapplied alias.
traverseTypeUChildren :: Applicative f => (TypeU -> f TypeU) -> TypeU -> f TypeU
traverseTypeUChildren f t = case t of
  ExistU v (ps, pc) (rs, rc) ->
    (\ps' rs' -> ExistU v (ps', pc) (rs', rc)) <$> traverse f ps <*> traverse (traverse f) rs
  ForallU v x -> ForallU v <$> f x
  FunU ts r -> FunU <$> traverse f ts <*> f r
  AppU h ts -> AppU h <$> traverse f ts
  NamU o n ps rs -> NamU o n <$> traverse f ps <*> traverse (traverse f) rs
  EffectU es x -> EffectU es <$> f x
  OptionalU x -> OptionalU <$> f x
  OpU op ts -> OpU op <$> traverse f ts
  LitU (LRec fs) -> LitU . LRec <$> traverse (traverse f) fs
  LitU (LList es) -> LitU . LList <$> traverse f es
  LitU (LSet es) -> LitU . LSet <$> traverse f es
  LabeledU v x -> LabeledU v <$> f x
  _ -> pure t

-- | The labels a newtype's representation holds in header position
-- (DIM-9), reached through tuple fields alone: each label, the fields that
-- reach it, and the type it labels.
headerLabels :: TypeU -> [(TVar, [Int], TypeU)]
headerLabels = go []
  where
    go path t = case t of
      LabeledU l x -> [(l, path, x)]
      AppU (VarU h) ts
        | h == BT.tuple (length ts) -> concat [go (path <> [j]) x | (j, x) <- indexed ts]
      _ -> []

-- | Every label in a type.
labelsIn :: TypeU -> [TVar]
labelsIn (LabeledU l x) = l : labelsIn x
labelsIn t = concatMap labelsIn (typeUChildren t)

-- | A type with its labels removed.
unlabelU :: TypeU -> TypeU
unlabelU (LabeledU _ t) = unlabelU t
unlabelU t = mapTypeUChildren unlabelU t

mapTypeUChildren :: (TypeU -> TypeU) -> TypeU -> TypeU
mapTypeUChildren f = runIdentity . traverseTypeUChildren (Identity . f)

typeUChildren :: TypeU -> [TypeU]
typeUChildren = getConst . traverseTypeUChildren (\x -> Const [x])

isAnonymousRecord :: TVar -> Bool
isAnonymousRecord v = v == BT.record || v == anonRecordVar

-- | Subtype record fields pairwise. A record travels positionally, so two
-- records are one type only if they have the same fields in the same order,
-- the rule a Rec row follows too.
subtypeFields :: TypeU -> TypeU -> Scope -> [(Key, TypeU)] -> [(Key, TypeU)] -> Gamma -> Either MDoc Gamma
subtypeFields t1 t2 scope rs1 rs2 g0 =
  case RS.groundEq (named rs1) (named rs2) of
    Left (RS.RecContradiction msg) -> subtypeError t1 t2 (pretty msg)
    Left _ -> subtypeError t1 t2 "Record fields differ"
    Right _ -> foldM step g0 (zipSame rs1 rs2)
  where
    named rs = [(k, t) | (Key k, t) <- rs]
    step g ((_, x1), (_, x2)) = subtype scope (apply g x1) (apply g x2) g

zipSubtype :: TypeU -> TypeU -> Scope -> [TypeU] -> [TypeU] -> Gamma -> Either MDoc Gamma
zipSubtype _ _ _ [] [] g' = return g'
zipSubtype a b scope (t1' : ts1') (t2' : ts2') g' = do
  g'' <- subtype scope t1' t2' g'
  zipSubtype a b scope (map (apply g'') ts1') (map (apply g'') ts2') g''
zipSubtype a b _ _ _ _ = subtypeError a b "Parameter type mismatch"

-- | Dunfield Figure 10 -- type-level structural recursion
instantiate :: Scope -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
instantiate scope ta@(ExistU _ _ (_ : _, _)) tb@(NamU _ _ _ _) g1 = instantiateRecord scope False tb ta g1
instantiate scope ta@(ExistU _ _ (_ : _, _)) tb@(VarU _) g1 =
  case TE.reduceType scope tb of
    (Just tb') -> instantiate scope ta tb' g1
    Nothing -> subtypeError ta tb "Error in NamU versus VarU with existential keys"
instantiate scope ta@(VarU _) tb@(ExistU _ _ (_ : _, _)) g1 = do
  case TE.reduceType scope ta of
    (Just ta') -> instantiate scope ta' tb g1
    Nothing -> subtypeError ta tb "Error in VarU versus NamU with existential keys"
-- AppU vs ExistU(rs): if AppU is an applied alias, reduce one step and
-- retry. Mirrors the VarU case above but for the parameterized form
-- (`LL a` rather than bare `LL`). Both record fields (`?LL` inside a
-- `record LL a where ...`) and recursive type-alias tuples (`type LL a
-- = (a, ?LL)`) end up here when a selector existential is unified
-- against the unfolded use site.
instantiate scope ta@(AppU (VarU v) _) tb@(ExistU _ _ ((_:_), _)) g1
  | Map.member v scope, Just ta' <- TE.reduceType scope ta =
      instantiate scope ta' tb g1
instantiate scope ta@(ExistU _ _ ((_:_), _)) tb@(AppU (VarU v) _) g1
  | Map.member v scope, Just tb' <- TE.reduceType scope tb =
      instantiate scope ta tb' g1
instantiate scope ta@(NamU _ _ _ _) tb@(ExistU _ _ (_ : _, _)) g1 = instantiateRecord scope True ta tb g1
-- ExistU vs EffectU: solve ?a = <effs> ?b, then ?b <: inner
instantiate scope (ExistU v ([], _) _) (EffectU effs inner) g1 = do
  let (g2, veb) = tvarname g1 "eff"
      eb = ExistU veb ([], Open) ([], Open)
  g3 <- solveExistWith v (EffectU effs eb) [index eb] g2 >>= maybe (return g2) return
  instantiate scope eb (apply g3 inner) g3
instantiate scope (EffectU effs inner) (ExistU v ([], _) _) g1 = do
  let (g2, veb) = tvarname g1 "eff"
      eb = ExistU veb ([], Open) ([], Open)
  g3 <- solveExistWith v (EffectU effs eb) [index eb] g2 >>= maybe (return g2) return
  instantiate scope (apply g3 inner) eb g3
-- ExistU vs OptionalU: solve ?a = ??b, then ?b <: inner
instantiate scope (ExistU v ([], _) _) (OptionalU inner) g1 = do
  let (g2, veb) = tvarname g1 "opt"
      eb = ExistU veb ([], Open) ([], Open)
  g3 <- solveExistWith v (OptionalU eb) [index eb] g2 >>= maybe (return g2) return
  instantiate scope eb (apply g3 inner) g3
instantiate scope (OptionalU inner) (ExistU v ([], _) _) g1 = do
  let (g2, veb) = tvarname g1 "opt"
      eb = ExistU veb ([], Open) ([], Open)
  g3 <- solveExistWith v (OptionalU eb) [index eb] g2 >>= maybe (return g2) return
  instantiate scope (apply g3 inner) eb g3
instantiate scope (ExistU v ([], _) _) (FunU as b) g1 = do
  let (g2, veas) = statefulMap (\g _ -> tvarname g "ta") g1 as
      (g3, veb) = tvarname g2 "to"
      eas = [ExistU v' ([], Open) ([], Open) | v' <- veas]
      eb = ExistU veb ([], Open) ([], Open)
  g4 <- solveExistWith v (FunU eas eb) (index eb : map index eas) g3 >>= maybe (return g3) return
  g5 <- foldlM (\g (e, t) -> instantiate scope e t g) g4 (zipSame eas as)
  instantiate scope eb (apply g5 b) g5

--  g1[Ea2,Ea1,Ea=Ea1->Ea2] |- Ea1 <=: A1 -| g2
--  g2 |- [g2]A2 <=: Ea2 -| g3
-- ----------------------------------------- InstRApp
--  g1[Ea] |- A1 -> A2 <=: Ea -| g3
instantiate scope (FunU as b) (ExistU v ([], _) _) g1 = do
  let (g2, veas) = statefulMap (\g _ -> tvarname g "ta") g1 as
      (g3, veb) = tvarname g2 "to"
      eas = [ExistU v' ([], Open) ([], Open) | v' <- veas]
      eb = ExistU veb ([], Open) ([], Open)
  g4 <- solveExistWith v (FunU eas eb) (index eb : map index eas) g3 >>= maybe (return g3) return
  g5 <- foldlM (\g (e, t) -> instantiate scope t e g) g4 (zipSame eas as)
  instantiate scope eb (apply g5 b) g5

-- This is terrible kludge, I am not close to having considered all the edge
-- cases. I need to completely rewrite my type system. Argh. I also need to get
-- rid of all default types. Defaults should be set explicitly in morloc code.
--
-- When the bare-expression side @v@ has accumulated record-key constraints
-- in its ExistG entry (or via solved aliases in gammaSolved), redispatch
-- through the records-aware ExistU/ExistU rule so @extendRec@ can merge
-- them with the other side's records. Without this, @v@ gets pinned to the
-- non-empty side and its own gamma-stored records are silently dropped --
-- exactly the bug behind "No instance found for Indexable::__access_index__"
-- when a let-bound record literal is sliced and a multi-branch group on its
-- fields uses bracket accessors.
instantiate scope ta@(ExistU _ _ (_ : _, _)) (ExistU v ps@([], _) ([], _)) g1
  | rs <- accumulatedRecords v g1, not (null rs) =
      instantiate scope ta (ExistU v ps (rs, Open)) g1
  | Just t <- lookupU v g1 = subtype scope ta t g1
  | otherwise = solveExist v ta g1 >>= maybe (return g1) return
instantiate scope (ExistU v ps@([], _) ([], _)) tb@(ExistU _ _ (_ : _, _)) g1
  | rs <- accumulatedRecords v g1, not (null rs) =
      instantiate scope (ExistU v ps (rs, Open)) tb g1
  | Just t <- lookupU v g1 = subtype scope t tb g1
  | otherwise = solveExist v tb g1 >>= maybe (return g1) return

--
-- ----------------------------------------- InstLAllR
--
instantiate scope ta@(ExistU _ _ _) (ForallU v2 t2) g1 =
  instantiate scope ta t2 (g1 +> VarG v2)
    >>= cut (VarG v2)
-- InstLReach or instRReach -- each rule eliminates an existential
-- Replace the rightmost with leftmost (G[a][b] --> L,a,M,b=a,R)
-- WARNING: be careful here, since the implementation adds to the front and the
-- formal syntax adds to the back. Don't change anything in the function unless
-- you really know what you are doing and have tests to confirm it.
instantiate scope (ExistU v1 (ps1, pc1) (rs1_expr, rc1)) (ExistU v2 (ps2, pc2) (rs2_expr, rc2)) g1 = do
  -- Fast path: when both sides have no expression records AND no
  -- accumulated records anywhere, the merging step below is a no-op that
  -- still costs us a Set.fromList + record-list reconstruction per call.
  -- Measurement showed this rule fires ~9000 times for a single typecheck
  -- with 99.7% of calls falling on this all-empty case, so the skip is
  -- worth a few hundred ms. Mirrors the same precheck inside
  -- @accumulatedRecords@: if the existential carries no record-key
  -- constraint anywhere, do not pay for the merge.
  let hasRecords v rsExpr = not (null rsExpr) || hasOwnRecs
        where
          hasOwnRecs = case access1 v g1 of
            Just (_, ExistG _ _ (rs, _)) -> not (null rs)
            _ -> False
  let mergeWithAccumulated v rsExpr =
        let acc = accumulatedRecords v g1
            seenK = Set.fromList (map fst rsExpr)
         in rsExpr ++ [r | r@(k, _) <- acc, Set.notMember k seenK]
      (rs1, rs2)
        | hasRecords v1 rs1_expr || hasRecords v2 rs2_expr =
            (mergeWithAccumulated v1 rs1_expr, mergeWithAccumulated v2 rs2_expr)
        | otherwise = (rs1_expr, rs2_expr)
      ta = ExistU v1 (ps1, pc1) (rs1, rc1)
      tb = ExistU v2 (ps2, pc2) (rs2, rc2)
  let tupleShaped ps rs rc = not (null ps) && rc == Closed && null rs
      recordShaped ps pc rs = pc == Closed && null ps && not (null rs)
      conflict (psA, pcA, rsA, rcA) (psB, pcB, rsB, rcB) =
        (tupleShaped psA rsA rcA && not (null rsB)) || (recordShaped psA pcA rsA && not (null psB))
          || (tupleShaped psB rsB rcB && not (null rsA)) || (recordShaped psB pcB rsB && not (null psA))
  when (conflict (ps1, pc1, rs1, rc1) (ps2, pc2, rs2, rc2)) $
    subtypeError ta tb "A value is used both as a tuple and as a record"
  -- check and expand open parameters
  (ps1', _) <- case (pc1, pc2, compare (length ps1) (length ps2)) of
    (_, _, EQ) -> Right (ps1, ps2)
    (Closed, Closed, _) -> subtypeError ta tb "Unequal parameter length for closed existentials"
    (Closed, Open, GT) -> Right $ extendList ps1 ps2
    (Closed, Open, LT) -> subtypeError ta tb "Left closed existential parameter list is less than right"
    (Open, Closed, LT) -> Right $ extendList ps1 ps2
    (Open, Closed, GT) -> subtypeError ta tb "Right closed existential parameter list is less than left"
    (Open, Open, _) -> Right $ extendList ps1 ps2

  let keyset1 = Set.fromList (map fst rs1)
  let keyset2 = Set.fromList (map fst rs2)

  -- check and expand open records
  (g2, rs1', _) <- case (Set.toList (keyset2 Set.\\ keyset1), Set.toList (keyset1 Set.\\ keyset2)) of
    (k : _, _) | rc1 == Closed -> missingField ta tb k
    (_, k : _) | rc2 == Closed -> missingField ta tb k
    _ -> extendRec scope g1 rs1 rs2

  g3 <- foldM (\g (t1, t2) -> subtype scope t1 t2 g) g2 (zipPrefix ps1 ps2)
  g4 <-
    foldM
      (\g' (t1, t2) -> subtype scope t1 t2 g')
      g3
      [(t1, t2) | (k1, t1) <- rs1, (k2, t2) <- rs2, k1 == k2]

  -- define new types to insert.
  -- Use rs1' for both (rs1' and rs2' contain the same key set after
  -- extendRec; rs1' preserves the left side's original key order).
  -- This matters for record literals (rc1 = Closed): the literal's
  -- field order is the on-disk layout, and downstream serialization
  -- builds the schema from this list. Without this, a sub-record
  -- pattern application would solve the literal's existential to a
  -- record whose key order is pattern-driven (rs2 ++ literal-extras),
  -- and the materialized value would write fields in the wrong
  -- positions.
  let closedIfEither c c' = if c == Closed || c' == Closed then Closed else Open
      pcM = closedIfEither pc1 pc2
      rcM = closedIfEither rc1 rc2
      -- The newer existential is solved to the older. When the merge adds
      -- slots, keys or closedness the older lacks, the older is articulated
      -- first: solved to a fresh existential carrying the merged structure,
      -- with fresh components older than itself. The structure then lives in
      -- solutions, which every copy of either existential reaches through
      -- 'apply', rather than in one side's expression.
      -- A closed side's keys are a record value's field order, its layout.
      rsM
        | rc1 /= Closed && rc2 == Closed =
            [(k, t) | (k, _) <- rs2, Just t <- [lookup k rs1']] <> [r | r@(k, _) <- rs1', k `notElem` map fst rs2]
        | otherwise = rs1'
      mergeInto o (psO, pcO) (rsO, rcO) n g
        | length psO == length ps1'
        , Set.fromList (map fst rsO) == Set.fromList (map fst rsM)
        , pcO == pcM
        , rcO == rcM =
            solveExist n (ExistU o (ps1', pcM) (rsM, rcM)) g >>= maybe (return g) return
        | otherwise = do
            let prefix = if any isStructuralSlot ps1' || pcM == Closed && rcM == Closed then "_pattern_merge_" else "merge_"
                (gA, w) = tvarname g prefix
                (gB, cvs) = statefulMap (\gx _ -> tvarname gx prefix) gA ps1'
                (gC, dvs) = statefulMap (\gx _ -> tvarname gx "merge_key_") gB rsM
                bare x = ExistU x ([], Open) ([], Open)
                cs = map bare cvs
                ds = [(k, bare d) | ((k, _), d) <- zipSame rsM dvs]
                wT = ExistU w (cs, pcM) (ds, rcM)
                fresh = ExistG w (cs, pcM) (ds, rcM) : map index cvs ++ map index dvs
            when (any (\x -> occursIn o x || occursIn n x) (map (apply g) (ps1' <> map snd rsM))) $
              subtypeError ta tb "Infinite type: a value would contain itself"
            gD <- solveExistWith o wT fresh gC
              >>= maybe (Left $ "Cannot articulate an existential missing from the context:" <+> pretty o) return
            gE <- foldM (\gx (t, c) -> subtype scope (apply gx t) c gx) gD (zipSame ps1' cs)
            gF <- foldM (\gx ((_, t), (_, d)) -> subtype scope (apply gx t) d gx) gE (zipSame rsM ds)
            solveExist n (apply gF wT) gF >>= maybe (return gF) return

  -- Check gammaSolved first: if either is already solved, skip access2
  case (Map.lookup v1 (gammaSolved g4), Map.lookup v2 (gammaSolved g4)) of
    (Just t1, Just t2) -> subtype scope t1 t2 g4
    (Just t1, _)       -> subtype scope t1 tb g4
    (_, Just t2)       -> subtype scope ta t2 g4
    _ -> case access2 v1 v2 g4 of
      -- InstLReach: v1 is newer than v2
      Just _ -> mergeInto v2 (ps2, pc2) (rs2, rc2) v1 g4
      Nothing -> case access2 v2 v1 g4 of
        -- InstRReach: v2 is newer than v1
        Just _ -> mergeInto v1 (ps1, pc1) (rs1, rc1) v2 g4
        Nothing -> return g4

--  g1[Ea],>Eb,Eb |- [Eb/x]B <=: Ea -| g2,>Eb,g3
-- ----------------------------------------- InstRAllL
--  g1[Ea] |- Forall x. B <=: Ea -| g2
instantiate scope (ForallU x b) tb@(ExistU _ ([], _) _) g1 =
  instantiate
    scope
    (substitute x b) -- [Eb/x]B
    tb -- Ea
    (g1 +> MarkG x +> ExistG x ([], Open) ([], Open)) -- g1[Ea],>Eb,Eb
    >>= cut (MarkG x)
--  g1 |- t
-- ----------------------------------------- InstRSolve
--  g1,Ea,g2 |- t <=: Ea -| g1,Ea=t,g2
instantiate scope ta (ExistU v ([], _) ([], _)) g1 = do
  g1' <- propagateExistGRecords scope v ta g1
  g1'' <- propagateExistGPositional scope v ta g1'
  case lookupU v g1'' of
    Just t  -> subtype scope ta t g1'' >>= specializeExist scope v t ta
    Nothing -> solveExist v ta g1'' >>= maybe (return g1'') return

--  g1 |- t
-- ----------------------------------------- instLSolve
--  g1,Ea,g2 |- Ea <=: t -| g1,Ea=t,g2
instantiate scope (ExistU v ([], _) ([], _)) tb g1 = do
  g1' <- propagateExistGRecords scope v tb g1
  g1'' <- propagateExistGPositional scope v tb g1'
  case lookupU v g1'' of
    Just t  -> subtype scope t tb g1'' >>= specializeExist scope v t tb
    Nothing -> solveExist v tb g1'' >>= maybe (return g1'') return

instantiate _ ta tb _ = subtypeError ta tb "Unexpected types"

-- | A named record against a record-shaped existential, in either order.
-- Fields are compared in the direction of the enclosing relation: with the
-- named record on the left of @<:@ its fields are on the left, and with the
-- existential on the left its fields are. Swapping the arguments to share
-- one rule would compare every field backwards, which is right only for
-- invariant fields -- @Int@ fills a @?Int@ field, not the reverse, and a
-- polymorphic field value must meet the declared type on the right.
instantiateRecord :: Scope -> Bool -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
instantiateRecord scope namedOnLeft ta@(NamU _ _ _ rs1) tb@(ExistU v _ (rs2@(_ : _), rc)) g1 = do
  let keyset1 = Set.fromList $ map fst rs1
      keyset2 = Set.fromList $ map fst rs2
  _ <- case rc of
    -- if the existential keys are closed, the the ta and tb keys must be identical
    Closed -> case (Set.toList (keyset2 Set.\\ keyset1), Set.toList (keyset1 Set.\\ keyset2)) of
      ([], []) -> return ()
      (k : _, _) -> missingField lhs rhs k
      (_, k : _) -> subtypeError lhs rhs $ "The record has a field" <+> squotes (pretty k) <+> "the value lacks"
    -- if the existential keys are open, then all existential keys must be in
    -- ta, but not vice versa
    Open -> case Set.toList (keyset2 Set.\\ keyset1) of
      [] -> return ()
      (k : _) -> missingField lhs rhs k

  g2 <-
    foldM
      (\g' (t1, t2) -> fieldSub t1 t2 g')
      g1
      [(t1, t2) | (k1, t1) <- rs1, (k2, t2) <- rs2, k1 == k2]
  -- Also process record-key constraints accumulated on @v@ via earlier
  -- merges (its own ExistG entry, plus any solved alias of @v@ shaped
  -- @ExistU v _ rs@) that are NOT in the expression's @rs2@. Without
  -- this, merged constraints contributed to @v@ via a sibling existential
  -- get dropped when @v@ is pinned to a concrete @NamU@.
  let rs2Keys = Set.fromList (map fst rs2)
      extraRecs =
        [ r
        | r@(k, _) <- accumulatedRecords v g2
        , Set.notMember k rs2Keys
        ]
  g3 <-
    foldM
      (\g' (k, vt) -> case lookup k rs1 of
                        Just tat -> fieldSub tat vt g'
                        Nothing -> missingField lhs rhs k)
      g2
      extraRecs
  solveExist v ta g3 >>= maybe (subtypeError ta tb "Error in NamU with existential keys") return
  where
    (lhs, rhs) = if namedOnLeft then (ta, tb) else (tb, ta)
    -- a named field against the existential's field, in the relation's
    -- own direction
    fieldSub nt et
      | namedOnLeft = subtype scope nt et
      | otherwise = subtype scope et nt
instantiateRecord _ _ ta tb _ = subtypeError ta tb "Expected a record against a record existential"


-- | When a bare existential @v@ (no records on the expression form) is about
-- to be solved to a type @t@, gather every record-key constraint that has
-- been associated with @v@ -- both from @v@'s own ExistG entry AND from
-- every solved alias of @v@ in @gammaSolved@ (i.e. any other existential
-- whose solution is shaped @ExistU v _ rs@). Unify each constraint against
-- @t@'s matching field BEFORE the actual solve.
--
-- Without this, records that landed on a sibling existential during a
-- prior @extendRec@-driven merge get silently dropped when @v@ is pinned
-- to a concrete @NamU@: the apply-ExistU \"FIXME\" path strips them on
-- dereference, and downstream class-method dispatch fails because the
-- container existential attached to one of those dropped keys is never
-- solved.
--
-- This is a no-op when @v@ has no associated records, when @v@ is already
-- solved, or when @t@ is not a @NamU@ (function / effect / optional
-- targets can't structurally absorb record-key constraints).
-- | Collect every record-key constraint that has been associated with @v@:
-- @v@'s own ExistG entry plus every solved alias of @v@ in @gammaSolved@
-- (i.e. any existential whose solution dereferences to @ExistU v _ rs@).
-- Deduplicates by key, preferring @v@'s own entries.
accumulatedRecords :: TVar -> Gamma -> [(Key, TypeU)]
accumulatedRecords v g =
  let ownRecs = case access1 v g of
        Just (_, ExistG _ _ (rs, _)) -> rs
        _ -> []
   in if null ownRecs
        -- Cheap pre-check: when v has no own record-key constraints in
        -- gamma, there are no aliased records to harvest either (empirical
        -- observation across the test suite -- a record-bearing alias only
        -- arises from an extendRec merge that also adds records to v's own
        -- ExistG entry). This short-circuit eliminates most of the
        -- O(|gammaSolved|) walks that this helper would otherwise do,
        -- because most existentials in flight are forall-renames or class
        -- dictionaries with no record-key constraints at all.
        then []
        else
          let aliasRecs =
                [ r
                | sol <- Map.elems (gammaSolved g)
                , ExistU v' _ (rs, _) <- [sol]
                , v' == v
                , r <- rs
                ]
              seen0 = Set.fromList (map fst ownRecs)
           in ownRecs ++ [r | r@(k, _) <- aliasRecs, Set.notMember k seen0]

propagateExistGRecords :: Scope -> TVar -> TypeU -> Gamma -> Either MDoc Gamma
propagateExistGRecords scope v t g = case t of
  NamU _ _ _ taRecs ->
    foldM
      (\g' (k, vt) -> case lookup k taRecs of
                        Just tat -> subtype scope tat vt g'
                        Nothing -> missingField t (ExistU v ([], Open) ([], Open)) k)
      g
      (accumulatedRecords v g)
  _ -> Right g

missingField :: TypeU -> TypeU -> Key -> Either MDoc a
missingField ta tb k = subtypeError ta tb $ "The record has no field" <+> squotes (pretty k)

-- | Positional (tuple) counterpart of 'accumulatedRecords': the field-slot
-- constraint lists attached to a bare existential @v@ through solved
-- structural existential aliases in gammaSolved -- the @[slot]@ list a
-- tuple-index getter @.0 v@ or field setter @(.0 = e) v@ leaves behind.
-- Each element is one alias's slot list, indexed by tuple position. Unlike
-- the record case, the ExistU/ExistU merge does not copy these onto @v@'s
-- own ExistG entry, so the solved aliases are the only place they live.
--
-- A getter's alias is keyed by its @_pattern_@ var, but a setter's chains
-- through an unrelated var (e.g. a caller's forall), so we cannot filter on
-- the alias key. We instead require at least one slot to be a getter/setter
-- structural slot (@_pattern_@ / @set_slot_@), which both identifies the
-- alias as accessor-derived and excludes the positional existentials that
-- ordinary @AppU@ (list/vector/user-type) unification produces. Callers
-- only invoke this once @v@ is solved to a ground type, keeping the
-- gammaSolved walk off the hot path.
accumulatedPositionalSets :: TVar -> Gamma -> [[TypeU]]
accumulatedPositionalSets v g
  -- Cheap gate: a structural alias for @v@ is only ever written through
  -- 'cacheSolved', which records @v@ in 'gammaPositionalReceivers'. When
  -- @v@ is absent there are no aliases to harvest, so skip the
  -- O(|gammaSolved|) walk. This keeps the walk off the hot ground-solve
  -- path, where almost every existential has no positional constraint.
  -- INVARIANT: 'cacheSolved' must stay the sole writer of structural
  -- aliases into 'gammaSolved'; a bypass would make this gate silently
  -- return [] and drop the constraint.
  | not (Set.member v (gammaPositionalReceivers g)) = []
  | otherwise =
      [ ps
      | (_, ExistU v' (ps, _) _) <- Map.toList (gammaSolved g)
      , derefBare v' == v
      , any isStructuralSlot ps
      ]
  where
    -- The receiver an alias names is not always the one that goes ground.
    -- A lambda parameter synthesized in a `where` binding is solved to the
    -- call site's existential first, so the alias still points at the
    -- original while the ground solve arrives at the far end of the chain.
    -- Follow bare existentials -- never a structural one, which would
    -- discard the very slots being harvested.
    derefBare :: TVar -> TVar
    derefBare = go (16 :: Int)
      where
        go 0 x = x
        go fuel x = case Map.lookup x (gammaSolved g) of
          Just (ExistU y ([], _) ([], _)) -> go (fuel - 1 :: Int) y
          _ -> x

-- | Whether a ground type is a tuple (@IsTuple args@), definitely not a
-- tuple (@NotTuple@ -- a record, primitive, or non-tuple type constructor),
-- or not yet decided (@UndecidedTuple@ -- an existential, forall, or other
-- not-yet-ground form). Type aliases are reduced before deciding, so a
-- @type Pair a b = (a, b)@ resolves to @IsTuple@.
data TupleShape = IsTuple [TypeU] | NotTuple | UndecidedTuple

classifyTupleShape :: Scope -> TypeU -> TupleShape
classifyTupleShape scope = go (0 :: Int)
  where
    go fuel t
      | fuel > 100 = UndecidedTuple
      | otherwise = case t of
          AppU (VarU (TV nm)) args
            | isTupleName nm -> IsTuple args
            | Map.member (TV nm) scope -> reduced fuel t
            | otherwise -> NotTuple
          VarU (TV nm)
            | Map.member (TV nm) scope -> reduced fuel t
            | otherwise -> NotTuple
          NamU {} -> NotTuple
          _ -> UndecidedTuple
    reduced fuel t = maybe NotTuple (go (fuel + 1)) (TE.reduceType scope t)

-- | When a bare existential @v@ is solved to a ground type, reconcile it
-- with any positional field-slot constraints accumulated on @v@ (see
-- 'accumulatedPositionalSets'). If @v@ is solved to a tuple, push each
-- tuple element into the corresponding slot: this pins a getter's
-- result-slot (a projection @.0 v@ whose type would otherwise surface as an
-- unresolved generic once @v@ is solved wholesale) and a setter's set-value
-- slot (so @(.0 = e) v@ enforces the field type just as it does on a
-- concrete receiver). If @v@ carries a positional constraint but is solved
-- to a non-tuple, a destructuring pattern was applied to a value that is not
-- a tuple -- reject it here rather than deferring to a codegen crash on the
-- projection. Mirrors 'propagateExistGRecords' for positional slots. The
-- shape classification skips the gammaSolved walk for not-yet-ground solves.
propagateExistGPositional :: Scope -> TVar -> TypeU -> Gamma -> Either MDoc Gamma
propagateExistGPositional scope v t g = case classifyTupleShape scope t of
  UndecidedTuple -> Right g
  IsTuple tupleArgs ->
    foldM
      (\gAcc ps ->
         if length ps > length tupleArgs
           then subtypeError t t $
             "tuple arity" <+> pretty (length tupleArgs)
               <+> "required, index" <+> pretty (length ps - 1) <+> "given"
           else foldM
                  (\g' (slot, elemT) -> subtype scope elemT slot g')
                  gAcc
                  (zipPrefix ps tupleArgs))
      g
      (accumulatedPositionalSets v g)
  NotTuple -> case accumulatedPositionalSets v g of
    [] -> Right g
    _  -> subtypeError t t $
      "a destructuring pattern requires a tuple, but the value has type"
        <+> parens (pretty t)

-- | After a subtype check succeeds between a solved existential's current
-- value and a new type, check if the new type is more specialized (a
-- descendant in the alias hierarchy). If so, update the solution.
-- E.g., if ?a = List Int and we check against Deque Int, update to Deque Int
-- since Deque is a specialization of List.
specializeExist :: Scope -> TVar -> TypeU -> TypeU -> Gamma -> Either MDoc Gamma
specializeExist scope v currentType newType g
  | isMoreSpecialized scope newType currentType = Right $ cacheSolved v newType g
  | otherwise = Right g

-- | Check if t1 is a more specialized (descendant) alias of t2.
-- t1 is more specialized if it has an alias definition that evaluates to
-- t2's head constructor, while t2 does not evaluate to t1's head.
isMoreSpecialized :: Scope -> TypeU -> TypeU -> Bool
isMoreSpecialized scope (AppU (VarU v1) _) (AppU (VarU v2) _) =
  v1 /= v2 && reducesToHead scope v1 v2
  where
    reducesToHead scope' src target =
      case Map.lookup src scope' of
        Just ((ps, _, _, _, _) : _)
          | all isGenericParam ps && not (null ps) ->
            let n = length ps
                freshVars = [VarU (TV (MT.show' i <> "__spec_cmp")) | i <- [0 .. n - 1]]
                app = AppU (VarU src) freshVars
            in case TE.evaluateType scope' app of
                 Right (AppU (VarU headV) _) -> headV == target
                 _ -> False
        _ -> False
    isGenericParam (Left _) = True
    isGenericParam _ = False
isMoreSpecialized _ _ _ = False

solve :: TVar -> TypeU -> Either MDoc GammaIndex
solve v t
  | occursIn v t =
      Left $ "Infinite recursion, cannot substitute" <+> pretty v <+> "into type" <+> pretty t
  | otherwise = Right (SolvedG v t)

occursIn :: TVar -> TypeU -> Bool
occursIn v' (VarU v'') = v' == v''
occursIn _ (NatVarU _) = False
occursIn _ (IntVarU _) = False
occursIn v' (ExistU v'' (ps, _) (rs, _)) = v' == v'' || any (occursIn v') ps || any (occursIn v' . snd) rs
occursIn v' (ForallU _ t') = occursIn v' t'
occursIn v' (FunU ts t') = any (occursIn v') ts || occursIn v' t'
occursIn v' (AppU t' ts) = occursIn v' t' || any (occursIn v') ts
occursIn v' (NamU _ _ ps rs) = any (occursIn v') ps || any (occursIn v' . snd) rs
occursIn v' (EffectU _ t') = occursIn v' t'
occursIn v' (OptionalU t') = occursIn v' t'
occursIn _ (NatLitU _) = False
occursIn v' (NatAddU a b) = occursIn v' a || occursIn v' b
occursIn v' (NatMulU a b) = occursIn v' a || occursIn v' b
occursIn v' (NatSubU a b) = occursIn v' a || occursIn v' b
occursIn v' (NatDivU a b) = occursIn v' a || occursIn v' b
occursIn _ NatVoidU = False
occursIn _ (StrVarU _) = False
occursIn _ (StrLitU _) = False
occursIn v' (StrConcatU a b) = occursIn v' a || occursIn v' b
occursIn _ StrVoidU = False
occursIn _ (RecVarU _) = False
occursIn _ RecEmptyU = False
occursIn v' (RecExtendU _ a b) = occursIn v' a || occursIn v' b
occursIn v' (RecUnionU a b) = occursIn v' a || occursIn v' b
occursIn v' (RecDiffU a _) = occursIn v' a
occursIn v' (RecIntersectU a b) = occursIn v' a || occursIn v' b
occursIn v' (RecRestrictU a b) = occursIn v' a || occursIn v' b
occursIn v' (RecDiffListU a b) = occursIn v' a || occursIn v' b
occursIn _ RecVoidU = False
occursIn _ (ListVarU _) = False
occursIn v' (ListLitU es) = any (occursIn v') es
occursIn v' (ListAppU a b) = occursIn v' a || occursIn v' b
occursIn _ ListVoidU = False
occursIn _ (SetVarU _) = False
occursIn _ SetEmptyU = False
occursIn v' (SetLitU es) = any (occursIn v') es
occursIn v' (SetUnionU a b) = occursIn v' a || occursIn v' b
occursIn v' (SetInterU a b) = occursIn v' a || occursIn v' b
occursIn v' (SetDiffU a b) = occursIn v' a || occursIn v' b
occursIn _ SetVoidU = False
occursIn v' (KeysU r) = occursIn v' r
occursIn v' (ListToSetU l) = occursIn v' l
occursIn v' (SizeU c) = occursIn v' c
occursIn v' (ProjectFieldU r f) = occursIn v' r || occursIn v' f
occursIn v' (RecSingletonU k vt) = occursIn v' k || occursIn v' vt
occursIn v' (LabeledU _ t') = occursIn v' t'

-- | Record a solved variable in the gamma map cache. When the solution is
-- a structural alias @ExistU rv (ps, _) _@ whose slots came from a tuple
-- getter/setter (see 'isStructuralSlot'), also record the receiver @rv@ in
-- 'gammaPositionalReceivers'. This is the only site that writes such an
-- alias into 'gammaSolved', so it is a complete (grow-only) index of the
-- receivers 'accumulatedPositionalSets' would otherwise scan for.
cacheSolved :: TVar -> TypeU -> Gamma -> Gamma
cacheSolved v t g =
  let g' = g {gammaSolved = Map.insert v t (gammaSolved g)}
   in case t of
        -- Either this solution carries structural slots, or it links a
        -- receiver that already had some to a new existential. Both make
        -- the target a receiver; without the second the marker is lost the
        -- first time a parameter existential is solved to another one.
        ExistU rv (ps, _) _
          | any isStructuralSlot ps
              || Set.member v (gammaPositionalReceivers g) ->
              g' {gammaPositionalReceivers = Set.insert rv (gammaPositionalReceivers g')}
        _ -> g'

-- | A positional slot introduced by a tuple-index getter (@_pattern_@) or a
-- field setter (@set_slot_@). Distinguishes accessor-derived slots from the
-- positional existentials ordinary @AppU@ (list/vector/user-type)
-- unification produces.
isStructuralSlot :: TypeU -> Bool
isStructuralSlot (ExistU (TV nm) _ _) =
  MT.isPrefixOf "_pattern_" nm || MT.isPrefixOf "set_slot_" nm
isStructuralSlot _ = False

occursCheck :: TypeU -> TypeU -> Text -> Either MDoc ()
occursCheck t1 t2 place =
  if Set.member t1 (free t2)
    then subtypeError t1 t2 $ "Occurs check at" <+> pretty place
    else Right ()

{- | substitute all appearances of a given variable with an existential
[t/v]A
-}
substitute :: TVar -> TypeU -> TypeU
substitute v = substituteTVar v (ExistU v ([], Open) ([], Open))

-- | Each Type variable of @vs@ an existential of its name ('substitute').
openVars :: Set.Set TVar -> TypeU -> TypeU
openVars vs t = foldr substitute t (Set.toList vs)

-- | A gamma in which the signature variables @vs@, rigid while a body was
-- checked, are unknowns: each one's VarG becomes an existential in its own
-- slot (those of @constrained@, which only constraints name and have none,
-- are added as one; an effect variable in @vs@ is not a Type variable),
-- the types and constraints gamma stores read them as those existentials,
-- and nothing is held rigid any more.
openRigidGamma :: Set.Set TVar -> Set.Set TVar -> Gamma -> Gamma
openRigidGamma vs constrained g =
  g
    { gammaContext = IntMap.map entry (gammaContext g)
    , gammaExist = Map.union (Map.fromList [(v, slot) | (slot, VarG v) <- IntMap.toList (gammaContext g), Set.member v vs]) (gammaExist g)
    , gammaSolved = Map.map open (gammaSolved g)
    , gammaKindSubs = Map.map open (gammaKindSubs g)
    , gammaConstraints = map (mapConstraintTypes open) (gammaConstraints g)
    , gammaWanteds = [w {wPred = mapConstraintTypes open (wPred w)} | w <- gammaWanteds g]
    , gammaDeferred = [(open a, open b) | (a, b) <- gammaDeferred g]
    , gammaDeferredAt = Map.mapKeys (\(a, b) -> (open a, open b)) (gammaDeferredAt g)
    , gammaAssumedConstraints = map (mapConstraintTypes open) <$> gammaAssumedConstraints g
    , gammaRigid = Nothing
    , gammaRigidNats = Set.empty
    , gammaRigidSlots = Set.empty
    , gammaRigidDomain = []
    }
    `addMissing` [v | v <- Set.toList constrained, not (any (isVarG v) (IntMap.elems (gammaContext g)))]
  where
    addMissing = foldl (+>)
    isVarG v (VarG w) = v == w
    isVarG _ _ = False
    open = openVars vs
    entry e = case e of
      VarG v | Set.member v vs -> ExistG v ([], Open) ([], Open)
      AnnG x t -> AnnG x (open t)
      ExistG v (ps, po) (rs, ro) -> ExistG v (map open ps, po) ([(k, open t) | (k, t) <- rs], ro)
      SolvedG v t -> SolvedG v (open t)
      _ -> e
    mapConstraintTypes f c = case c of
      Constraint cls ts -> Constraint cls (map f ts)
      CMember a b -> CMember (f a) (f b)
      CSubset a b -> CSubset (f a) (f b)
      CDisjoint a b -> CDisjoint (f a) (f b)

-- | Find an unsolved ExistG by TVar. O(log N) via gammaExist index.
-- Returns the slot and entry if found.
access1 :: TVar -> Gamma -> Maybe (Int, GammaIndex)
access1 v g = do
  slot <- Map.lookup v (gammaExist g)
  entry <- IntMap.lookup slot (gammaContext g)
  return (slot, entry)

-- | Check if ExistG v1 has a HIGHER slot (= newer) than ExistG v2.
-- Used for InstLReach/InstRReach ordering.
access2 :: TVar -> TVar -> Gamma -> Maybe (Int, Int)
access2 v1 v2 g = do
  s1 <- Map.lookup v1 (gammaExist g)
  s2 <- Map.lookup v2 (gammaExist g)
  if s1 > s2 then Just (s1, s2) else Nothing

-- | Solve an ExistG: replace it with SolvedG in place. O(log N).
-- Returns Right Nothing if the ExistG is not found (already solved).
-- Returns Left on solve error (e.g., occurs check). Returns Right (Just g) on success.
solveExist :: TVar -> TypeU -> Gamma -> Either MDoc (Maybe Gamma)
solveExist v t g = case Map.lookup v (gammaExist g) of
  Nothing -> Right Nothing
  Just slot -> do
    solved <- solve v t
    return . Just $ cacheSolved v t $ g
      { gammaContext = IntMap.insert slot solved (gammaContext g)
      , gammaExist = Map.delete v (gammaExist g)
      }

-- | Solve an ExistG and insert additional entries between the solved
-- position and the next older entry. O(log N + K) where K = length extras,
-- plus O(B) for a band of B entries when the band is respread.
-- The first element of extras gets the highest sub-slot (= newest).
-- Returns Right Nothing if ExistG not found. Left on solve error.
--
-- The extras are spread over the free slots below the entry, so that an
-- extra can itself be solved with extras later. When the free slots run
-- out, every entry of the band -- the slots from the entry's owning
-- multiple of 'slotSpacing' down to, but excluding, the next multiple --
-- is spread evenly over the band again. A band boundary is the only slot
-- 'gammaTrimAfter' and 'gammaSlot' ever hold, so moving entries within a
-- band changes no saved slot.
solveExistWith :: TVar -> TypeU -> [GammaIndex] -> Gamma -> Either MDoc (Maybe Gamma)
solveExistWith v t extras g = case Map.lookup v (gammaExist g) of
  Nothing -> Right Nothing
  Just slot -> do
    solved <- solve v t
    let top = slotSpacing * ((slot + slotSpacing - 1) `div` slotSpacing)
        bottom = top - slotSpacing
        inBand s = s > bottom && s < top
        older = maybe bottom (max bottom . fst) (IntMap.lookupLT slot (gammaContext g))
        step = (slot - older) `div` (length extras + 1)
        g1 = cacheSolved v t $ g {gammaExist = Map.delete v (gammaExist g)}
    if step >= 1
      then return . Just $ placeEntries g1 ((slot, solved) : zipPrefix [slot - step, slot - 2 * step ..] extras)
      else do
        let band = IntMap.toDescList . fst . IntMap.split top . snd $ IntMap.split bottom (gammaContext g)
            ordered
              | inBand slot = concat [if s == slot then solved : extras else [e] | (s, e) <- band]
              | otherwise = extras <> map snd band
            bandStep = slotSpacing `div` (length ordered + 1)
        when (bandStep < 1) $
          Left $ "Too many type variables to infer at once while articulating" <+> pretty v
        let cleared = unindexEntries False band $
              g1 {gammaContext = foldl' (flip IntMap.delete) (gammaContext g1) (map fst band)}
            g2 = if inBand slot then cleared else placeEntries cleared [(slot, solved)]
        return . Just $ placeEntries g2 (zipPrefix [top - bandStep, top - 2 * bandStep ..] ordered)
  where
    placeEntries = foldl' $ \g' (s, x) ->
      g' { gammaContext = IntMap.insert s x (gammaContext g')
         , gammaExist = case x of
             ExistG ev _ _ -> Map.insert ev s (gammaExist g')
             _ -> gammaExist g'
         , gammaAnn = indexAnn s x (gammaAnn g')
         }

-- | Look up a solved existential type variable. O(log N) via gammaSolved.
lookupU :: TVar -> Gamma -> Maybe TypeU
lookupU v g = Map.lookup v (gammaSolved g)

-- | Look up an annotation type variable: its newest entry in the context.
lookupE :: EVar -> Gamma -> Maybe TypeU
lookupE v g =
  listToMaybe
    [ t
    | s <- Map.findWithDefault [] v (gammaAnn g)
    , Just (AnnG v' t) <- [IntMap.lookup s (gammaContext g)]
    , v' == v
    ]

-- | Record an annotation's slot in the index, newest (highest) first.
indexAnn :: Int -> GammaIndex -> Map.Map EVar [Int] -> Map.Map EVar [Int]
indexAnn s (AnnG v _) = Map.alter (Just . Data.List.insertBy (flip compare) s . fromMaybe []) v
indexAnn _ _ = id

-- | The side indexes without the given entries, removed from the context;
-- with @dropSolved@, their cached solutions go too.
unindexEntries :: Bool -> [(Int, GammaIndex)] -> Gamma -> Gamma
unindexEntries dropSolved removed g =
  g
    { gammaExist = foldl' (flip Map.delete) (gammaExist g) [v | (_, ExistG v _ _) <- removed]
    , gammaSolved =
        if dropSolved
          then foldl' (flip Map.delete) (gammaSolved g) [v | (_, SolvedG v _) <- removed]
          else gammaSolved g
    , gammaAnn = foldl' dropAnn (gammaAnn g) removed
    }
  where
    dropAnn m (s, AnnG v _) = Map.update (\ss -> case filter (/= s) ss of [] -> Nothing; ss' -> Just ss') v m
    dropAnn m _ = m

-- | Remove context entries newer than (and including) a marker. O(N) in
-- removed entries for cleanup; O(log N) for the IntMap split itself.
cut :: GammaIndex -> Gamma -> Either MDoc Gamma
cut marker g = do
  -- Find the marker's slot by scanning (markers are infrequent)
  markerSlot <- case [s | (s, gi) <- IntMap.toDescList (gammaContext g), gi == marker] of
    (s : _) -> Right s
    [] -> Left $ "Empty cut" <+> pretty marker
  -- Everything with slot < markerSlot is kept (older entries)
  let (kept, removed) = IntMap.spanAntitone (< markerSlot) (gammaContext g)
  return . unindexEntries True (IntMap.toList removed) $ g {gammaContext = kept}

-- | Convert context to a list (newest first) for iteration/debugging.
gammaContextList :: Gamma -> [GammaIndex]
gammaContextList g = map snd (IntMap.toDescList (gammaContext g))

-- | Trim context back to the state it had at a given slot counter value.
-- Removes every entry added since: those at or above the threshold, and
-- the band just below it, which holds only the extras of the entry at the
-- threshold (see 'solveExistWith').
gammaTrimAfter :: Int -> Gamma -> Gamma
gammaTrimAfter slotThreshold g =
  let (kept, removed) = IntMap.spanAntitone (<= slotThreshold - slotSpacing) (gammaContext g)
   in unindexEntries True (IntMap.toList removed) g {gammaContext = kept, gammaSlot = slotThreshold}

selectorType :: Gamma -> Selector -> MorlocMonad (Gamma, TypeU)
selectorType g0 SelectorEnd = do
  let (g1, s) = newvar "_pattern_" g0
  return (g1, s)
selectorType g0 (SelectorIdx x xs) = do
  -- highest index in this pattern, matching tuple must be at least this long
  let maxIndex = maximum (map fst (x : xs))

  -- combine groups, e.g.: .(.1.(0,1), .1.2, .2) --> .(.1.(0,1,2), .2)
  xs' <- mapM (secondM weaveSelectors) (groupSort (x : xs))

  (g1, ts) <- statefulMapM (makeIndexType xs') g0 (take (maxIndex + 1) [0 ..])

  return $ newvarRich (ts, Open) ([], Closed) "_pattern_" g1
  where
    makeIndexType :: [(Int, Selector)] -> Gamma -> Int -> MorlocMonad (Gamma, TypeU)
    makeIndexType xs' g i = case lookup i xs' of
      (Just s) -> selectorType g s
      Nothing -> selectorType g SelectorEnd
selectorType g0 (SelectorKey x xs) = do
  xs' <- mapM (secondM weaveSelectors) (groupSort (x : xs))
  (g1, ss) <- statefulMapM (\gx (k, s) -> second ((,) (Key k)) <$> selectorType gx s) g0 xs'
  return $ newvarRich ([], Closed) (ss, Open) "_pattern_" g1
selectorType g0 (SelectorBracketIndex s) = do
  -- The receiver must be a list; bracket-index strips one Array layer
  -- and the inner selector applies to the element type. Produce an
  -- existential @Array a@ where @a@ is the type the inner selector
  -- expects of an element.
  (g1, elemT) <- selectorType g0 s
  let listConT = VarU BT.list
  return (g1, AppU listConT [elemT])
selectorType g0 SelectorBracketSlice = do
  -- The receiver must be a list; slice preserves the Array shape.
  -- Produce an @Array a@ existential with a fresh element type.
  let (g1, elemT) = newvar "_pattern_slice_" g0
  let listConT = VarU BT.list
  return (g1, AppU listConT [elemT])

weaveSelectors :: [Selector] -> MorlocMonad Selector
weaveSelectors [] = return SelectorEnd
weaveSelectors (s0 : ss0) = foldrM weavePair s0 ss0
  where
    weavePair :: Selector -> Selector -> MorlocMonad Selector
    weavePair SelectorEnd s = return s
    weavePair s SelectorEnd = return s
    weavePair (SelectorIdx s1 ss1) (SelectorIdx s2 ss2) = do
      xs <- mapM (secondM weaveSelectors) (groupSort ((s1 : ss1) <> (s2 : ss2)))
      return $ SelectorIdx (head xs) (tail xs)
    weavePair (SelectorKey s1 ss1) (SelectorKey s2 ss2) = do
      xs <- mapM (secondM weaveSelectors) (groupSort ((s1 : ss1) <> (s2 : ss2)))
      return $ SelectorKey (head xs) (tail xs)
    weavePair x@(SelectorKey _ _) y@(SelectorIdx _ _) = weavePair y x
    weavePair (SelectorIdx _ _) (SelectorKey _ _) = MM.throwCompilerBug "Bad pattern, cannot merge index and keyword patterns"
    -- Bracket selectors cannot be merged with field selectors at the
    -- same position: a value is either a tuple/record or an array,
    -- not both. The desugar only ever weaves siblings of the same
    -- kind, so reaching this branch means a malformed selector.
    weavePair _ _ = MM.throwCompilerBug "Bad pattern, cannot merge bracket selectors with field selectors at the same position"

selectorGetter :: TypeU -> Selector -> [TypeU]
selectorGetter t SelectorEnd = [t]
selectorGetter (ExistU _ _ (ks, _)) (SelectorKey x xs) =
  concat [maybe [] (\t -> selectorGetter t s) (lookup (Key k) ks) | (k, s) <- (x : xs)]
selectorGetter (ExistU _ (ts, _) _) (SelectorIdx x xs) =
  concat [selectorGetter (ts !! i) s | (i, s) <- (x : xs)]
-- Bracket-index on @Array a@ strips one Array layer and recurses on the
-- element type. Receiver type is either @AppU list [a]@ (typical, from
-- the desugar's @[a]@ syntax) or an existential whose first positional
-- type-arg is the element type (less common). Both shapes are handled.
selectorGetter (AppU _ (elemT : _)) (SelectorBracketIndex s) =
  selectorGetter elemT s
selectorGetter (ExistU _ (elemT : _, _) _) (SelectorBracketIndex s) =
  selectorGetter elemT s
-- Bracket-slice preserves the Array shape; the receiver type IS the
-- result type.
selectorGetter t SelectorBracketSlice = [t]
selectorGetter _ _ = error "Unreachable"

-- | Seat a setter's value types into the type it writes them into: walk
-- the selector, replace the type at each written path with the value's
-- type, and leave everything else -- including a record's key order,
-- which is its layout -- as it was.
--
-- Nothing when the type has no shape to walk into at some step: a
-- receiver that is still an opaque variable, an index past a tuple's
-- end, a key the record does not have. Those are all reported as type
-- errors elsewhere, so the caller falls back rather than deciding here.
selectorSetter ::
  [TypeU] -> -- types to which the selected fields are set
  Selector -> -- current selector pattern
  TypeU -> -- current type that is being updated
  Maybe TypeU -- modified return type
selectorSetter setTypes0 s0 t0 = fst <$> f t0 setTypes0 s0
  where
    f ::
      TypeU ->
      [TypeU] ->
      Selector ->
      Maybe (TypeU, [TypeU]) -- the modified type and the list of remaining setters
    f _ (t : ts) SelectorEnd = Just (t, ts)
    f _ [] SelectorEnd = Nothing
    -- Walk selectors left-to-right so the i-th selector consumes the i-th
    -- value from setTypes1; foldr would walk right-to-left and swap them.
    f (ExistU v (ts, tc) (ks, kc)) setTypes1 (SelectorKey s ss) = do
      (ks', setTypes2) <- foldlM subKey (ks, setTypes1) (s : ss)
      return (ExistU v (ts, tc) (ks', kc), setTypes2)
    f (NamU o v ps ks) setTypes1 (SelectorKey s ss) = do
      (ks', setTypes2) <- foldlM subKey (ks, setTypes1) (s : ss)
      return (NamU o v ps ks', setTypes2)
    -- handle non-existential records
    --  * note that this may well change the field type of the record, this should
    --    raise an error later if such changes are not allowed
    f (ExistU v (ts, tc) (ks, kc)) setTypes1 (SelectorIdx s ss) = do
      (ts', setTypes2) <- foldlM subIdx (ts, setTypes1) (s : ss)
      return (ExistU v (ts', tc) (ks, kc), setTypes2)
    -- handle non-existential tuples
    f (AppU t ts) setTypes1 (SelectorIdx s ss)
      | (VarU (BT.tuple (length ts))) == t = do
          (ts', setTypes2) <- foldlM subIdx (ts, setTypes1) (s : ss)
          return (AppU t ts', setTypes2)
    -- Bracket selectors are not valid as setter targets: there is no
    -- well-defined "set the i-th element of a list" semantics in the
    -- record-setter framework, and the parser explicitly rejects
    -- setters on accessor chains containing brackets.
    f _ _ _ = Nothing

    subKey :: ([(Key, TypeU)], [TypeU]) -> (Text, Selector) -> Maybe ([(Key, TypeU)], [TypeU])
    subKey (ks, setTypesN) (k, s) = do
      priorType <- lookup (Key k) ks
      (newType, setTypesN') <- f priorType setTypesN s
      return ([if k' == k then (Key k, newType) else x | x@(Key k', _) <- ks], setTypesN')

    subIdx :: ([TypeU], [TypeU]) -> (Int, Selector) -> Maybe ([TypeU], [TypeU])
    subIdx (ts, setTypesN) (i, s)
      | i < length ts = do
          (newType, setTypesN') <- f (ts !! i) setTypesN s
          return (take i ts <> [newType] <> drop (i + 1) ts, setTypesN')
      | otherwise = Nothing

extendList :: [a] -> [a] -> ([a], [a])
extendList [] ys = (ys, ys)
extendList xs [] = (xs, xs)
extendList (x : xs) (y : ys) =
  let (xs', ys') = extendList xs ys
   in (x : xs', y : ys')

extendRec ::
  (Ord k) =>
  Scope ->
  Gamma ->
  [(k, TypeU)] ->
  [(k, TypeU)] ->
  Either MDoc (Gamma, [(k, TypeU)], [(k, TypeU)])
extendRec scope g0 xs ys = do
  g1 <-
    foldlM
      ( \g (k, x) ->
          maybe
            (return g)
            (\y -> subtype scope x y g)
            (lookup k ys)
      )
      g0
      xs
  return $
    ( g1
    , xs <> [y | y@(k, _) <- ys, Set.notMember k setX]
    , ys <> [x | x@(k, _) <- xs, Set.notMember k setY]
    )
  where
    setX = Set.fromList (map fst xs)
    setY = Set.fromList (map fst ys)

newvar :: Text -> Gamma -> (Gamma, TypeU)
newvar = newvarRich ([], Open) ([], Open)

newvarRich ::
  -- | type parameters
  ([TypeU], OpenOrClosed) ->
  -- | key-value pairs
  ([(Key, TypeU)], OpenOrClosed) ->
  -- | prefix, just for readability
  Text ->
  Gamma ->
  (Gamma, TypeU)
newvarRich ps rs prefix g =
  let (g', v) = tvarname g prefix
   in (g' +> ExistG v ps rs, ExistU v ps rs)

-- | standardize quantifier names, for example, replace `a -> b` with `v0 -> v1`.
rename :: Gamma -> TypeU -> (Gamma, TypeU)
rename g0 t0 =
  let (g1, t1, _) = renameWithMap g0 t0 in (g1, t1)

-- | Variant of 'rename' that also returns a rewrite function that can
-- be applied to associated TypeU values (for example, the constraints
-- in a function signature) so they pick up the same fresh-name
-- substitutions. Used by 'renameEType' to keep a signature's
-- constraint clauses in sync with the renamed type.
renameWithMap :: Gamma -> TypeU -> (Gamma, TypeU, TypeU -> TypeU)
renameWithMap g0 (ForallU v@(TV s) t0) =
  let (g1, v') = tvarname g0 (s <> "@q")
      (g2, t1, rw) = renameWithMap g1 t0
      t2 = substituteTVar v (VarU v') t1
      rw' = substituteTVar v (VarU v') . rw
   in (g2, ForallU v' t2, rw')
-- After stripping ForallU, rename NatVarU / StrVarU / RecVarU / ListVarU
-- and effect-row variables to fresh names. All are implicitly
-- forall-quantified and need per-instantiation freshening so multiple
-- uses of a polymorphic function don't accidentally share a
-- kind-variable name across call sites.
renameWithMap g0 t0 =
  let nvs = nub (collectNatVarNames t0)
      svs = nub (collectStrVarNames t0)
      rvs = nub (collectRecVarNames t0)
      lvs = nub (collectListVarNames t0)
      evs = nub (collectEffVarNames t0)
   in if null nvs && null svs && null rvs && null lvs && null evs
      then (g0, t0, id)
      else
        let freshMap suffix g vs =
              second Map.fromList (statefulMap (\gx v@(TV s) -> second ((,) v) (tvarname gx (s <> suffix))) g vs)
            (g1, natMap) = freshMap "@n" g0 nvs
            (g2, strMap) = freshMap "@s" g1 svs
            (g3, recMap) = freshMap "@r" g2 rvs
            (g4, listMap) = freshMap "@l" g3 lvs
            (g5, effMap) = freshMap "@e" g4 evs
            rw = renameKindedVars natMap strMap recMap listMap effMap
         in (g5, rw t0, rw)

-- | Rename a signature's TypeU together with its primitive constraints.
-- Both share the same fresh-name substitutions so a constraint like
-- @CDisjoint (KeysU r1) (KeysU r2)@ tracks the same renamed @r1@ and
-- @r2@ that appear in the renamed type.
renameEType :: Gamma -> EType -> (Gamma, EType)
renameEType g0 et =
  let (g1, t', rw) = renameWithMap g0 (etype et)
      cs' = Set.map (renameConstraint rw) (econs et)
   in (g1, et { etype = t', econs = cs' })
  where
    renameConstraint rw (Constraint cls ts) = Constraint cls (map rw ts)
    renameConstraint rw (CMember a s) = CMember (rw a) (rw s)
    renameConstraint rw (CSubset a b) = CSubset (rw a) (rw b)
    renameConstraint rw (CDisjoint a b) = CDisjoint (rw a) (rw b)

-- | Rename kind-variable occurrences according to per-kind name maps.
-- Mirrors the old renameNatVars but additionally renames StrVarU,
-- RecVarU, ListVarU and effect-row variables. Each kind has its own map
-- so name spaces stay disjoint.
renameKindedVars ::
  Map.Map TVar TVar ->  -- Nat-var renames
  Map.Map TVar TVar ->  -- Str-var renames
  Map.Map TVar TVar ->  -- Rec-var renames
  Map.Map TVar TVar ->  -- List-var renames
  Map.Map TVar TVar ->  -- Eff-var renames
  TypeU -> TypeU
renameKindedVars natM strM recM listM effM = go
  where
    renN v = Map.findWithDefault v v natM
    renS v = Map.findWithDefault v v strM
    renR v = Map.findWithDefault v v recM
    renL v = Map.findWithDefault v v listM
    renE v = Map.findWithDefault v v effM
    goEff (EffectSet ls) = EffectSet ls
    goEff (EffectVar v) = EffectVar (renE v)
    goEff (EffectUnion a b) = EffectUnion (goEff a) (goEff b)
    go (NatVarU v) = NatVarU (renN v)
    go (IntVarU v) = IntVarU (renN v)
    go (StrVarU v) = StrVarU (renS v)
    go (RecVarU v) = RecVarU (renR v)
    go (VarU v) = VarU v
    go (ExistU v (ts, tc) (rs, rc)) = ExistU v (map go ts, tc) ([(k, go t) | (k, t) <- rs], rc)
    go (ForallU v t) = ForallU v (go t)
    go (FunU ts t) = FunU (map go ts) (go t)
    go (AppU t ts) = AppU (go t) (map go ts)
    go (NamU n o ps rs) = NamU n o (map go ps) [(k, go t) | (k, t) <- rs]
    go (EffectU effs t) = mkEffectU (goEff effs) (go t)
    go (OptionalU t) = OptionalU (go t)
    go t@(NatLitU _) = t
    go (NatAddU a b) = NatAddU (go a) (go b)
    go (NatMulU a b) = NatMulU (go a) (go b)
    go (NatSubU a b) = NatSubU (go a) (go b)
    go (NatDivU a b) = NatDivU (go a) (go b)
    go t@NatVoidU = t
    go t@(StrLitU _) = t
    go (StrConcatU a b) = StrConcatU (go a) (go b)
    go t@StrVoidU = t
    go t@RecEmptyU = t
    go (RecExtendU k a b) = RecExtendU k (go a) (go b)
    go (RecUnionU a b) = RecUnionU (go a) (go b)
    go (RecDiffU a ks) = RecDiffU (go a) ks
    go (RecIntersectU a b) = RecIntersectU (go a) (go b)
    go (RecRestrictU a b) = RecRestrictU (go a) (go b)
    go (RecDiffListU a b) = RecDiffListU (go a) (go b)
    go t@RecVoidU = t
    go (ListVarU v) = ListVarU (renL v)
    go (ListLitU es) = ListLitU (map go es)
    go (ListAppU a b) = ListAppU (go a) (go b)
    go t@ListVoidU = t
    go t@(SetVarU _) = t
    go t@SetEmptyU = t
    go (SetLitU es) = SetLitU (map go es)
    go (SetUnionU a b) = SetUnionU (go a) (go b)
    go (SetInterU a b) = SetInterU (go a) (go b)
    go (SetDiffU a b) = SetDiffU (go a) (go b)
    go t@SetVoidU = t
    go (KeysU r) = KeysU (go r)
    go (ListToSetU l) = ListToSetU (go l)
    go (SizeU c) = SizeU (go c)
    go (ProjectFieldU r f) = ProjectFieldU (go r) (go f)
    go (RecSingletonU k v) = RecSingletonU (go k) (go v)
    go (LabeledU n t) = LabeledU n (go t)

{- | Rename all generic type variables (ForallU-bound and ExistU) to clean
letters from a lazy pool: a, b, c, ..., z, a1, b1, ..., z1, a2, ...
Avoids names already used by concrete types in the expression.
-}
cleanTypeName :: TypeU -> TypeU
cleanTypeName t0 =
  let (vs, body) = unqualify t0
      evs = collectExistVars body
      nvs = collectNatVarNames body
      svs = collectStrVarNames body
      rvs = collectRecVarNames body
      allGeneric = nub (vs ++ evs ++ nvs ++ svs ++ rvs)
      fixed = collectFixedNames (Set.fromList allGeneric) body
      pool = filter (\(TV n) -> Set.notMember n fixed) letterPool
      renameMap = Map.fromList (zipPrefix allGeneric pool)
      renamedBody = applyVarRenaming renameMap body
      renamedVs = map (\v -> Map.findWithDefault v v renameMap) vs
   in simplifyNats $ qualify renamedVs renamedBody

-- | Simplify nat arithmetic in types (e.g., 34 + (4 + 5) -> 43)
simplifyNats :: TypeU -> TypeU
simplifyNats = go
  where
    go (NatAddU a b) = trySimplify (NatAddU (go a) (go b))
    go (NatMulU a b) = trySimplify (NatMulU (go a) (go b))
    go (NatSubU a b) = trySimplify (NatSubU (go a) (go b))
    go (NatDivU a b) = trySimplify (NatDivU (go a) (go b))
    go (AppU f ts) = AppU (go f) (map go ts)
    go (FunU ts r) = FunU (map go ts) (go r)
    go (ForallU v t) = ForallU v (go t)
    go (NamU o v ps es) = NamU o v (map go ps) [(k, go t) | (k, t) <- es]
    go (ExistU v (ps, pc) (rs, rc)) = ExistU v (map go ps, pc) ([(k, go t) | (k, t) <- rs], rc)
    go (EffectU e t) = EffectU e (go t)
    go (OptionalU t) = OptionalU (go t)
    go t@(NatVarU _) = t
    go t@(IntVarU _) = t
    go (LabeledU n t) = LabeledU n (go t)
    go t = t

    trySimplify nat = case typeUToNatExpr nat of
      Just ne
        | NS.hasOpaqueDivision (NS.normalize ne) -> nat
        | otherwise -> natExprToTypeU (NS.sopToNatExpr (NS.normalize ne))
      Nothing -> nat

letterPool :: [TVar]
letterPool =
  [ TV (MT.singleton c <> suffix)
  | suffix <- "" : map MT.show' [1 :: Int ..]
  , c <- ['a' .. 'z']
  ]

collectExistVars :: TypeU -> [TVar]
collectExistVars = go
  where
    go (VarU _) = []
    go (NatVarU _) = []
    go (IntVarU _) = []
    go (ExistU v (ts, _) (rs, _)) = v : concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrVarU _) = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go (RecVarU _) = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListVarU _) = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go (SetVarU _) = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect NatVarU variable names from a type (for renaming)
collectNatVarNames :: TypeU -> [TVar]
collectNatVarNames = go
  where
    go (NatVarU v) = [v]
    go (IntVarU v) = [v]
    go (VarU _) = []
    go (ExistU _ (ts, _) (rs, _)) = concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrVarU _) = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go (RecVarU _) = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListVarU _) = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go (SetVarU _) = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect StrVarU variable names from a type. Mirrors collectNatVarNames.
-- Used by the resolveStrLabels bridge that turns runtime Str-literal args
-- into type-level Str solutions when the function uses f@Str labels.
collectStrVarNames :: TypeU -> [TVar]
collectStrVarNames = go
  where
    go (StrVarU v) = [v]
    go (VarU _) = []
    go (NatVarU _) = []
    go (IntVarU _) = []
    go (ExistU _ (ts, _) (rs, _)) = concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go (RecVarU _) = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListVarU _) = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go (SetVarU _) = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect RecVarU variable names from a type. Mirrors collectNatVarNames.
collectRecVarNames :: TypeU -> [TVar]
collectRecVarNames = go
  where
    go (RecVarU v) = [v]
    go (VarU _) = []
    go (NatVarU _) = []
    go (IntVarU _) = []
    go (StrVarU _) = []
    go (ExistU _ (ts, _) (rs, _)) = concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListVarU _) = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go (SetVarU _) = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect ListVarU variable names from a type. Mirrors collectStrVarNames.
-- Used by the resolveListLabels bridge that turns runtime [Str]-literal args
-- into type-level List solutions when the function uses l:[Str] labels.
collectListVarNames :: TypeU -> [TVar]
collectListVarNames = go
  where
    go (ListVarU v) = [v]
    go (VarU _) = []
    go (NatVarU _) = []
    go (IntVarU _) = []
    go (StrVarU _) = []
    go (RecVarU _) = []
    go (SetVarU _) = []
    go (ExistU _ (ts, _) (rs, _)) = concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect effect-row variable names ('EffectVar' inside 'EffectU').
-- Mirrors collectNatVarNames; effect variables are their own
-- implicitly-quantified namespace and need per-instantiation freshening.
collectEffVarNames :: TypeU -> [TVar]
collectEffVarNames = go
  where
    go (EffectU effs t) = effectSetVars effs ++ go t
    go (VarU _) = []
    go (NatVarU _) = []
    go (IntVarU _) = []
    go (StrVarU _) = []
    go (RecVarU _) = []
    go (ListVarU _) = []
    go (SetVarU _) = []
    go (ExistU _ (ts, _) (rs, _)) = concatMap go ts ++ concatMap (go . snd) rs
    go (ForallU _ t) = go t
    go (FunU ts t) = concatMap go (t : ts)
    go (AppU t ts) = concatMap go (t : ts)
    go (NamU _ _ ps rs) = concatMap go ps ++ concatMap (go . snd) rs
    go (OptionalU t) = go t
    go (NatLitU _) = []
    go (NatAddU a b) = go a ++ go b
    go (NatMulU a b) = go a ++ go b
    go (NatSubU a b) = go a ++ go b
    go (NatDivU a b) = go a ++ go b
    go NatVoidU = []
    go (StrLitU _) = []
    go (StrConcatU a b) = go a ++ go b
    go StrVoidU = []
    go RecEmptyU = []
    go (RecExtendU _ a b) = go a ++ go b
    go (RecUnionU a b) = go a ++ go b
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = go a ++ go b
    go (RecRestrictU a b) = go a ++ go b
    go (RecDiffListU a b) = go a ++ go b
    go RecVoidU = []
    go (ListLitU es) = concatMap go es
    go (ListAppU a b) = go a ++ go b
    go ListVoidU = []
    go SetEmptyU = []
    go (SetLitU es) = concatMap go es
    go (SetUnionU a b) = go a ++ go b
    go (SetInterU a b) = go a ++ go b
    go (SetDiffU a b) = go a ++ go b
    go SetVoidU = []
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = go r ++ go f
    go (RecSingletonU k v) = go k ++ go v
    go (LabeledU _ t) = go t

-- | Collect every concrete effect label appearing in any effect row of a
-- type. Used to validate that effect labels are declared. Mirrors
-- 'collectEffVarNames' but accumulates labels rather than row variables.
collectEffLabels :: TypeU -> Set.Set EffectLabel
collectEffLabels = go
  where
    go (EffectU effs t) = Set.union (resolveEffectSet effs) (go t)
    go (ExistU _ (ts, _) (rs, _)) = Set.unions (map go ts ++ map (go . snd) rs)
    go (ForallU _ t) = go t
    go (FunU ts t) = Set.unions (map go (t : ts))
    go (AppU t ts) = Set.unions (map go (t : ts))
    go (NamU _ _ ps rs) = Set.unions (map go ps ++ map (go . snd) rs)
    go (OptionalU t) = go t
    go (NatAddU a b) = Set.union (go a) (go b)
    go (NatMulU a b) = Set.union (go a) (go b)
    go (NatSubU a b) = Set.union (go a) (go b)
    go (NatDivU a b) = Set.union (go a) (go b)
    go (StrConcatU a b) = Set.union (go a) (go b)
    go (RecExtendU _ a b) = Set.union (go a) (go b)
    go (RecUnionU a b) = Set.union (go a) (go b)
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = Set.union (go a) (go b)
    go (RecRestrictU a b) = Set.union (go a) (go b)
    go (RecDiffListU a b) = Set.union (go a) (go b)
    go (ListLitU es) = Set.unions (map go es)
    go (ListAppU a b) = Set.union (go a) (go b)
    go (SetLitU es) = Set.unions (map go es)
    go (SetUnionU a b) = Set.union (go a) (go b)
    go (SetInterU a b) = Set.union (go a) (go b)
    go (SetDiffU a b) = Set.union (go a) (go b)
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = Set.union (go r) (go f)
    go (RecSingletonU k v) = Set.union (go k) (go v)
    go (LabeledU _ t) = go t
    go _ = Set.empty

collectFixedNames :: Set.Set TVar -> TypeU -> Set.Set Text
collectFixedNames generics = go
  where
    go (VarU v)
      | Set.member v generics = Set.empty
      | otherwise = Set.singleton (unTVar v)
    go (NatVarU _) = Set.empty
    go (IntVarU _) = Set.empty
    go (ExistU _ (ts, _) (rs, _)) = Set.unions (map go ts ++ map (go . snd) rs)
    go (ForallU _ t) = go t
    go (FunU ts t) = Set.unions $ map go (t : ts)
    go (AppU t ts) = Set.unions $ map go (t : ts)
    go (NamU _ (TV n) ps rs) =
      Set.insert n $ Set.unions (map go ps ++ map (go . snd) rs)
    go (EffectU _ t) = go t
    go (OptionalU t) = go t
    go (NatLitU _) = Set.empty
    go (NatAddU a b) = Set.union (go a) (go b)
    go (NatMulU a b) = Set.union (go a) (go b)
    go (NatSubU a b) = Set.union (go a) (go b)
    go (NatDivU a b) = Set.union (go a) (go b)
    go NatVoidU = Set.empty
    go (StrVarU _) = Set.empty
    go (StrLitU _) = Set.empty
    go (StrConcatU a b) = Set.union (go a) (go b)
    go StrVoidU = Set.empty
    go (RecVarU _) = Set.empty
    go RecEmptyU = Set.empty
    go (RecExtendU _ a b) = Set.union (go a) (go b)
    go (RecUnionU a b) = Set.union (go a) (go b)
    go (RecDiffU a _) = go a
    go (RecIntersectU a b) = Set.union (go a) (go b)
    go (RecRestrictU a b) = Set.union (go a) (go b)
    go (RecDiffListU a b) = Set.union (go a) (go b)
    go RecVoidU = Set.empty
    go (ListVarU _) = Set.empty
    go (ListLitU es) = Set.unions (map go es)
    go (ListAppU a b) = Set.union (go a) (go b)
    go ListVoidU = Set.empty
    go (SetVarU _) = Set.empty
    go SetEmptyU = Set.empty
    go (SetLitU es) = Set.unions (map go es)
    go (SetUnionU a b) = Set.union (go a) (go b)
    go (SetInterU a b) = Set.union (go a) (go b)
    go (SetDiffU a b) = Set.union (go a) (go b)
    go SetVoidU = Set.empty
    go (KeysU r) = go r
    go (ListToSetU l) = go l
    go (SizeU c) = go c
    go (ProjectFieldU r f) = Set.union (go r) (go f)
    go (RecSingletonU k v) = Set.union (go k) (go v)
    go (LabeledU _ t) = go t

applyVarRenaming :: Map.Map TVar TVar -> TypeU -> TypeU
applyVarRenaming m = go
  where
    ren v = Map.findWithDefault v v m
    go (VarU v) = VarU (ren v)
    go (NatVarU v) = NatVarU (ren v)
    go (IntVarU v) = IntVarU (ren v)
    go (ExistU v (ts, tc) (rs, rc)) =
      ExistU (ren v) (map go ts, tc) ([(k, go t) | (k, t) <- rs], rc)
    go (ForallU v t) = ForallU (ren v) (go t)
    go (FunU ts t) = FunU (map go ts) (go t)
    go (AppU t ts) = AppU (go t) (map go ts)
    go (NamU n o ps rs) = NamU n o (map go ps) [(k, go t) | (k, t) <- rs]
    go (EffectU effs t) = EffectU effs (go t)
    go (OptionalU t) = OptionalU (go t)
    go t@(NatLitU _) = t
    go (NatAddU a b) = NatAddU (go a) (go b)
    go (NatMulU a b) = NatMulU (go a) (go b)
    go (NatSubU a b) = NatSubU (go a) (go b)
    go (NatDivU a b) = NatDivU (go a) (go b)
    go t@NatVoidU = t
    -- StrVarU and RecVarU must be renamed by the same map as VarU so
    -- references to a kinded type-level variable stay in sync after
    -- renaming. Treating them as inert was a bug that caused
    -- Holder (r + {x=Int}) signatures to lose the connection between
    -- the input r and the output r after cleanTypeName.
    go (StrVarU v) = StrVarU (ren v)
    go t@(StrLitU _) = t
    go (StrConcatU a b) = StrConcatU (go a) (go b)
    go t@StrVoidU = t
    go (RecVarU v) = RecVarU (ren v)
    go t@RecEmptyU = t
    go (RecExtendU k a b) = RecExtendU k (go a) (go b)
    go (RecUnionU a b) = RecUnionU (go a) (go b)
    go (RecDiffU a ks) = RecDiffU (go a) ks
    go (RecIntersectU a b) = RecIntersectU (go a) (go b)
    go (RecRestrictU a b) = RecRestrictU (go a) (go b)
    go (RecDiffListU a b) = RecDiffListU (go a) (go b)
    go t@RecVoidU = t
    go (ListVarU v) = ListVarU (ren v)
    go (ListLitU es) = ListLitU (map go es)
    go (ListAppU a b) = ListAppU (go a) (go b)
    go t@ListVoidU = t
    go (SetVarU v) = SetVarU (ren v)
    go t@SetEmptyU = t
    go (SetLitU es) = SetLitU (map go es)
    go (SetUnionU a b) = SetUnionU (go a) (go b)
    go (SetInterU a b) = SetInterU (go a) (go b)
    go (SetDiffU a b) = SetDiffU (go a) (go b)
    go t@SetVoidU = t
    go (KeysU r) = KeysU (go r)
    go (ListToSetU l) = ListToSetU (go l)
    go (SizeU c) = SizeU (go c)
    go (ProjectFieldU r f) = ProjectFieldU (go r) (go f)
    go (RecSingletonU k v) = RecSingletonU (go k) (go v)
    go (LabeledU n t) = LabeledU n (go t)

-- | User-facing constraint display for diagnostics. Strips internal
-- rename suffixes (e.g. @r\@r0@ -> @r@) by routing through
-- 'prettyTypeU' on each TypeU sub-term, and adds parentheses around
-- compound arguments so the rendered form can be copy-pasted directly
-- into a function signature's @=>@ clause. Mirrors the structure of
-- the 'Pretty' instance in 'Morloc.Namespace.Type' but produces a
-- copy-paste-ready surface.
prettyConstraint :: Constraint -> MDoc
prettyConstraint (Constraint cls ts) = pretty cls <+> hsep (map argDoc ts)
prettyConstraint (CMember a s) = "Member" <+> argDoc a <+> argDoc s
prettyConstraint (CSubset a b) = "Subset" <+> argDoc a <+> argDoc b
prettyConstraint (CDisjoint a b) = "Disjoint" <+> argDoc a <+> argDoc b

-- | Render a constraint argument: atomic types (single variables or
-- literals) appear bare; compound types (applications, operators)
-- get parenthesised so the output reads as one would write the
-- constraint in a signature.
argDoc :: TypeU -> MDoc
argDoc t = if isAtomicType t then prettyTypeU t else parens (prettyTypeU t)

isAtomicType :: TypeU -> Bool
isAtomicType (VarU _) = True
isAtomicType (NatVarU _) = True
isAtomicType (IntVarU _) = True
isAtomicType (StrVarU _) = True
isAtomicType (RecVarU _) = True
isAtomicType (ListVarU _) = True
isAtomicType (SetVarU _) = True
isAtomicType (NatLitU _) = True
isAtomicType (StrLitU _) = True
isAtomicType (ListLitU _) = True
isAtomicType (SetLitU _) = True
isAtomicType RecEmptyU = True
isAtomicType (RecExtendU _ _ _) = True  -- {f=a, ...} is bracket-delimited
isAtomicType (NamU _ _ [] _) = True
isAtomicType _ = False

-- | User-facing type display: clean variable names, no forall, no angle brackets.
prettyTypeU :: TypeU -> MDoc
prettyTypeU = renderTypeU . cleanTypeName

-- | A signature as written: its constraints and its type, with the
-- variables it names rather than fresh letters.
prettySignature :: [Constraint] -> Map.Map TVar Int -> TypeU -> MDoc
prettySignature cs labels t0 = case map constraintDoc cs of
  [] -> renderTypeU t
  [c] -> c <+> "=>" <+> renderTypeU t
  ds -> tupled ds <+> "=>" <+> renderTypeU t
  where
    -- the labels a signature's arguments carry (@w\@Int@), by position
    t = relabel t0
    byPosition = Map.fromList [(i, v) | (v, i) <- Map.toList labels]
    relabel (ForallU v x) = ForallU v (relabel x)
    relabel (FunU args r) =
      FunU [maybe a (`LabeledU` a) (Map.lookup i byPosition) | (i, a) <- indexed args] r
    relabel x = x
    constraintDoc (Constraint cls ts) = pretty cls <+> hsep (map arg ts)
    constraintDoc (CMember a b) = "Member" <+> arg a <+> arg b
    constraintDoc (CSubset a b) = "Subset" <+> arg a <+> arg b
    constraintDoc (CDisjoint a b) = "Disjoint" <+> arg a <+> arg b
    arg x = if isAtomicType x then renderTypeU x else parens (renderTypeU x)

-- | Render a type with the variable names it has.
renderTypeU :: TypeU -> MDoc
renderTypeU t0 = f True (snd (unqualify t0))
  where
    tv (TV v) = pretty (MT.takeWhile (/= '@') v)

    f _ (VarU v) = tv v
    f _ (NatVarU v) = tv v
    f _ (IntVarU v) = tv v
    -- 'prettyTypeU' is the clean generalized-signature renderer used by
    -- `morloc typecheck`. The existential/generic distinction is not
    -- reliable here (an unsolved existential in a generalized signature
    -- is, to the user, just a type variable), so render it like any
    -- other variable -- not with the '*a' diagnostic convention.
    f _ (ExistU v ([], _) ([], _)) = tv v
    f _ (AppU (VarU (TV "List")) [t]) = "[" <> f True t <> "]"
    f _ (AppU (VarU (TV n)) ts) | isTupleName n = "(" <> hcat (punctuate ", " (map (f True) ts)) <> ")"
    f _ (EffectU effs t) = prettyEffectSet effs <+> layerU t
    f _ (OptionalU t) = "?" <> f False t
    f _ (NatLitU n) = pretty n
    f _ (NatAddU a b) = "(" <> f True a <+> "+" <+> f True b <> ")"
    f _ (NatMulU a b) = "(" <> f True a <+> "*" <+> f True b <> ")"
    f _ (NatSubU a b) = "(" <> f True a <+> "-" <+> f True b <> ")"
    f _ (NatDivU a b) = "(" <> f True a <+> "/" <+> f True b <> ")"
    f _ NatVoidU = "_"
    f _ (StrVarU v) = tv v
    f _ (StrLitU s) = dquotes (pretty s)
    f _ (StrConcatU a b) = "(" <> f True a <+> "+" <+> f True b <> ")"
    f _ StrVoidU = "_"
    f _ (RecVarU v) = tv v
    f _ RecEmptyU = "{}"
    f _ rec@(RecExtendU _ _ _)
      | (fields, RecEmptyU) <- collectExtends rec =
          braces (hcat (punctuate ", " [pretty k <> "=" <> f False t | (k, t) <- fields]))
      | (fields, tl) <- collectExtends rec =
          "(" <> f True tl <+> hsep ["+" <+> pretty k <> "=" <> f False t | (k, t) <- fields] <> ")"
    f _ (RecUnionU a b) = "(" <> f True a <+> "+" <+> f True b <> ")"
    f _ (RecDiffU a ks) = "(" <> f True a <+> "-" <+> braces (hcat (punctuate "," (map pretty ks))) <> ")"
    f _ (RecIntersectU a b) = "(" <> f True a <+> "&" <+> f True b <> ")"
    f _ (RecRestrictU a b) = "(" <> f True a <+> "#" <+> f True b <> ")"
    f _ (RecDiffListU a b) = "(" <> f True a <+> "-" <+> f True b <> ")"
    f _ RecVoidU = "_"
    f _ (ListVarU v) = tv v
    f _ (ListLitU es) = "[" <> hcat (punctuate ", " (map listElem es)) <> "]"
    f _ (ListAppU a b) = "(" <> f True a <+> "+" <+> f True b <> ")"
    f _ ListVoidU = "_"
    f _ (SetVarU v) = tv v
    f _ SetEmptyU = "{}"
    f _ (SetLitU es) = "{" <> hcat (punctuate ", " (map (f True) es)) <> "}"
    f _ (SetUnionU a b) = "(" <> f True a <+> "+" <+> f True b <> ")"
    f _ (SetInterU a b) = "(" <> f True a <+> "&" <+> f True b <> ")"
    f _ (SetDiffU a b) = "(" <> f True a <+> "-" <+> f True b <> ")"
    f _ SetVoidU = "_"
    f _ (KeysU r) = "Keys" <+> f False r
    f _ (ListToSetU l) = "ListToSet" <+> f False l
    f _ (SizeU c) = "Size" <+> f False c
    f _ (ProjectFieldU r fld) = "ProjectField" <+> f False r <+> f False fld
    f _ (RecSingletonU k v) = "Singleton" <+> f False k <+> f False v
    f _ (LabeledU (TV n) t) = pretty n <> "@" <> f False t
    f _ (NamU _ n [] rs)
      | n == anonRecordVar = braces (hsep (punctuate "," [pretty k <> "=" <> f True t | (k, t) <- rs]))
      | otherwise = pretty n
    f _ (ExistU _ (ts@(_ : _), pc) ([], _)) = parens (hcat (punctuate ", " (map (f True) ts <> rest pc)))
    f _ (ExistU _ ([], _) (rs@(_ : _), rc)) = braces (hcat (punctuate ", " ([pretty k <> "=" <> f False t | (k, t) <- rs] <> rest rc)))
    f False t = parens (f True t)
    f _ (ExistU v (ts, _) (rs, _)) =
      tv v
        <+> list (map (f False) ts)
        <+> list [tupled [pretty k, f True t] | (k, t) <- rs]
    f _ (FunU [] t) = "() -> " <> f True t
    f _ (FunU ts t) = hsep $ punctuate " ->" (map arrowArg ts <> [f True t])
    f _ (ForallU _ t) = f True t
    f _ (AppU t ts) = hsep $ map (f False) (t : ts)
    f _ (NamU _ n ps _) =
      let params = if null ps
                   then mempty
                   else space <> hsep (map (f False) ps)
      in pretty n <> params
    layerU t@(EffectU _ _) = parens (f True t)
    layerU t = f False t
    arrowArg t@(FunU _ _) = parens (f True t)
    arrowArg t = f True t
    rest Open = ["..."]
    rest Closed = []
    -- a type-level list's Str elements are written as tick names
    listElem (StrLitU str) = "'" <> pretty str
    listElem e = f True e

-- | Render two TypeUs with a shared rename pool so distinct freshened
-- variables get distinct clean names. Without this, calling
-- 'prettyTypeU' on each side independently would grab the pool's
-- first letter twice and render as e.g. @a ~ a@.
prettyTypeUPair :: TypeU -> TypeU -> (MDoc, MDoc)
prettyTypeUPair t1 t2 =
  case unqualify (cleanTypeName (FunU [t1] t2)) of
    (_, FunU [t1'] t2') -> (pretty t1', pretty t2')
    _                   -> (pretty t1,  pretty t2)

tvarname :: Gamma -> Text -> (Gamma, TVar)
tvarname g prefix =
  let i = gammaCounter g
   in (g {gammaCounter = i + 1}, TV (prefix <> MT.pack (show i)))

evarname :: Gamma -> Text -> (Gamma, EVar)
evarname g prefix =
  let i = gammaCounter g
   in (g {gammaCounter = i + 1}, EV (prefix <> "@@" <> MT.pack (show i)))

-- | A quantified type with each of its variables a fresh existential, and
-- the substitution.
instantiateAll :: Gamma -> TypeU -> (Gamma, TypeU -> TypeU, TypeU)
instantiateAll g0 t0 =
  let (vs, body) = unqualify t0
      (g1, exs) = statefulMap (\g w -> newvar (unTVar w <> "_") g) g0 vs
      sub t = foldr (\(w, x) acc -> substituteTVar w x acc) t (zipSame vs exs)
   in (g1, sub, sub body)

-- debugging -------------------

enter :: MDoc -> MorlocMonad ()
enter d = do
  depth <- MM.incDepth
  insetSay $ "--" <> pretty depth <> "-->" <+> d

insetSay :: MDoc -> MorlocMonad ()
insetSay d = do
  MM.sayVVV $ " :" <+> d

seeType :: TypeU -> MorlocMonad ()
seeType t = insetSay $ pretty t

leave :: MDoc -> MorlocMonad ()
leave d = do
  depth <- MM.decDepth
  insetSay $ "<--" <> pretty (depth + 1) <> "--" <+> d

seeGamma :: Gamma -> MorlocMonad ()
seeGamma g = MM.sayVVV $ nest 4 $ "Gamma:" <> line <> vsep (map pretty (gammaContextList g))

peak :: (Foldable f) => ExprS g f c -> MorlocMonad ()
peak = insetSay . pretty

peakGen :: (Foldable f) => AnnoS g f c -> MorlocMonad ()
peakGen = insetSay . pretty

