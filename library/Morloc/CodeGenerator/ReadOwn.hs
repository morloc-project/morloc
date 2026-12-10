{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.ReadOwn
Description : Set and read the decision at every read of a native local

A C++ or Rust member decides, in one pure pass over a segment whose lets are
bound and whose last reads are marked ('decideTransfers'), what each read of a
native local does with the value where a sink takes ownership of it, and
what building each native manifold does with each of its context arguments.
Lowering prints the decision the node carries.
-}
module Morloc.CodeGenerator.ReadOwn
  ( Local (..)
  , Holdings
  , localHoldings
  , holdingOf
  , holdingViolations
  , decideTransfers
  , readTransfer
  , transferOrFail
  , unsetReads
  , movedBuilds
  , validateBound
  , validateDecided
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Forms (withContextTransfers)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), readTransfer, rnodeChildren)
import Morloc.CodeGenerator.LetBind (Enclosing (..), boundMode)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc (pretty, render, (<+>))
import Morloc.Data.Zip (zipSame)
import Morloc.Monad (compilerBugMsg)
import qualified Morloc.Data.Text as MT

-- | Whether a read names a let or slot, or a bound parameter.
data Local = LetLocal | BoundLocal
  deriving (Eq, Show)

-- | How each local of a manifold's own body holds its value, nested
-- manifolds aside: a parameter by its mode, a let by its binding, a carried
-- slot of a native loop by its mode, and a segment's root's parameter as
-- 'ParamBorrow' (OWN-12). @refParam@ says whether a borrowed parameter of a
-- type is a reference. An index bound two ways in one manifold has both.
type Holdings = Map.Map Int (Set.Set Holding)

localHoldings :: Text -> (TypeM -> Bool) -> Enclosing -> Holdings
localHoldings lang refParam enc = Map.fromListWith Set.union [(i, Set.singleton h) | (i, Just h) <- localsOf lang refParam enc]

-- | The locals of a manifold's own body with how each holds its value;
-- 'Nothing' for a let with no binding decided.
localsOf :: Text -> (TypeM -> Bool) -> Enclosing -> [(Int, Maybe Holding)]
localsOf lang refParam enc = params <> concatMap go (rnodeChildren top)
  where
    (top, params) = case enc of
      InSerial sm@(SerialManifold _ _ form _ _) -> (RSM sm, [(i, Just (param ParamBorrow t)) | Arg i t <- typeMofForm form, native t])
      InNative nm@(NativeManifoldM _ _ md form _) -> (RNM nm, nativeParams md form)
    nativeParams md form = case md of
      Modes _ ps _ _
        | length ps == length (typeMofForm form) ->
            [(i, Just (param pm t)) | (Arg i t, pm) <- zipSame (typeMofForm form) ps, native t]
      _ -> [(i, Nothing) | Arg i t <- typeMofForm form, native t]
    param pm t = if pm == ParamBorrow && refParam t then HRef else HValue
    -- the serial form of a parameter is never read as a native local
    native = nativeArg
    go n = case n of
      RSM _ -> []
      RNM _ -> []
      _ -> here n <> concatMap go (rnodeChildren n)
    here n = case n of
      RN (NativeLetBN i bd _ _) -> [(i, bindHolding i bd)]
      RS (NativeLetBS i bd _ _) -> [(i, bindHolding i bd)]
      RLS (LoopNLetB i bd _ _) -> [(i, bindHolding i bd)]
      RLN (LoopNLetB i bd _ _) -> [(i, bindHolding i bd)]
      RN (LoopNS _ sl starts _) -> case sl of
        Slots ms
          | length ms == length starts ->
              [(i, Just (if sm == SlotBorrowed then HRef else HValue)) | ((i, _), sm) <- zipSame starts ms]
        _ -> [(i, Nothing) | (i, _) <- starts]
      _ -> []
    bindHolding i bd = case bd of
      BindUnset -> Nothing
      _ -> case boundMode lang i bd of
        LetBorrow -> Just HRef
        LetLent {} -> Just HRef
        _ -> Just HValue

-- | How local @i@ holds its value in a manifold; 'Nothing' if it is not one
-- of the manifold's locals or is bound there two ways.
holdingOf :: Holdings -> Int -> Maybe Holding
holdingOf hs i = case Set.toList (Map.findWithDefault Set.empty i hs) of
  [h] -> Just h
  _ -> Nothing

-- | Every read under a segment decided as @decide enc@ says, given the
-- manifold whose body it is in (nested manifolds aside), what it names,
-- how the manifold holds it, its type, its local and its mark; and the
-- context arguments of every native manifold as @built enc@ says, given the
-- manifold whose body builds it and how that manifold holds each local.
-- Each is applied to a manifold once, so a member may share work across
-- the reads of one manifold. A read of a local the manifold does not hold
-- one way is a located compiler bug if @decide@ asks how it is held.
decideTransfers ::
  Text ->
  (TypeM -> Bool) ->
  (Enclosing -> Local -> Holding -> TypeF -> Int -> VarRead -> Transfer) ->
  (Enclosing -> (Int -> Holding) -> NativeManifold -> [Transfer]) ->
  SerialManifold ->
  SerialManifold
decideTransfers lang refParam decide built = mmap (defaultValue {mapSerialManifold = onSM, mapNativeManifold = onNM})
  where
    onSM sm@(SerialManifold m l form hf e) = SerialManifold m l form hf (within (InSerial sm) e)
    onNM nm@(NativeManifoldM m l md form e) = NativeManifoldM m l md form (within (InNative nm) e)
    within :: (MFunctor a) => Enclosing -> a -> a
    within enc x =
      let hs = localHoldings lang refParam enc
          single = Map.mapMaybe (\h -> case Set.toList h of [one] -> Just one; _ -> Nothing) hs
          dec = decide enc
          d local t i r = maybe TUnset (\h -> dec local h t i r) (Map.lookup i single)
          b nm
            | all (`Map.member` single) (contextLocals nm) = Just (built enc (\i -> Map.findWithDefault HValue i single) nm)
            | otherwise = Nothing
       in mgatedMap gate (defaultValue {mapNativeExpr = readN d, mapNativeManifold = build b}) x
    gate = defaultValue {gateNativeManifold = const False, gateSerialManifold = const False}
    readN d e = case e of
      LetVarON t i r _ -> LetVarON t i r (d LetLocal t i r)
      BndVarON t i r _ -> BndVarON t i r (d BoundLocal t i r)
      _ -> e
    build b nm@(NativeManifoldM m l md form e) = NativeManifoldM m l (maybe md (`withContextTransfers` md) (b nm)) form e

-- | The locals a native manifold takes as context arguments.
contextLocals :: NativeManifold -> [Int]
contextLocals (NativeManifoldM _ _ _ form _) = [i | Arg i t <- typeMofRs (manifoldContext form), nativeArg t]

-- | Every local index a manifold's own body binds more than once, with
-- how many times.
duplicateLocals :: Enclosing -> [(Int, Int)]
duplicateLocals enc = Map.toList (Map.filter (> 1) (Map.fromListWith (+) [(i, 1 :: Int) | i <- params <> concatMap go (rnodeChildren top)]))
  where
    (top, params) = case enc of
      InSerial sm@(SerialManifold _ _ form _ _) -> (RSM sm, [i | Arg i t <- typeMofForm form, nativeArg t])
      InNative nm@(NativeManifoldM _ _ _ form _) -> (RNM nm, [i | Arg i t <- typeMofForm form, nativeArg t])
    go n = case n of
      RSM _ -> []
      RNM _ -> []
      _ -> here n <> concatMap go (rnodeChildren n)
    here n = case n of
      RN (NativeLetBN i _ _ _) -> [i]
      RS (NativeLetBS i _ _ _) -> [i]
      RLS (LoopNLetB i _ _ _) -> [i]
      RLN (LoopNLetB i _ _ _) -> [i]
      RN (LoopNS _ _ starts _) -> map fst starts
      _ -> []

-- | The manifolds binding each let index of a segment, one entry per
-- binding; a manifold reached more than once is counted once.
segmentLets :: SerialManifold -> Map.Map Int [Int]
segmentLets sm@(SerialManifold r _ _ _ _) = Map.fromListWith (flip (<>)) [(i, [m]) | (i, m) <- snd (go r (Set.singleton r) (RSM sm))]
  where
    go m seen n = foldl' (step m) (seen, here m n) (rnodeChildren n)
    step m (seen, acc) c = case manifoldOf c of
      Just k
        | Set.member k seen -> (seen, acc)
        | otherwise -> fmap (acc <>) (go k (Set.insert k seen) c)
      Nothing -> fmap (acc <>) (go m seen c)
    manifoldOf c = case c of
      RSM (SerialManifold k _ _ _ _) -> Just k
      RNM (NativeManifoldM k _ _ _ _) -> Just k
      _ -> Nothing
    here m n = case n of
      RN (NativeLetBN i _ _ _) -> [(i, m)]
      RS (NativeLetBS i _ _ _) -> [(i, m)]
      RLS (LoopNLetB i _ _ _) -> [(i, m)]
      RLN (LoopNLetB i _ _ _) -> [(i, m)]
      _ -> []

nativeArg :: TypeM -> Bool
nativeArg t = case t of
  Native _ -> True
  Function _ _ -> True
  _ -> False

-- | The reads and context arguments, in the manifolds @inBody@ accepts,
-- whose transfer disagrees with how their manifold holds the local: a
-- local held one way, 'TLend' exactly where it is held as a reference, and
-- never a move of a reference.
holdingViolations :: Text -> (TypeM -> Bool) -> (Int -> Bool) -> SerialManifold -> [Text]
holdingViolations lang refParam inBody sm = go (RSM sm)
  where
    go n = case n of
      RSM s@(SerialManifold m _ _ _ _) -> inManifold (InSerial s) m n
      RNM nm@(NativeManifoldM m _ _ _ _) -> inManifold (InNative nm) m n
      _ -> concatMap go (rnodeChildren n)
    inManifold enc m n =
      let locals = localsOf lang refParam enc
          hs = Map.fromListWith Set.union [(i, Set.singleton h) | (i, Just h) <- locals]
          unbound = Set.fromList [i | (i, Nothing) <- locals]
          (own, nested) = foldMap body (rnodeChildren n)
       in (if inBody m then concatMap (check m hs unbound) own else []) <> concatMap go nested
    body n = case n of
      RSM _ -> ([], [n])
      RNM _ -> ([n], [n])
      _ -> ([n], []) <> foldMap body (rnodeChildren n)
    check m hs unbound n = case n of
      RN (LetVarON _ i _ t) -> verdict m hs unbound i t
      RN (BndVarON _ i _ t) -> verdict m hs unbound i t
      RNM (NativeManifoldM _ _ (Modes _ _ _ ts) form _) | length ts == length ctx ->
        concat [verdict m hs unbound i t | (Arg i ty, t) <- zipSame ctx ts, nativeArg ty]
        where
          ctx = typeMofRs (manifoldContext form)
      _ -> []
    verdict m hs unbound i t = case holdingOf hs i of
      Nothing | Set.member i unbound -> []
      Nothing -> [here m i <> " is not held one way: " <> MT.show' (Map.lookup i hs)]
      Just h
        | t == TMove, h == HRef -> [here m i <> " is moved, but it holds a reference"]
        | (t == TLend) /= (h == HRef) -> [here m i <> " is held " <> MT.show' h <> " but read " <> MT.show' t]
        | otherwise -> []
    here m i = lang <> " manifold " <> MT.show' m <> ": n" <> MT.show' i

-- | A decision a @lang@ printer reads, which every read has once its
-- segment's reads are decided.
transferOrFail :: (HasCallStack) => Text -> Transfer -> Transfer
transferOrFail lang TUnset = error (T.unpack (render (compilerBugMsg callStack (pretty lang <+> "read has no ownership decision" <> "; unreachable after validateDecided"))))
transferOrFail _ o = o

-- | The locals of the reads under a segment with no decision.
unsetReads :: SerialManifold -> [Int]
unsetReads sm = go (RSM sm)
  where
    go n = here n <> concatMap go (rnodeChildren n)
    here n = case n of
      RN (LetVarON _ i _ TUnset) -> [i]
      RN (BndVarON _ i _ TUnset) -> [i]
      _ -> []

-- | The (manifold, local) pairs of a segment where building the manifold
-- moves the local into it, within the manifolds @inBody@ accepts as the
-- manifold whose body builds it.
movedBuilds :: (Int -> Bool) -> SerialManifold -> Set.Set (Int, Int)
movedBuilds inBody sm = go Nothing (RSM sm)
  where
    go enc n = here enc n <> Set.unions (map (go (encOf enc n)) (rnodeChildren n))
    encOf enc n = case n of
      RSM (SerialManifold m _ _ _ _) -> Just m
      RNM (NativeManifoldM m _ _ _ _) -> Just m
      _ -> enc
    here enc n = case n of
      RNM (NativeManifoldM m _ (Modes _ _ _ os) form _)
        | maybe False inBody enc ->
            Set.fromList [(m, i) | (Arg i _, TMove) <- zipSame (typeMofRs (manifoldContext form)) os]
      _ -> Set.empty


-- | Every decision binding leaves unset in a segment, before reads are
-- marked and transfers decided: a let's binding, a native manifold's modes
-- (one per parameter), and a native loop's slot modes; and every local
-- index bound more than once, in a manifold or in the segment, and a serial
-- manifold under the root that takes native context arguments.
validateBound :: Text -> SerialManifold -> [Text]
validateBound lang sm = shapeFaults lang sm <> validateWith lang bound sm
  where
    bound at m n = case n of
      RN (NativeLetBN i BindUnset _ _) -> unbound at m i
      RS (NativeLetBS i BindUnset _ _) -> unbound at m i
      RLN (LoopNLetB i BindUnset _ _) -> unbound at m i
      RLS (LoopNLetB i BindUnset _ _) -> unbound at m i
      RN (LoopNS _ sl starts _) -> case sl of
        Slots ms | length ms == length starts -> []
        _ -> [at m ("the loop over " <> MT.show' (map fst starts) <> " has slot modes " <> MT.show' sl)]
      RNM (NativeManifoldM i _ md form _) -> case md of
        ModesUnset -> [at (Just i) "has no modes"]
        Modes _ ps _ _ ->
          [at (Just i) ("has parameter modes " <> MT.show' ps) | length ps /= length (typeMofForm form)]
      _ -> []
    unbound at m i = [at m ("let n" <> MT.show' i <> " has no binding decision")]

-- | Every decision a @lang@ printer reads that a segment leaves unset after
-- transfers are decided: those 'validateBound' names, a native manifold's
-- context transfers, and a read's transfer.
validateDecided :: Text -> SerialManifold -> [Text]
validateDecided lang sm = validateBound lang sm <> validateWith lang decided sm
  where
    decided at m n = case n of
      RN (LetVarON _ i _ TUnset) -> [at m ("a read of n" <> MT.show' i <> " has no transfer")]
      RN (BndVarON _ i _ TUnset) -> [at m ("a read of n" <> MT.show' i <> " has no transfer")]
      RNM (NativeManifoldM i _ (Modes _ _ _ ts) form _) ->
        [at (Just i) ("has context transfers " <> MT.show' ts) | length ts /= length (typeMofRs (manifoldContext form)) || TUnset `elem` ts]
      _ -> []

-- | The problems a check names at each node of a segment, located by the
-- manifold enclosing it, with, for 'validateBound', the segment's shape.
validateWith :: Text -> ((Maybe Int -> Text -> Text) -> Maybe Int -> RNode -> [Text]) -> SerialManifold -> [Text]
validateWith lang check sm = go Nothing (RSM sm)
  where
    go m n = check at m n <> concatMap (go (enclosing m n)) (rnodeChildren n)
    enclosing m n = case n of
      RSM (SerialManifold i _ _ _ _) -> Just i
      RNM (NativeManifoldM i _ _ _ _) -> Just i
      _ -> m
    at m what = lang <> maybe "" (\i -> " manifold m" <> MT.show' i) m <> ": " <> what

-- | The shape faults of a segment: let indices bound more than once, and a
-- nested serial manifold with native context arguments.
shapeFaults :: Text -> SerialManifold -> [Text]
shapeFaults lang sm = sharedLets <> validateWith lang dups sm
  where
    sharedLets =
      [ lang <> ": let n" <> MT.show' i <> " is bound in more than one place, in manifolds " <> MT.show' ms
      | (i, ms) <- Map.toList (segmentLets sm), length ms > 1
      ]
    dups at _ n = case n of
      RSM s@(SerialManifold i _ form _ _) -> twice at (Just i) (InSerial s) <> nestedSerial at i form
      RNM nm@(NativeManifoldM i _ _ _ _) -> twice at (Just i) (InNative nm)
      _ -> []
    nestedSerial at i form =
      [ at (Just i) "is a serial manifold under its segment's root with native context arguments (OWN-12)"
      | i /= root, any (\(Arg _ t) -> nativeArg t) (typeMofRs (manifoldContext form))
      ]
    root = let SerialManifold r _ _ _ _ = sm in r
    twice at m enc = [at m ("n" <> MT.show' i <> " names " <> MT.show' k <> " locals") | (i, k) <- duplicateLocals enc]

