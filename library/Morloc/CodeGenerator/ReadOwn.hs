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
  , validateBound
  , validateDecided
  , Decided
  , decidedBody
  , decideForms
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Forms (contextMarks, withContextTransfers, zipModes)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), readTransfer, rnodeChildren)
import Morloc.CodeGenerator.LetBind (Enclosing (..), boundMode)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Sinks (Sink (..), SinkCaps, contextSinks, mapReadsAt, mapReadsAtS)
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
        Slots ms _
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
-- how the manifold holds it, its type, its local, its mark and its sink;
-- and the context arguments of every native manifold as @built enc@ says,
-- given the manifold whose body builds it, how that manifold holds each
-- local, and the sink and mark of each context argument. Each is applied to a
-- manifold once, so a member may share work across the reads of one
-- manifold. A read of a local the manifold does not hold one way is a
-- located compiler bug if @decide@ asks how it is held.
decideTransfers ::
  Text ->
  (TypeM -> Bool) ->
  SinkCaps ->
  (Enclosing -> Local -> Holding -> TypeF -> Int -> VarRead -> Sink -> Transfer) ->
  (Enclosing -> (Int -> Holding) -> NativeManifold -> [(Sink, VarRead)] -> [Transfer]) ->
  SerialManifold ->
  SerialManifold
decideTransfers lang refParam caps decide built = mmap (defaultValue {mapSerialManifold = onSM, mapNativeManifold = onNM})
  where
    onSM sm@(SerialManifold m l form hf e) =
      let (rd, b) = within (InSerial sm)
       in SerialManifold m l form hf (mapReadsAtS caps rd b e)
    onNM nm@(NativeManifoldM m l md form e) =
      let (rd, b) = within (InNative nm)
       in NativeManifoldM m l md form (mapReadsAt caps rd b SKeep e)
    within enc =
      let hs = localHoldings lang refParam enc
          single = Map.mapMaybe (\h -> case Set.toList h of [one] -> Just one; _ -> Nothing) hs
          dec = decide enc
          d local t i r s = maybe TUnset (\h -> dec local h t i r s) (Map.lookup i single)
          readN s e = case e of
            LetVarON t i r _ -> LetVarON t i r (d LetLocal t i r s)
            BndVarON t i r _ -> BndVarON t i r (d BoundLocal t i r s)
            _ -> e
          build nm@(NativeManifoldM m l md form e)
            | all (`Map.member` single) (contextLocals nm) =
                NativeManifoldM m l (withContextTransfers (built enc (\i -> Map.findWithDefault HValue i single) nm (zipSame (contextSinks caps nm) (marksOf nm))) md) form e
            | otherwise = nm
          marksOf nm@(NativeManifoldM _ _ md _ _) = case md of
            ModesUnset -> contextMarks md
            Modes {} -> [k | (_, (k, _)) <- zipModes nm]
       in (readN, build)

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
      RNM nm -> concat [verdict m hs unbound i t | (Arg i ty, (_, t)) <- zipModes nm, nativeArg ty]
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
        Slots ms _ | length ms == length starts -> []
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
    condLets e = Set.fromList [i | RN (NativeLetBN i _ _ _) <- universe (RN e)]
    universe n = n : concatMap universe (rnodeChildren n)
    decided at m n = case n of
      RN (LetVarON _ i _ TUnset) -> [at m ("a read of n" <> MT.show' i <> " has no transfer")]
      RN (BndVarON _ i _ TUnset) -> [at m ("a read of n" <> MT.show' i <> " has no transfer")]
      RN e@(IfNC _ CondUnset _ _ _) -> [at m ("the conditional over lets " <> MT.show' (Set.toList (condLets e)) <> " is not planned lent or owned")]
      RNM (NativeManifoldM i _ (Modes _ _ _ ts) form _) ->
        [at (Just i) ("has context transfers " <> MT.show' (map snd ts)) | length ts /= length (typeMofRs (manifoldContext form)) || TUnset `elem` map snd ts]
      _ -> []

-- | A segment in which 'validateDecided' names nothing, so every decision
-- a printer reads is set. Only 'decideForms' builds one.
newtype Decided = Decided SerialManifold

decidedBody :: Decided -> SerialManifold
decidedBody (Decided sm) = sm

-- | The forms of a segment, the by-reference form first, each as
-- 'Decided' with @finish@ applied to its body; or the faults
-- 'validateDecided' names in the bodies, form by form, and where there are
-- none, those @faults@ names in the finished bodies. @finish@ may read
-- every decision, so it is given only bodies 'validateDecided' passes; it
-- must set no decision to unset.
decideForms :: Text -> (a -> SerialManifold) -> (a -> SerialManifold -> SerialManifold) -> (a -> SerialManifold -> [Text]) -> a -> [a] -> Either [Text] ((a, Decided), [(a, Decided)])
decideForms lang body finish faults ref twins = case concatMap (validateDecided lang . body) forms of
  [] -> case concatMap (uncurry faults) finished of
    [] -> case finished of
      (r : ts) -> Right (decided r, map decided ts)
      [] -> Left []
    es -> Left es
  es -> Left es
  where
    forms = ref : twins
    finished = [(f, finish f (body f)) | f <- forms]
    decided (f, b) = (f, Decided b)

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
