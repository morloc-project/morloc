{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.OwnershipCheck
Description : Check that no value is read after its payload was taken

An independent check of the take decisions a C++ member renders
(model/compiler/codegen/ownership.md, OWN-1 and OWN-2). It recomputes
evaluation order from the IR itself: a let's right-hand side runs before its
body, a conditional runs one arm, the parts of one step run in an
unspecified order, a loop's back edge rebinds its carried slots, and a
nested manifold or @do@ block is a scope of its own. It takes the decisions
as given -- which lets take their payload and which bind a reference -- and
reports every read that could see a taken payload. Rust takes are left to
rustc, which rejects a read of a moved value.
-}
module Morloc.CodeGenerator.OwnershipCheck
  ( checkManifold
  , checkNativeBody
  , checkNative
  , checkLastReads
  , checkLastReadsIn
  , checkLastReadsNative
  , checkOwnMoves
  ) where

import Data.Foldable (toList)
import Morloc.Data.Zip (indexed)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), namesIn, rnodeChildren)
import Morloc.CodeGenerator.Liveness (Site (..), Use (..), manifoldUses, manifoldUsesIn, nativeUses)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Projection

-- | The state that flows in evaluation order: roots whose payload was taken,
-- and roots a body that may run later has captured.
data St = St
  { stTaken :: Set.Set Int
  , stCaptured :: Set.Set Int
  , stMoved :: Set.Set Int
  -- ^ locals moved whole, which only a reference into them still sees
  , stHeld :: Set.Set Int
  -- ^ locals a @do@ block bound by a let reads (OWN-3)
  , stFields :: Map.Map Int (Set.Set Part)
  -- ^ roots with constructor fields taken out of their arm, or fields
  -- taken out of a tuple or record, and which: another may still be read
  -- (CPP-6, OWN-5)
  }
  deriving (Eq)

-- | A field a projection reads of its root: a constructor field of an arm,
-- or the key of a tuple or record getter.
type Part = Either Int [Either Int Text]

-- | Either of two states, or both.
joinSt :: St -> St -> St
joinSt a b = St (stTaken a <> stTaken b) (stCaptured a <> stCaptured b) (stMoved a <> stMoved b) (stHeld a <> stHeld b) (Map.unionWith (<>) (stFields a) (stFields b))

-- | A state without the given locals, which are bound again.
forget :: Set.Set Int -> St -> St
forget vs st = St (stTaken st `Set.difference` vs) (stCaptured st `Set.difference` vs) (stMoved st `Set.difference` vs) (stHeld st `Set.difference` vs) (Map.withoutKeys (stFields st) vs)


-- | What evaluating a node did: the state once it is done; the values it
-- read through any alias, and through references only; the payloads it
-- took and the locals it moved; what it bound; and what went wrong.
data Eval = Eval
  { rSt :: St
  , rReads :: Set.Set Int
  , rRefReads :: Set.Set Int
  , rTakes :: Set.Set Int
  , rMoves :: Set.Set Int
  , rBound :: Set.Set Int
  , rViol :: [Text]
  }

-- | Whether a tag test may read a value whose payload
-- was taken ('Morloc.CodeGenerator.Ownership.ocTagAfterTake'); and which
-- locals share storage with which root.
data Env = Env
  { envTagAfterTake :: Bool
  , envAlias :: Map.Map Int Int
  , envBorrow :: Map.Map Int Int
  -- ^ the locals that are references, to what they refer into
  , envAlso :: Map.Map Int [Int]
  -- ^ the lent lets that may refer into more than one local, to the locals
  -- besides the one in 'envAlias' and 'envBorrow' (OWN-10)
  , envByValue :: Int -> [NativeArg] -> Set.Set Int
  -- ^ the argument positions a call of a native manifold with these
  -- arguments takes by value (OWN-7)
  , envMovedBuilds :: Set.Set (Int, Int)
  -- ^ the (manifold, local) pairs moved into a manifold as it is built
  , envField :: Map.Map Int Part
  -- ^ the locals bound to a field of their root, and which
  , envNested :: Bool
  -- ^ whether the bodies of nested manifolds are checked
  }

-- | The violations in a top-level manifold's tree, where a read whose
-- decision moves it is moved in a keeping position, and a call of native
-- manifold @m@ with arguments @args@ takes those at @byValue m args@ by
-- value.
checkManifold :: Bool -> (Int -> [NativeArg] -> Set.Set Int) -> Set.Set (Int, Int) -> SerialManifold -> [Text]
checkManifold tagOk byValue built (SerialManifold m _ _ _ e) =
  map (\v -> "manifold " <> num m <> ": " <> v) (rViol (walkS (Env tagOk Map.empty Map.empty Map.empty byValue built Map.empty True) start e))

-- | 'checkManifold' over the body of native manifold @m@ alone: a manifold
-- nested in it is checked as it is built, not its body.
checkNativeBody :: Bool -> (Int -> [NativeArg] -> Set.Set Int) -> Set.Set (Int, Int) -> NativeManifold -> [Text]
checkNativeBody tagOk byValue built (NativeManifold m _ _ e) =
  map (\v -> "manifold " <> num m <> ": " <> v) (rViol (walkN (Env tagOk Map.empty Map.empty Map.empty byValue built Map.empty False) start e))

-- | The violations in a native expression evaluated from scratch.
checkNative :: Bool -> NativeExpr -> [Text]
checkNative tagOk e = rViol (walkN (Env tagOk Map.empty Map.empty Map.empty (\_ _ -> Set.empty) Set.empty Map.empty True) start e)

-- | The moves of a top-level manifold that are not at a last read (OWN-2),
-- by 'Morloc.CodeGenerator.Liveness', where a local in @aliases@ refers into
-- the values it maps to: every read marked as a last read, and every
-- (manifold, local) pair in @moved@, a local moved into the manifold as it
-- is built.
checkLastReads :: Map.Map Int [Int] -> Set.Set (Int, Int) -> SerialManifold -> [Text]
checkLastReads aliases moved sm@(SerialManifold top _ _ _ _) = lastReadsOf top (manifoldUses aliases sm) moved

-- | 'checkLastReads' over the reads in the body of manifold @m@ of a
-- top-level manifold, where @moved@ are the locals moved into a manifold as
-- the body builds it.
checkLastReadsIn :: Map.Map Int [Int] -> Set.Set (Int, Int) -> Int -> SerialManifold -> [Text]
checkLastReadsIn aliases moved m sm = lastReadsOf m (manifoldUsesIn aliases m sm) moved

lastReadsOf :: Int -> [Use] -> Set.Set (Int, Int) -> [Text]
lastReadsOf top uses moved = staleMarks uses <> concatMap build (Set.toList moved)
  where
    build (m, i) = case [u | u <- uses, useOf u == i, useSite u == AtBuild m] of
      [] -> ["manifold " <> num top <> ": n" <> num i <> " is moved into manifold " <> num m <> " as it is built, but no building of it reads n" <> num i <> " (OWN-3)"]
      us -> ["manifold " <> num (useIn u) <> ": n" <> num i <> " is moved into manifold " <> num m <> " as it is built, which is not its last read: " <> why | u <- us, Just why <- [useNotLast u]]

-- | 'checkLastReads' over a native expression whose free locals @own@ are
-- bound once around it.
checkLastReadsNative :: Map.Map Int [Int] -> Set.Set Int -> NativeExpr -> [Text]
checkLastReadsNative aliases own e = staleMarks (nativeUses aliases own e)

-- | The reads in the bodies of the manifolds @inBody@ accepts whose
-- decision moves a local at a read not marked as its last (OWN-2), and the
-- reads there with no decision. The marks are validated by
-- 'checkLastReads'; that only a local held as a value moves, by
-- 'Morloc.CodeGenerator.ReadOwn.holdingViolations'.
checkOwnMoves :: (Int -> Bool) -> SerialManifold -> [Text]
checkOwnMoves inBody sm = go Nothing (RSM sm)
  where
    go enc n = here enc n <> concatMap (go (encOf enc n)) (rnodeChildren n)
    encOf enc n = case n of
      RSM (SerialManifold m _ _ _ _) -> Just m
      RNM (NativeManifold m _ _ _) -> Just m
      _ -> enc
    here (Just m) (RN e) | inBody m = case e of
      LetVarON _ i r o -> verdict m i r o
      BndVarON _ i r o -> verdict m i r o
      _ -> []
    here _ _ = []
    verdict m i r o = case o of
      TUnset -> ["manifold " <> num m <> ": a read of n" <> num i <> " has no ownership decision"]
      TMove
        | r /= LastRead -> ["manifold " <> num m <> ": n" <> num i <> " is moved at a read not marked as its last (OWN-2)"]
      _ -> []

staleMarks :: [Use] -> [Text]
staleMarks uses =
  [ "manifold " <> num m <> ": n" <> num i <> " is marked as its last read, but " <> why
  | Use m i (AtVar LastRead) (Just why) <- uses
  ]

start :: St
start = St Set.empty Set.empty Set.empty Set.empty Map.empty

num :: Int -> Text
num = T.pack . show

done :: St -> Eval
done s = Eval s Set.empty Set.empty Set.empty Set.empty Set.empty []

-- | The parts of one step, which run in an unspecified order: each starts
-- from the same state, and a root one part takes must not be read or taken
-- by another.
step :: St -> [St -> Eval] -> Eval
step s parts =
  Eval
    { rSt = foldr (joinSt . rSt) s rs
    , rReads = Set.unions (map rReads rs)
    , rRefReads = Set.unions (map rRefReads rs)
    , rTakes = Set.unions (map rTakes rs)
    , rMoves = Set.unions (map rMoves rs)
    , rBound = Set.unions (map rBound rs)
    , rViol = concatMap rViol rs <> clashes
    }
  where
    rs = map ($ s) parts
    count f = Map.fromListWith (+) [(v, 1 :: Int) | r <- rs, v <- Set.toList (f r)]
    takers = count rTakes
    movers = count rMoves
    others counts f r v = Map.findWithDefault 0 v counts - (if Set.member v (f r) then 1 else 0) > 0
    clashes =
      ["the payload of n" <> num v <> " is taken by two parts of one step" | (v, k) <- Map.toList takers, k > 1]
        <> ["n" <> num v <> " is moved by two parts of one step" | (v, k) <- Map.toList movers, k > 1]
        <> ["n" <> num v <> " is taken and read in one step" | r <- rs, v <- Set.toList (rReads r), others takers rTakes r v]
        <> ["n" <> num v <> " is moved and read in one step" | r <- rs, v <- Set.toList (rRefReads r), others movers rMoves r v]

-- | One part after another.
andThen :: Eval -> (St -> Eval) -> Eval
andThen a k =
  let b = k (rSt a)
   in both (rSt b) a b

-- | Either of two arms.
eitherArm :: Eval -> Eval -> Eval
eitherArm a b = both (joinSt (rSt a) (rSt b)) a b

-- | What two evaluations did together, ending in a given state.
both :: St -> Eval -> Eval -> Eval
both st a b =
  Eval
    st
    (rReads a <> rReads b)
    (rRefReads a <> rRefReads b)
    (rTakes a <> rTakes b)
    (rMoves a <> rMoves b)
    (rBound a <> rBound b)
    (rViol a <> rViol b)

rootOf :: Env -> Int -> Int
rootOf env i = maybe i (rootOf env) (Map.lookup i (envAlias env))

-- | The values a local refers into, nearest first, stopping at a cycle.
aliasChain :: Map.Map Int Int -> Int -> [Int]
aliasChain aliases a = follow (Set.singleton a) (Map.lookup a aliases)
  where
    follow seen (Just t) | not (Set.member t seen) = t : follow (Set.insert t seen) (Map.lookup t aliases)
    follow _ _ = []

-- | Every value a local may refer into through @aliases@ and 'envAlso'.
reach :: Env -> Map.Map Int Int -> Int -> [Int]
reach env aliases a = go (Set.singleton a) (next a)
  where
    next k = maybe [] pure (Map.lookup k aliases) <> Map.findWithDefault [] k (envAlso env)
    go _ [] = []
    go seen (t : ts)
      | Set.member t seen = go seen ts
      | otherwise = t : go (Set.insert t seen) (next t <> ts)

readVar :: Env -> St -> Int -> Eval
readVar env s i = (refRead env s i) {rReads = Set.fromList every, rViol = taken <> rViol (refRead env s i)}
  where
    chain = i : aliasChain (envAlias env) i
    every = i : reach env (envAlias env) i
    taken =
      take 1 $
        ["n" <> num i <> " is read after the payload of n" <> num v <> " was taken" | v <- every, Set.member v (stTaken s)]
          <> ["n" <> num i <> " is read after a field of n" <> num i <> " was taken" | Map.member i (stFields s)]
          <> [ "n" <> num i <> " is read after a field of n" <> num v <> " was taken"
             | (l, v) <- zip chain (drop 1 chain)
             , Just fs <- [Map.lookup v (stFields s)]
             , maybe True (`Set.member` fs) (Map.lookup l (envField env))
             ]
          <> ["n" <> num i <> " is read after a field of n" <> num v <> " was taken" | v <- every, v `notElem` chain, Map.member v (stFields s)]

-- | A read that sees only what a reference sees: whether the local, or what
-- it refers into, was moved.
refRead :: Env -> St -> Int -> Eval
refRead env s i =
  let chain = i : reach env (envBorrow env) i
   in (done s)
        { rRefReads = Set.fromList chain
        , rViol = ["n" <> num i <> " is read after n" <> num v <> " was moved" | v <- take 1 [v | v <- chain, Set.member v (stMoved s)]]
        }

-- | A part of a value being built, or a value a loop passes on: a read
-- whose decision moves it there moves it.
keepPart :: Env -> St -> NativeExpr -> Eval
keepPart env s x = case x of
  BndVarON t i r TMove -> keepPart env s (LetVarON t i r TMove)
  LetVarON _ i _ TMove ->
    let r = readVar env s i
        later = ["n" <> num i <> " is moved while a do block bound by a let holds it" | Set.member i (stHeld s)]
     in r {rSt = (rSt r) {stMoved = Set.insert i (stMoved (rSt r))}, rMoves = Set.insert i (rMoves r), rViol = later <> rViol r}
  _ -> walkN env s x

-- | The variable at the base of a projection, without following aliases.
projectionBase :: NativeExpr -> Maybe Int
projectionBase e = case e of
  NativeLetN i r b -> case projectionBase b of
    Just j | j == i -> projectionBase r
    x -> x
  LetVarN _ i _ -> Just i
  BndVarN _ i _ -> Just i
  _ | Just (st, x) <- outerStep e, stepHasNoBounds st -> projectionBase x
  _ -> Nothing

-- | The variable a projection reads from, through aliases.
projectionRoot :: Env -> NativeExpr -> Maybe Int
projectionRoot env e = case e of
  NativeLetN i r b -> case projectionBase b of
    Just j | j == i -> projectionRoot env r
    _ -> projectionRoot env b
  LetVarN _ i _ -> Just (rootOf env i)
  BndVarN _ i _ -> Just (rootOf env i)
  _ | Just (st, x) <- outerStep e, stepHasNoBounds st -> projectionRoot env x
  _ -> Nothing

-- | A native let: its right-hand side, then its body with the binding in
-- place. A take records its root as taken. A binding to a projection that
-- is not a take, whether a reference or a copy, may share storage with its
-- root (a copied @data@ value shares its arms), so reads of the local are
-- reads of the root. Binding an index rebinds it, so what happened to an
-- earlier binding of it no longer matters.
bindLet :: Env -> St -> Int -> Bind -> NativeExpr -> (Env -> St -> (Eval, a)) -> (Eval, a)
bindLet env s i bd rhs body =
  let rebound = forget (Set.singleton i) t
      unaliased = env {envAlias = Map.delete i (envAlias env), envBorrow = Map.delete i (envBorrow env), envAlso = Map.delete i (envAlso env)}
      (b, x) = case (mode, projectionRoot env rhs) of
        (LetTake _, Just root) ->
          let fields = Map.findWithDefault Set.empty root (stFields t)
              problems =
                ["the payload of n" <> num root <> " is taken twice" | Set.member root (stTaken t) || maybe False (`Set.member` fields) field]
                  <> ["the payload of n" <> num root <> " is taken after a body that may run later captured it" | Set.member root (stCaptured t)]
              -- a constructor field leaves the arm's other fields readable (CPP-6)
              after = case field of
                Just f -> rebound {stFields = Map.insertWith (<>) root (Set.singleton f) (stFields rebound)}
                Nothing -> rebound {stTaken = Set.insert root (stTaken rebound)}
              (b', x') = body unaliased after
           in (b' {rTakes = Set.insert root (rTakes b'), rViol = problems <> rViol b'}, x')
        (LetTake _, Nothing) ->
          let (b', x') = body unaliased rebound
           in (b' {rViol = ("let n" <> num i <> " takes the payload of a value with no root") : rViol b'}, x')
        -- OWN-8: a call's result the let reads in place may be lent from
        -- the local the call is given
        (LetLent _ as, _) | (a : others) <- Set.toList as ->
          body env {envAlias = Map.insert i (rootOf env a) (envAlias env), envBorrow = Map.insert i a (envBorrow env), envAlso = Map.insert i others (envAlso env), envField = Map.delete i (envField env)} rebound
        (LetBorrow, Just root)
          | Just base <- projectionBase rhs ->
              body (fielded env {envAlias = Map.insert i root (envAlias env), envBorrow = Map.insert i base (envBorrow env)}) rebound
        _ | Just j <- movedIn -> case Map.lookup j (envAlias env) of
          Just root -> body unaliased {envAlias = Map.insert i root (envAlias env)} rebound
          Nothing -> body unaliased rebound
        (_, Just root) -> body (fielded env {envAlias = Map.insert i root (envAlias env), envBorrow = Map.delete i (envBorrow env)}) rebound
        _ -> body unaliased rebound
   in (rhsR `andThen` const (b {rBound = Set.insert i (rBound b), rViol = unset <> rViol b}), x)
  where
    (mode, unset) = case bd of
      Bind m -> (m, [])
      BindUnset -> (LetCopy, ["let n" <> num i <> " has no binding decision"])
    -- the field of its root the right-hand side reads, through nested
    -- constructor fields
    field = case outerStep value of
      Just (Step (StepCtor {}) _, _) -> Left <$> ctorField
      _ -> Right <$> getterField value
    -- the projection a chain of lets ends in, as 'projectionRoot' reads it
    value = chainValue rhs
    chainValue x = case x of
      NativeLetN j r (LetVarN _ k _) | j == k -> chainValue r
      _ -> x
    ctorField = case projection value of
      Just (Projection _ _ steps@(st : _)) | all isCtorStep steps -> fromIntegral <$> ctorFieldOf st
      _ -> Nothing
    fielded e = e {envField = maybe (Map.delete i (envField e)) (\f -> Map.insert i f (envField e)) field}
    rhsR = keepValue env s rhs
    t = (rSt rhsR) {stHeld = stHeld (rSt rhsR) <> Set.fromList [v | j <- Set.toList (heldBy rhs), v <- j : reach env (envAlias env) j]}
    -- the local the right-hand side ends in, when it was moved there
    movedIn = case valueOf rhs of
      LetVarN _ j _ | Set.member j (rMoves rhsR) -> Just j
      _ -> Nothing
    valueOf (NativeLetN _ _ v) = valueOf v
    valueOf v = v

-- | The locals a @do@ block in a let's value reads: the value itself, a
-- conditional's arm, the value a chain of lets ends in, or a part of a value
-- being built.
heldBy :: NativeExpr -> Set.Set Int
heldBy e = case e of
  DoBlockN _ x -> namesIn x
  IfN _ _ a b -> heldBy a <> heldBy b
  NativeLetN _ _ b -> heldBy b
  TupleN _ xs -> foldMap heldBy xs
  RecordN _ _ _ kvs -> foldMap (heldBy . snd) kvs
  VariantN _ _ _ xs -> foldMap heldBy xs
  ListN _ _ xs -> foldMap heldBy xs
  CoerceN _ _ x -> heldBy x
  _ -> Set.empty


-- | A let's right-hand side: the value it ends in is kept (OWN-2).
keepValue :: Env -> St -> NativeExpr -> Eval
keepValue env s e = case e of
  NativeLetBN j bd rhs body -> bindLet_ env s j bd rhs (\env' s' -> keepValue env' s' body)
  _ -> keepPart env s e

-- | The one field a getter of a variable reads.
getterField :: NativeExpr -> Maybe [Either Int Text]
getterField e = case projection e of
  Just (Projection _ _ [st]) -> stepGetPath st
  _ -> Nothing

-- | 'bindLet' for a body with nothing to report but its result.
bindLet_ :: Env -> St -> Int -> Bind -> NativeExpr -> (Env -> St -> Eval) -> Eval
bindLet_ env s i bd rhs body = fst (bindLet env s i bd rhs (\env' s' -> (body env' s', ())))

walkN :: Env -> St -> NativeExpr -> Eval
walkN env s e = case e of
  LetVarN _ i _ -> readVar env s i
  BndVarN _ i _ -> readVar env s i
  NativeLetBN i bd rhs body -> bindLet_ env s i bd rhs (\env' s' -> walkN env' s' body)
  SerialLetN _ rhs body -> walkS env s rhs `andThen` \s' -> walkN env s' body
  IfN _ c a b ->
    walkN env s c `andThen` \s' -> eitherArm (walkN env s' a) (walkN env s' b)
  IntrinsicN _ IntrTagTest _ (LetVarN _ i _ : rest)
    | envTagAfterTake env -> step s ((\s' -> refRead env s' i) : map (\x s' -> walkN env s' x) rest)
  -- another field of an arm a field was taken from (CPP-6)
  _
    | Just (Projection i _ [Step (StepCtor _ f) _]) <- projection e
    , Just fs <- Map.lookup (rootOf env i) (stFields s)
    , Set.notMember (Left (fromIntegral f)) fs ->
        refRead env s i
  -- another field of a tuple or record a field was taken from (OWN-5)
    | Just k <- getterField e
    , Just (Projection i _ _) <- projection e
    , Just fs <- Map.lookup (rootOf env i) (stFields s)
    , Set.notMember (Right k) fs ->
        refRead env s i
  AppExeN _ (RecCallP mid _) args -> step s [arg j a | (j, a) <- indexed args]
    where
      arg j (NativeArgExpr x) | Set.member j (envByValue env mid args) = \s' -> keepPart env s' x
      arg _ a = \s' -> walkArg env s' a
  -- a setter keeps its receiver
  PatN _ (PatSet _ (NativeArgExpr recv) vals) ->
    step s ((\s' -> keepPart env s' recv) : map (\a s' -> walkArg env s' a) (toList vals))
  PatN _ app -> step s (map (\a s' -> walkArg env s' a) (toList app))
  AppExeN _ _ args -> step s (map (\a s' -> walkArg env s' a) args)
  ReturnN x -> walkN env s x
  DeserializeN _ _ x -> walkS env s x
  ListN _ _ xs -> keeps xs
  TupleN _ xs -> keeps xs
  RecordN _ _ _ kvs -> keeps (map snd kvs)
  VariantN _ _ _ xs -> keeps xs
  IntrinsicN _ _ _ xs -> parts xs
  DoBlockN _ x -> region (walkN env s x)
  EvalN _ x -> walkN env s x
  CoerceN _ _ x -> keepPart env s x
  MapOptionalN _ _ _ x -> walkN env s x
  WireToNativeN _ _ _ _ xs -> parts xs
  NativeToWireN _ _ x -> walkN env s x
  ManN nm -> nativeFrame env s nm
  LoopN _ starts body ->
    keeps (map snd starts) `andThen` \s' -> loop env s' (map fst starts) body endValue
  ExeN {} -> done s
  LogN {} -> done s
  RealN {} -> done s
  IntN {} -> done s
  StrN {} -> done s
  EnumN {} -> done s
  NullN {} -> done s
  where
    parts xs = step s (map (\x s' -> walkN env s' x) xs)
    keeps xs = step s (map (\x s' -> keepPart env s' x) xs)

-- | The value a native loop ends with: a read whose decision moves it is
-- moved.
endValue :: Env -> St -> NativeExpr -> Eval
endValue env s x = case x of
  LetVarON _ j _ TMove -> movedOut j
  BndVarON _ j _ TMove -> movedOut j
  _ -> walkN env s x
  where
    movedOut j =
      let r = readVar env s j
          held = ["n" <> num j <> " is moved while a do block bound by a let holds it" | Set.member j (stHeld s)]
       in r {rSt = (rSt r) {stMoved = Set.insert j (stMoved (rSt r))}, rMoves = Set.insert j (rMoves r), rViol = held <> rViol r}

walkArg :: Env -> St -> NativeArg -> Eval
walkArg env s (NativeArgExpr x) = walkN env s x
walkArg env s (NativeArgManifold nm) = nativeFrame env s nm

nativeFrame :: Env -> St -> NativeManifold -> Eval
nativeFrame env s (NativeManifold m _ form body) =
  frame env s m form (nested env (walkN env {envAlias = Map.empty, envBorrow = Map.empty, envAlso = Map.empty} start body))

serialFrame :: Env -> St -> SerialManifold -> Eval
serialFrame env s (SerialManifold m _ form _ body) =
  frame env s m form (nested env (walkS env {envAlias = Map.empty, envBorrow = Map.empty, envAlso = Map.empty} start body))

-- | The violations in a nested manifold's body, where those are checked.
nested :: Env -> Eval -> [Text]
nested env r = if envNested env then rViol r else []

-- | A nested manifold: building it reads its context arguments here, and its
-- body is a frame of its own. One that is not called on the spot is a value
-- that may run later, so it captures what it reads.
frame :: Env -> St -> Int -> ManifoldForm a b -> [Text] -> Eval
frame env s m form inner =
  let ctx = step s [arg i | Arg i _ <- manifoldContext form]
      -- a local moved into the manifold as it is built (OWN-3, OWN-7)
      arg i s'
        | Set.member (m, i) (envMovedBuilds env) =
            let r = readVar env s' i
                held = ["n" <> num i <> " is moved while a do block bound by a let holds it" | Set.member i (stHeld s')]
             in r {rSt = (rSt r) {stMoved = Set.insert i (stMoved (rSt r))}, rMoves = Set.insert i (rMoves r), rViol = held <> rViol r}
        | otherwise = readVar env s' i
      later = case form of
        ManifoldFull _ -> Set.empty
        _ -> rReads ctx `Set.difference` rMoves ctx
      st = rSt ctx
   in ctx
        { rSt = st {stCaptured = stCaptured st <> later}
        , rViol = rViol ctx <> map (("nested manifold " <> num m <> ": ") <>) inner
        }

-- | A body that may run any number of times (OWN-3): it may not take a
-- payload from outside itself, what it takes does not outlive it, and what
-- it reads from outside is captured.
region :: Eval -> Eval
region r =
  let outside = (rTakes r <> rMoves r) `Set.difference` rBound r
      st = rSt r
   in r
        { rSt = St (stTaken st `Set.difference` rTakes r) (stCaptured st <> (rReads r `Set.difference` rBound r)) (stMoved st `Set.difference` rMoves r) (stHeld st) (Map.withoutKeys (stFields st) (rTakes r))
        , rTakes = Set.empty
        , rMoves = Set.empty
        , rViol = rViol r <> ["n" <> num v <> " is taken or moved in a body that may run more than once" | v <- Set.toList outside]
        }

walkS :: Env -> St -> SerialExpr -> Eval
walkS env s e = case e of
  NativeLetBS i bd rhs body -> bindLet_ env s i bd rhs (\env' s' -> walkS env' s' body)
  SerialLetS _ rhs body -> walkS env s rhs `andThen` \s' -> walkS env s' body
  SerializeS _ x -> walkN env s x
  ReturnS x -> walkS env s x
  AppPoolS _ (PoolCall _ _ _ ctx) args -> step s (map (\a s' -> walkSArg env s' a) args <> [\s' -> readVar env s' i | Arg i _ <- ctx])
  AppRecS _ _ xs -> step s (map (\x s' -> walkS env s' x) xs)
  AppForeignRecS _ _ _ xs -> step s (map (\x s' -> walkS env s' x) xs)
  CacheBodyS _ _ _ _ args x -> step s [\s' -> readVar env s' i | (Arg i _, _) <- args] `andThen` \s' -> walkS env s' x
  DebugWrapS _ _ args x -> walkS env s x `andThen` \s' -> step s' [\s'' -> readVar env s'' i | (Arg i _, _) <- args]
  ManS sm -> serialFrame env s sm
  LoopS _ ids body -> loop env s ids body (\env' s' b -> walkS env' s' b)
  LetVarS {} -> done s
  BndVarS {} -> done s

walkSArg :: Env -> St -> SerialArg -> Eval
walkSArg env s (SerialArgExpr x) = walkS env s x
walkSArg env s (SerialArgManifold sm) = serialFrame env s sm

-- | A tail loop, iterated until the state at its head is stable; the state
-- only grows, so this ends. A continue is one step, and its back edge
-- rebinds every carried slot.
loop :: Env -> St -> [Int] -> LoopBody NativeExpr SerialExpr b -> (Env -> St -> b -> Eval) -> Eval
loop env entry ids body base = go entry
  where
    go hd =
      let (exitR, back) = walkB env hd body
          hd' = joinSt hd back
       in if hd' == hd then exitR else go hd'
    walkB env' s b = case b of
      LoopIf c th el ->
        let rc = walkN env' s c
            (ra, ba) = walkB env' (rSt rc) th
            (rb, bb) = walkB env' (rSt rc) el
         in (rc `andThen` const (eitherArm ra rb), joinSt ba bb)
      LoopNLetB i bd rhs k -> bindLet env' s i bd rhs (\env'' s' -> walkB env'' s' k)
      LoopSLet _ rhs k ->
        let rs = walkS env' s rhs
            (rk, bk) = walkB env' (rSt rs) k
         in (rs `andThen` const rk, bk)
      LoopBase x -> (base env' s x, start)
      LoopContinue xs ->
        let r = step s (map (\(_, x) s' -> keepPart env' s' x) xs)
         in (r, forget (Set.fromList ids) (rSt r))
