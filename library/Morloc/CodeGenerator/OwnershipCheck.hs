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
reports every read that could see a taken payload or a moved local. Every
read whose decision moves it is a move, wherever it sits.
-}
module Morloc.CodeGenerator.OwnershipCheck
  ( CheckCaps (..)
  , checkForm
  , checkManifold
  , checkNativeBody
  , checkNative
  , checkLastReads
  , checkLastReadsIn
  , checkLastReadsNative
  , checkOwnMoves
  ) where

import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Forms (refCallMoves, zipModes)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), heldBlocks, namesIn, nativeManifoldsUnder, rnodeChildren)
import Morloc.CodeGenerator.LetBind (letModes)
import Morloc.CodeGenerator.Ownership (LetPlan (..), letPlan)
import Morloc.CodeGenerator.ReadOwn (holdingViolations)
import Morloc.CodeGenerator.Liveness (Site (..), Use (..), manifoldUses, manifoldUsesIn, nativeUses)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Projection

-- | The state that flows in evaluation order: roots whose payload was taken,
-- and the locals a body that may run later has captured, with the parts of
-- each it may read.
data St = St
  { stTaken :: Set.Set Int
  , stCaptured :: Map.Map Int (Set.Set Part)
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

-- | A part of a root: the keys that lead to it from the root, or from a
-- local whose value is no one part of the root, such as a getter of two
-- fields. The root itself is @Part Nothing []@.
data Part = Part (Maybe Int) [PKey]
  deriving (Eq, Ord)

wholeRoot :: Part
wholeRoot = Part Nothing []

within :: Part -> [PKey] -> Part
within (Part from ks) more = Part from (ks <> more)

-- | Whether two parts of one root may share storage. Only another field of
-- the same value is apart: two elements of a list may be one, as an index
-- may count from either end. Parts reached from different values may be one.
partsOverlap :: Part -> Part -> Bool
partsOverlap (Part from as) (Part from' bs) = from /= from' || keysOverlap as bs
  where
    keysOverlap (x : xs) (y : ys) = case (x, y) of
      _ | x == y -> keysOverlap xs ys
      (KField _, KField _) -> False
      (KCtor _ _, KCtor _ _) -> False
      _ -> True
    keysOverlap _ _ = True

-- | The part of what its variable holds a take of a place empties: a field
-- of an arm with all it holds, and a list with all its elements.
takenKeys :: Place -> [PKey]
takenKeys = go . placeKeys
  where
    go ks = case ks of
      k@(KField _) : rest -> k : go rest
      k@(KCtor _ _) : _ -> [k]
      _ -> []

placeKeys :: Place -> [PKey]
placeKeys = pathKeys . map fst . toList . plPath

-- | Either of two states, or both.
joinSt :: St -> St -> St
joinSt a b = St (stTaken a <> stTaken b) (Map.unionWith (<>) (stCaptured a) (stCaptured b)) (stMoved a <> stMoved b) (stHeld a <> stHeld b) (Map.unionWith (<>) (stFields a) (stFields b))

-- | A state without the given locals, which are bound again. A part reached
-- from one of them may then be any part of its root.
forget :: Set.Set Int -> St -> St
forget vs st = St (stTaken st `Set.difference` vs) (parts (stCaptured st)) (stMoved st `Set.difference` vs) (stHeld st `Set.difference` vs) (parts (stFields st))
  where
    parts = Map.map (Set.map (unplaced vs)) . (`Map.withoutKeys` vs)

-- | A part once the given locals are bound again.
unplaced :: Set.Set Int -> Part -> Part
unplaced vs p = case p of
  Part (Just i) _ | Set.member i vs -> wholeRoot
  _ -> p


-- | What evaluating a node did: the state once it is done; the values it
-- read through any alias, with the parts it read, and through references only; the payloads it
-- took and the locals it moved; what it bound; and what went wrong.
data Eval = Eval
  { rSt :: St
  , rReads :: Map.Map Int (Set.Set Part)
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
  , envField :: Map.Map Int Part
  -- ^ the locals in 'envAlias' that hold an exact part of their root, and
  -- which
  , envGroup :: Map.Map Int [Part]
  -- ^ the locals bound to a getter of several fields, none of which holds
  -- another, and the part each field of the tuple it builds was read from
  , envNested :: Bool
  -- ^ whether the bodies of nested manifolds are checked
  }

-- | What the check of a member's forms needs of the member: its name, whether
-- a tag test may read a value whose payload was taken
-- ('Morloc.CodeGenerator.Ownership.ocTagAfterTake'), which parameters it
-- takes by reference, the argument positions only the by-value form of a
-- native manifold takes ('twoFormOf'), and how a call hands over each
-- argument (OWN-7).
data CheckCaps = CheckCaps
  { ccLang :: Text
  , ccTagAfterTake :: Bool
  , ccRefParam :: TypeM -> Bool
  , ccTwoForm :: Int -> Set.Set Int
  , ccArgOwn :: CallArg -> ArgOwn
  }

-- | The ownership check (OWN-1, OWN-2, OWN-3, OWN-7) of one bound, marked
-- and decided form of a segment: the whole segment, or with @Just m@ the
-- body of manifold @m@, whose by-value form it is. A local refers into
-- what its let's binding says ('letPlan').
checkForm :: CheckCaps -> Maybe Int -> SerialManifold -> [Text]
checkForm caps twin sm =
  checkOwnMoves inBody sm
    <> holdingViolations (ccLang caps) (ccRefParam caps) inBody sm
    <> refCallMoves (ccTwoForm caps) (ccArgOwn caps) inBody sm
    <> case twin of
      Nothing -> checkLastReads aliases sm <> checkManifold (ccTagAfterTake caps) sm
      Just m -> case [nm | nm@(NativeManifoldM m' _ _ _ _) <- nativeManifoldsUnder (RSM sm), m' == m] of
        (nm : _) -> checkLastReadsIn aliases m sm <> checkNativeBody (ccTagAfterTake caps) nm
        [] -> ["manifold " <> num m <> " has a by-value form but is not in its segment"]
  where
    inBody = maybe (const True) (==) twin
    aliases = lpAliases (letPlan (letModes sm))

-- | The violations in a top-level manifold's tree.
checkManifold :: Bool -> SerialManifold -> [Text]
checkManifold tagOk (SerialManifold m _ _ _ e) =
  map (\v -> "manifold " <> num m <> ": " <> v) (rViol (walkS (Env tagOk Map.empty Map.empty Map.empty Map.empty Map.empty True) start e))

-- | 'checkManifold' over the body of native manifold @m@ alone: a manifold
-- nested in it is checked as it is built, not its body.
checkNativeBody :: Bool -> NativeManifold -> [Text]
checkNativeBody tagOk (NativeManifold m _ _ e) =
  map (\v -> "manifold " <> num m <> ": " <> v) (rViol (walkN (Env tagOk Map.empty Map.empty Map.empty Map.empty Map.empty False) start e))

-- | The violations in a native expression evaluated from scratch.
checkNative :: Bool -> NativeExpr -> [Text]
checkNative tagOk e = rViol (walkN (Env tagOk Map.empty Map.empty Map.empty Map.empty Map.empty True) start e)

-- | The marks of a top-level manifold that are not at a last read (OWN-2),
-- by 'Morloc.CodeGenerator.Liveness', where a local in @aliases@ refers into
-- the values it maps to: every read marked as a last read, and every
-- context argument whose building is marked as its last read.
checkLastReads :: Map.Map Int [Int] -> SerialManifold -> [Text]
checkLastReads aliases sm = staleMarks (manifoldUses aliases sm)

-- | 'checkLastReads' over the reads in the body of manifold @m@ of a
-- top-level manifold.
checkLastReadsIn :: Map.Map Int [Int] -> Int -> SerialManifold -> [Text]
checkLastReadsIn aliases m sm = staleMarks (manifoldUsesIn aliases m sm)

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
    here (Just m) (RNM nm)
      | inBody m = concat [verdict m i r o | (Arg i _, (r, o)) <- zipModes nm]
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
    <> [ "manifold " <> num m <> ": n" <> num i <> " is marked as its last read as manifold " <> num b <> " is built, but " <> why
       | Use m i (AtBuild b LastRead) (Just why) <- uses
       ]

start :: St
start = St Set.empty Map.empty Set.empty Set.empty Map.empty

num :: Int -> Text
num = T.pack . show

done :: St -> Eval
done s = Eval s Map.empty Set.empty Set.empty Set.empty Set.empty []

-- | The parts of one step, which run in an unspecified order: each starts
-- from the same state, and a root one part takes must not be read or taken
-- by another.
step :: St -> [St -> Eval] -> Eval
step s parts =
  Eval
    { rSt = foldr (joinSt . rSt) s rs
    , rReads = Map.unionsWith (<>) (map rReads rs)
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
        <> ["n" <> num v <> " is taken and read in one step" | r <- rs, v <- Map.keys (rReads r), others takers rTakes r v]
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
    (Map.unionWith (<>) (rReads a) (rReads b))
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
readVar env s i = (refRead env s i) {rReads = Map.fromListWith (<>) [(v, Set.singleton (partRead v)) | v <- every], rViol = taken <> rViol (refRead env s i)}
  where
    chain = i : aliasChain (envAlias env) i
    every = i : reach env (envAlias env) i
    partRead v
      | v /= i, Map.lookup i (envAlias env) == Just v = partHeld env i
      | otherwise = wholeRoot
    taken =
      take 1 $
        ["n" <> num i <> " is read after the payload of n" <> num v <> " was taken" | v <- every, Set.member v (stTaken s)]
          <> ["n" <> num i <> " is read after a field of n" <> num i <> " was taken" | Map.member i (stFields s)]
          <> [ "n" <> num i <> " is read after a field of n" <> num v <> " was taken"
             | (l, v) <- zip chain (drop 1 chain)
             , Just fs <- [Map.lookup v (stFields s)]
             , maybe True (\f -> any (partsOverlap f) fs) (Map.lookup l (envField env))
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

-- | A read that moves local @i@.
moveVar :: Env -> St -> Int -> Eval
moveVar env s i =
  let r = readVar env s i
      later = ["n" <> num i <> " is moved while a do block bound by a let holds it" | Set.member i (stHeld s)]
   in r {rSt = (rSt r) {stMoved = Set.insert i (stMoved (rSt r))}, rMoves = Set.insert i (rMoves r), rViol = later <> rViol r}

-- | The variable a projection reads from, through aliases.
projectionRoot :: Env -> NativeExpr -> Maybe Int
projectionRoot env e = rootOf env <$> aliasRootPastLets e

-- | The part of its root a place is.
partOf :: Env -> Place -> Part
partOf env p = partAt env (plRoot p) (placeKeys p)

-- | The part of its root the given keys of a local lead to.
partAt :: Env -> Int -> [PKey] -> Part
partAt env i ks = case (partHeld env i, ks) of
  (Part (Just j) [], KField (Left n) : rest)
    | q : _ <- drop n (Map.findWithDefault [] j (envGroup env)) -> q `within` rest
  (held, _) -> held `within` ks

-- | The part of its root a local holds: all of it, for a root.
partHeld :: Env -> Int -> Part
partHeld env i
  | Map.member i (envAlias env) = Map.findWithDefault (Part (Just i) []) i (envField env)
  | otherwise = wholeRoot

-- | A native let: its right-hand side, then its body with the binding in
-- place. A take records its root as taken. A binding to a projection that
-- is not a take, whether a reference or a copy, may share storage with its
-- root (a copied @data@ value shares its arms), so reads of the local are
-- reads of the root. Binding an index rebinds it, so what happened to an
-- earlier binding of it no longer matters.
bindLet :: Env -> St -> Int -> Bind -> NativeExpr -> (Env -> St -> (Eval, a)) -> (Eval, a)
bindLet env0 s i bd rhs body =
  let env =
        env0
          { envField = Map.map (unplaced (Set.singleton i)) (envField env0)
          , envGroup = maybe (Map.delete i) (Map.insert i) readParts (envGroup env0)
          }
      rebound = forget (Set.singleton i) t
      unaliased = env {envAlias = Map.delete i (envAlias env), envBorrow = Map.delete i (envBorrow env), envAlso = Map.delete i (envAlso env), envField = Map.delete i (envField env)}
      (b, x) = case (mode, rootHeld) of
        (LetTake tk, Just root) ->
          let fields = Map.findWithDefault Set.empty root (stFields t)
              problems =
                ["the payload of n" <> num root <> " is taken twice" | Set.member root (stTaken t) || maybe False (\f -> any (partsOverlap f) fields) taken]
                  <> ["the payload of n" <> num root <> " is taken after a body that may run later captured it" | any capturedBy (Map.findWithDefault Set.empty root (stCaptured t))]
              -- a release empties the whole arm (CPP-6)
              capturedBy c = tk == TakeOne ReleaseArm || maybe True (partsOverlap c) taken
              -- CPP-6
              after = case (taken, placeOf value) of
                (Just f, Just p)
                  | tk == TakeOne ReleaseArm ->
                      let released = rebound {stMoved = Set.insert (plRoot p) (stMoved rebound)}
                       in if Map.member (plRoot p) (envBorrow env) then takeField root f released else released
                  | otherwise -> takeField root f rebound
                _ -> rebound {stTaken = Set.insert root (stTaken rebound)}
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
          | Just base <- aliasRootPastLets rhs ->
              body (fielded env {envAlias = Map.insert i root (envAlias env), envBorrow = Map.insert i base (envBorrow env)}) rebound
        _ | Just j <- movedIn -> case Map.lookup j (envAlias env) of
          Just root -> body unaliased {envAlias = Map.insert i root (envAlias env), envField = Map.insert i (partHeld env j) (envField env)} rebound
          Nothing -> body unaliased rebound
        (_, Just root) -> body (fielded env {envAlias = Map.insert i root (envAlias env), envBorrow = Map.delete i (envBorrow env)}) rebound
        _ -> body unaliased rebound
   in (rhsR `andThen` const (b {rBound = Set.insert i (rBound b), rViol = unset <> rViol b}), x)
  where
    (mode, unset) = case bd of
      Bind m -> (m, [])
      BindUnset -> (LetCopy, ["let n" <> num i <> " has no binding decision"])
    -- what the right-hand side refers into: nothing, where a let of its own
    -- took the value it ends in (OWN-5)
    rootHeld = case mode of
      LetTake _ -> projectionRoot env0 rhs
      _ | endsInTake Map.empty rhs -> Nothing
      _ -> projectionRoot env0 rhs
    -- the part of its root the right-hand side reads
    field = case value of
      LetVarN _ k _ -> Just (partHeld env0 k)
      BndVarN _ k _ -> Just (partHeld env0 k)
      _ -> partOf env0 <$> placeOf value
    -- the parts a getter of several fields reads, in the order of the tuple
    -- it builds
    readParts = case value of
      PatN _ (PatGet sel [] (NativeArgExpr subj))
        | not (selectorHasBracket sel)
        , ks@(_ : _ : _) <- ungroup sel
        , Just at <- partsIn subj
        , let ps = map (at . map KField) ks
        , and [not (partsOverlap p q) | (p : qs) <- tails ps, q <- qs] ->
            Just ps
      _ -> Nothing
    partsIn x = case x of
      LetVarN _ k _ -> Just (partAt env0 k)
      BndVarN _ k _ -> Just (partAt env0 k)
      _ -> (\p -> partAt env0 (plRoot p) . (placeKeys p <>)) <$> placeOf x
    -- the part a take takes, where it is less than the whole root
    taken = do
      p <- placeOf value
      let f = partAt env0 (plRoot p) (takenKeys p)
      if f == wholeRoot then Nothing else Just f
    takeField root f st = st {stFields = Map.insertWith (<>) root (Set.singleton f) (stFields st)}
    -- the projection a chain of lets ends in, as 'projectionRoot' reads it
    value = chainValue rhs
    chainValue x = case x of
      NativeLetN j r (LetVarN _ k _) | j == k -> chainValue r
      _ -> x
    fielded e = e {envField = maybe (Map.delete i (envField e)) (\f -> Map.insert i f (envField e)) field}
    rhsR = walkN env0 s rhs
    t = (rSt rhsR) {stHeld = stHeld (rSt rhsR) <> Set.fromList [v | j <- Set.toList (heldBy rhs), v <- j : reach env0 (envAlias env0) j]}
    -- the local the right-hand side ends in, when it was moved there
    movedIn = case valueOf rhs of
      LetVarN _ j _ | Set.member j (rMoves rhsR) -> Just j
      _ -> Nothing
    valueOf (NativeLetN _ _ v) = valueOf v
    valueOf v = v

-- | Whether the value an expression ends in was taken by one of its own
-- lets, given those around it.
endsInTake :: Map.Map Int (Bind, NativeExpr) -> NativeExpr -> Bool
endsInTake lets e = case e of
  NativeLetBN j bd rhs body -> endsInTake (Map.insert j (bd, rhs) lets) body
  LetVarN _ j _ | Just (bd, rhs) <- Map.lookup j lets -> case bd of
    Bind (LetTake _) -> True
    _ -> endsInTake (Map.delete j lets) rhs
  _ -> False

-- | The locals the @do@ blocks a let's value may hold read ('heldBlocks').
heldBy :: NativeExpr -> Set.Set Int
heldBy = heldBlocks (\n -> case n of RN x -> namesIn x; _ -> Set.empty)


-- | 'bindLet' for a body with nothing to report but its result.
bindLet_ :: Env -> St -> Int -> Bind -> NativeExpr -> (Env -> St -> Eval) -> Eval
bindLet_ env s i bd rhs body = fst (bindLet env s i bd rhs (\env' s' -> (body env' s', ())))

walkN :: Env -> St -> NativeExpr -> Eval
walkN env s e = case e of
  LetVarON _ i _ TMove -> moveVar env s i
  BndVarON _ i _ TMove -> moveVar env s i
  LetVarN _ i _ -> readVar env s i
  BndVarN _ i _ -> readVar env s i
  NativeLetBN i bd rhs body -> bindLet_ env s i bd rhs (\env' s' -> walkN env' s' body)
  SerialLetN _ rhs body -> walkS env s rhs `andThen` \s' -> walkN env s' body
  IfN _ c a b ->
    walkN env s c `andThen` \s' -> eitherArm (walkN env s' a) (walkN env s' b)
  IntrinsicN _ IntrTagTest _ (LetVarN _ i _ : rest)
    | envTagAfterTake env -> step s ((\s' -> refRead env s' i) : map (\x s' -> walkN env s' x) rest)
  -- a part apart from every part taken (CPP-6, OWN-5)
  _
    | Just p <- placeOf e
    , let root = rootOf env (plRoot p)
    , Just fs <- Map.lookup root (stFields s)
    , Set.notMember root (stTaken s)
    , not (any (partsOverlap (partOf env p)) fs) ->
        refRead env s (plRoot p)
  PatN _ app -> step s (map (\a s' -> walkArg env s' a) (toList app))
  AppExeN _ exe args
    | Just j <- localCallee exe -> step s (map (\a s' -> walkArg env s' a) args) `andThen` \s' -> readVar env s' j
    | otherwise -> step s (map (\a s' -> walkArg env s' a) args)
  ReturnN x -> walkN env s x
  DeserializeN _ _ x -> walkS env s x
  ListN _ _ xs -> parts xs
  TupleN _ xs -> parts xs
  RecordN _ _ _ kvs -> parts (map snd kvs)
  VariantN _ _ _ xs -> parts xs
  IntrinsicN _ _ _ xs -> parts xs
  DoBlockN _ x -> region (walkN env s x)
  DebugWrapN _ _ args x -> traced env args (walkN env s x)
  EvalN _ x -> walkN env s x
  CoerceN _ _ x -> walkN env s x
  MapOptionalN _ _ _ x -> walkN env s x
  WireToNativeN _ _ _ _ xs -> parts xs
  NativeToWireN _ _ x -> walkN env s x
  ManN nm -> nativeFrame env s nm
  LoopN _ starts body ->
    parts (map snd starts) `andThen` \s' -> loop env s' (map fst starts) body walkN
  ExeN _ exe
    | Just j <- localCallee exe -> readVar env s j
    | otherwise -> done s
  LogN {} -> done s
  RealN {} -> done s
  IntN {} -> done s
  StrN {} -> done s
  EnumN {} -> done s
  NullN {} -> done s
  where
    localCallee exe = case exe of
      LocalCallP j -> Just j
      PapplyP j -> Just j
      _ -> Nothing
    parts xs = step s (map (\x s' -> walkN env s' x) xs)

walkArg :: Env -> St -> NativeArg -> Eval
walkArg env s (NativeArgExpr x) = walkN env s x
walkArg env s (NativeArgManifold nm) = nativeFrame env s nm

nativeFrame :: Env -> St -> NativeManifold -> Eval
nativeFrame env s nm@(NativeManifoldM m _ _ form body) =
  frame env s m form moved (nested env (walkN env {envAlias = Map.empty, envBorrow = Map.empty, envAlso = Map.empty} start body))
  where
    moved = Set.fromList [i | (Arg i _, (_, TMove)) <- zipModes nm]

serialFrame :: Env -> St -> SerialManifold -> Eval
serialFrame env s (SerialManifold m _ form _ body) =
  frame env s m form Set.empty (nested env (walkS env {envAlias = Map.empty, envBorrow = Map.empty, envAlso = Map.empty} start body))

-- | The violations in a nested manifold's body, where those are checked.
nested :: Env -> Eval -> [Text]
nested env r = if envNested env then rViol r else []

-- | A nested manifold: building it reads its context arguments here, and its
-- body is a frame of its own, moving the locals in @moved@ into it (OWN-3,
-- OWN-7). One that is not called on the spot is a value that may run
-- later, so it captures what it reads.
frame :: Env -> St -> Int -> ManifoldForm a b -> Set.Set Int -> [Text] -> Eval
frame env s m form moved inner =
  let ctx = step s [arg i | Arg i _ <- manifoldContext form]
      arg i s'
        | Set.member i moved = moveVar env s' i
        | otherwise = readVar env s' i
      later = case form of
        ManifoldFull _ -> Map.empty
        _ -> Map.withoutKeys (rReads ctx) (rMoves ctx)
      st = rSt ctx
   in ctx
        { rSt = st {stCaptured = Map.unionWith (<>) (stCaptured st) later}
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
        { rSt = St (stTaken st `Set.difference` rTakes r) (Map.unionWith (<>) (stCaptured st) (Map.withoutKeys (rReads r) (rBound r))) (stMoved st `Set.difference` (rMoves r <> rTakes r)) (stHeld st) (Map.withoutKeys (stFields st) (rTakes r))
        , rTakes = Set.empty
        , rMoves = Set.empty
        , rViol = rViol r <> ["n" <> num v <> " is taken or moved in a body that may run more than once" | v <- Set.toList outside]
        }

-- | A traced body, whose arguments a failure in it records.
traced :: Env -> [(Arg a, b)] -> Eval -> Eval
traced env args r = r `andThen` \s -> step (forget (rBound r) s) [\s' -> readVar env s' i | (Arg i _, _) <- args]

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
  DebugWrapS _ _ args x -> traced env args (walkS env s x)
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
        let r = step s (map (\(_, x) s' -> walkN env' s' x) xs)
         in (r, forget (Set.fromList ids) (rSt r))
