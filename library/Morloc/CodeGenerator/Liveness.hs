{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Liveness
Description : Which reads of a manifold's locals are last reads

Independent of the marking in Imperative, for the ownership check: OWN-2,
OWN-3, OWN-4, with steps as EVAL-2 orders them.
-}

module Morloc.CodeGenerator.Liveness
  ( Use (..)
  , Site (..)
  , manifoldUses
  , manifoldUsesIn
  , nativeUses
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), rnodeChildren, rnodeLet)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.Data.Zip (zip3Prefix)

-- | Where a local is read: a variable node with its mark, the building of
-- manifold @m@, or an argument a wrap or pool call reads.
data Site = AtVar VarRead | AtBuild Int | AtArg
  deriving (Show, Eq)

-- | One read: the manifold it is in, the local, where, and why it is not
-- the local's last read ('Nothing' when it is).
data Use = Use
  { useIn :: Int
  , useOf :: Int
  , useSite :: Site
  , useNotLast :: Maybe Text
  }
  deriving (Show, Eq)

-- | Every read under a top-level manifold.
manifoldUses :: Map.Map Int [Int] -> SerialManifold -> [Use]
manifoldUses aliases sm = wUses (go (Body 0 aliases Set.empty Set.empty "") (RSM sm)) Set.empty

-- | The reads in the body of native manifold @m@ of a segment: a body is
-- walked as its own scope, so only its subtree is walked.
manifoldUsesIn :: Map.Map Int [Int] -> Int -> SerialManifold -> [Use]
manifoldUsesIn aliases m sm =
  [ u
  | n@(RNM (NativeManifold m' _ _ _)) <- manifoldsUnder (RSM sm)
  , m' == m
  , u <- wUses (go (Body 0 aliases Set.empty Set.empty "") n) Set.empty
  , useIn u == m
  ]
  where
    manifoldsUnder x = case x of
      RNM _ -> x : concatMap manifoldsUnder (rnodeChildren x)
      _ -> concatMap manifoldsUnder (rnodeChildren x)

-- | Every read in a native expression whose free locals @own@ are bound once
-- around it, as manifold 0.
nativeUses :: Map.Map Int [Int] -> Set.Set Int -> NativeExpr -> [Use]
nativeUses aliases own e =
  wUses (go (Body 0 aliases own (heldIn aliases (RN e)) "it is not bound here") (RN e)) Set.empty

data Body = Body
  { scMan :: Int
  , scAliases :: Map.Map Int [Int]
  , scOwn :: Set.Set Int
  -- ^ the locals bound in this body
  , scHeld :: Set.Set Int
  -- ^ the values a @do@ block bound by a let in this body reads
  , scOutside :: Text
  -- ^ why a read of a local bound outside this body is not a last read
  }

-- | A node: the values it may read, bound outside it; and its reads, given
-- the values read after it.
data Walk = Walk
  { wReads :: Set.Set Int
  , wUses :: Set.Set Int -> [Use]
  }

go :: Body -> RNode -> Walk
go sc n = case n of
  RN (LetVarN _ j r) -> var sc j (AtVar r)
  RN (BndVarN _ j r) -> var sc j (AtVar r)
  RUse j -> var sc j AtArg
  RN (ExeN _ exe) -> Walk (called sc exe) (const [])
  RN (AppExeN _ exe _) -> step (Walk (called sc exe) (const []) : parts)
  RN (IfN _ c a b) -> branch (go sc (RN c)) (go sc (RN a)) (go sc (RN b))
  RLS (LoopIf c a b) -> branch (guardOf (RN c)) (go sc (RLS a)) (go sc (RLS b))
  RLN (LoopIf c a b) -> branch (guardOf (RN c)) (go sc (RLN a)) (go sc (RLN b))
  RLS (LoopSLet _ a b) -> andThen (go sc (RS a)) (go sc (RLS b))
  RLN (LoopSLet _ a b) -> andThen (go sc (RS a)) (go sc (RLN b))
  RN (SerialLetN _ a b) -> andThen (go sc (RS a)) (go sc (RN b))
  RS (SerialLetS _ a b) -> andThen (go sc (RS a)) (go sc (RS b))
  RS (CacheBodyS _ _ _ _ args x) -> andThen (step [var sc i AtArg | (Arg i _, _) <- args]) (go sc (RS x))
  RS (DebugWrapS _ _ args x) -> andThen (go sc (RS x)) (step [var sc i AtArg | (Arg i _, _) <- args])
  RN (DoBlockN _ x) -> region sc "it is read in a do block, which may run more than once (OWN-3)" Set.empty (RN x)
  RN (LoopN _ starts body) ->
    andThen
      (step [go sc (RN x) | (_, x) <- starts])
      (region sc "it is read in a loop body, which may run more than once (OWN-3)" (Set.fromList (map fst starts)) (RLN body))
  RS (LoopS _ ids body) ->
    andThen
      (Walk (foldMap (expand sc) ids) (const []))
      (region sc "it is read in a loop body, which may run more than once (OWN-3)" (Set.fromList ids) (RLS body))
  RNM (NativeManifold m _ form body) ->
    let built = step [var sc i (AtBuild m) | Arg i _ <- manifoldContext form]
        inner = manifoldBody m form (RN body)
     in Walk (wReads built <> wReads inner) (\later -> wUses built (wReads inner <> later) <> wUses inner Set.empty)
  RSM (SerialManifold m _ form _ body) ->
    let inner = manifoldBody m form (RS body)
     in Walk (foldMap (\(Arg i _) -> expand sc i) (manifoldContext form) <> wReads inner) (\_ -> wUses inner Set.empty)
  _ | Just (i, a, b) <- rnodeLet n -> letIn i (go sc a) (go sc {scOwn = Set.insert i (scOwn sc)} b)
  _ -> step parts
  where
    parts = map (go sc) (rnodeChildren n)
    guardOf = region sc "it is read in a loop's guard, which borrows (OWN-4)" Set.empty
    -- the body of manifold @m@, binding its parameters
    manifoldBody m form body =
      let params = Set.fromList [i | Arg i _ <- typeMofForm form]
          inner = go (Body m (scAliases sc) params (heldIn (scAliases sc) body) ("it is read in manifold " <> num m <> " from outside it (OWN-3)")) body
       in Walk (wReads inner `Set.difference` params) (wUses inner)

-- | A read of local @j@.
var :: Body -> Int -> Site -> Walk
var sc j site = Walk (expand sc j) (\later -> [Use (scMan sc) j site (notLast later)])
  where
    notLast later
      | Set.notMember j (scOwn sc) = Just (scOutside sc)
      | Set.member j (scHeld sc) = Just "a do block bound by a let reads it (OWN-3)"
      | Set.member j later = Just "it is read again on some path, or in the same step (OWN-2)"
      | otherwise = Nothing

-- | Calling or naming a local function reads it (OWN-2).
called :: Body -> ExecutableExpressionPool -> Set.Set Int
called sc (LocalCallP j) = expand sc j
called sc (PapplyP j) = expand sc j
called _ _ = Set.empty

-- | A local and every value it refers into.
expand :: Body -> Int -> Set.Set Int
expand sc j = walk (Set.singleton j) [j]
  where
    walk seen [] = seen
    walk seen (k : ks) =
      let new = [t | t <- Map.findWithDefault [] k (scAliases sc), Set.notMember t seen]
       in walk (foldr Set.insert seen new) (new <> ks)

-- | The parts of one step (EVAL-2): each is followed by what follows the
-- step and by every other part.
step :: [Walk] -> Walk
step ws = Walk (Set.unions rs) (\later -> concat [wUses w (later <> before <> after) | (w, before, after) <- zip3Prefix ws befores afters])
  where
    rs = map wReads ws
    befores = scanl (<>) Set.empty rs
    afters = drop 1 (scanr (<>) Set.empty rs)

-- | One node, then another.
andThen :: Walk -> Walk -> Walk
andThen a b = Walk (wReads a <> wReads b) (\later -> wUses a (wReads b <> later) <> wUses b later)

-- | A test, then one of two arms.
branch :: Walk -> Walk -> Walk -> Walk
branch c a b = Walk (wReads c <> wReads a <> wReads b) (\later -> wUses c (wReads a <> wReads b <> later) <> wUses a later <> wUses b later)

-- | A let binding @i@: its right-hand side, then its body. Reads of @i@
-- outside the body are of another binding.
letIn :: Int -> Walk -> Walk -> Walk
letIn i a b =
  let body = Set.delete i (wReads b)
   in Walk (wReads a <> body) (\later -> wUses a (body <> later) <> wUses b (Set.delete i later))

-- | A body that binds @binders@ and whose reads of outside locals never
-- move (OWN-3).
region :: Body -> Text -> Set.Set Int -> RNode -> Walk
region sc why binders body =
  let inner = go sc {scOwn = binders, scHeld = heldIn (scAliases sc) body, scOutside = why} body
   in Walk (wReads inner `Set.difference` binders) (\_ -> wUses inner Set.empty)

-- | The values read by the @do@ blocks that the lets of a body may hold:
-- a block that is a let's value, an arm of it, the value a chain of lets
-- ends in, or a part of a value it builds. Bodies of their own are left out.
heldIn :: Map.Map Int [Int] -> RNode -> Set.Set Int
heldIn aliases = foldMap (expand (Body 0 aliases Set.empty Set.empty "")) . Set.toList . within
  where
    within n = here n <> foldMap within (sameBody n)
    here n = maybe Set.empty (\(_, rhs, _) -> blocks rhs) (rnodeLet n)
    sameBody n = case n of
      RN (DoBlockN {}) -> []
      RN (LoopN _ starts _) -> map (RN . snd) starts
      RS (LoopS {}) -> []
      RNM _ -> []
      RSM _ -> []
      RLS (LoopIf _ a b) -> [RLS a, RLS b]
      RLN (LoopIf _ a b) -> [RLN a, RLN b]
      _ -> rnodeChildren n
    blocks (RN e) = case e of
      DoBlockN _ x -> namesUnder (RN x)
      IfN _ _ a b -> blocks (RN a) <> blocks (RN b)
      NativeLetN _ _ b -> blocks (RN b)
      TupleN _ xs -> foldMap (blocks . RN) xs
      RecordN _ _ _ kvs -> foldMap (blocks . RN . snd) kvs
      VariantN _ _ _ xs -> foldMap (blocks . RN) xs
      ListN _ _ xs -> foldMap (blocks . RN) xs
      CoerceN _ _ x -> blocks (RN x)
      _ -> Set.empty
    blocks _ = Set.empty

-- | Every local named anywhere under a node.
namesUnder :: RNode -> Set.Set Int
namesUnder n = here <> foldMap namesUnder (rnodeChildren n)
  where
    here = case n of
      RN (LetVarN _ j _) -> Set.singleton j
      RN (BndVarN _ j _) -> Set.singleton j
      RUse j -> Set.singleton j
      RN (AppExeN _ exe _) -> callee exe
      RN (ExeN _ exe) -> callee exe
      RNM (NativeManifold _ _ form _) -> Set.fromList [i | Arg i _ <- manifoldContext form]
      RSM (SerialManifold _ _ form _ _) -> Set.fromList [i | Arg i _ <- manifoldContext form]
      _ -> Set.empty
    callee (LocalCallP j) = Set.singleton j
    callee (PapplyP j) = Set.singleton j
    callee _ = Set.empty

num :: Int -> Text
num = T.pack . show
