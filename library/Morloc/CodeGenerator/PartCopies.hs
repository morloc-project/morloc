{- |
Module      : Morloc.CodeGenerator.PartCopies
Description : The part copies of OWN-6

'copyBlockingParts' rebinds as copies the borrowing lets OWN-6 names, in a
form whose transfers are decided. Each root is decided on its own, from the
reads of the form as marked, and the form marked and decided again only to
confirm that every root rebound moves.
-}
module Morloc.CodeGenerator.PartCopies
  ( PartCaps (..)
  , PartCopied (..)
  , copyBlockingParts
  , sharedOnPath
  , partsCover
  ) where

import Data.Foldable (toList)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Morloc.CodeGenerator.Grammars.Translator.Imperative
  ( MarkEnv (..)
  , RNode (..)
  , aliasChain
  , markEnv
  , namesOf
  , readCounts
  , rnodeChildren
  , zipModes
  )
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Projection (PKey (..), PStep (..), Place (..), pathKeys, pathsOverlap, placeOf)
import Morloc.CodeGenerator.Sinks (SinkCaps (..))
import Morloc.Data.Zip (indexed)

-- | What the pass needs from a member: its sinks, the types whose copy
-- costs nothing, the types whose copy shares what they hold, the lets it
-- must leave as bound, the parameters a native manifold owns, the aliases
-- a form's lets make, and how a form is marked and decided again.
data PartCaps = PartCaps
  { pcSinks :: SinkCaps
  , pcCheap :: TypeF -> Bool
  , pcShallow :: TypeF -> Bool
  , pcFixed :: Set.Set Int
  , pcSeeds :: Int -> [Int]
  , pcAliases :: SerialManifold -> Map.Map Int [Int]
  , pcRedecide :: SerialManifold -> SerialManifold
  }

-- | A form with parts copied, the lets rebound as copies, and the lets
-- chosen whose root did not move once the form was decided again, which
-- are left bound.
data PartCopied = PartCopied
  { pcBody :: SerialManifold
  , pcLets :: Set.Set Int
  , pcReverted :: Set.Set Int
  }

-- | A candidate let: its root, the path of the part it borrows, and the
-- root's type.
data Cand = Cand
  { cRoot :: Int
  , cPath :: [PStep]
  , cRootType :: TypeF
  }

-- | The form with the lets OWN-6 copies rebound, or 'Nothing' (OWN-2, OWN-6, OWN-8, OWN-10).
copyBlockingParts :: PartCaps -> SerialManifold -> Maybe PartCopied
copyBlockingParts pc sm
  | Map.null cands || null groups = Nothing
  | otherwise = confirm groups Set.empty
  where
    aliases = pcAliases pc sm
    names = namesOf aliases
    cands =
      Map.fromList
        [ (i, Cand (plRoot pl) (map fst (toList (plPath pl))) (plRootType pl))
        | (i, rhs) <- borrowLets (RSM sm)
        , Set.notMember i (pcFixed pc)
        , not (pcCheap pc (typeFof rhs))
        , Just pl <- [placeOf rhs]
        , Map.lookup i aliases == Just [plRoot pl]
        , Set.member (plRoot pl) copiedAnywhere
        , not (sharedOnPath (pcShallow pc) pl)
        ]
    copiedAnywhere = Set.fromList [i | RN e <- universe (RSM sm), (i, TKeep) <- heldHere (pcSinks pc) e]
    groups
      | Map.null cands = []
      | otherwise = [g | site <- sitesOf pc aliases (RSM sm), (r, TKeep) <- stHeld site, Just g <- [decideAt site r]]
    decideAt site r = do
      pcs@((_, c0) : _) <- traverse (\p -> (,) p <$> Map.lookup p cands) leaders
      let cs = map snd pcs
      guard (Set.member r (stOwned site))
      guard (all (\(p, c) -> Set.member p (stSpine site) && cRoot c == r) pcs)
      guard (Map.findWithDefault 0 r (stHere site) == 1 && not (readLater r))
      guard (all (\v -> Set.member v leaderSet || r `notElem` aliasChain cut v) live)
      guard (apart (map cPath cs))
      guard (not (partsCover (pcCheap pc) (cRootType c0) (map (pathKeys . cPath) cs)))
      Just (r, leaders)
      where
        readAt v = Map.member v (stHere site) || readLater v
        readLater v = any (Map.member v) (stLater site)
        others = filter (/= r) (names r)
        live = filter readAt others
        leaders = [p | p <- others, r `elem` Map.findWithDefault [] p aliases, any readAt (names p)]
        leaderSet = Set.fromList leaders
        cut = foldr (\p -> Map.insert p []) aliases leaders
    confirm gs reverted
      | null gs = Just (PartCopied sm Set.empty reverted)
      | null bad = Just (PartCopied f s reverted)
      | otherwise = confirm good (reverted <> Set.fromList (concatMap snd bad))
      where
        s = Set.fromList (concatMap snd gs)
        f = pcRedecide pc (rebind s sm)
        bodies = Map.fromList (letBodies (RSM f))
        moved (r, ps) = case ps of
          p : _ | Just b <- Map.lookup p bodies -> (r, TMove) `elem` spineReads (pcSinks pc) b
          _ -> False
        (good, bad) = partition moved gs

universe :: RNode -> [RNode]
universe n = n : concatMap universe (rnodeChildren n)

-- | Whether no two of the paths overlap.
apart :: [[PStep]] -> Bool
apart ps = and [not (pathsOverlap a b) | (j, a) <- indexed ps, (k, b) <- indexed ps, j < k]

-- | Whether copies of parts at the given key paths, pairwise apart, make
-- every allocation a copy of the root of the given type makes, so that
-- copying them costs no less than copying the root (OWN-6). A list's own
-- storage is never a part's. A field none of the paths reaches holds an
-- allocation unless its type costs nothing to copy or is a record or tuple
-- of such fields. A type whose fields are not known is covered.
partsCover :: (TypeF -> Bool) -> TypeF -> [[PKey]] -> Bool
partsCover cheap = go
  where
    go t ps
      | any null ps = True
      | null ps = bare t
      | all isElem heads = False
      | Just fs <- fieldsOf t
      , all (`elem` map fst fs) heads =
          and [go ft [rest | (k' : rest) <- ps, k' == k] | (k, ft) <- fs]
      | otherwise = True
      where
        heads = [k | (k : _) <- ps]
    isElem k = case k of
      KElem _ -> True
      _ -> False
    bare t = cheap t || maybe False (all (bare . snd)) (fieldsOf t)
    fieldsOf t = case t of
      NamF _ _ _ fs -> Just [(KField (Right k), ft) | (Key k, ft) <- fs]
      AppF (VarF (FV (TV n) _)) args | isTupleName n -> Just [(KField (Left j), ft) | (j, ft) <- indexed (tyArgs args)]
      _ -> Nothing

-- | A step of a body's spine, as marking walks it: what it reads, what the
-- steps after it read, the lets whose body's unconditional spine holds it,
-- the values marking owns there, and its reads that hold a copy of what
-- they read ('heldReads').
data Site = Site
  { stHere :: Map.Map Int Int
  , stLater :: [Map.Map Int Int]
  , stSpine :: Set.Set Int
  , stOwned :: Set.Set Int
  , stHeld :: [(Int, Transfer)]
  }

-- | The steps of every body marking walks under a node, each walked once,
-- the reads after a step gathered from its end back (OWN-2, OWN-3).
sitesOf :: PartCaps -> Map.Map Int [Int] -> RNode -> [Site]
sitesOf pc aliases top = concatMap unit (universe top)
  where
    caps = pcSinks pc
    names = namesOf aliases
    held n = meHeld (markEnv names aliases n)
    own h = Set.fromList . filter (`Set.notMember` h)
    unit n = case n of
      RSM (SerialManifold _ _ _ _ e) -> fst (walkS (held (RS e)) Set.empty Set.empty [] e)
      RNM (NativeManifoldM m _ _ _ e) -> let h = held (RN e) in fst (walkN h Set.empty (own h (pcSeeds pc m)) [] e)
      RN (DoBlockN _ e) -> fst (walkN (held (RN e)) Set.empty Set.empty [] e)
      RN (LoopNS _ _ starts b) -> let h = held (RLN b) in fst (walkL RN h (own h (map fst starts)) b)
      RS (LoopS _ ids b) -> let h = held (RLS b) in fst (walkL RS h (own h ids) b)
      _ -> []
    bind h i owned = if Set.member i h then owned else Set.insert i owned
    walkN h sp owned later e = case e of
      NativeLetBN i _ rhs body ->
        let (sb, after) = walkN h (Set.insert i sp) (bind h i owned) later body
            rest = Map.delete i after
            (sr, here) = walkN h sp owned (rest : later) rhs
         in (sr <> sb, Map.unionWith (+) here rest)
      SerialLetN _ rhs body ->
        let (sb, after) = walkN h sp owned later body
            here = readCounts (RS rhs)
         in (Site here (after : later) sp owned (spineReads caps (RS rhs)) : sb, Map.unionWith (+) here after)
      IfNC _ _ c a b ->
        let (sa, ma) = walkN h Set.empty owned later a
            (sb, mb) = walkN h Set.empty owned later b
            arms = Map.unionWith max ma mb
            (sc, here) = walkN h sp owned (arms : later) c
         in (sc <> sa <> sb, Map.unionWith (+) here arms)
      DebugWrapN _ _ args x -> traced args owned (\owned' -> walkN h sp owned' later x)
      _ -> let here = readCounts (RN e) in ([Site here later sp owned (heldReads caps e)], here)
    walkS h sp owned later e = case e of
      NativeLetBS i _ rhs body ->
        let (sb, after) = walkS h (Set.insert i sp) (bind h i owned) later body
            rest = Map.delete i after
            (sr, here) = walkN h sp owned (rest : later) rhs
         in (sr <> sb, Map.unionWith (+) here rest)
      SerialLetS _ rhs body ->
        let (sb, after) = walkS h sp owned later body
            here = readCounts (RS rhs)
         in (Site here (after : later) sp owned (spineReads caps (RS rhs)) : sb, Map.unionWith (+) here after)
      ReturnS x -> walkS h sp owned later x
      SerializeS _ x -> walkN h sp owned later x
      DebugWrapS _ _ args x -> traced args owned (\owned' -> walkS h sp owned' later x)
      CacheBodyS _ _ _ _ args x ->
        let (sx, bodyReads) = walkS h sp owned later x
         in (sx, Map.unionWith (+) bodyReads (Map.fromList [(i, 1) | (Arg i _, _) <- args]))
      _ -> let here = readCounts (RS e) in ([Site here later sp owned []], here)
    -- a failure in the body records the arguments, so none is taken in it
    traced args owned walk =
      let argIds = [i | (Arg i _, _) <- args]
          (sx, bodyReads) = walk (Set.filter (\v -> not (any (`elem` argIds) (names v))) owned)
       in (sx, Map.unionWith (+) bodyReads (Map.fromList [(i, 1) | i <- argIds]))
    walkL base h owned b = case b of
      LoopBase x -> ([], readCounts (base x))
      LoopContinue xs -> ([], Map.unionsWith (+) [readCounts (RN x) | (_, x) <- xs])
      LoopNLetB i _ x rest ->
        let (sb, after) = walkL base h (bind h i owned) rest
            after' = Map.delete i after
            (sx, here) = walkN h Set.empty owned [after'] x
         in (sx <> sb, Map.unionWith (+) here after')
      LoopSLet _ x rest ->
        let (sb, after) = walkL base h owned rest
         in (sb, Map.unionWith (+) (readCounts (RS x)) after)
      LoopIf g t f ->
        let (st, mt) = walkL base h owned t
            (sf, mf) = walkL base h owned f
         in (st <> sf, Map.unionWith (+) (readCounts (RN g)) (Map.unionWith max mt mf))

-- | Whether a value on the path from a place's root to the part, the root
-- included and the part not, is of a type whose copy shares what it
-- holds, so that a copy of the root may cost less than a copy of the part.
-- A field path whose types are not known counts as shared.
sharedOnPath :: (TypeF -> Bool) -> Place -> Bool
sharedOnPath shallow pl = go (plRootType pl) (toList (plPath pl))
  where
    go _ [] = False
    go cur ((st, node) : rest) =
      shallow cur || inner cur st || (not (null rest) && go (typeFof node) rest)
    inner cur st = case st of
      PField ks -> maybe True (any shallow) (fieldTypes cur (take (length ks - 1) ks))
      _ -> False
    fieldTypes _ [] = Just []
    fieldTypes t (k : ks) = do
      t' <- field t k
      (t' :) <$> fieldTypes t' ks
    field t k = case (t, k) of
      (NamF _ _ _ fs, Right key) -> lookup (Key key) fs
      (AppF _ args, Left j) -> case drop j (tyArgs args) of
        (x : _) | j >= 0 -> Just x
        _ -> Nothing
      _ -> Nothing

-- | Every borrowing let under a node, loop lets aside, with its right-hand
-- side.
borrowLets :: RNode -> [(Int, NativeExpr)]
borrowLets n = here <> concatMap borrowLets (rnodeChildren n)
  where
    here = case n of
      RN (NativeLetBN i (Bind LetBorrow) rhs _) -> [(i, rhs)]
      RS (NativeLetBS i (Bind LetBorrow) rhs _) -> [(i, rhs)]
      _ -> []

-- | Every native let under a node, loop lets aside, with its body.
letBodies :: RNode -> [(Int, RNode)]
letBodies n = here <> concatMap letBodies (rnodeChildren n)
  where
    here = case n of
      RN (NativeLetBN i _ _ b) -> [(i, RN b)]
      RS (NativeLetBS i _ _ b) -> [(i, RS b)]
      _ -> []

-- | The lets @s@ names bound as copies.
rebind :: Set.Set Int -> SerialManifold -> SerialManifold
rebind s = mmap (defaultValue {mapNativeExpr = onN, mapSerialExpr = onS})
  where
    onN e = case e of
      NativeLetBN i (Bind LetBorrow) rhs b | Set.member i s -> NativeLetBN i (Bind LetCopy) rhs b
      _ -> e
    onS e = case e of
      NativeLetBS i (Bind LetBorrow) rhs b | Set.member i s -> NativeLetBS i (Bind LetCopy) rhs b
      _ -> e

-- | The reads a body makes on every path through it, as marking walks its
-- spine, at positions that hold a copy of what they read ('heldReads'):
-- each let's right-hand side and the final value, but of a conditional
-- only its test, and nothing of a serial step.
spineReads :: SinkCaps -> RNode -> [(Int, Transfer)]
spineReads caps n = case n of
  RN e -> spineN e
  RS e -> spineS e
  _ -> []
  where
    spineN e = case e of
      NativeLetBN _ _ rhs b -> spineN rhs <> spineN b
      SerialLetN _ rhs b -> spineS rhs <> spineN b
      IfNC _ _ c _ _ -> spineN c
      ReturnN x -> spineN x
      DebugWrapN _ _ _ x -> spineN x
      _ -> heldReads caps e
    spineS e = case e of
      NativeLetBS _ _ rhs b -> spineN rhs <> spineS b
      SerialLetS _ rhs b -> spineS rhs <> spineS b
      ReturnS x -> spineS x
      SerializeS _ x -> spineN x
      DebugWrapS _ _ _ x -> spineS x
      CacheBodyS _ _ _ _ _ x -> spineS x
      _ -> []

-- | The reads of a step whose read, unless it moves, copies the whole value (OWN-3, OWN-5, OWN-6, CPP-1, RUST-5).
heldReads :: SinkCaps -> NativeExpr -> [(Int, Transfer)]
heldReads caps e = heldHere caps e <> concatMap (heldReads caps) (unheld e)
  where
    unheld x = case x of
      IfNC _ _ c _ _ -> [c]
      LoopNS {} -> []
      DoBlockN {} -> []
      IntrinsicN _ IntrTry _ _ -> []
      _ -> [y | RN y <- rnodeChildren (RN x)]

-- | The reads 'heldReads' finds directly in a node, not below its children.
heldHere :: SinkCaps -> NativeExpr -> [(Int, Transfer)]
heldHere caps e = direct <> concat [built nm | RNM nm <- rnodeChildren (RN e)]
  where
    direct = case e of
      ListN _ _ xs -> concatMap kept xs
      TupleN _ xs -> concatMap kept xs
      RecordN _ _ _ kvs -> concatMap (kept . snd) kvs
      VariantN _ _ _ xs -> concatMap kept xs
      AppExeN _ exe args -> concat [kept x | (j, NativeArgExpr x) <- indexed args, byValue exe j]
      PatN _ (PatSet _ recv vals) -> concat [kept x | NativeArgExpr x <- recv : toList vals]
      _ -> []
    kept x = case x of
      LetVarON _ i _ o -> [(i, o)]
      BndVarON _ i _ o -> [(i, o)]
      _ -> []
    byValue exe j = case exe of
      RecCallP m _ -> Set.member j (scTakes caps m FormRef)
      _ -> False
    built nm@(NativeManifoldM m _ _ form _) = case form of
      ManifoldFull _ -> [(i, o) | (j, (Arg i _, (_, o))) <- indexed (zipModes nm), Set.member j (scTakes caps m FormRef)]
      ManifoldPart _ _ | scCaptureHolds caps m -> [(i, o) | (Arg i _, (_, o)) <- zipModes nm]
      _ -> []
