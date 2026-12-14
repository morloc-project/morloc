{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.SegmentShape
Description : The shape a segment has before its ownership is planned

A segment is a top-level serial manifold with the manifolds nested in it.
Its ownership is planned by bare let index, which is sound only where each
index names one binding in the segment: each manifold, serial or native,
is reached at one site, and no serial and native manifold share an index
(a pool emits one function per index, 'poolSegments'); every native let,
native loop slot, bound argument and root parameter binds its index once,
nested manifolds included; and a nested manifold's native context argument
is either in scope at its site, naming the caller's local, or bound nowhere
else. A serial let is never planned, and its index may recur
in another manifold. 'segmentOf' checks a segment before any decision is
made in it, and is the only way to make a 'Segment' from a bare manifold;
'resegment' checks a form derived from a 'Segment'.
-}
module Morloc.CodeGenerator.SegmentShape
  ( Segment
  , segmentOf
  , resegment
  , segmentBody
  , segmentRoot
  , segmentKey
  , shapeFaults
  , poolSegments
  , validateWith
  , nativeArg
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Morloc.CodeGenerator.LetBind (Enclosing (..))
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.RNode (RNode (..), rnodeChildren, rnodeLet)
import qualified Morloc.Data.Text as MT

-- | A segment in which 'shapeFaults' names nothing.
newtype Segment = Segment SerialManifold

segmentOf :: Text -> SerialManifold -> Either [Text] Segment
segmentOf lang sm = case shapeFaults lang sm of
  [] -> Right (Segment sm)
  fs -> Left fs

-- | A form of segment @seg@, given its body: the same segment, checked by
-- 'shapeFaults'.
resegment :: Text -> Segment -> SerialManifold -> Either [Text] Segment
resegment lang seg sm
  | keyOf sm /= segmentKey seg = Left [lang <> ": a form of segment " <> keyName (segmentKey seg) <> " is " <> keyName (keyOf sm)]
  | otherwise = case shapeFaults lang sm of
      [] -> Right (Segment sm)
      fs -> Left fs

segmentBody :: Segment -> SerialManifold
segmentBody (Segment sm) = sm

segmentRoot :: Segment -> Int
segmentRoot (Segment sm) = rootOf sm

-- | A segment's name in its pool ('emittedId'): a function's local and
-- remote-worker segments share a root.
segmentKey :: Segment -> (Int, Bool)
segmentKey (Segment sm) = keyOf sm

keyOf :: SerialManifold -> (Int, Bool)
keyOf (SerialManifold r _ _ hf _) = emittedId r hf

keyName :: (Int, Bool) -> Text
keyName (r, remote) = "s" <> MT.show' r <> (if remote then " (remote worker)" else "")

rootOf :: SerialManifold -> Int
rootOf (SerialManifold r _ _ _ _) = r

-- | A manifold of a segment: a serial and a native manifold may share an
-- index.
data Site = SiteS Int | SiteN Int
  deriving (Eq, Ord, Show)

-- | What one walk over a segment finds, each manifold walked at its first
-- site only: the manifolds reached again, the native locals each manifold
-- binds (lets, loop slots, bound arguments, and the root's parameters), and
-- the native context arguments of each nested manifold that are not in
-- scope at its site.
data Walk = Walk
  { wSeen :: Set.Set Site
  , wTwice :: [Site]
  , wNative :: [(Int, Site)]
  , wParams :: [(Int, Site)]
  }

walkSegment :: SerialManifold -> Walk
walkSegment sm@(SerialManifold r _ form _ _) =
  go (SiteS r) (Set.fromList roots) (RSM sm) (Walk (Set.singleton (SiteS r)) [] [(i, SiteS r) | i <- roots] [])
  where
    roots = nativeParams form
    go site scope n w = foldl' (child site) (record site n w) (scoped scope n)
    child site w (scope, c) = case siteOf c of
      Just (k, context, bound)
        | Set.member k (wSeen w) -> w {wTwice = k : wTwice w}
        | otherwise ->
            go k (scope <> Set.fromList (context <> bound)) c
              w
                { wSeen = Set.insert k (wSeen w)
                , wNative = [(i, k) | i <- bound] <> wNative w
                , wParams = [(p, k) | p <- context, Set.notMember p scope] <> wParams w
                }
      Nothing -> go site scope c w
    siteOf c = case c of
      RSM (SerialManifold k _ f _ _) -> Just (SiteS k, contextParams f, boundParams f)
      RNM (NativeManifoldM k _ _ f _) -> Just (SiteN k, contextParams f, boundParams f)
      _ -> Nothing
    record site n w = w {wNative = [(i, site) | i <- nativeBinds n] <> wNative w}

-- | A node's children, each with the native indices in scope in it.
scoped :: Set.Set Int -> RNode -> [(Set.Set Int, RNode)]
scoped scope n = case (rnodeLet n, n) of
  (Just (i, rhs, body), _) -> [(scope, rhs), (Set.insert i scope, body)]
  (_, RN (LoopNS _ _ starts body)) -> [(scope, RN x) | (_, x) <- starts] <> [(scope <> Set.fromList (map fst starts), RLN body)]
  (_, RS (LoopS _ ids body)) -> [(scope <> Set.fromList ids, RLS body)]
  _ -> [(scope, c) | c <- rnodeChildren n]

nativeParams :: (HasTypeM t) => ManifoldForm (Or TypeS TypeF) t -> [Int]
nativeParams form = [i | Arg i t <- typeMofForm form, nativeArg t]

contextParams :: ManifoldForm (Or TypeS TypeF) t -> [Int]
contextParams form = [i | Arg i t <- typeMofRs (manifoldContext form), nativeArg t]

boundParams :: (HasTypeM t) => ManifoldForm (Or TypeS TypeF) t -> [Int]
boundParams form = [i | Arg i t <- manifoldBound form, nativeArg (typeMof t)]

nativeBinds :: RNode -> [Int]
nativeBinds n = case n of
  RN (NativeLetBN i _ _ _) -> [i]
  RS (NativeLetBS i _ _ _) -> [i]
  RLS (LoopNLetB i _ _ _) -> [i]
  RLN (LoopNLetB i _ _ _) -> [i]
  RN (LoopNS _ _ starts _) -> map fst starts
  _ -> []

-- | The shape faults of a segment: a manifold reached at more than one
-- site, a serial and a native manifold of one index, an index bound in
-- more than one manifold, a nested manifold's native context argument that
-- is not in scope at its site and is bound in another manifold, a local bound twice in one manifold, and a nested
-- serial manifold with native context arguments (OWN-12).
shapeFaults :: Text -> SerialManifold -> [Text]
shapeFaults lang sm =
  [lang <> ": manifold " <> siteName k <> " is reached at more than one site in one segment" | k <- nubOrd (reverse (wTwice w))]
    <> [lang <> ": s" <> MT.show' k <> " and m" <> MT.show' k <> " are both manifolds of one segment" | SiteN k <- Set.toList (wSeen w), Set.member (SiteS k) (wSeen w)]
    <> sharedBy (wNative w)
    <> paramFaults lang w
    <> validateWith lang dups sm
  where
    w = walkSegment sm
    sharedBy binds =
      [ lang <> ": local n" <> MT.show' i <> " is bound in more than one place, in manifolds " <> MT.intercalate ", " (map siteName ms)
      | (i, ms0) <- Map.toList (Map.fromListWith (flip (<>)) [(i, [s]) | (i, s) <- reverse binds])
      , let ms = nubOrd ms0
      , length ms > 1
      ]
    dups at _ n = case n of
      RSM s@(SerialManifold i _ form _ _) -> twice at (Just i) (InSerial s) <> nestedSerial at i form
      RNM nm@(NativeManifoldM i _ _ _ _) -> twice at (Just i) (InNative nm)
      _ -> []
    nestedSerial at i form =
      [ at (Just i) "is a serial manifold under its segment's root with native context arguments (OWN-12)"
      | i /= rootOf sm, any (\(Arg _ t) -> nativeArg t) (typeMofRs (manifoldContext form))
      ]
    twice at m enc = [at m ("n" <> MT.show' i <> " names " <> MT.show' k <> " locals") | (i, k) <- duplicateLocals enc]

-- | A nested manifold's native context argument that is not in scope at
-- its site and is bound in another manifold, by a local or a context
-- argument also not in scope at its site.
paramFaults :: Text -> Walk -> [Text]
paramFaults lang w =
  [ lang <> ": parameter n" <> MT.show' p <> " of " <> MT.intercalate ", " (map siteName ps) <> " is not in scope at its site and is bound in more than one place, in manifolds " <> MT.intercalate ", " (map siteName ms)
  | (p, ps0) <- Map.toList (Map.fromListWith (flip (<>)) [(p, [s]) | (p, s) <- reverse (wParams w)])
  , let ps = nubOrd ps0
        ms = nubOrd (ps <> [s | (i, s) <- reverse (wNative w), i == p])
  , length ms > 1
  ]

siteName :: Site -> Text
siteName s = case s of
  SiteS k -> "s" <> MT.show' k
  SiteN k -> "m" <> MT.show' k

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

-- | The problems a check names at each node of a segment, located by the
-- manifold enclosing it.
validateWith :: Text -> ((Maybe Int -> Text -> Text) -> Maybe Int -> RNode -> [Text]) -> SerialManifold -> [Text]
validateWith lang check sm = go Nothing (RSM sm)
  where
    go m n = check at m n <> concatMap (go (enclosing m n)) (rnodeChildren n)
    enclosing m n = case n of
      RSM (SerialManifold i _ _ _ _) -> Just i
      RNM (NativeManifoldM i _ _ _ _) -> Just i
      _ -> m
    at m what = lang <> maybe "" (\i -> " manifold m" <> MT.show' i) m <> ": " <> what

-- | Whether a parameter of this type is a native local.
nativeArg :: TypeM -> Bool
nativeArg t = case t of
  Native _ -> True
  Function _ _ -> True
  _ -> False

-- | A pool's segments, each checked by 'segmentOf', where no index names
-- both a serial and a native manifold: a pool emits one function per index.
poolSegments :: Text -> [SerialManifold] -> Either [Text] [Segment]
poolSegments lang sms = do
  segs <- traverse (segmentOf lang) sms
  case poolFaults lang segs of
    [] -> Right segs
    fs -> Left fs

poolFaults :: Text -> [Segment] -> [Text]
poolFaults lang segs =
  [ lang <> ": s" <> MT.show' k <> " and m" <> MT.show' k <> " are both manifolds of one pool"
  | SiteN k <- Set.toList sites
  , Set.member (SiteS k) sites
  ]
  where
    sites = Set.unions [wSeen (walkSegment sm) | Segment sm <- segs]
