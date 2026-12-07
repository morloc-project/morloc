{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.SchemaText
Description : The canonical text of a schema graph (FMT-12)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A schema is a graph whose nodes are pieces of text interleaved with edges to
their children. Its canonical text is printed from the minimal equivalent
graph, depth first from the root: a node open on the current path is a
back-reference @^n@, and a node is declared with @&n@ exactly where a
back-reference names it, binders numbered in the order they are first
declared.
-}
module Morloc.CodeGenerator.SchemaText
  ( SchemaNode (..)
  , SchemaGraph (..)
  , canonicalSchemaText
  , WireSchema
  , wsConcrete
  , wsGeneral
  , WireFault (..)
  , wireSchemaOfGraphs
  , maxSchemaDepth
  , encode64
  , encodeKey
  ) where

import qualified Data.ByteString as BS
import qualified Data.Char as C
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Monad (unless)
import Control.Monad.State.Strict (StateT, evalStateT, get, put)
import Control.Monad.Trans.Class (lift)
import Morloc.Data.Zip (zipPrefix)

-- | A node's text: the hint it is read with, then pieces interleaved with
-- its children, one piece more than it has children. A leaf whose own text
-- nests (a handle's stored schema, the closure tuple) adds its nesting
-- depth.
data SchemaNode = SchemaNode
  { nodeHint :: T.Text
  , nodePieces :: [T.Text]
  , nodeKids :: [Int]
  , nodeDepth :: Int
  }
  deriving (Eq, Ord, Show)

data SchemaGraph = SchemaGraph
  { graphRoot :: Int
  , graphNodes :: IntMap.IntMap SchemaNode
  }
  deriving (Eq, Show)

-- | The deepest nesting the runtime parses (MAX_SCHEMA_DEPTH in schema.rs):
-- each container, binder and hint opens a level.
maxSchemaDepth :: Int
maxSchemaDepth = 128

-- | Counts are base-64, low digit first (FMT-7).
encode64 :: Int -> T.Text
encode64 i
  | i < 0 = error "a schema count is negative"
  | i < 10 = T.singleton (C.chr (C.ord '0' + i))
  | i < 36 = T.singleton (C.chr (C.ord 'a' + i - 10))
  | i < 62 = T.singleton (C.chr (C.ord 'A' + i - 36))
  | i == 62 = "+"
  | i == 63 = "/"
  | otherwise = "=" <> encode64 (mod i 64) <> encode64 (div i 64)

-- | A key prefixed by its length in UTF-8 bytes.
encodeKey :: T.Text -> T.Text
encodeKey k = encode64 (BS.length (TE.encodeUtf8 k)) <> k

-- | The texts of one schema a program writes (FMT-12): canonical with the
-- pool's hints, and canonical without them. Made only by
-- 'wireSchemaOfGraphs', which checks both against FMT-13.
data WireSchema = WireSchema
  { wsConcrete :: !T.Text
  , wsGeneral :: !T.Text
  }
  deriving (Eq, Ord, Show)

-- | Why a graph has no wire schema.
data WireFault
  = -- | The graph is malformed: a builder broke an invariant.
    WireBug T.Text
  | -- | One of its texts nests this many levels, past 'maxSchemaDepth'.
    WireTooDeep Int
  deriving (Eq, Show)

-- | The wire schema of a type, from its graph with hints and without.
wireSchemaOfGraphs :: SchemaGraph -> SchemaGraph -> Either WireFault WireSchema
wireSchemaOfGraphs hinted general = do
  (c, dc) <- either (Left . WireBug) Right (canonicalSchemaText hinted)
  (g, dg) <- either (Left . WireBug) Right (canonicalSchemaText general)
  let d = max dc dg
  unless (d <= maxSchemaDepth) (Left (WireTooDeep d))
  return (WireSchema c g)

look :: IntMap.IntMap a -> Int -> Either T.Text a
look m i = maybe (Left ("a schema graph has no node " <> T.pack (show i))) Right (IntMap.lookup i m)

-- | The class of each node in the coarsest partition where two nodes share a
-- class only if their pieces are equal and their children, in order, share
-- classes.
minimalClasses :: IntMap.IntMap SchemaNode -> Either T.Text (IntMap.IntMap Int)
minimalClasses ns = classify (\_ n -> Right (Left (nodeHint n, nodePieces n, nodeDepth n))) >>= go
  where
    classify :: (Int -> SchemaNode -> Either T.Text (Either (T.Text, [T.Text], Int) (Int, [Int]))) -> Either T.Text (IntMap.IntMap Int)
    classify key = do
      keys <- IntMap.traverseWithKey key ns
      let table = Map.fromList (zipPrefix (Set.toList (Set.fromList (IntMap.elems keys))) [0 ..])
      traverse (\k -> maybe (Left "a schema class is missing") Right (Map.lookup k table)) keys
    count = Set.size . Set.fromList . IntMap.elems
    go cls = do
      cls' <- classify (\i n -> (\c ks -> Right (c, ks)) <$> look cls i <*> traverse (look cls) (nodeKids n))
      if count cls' == count cls then return cls else go cls'

data Occ = ORef Int | ONode Int Bool SchemaNode [Occ]

-- | The canonical text of a graph (FMT-12), and the deepest level its parse
-- reaches; or why the graph is malformed.
canonicalSchemaText :: SchemaGraph -> Either T.Text (T.Text, Int)
canonicalSchemaText (SchemaGraph root ns) = do
  cls <- minimalClasses ns
  let reps = IntMap.fromListWith (\_ a -> a) [(c, n) | (i, c) <- IntMap.toList cls, Just n <- [IntMap.lookup i ns]]
  c0 <- look cls root
  (occ, _) <- unfold reps cls IntSet.empty c0
  texts <- evalStateT (render occ) (Map.empty, 1)
  return (T.concat texts, depth 0 occ)
  where
    unfold reps cls open c
      | IntSet.member c open = return (ORef c, IntSet.singleton c)
      | otherwise = do
          n <- look reps c
          kidClasses <- traverse (look cls) (nodeKids n)
          (kids, refs) <- unzip <$> traverse (unfold reps cls (IntSet.insert c open)) kidClasses
          let below = IntSet.unions refs
          return (ONode c (IntSet.member c below) n kids, IntSet.delete c below)

    depth :: Int -> Occ -> Int
    depth d (ORef _) = d
    depth d (ONode _ declared n kids) =
      let d' = d + fromEnum declared + (if T.null (nodeHint n) then 0 else 1)
       in maximum ((d' + nodeDepth n) : map (depth (d' + 1)) kids)

    render :: Occ -> StateT (Map.Map Int Int, Int) (Either T.Text) [T.Text]
    render (ORef c) = do
      (names, _) <- get
      case Map.lookup c names of
        Just n -> return ["^" <> encodeKey (T.pack (show n))]
        Nothing -> lift (Left "a schema back-reference has no binder above it")
    render (ONode c declared n kids) = do
      binder <-
        if declared
          then do
            (names, next) <- get
            case Map.lookup c names of
              Just k -> return ["&" <> encodeKey (T.pack (show k))]
              Nothing -> do
                put (Map.insert c next names, next + 1)
                return ["&" <> encodeKey (T.pack (show next))]
          else return []
      body <- mapM render kids
      return (binder <> [nodeHint n] <> interleave (nodePieces n) body)

    interleave (p : ps) (k : ks) = p : k <> interleave ps ks
    interleave ps [] = ps
    interleave [] ks = concat ks
