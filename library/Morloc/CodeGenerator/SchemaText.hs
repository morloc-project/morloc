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
  , parseSchemaGraph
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
import qualified Data.ByteString.Char8 as BC
import Data.Maybe (listToMaybe)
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
  readsBackAs True c c
  readsBackAs False c g
  readsBackAs False g g
  return (WireSchema c g)
  where
    -- FMT-12: a written text is a fixpoint of reading and printing.
    readsBackAs keep t want =
      case parseSchemaGraph keep t >>= either (Left . T.unpack) (Right . fst) . canonicalSchemaText of
        Right back | back == want -> Right ()
        Right back -> Left (WireBug ("the schema text " <> t <> " reads back as " <> back <> ", not " <> want))
        Left e -> Left (WireBug ("the schema text " <> t <> " does not read back: " <> T.pack e))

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

-- | A schema text as a graph, read as the runtime reads it: hints apply to
-- the node they precede, a declared one included (a record keeps the
-- innermost, any other node takes the outermost), and a hint before a
-- back-reference is dropped.
parseSchemaGraph :: Bool -> T.Text -> Either String SchemaGraph
parseSchemaGraph keepHints input = do
  (root, rest, (_, nodes, alias)) <- edge [] (TE.encodeUtf8 input) (0 :: Int, IntMap.empty, IntMap.empty)
  unless' (BS.null rest) ("trailing text " <> show rest)
  let find i = maybe i find (IntMap.lookup i alias)
      nodes' = IntMap.map (\n -> n {nodeKids = map find (nodeKids n)}) nodes
  return (SchemaGraph (find root) nodes')
  where
    unless' c e = if c then Right () else Left e
    hintText h = if keepHints then h else ""

    applyHints hs n =
      let applied = filter (not . T.null) (nodeHint n : reverse hs)
          isRecord = maybe False (T.isPrefixOf "m") (listToMaybe (nodePieces n))
       in n {nodeHint = case (isRecord, applied) of
                (_, []) -> ""
                (True, h : _) -> h
                (False, hs') -> last hs'}

    edge env bs st = do
      (hs, bs1) <- hints bs
      case BC.uncons bs1 of
        Just ('&', bs2) -> do
          (name, bs3) <- key bs2
          let (i, ns, al) = st
          (t, bs4, (i', ns', al')) <- edge ((name, i) : env) bs3 (i + 1, ns, al)
          unless' (t > i) ("a declaration of only a back-reference: " <> T.unpack name)
          return (t, bs4, (i', IntMap.adjust (applyHints hs) t ns', IntMap.insert i t al'))
        Just ('^', bs2) -> do
          (name, bs3) <- key bs2
          t <- maybe (Left ("unbound " <> T.unpack name)) Right (lookup name env)
          return (t, bs3, st)
        _ -> do
          let (i, ns, al) = st
          ((toks, d), bs2, (i', ns', al')) <- body env bs1 (i + 1, ns, al)
          let (ps, ks) = build toks
          return (i, bs2, (i', IntMap.insert i (applyHints hs (SchemaNode "" ps ks d)) ns', al'))

    hints bs = case BC.uncons bs of
      Just ('<', _) -> do
        let n = closing bs 0 0
        (more, rest) <- hints (BS.drop n bs)
        return (hintText (TE.decodeUtf8 (BS.take n bs)) : more, rest)
      _ -> Right ([], bs)
    closing bs depth n
      | n >= BS.length bs = n
      | otherwise = case BC.index bs n of
          '<' -> closing bs (depth + 1 :: Int) (n + 1)
          '>' | depth == 1 -> n + 1
              | otherwise -> closing bs (depth - 1) (n + 1)
          _ -> closing bs depth (n + 1)

    build = go "" [] []
      where
        go cur ps ks [] = (reverse (cur : ps), reverse ks)
        go cur ps ks (Left t : xs) = go (cur <> t) ps ks xs
        go cur ps ks (Right k : xs) = go "" (cur : ps) (k : ks) xs

    kids _ 0 bs st = Right ([], bs, st)
    kids env n bs st = do
      (e, bs1, st1) <- edge env bs st
      (es, bs2, st2) <- kids env (n - 1 :: Int) bs1 st1
      return (Right e : es, bs2, st2)

    keyed env n bs st
      | n <= (0 :: Int) = Right ([], bs, st)
      | otherwise = do
          (k, bs1) <- key bs
          (e, bs2, st1) <- edge env bs1 st
          (es, bs3, st2) <- keyed env (n - 1) bs2 st1
          return (Left (encodeKey k) : Right e : es, bs3, st2)

    body env bs st = do
      (toks, rest, st') <- body' env bs st
      d <- case BC.uncons bs of
        Just (c, r) | c `elem` ("FOI" :: String) -> do
          (stored, _) <- key r
          g <- parseSchemaGraph keepHints stored
          (_, d) <- either (Left . T.unpack) Right (canonicalSchemaText g)
          return (1 + d)
        _ -> return 0
      return ((toks, d), rest, st')

    body' env bs st = case BC.uncons bs of
      Just (c, rest)
        | c `elem` ("jbzs" :: String) -> Right ([Left (T.singleton c)], rest, st)
        | c `elem` ("iu" :: String), Just (w, rest') <- BC.uncons rest, w `elem` ("1248" :: String) -> Right ([Left (T.pack [c, w])], rest', st)
        | c == 'f', Just (w, rest') <- BC.uncons rest, w `elem` ("48" :: String) -> Right ([Left (T.pack [c, w])], rest', st)
        | c == 'a' -> do
            let (dim, rest') = case BC.uncons rest of
                  Just (':', r) -> let (ds, r') = BC.span (`elem` ['0' .. '9']) r in (":" <> TE.decodeUtf8 ds, r')
                  _ -> ("", rest)
            unless' (dim /= ":") "expected a decimal dimension"
            (es, rest'', st') <- kids env 1 rest' st
            return (Left ("a" <> dim) : es, rest'', st')
        | c == '?' -> do
            (es, rest', st') <- kids env 1 rest st
            return (Left "?" : es, rest', st')
        | c == 't' -> do
            (n, rest') <- count rest
            (es, rest'', st') <- kids env n rest' st
            return (Left ("t" <> encode64 n) : es, rest'', st')
        | c == 'm' -> do
            (n, rest') <- count rest
            (es, rest'', st') <- keyed env n rest' st
            return (Left ("m" <> encode64 n) : es, rest'', st')
        | c == 'T' -> case BC.uncons rest of
            Just (':', r) -> do
              (n, rest') <- count r
              (es, rest'', st') <- keyed env n rest' st
              return (Left ("T:" <> encode64 n) : es, rest'', st')
            _ -> Right ([Left "T"], rest, st)
        | c == 'e' -> do
            (n, rest') <- count rest
            (ks, rest'') <- names n rest'
            return ([Left ("e" <> encode64 n <> T.concat (map encodeKey ks))], rest'', st)
        -- `A <count> <symbol>*`, symbols ascending, each [0-9A-Za-z] or
        -- uppercase %XX (FMT-14).
        | c == 'A' -> do
            (n, rest') <- count rest
            unless' (n >= 1 && n <= 256) "an alphabet has 1 to 256 symbols"
            (syms, rest'') <- symbols n Nothing rest'
            return ([Left ("A" <> encode64 n <> syms)], rest'', st)
        | c == 'v' -> do
            (n, rest') <- count rest
            (es, rest'', st') <- arms n rest' st
            return (Left ("v" <> encode64 n) : es, rest'', st')
        | c `elem` ("FOI" :: String) -> do
            (stored, rest') <- key rest
            g <- parseSchemaGraph keepHints stored
            (t, _) <- either (Left . T.unpack) Right (canonicalSchemaText g)
            return ([Left (T.singleton c <> encodeKey t)], rest', st)
      _ -> Left ("unknown schema text " <> show bs)
      where
        symbols :: Int -> Maybe Int -> BS.ByteString -> Either String (T.Text, BS.ByteString)
        symbols 0 _ r = Right ("", r)
        symbols n lastB r = do
          (b, txt, r1) <- case BC.uncons r of
            Just (x, r') | isAsciiAlphaNum x -> Right (fromEnum x, T.singleton x, r')
            Just ('%', r') | BS.length r' >= 2
                           , [h, l] <- BC.unpack (BS.take 2 r')
                           , all (`elem` ("0123456789ABCDEF" :: String)) [h, l] ->
                let v = C.digitToInt h * 16 + C.digitToInt l
                 in if isAsciiAlphaNum (toEnum v)
                      then Left "an alphanumeric alphabet symbol is written as itself"
                      else Right (v, T.pack ['%', h, l], BS.drop 2 r')
            _ -> Left "expected an alphabet symbol"
          unless' (maybe True (< b) lastB) "an alphabet's symbols are ascending"
          (more, r2) <- symbols (n - 1) (Just b) r1
          return (txt <> more, r2)
        isAsciiAlphaNum x = C.isAscii x && C.isAlphaNum x
        arms 0 r s0 = Right ([], r, s0)
        arms n r s0 = do
          (k, r1) <- key r
          (a, r2) <- count r1
          (es, r3, s1) <- kids env a r2 s0
          (more, r4, s2) <- arms (n - 1 :: Int) r3 s1
          return (Left (encodeKey k <> encode64 a) : es <> more, r4, s2)

    names 0 bs = Right ([], bs)
    names n bs = do
      (k, bs1) <- key bs
      (ks, bs2) <- names (n - 1 :: Int) bs1
      return (k : ks, bs2)

    key bs = do
      (n, bs1) <- count bs
      unless' (BS.length bs1 >= n) "a key extends past the end"
      return (TE.decodeUtf8 (BS.take n bs1), BS.drop n bs1)

    count bs = case BC.uncons bs of
      Just ('=', r) -> do
        (lo, r1) <- count r
        (hi, r2) <- count r1
        return (lo + 64 * hi, r2)
      Just (c, r) -> (\d -> (d, r)) <$> digit c
      Nothing -> Left "expected a count"
    digit c
      | c >= '0' && c <= '9' = Right (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'z' = Right (fromEnum c - fromEnum 'a' + 10)
      | c >= 'A' && c <= 'Z' = Right (fromEnum c - fromEnum 'A' + 36)
      | c == '+' = Right 62
      | c == '/' = Right 63
      | otherwise = Left ("bad count digit " <> show c)
