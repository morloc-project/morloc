{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : SchemaHintTests
Description : Wire shapes and the schema strings the runtime parses
-}
module SchemaHintTests (schemaHintTests) where

import qualified Morloc.Env as Env
import Control.Monad (unless, when)
import Data.Functor.Identity (Identity (..))
import qualified Morloc.BaseTypes as BT
import Morloc.Language (makeLang)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Serial
import Morloc.Data.Doc (render)
import Morloc.CodeGenerator.Grammars.Common (serialObjectsOfAST)
import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim (Defaultable (..))
import Morloc.Namespace.State (Config (..))
import qualified System.Directory as SD
import Control.Exception (finally)

schemaHintTests :: TestTree
schemaHintTests = testGroup "wire schema"
  [ wireShapeTests
  , keyTests
  , corpusTest
  , traversalTests
  , recursionTests
  , extractionTests
  , suspensionTests
  ]

-- | Trees taken out of a wire form are closed, and taking them out again
-- finds nothing new.
extractionTests :: TestTree
extractionTests = testGroup "closed extraction"
  [ testCase "every extracted tree binds its references" $
      mapM_ (\(n, x) -> assertEqual n [] (concatMap unboundRefs (extracted x))) corpus
  , testCase "every reachable closure signature renders on its own" $
      mapM_ (\(_, x) -> mapM_ (\c -> length (sigText c) `seq` return ()) [c | c@(SerialClosure {}) <- wireNodes (const True) (const True) [x]]) corpus
  , testCase "extracting from an extracted tree finds only what the root gave" $
      mapM_ (\(n, x) -> let all' = Set.fromList (wireRoots [x]) in
        assertBool n (all (\r -> Set.fromList (wireRoots [r]) `Set.isSubsetOf` all') (Set.toList all'))) corpus
  , testCase "a signature's forms close to a few trees" $
      mapM_ (\(n, x) -> assertBool n (length (wireRoots [x]) <= 4)) corpus
  , testCase "one named type has one key for each field, from every root" $
      let fieldKeys = Map.fromListWith (<>)
            [ (typeKey mempty x, Set.singleton (map (typeKey mempty) (serialChildren (closedLayer x))))
            | (_, root) <- corpus
            , x <- wireNodes (const True) (const True) [root]
            , Just _ <- [named x]
            ]
       in mapM_ (\(k, ks) -> assertEqual (show k) 1 (Set.size ks)) (Map.toList fieldKeys)
  , testCase "two instances of a recursive alias have two keys" $
      assertBool "Pair Int and Pair Str" (typeKey mempty (pair int) /= typeKey mempty (pair str))
  , testCase "Vector 3 and Vector 4 have different keys" $
      differ (vec 3) (vec 4)
  , testCase "tables with different columns have different keys" $
      differ (table [("a", int)]) (table [("b", str)])
  , testCase "prims of different widths have different keys" $
      differ int (SerialPrim (fv "Int") PI32)
  , testCase "lists with different native forms have different keys" $
      differ lst' (SerialList Nothing (FV (TV "List") (CV "deque")) Nothing int)
  , testCase "an anonymous record inside an anonymous record is not a reference to it" $
      let rec' fs = obj Nothing "@REC" fs
          t = rec' [("g", SerialClosure [rec' [("x", int)]] int), ("h", rec' [("y", SerialPrim (fv "Str") PStr)])]
       in [general i | (FV (TV "@REC") _, fs) <- serialObjectsOfAST t, Just (SerialClosure [i] _) <- [lookup (Key "g") fs]] @?= ["m11xj"]
  , testCase "many distinct forms are not mistaken for divergence" $
      let roots = [obj Nothing (T.pack ("R" <> show i)) [("x", int)] | i <- [1 .. 20000 :: Int]]
       in length (wireRoots roots) @?= 20000
  , testCase "closing is idempotent" $
      mapM_ (\(n, x) -> mapM_ (\y -> assertEqual n (closeClosures y) (closeClosures (closeClosures y))) (wireNodes (const True) (const True) [x])) corpus
  , testCase "one record found at the root and in a signature has one form" $
      let records x = [rs | SerialObject _ _ (FV (TV "R") _) _ rs <- map closedLayer (wireNodes (const True) (const True) [x])]
       in case records recInData <> records (SerialClosure [int] recInData) of
            (r : rs) -> mapM_ (@?= r) rs
            [] -> assertFailure "no record found"
  ]
  where
    r0 = RecId 0
    r1 = RecId 1
    int = SerialPrim (fv "Int") PInt
    ref r n = SerialRef r (fv n) []
    lst = SerialList Nothing (fv "List") Nothing
    obj b n fs = SerialObject b NamRecord (fv n) [] [(Key k, x) | (k, x) <- fs]
    node = SerialVariant (Just r0) (fv "Node") [] False [("Node", [lst (ref r0 "Node"), SerialClosure [ref r0 "Node"] int])]
    recInData = SerialVariant (Just r0) (fv "NodeR") [] False [("NodeR", [lst (ref r0 "NodeR"), obj Nothing "R" [("f", SerialClosure [ref r0 "NodeR"] int)]])]
    nested = obj (Just r1) "T" [("a", SerialObject (Just r0) NamRecord (fv "T") [TyA (VarF (fv "Int"))] [(Key "b", ref r1 "T"), (Key "c", ref r0 "T")])]
    boxed = SerialList (Just r1) (fv "L") Nothing (SerialTuple Nothing (fv "Tuple2") [int, SerialVariant Nothing (fv "Box") [] False [("Box", [ref r1 "L"])]])
    -- data A = A [B]; record B = B {f :: A -> Int}, built from each side
    rootA = SerialVariant (Just r1) (fv "A") [] False [("A", [lst (obj Nothing "B" [("f", SerialClosure [ref r1 "A"] int)])])]
    rootB = obj (Just r1) "B" [("f", SerialClosure [SerialVariant Nothing (fv "A") [] False [("A", [lst (ref r1 "B")])]] int)]
    str = SerialPrim (fv "Str") PStr
    lst' = SerialList Nothing (FV (TV "List") (CV "vector")) Nothing int
    vec n = SerialList Nothing (fv "Vector") (Just (NatLitK n)) int
    table cs = SerialObject Nothing NamTable (fv "Table") [] [(Key k, x) | (k, x) <- cs]
    differ a b = assertBool (show (typeKey mempty a)) (typeKey mempty a /= typeKey mempty b)
    pair a = SerialTuple (Just r0) (fv "Pair") [a, SerialOptional (fv "Optional") (ref r0 "Pair")]
    -- data Box a = Box a; type L = [(Int, Box R)]; record RL {xs :: L}, built from each side
    boxOf x = SerialVariant Nothing (fv "Box") [TyA (VarF (fv "RL"))] False [("Box", [x])]
    rootR = obj (Just r1) "RL" [("xs", SerialList Nothing (fv "L") Nothing (SerialTuple Nothing (fv "Tuple2") [int, boxOf (ref r1 "RL")]))]
    rootL = SerialList (Just r1) (fv "L") Nothing (SerialTuple Nothing (fv "Tuple2") [int, boxOf (obj Nothing "RL" [("xs", ref r1 "L")])])
    named x = case x of
      SerialObject _ _ (FV (TV n) _) _ _ | n /= "@REC" -> Just n
      SerialVariant _ (FV (TV n) _) _ _ _ -> Just n
      _ -> Nothing
    corpus =
      [ ("data holding a closure of itself", node)
      , ("a cycle entered at its data type", rootA)
      , ("the same cycle entered at its record", rootB)
      , ("a closure taking the record", SerialClosure [rootB] int)
      , ("closure returning that data", SerialClosure [int] node)
      , ("record holding a closure in data", recInData)
      , ("closure returning that data", SerialClosure [int] recInData)
      , ("nested instances", nested)
      , ("list through a variant", boxed)
      , ("a list alias cycle entered at its record", rootR)
      , ("the same cycle entered at its list", rootL)
      , ("a record of recursive alias instances", obj Nothing "P" [("i", pair int), ("s", pair str)])
      ]
    extracted x = wireRoots [x] <> wireNodes (const True) (const True) [x] <> concatMap (serialChildren . closedLayer) (wireNodes (const True) (const True) [x])
    sigText c = case closedSig (closedRoot c) of
      Just (ins, out) -> concatMap (T.unpack . render . serialAstToGeneralSchema) (out : ins)
      Nothing -> ""

-- | The nexus form of a general type, built in an empty program whose
-- paths lie in a fresh directory, removed afterwards.
nexusSchema :: String -> Type -> IO (Either String T.Text)
nexusSchema tag t = do
  tmp <- SD.getTemporaryDirectory
  let dir = tmp <> "/morloc-schema-hint-tests-" <> tag
      cfg =
        Config
          { configHome = dir <> "/home"
          , configState = dir <> "/state"
          , configLibrary = dir <> "/lib"
          , configTmpDir = dir <> "/tmp"
          , configBuildConfig = dir <> "/build-config.yaml"
          , configLangOverrides = mempty
          }
  SD.removePathForcibly dir
  SD.createDirectoryIfMissing True dir
  ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue (generalTypeToSerialAST 0 t)
    `finally` SD.removePathForcibly dir
  return (either (Left . show) (Right . general) r)

suspensionTests :: TestTree
suspensionTests = testGroup "nexus suspensions"
  [ testCase "the root suspension is the value it yields" $
      nexusSchema "root" (io int) >>= (@?= Right "j")
  , testCase "a suspension below the root is refused" $ do
      r <- nexusSchema "nested" (io (io int))
      case r of
        Left _ -> return ()
        Right x -> assertFailure ("built " <> T.unpack x)
  ]
  where
    int = VarT (TV "Int")
    io = EffectT (Set.singleton "IO")

recursionTests :: TestTree
recursionTests = testGroup "recursive schemas"
  [ testCase "a binder declares and its reference names it" $
      general (tree "Tree") @?= "&4Treem24kidsa^4Tree1vj"
  , testCase "a binder nothing refers to declares nothing" $
      general (obj (Just r0) "R" [("x", int)]) @?= "m11xj"
  , testCase "a nested instance of a name declares apart from the outer" $
      general (obj (Just r0) "T" [("a", obj (Just r1) "T" [("b", ref r0 "T"), ("c", ref r1 "T")])])
        @?= "&1Tm11a&3T#1m21b^1T1c^3T#1"
  , testCase "the suffix counts enclosing nodes of the name that declare nothing" $
      general (obj Nothing "T" [("a", obj (Just r1) "T" [("b", ref r1 "T")])])
        @?= "m11a&3T#1m11b^3T#1"
  , testCase "a reference names its binder, not the nearest node of its name" $
      general (obj (Just r0) "T" [("a", obj Nothing "T" [("b", ref r0 "T")])])
        @?= "&1Tm11am11b^1T"
  , testCase "a reference prints the binder's name, not its own" $
      general (SerialList (Just r0) (fv "Pat") Nothing (ref r0 "Other")) @?= "&3Pata^3Pat"
  , testCase "one type built at two depths is one tree" $
      let inner d = obj (Just (RecId d)) "T" [("k", SerialList Nothing (fv "List") Nothing (ref (RecId d) "T"))]
          outer = canonicalRecIds (obj (Just r0) "G" [("t", inner 1), ("g", SerialOptional (fv "?") (ref r0 "G"))])
       in case outer of
            SerialObject _ _ _ _ ((_, t) : _) -> t @?= canonicalRecIds (inner 0)
            _ -> assertFailure "not a record"
  , testCase "a field taken out from under its binder is closed under it" $
      let v = SerialVariant (Just r0) (fv "N") [] False [("L", []), ("B", [int, ref r0 "N"])]
       in map general (serialChildren (closedLayer v)) @?= ["j", "&1Nv21L01B2j^1N"]
  ]
  where
    r0 = RecId 0
    r1 = RecId 1
    int = SerialPrim (fv "Int") PInt
    ref r n = SerialRef r (fv n) []
    obj b n fs = SerialObject b NamRecord (fv n) [] [(Key k, x) | (k, x) <- fs]

fv :: T.Text -> FVar
fv g = FV (TV g) (CV "")

hinted :: T.Text -> T.Text -> FVar
hinted g c = FV (TV g) (CV c)

concrete :: SerialAST -> T.Text
concrete = render . serialAstToSchema . closedRoot

general :: SerialAST -> T.Text
general = render . serialAstToGeneralSchema . closedRoot

tree :: T.Text -> SerialAST
tree name =
  SerialObject (Just (RecId 0)) NamRecord (fv name) []
    [ (Key "kids", SerialList Nothing (fv "List") Nothing (SerialRef (RecId 0) (fv name) []))
    , (Key "v", SerialPrim (fv "Int") PInt) ]

traversalTests :: TestTree
traversalTests = testGroup "traverseSerial"
  [ testCase "visits each child of each constructor, in order" $
      mapM_ (\(n, s, kids) -> assertEqual n kids (serialChildren s)) everyConstructor
  , testCase "a pure traversal changes nothing" $
      mapM_ (\(_, s, _) -> runIdentity (traverseSerial Identity s) @?= s) everyConstructor
  , testCase "a rewrite reaches every child" $
      mapM_ (\(n, s, kids) -> assertEqual n (map (const leaf) kids) (serialChildren (runIdentity (traverseSerial (const (Identity leaf)) s)))) everyConstructor
  , testCase "each primitive is named by its general type" $
      mapM_ (\p -> BT.primOfTVar (BT.primTVar p) @?= Just p) [minBound .. maxBound]
  ]
  where
    leaf = SerialNull (fv "Unit")
    a = SerialPrim (fv "Int") PInt
    b = SerialPrim (fv "Str") PStr
    c = SerialPrim (fv "Bool") PBool
    stored = SerialList Nothing (fv "List") Nothing a
    packer = TypePacker (VarF (fv "P")) (VarF (fv "Q")) (Idx 0 src) (Idx 1 src)
    src = Source (SrcName "f") (makeLang "py" "py") Nothing (EV "f") Nothing [] [] False False False
    everyConstructor =
      [ ("pack", SerialPack (fv "P") (packer, a), [a])
      , ("list", SerialList Nothing (fv "List") Nothing a, [a])
      , ("tuple", SerialTuple Nothing (fv "Tuple3") [a, b, c], [a, b, c])
      , ("record", SerialObject Nothing NamRecord (fv "R") [] [(Key "x", a), (Key "y", b)], [a, b])
      , ("table", SerialObject Nothing NamTable (fv "Table") [] [(Key "x", a)], [a])
      , ("optional", SerialOptional (fv "?") b, [b])
      , ("variant", SerialVariant Nothing (fv "V") [] False [("A", [a, b]), ("B", []), ("C", [c])], [a, b, c])
      , ("closure", SerialClosure [a, b] c, [a, b, c])
      , ("prim", a, [])
      , ("ifile", SerialIFile (fv "IFile") stored, [])
      , ("ostream", SerialOStream (fv "OStream") stored, [])
      , ("istream", SerialIStream (fv "IStream") stored, [])
      , ("null", leaf, [])
      , ("rec", SerialRef (RecId 0) (fv "R") [], [])
      , ("enum", SerialEnum (fv "E") [] ["X"], [])
      , ("unknown", SerialUnknown (fv "U"), [])
      ]

wireShapeTests :: TestTree
wireShapeTests = testGroup "wireShape"
  [ testCase "a hinted list of reals" $
      wireShape (SerialList Nothing (hinted "Vec" "std::vector<$1>") Nothing (SerialPrim (hinted "Q" "units::q<double>") PReal))
        @?= WList (WScalar (WFloat 8))
  , testCase "an optional declared list" $
      wireShape (SerialOptional (fv "?") (SerialList Nothing (fv "List") (Just (NatLitK 3)) (SerialPrim (fv "Str") PStr)))
        @?= WOptional (WList WStr)
  , testCase "a recursive record" $
      wireShape (tree "Tree") @?= WCompound
  , testCase "an enum" $
      wireShape (SerialEnum (fv "Ton") [] ["Hell", "Dunkel"]) @?= WEnum
  , testCase "a table" $
      wireShape (SerialObject Nothing NamTable (fv "Table") [] [(Key "x", SerialPrim (fv "Int") PInt)]) @?= WTable
  , testCase "fixed width excludes Int and Null" $
      map isFixedWidthShape [WScalar WBool, WScalar (WUInt 1), WScalar WBigInt, WScalar WNull, WStr]
        @?= [True, True, False, False, False]
  ]

keyTests :: TestTree
keyTests = testGroup "keys"
  [ testCase "a key's length prefix counts UTF-8 bytes" $
      general (SerialObject Nothing NamRecord (fv "U") [] [(Key "gr\252n", SerialPrim (fv "Int") PInt)])
        @?= "m15gr\252nj"
  , testCase "the closure tuple" $
      closureWireSchema @?= "t3sjaau1"
  ]

-- Schemas the printer emits, each beside its hint-free form. The runtime's
-- tests parse every line (morloc-runtime-types/tests/schema_corpus.rs).
corpusPath :: FilePath
corpusPath = "runtime/morloc-runtime-types/tests/schema-corpus.txt"

corpusTest :: TestTree
corpusTest = testCase "the printed corpus matches the one the runtime parses" $ do
  let rendered = T.unlines [concrete s <> "\t" <> general s | s <- corpus]
  rewrite <- Env.lookupFlag Env.testWriteSchemaCorpus False
  when rewrite (BS.writeFile corpusPath (TE.encodeUtf8 rendered))
  stored <- BS.readFile corpusPath
  unless (stored == TE.encodeUtf8 rendered) $
    assertFailure $
      corpusPath <> " is not what the printer emits; regenerate it with"
        <> " " <> Env.varName Env.testWriteSchemaCorpus <> "=1 and run the runtime-types cargo tests"

corpus :: [SerialAST]
corpus = handWritten <> take 400 (generated 2026)

handWritten :: [SerialAST]
handWritten =
  [ tree "Tree"
  , tree "B\228um"
  , SerialList Nothing (hinted "Map" "std::map<$1,$2>") Nothing
      (SerialTuple Nothing (fv "Tuple2") [SerialPrim (fv "Str") PStr, SerialPrim (fv "Int") PInt])
  , SerialOptional (hinted "Opt" "std::optional<$1>") (SerialPrim (hinted "Q" "units::q<double>") PReal)
  , SerialList Nothing (fv "List") (Just (NatLitK 0)) (SerialPrim (fv "I8") PI8)
  , SerialList Nothing (fv "List") (Just NatVoidK) (SerialPrim (fv "U8") PU8)
  , SerialEnum (fv "Ton") [] ["Hell", "Mittelgro\223", "\26085\26412"]
  , SerialVariant Nothing (fv "Shape") [] False
      [ ("Circle", [SerialPrim (fv "Real") PReal])
      , ("Rect\937", [SerialPrim (fv "Real") PReal, SerialPrim (fv "Real") PReal])
      , ("Empty", []) ]
  , SerialObject Nothing NamTable (fv "Table") [] []
  , SerialObject Nothing NamTable (fv "Table") [] [(Key "gr\252n", SerialPrim (fv "Int") PInt), (Key "b", SerialPrim (fv "Str") PStr)]
  , SerialTuple Nothing (fv "Tuple3")
      [ SerialIFile (fv "IFile") (SerialList Nothing (fv "List") Nothing (SerialPrim (fv "Real") PReal))
      , SerialOStream (fv "OStream") (SerialList Nothing (fv "List") Nothing (SerialPrim (fv "Int") PInt))
      , SerialIStream (fv "IStream") (SerialList Nothing (fv "List") Nothing (tree "Tree")) ]
  , SerialIFile (fv "IFile") (SerialList Nothing (fv "List") Nothing
      (SerialIFile (fv "IFile") (SerialObject Nothing NamRecord (fv "Gr\252n") [] [(Key "\26085", SerialPrim (fv "Str") PStr)])))
  , SerialObject Nothing NamRecord (fv "Wide") [] [(Key (T.pack ("k" <> show i)), SerialPrim (fv "Bool") PBool) | i <- [1 .. 70 :: Int]]
  , SerialObject Nothing NamRecord (fv "Long") [] [(Key (T.replicate 100 "\252"), SerialNull (fv "Unit"))]
  ]

-- A fixed pseudo-random stream of trees, so the corpus file is stable.
generated :: Int -> [SerialAST]
generated seed = go (lcg seed)
  where
    go s = let (t, s') = gen 3 s in t : go s'

lcg :: Int -> Int
lcg x = (x * 1103515245 + 12345) `mod` 2147483648

pick :: Int -> Int -> (Int, Int)
pick n s = let s' = lcg s in ((s' `div` 65536) `mod` n, s')

keys :: [T.Text]
keys = ["a", "b", "name", "gr\252n", "\26085\26412", "x_1", "\937mega", "Stra\223e"]

hints :: [FVar]
hints = [fv "T", hinted "Vec" "std::vector<$1>", hinted "Map" "std::map<$1,$2>", hinted "N" "numpy.ndarray"]

gen :: Int -> Int -> (SerialAST, Int)
gen depth s0 =
  let (k, s1) = pick (if depth <= 0 then 12 else 18) s0
  in case k of
    0 -> (SerialPrim (fv "Bool") PBool, s1)
    1 -> (SerialPrim (fv "Int") PInt, s1)
    2 -> (SerialPrim (fv "Real") PReal, s1)
    3 -> (SerialPrim (fv "F32") PF32, s1)
    4 -> (SerialPrim (fv "Str") PStr, s1)
    5 -> (SerialPrim (fv "U8") PU8, s1)
    6 -> (SerialPrim (fv "I64") PI64, s1)
    7 -> (SerialNull (fv "Unit"), s1)
    8 -> (SerialPrim (fv "UInt") PUInt, s1)
    9 | depth <= 0 -> (SerialIFile (fv "IFile") (SerialList Nothing (fv "List") Nothing (SerialPrim (fv "Int") PInt)), s1)
      | otherwise -> let (e, s2) = gen (depth - 1) s1 in (SerialIFile (fv "IFile") e, s2)
    10 -> let (n, s2) = pick (length keys) s1 in (SerialEnum (fv "E") [] (take (n + 1) keys), s2)
    11 -> (SerialPrim (fv "I16") PI16, s1)
    12 -> let (h, s2) = pick (length hints) s1
              (d, s3) = pick 3 s2
              (e, s4) = gen (depth - 1) s3
              dim = [Nothing, Just (NatLitK 4), Just NatVoidK] !! d
          in (SerialList Nothing (hints !! h) dim e, s4)
    13 -> let (n, s2) = pick 4 s1
              (es, s3) = gens (n + 1) s2
          in (SerialTuple Nothing (fv "Tuple") es, s3)
    14 -> let (n, s2) = pick (length keys) s1
              (es, s3) = gens (n + 1) s2
          in (SerialObject Nothing NamRecord (fv "R") [] (zip (map Key keys) es), s3)
    15 -> let (e, s2) = gen (depth - 1) s1 in (SerialOptional (fv "?") e, s2)
    16 -> let (n, s2) = pick 3 s1
              (es, s3) = gens n s2
          in (SerialVariant Nothing (fv "V") [] False [("A", es), ("Ctor\252", [])], s3)
    _ -> let (h, s2) = pick (length hints) s1 in (SerialPrim (hints !! h) PF64, s2)
  where
    gens 0 s = ([], s)
    gens n s = let (e, s') = gen (depth - 1) s
                   (es, s'') = gens (n - 1 :: Int) s'
               in (e : es, s'')
