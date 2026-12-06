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

schemaHintTests :: TestTree
schemaHintTests = testGroup "wire schema"
  [ wireShapeTests
  , keyTests
  , corpusTest
  , traversalTests
  ]

fv :: T.Text -> FVar
fv g = FV (TV g) (CV "")

hinted :: T.Text -> T.Text -> FVar
hinted g c = FV (TV g) (CV c)

concrete :: SerialAST -> T.Text
concrete = render . serialAstToSchema

general :: SerialAST -> T.Text
general = render . serialAstToGeneralSchema

tree :: T.Text -> SerialAST
tree name =
  SerialObject NamRecord (fv name) []
    [ (Key "kids", SerialList (fv "List") Nothing (SerialRec (fv name) []))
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
    stored = SerialList (fv "List") Nothing a
    packer = TypePacker (VarF (fv "P")) (VarF (fv "Q")) (Idx 0 src) (Idx 1 src)
    src = Source (SrcName "f") (makeLang "py" "py") Nothing (EV "f") Nothing [] [] False False False
    everyConstructor =
      [ ("pack", SerialPack (fv "P") (packer, a), [a])
      , ("list", SerialList (fv "List") Nothing a, [a])
      , ("tuple", SerialTuple (fv "Tuple3") [a, b, c], [a, b, c])
      , ("record", SerialObject NamRecord (fv "R") [] [(Key "x", a), (Key "y", b)], [a, b])
      , ("table", SerialObject NamTable (fv "Table") [] [(Key "x", a)], [a])
      , ("optional", SerialOptional (fv "?") b, [b])
      , ("variant", SerialVariant (fv "V") [] False [("A", [a, b]), ("B", []), ("C", [c])], [a, b, c])
      , ("closure", SerialClosure [a, b] c, [a, b, c])
      , ("prim", a, [])
      , ("ifile", SerialIFile (fv "IFile") stored, [])
      , ("ostream", SerialOStream (fv "OStream") stored, [])
      , ("istream", SerialIStream (fv "IStream") stored, [])
      , ("null", leaf, [])
      , ("rec", SerialRec (fv "R") [], [])
      , ("enum", SerialEnum (fv "E") [] ["X"], [])
      , ("unknown", SerialUnknown (fv "U"), [])
      ]

wireShapeTests :: TestTree
wireShapeTests = testGroup "wireShape"
  [ testCase "a hinted list of reals" $
      wireShape (SerialList (hinted "Vec" "std::vector<$1>") Nothing (SerialPrim (hinted "Q" "units::q<double>") PReal))
        @?= WList (WScalar (WFloat 8))
  , testCase "an optional declared list" $
      wireShape (SerialOptional (fv "?") (SerialList (fv "List") (Just (NatLitK 3)) (SerialPrim (fv "Str") PStr)))
        @?= WOptional (WList WStr)
  , testCase "a recursive record" $
      wireShape (tree "Tree") @?= WCompound
  , testCase "an enum" $
      wireShape (SerialEnum (fv "Ton") [] ["Hell", "Dunkel"]) @?= WEnum
  , testCase "a table" $
      wireShape (SerialObject NamTable (fv "Table") [] [(Key "x", SerialPrim (fv "Int") PInt)]) @?= WTable
  , testCase "fixed width excludes Int and Null" $
      map isFixedWidthShape [WScalar WBool, WScalar (WUInt 1), WScalar WBigInt, WScalar WNull, WStr]
        @?= [True, True, False, False, False]
  ]

keyTests :: TestTree
keyTests = testGroup "keys"
  [ testCase "a key's length prefix counts UTF-8 bytes" $
      general (SerialObject NamRecord (fv "U") [] [(Key "gr\252n", SerialPrim (fv "Int") PInt)])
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
  , SerialList (hinted "Map" "std::map<$1,$2>") Nothing
      (SerialTuple (fv "Tuple2") [SerialPrim (fv "Str") PStr, SerialPrim (fv "Int") PInt])
  , SerialOptional (hinted "Opt" "std::optional<$1>") (SerialPrim (hinted "Q" "units::q<double>") PReal)
  , SerialList (fv "List") (Just (NatLitK 0)) (SerialPrim (fv "I8") PI8)
  , SerialList (fv "List") (Just NatVoidK) (SerialPrim (fv "U8") PU8)
  , SerialEnum (fv "Ton") [] ["Hell", "Mittelgro\223", "\26085\26412"]
  , SerialVariant (fv "Shape") [] False
      [ ("Circle", [SerialPrim (fv "Real") PReal])
      , ("Rect\937", [SerialPrim (fv "Real") PReal, SerialPrim (fv "Real") PReal])
      , ("Empty", []) ]
  , SerialObject NamTable (fv "Table") [] []
  , SerialObject NamTable (fv "Table") [] [(Key "gr\252n", SerialPrim (fv "Int") PInt), (Key "b", SerialPrim (fv "Str") PStr)]
  , SerialTuple (fv "Tuple3")
      [ SerialIFile (fv "IFile") (SerialList (fv "List") Nothing (SerialPrim (fv "Real") PReal))
      , SerialOStream (fv "OStream") (SerialList (fv "List") Nothing (SerialPrim (fv "Int") PInt))
      , SerialIStream (fv "IStream") (SerialList (fv "List") Nothing (tree "Tree")) ]
  , SerialIFile (fv "IFile") (SerialList (fv "List") Nothing
      (SerialIFile (fv "IFile") (SerialObject NamRecord (fv "Gr\252n") [] [(Key "\26085", SerialPrim (fv "Str") PStr)])))
  , SerialObject NamRecord (fv "Wide") [] [(Key (T.pack ("k" <> show i)), SerialPrim (fv "Bool") PBool) | i <- [1 .. 70 :: Int]]
  , SerialObject NamRecord (fv "Long") [] [(Key (T.replicate 100 "\252"), SerialNull (fv "Unit"))]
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
    9 | depth <= 0 -> (SerialIFile (fv "IFile") (SerialList (fv "List") Nothing (SerialPrim (fv "Int") PInt)), s1)
      | otherwise -> let (e, s2) = gen (depth - 1) s1 in (SerialIFile (fv "IFile") e, s2)
    10 -> let (n, s2) = pick (length keys) s1 in (SerialEnum (fv "E") [] (take (n + 1) keys), s2)
    11 -> (SerialPrim (fv "I16") PI16, s1)
    12 -> let (h, s2) = pick (length hints) s1
              (d, s3) = pick 3 s2
              (e, s4) = gen (depth - 1) s3
              dim = [Nothing, Just (NatLitK 4), Just NatVoidK] !! d
          in (SerialList (hints !! h) dim e, s4)
    13 -> let (n, s2) = pick 4 s1
              (es, s3) = gens (n + 1) s2
          in (SerialTuple (fv "Tuple") es, s3)
    14 -> let (n, s2) = pick (length keys) s1
              (es, s3) = gens (n + 1) s2
          in (SerialObject NamRecord (fv "R") [] (zip (map Key keys) es), s3)
    15 -> let (e, s2) = gen (depth - 1) s1 in (SerialOptional (fv "?") e, s2)
    16 -> let (n, s2) = pick 3 s1
              (es, s3) = gens n s2
          in (SerialVariant (fv "V") [] False [("A", es), ("Ctor\252", [])], s3)
    _ -> let (h, s2) = pick (length hints) s1 in (SerialPrim (hints !! h) PF64, s2)
  where
    gens 0 s = ([], s)
    gens n s = let (e, s') = gen (depth - 1) s
                   (es, s'') = gens (n - 1 :: Int) s'
               in (e : es, s'')
