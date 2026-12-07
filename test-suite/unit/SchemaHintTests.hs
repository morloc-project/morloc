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
import Test.Tasty.QuickCheck (testProperty)
import qualified Test.QuickCheck as QC

import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Serial
import qualified Morloc.CodeGenerator.Pools.CAbi.Members.CppPrinter as CP
import Morloc.CodeGenerator.SchemaText (SchemaGraph (..), SchemaNode (..), canonicalSchemaText, encodeKey, maxSchemaDepth)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.ByteString.Char8 as BC
import Morloc.CodeGenerator.Grammars.Common (serialObjectsOfAST)
import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim (Defaultable (..))
import Morloc.Namespace.State (Config (..))
import qualified System.Directory as SD
import Control.Exception (finally)
import Data.Maybe (listToMaybe)
import Data.Char (isDigit)

schemaHintTests :: TestTree
schemaHintTests = testGroup "wire schema"
  [ wireShapeTests
  , keyTests
  , corpusTest
  , canonicalTests
  , traversalTests
  , recursionTests
  , extractionTests
  , suspensionTests
  , builderTests
  , cppLiteralTests
  ]

-- | Schema texts are printed into C++ pools as string literals; a hint or key
-- holding a quote, backslash or control character must read back unchanged.
cppLiteralTests :: TestTree
cppLiteralTests = testGroup "C++ schema literals"
  [ testCase "a text with quotes, backslashes and control characters reads back" $
      mapM_ (\t -> cDecode (CP.cppEscapeString t) @?= Just t)
        ["m11\"i4", "<a\\b>i4", "<std::array<char, '\"'>>s", "m11\ni4", "\t\0\DEL1", "<\x3b1>i4", "plain"]
  , testProperty "every text reads back" $ \s -> cDecode (CP.cppEscapeString (T.pack s)) == Just (T.pack s)
  ]
  where
    cDecode :: T.Text -> Maybe T.Text
    cDecode = fmap T.pack . go . T.unpack
      where
        go [] = Just []
        go ('"' : _) = Nothing
        go ('\n' : _) = Nothing
        go ('\\' : '\\' : r) = ('\\' :) <$> go r
        go ('\\' : '"' : r) = ('"' :) <$> go r
        go ('\\' : a : b : c : r)
          | all (`elem` ['0' .. '7']) [a, b, c] = (toEnum (read ['0', 'o', a, b, c]) :) <$> go r
        go ('\\' : _) = Nothing
        go (c : r)
          | fromEnum c < 32 || c == '\DEL' = Nothing
          | otherwise = (c :) <$> go r

-- | The schema builder is total, and its texts are canonical: each reads
-- back, through the runtime's grammar, as the graph it was printed from.
builderTests :: TestTree
builderTests = testGroup "wire schema builder"
  [ testProperty "a built text reads back as itself, with hints and without" $
      QC.forAll (genTree [] 0) $ \ast -> case wireSchemaOf ast of
        Left e -> QC.counterexample (show e) False
        Right ws ->
          let back keep t = parseSchemaGraph keep t >>= either (Left . T.unpack) (Right . fst) . canonicalSchemaText
           in QC.counterexample (T.unpack (wsConcrete ws) <> " / " <> T.unpack (wsGeneral ws)) $
                QC.conjoin
                  [ back True (wsConcrete ws) QC.=== Right (wsConcrete ws)
                  , back False (wsConcrete ws) QC.=== Right (wsGeneral ws)
                  , back True (wsGeneral ws) QC.=== Right (wsGeneral ws)
                  , QC.counterexample "the runtime refuses the hinted text" (runtimeReads (wsConcrete ws) QC.=== Right ())
                  , QC.counterexample "the runtime refuses the hint-free text" (runtimeReads (wsGeneral ws) QC.=== Right ())
                  ]
  , testCase "an unbound reference is a compiler bug at the type's source" $
      case wireSchema 7 (SerialList Nothing (fv "List") Nothing (SerialRef (RecId 3) (fv "T") [])) of
        Left (Fault (Just (AtNode 7)) _) -> return ()
        other -> assertFailure (show other)
  , testCase "an unbound reference with no source is a compiler bug" $
      case wireSchemaOf (SerialRef (RecId 3) (fv "T") []) of
        Left (Fault Nothing _) -> return ()
        other -> assertFailure (show other)
  , testCase "the checked parts include each handle's stored form and its parts" $ do
      let row = SerialObject Nothing NamRecord (fv "Row") [] [(Key "x", SerialList Nothing (fv "List") Nothing (SerialPrim (fv "Int") PInt))]
          stored = SerialList Nothing (fv "List") Nothing row
          parts = wireParts [SerialTuple Nothing (fv "Tuple") [SerialIStream (fv "IStream") stored]]
      assertBool "the stored form is checked" (Set.member stored parts)
      assertBool "a part of the stored form is checked" (Set.member row parts)
  , testCase "a type checked in one language is checked again in another" $ do
      let deep = iterate (SerialList Nothing (fv "List") Nothing) (SerialPrim (fv "Int") PInt) !! (maxSchemaDepth + 1)
          shallow = SerialPrim (fv "Int") PInt
          t = VarF (fv "T")
      again <- inMorloc "memo-same" (checkWireSchemasOnce ("py", Right t) 0 shallow >> checkWireSchemasOnce ("py", Right t) 0 deep)
      assertBool "a second check of one language's type is skipped" (either (const False) (const True) again)
      other <- inMorloc "memo-other" (checkWireSchemasOnce ("py", Right t) 0 shallow >> checkWireSchemasOnce ("cpp", Right t) 0 deep)
      case other of
        Left (Rejected (AtNode 0) _) -> return ()
        _ -> assertFailure "another language's check of the type was skipped"

      case wireSchema 7 (iterate (SerialList Nothing (fv "List") Nothing) (SerialPrim (fv "Int") PInt) !! (maxSchemaDepth + 1)) of
        Left (Rejected (AtNode 7) _) -> return ()
        other -> assertFailure (show other)
  , testCase "a hint too deep is refused, though the hint-free text reads" $
      case wireSchema 7 (iterate (SerialList Nothing (hinted "Vec" "vec") Nothing) (SerialPrim (fv "Int") PInt) !! maxSchemaDepth) of
        Left (Rejected (AtNode 7) _) -> return ()
        other -> assertFailure (show other)
  ]

-- | Whether the runtime's parser reads a text.
accepted :: T.Text -> Bool
accepted = either (const False) (const True) . runtimeReads

-- | A closed tree of finite values: a reference names a binder on its path,
-- with a list, optional or variant arm between them.
genTree :: [(RecId, Bool)] -> Int -> QC.Gen SerialAST
genTree scope d = QC.oneof (leaves <> (if d >= 6 then [] else nodes))
  where
    var g = QC.elements [fv g, hinted g "c", hinted g "d"]
    leaves =
      [ flip SerialPrim <$> QC.elements [PInt, PStr, PBool, PU8, PF64] <*> var "P"
      , SerialNull <$> var "Null"
      ]
        <> [(\r -> SerialRef r (fv "R") []) <$> QC.elements refs | let refs = [r | (r, True) <- scope], not (null refs)]
    binder = QC.elements [Nothing, Just (RecId d)]
    within b = maybe scope (\r -> (r, False) : scope) b
    guarded = map (\(r, _) -> (r, True))
    inline b = genTree (within b) (d + 1)
    behind b = genTree (guarded (within b)) (d + 1)
    nodes =
      [ do b <- binder; SerialList b <$> var "List" <*> pure Nothing <*> behind b
      , do b <- binder; n <- QC.choose (1, 3); SerialTuple b <$> var "Tuple" <*> QC.vectorOf n (inline b)
      , do
          b <- binder
          n <- QC.choose (1, 3)
          SerialObject b NamRecord <$> var "Rec" <*> pure [] <*> mapM (\k -> (,) (Key k) <$> inline b) (take n ["x", "yy", "z"])
      , SerialOptional <$> var "Opt" <*> genTree (guarded scope) (d + 1)
      , do
          b <- binder
          n <- QC.choose (1, 2)
          arms <- mapM (\a -> (,) a <$> (QC.choose (0, 2) >>= \k -> QC.vectorOf k (behind b))) (take n ["A", "Bb"])
          v <- var "Data"
          return (SerialVariant b v [] False arms)
      , SerialClosure <$> QC.vectorOf 1 (genTree [] (d + 1)) <*> genTree [] (d + 1)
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
    sigText c = case c of
      SerialClosure ins out -> concatMap (T.unpack . general) (out : ins)
      _ -> ""

-- | The nexus form of a general type, built in an empty program whose
-- paths lie in a fresh directory, removed afterwards.
nexusSchema :: String -> Type -> IO (Either String T.Text)
nexusSchema tag t = either (Left . show) (Right . general) <$> inMorloc tag (generalTypeToSerialAST 0 t)

-- | Run in an empty program whose paths lie in a fresh directory, removed
-- afterwards.
inMorloc :: String -> MorlocMonad a -> IO (Either MorlocError a)
inMorloc tag x = do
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
  ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue x
    `finally` SD.removePathForcibly dir
  return r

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
      general (tree "Tree") @?= "&11m24kidsa^111vj"
  , testCase "a binder nothing refers to declares nothing" $
      general (obj (Just r0) "R" [("x", int)]) @?= "m11xj"
  , testCase "a nested instance of a name declares apart from the outer" $
      general (obj (Just r0) "T" [("a", obj (Just r1) "T" [("b", ref r0 "T"), ("c", ref r1 "T")])])
        @?= "&11m11a&12m21b^111c^12"
  , testCase "an enclosing node of the same name that binds nothing is not declared" $
      general (obj Nothing "T" [("a", obj (Just r1) "T" [("b", ref r1 "T")])])
        @?= "m11a&11m11b^11"
  , testCase "a reference names its binder, not the nearest node of its name" $
      general (obj (Just r0) "T" [("a", obj Nothing "T" [("b", ref r0 "T")])])
        @?= "&11m11am11b^11"
  , testCase "a reference names its binder by number" $
      general (SerialList (Just r0) (fv "Pat") Nothing (ref r0 "Other")) @?= "&11a^11"
  , testCase "one type built at two depths is one tree" $
      let inner d = obj (Just (RecId d)) "T" [("k", SerialList Nothing (fv "List") Nothing (ref (RecId d) "T"))]
          outer = canonicalRecIds (obj (Just r0) "G" [("t", inner 1), ("g", SerialOptional (fv "?") (ref r0 "G"))])
       in case outer of
            SerialObject _ _ _ _ ((_, t) : _) -> t @?= canonicalRecIds (inner 0)
            _ -> assertFailure "not a record"
  , testCase "a field taken out from under its binder is closed under it" $
      let v = SerialVariant (Just r0) (fv "N") [] False [("L", []), ("B", [int, ref r0 "N"])]
       in map general (serialChildren (closedLayer v)) @?= ["j", "&11v21L01B2j^11"]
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
concrete = either (error . show) wsConcrete . wireSchemaOf

general :: SerialAST -> T.Text
general = either (error . show) wsGeneral . wireSchemaOf

-- | The deepest level the runtime's parse of a tree's text reaches, with
-- every node read with the given hint.
textDepth :: T.Text -> SerialAST -> Either T.Text Int
textDepth h ast = snd <$> (schemaGraph (const h) ast >>= canonicalSchemaText)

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
  , testCase "the closure tuple is the text its tree builds" $
      concrete closureTuple @?= closureWireSchema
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

-- | The shared corpus of schema texts and their canonical texts (FMT-12),
-- also read by the canonical_tests of morloc-runtime-types/src/schema.rs.
canonicalCorpusPath :: FilePath
canonicalCorpusPath = "runtime/morloc-runtime-types/tests/schema-canonical.tsv"

canonicalTests :: TestTree
canonicalTests = testGroup "canonical schema text"
  [ testCase "every corpus text prints as its canonical text" $ do
      (rows, _) <- readCanonicalCorpus
      assertBool "corpus is empty" (length rows > 40)
      mapM_ check rows
  , testCase "the corpus texts the runtime refuses are refused, the others read" $ do
      (rows, refused) <- readCanonicalCorpus
      assertBool "corpus refuses too few texts" (length refused > 5)
      mapM_ (\(i, _, _) -> assertBool (T.unpack i <> " is refused") (accepted i)) rows
      mapM_ (\i -> assertBool (T.unpack i <> " is read") (not (accepted i))) refused
  , testCase "a binder is printed only where a reference names it" $
      general (obj (Just r0) "R" [("x", int)]) @?= "m11xj"
  , testCase "an unrolled cycle prints once" $
      general (SerialList Nothing (fv "List") Nothing (SerialList (Just r0) (fv "Pat") Nothing (SerialList Nothing (fv "List") Nothing (SerialRef r0 (fv "Pat") []))))
        @?= "&11a^11"
  , testCase "a closure is the tuple it crosses as, and merges with an equal tuple" $
      general
        ( obj (Just r0) "T"
            [ ("f", SerialTuple Nothing (fv "Tuple") [SerialPrim (fv "Str") PStr, int, u8s])
            , ("next", SerialOptional (fv "?") (obj (Just (RecId 1)) "U"
                [ ("f", SerialClosure [int] int)
                , ("next", SerialOptional (fv "?") (SerialRef r0 (fv "T") [])) ])) ] )
        @?= "&11m21ft3sjaau14next?^11"
  , testCase "a schema nested as deep as the runtime reads is accepted" $
      textDepth "" (lists maxSchemaDepth int) @?= Right maxSchemaDepth
  , testCase "a binder opens a level, as the runtime parses it" $
      textDepth "" (iterate (SerialOptional (fv "Opt")) (SerialList (Just r0) (fv "L") Nothing (SerialRef r0 (fv "L") [])) !! (maxSchemaDepth - 1))
        @?= Right (maxSchemaDepth + 1)
  , testCase "a hint opens a level, as the runtime parses it" $
      textDepth "h" (lists maxSchemaDepth int) @?= Right (2 * maxSchemaDepth + 1)
  , testCase "a record keeps its own hint under a packer's" $
      concrete (SerialPack (hinted "Map" "dict") (packer, tree' (hinted "Tree" "Tree")))
        @?= "&11<Tree>m24kidsa^111vj"
  , testCase "a packer's hint reaches only the list it packs" $
      concrete (SerialPack (hinted "Kids" "numpy.ndarray") (packer, SerialList Nothing (fv "List") Nothing (tree' (hinted "Tree" "dict"))))
        @?= "<numpy.ndarray>a&11<dict>m24kidsa^111vj"
  ]
  where
    r0 = RecId 0
    int = SerialPrim (fv "Int") PInt
    u8s = SerialList Nothing (fv "List") Nothing (SerialList Nothing (fv "List") Nothing (SerialPrim (fv "U8") PU8))
    lists n x = iterate (SerialList Nothing (fv "List") Nothing) x !! n
    obj b n fs = SerialObject b NamRecord (fv n) [] [(Key k, x) | (k, x) <- fs]
    tree' v =
      SerialObject (Just r0) NamRecord v []
        [ (Key "kids", SerialList Nothing (fv "List") Nothing (SerialRef r0 v []))
        , (Key "v", int) ]
    packer = TypePacker (VarF (fv "P")) (VarF (fv "Q")) (Idx 0 src) (Idx 1 src)
    src = Source (SrcName "f") (makeLang "py" "py") Nothing (EV "f") Nothing [] [] False False False
    check (input, can, gen) = do
      withHints <- either (assertFailure . ((T.unpack input <> ": ") <>)) return (parseSchemaGraph True input)
      noHints <- either (assertFailure . ((T.unpack input <> ": ") <>)) return (parseSchemaGraph False input)
      assertEqual (T.unpack input) (Right can) (fst <$> canonicalSchemaText withHints)
      assertEqual (T.unpack input <> " without hints") (Right gen) (fst <$> canonicalSchemaText noHints)

-- | The accepted rows, and the texts of the refused ones.
readCanonicalCorpus :: IO ([(T.Text, T.Text, T.Text)], [T.Text])
readCanonicalCorpus = do
  bytes <- BS.readFile canonicalCorpusPath
  let rows = [T.splitOn "\t" l | l <- T.lines (TE.decodeUtf8 bytes), not (T.null l), not ("#" `T.isPrefixOf` l)]
  parsed <- mapM row rows
  return ([r | Left r <- parsed], [i | Right i <- parsed])
  where
    row [i, "refuse", "refuse"] = return (Right i)
    row [i, c, g]
      | c /= "refuse" && g /= "refuse" = let c' = same i c in return (Left (i, c', same c' g))
    row r = assertFailure ("malformed corpus row: " <> show r)
    same prev x = if x == "=" then prev else x

-- | Whether the runtime's parser (parse_schema in schema.rs) reads a schema
-- text: its grammar, its scopes, and its depth, which counts every node,
-- binder, hint and handle storage as written, referenced or not (FMT-13).
runtimeReads :: T.Text -> Either String ()
runtimeReads input = do
  rest <- node [] [] 0 (TE.encodeUtf8 input)
  unless' (BS.null rest) ("trailing text " <> show rest)
  where
    unless' c e = if c then Right () else Left e

    -- scope: the enclosing declarations; inline: those whose node reaches
    -- here through record and tuple fields alone.
    node :: [BS.ByteString] -> [BS.ByteString] -> Int -> BS.ByteString -> Either String BS.ByteString
    node scope inline depth bs = do
      (c, r) <- maybe (Left "unexpected end") Right (BC.uncons bs)
      unless' (depth <= maxSchemaDepth) ("nests past " <> show maxSchemaDepth)
      let down = node scope [] (depth + 1)
          fields n inl r0 = foldlM (\r' _ -> do (_, r1) <- key r'; node scope inl (depth + 1) r1) r0 [1 .. n]
      case c of
        '<' -> hint r >>= node scope inline (depth + 1)
        '&' -> do
          (n, r1) <- key r
          unless' (BC.take 1 (skipHints r1) /= "^") "a declaration of only a back-reference"
          node (n : scope) (n : filter (/= n) inline) (depth + 1) r1
        '^' -> do
          (n, r1) <- key r
          unless' (n `elem` scope) ("undeclared " <> show n)
          unless' (n `notElem` inline) ("holds itself inline: " <> show n)
          return r1
        _ | c `elem` ("zbsj" :: String) -> return r
        _ | c `elem` ("iu" :: String) -> width "1248" r
        'f' -> width "48" r
        'a' -> case BC.uncons r of
          Just (':', r1) -> do
            let (ds, r2) = BC.span isDigit r1
            unless' (not (BS.null ds)) "expected a decimal dimension"
            down r2
          _ -> down r
        '?' -> down r
        't' -> do
          (n, r1) <- count r
          foldlM (\r' _ -> node scope inline (depth + 1) r') r1 [1 .. n]
        'm' -> do
          (n, r1) <- count r
          fields n inline r1
        'T' -> case BC.uncons r of
          Just (':', r1) -> do
            (n, r2) <- count r1
            fields n [] r2
          _ -> return r
        'e' -> do
          (n, r1) <- count r
          unless' (n <= 256) "more than 256 constructors"
          foldlM (\r' _ -> snd <$> key r') r1 [1 .. n]
        'v' -> do
          (n, r1) <- count r
          unless' (n <= 256) "more than 256 arms"
          foldlM (\r' _ -> do
                    (_, r2) <- key r'
                    (arity, r3) <- count r2
                    foldlM (\r'' _ -> down r'') r3 [1 .. arity]) r1 [1 .. n]
        _ | c `elem` ("FOI" :: String) -> do
          (stored, r1) <- key r
          rest <- node [] [] (depth + 1) stored
          unless' (BS.null rest) "trailing text in a handle's stored schema"
          return r1
        _ -> Left ("unknown schema code " <> show c)

    width ok r = case BC.uncons r of
      Just (w, r1) | w `elem` (ok :: String) -> Right r1
      _ -> Left "invalid width"

    skipHints r
      | BC.take 1 r == "<", Right r1 <- hint (BS.drop 1 r) = skipHints r1
      | otherwise = r

    hint = go (1 :: Int)
      where
        go d r = case BC.uncons r of
          Nothing -> Left "unclosed hint"
          Just ('<', r1) -> go (d + 1) r1
          Just ('>', r1) -> if d == 1 then Right r1 else go (d - 1) r1
          Just (_, r1) -> go d r1

    key r = do
      (n, r1) <- count r
      unless' (BS.length r1 >= n) "a key extends past the end"
      let (k, r2) = BS.splitAt n r1
      either (const (Left "a key is not UTF-8")) (const (Right (k, r2))) (TE.decodeUtf8' k)

    count r = case BC.uncons r of
      Just ('=', r1) -> do
        (lo, r2) <- digitAt r1
        (hi, r3) <- count r2
        return (lo + 64 * hi, r3)
      _ -> digitAt r
    digitAt r = case BC.uncons r of
      Just (c, r1)
        | isDigit c -> Right (fromEnum c - fromEnum '0', r1)
        | c >= 'a' && c <= 'z' -> Right (fromEnum c - fromEnum 'a' + 10, r1)
        | c >= 'A' && c <= 'Z' -> Right (fromEnum c - fromEnum 'A' + 36, r1)
        | c == '+' -> Right (62, r1)
        | c == '/' -> Right (63, r1)
      _ -> Left "expected a count digit"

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
