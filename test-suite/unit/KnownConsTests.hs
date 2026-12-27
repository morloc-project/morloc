{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : KnownConsTests
Description : OWN-11 reads of a let-bound constructor or list literal
-}
module KnownConsTests (knownConsTests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import qualified Morloc.BaseTypes as BT
import qualified Morloc.Monad as MM
import Morloc.CodeGenerator.LambdaEval (foldKnownCons)
import Morloc.CodeGenerator.Namespace
import Morloc.Language (makeLang)
import qualified System.Directory as SD

type Tree = AnnoS (Indexed Type) One (Indexed Lang)

py, cpp :: Lang
py = makeLang "py" "py"
cpp = makeLang "cpp" "cpp"

intT :: Type
intT = VarT (TV "Int")

node :: Lang -> ExprS (Indexed Type) One (Indexed Lang) -> Tree
node l = AnnoS (Idx 1 intT) (Idx 1 l)

int :: Integer -> Tree
int = node py . IntS 64

ref :: String -> Tree
ref = node py . LetBndS . EV . T.pack

call :: String -> [Tree] -> Tree
call f = node py . AppS (node py (BndS (EV (T.pack f))))

letIn :: String -> Tree -> Tree -> Tree
letIn v a = node py . LetS (EV (T.pack v)) a

lenTestIn :: Lang -> Tree -> Integer -> Tree
lenTestIn l s n = node l (IntrinsicS IntrListLenTest [s, int n])

elemAt :: Tree -> Integer -> Tree
elemAt s i = node py (IntrinsicS IntrListElem [s, int i])

ifThen :: Tree -> Tree -> Tree -> Tree
ifThen c a = node py . IfS c a

lst :: Tree
lst = node py (LstS [call "f" [int 1], call "f" [int 2]])

render :: Tree -> String
render (AnnoS _ _ e) = case e of
  IntS _ i -> show i
  LogS b -> show b
  BndS (EV v) -> T.unpack v
  LetBndS (EV v) -> T.unpack v
  AppS f xs -> "(" <> unwords (map render (f : xs)) <> ")"
  LstS xs -> "[" <> unwords (map render xs) <> "]"
  ConS _ n _ xs -> "(" <> unwords (T.unpack n : map render xs) <> ")"
  LetS (EV v) a b -> "(let " <> T.unpack v <> " " <> render a <> " " <> render b <> ")"
  IfS c a b -> "(if " <> unwords (map render [c, a, b]) <> ")"
  IntrinsicS i xs -> "(" <> unwords (show i : map render xs) <> ")"
  StrS s -> show s
  LamS vs b -> "(\\" <> unwords [T.unpack v | EV v <- vs] <> " " <> render b <> ")"
  ExeS _ -> "src"
  PatS _ _ _ (PatGet sel _ r) -> "{" <> intercalate "," (map (concatMap (either show T.unpack)) (ungroup sel)) <> "}" <> render r
  _ -> "?"

fold :: Tree -> IO String
fold t = do
  home <- SD.getHomeDirectory
  let cfg =
        Config
          { configHome = home <> "/.local/share/morloc"
          , configState = home <> "/.local/share/morloc"
          , configLibrary = home <> "/.local/share/src/morloc"
          , configTmpDir = home <> "/.morloc/tmp"
          , configBuildConfig = home <> "/.morloc/.build-config.yaml"
          , configLangOverrides = mempty
          }
  ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue (MM.setCounter 1000 >> foldKnownCons t)
  either (assertFailure . show) (return . render) r

unchanged :: Tree -> Assertion
unchanged t = fold t >>= (@?= render t)

knownConsTests :: TestTree
knownConsTests =
  testGroup
    "OWN-11 reads of a known literal"
    [ testCase "spec-own-11-2" $ do
        out <- fold (letIn "xs" lst (ifThen (lenTestIn py (ref "xs") 2) (elemAt (ref "xs") 0) (int 0)))
        assertBool out ("(f 1)" `isInfixOf` out)
        assertBool out (not ("(f 2)" `isInfixOf` out))
        assertBool out (not ("xs" `isInfixOf` out))
        assertBool out (not ("IntrList" `isInfixOf` out))
    , testCase "a length the literal does not have takes the other arm and computes no element" $
        fold (letIn "xs" lst (ifThen (lenTestIn py (ref "xs") 3) (elemAt (ref "xs") 0) (int 0))) >>= (@?= "0")
    , testCase "an element read twice is computed once" $ do
        out <- fold (letIn "xs" lst (call "add" [elemAt (ref "xs") 0, elemAt (ref "xs") 0]))
        length (filter (== "(f") (words out)) @?= 1
        assertBool out (not ("(f 2)" `isInfixOf` out))
    , testCase "a list read otherwise is left whole" $
        unchanged (letIn "xs" lst (call "g" [elemAt (ref "xs") 0, ref "xs"]))
    , testCase "a multi-arm match folds once the other lengths are pruned" $ do
        let one = node py (LstS [call "f" [int 1]])
        out <- fold
          (letIn "xs" one
            (ifThen (lenTestIn py (ref "xs") 1) (elemAt (ref "xs") 0)
              (ifThen (lenTestIn py (ref "xs") 2) (elemAt (ref "xs") 1) (int 0))))
        assertBool out ("(f 1)" `isInfixOf` out)
        assertBool out (not ("xs" `isInfixOf` out))
        assertBool out (not ("IntrList" `isInfixOf` out))
    , testCase "an index past the literal's end is left to fail as before" $ do
        out <- fold (letIn "xs" lst (elemAt (ref "xs") 5))
        assertBool out ("(IntrListElem xs 5)" `isInfixOf` out)
        assertBool out ("(f 1)" `isInfixOf` out)
        assertBool out ("(f 2)" `isInfixOf` out)
    , testCase "a length test in another language is not answered" $
        unchanged (letIn "xs" lst (ifThen (lenTestIn cpp (ref "xs") 2) (int 1) (int 0)))
    , testCase "a constructor field nothing reads is still computed" $ do
        let p = node py (ConS (TV "P") "P" 0 [call "f" [int 1], call "f" [int 2]])
        out <- fold (letIn "p" p (node py (IntrinsicS IntrCtorField [ref "p", node py (StrS "P"), int 0])))
        assertBool out ("(f 2)" `isInfixOf` out)
    , testCase "a getter of several fields read by field is a getter each" $ do
        out <- fold (letIn "p" (pairOf (ref "v")) (src [at 0 (ref "p"), at 1 (ref "p")]))
        assertBool out (not ("{a,b}" `isInfixOf` out))
        assertBool out ("{a}v" `isInfixOf` out && "{b}v" `isInfixOf` out)
    , testCase "a field of the getter nothing reads is not read" $ do
        out <- fold (letIn "p" (pairOf (ref "v")) (src [at 1 (ref "p")]))
        assertBool out ("{b}v" `isInfixOf` out && not ("{a}" `isInfixOf` out))
    , testCase "what the getter reads is computed once" $ do
        out <- fold (letIn "p" (pairOf (call "f" [int 1])) (src [at 0 (ref "p"), at 1 (ref "p")]))
        length (filter (== "(f") (words out)) @?= 1
        assertBool out (not ("{a,b}" `isInfixOf` out))
    , testCase "a getter whose tuple or field is kept is left whole" $ do
        unchanged (letIn "p" (pairOf (ref "v")) (src [at 0 (ref "p"), ref "p"]))
        unchanged (letIn "p" (pairOf (ref "v")) (node py (LstS [at 0 (ref "p"), at 1 (ref "p")])))
        unchanged (letIn "p" (pairOf (ref "v")) (node py (LamS [EV "x"] (src [at 0 (ref "p")]))))
    ]
  where
    pairT = AppT (VarT (BT.tuple 2)) [TyA intT, TyA intT]
    typed t (AnnoS (Idx i _) c e) = AnnoS (Idx i t) c e
    get t sel r = typed t (node py (PatS (Idx 1 (FunT [t] t)) (Idx 1 py) noPatEvidence (PatGet sel [] r)))
    pairOf = get pairT (SelectorKey ("a", SelectorEnd) [("b", SelectorEnd)])
    at i = get intT (SelectorIdx (i, SelectorEnd) [])
    src = node py . AppS (node py (ExeS (SrcCall (Idx 1 (Source (SrcName "g") py Nothing (EV "g") Nothing [] [] False False False)))))
