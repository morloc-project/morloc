{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : SinksTests
Description : The sink each position hands a read's value to
-}
module SinksTests (sinksTests) where

import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), rnodeChildren)
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Sinks
import Morloc.Language (makeLang)

sinksTests :: TestTree
sinksTests =
  testGroup
    "sinks"
    [ testCase "an element and an arm keep; a test reads" $
        sinksOf SRead (TupleN fv [rd 1, ifN ty (rd 2) (rd 3) (rd 4)]) @?= ["SKeep", "SRead", "SKeep", "SKeep"]
    , testCase "a let's value is kept and its body is at the let's sink" $ do
        sinksOf SRead (NativeLetBN 9 (Bind LetCopy) (rd 1) (rd 2)) @?= ["SKeep", "SRead"]
        sinksOf SGive (NativeLetBN 9 (Bind LetCopy) (rd 1) (rd 2)) @?= ["SKeep", "SGive"]
    , testCase "a manifold call keeps only the positions its by-value form takes" $
        sinksOf SRead (AppExeN ty (RecCallP 2 Nothing) (map (NativeArgExpr . rd) [1, 2, 3])) @?= ["SRead", "SKeep", "SRead"]
    , testCase "a sourced call and a closure call give; an operator and a partial application read" $ do
        sinksOf SRead (AppExeN ty (SrcCallP (Written 0) (src False)) [NativeArgExpr (rd 1)]) @?= ["SGive"]
        sinksOf SRead (AppExeN ty (SrcCallP (Written 0) (src True)) (map (NativeArgExpr . rd) [1, 2])) @?= ["SRead", "SRead"]
        sinksOf SRead (AppExeN ty (LocalCallP 7) [NativeArgExpr (rd 1)]) @?= ["SGive"]
        sinksOf SRead (AppExeN ty (PapplyP 7) [NativeArgExpr (rd 1)]) @?= ["SRead"]
    , testCase "a member's operator may take its operands" $
        map T.unpack (sinksWith caps {scOperandGiven = const True} SRead (AppExeN ty (SrcCallP (Written 0) (src True)) [NativeArgExpr (rd 1)])) @?= ["SGive"]
    , testCase "a projection's subject keeps (OWN-5); a tag test reads (OWN-4)" $ do
        sinksOf SRead (IntrinsicN ty IntrCtorField NoSlot [rd 1, StrN fv "A", IntN fv 0]) @?= ["SKeep"]
        sinksOf SRead (IntrinsicN ty IntrTagTest NoSlot [rd 1]) @?= ["SRead"]
    , testCase "a loop's starts, next values and lets keep; its guard reads" $
        sinksOf SRead (LoopNS ty SlotsUnset [(1, rd 2)] (LoopIf (rd 3) (LoopContinue [(1, rd 4)]) (LoopBase (rd 5)))) @?= ["SKeep", "SRead", "SKeep", "SKeep"]
    , testCase "a setter keeps its receiver and its new values" $
        sinksOf SRead (PatN ty (PatSet (SelectorKey ("x", SelectorEnd) []) (NativeArgExpr (rd 1)) (pure (NativeArgExpr (rd 2))))) @?= ["SKeep", "SKeep"]
    , testCase "a context argument's sink is its build's" $ do
        contextSinks caps (built (ManifoldFull [Arg 10 (R ty), Arg 11 (R ty)])) @?= [SRead, SKeep]
        contextSinks caps (built (ManifoldPart [Arg 10 (R ty)] [Arg 12 ty])) @?= [SCapture]
        contextSinks caps {scCaptureHolds = const False} (built (ManifoldPart [Arg 10 (R ty)] [Arg 12 ty])) @?= [SRead]
    ]
  where
    sinksOf s e = map T.unpack (sinksWith caps s e)

-- | Manifold 2's by-value form takes position 1; closures hold their
-- captures; operators read.
caps :: SinkCaps
caps = SinkCaps takes (const True) (const False)
  where
    takes 2 FormByValue = Set.singleton 1
    takes _ _ = Set.empty

-- | The sink of each read, in the order the reads appear.
sinksWith :: SinkCaps -> Sink -> NativeExpr -> [T.Text]
sinksWith c s e = collect (RN (mapReadsAt c tag id s e))
  where
    tag k _ = StrN fv (T.pack (show k))
    collect n = here n <> concatMap collect (rnodeChildren n)
    here n = case n of
      RN (StrN _ t) | "S" `T.isPrefixOf` t -> [t]
      _ -> []

built :: ManifoldForm (Or TypeS TypeF) TypeF -> NativeManifold
built form = NativeManifoldM 2 (makeLang "cpp" "cpp") ModesUnset form (rd 10)

rd :: Int -> NativeExpr
rd i = letVarN ty i LastRead

src :: Bool -> Source
src op = Source (SrcName "f") (makeLang "cpp" "cpp") Nothing (EV "f") Nothing [] [] False op False

ty :: TypeF
ty = VarF fv

fv :: FVar
fv = FV (TV "a") (CV "a")
