{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Grammars.Translator.PseudoCode
Description : Pseudocode renderer for diagnostic output of manifold trees
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Renders 'SerialManifold' and 'NativeManifold' trees as human-readable
pseudocode for debugging and diagnostic dumps. Not a real translator --
produces no executable output.
-}
module Morloc.CodeGenerator.Grammars.Translator.PseudoCode
  ( pseudocodeNativeManifold
  , pseudocodeSerialManifold
  , pseudocodeSerialArg
  , pseudocodeNativeArg
  , pseudocodeSerialExpr
  , pseudocodeNativeExpr
  ) where

import Data.Foldable (toList)
import Morloc.Data.Zip (zipWithSame)
import qualified Control.Monad.Identity as MI
import Morloc.CodeGenerator.Grammars.Common
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.Data.Doc

prettyFoldManifold ::
  (Monad m) => FoldWithManifoldM m PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs
prettyFoldManifold =
  FoldWithManifoldM
    { opFoldWithSerialManifoldM = makeSerialManifold
    , opFoldWithNativeManifoldM = makeNativeManifold
    , opFoldWithSerialExprM = makeSerialExpr
    , opFoldWithNativeExprM = makeNativeExpr
    , opFoldWithSerialArgM = makeSerialArg
    , opFoldWithNativeArgM = makeNativeArg
    }
  where
    makeSerialManifold :: (Monad m) => SerialManifold -> SerialManifold_ PoolDocs -> m PoolDocs
    makeSerialManifold _ (SerialManifold_ m _ form headForm x) =
      return $ pseudoManifold (makeFunction "SerialManifold") makeLambda m form (Just headForm) x

    makeNativeManifold :: (Monad m) => NativeManifold -> NativeManifold_ PoolDocs -> m PoolDocs
    makeNativeManifold _ (NativeManifold_ m _ _ form x) =
      return $ pseudoManifold (makeFunction "NativeManifold") makeLambda m form Nothing x

    makeSerialExpr ::
      (Monad m) => SerialExpr -> SerialExpr_ PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs -> m PoolDocs
    makeSerialExpr _ (ManS_ m) = return m
    makeSerialExpr _ (AppPoolS_ t (PoolCall mid (Socket _ socketFile) remote _) args) = return $ mergePoolDocs makePoolCall args
      where
        makePoolCall xs' = case remote of
          ForeignCall ->
            parens (pretty t) <+> "__foreign_call__"
              <> tupled [dquotes socketFile, dquotes (pretty mid), list xs']
          (RemoteCall _) -> "REMOTE_CALL"
    makeSerialExpr _ (AppRecS_ _ mid es) = return $ mergePoolDocs ((<>) (manNamer mid) . tupled) es
    makeSerialExpr _ (AppForeignRecS_ _ mid (Socket _ socketFile) es) = return $ mergePoolDocs makeForeignRecCall es
      where
        makeForeignRecCall xs' =
          "__foreign_rec_call__" <> tupled [dquotes socketFile, dquotes (pretty mid), list xs']
    makeSerialExpr _ (CacheBodyS_ _ _ lbl mid _ body) =
      return $ (setPoolExpr ("__cache<" <> pretty lbl <> ":" <> pretty mid <> ">" <> parens (poolExpr body)) body)
    makeSerialExpr _ (DebugWrapS_ _ mid _ body) =
      return $ (setPoolExpr ("__debug<" <> pretty mid <> ">" <> parens (poolExpr body)) body)
    makeSerialExpr _ (ReturnS_ x) = return $ (setPoolExpr ("ReturnS(" <> poolExpr x <> ")") x)
    makeSerialExpr _ (SerialLetS_ i e1 e2) = return $ makeLet letNamerS "SerialLetS" i e1 e2
    makeSerialExpr _ (NativeLetS_ i _ e1 e2) = return $ makeLet letNamerN "NativeLetS" i e1 e2
    makeSerialExpr _ (LetVarS_ _ i) = return $ defaultValue {poolExpr = letNamerS i}
    makeSerialExpr _ (BndVarS_ _ i) = return $ defaultValue {poolExpr = bndNamerS i}
    makeSerialExpr _ (SerializeS_ _ e) = return $ (setPoolExpr ("SerializeS" <> parens (poolExpr e)) e)
    makeSerialExpr _ (LoopS_ _ ids body) =
      return $ mergePoolDocs
        (const ("loop" <> list (map pretty ids) <+> braces (prettyLB body)))
        (loopBodyLeaves body)
      where
        prettyLB (LoopIf g t e) =
          "if" <+> poolExpr g <+> braces (prettyLB t) <+> "else" <+> braces (prettyLB e)
        prettyLB (LoopNLet i ne b) = "n" <> pretty i <+> "=" <+> poolExpr ne <> ";" <+> prettyLB b
        prettyLB (LoopSLet i se b) = "s" <> pretty i <+> "=" <+> poolExpr se <> ";" <+> prettyLB b
        prettyLB (LoopBase se) = "return" <+> poolExpr se
        prettyLB (LoopContinue nes) = "__continue__" <> list (map (poolExpr . snd) nes)

    makeNativeExpr ::
      (Monad m) => NativeExpr -> NativeExpr_ PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs -> m PoolDocs
    makeNativeExpr _ (AppExeN_ _ (SrcCallP _ src) xs) =
      return $ mergePoolDocs ((<>) (pretty $ srcName src) . tupled) xs
    makeNativeExpr _ (PatN_ _ app) =
      return $ mergePoolDocs ((<>) (pretty (patAppPattern app)) . tupled) (toList app)
    makeNativeExpr _ (AppExeN_ _ (LocalCallP idx) xs) =
      return $ mergePoolDocs ((<>) (letNamerN idx) . tupled) xs
    makeNativeExpr _ (AppExeN_ _ (PapplyP idx) xs) =
      return $ mergePoolDocs ((<>) ("papply" <> letNamerN idx) . tupled) xs
    makeNativeExpr _ (AppExeN_ _ (RecCallP mid _) xs) =
      return $ mergePoolDocs ((<>) (manNamer mid) . tupled) xs
    makeNativeExpr _ (ManN_ call) = return call
    makeNativeExpr _ (ReturnN_ x) =
      return $ (setPoolExpr ("ReturnN(" <> poolExpr x <> ")") x)
    makeNativeExpr _ (SerialLetN_ i x1 x2) = return $ makeLet letNamerS "SerialLetN" i x1 x2
    makeNativeExpr _ (NativeLetN_ i _ x1 x2) = return $ makeLet letNamerN "NativeLetN" i x1 x2
    makeNativeExpr _ (LetVarN_ _ i _ _) = return $ defaultValue {poolExpr = letNamerN i}
    makeNativeExpr _ (BndVarN_ _ i _ _) = return $ defaultValue {poolExpr = bndNamerN i}
    makeNativeExpr _ (DeserializeN_ _ _ e) = return $ (setPoolExpr ("DeserializeN" <> parens (poolExpr e)) e)
    makeNativeExpr _ (WireToNativeN_ _ _ intr _ es) =
      return $ (mergePoolDocs (const "") es) {poolExpr = "WireToNativeN" <> parens (pretty (intrinsicName intr) <> tupled (map poolExpr es))}
    makeNativeExpr _ (NativeToWireN_ _ _ e) = return $ (setPoolExpr ("NativeToWireN" <> parens (poolExpr e)) e)
    makeNativeExpr _ (ExeN_ _ (SrcCallP _ src)) = return $ defaultValue {poolExpr = pretty (srcName src)}
    makeNativeExpr _ (ExeN_ _ (LocalCallP idx)) = return $ defaultValue {poolExpr = letNamerN idx}
    makeNativeExpr _ (ExeN_ _ (PapplyP idx)) = return $ defaultValue {poolExpr = letNamerN idx}
    makeNativeExpr _ (ExeN_ _ (RecCallP mid _)) = return $ defaultValue {poolExpr = manNamer mid}
    makeNativeExpr _ (ListN_ _ _ xs) = return $ mergePoolDocs list xs
    makeNativeExpr _ (TupleN_ _ xs) = return $ mergePoolDocs tupled xs
    makeNativeExpr _ (RecordN_ _ _ _ rs) =
      return $ mergePoolDocs pyDict (map snd rs)
      where
        pyDict es' =
          let entries' = zipWithSame (\k v -> pretty k <> "=" <> v) (map fst rs) es'
           in "dict" <> tupled entries'
    makeNativeExpr _ (LogN_ _ v) = return $ defaultValue {poolExpr = if v then "True" else "False"}
    makeNativeExpr _ (RealN_ _ v) = return $ defaultValue {poolExpr = viaShow v}
    makeNativeExpr _ (IntN_ _ v) = return $ defaultValue {poolExpr = viaShow v}
    makeNativeExpr _ (StrN_ _ v) = return $ defaultValue {poolExpr = dquotes $ pretty v}
    makeNativeExpr _ (EnumN_ _ n _) = return $ defaultValue {poolExpr = pretty n}
    makeNativeExpr _ (VariantN_ _ n _ xs) =
      return $ defaultValue {poolExpr = pretty n <> tupled (map poolExpr xs)}
    makeNativeExpr _ (NullN_ _) = return $ defaultValue {poolExpr = "None"}
    makeNativeExpr _ _ = return $ defaultValue {poolExpr = "<unhandled>"}

    makeSerialArg :: (Monad m) => SerialArg -> SerialArg_ PoolDocs PoolDocs -> m PoolDocs
    makeSerialArg _ (SerialArgManifold_ x) = return x
    makeSerialArg _ (SerialArgExpr_ x) = return x

    makeNativeArg :: (Monad m) => NativeArg -> NativeArg_ PoolDocs PoolDocs -> m PoolDocs
    makeNativeArg _ (NativeArgManifold_ x) = return x
    makeNativeArg _ (NativeArgExpr_ x) = return x

    makeFunction :: MDoc -> MDoc -> [Arg TypeM] -> [MDoc] -> MDoc -> Maybe HeadManifoldForm -> MDoc
    makeFunction manStr mname args priorLines body headForm =
      block 4 def (vsep $ priorLines <> [body])
      where
        makeExt (Just HeadManifoldFormRemoteWorker) = "_remote"
        makeExt _ = ""

        def =
          manStr <+> mname
            <> makeExt headForm
            <> tupled [argName r <+> ":" <+> pretty t | r@(Arg _ t) <- args]
            <> ":"

    makeLambda :: MDoc -> [MDoc] -> [MDoc] -> MDoc
    makeLambda mname contextArgs boundArgs =
      let functionCall = mname <> tupled (contextArgs <> boundArgs)
       in "lambda" <+> tupled boundArgs <> ":" <+> functionCall

    makeLet :: (Int -> MDoc) -> MDoc -> Int -> PoolDocs -> PoolDocs -> PoolDocs
    makeLet letNamer letStr i p1 p2 =
      let rs = poolPriorLines p1 ++ [letStr <+> letNamer i <+> "=" <+> poolExpr p1] ++ poolPriorLines p2
       in PoolDocs
            { poolCompleteManifolds = poolCompleteManifolds p1 <> poolCompleteManifolds p2
            , poolExpr = poolExpr p2
            , poolPriorLines = rs
            , poolPriorExprs = poolPriorExprs p1 <> poolPriorExprs p2
            , poolReturnFlag = poolReturnFlag p1 || poolReturnFlag p2
            , poolLent = Nothing
            , poolThunk = Nothing
            , poolChain = Nothing
            }

    letNamerS :: Int -> MDoc
    letNamerS i = "letSvar_" <> pretty i

    letNamerN :: Int -> MDoc
    letNamerN i = "letNvar_" <> pretty i

    bndNamerS :: Int -> MDoc
    bndNamerS i = "bndSvar" <> pretty i

    bndNamerN :: Int -> MDoc
    bndNamerN i = "bndNvar" <> pretty i

    argName :: Arg TypeM -> MDoc
    argName (Arg i (Native _)) = bndNamerN i
    argName (Arg i _) = bndNamerS i

pseudoManifold ::
  (HasTypeM t) =>
  (MDoc -> [Arg TypeM] -> [MDoc] -> MDoc -> Maybe HeadManifoldForm -> MDoc) ->
  (MDoc -> [MDoc] -> [MDoc] -> MDoc) ->
  Int ->
  ManifoldForm (Or TypeS TypeF) t ->
  Maybe HeadManifoldForm ->
  PoolDocs ->
  PoolDocs
pseudoManifold makeFunc makeLam m form headForm bodyPool =
  let PoolDocs completeManifolds body priorLines priorExprs _ _ _ _ = bodyPool
      args = typeMofForm form
      mname = manNamer m
      newManifold = makeFunc mname args priorLines body headForm
      call = case form of
        (ManifoldPass _) -> mname
        (ManifoldFull rs) -> mname <> tupled (map (argNamer "") (typeMofRs rs))
        (ManifoldPart rs vs) ->
          makeLam
            mname
            (map (argNamer "") (typeMofRs rs))
            [(argNamer "") (Arg i (typeMof t)) | Arg i t <- vs]
   in PoolDocs
        { poolCompleteManifolds = newManifold : completeManifolds
        , poolExpr = call
        , poolPriorLines = []
        , poolPriorExprs = priorExprs
        , poolReturnFlag = False
        , poolLent = Nothing
        , poolThunk = Nothing
        , poolChain = Nothing
        }

prettyThing :: (p -> MI.Identity PoolDocs) -> p -> Doc ()
prettyThing f a =
  let e = MI.runIdentity $ f a
   in vsep . punctuate line $ poolPriorExprs e <> poolCompleteManifolds e

pseudocodeNativeManifold :: NativeManifold -> MDoc
pseudocodeNativeManifold = prettyThing (foldWithNativeManifoldM prettyFoldManifold)

pseudocodeSerialManifold :: SerialManifold -> MDoc
pseudocodeSerialManifold = prettyThing (foldWithSerialManifoldM prettyFoldManifold)

pseudocodeSerialArg :: SerialArg -> MDoc
pseudocodeSerialArg = prettyThing (foldWithSerialArgM prettyFoldManifold)

pseudocodeNativeArg :: NativeArg -> MDoc
pseudocodeNativeArg = prettyThing (foldWithNativeArgM prettyFoldManifold)

pseudocodeSerialExpr :: SerialExpr -> MDoc
pseudocodeSerialExpr = prettyThing (foldWithSerialExprM prettyFoldManifold)

pseudocodeNativeExpr :: NativeExpr -> MDoc
pseudocodeNativeExpr = prettyThing (foldWithNativeExprM prettyFoldManifold)
