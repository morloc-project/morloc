{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Grammars.Translator.PseudoCode
Description : Pseudocode rendering of pool manifolds, for dumps and debug logs
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Renders 'SerialManifold' trees as readable pseudocode: one function per
manifold, one statement per line, variables named as the generated code names
them (DUMP-7). 'PseudoAst' names each IR constructor instead. Produces no
executable output.
-}
module Morloc.CodeGenerator.Grammars.Translator.PseudoCode
  ( PseudoStyle (..)
  , PoolCounts (..)
  , pseudocodeSerialManifold
  , pseudocodeManifolds
  , typeFDoc
  , flatTuple
  , flatList
  , flatRecord
  ) where

import Control.Monad.State.Strict (State, modify', runState)
import Data.Foldable (toList)
import qualified Data.Map as Map
import Morloc.CodeGenerator.Grammars.Common
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc
import Morloc.Data.Zip (zipWithSame)
import qualified Morloc.Data.Text as MT

-- | Readable statements, or the IR constructor behind each one.
data PseudoStyle = PseudoClean | PseudoAst
  deriving (Eq, Show)

-- | Data conversions in the rendered manifolds.
data PoolCounts = PoolCounts
  { countSerialize :: !Int
  , countDeserialize :: !Int
  , countForeignCalls :: !Int
  }
  deriving (Eq, Show)

instance Semigroup PoolCounts where
  PoolCounts a b c <> PoolCounts a' b' c' = PoolCounts (a + a') (b + b') (c + c')

instance Monoid PoolCounts where
  mempty = PoolCounts 0 0 0

type Render = State PoolCounts

-- | One manifold in the readable style, for debug logs.
pseudocodeSerialManifold :: SerialManifold -> MDoc
pseudocodeSerialManifold m = fst (pseudocodeManifolds PseudoClean Map.empty [m])

-- | Render manifolds, each top-level manifold followed by the manifolds
-- nested in it, with the conversions they hold. A manifold id in @names@ is
-- written with that name after it.
pseudocodeManifolds :: PseudoStyle -> Map.Map Int MT.Text -> [SerialManifold] -> (MDoc, PoolCounts)
pseudocodeManifolds style names ms =
  let (docs, counts) = runState (mapM (foldWithSerialManifoldM (renderFold style names)) ms) mempty
   in (vsep (concatMap poolCompleteManifolds docs), counts)

-- | Lists that stay on one line however long it is: a dump is read line
-- by line, and its layout must not depend on a page width.
flatTuple, flatList, flatRecord :: [MDoc] -> MDoc
flatTuple xs = "(" <> hcat (punctuate ", " xs) <> ")"
flatList xs = "[" <> hcat (punctuate ", " xs) <> "]"
flatRecord xs = "{" <> hcat (punctuate ", " xs) <> "}"

-- | A general type, as morloc writes it.
typeFDoc :: TypeF -> MDoc
typeFDoc = go True
  where
    go _ (UnkF (FV v _)) = pretty v
    go _ (VarF (FV v _)) = pretty v
    go _ (AppF (VarF (FV (TV "List") _)) [TyA t]) = "[" <> go True t <> "]"
    go _ (AppF (VarF (FV (TV n) _)) ts)
      | MT.isPrefixOf "Tuple" n = flatTuple (map arg ts)
    go _ (OptionalF t) = "?" <> go False t
    go _ (NamF _ (FV v _) [] _) = pretty v
    go _ (RecF (FV v _) []) = pretty v
    go _ (EnumF (FV v _) [] _) = pretty v
    go _ (VariantF (FV v _) [] _) = pretty v
    go False t = parens (go True t)
    go _ (FunF ts t) = hsep (punctuate " ->" (map (go False) ts <> [go True t]))
    go _ (AppF t ts) = hsep (go False t : map argF ts)
    go _ (NamF _ (FV v _) ps _) = hsep (pretty v : map argF ps)
    go _ (RecF (FV v _) ps) = hsep (pretty v : map argF ps)
    go _ (EnumF (FV v _) ps _) = hsep (pretty v : map argF ps)
    go _ (VariantF (FV v _) ps _) = hsep (pretty v : map argF ps)

    arg (TyA t) = go True t
    arg (KiA k) = pretty k
    argF (TyA t) = go False t
    argF (KiA k) = pretty k

typeMDoc :: TypeM -> MDoc
typeMDoc Passthrough = "Passthrough"
typeMDoc (Serial t) = "Serial" <+> typeFDoc t
typeMDoc (Native t) = typeFDoc t
typeMDoc (Function ts t) = parens (hsep (punctuate " ->" (map typeMDoc (ts <> [t]))))

renderFold ::
  PseudoStyle ->
  Map.Map Int MT.Text ->
  FoldWithManifoldM Render PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs
renderFold style names =
  FoldWithManifoldM
    { opFoldWithSerialManifoldM = \_ (SerialManifold_ m _ form headForm x) ->
        return $ manifold "SerialManifold" m form (Just headForm) x
    , opFoldWithNativeManifoldM = \_ (NativeManifold_ m _ _ form x) ->
        return $ manifold "NativeManifold" m form Nothing x
    , opFoldWithSerialExprM = const serialExpr
    , opFoldWithNativeExprM = const nativeExpr
    , opFoldWithSerialArgM = \_ a -> return $ case a of
        SerialArgManifold_ x -> x
        SerialArgExpr_ x -> x
    , opFoldWithNativeArgM = \_ a -> return $ case a of
        NativeArgManifold_ x -> x
        NativeArgExpr_ x -> x
    }
  where
    ast = style == PseudoAst

    -- the IR constructor wrapping its operands, or the readable form
    pick :: MDoc -> [MDoc] -> MDoc -> MDoc
    pick ctor xs clean
      | not ast = clean
      | null xs = ctor
      | otherwise = ctor <> flatTuple xs

    -- a call's head: the constructor named before it in the tree form
    tag :: MDoc -> MDoc -> MDoc
    tag ctor x = if ast then ctor <+> x else x

    value :: MDoc -> PoolDocs
    value x = defaultValue {poolExpr = x}

    wrap :: MDoc -> (MDoc -> MDoc) -> PoolDocs -> PoolDocs
    wrap ctor clean d = setPoolExpr (pick ctor [poolExpr d] (clean (poolExpr d))) d

    -- an expression that runs in its own scope (a branch, a thunk, a loop
    -- arm): its statements stay inside it
    scoped :: PoolDocs -> MDoc
    scoped d = case poolPriorLines d of
      [] -> poolExpr d
      ls -> "{" <> nest 2 (hardline <> vsep (ls <> [poolExpr d])) <> hardline <> "}"

    -- a construct whose operand runs in its own scope
    scopedIn :: MDoc -> (MDoc -> MDoc) -> PoolDocs -> PoolDocs
    scopedIn ctor clean d =
      d {poolExpr = pick ctor [scoped d] (clean (scoped d)), poolPriorLines = [], poolLent = Nothing, poolThunk = Nothing}

    call :: MDoc -> [PoolDocs] -> PoolDocs
    call f = mergePoolDocs ((f <>) . flatTuple)

    count :: PoolCounts -> Render ()
    count c = modify' (<> c)

    sVar, nVar :: Int -> MDoc
    sVar = svarNamer ""
    nVar = nvarNamer ""

    letLine :: MDoc -> MDoc -> PoolDocs -> PoolDocs -> PoolDocs
    letLine ctor name p1 p2 =
      let bind = (if ast then ctor <> " " else "") <> name <+> "=" <+> poolExpr p1
       in p2
            { poolCompleteManifolds = poolCompleteManifolds p1 <> poolCompleteManifolds p2
            , poolPriorLines = poolPriorLines p1 <> [bind] <> poolPriorLines p2
            , poolPriorExprs = poolPriorExprs p1 <> poolPriorExprs p2
            }

    ret :: MDoc -> PoolDocs -> PoolDocs
    ret ctor d = setPoolExpr (pick ctor [poolExpr d] ("return" <+> poolExpr d)) d

    serialExpr :: SerialExpr_ PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs -> Render PoolDocs
    serialExpr e = case e of
      ManS_ m -> return m
      AppPoolS_ _ (PoolCall mid (Socket lang _) remote _) args -> do
        count mempty {countForeignCalls = 1}
        let how = case remote of
              ForeignCall -> "call"
              RemoteCall _ -> "remote"
        return $ call (tag "AppPoolS" (how <+> pretty lang <+> manNamer mid)) args
      AppRecS_ _ mid es -> return $ call (tag "AppRecS" (manNamer mid)) es
      AppForeignRecS_ _ mid (Socket lang _) es -> do
        count mempty {countForeignCalls = 1}
        return $ call (tag "AppForeignRecS" ("call" <+> pretty lang <+> manNamer mid)) es
      CacheBodyS_ _ _ lbl mid _ body ->
        return $ scopedIn "CacheBodyS" (\x -> "cache" <+> pretty lbl <+> manNamer mid <+> x) body
      DebugWrapS_ _ mid _ body -> return $ scopedIn "DebugWrapS" (\x -> "debug" <+> manNamer mid <+> x) body
      ReturnS_ x -> return $ ret "ReturnS" x
      SerialLetS_ i e1 e2 -> return $ letLine "SerialLetS" (sVar i) e1 e2
      NativeLetS_ i _ e1 e2 -> return $ letLine "NativeLetS" (nVar i) e1 e2
      LetVarS_ _ i -> return $ value (sVar i)
      BndVarS_ _ i -> return $ value (sVar i)
      SerializeS_ _ x -> do
        count mempty {countSerialize = 1}
        return $ wrap "SerializeS" (\y -> "serialize" <> parens y) x
      LoopS_ _ ids body -> return $ loop "LoopS" [sVar i | i <- ids] [] body

    nativeExpr :: NativeExpr_ PoolDocs PoolDocs PoolDocs PoolDocs PoolDocs -> Render PoolDocs
    nativeExpr e = case e of
      AppExeN_ _ exe xs -> return $ call (tag "AppExeN" (exeName exe)) xs
      PatN_ _ app -> return $ call (tag "PatN" (pretty (patAppPattern app))) (toList app)
      ManN_ m -> return m
      ReturnN_ x -> return $ ret "ReturnN" x
      SerialLetN_ i x1 x2 -> return $ letLine "SerialLetN" (sVar i) x1 x2
      NativeLetN_ i _ x1 x2 -> return $ letLine "NativeLetN" (nVar i) x1 x2
      LetVarN_ _ i _ _ -> return $ value (nVar i)
      BndVarN_ _ i _ _ -> return $ value (nVar i)
      DeserializeN_ _ _ x -> do
        count mempty {countDeserialize = 1}
        return $ wrap "DeserializeN" (\y -> "deserialize" <> parens y) x
      ExeN_ _ exe -> return $ value (tag "ExeN" (exeName exe))
      ListN_ _ _ xs -> return $ mergePoolDocs (\ds -> pick "ListN" ds (flatList ds)) xs
      TupleN_ _ xs -> return $ mergePoolDocs (\ds -> pick "TupleN" ds (flatTuple ds)) xs
      RecordN_ _ _ _ rs ->
        return $
          mergePoolDocs
            (\ds -> let fields = zipWithSame (\k v -> pretty k <+> "=" <+> v) (map fst rs) ds
                     in pick "RecordN" fields (flatRecord fields))
            (map snd rs)
      LogN_ _ v -> return $ value (pick "LogN" [lit] lit) where lit = if v then "True" else "False"
      RealN_ _ v -> return $ value (pick "RealN" [lit] lit) where lit = pretty (showRealLit v)
      IntN_ _ v -> return $ value (pick "IntN" [lit] lit) where lit = pretty v
      StrN_ _ v -> return $ value (pick "StrN" [lit] lit) where lit = dquotes (pretty v)
      EnumN_ _ n _ -> return $ value (pick "EnumN" [pretty n] (pretty n))
      VariantN_ _ n _ xs -> return $ mergePoolDocs (\ds -> pick "VariantN" (pretty n : ds) (pretty n <> flatTuple ds)) xs
      NullN_ _ -> return $ value (pick "NullN" [] "Null")
      DoBlockN_ _ x -> return $ scopedIn "DoBlockN" (\y -> "thunk" <+> y) x
      EvalN_ _ x -> return $ wrap "EvalN" (\y -> "eval" <> parens y) x
      DebugWrapN_ _ mid _ body -> return $ scopedIn "DebugWrapN" (\x -> "debug" <+> manNamer mid <+> x) body
      CoerceN_ _ _ x -> return $ wrap "CoerceN" (\y -> "coerce" <> parens y) x
      IfN_ _ _ c t f ->
        let branches = [scoped t, scoped f]
         in return $
              (mergePoolDocs (const "") [c, t, f])
                { poolExpr = pick "IfN" (poolExpr c : branches) ("if" <+> poolExpr c <+> "then" <+> scoped t <+> "else" <+> scoped f)
                , poolPriorLines = poolPriorLines c
                }
      IntrinsicN_ _ intr _ xs ->
        return $ call (tag "IntrinsicN" ("@" <> pretty (intrinsicName intr))) xs
      MapOptionalN_ _ _ src x ->
        return $ wrap "MapOptionalN" (\y -> "mapOptional" <> flatTuple [pretty (srcName src), y]) x
      WireToNativeN_ _ _ intr _ xs ->
        return $ call (tag "WireToNativeN" ("wireToNative @" <> pretty (intrinsicName intr))) xs
      NativeToWireN_ _ _ x -> return $ wrap "NativeToWireN" (\y -> "nativeToWire" <> parens y) x
      LoopN_ _ _ initial body ->
        return $
          (loop "LoopN" [nVar i | (i, _) <- initial] (map snd initial) body)
            { poolPriorLines =
                concatMap (poolPriorLines . snd) initial
                  <> [nVar i <+> "=" <+> poolExpr d | (i, d) <- initial]
            }

    exeName :: ExecutableExpressionPool -> MDoc
    exeName (SrcCallP _ src) = pretty (srcName src)
    exeName (LocalCallP i) = nVar i
    exeName (PapplyP i) = "papply" <+> nVar i
    exeName (RecCallP mid _) = manNamer mid

    loop :: MDoc -> [MDoc] -> [PoolDocs] -> LoopBody PoolDocs PoolDocs PoolDocs -> PoolDocs
    loop ctor slots initial body =
      (mergePoolDocs (const "") (initial <> loopBodyLeaves body))
        { poolExpr = pick ctor slots ("loop" <+> flatList slots) <+> braced (loopDoc body)
        , poolPriorLines = []
        }

    braced :: [MDoc] -> MDoc
    braced ls = "{" <> nest 2 (hardline <> vsep ls) <> hardline <> "}"

    -- each leaf's statements run where the leaf is reached
    loopDoc :: LoopBody PoolDocs PoolDocs PoolDocs -> [MDoc]
    loopDoc (LoopIf g t f) =
      poolPriorLines g <> ["if" <+> poolExpr g <+> "then" <+> braced (loopDoc t) <+> "else" <+> braced (loopDoc f)]
    loopDoc (LoopNLetB i _ ne b) = poolPriorLines ne <> [nVar i <+> "=" <+> poolExpr ne] <> loopDoc b
    loopDoc (LoopSLet i se b) = poolPriorLines se <> [sVar i <+> "=" <+> poolExpr se] <> loopDoc b
    loopDoc (LoopBase se) = poolPriorLines se <> ["break with" <+> poolExpr se]
    loopDoc (LoopContinue nes) =
      concatMap (poolPriorLines . snd) nes <> ["continue with" <+> flatList [nVar i <+> "=" <+> poolExpr d | (i, d) <- nes]]

    manifold ::
      (HasTypeM t) =>
      MDoc ->
      Int ->
      ManifoldForm (Or TypeS TypeF) t ->
      Maybe HeadManifoldForm ->
      PoolDocs ->
      PoolDocs
    manifold ctor m form headForm body =
      let args = typeMofForm form
          remote = if headForm == Just HeadManifoldFormRemoteWorker then "_remote" else ""
          name = maybe "" (\n -> " " <> pretty n) (Map.lookup m names)
          header =
            (if ast then ctor <> " " else "")
              <> manNamer m <> remote <> name
              <+> flatTuple [argNamer "" a <> ":" <+> typeMDoc t | a@(Arg _ t) <- args]
          statements = poolPriorLines body <> [poolExpr body]
          defined = vsep [header, indent 2 (vsep statements)]
          useAt = case form of
            ManifoldPass _ -> manNamer m
            ManifoldFull rs -> manNamer m <> flatTuple (map (argNamer "") (typeMofRs rs))
            ManifoldPart rs vs ->
              let bound = [argNamer "" (Arg i (typeMof t)) | Arg i t <- vs]
               in "\\" <> hsep bound <+> "->" <+> manNamer m <> flatTuple (map (argNamer "") (typeMofRs rs) <> bound)
       in PoolDocs
            { poolCompleteManifolds = defined : poolCompleteManifolds body
            , poolExpr = useAt
            , poolPriorLines = []
            , poolPriorExprs = poolPriorExprs body
            , poolReturnFlag = False
            , poolLent = Nothing
            , poolThunk = Nothing
            , poolChain = Nothing
            }
