{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Serialize
Description : Insert pack\/unpack operations at cross-language call boundaries
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Walks the segmented manifold tree and inserts serialization\/deserialization
calls wherever data crosses a language boundary (interprocess communication).
Uses 'Serial.makeSerialAST' to determine the packing strategy for each type.
The result is the 'SerialManifold' tree consumed by the translators.
-}
module Morloc.CodeGenerator.Serialize
  ( serialize
  , headsById
  , Conversion (..)
  , IsSerializable (..)
  , placeConversion
  , placeLoopConversion
  , readsForm
  ) where

import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Morloc.Data.Zip (indexed, zip3Same, zipExact, zipPrefix, zipSame)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Morloc.BaseTypes as BT
import Morloc.CodeGenerator.ValueArgs (argKinds)
import Morloc.CodeGenerator.Infer
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.CodeGenerator.RNode (RNode (..), rnodeChildren, rnodeLet)
import qualified Morloc.CodeGenerator.Serial as Serial
import qualified Morloc.Config as MC
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import Morloc.Intrinsics (DataOperand (..), DataResult (..), intrinsicIsFallible, intrinsicReads, intrinsicWrites, performsEffect)
import qualified Morloc.LangRegistry as LR
import qualified Morloc.Monad as MM
import qualified Data.Set as Set
import qualified Control.Monad as CM
import Morloc.CodeGenerator.Grammars.Common (nativeTrivialVar, renameNE, renameNEWith, renameSE, renameSEWith, serialTrivialVar)

{- | This step is performed after segmentation, so all terms are in the same
language. Here we need to determine where inputs are (de)serialized and the
serialization states of arguments and variables.
-}
serialize :: Map.Map Int [MonoHead] -> MonoHead -> MorlocMonad SerialManifold
serialize heads mh = do
  reg <- MM.gets stateLangRegistry
  serializeHosted reg heads mh

-- | Every segmented head, by its manifold id.
headsById :: [MonoHead] -> Map.Map Int [MonoHead]
headsById hs = Map.fromListWith (++) [(m, [h]) | h@(MonoHead _ m _ _ _) <- hs]

-- After segmentation a 'MonoHead' carries the language its terms were WRITTEN
-- in. For a co-located guest (e.g. Futhark hosted in the C++ pool) that home
-- language has no runtime in the pool: the manifold body executes as
-- host-native code and its values are host-native objects. Serialization must
-- therefore resolve concrete types and packing strategy under the HOST
-- language ('LR.poolOf'), so a host-only 'Packable' (e.g. the C++ Matrix
-- packer) is visible and the value marshals exactly as a native host value
-- would. 'poolOf' is identity for ordinary (self-hosting) languages.
serializeHosted :: LR.LangRegistry -> Map.Map Int [MonoHead] -> MonoHead -> MorlocMonad SerialManifold
serializeHosted reg heads mh = do
  argTypes <- MM.gets stateArgTypes
  langMap <- MM.gets stateManifoldLang
  serializeHosted' reg heads argTypes langMap mh

serializeHosted' ::
  LR.LangRegistry ->
  Map.Map Int [MonoHead] ->
  Map.Map Int (Indexed Type) ->
  Map.Map Int Lang ->
  MonoHead ->
  MorlocMonad SerialManifold
serializeHosted' reg heads argTypes langMap (MonoHead lang0 m0 args0 headForm0 e0) = do
  form0 <- ManifoldFull <$> mapM prepareArg args0

  se1 <- serialExpr m0 e0
  let sm = SerialManifold m0 lang form0 headForm0 se1
  wireSerial lang sm
  where
    lang = LR.poolOf reg lang0
    inferType = inferConcreteType lang
    -- Universal inference has no index of its own -- these are the sites
    -- where the type reached us unindexed -- so errors and `data` arm
    -- resolution are reported against the manifold being serialized.
    inferTypeUniversal = inferConcreteTypeUniversal lang m0
    inferVar = inferConcreteVar lang

    -- A use that forwards an argument as a packet records no type; the
    -- declared type recorded when the argument was minted fills the gap, so
    -- a closure capturing such an argument still knows what it holds.
    typemap = Map.union (makeTypemap m0 e0) (Map.map Right argTypes)

    prepareArg ::
      Arg None ->
      MorlocMonad (Arg (Or TypeS TypeF))
    prepareArg (Arg i _) = case Map.lookup i typemap of
      Nothing -> return $ Arg i (L PassthroughS)
      -- A value this pool cannot hold is relayed as the packet it arrived in.
      (Just (Right t)) -> do
        t' <- inferHeld t
        return $ Arg i (L (case t' of UnkF _ -> PassthroughS; _ -> serialArgType t'))
      (Just (Left t)) -> do
        MM.sayVVV "Warning: using universal inference at prepareArg"
        t' <- inferTypeUniversal t
        return $ Arg i (L (serialArgType t'))
      where
        -- A function-typed argument, a suspension included (a function of
        -- no arguments), has no wire form of its own: it crosses as a
        -- closure and is reflected on the far side, so it routes to the
        -- closure-reflecting 'SerialS' path.
        serialArgType tf = case tf of
          sf@(FunF {}) -> SerialS sf
          sf -> typeSof sf

    -- The type of a value this pool keeps serialized. One it cannot hold is
    -- known here only by its packet ('UnkF', a passthrough); a use that
    -- needs it natively still fails where it infers the native type.
    inferHeld :: Indexed Type -> MorlocMonad TypeF
    inferHeld t@(Idx ti ty) = do
      held <- holds ti ty
      if held then inferType t else return (UnkF (FV (headName ty) (CV "")))
      where
        headName (VarT v) = v
        headName (AppT h _) = headName h
        headName (NamT _ v _ _) = v
        headName _ = TV "passthrough"

    -- A recursion in another pool returns a packet, as any call there does.
    rhsState :: MonoExpr -> SerializationState
    rhsState e = case e of
      MonoApp (MonoExe _ (RecCallP mid _)) _ | recursesAbroad mid -> Serialized
      MonoLet _ _ x -> rhsState x
      MonoReturn x -> rhsState x
      -- its arms are lowered to native values ('nativeIfWith')
      MonoIf {} -> Unserialized
      MonoManifold _ form kind x | not (isClosureForm form), kind /= Preserved -> rhsState x
      _ -> inferState e

    recursesAbroad :: Int -> Bool
    recursesAbroad mid = maybe False (not . LR.coLocated reg lang) (Map.lookup mid langMap)

    -- How a let binds its value: a variable naming a value this pool cannot
    -- hold stays the packet it is.
    letState :: MonoExpr -> MorlocMonad SerializationState
    letState e = case e of
      MonoLetVar t _ -> unlessUnheld t
      MonoBndVar (C t) _ -> unlessUnheld t
      _ -> return (rhsState e)
      where
        unlessUnheld t = maybe Serialized (const (inferState e)) <$> heldSerial t

    -- The type of a serialized variable, or none for a value this pool cannot
    -- hold, which it carries on as the packet it arrived in.
    heldSerial :: Indexed Type -> MorlocMonad (Maybe TypeF)
    heldSerial t = do
      t' <- inferHeld t
      return $ case t' of
        UnkF _ -> Nothing
        _ -> Just t'

    -- Whether this pool can hold a value of a type. A function it cannot
    -- hold (one taking or giving a value it cannot hold) arrived as a closure
    -- from its home pool and is carried on as that packet; it is called
    -- where it can be.
    holds :: Int -> Type -> MorlocMonad Bool
    holds ti ty = do
      compiled <- MM.registeredLang LR.registryIsCompiled lang
      canHoldType compiled lang ti ty

    contextArg ::
      Int ->
      MorlocMonad (Or TypeS TypeF)
    contextArg i = case Map.lookup i typemap of
      -- A value this pool cannot hold is carried as the packet it arrived in.
      -- An interpreted language holds any record as its generic record; a
      -- compiled one only a record declared for it.
      (Just (Right t@(Idx ti ty))) -> do
        held <- holds ti ty
        if held then funcAwareOr <$> inferType t else return (L PassthroughS)
      Nothing -> return $ L PassthroughS
      (Just (Left t)) -> do
        MM.sayVVV "Warning: using universal inference at contextArg"
        funcAwareOr <$> inferTypeUniversal t
      where
        -- A function value (a captured closure) has no wire form, so it is
        -- native-only: advertising a serial side ('LR') would let the caller
        -- serialize the closure -- 'put_value' of a partial fails at runtime.
        -- Non-function context args keep both forms.
        funcAwareOr t' = case t' of
          FunF {} -> R t'
          _       -> LR (typeSof t') t'

    boundArg :: Int -> MorlocMonad TypeF
    boundArg i = case Map.lookup i typemap of
      (Just (Right t)) -> inferType t
      Nothing -> MM.throwCompilerBugAt m0 $ "native argument" <+> pretty i <+> "has no type"
      (Just (Left t)) -> do
        MM.sayVVV "Warning: using universal inference at boundArg"
        inferTypeUniversal t

    serialExpr ::
      Int ->
      MonoExpr ->
      MorlocMonad SerialExpr
    serialExpr currentM orig@(MonoManifold m form kind inner)
      -- 'Preserved' manifolds carry observability hooks (logging etc.) and
      -- must survive into codegen as real function definitions. Route
      -- through 'nativeExpr' (which preserves the structure as
      -- NativeManifold) and serialize the result.
      --
      -- The 'm /= currentM' guard avoids a self-wrap collision at the
      -- export root: 'expressDefault' produces a 'PolyHead m ...
      -- (PolyManifold m ...)' pair for labeled exports, and the outer
      -- 'SerialManifold m' will already carry the log wrap via
      -- 'lcMakeFunction'. Preserving the inner manifold at the same midx
      -- would emit a second function with native signature, colliding
      -- with the export's serial signature.
      | kind == Preserved && m /= currentM = do
          ne <- nativeExpr m orig
          se <- serializeS "preserved manifold" m ne
          -- If the body returns (the standard shape from 'ensurePolyReturn',
          -- possibly under lets), the inner 'ReturnN' lives inside the
          -- NativeManifold function; surface 'ReturnS' here so the
          -- enclosing manifold emits its own 'return' statement.
          return (if endsInReturn inner then ReturnS se else se)
      -- A function-valued manifold (a closure: a 'ManifoldPart'/'ManifoldPass'
      -- with remaining bound parameters) is a first-class VALUE, not a
      -- computation to inline. Stripping it ('serialExpr m inner') would splice
      -- its body and drop its parameters -- corrupting a closure that crosses a
      -- boundary as a serialized RETURN (the mirror of the function-valued
      -- ARGUMENT path at 'serialArgType'). Route it through 'nativeExpr' +
      -- 'serializeS' so its 'typeFof' (a function) serializes as a
      -- 'SerialClosure' (reify), exactly as 'unwrapLetDef' keeps a let-bound
      -- closure whole.
      | isClosureForm form = do
          -- A function value the host created has no identity to send: the
          -- wire form of a closure is the manifold to call back into, and
          -- the host's callable is not one. Refused here, where a closure
          -- is serialized, rather than at run time in each pool.
          hostOrigin <- MM.gets stateHostOriginClosures
          CM.when (Set.member m hostOrigin) $
            MM.throwSourcedError m
              "a function value created by host code cannot cross a pool boundary; apply it in the pool that received it, or have the host return the data it would compute"
          ne <- nativeExpr m orig
          se <- serializeS "closure value" m ne
          return (if endsInReturn inner then ReturnS se else se)
      | otherwise = serialExpr m inner
    serialExpr m (MonoLet i e1 e2) = do
      let (m1, e1') = unwrapLetDef m e1
      state <- letState e1'
      case state of
        Serialized -> SerialLetS i <$> serialExpr m1 e1' <*> serialExpr m e2
        Unserialized -> do
          ne1 <- nativeExpr m1 e1'
          nativeLetS i ne1 <$> serialExpr m e2
    serialExpr _ (MonoLetVar t i) = do
      t' <- inferHeld t
      return $ LetVarS (Just t') i
    serialExpr m (MonoReturn e) = ReturnS <$> serialExpr m e
    serialExpr _ (MonoApp (MonoPoolCall t m docs remoteCall contextArgs) es) = do
      contextArgs' <- mapM (typeArg Serialized . ann) contextArgs
      let poolCall' = PoolCall m docs remoteCall contextArgs'
      es' <- mapM (serialArg m) es
      t' <- inferHeld t
      return $ AppPoolS t' poolCall' es'
    serialExpr m (MonoCacheBody lbl midx args body) =
      lowerCacheBody Serialized m lbl midx args body
    serialExpr m (MonoDebugWrap midx args body) =
      lowerDebugWrap m midx args body
    serialExpr _ (MonoBndVar (A _) i) = return $ BndVarS Nothing i
    serialExpr _ (MonoBndVar (B _) i) =
      case Map.lookup i typemap of
        (Just (Right t)) -> BndVarS <$> heldSerial t <*> pure i
        _ -> return $ BndVarS Nothing i
    serialExpr _ (MonoBndVar (C t) i) = BndVarS <$> heldSerial t <*> pure i
    serialExpr m (MonoIf cond thenE elseE) = do
      ne <- nativeExpr m (MonoIf cond thenE elseE)
      serializeS "serialE MonoIf" m ne
    -- Native-loop lowering. Walk the loop body -- a decision tree of guards
    -- ('MonoIf') and lets over base and continue leaves -- into a 'LoopBody'.
    -- Guards/continue-values/let-RHS are lowered through 'nativeExpr' over the
    -- loop-carried native locals ('ids') so they read their CURRENT (reassigned)
    -- values; a base leaf is serialized from that native value (never the stale
    -- serial param packet). 'addLoopWraps' has gated to a well-formed loop body
    -- (every 'MonoLoopContinue' reachable in a tail position), so a continue in
    -- a value/base position is a compiler bug -- 'nativeExpr' rejects it loud.
    serialExpr m (MonoLoop t ids body) = do
      t' <- inferType t
      LoopS t' ids <$> buildLoopBody m ids (\base -> nativeExpr m base >>= serializeS "loop base" m) body
    serialExpr _ (MonoLoopContinue {}) = error "morloc: MonoLoopContinue reached serialExpr outside MonoLoop extraction"
    serialExpr _ (MonoExe _ _) = error "Cannot represent MonoExe as a SerialExpr"
    serialExpr _ MonoPoolCall {} = error "MonoPoolCall does not map to a SerialExpr"
    serialExpr _ (MonoApp MonoManifold {} _) = error "Illegal?"
    serialExpr m e = do
      ne <- nativeExpr m e
      case ne of
        DeserializeN _ _ se@(AppRecS {}) -> return se
        DeserializeN _ _ se@(AppForeignRecS {}) -> return se
        _ -> serializeS "serialE e" m ne

    -- Walk a loop body -- a decision tree of guards ('MonoIf') and lets over
    -- base and continue leaves -- into a 'LoopBody'. Guards, continue values
    -- and let right-hand sides are lowered through 'nativeExpr' over the
    -- loop-carried native locals ('ids') so they read their current
    -- (reassigned) values; a base leaf is built by @base@ from the current
    -- native value (serialized for a 'LoopS', kept native for a 'LoopN').
    -- 'addLoopWraps' has gated to a well-formed loop body (every
    -- 'MonoLoopContinue' reachable in a tail position), so a continue in a
    -- value/base position is a compiler bug -- 'nativeExpr' rejects it loud.
    buildLoopBody ::
      Int ->
      [Int] ->
      (MonoExpr -> MorlocMonad b) ->
      MonoExpr ->
      MorlocMonad (LoopBody NativeExpr SerialExpr b)
    buildLoopBody m ids base = go
      where
        go (MonoIf cond thenB elseB) = do
          condNe <- nativeExpr m cond
          LoopIf condNe <$> go thenB <*> go elseB
        go (MonoReturn e) = go e
        go (MonoLoopContinue args)
          | Just slots <- zipExact ids args = LoopContinue <$> mapM (traverse (nativeExpr m)) slots
          | otherwise = error $
              "morloc bug: MonoLoopContinue arity " <> show (length args)
                <> " does not match loop-carried ids " <> show (length ids)
        go (MonoLet i e1 e2) =
          let (m1, e1') = unwrapLetDef m e1
           in case rhsState e1' of
                Serialized -> LoopSLet i <$> serialExpr m1 e1' <*> go e2
                Unserialized -> do
                  ne1 <- nativeExpr m1 e1'
                  loopNLet i ne1 <$> go e2
        -- Any other leaf is a base case.
        go e = LoopBase <$> base e

    serialArg ::
      Int ->
      MonoExpr ->
      MorlocMonad SerialArg
    serialArg _ e@(MonoManifold m _ _ _) = do
      se <- serialExpr m e
      case se of
        (ManS sm) -> return $ SerialArgManifold sm
        _ -> error "Unreachable?"
    serialArg _ MonoPoolCall {} = error "This step should be unreachable"
    serialArg _ (MonoExe _ _) = error "This step should be unreachable"
    serialArg _ (MonoReturn _) = error "A return cannot appear as a serialized argument"
    serialArg m e = SerialArgExpr <$> serialExpr m e

    nativeArg ::
      Int ->
      MonoExpr ->
      MorlocMonad NativeArg
    nativeArg p e@MonoManifold {} = do
      ne <- nativeExpr p e
      case ne of
        (ManN nm) -> return $ NativeArgManifold nm
        _ -> return $ NativeArgExpr ne
    nativeArg _ MonoPoolCall {} = error "This step should be unreachable"
    nativeArg _ (MonoExe _ _) = error "This step should be unreachable"
    nativeArg _ (MonoReturn _) = error "Return should not happen here (really I should remove this term completely)"
    nativeArg m e = NativeArgExpr <$> nativeExpr m e

    -- A manifold written as a function of its own.
    ownManifold :: Int -> ManifoldForm (Or TypeS TypeF) TypeF -> MonoExpr -> MorlocMonad NativeExpr
    ownManifold m form' e = do
      ne <- nativeExpr m e
      return . ManN $ nativeManifold m lang form' ne

    nativeIfWith :: Int -> MonoExpr -> MonoExpr -> MonoExpr -> MorlocMonad NativeExpr
    nativeIfWith m cond thenE elseE = do
      -- EMIT-1: an operand of `&&` or `||` stays a call of its own, so a
      -- chain is written as the language's operator rather than as nested
      -- conditionals, whose depth some parsers bound.
      let shortCircuit = case (thenE, elseE) of
            (_, MonoLog _ False) -> True
            (MonoLog _ True, _) -> True
            _ -> False
          operand x@(MonoManifold mo form _ e)
            | shortCircuit = do
                form' <- abimapM (\i _ -> contextArg i) (\i _ -> boundArg i) form
                ownManifold mo form' e
            | otherwise = nativeExpr m x
          operand x = nativeExpr m x
      condNe <- operand cond
      thenNe <- operand thenE
      elseNe <- operand elseE
      -- The arms agree on one type (a suspension arm meets a suspension
      -- arm, both closures); a Null arm defers to its sibling's type.
      let ifType = case (thenNe, elseNe) of
            (NullN _, _) -> typeFof elseNe
            _ -> typeFof thenNe
      return $ ifN ifType condNe thenNe elseNe

    -- CPP-9: under --unsafe-skip-enum-check and outside --debug, a C++
    -- cascade that tests an enum variable against every constructor of its
    -- type, each once, takes its last clause without the test.
    lastClauseUntested :: NativeExpr -> MorlocMonad NativeExpr
    lastClauseUntested e = do
      debug <- MM.gets stateDebugTrace
      skipEnum <- MM.gets stateUnsafeSkipEnumCheck
      let untested t = case t of
            EnumF {} -> skipEnum
            _ -> False
      return $ case tagChain e of
        Just (t, ctors)
          | langName lang == "cpp" && not debug && untested t
          , Set.fromList ctors == Set.fromList (typeCtors t)
          , length ctors == length (typeCtors t) -> dropLastTest e
        _ -> e

    -- The subject's type and the constructors tested, of a cascade of tag
    -- tests of one variable that ends in IntrNoMatch.
    tagChain = go Nothing []
      where
        go subj acc (IfN _ (IntrinsicN _ IntrTagTest _ [s, StrN _ n]) _ rest)
          | Just j <- varOf s, maybe True ((== j) . fst) subj =
              go (Just (j, typeFof s)) (n : acc) rest
        go (Just (_, t)) acc (IntrinsicN _ IntrNoMatch _ _) = Just (t, acc)
        go _ _ _ = Nothing
        varOf (LetVarN _ j _) = Just (False, j)
        varOf (BndVarN _ j _) = Just (True, j)
        varOf _ = Nothing

    typeCtors (EnumF _ _ cs) = armNames cs
    typeCtors _ = []

    dropLastTest (IfN _ _ t (IntrinsicN _ IntrNoMatch _ _)) = t
    dropLastTest (IfNC ty cm c t rest) = IfNC ty cm c t (dropLastTest rest)
    dropLastTest e = e

    nativeExpr ::
      Int ->
      MonoExpr ->
      MorlocMonad NativeExpr
    nativeExpr p (MonoManifold m form kind e) = do
      form' <- abimapM (\i _ -> contextArg i) (\i _ -> boundArg i) form
      named <- Map.member m <$> MM.gets stateName
      debugMode <- MM.gets stateDebugTrace
      -- EMIT-1: an application that is not a call of a named function, a
      -- closure or labeled is written where it is used, in its caller's
      -- code, rather than as a function of its own.
      case stripReturn e of
        Just body
          | kind == Transparent
          , not (isClosureForm form)
          , not named
          , not debugMode
          , all (\(Arg _ t) -> hasNative t) (manifoldContext form')
          , inlinable body -> nativeExpr p body
        _ -> ownManifold m form' e
      where
        hasNative (L _) = False
        hasNative _ = True
        stripReturn (MonoReturn x) = Just x
        stripReturn (MonoLet i a b) = MonoLet i a <$> stripReturn b
        stripReturn (MonoIf c t f) = MonoIf c <$> stripReturn t <*> stripReturn f
        stripReturn _ = Nothing
        -- The forms written in place: ones whose code needs nothing of the
        -- manifold boundary (a pool call, loop, suspension or wrap does).
        inlinable x = case x of
          MonoApp (MonoExe _ _) xs -> all inlinable xs
          MonoPat _ app -> all inlinable app
          MonoApp (MonoLetVar _ _) xs -> all inlinable xs
          MonoManifold _ _ _ b -> inlinable b
          MonoReturn b -> inlinable b
          MonoLet _ a b -> inlinable a && inlinable b
          MonoIf c t f -> all inlinable [c, t, f]
          MonoList _ _ xs -> all inlinable xs
          MonoTuple _ xs -> all (inlinable . snd) xs
          MonoRecord _ _ _ rs -> all (inlinable . snd . snd) rs
          MonoCoerce _ _ b -> inlinable b
          MonoBndVar {} -> True
          MonoLetVar {} -> True
          MonoExe {} -> True
          MonoLog {} -> True
          MonoReal {} -> True
          MonoInt {} -> True
          MonoStr {} -> True
          MonoNull {} -> True
          MonoEnum {} -> True
          _ -> False
    nativeExpr _ MonoPoolCall {} = error "MonoPoolCall does not map to NativeExpr"
    -- The native entry of a loop called from its own pool: native arguments
    -- in, a native value out. The manifold's parameters are read-only, so the
    -- loop reassigns fresh locals initialized from them; the body is renamed
    -- to those locals.
    nativeExpr m (MonoLoop t ids body) = do
      t' <- inferType t
      body0 <- buildLoopBody m ids (nativeExpr m) body
      carried <- case firstContinue body0 of
        Just nes | map fst nes == ids -> return (map (typeFof . snd) nes)
        _ -> MM.throwCompilerBug "a native loop has no back-edge to type its locals"
      fresh <- mapM (const MM.getCounter) ids
      let rename b (i, i') = renameSlot i i' (trimap (renameNE i i') (renameSE i i') (renameNE i i') b)
          body1 = foldl rename body0 (zipSame ids fresh)
          starts = [(i', bndVarN tf i KeptRead) | (i, i', tf) <- zip3Same ids fresh carried]
      return (loopN t' starts body1)
    nativeExpr _ (MonoLoopContinue {}) = error "morloc bug: MonoLoopContinue in native position"
    nativeExpr m (MonoLet i e1 e2) =
      let (m1, e1') = unwrapLetDef m e1
       in case rhsState e1' of
            Serialized -> do
              ne2 <- nativeExpr m e2
              SerialLetN i <$> serialExpr m1 e1' <*> pure ne2
            Unserialized -> do
              ne1 <- nativeExpr m1 e1'
              ne2 <- nativeExpr m e2
              return $ nativeLetN i ne1 ne2
    nativeExpr _ (MonoLetVar t i) = letVarN <$> inferType t <*> pure i <*> pure KeptRead
    nativeExpr m (MonoReturn e) = ReturnN <$> nativeExpr m e
    -- Recursive call. The Express-time 'crossLang' mark was decided relative to
    -- the recursion's TEXTUAL parent pool, but segmentation can relocate a
    -- back-edge into a different pool (agnostic edges follow a foreign argument;
    -- a marked edge can land inside its own target's pool). Ignore the stale mark
    -- and re-derive co-location against 'lang' -- the pool this manifold was
    -- actually segmented into, now finally known -- and 'stateManifoldLang', the
    -- authoritative target pool: a socket 'foreign_call' ('AppForeignRecS') when
    -- the target is not co-located, otherwise a local same-pool 'AppRecS'. For a
    -- genuinely cross-pool recursion this reproduces the original mark exactly
    -- (Express set 'Just tl' from the same 'stateManifoldLang' lookup).
    nativeExpr m (MonoApp (MonoExe (Idx idx t0) (RecCallP mid _)) es) = do
      let (_, outputType) = case t0 of
            FunT its ot -> (its, ot)
            _ -> ([], t0)
      resultType <- inferType (Idx idx outputType)
      entries <- MM.gets stateNativeRecEntries
      let foreign_ = recursesAbroad mid
      case (foreign_, Map.lookup mid entries) of
        -- A call from the target's own pool takes the native entry: the
        -- value stays where it is instead of being written to shared
        -- memory and read back once per level of the recursion.
        (False, Just mid') ->
          AppExeN resultType (RecCallP mid' Nothing) <$> mapM (nativeArg m) es
        _ -> do
          nativeArgs <- mapM (nativeExpr m) es
          serializedArgs <- mapM (serializeS "recArg" m) nativeArgs
          serialCall <-
            if foreign_
              then do
                let targetLang = fromJust (Map.lookup mid langMap)
                    socket = MC.setupServerAndSocket reg targetLang
                return (AppForeignRecS resultType mid socket serializedArgs)
              else return (AppRecS resultType mid serializedArgs)
          naturalizeN "recCall" m lang resultType serialCall
    nativeExpr m (MonoApp (MonoExe (Idx idx t0) exe) es) = do
      args <- mapM (nativeArg m) es
      let (inputTypes, outputType) = case t0 of
            FunT its ot -> (its, ot)
            _ -> ([], t0)
      appType <- case drop (length es) inputTypes of
        [] -> inferType (Idx idx outputType)
        remaining -> inferType $ Idx idx (FunT remaining outputType)

      return $ AppExeN appType exe args
    nativeExpr m (MonoPat (Idx idx t0) app) = do
      args <- mapM (nativeArg m) app
      let (inputTypes, outputType) = case t0 of
            FunT its ot -> (its, ot)
            _ -> ([], t0)
      appType <- case drop (length app) inputTypes of
        [] -> inferType (Idx idx outputType)
        remaining -> inferType $ Idx idx (FunT remaining outputType)
      return $ PatN appType args
    nativeExpr m e@(MonoApp (MonoPoolCall t _ _ _ _) _) = do
      e' <- serialExpr m e
      t' <- inferType t
      -- 'EffectBoundary.insertEffectBoundaries' peels the outer 'EffectT'
      -- (if any) from the enclosing 'PolyRemoteInterface' upstream, so
      -- @t@ is guaranteed plain here.
      naturalizeN "nativeE MonoApp" m lang t' e'
    nativeExpr m (MonoApp (MonoLetVar (Idx idx (FunT inputTypes outputType)) i) es) = do
      args <- mapM (nativeArg m) es
      appType <- case drop (length es) inputTypes of
        [] -> inferType (Idx idx outputType)
        remaining -> inferType $ Idx idx (FunT remaining outputType)
      return $ AppExeN appType (LocalCallP i) args
    nativeExpr m (MonoCacheBody lbl midx args body) = do
      -- The wrap names the manifold's bound variables, whose form follows
      -- the body: a body that calls into another pool binds them serial
      -- (s0/s1/...), while a native body inside a Preserved manifold
      -- binds them native (n0/n1/...). Naming the wrong form here would
      -- miscompile.
      se <- lowerCacheBody (inferState body) m lbl midx args body
      t' <- serialResultType "CacheBody" se
      naturalizeN "MonoCacheBody" m lang t' se
    nativeExpr m (MonoDebugWrap midx args body) = do
      body' <- nativeExpr m body
      args' <- debugWrapArgs Unserialized m args
      return $ DebugWrapN (typeFof body') midx args' body'
    nativeExpr _ (MonoApp _ _) = error "Illegal application"
    nativeExpr _ (MonoExe t exe) = ExeN <$> inferType t <*> pure exe
    nativeExpr _ (MonoBndVar (A _) _) = error "MonoBndVar must have a type if used in native context"
    nativeExpr _ (MonoBndVar (B _) i) =
      case Map.lookup i typemap of
        (Just (Right t)) -> bndVarN <$> inferType t <*> pure i <*> pure KeptRead
        _ -> error "No type found"
    nativeExpr _ (MonoBndVar (C t) i) = bndVarN <$> inferType t <*> pure i <*> pure KeptRead
    -- Resolve the head FVar via the FULL applied type so that
    -- parametrised typedefs (e.g. R's @type Vector n Bool = "logical"@
    -- vs @type Vector n a = "list"@) pick the rule that matches the
    -- args, not just the head TVar. The bare-TVar @inferVar@ path
    -- picks the first typedef by head name and silently emits the
    -- wrong CV when no Packable wrap is inserted -- see the analogous
    -- MonoNull comment below.
    nativeExpr m (MonoList (Idx vIdx vTv) args es) = do
      let argTs = map (\(Idx _ t) -> t) args
          fullT = if null args then VarT vTv else AppT (VarT vTv) argTs
      fullTf <- inferType (Idx vIdx fullT)
      let (headFV, argTfs) = case fullTf of
            VarF fv -> (fv, [])
            AppF (VarF fv) ts -> (fv, ts)
            _ -> error "MonoList head must resolve to VarF or AppF (VarF _)"
      lit <- ListN headFV argTfs <$> mapM (nativeExpr m) es
      if langName lang /= "r" || Serial.containsFunF fullTf
        then return lit
        else do
          ast <- Serial.makeSerialAST m lang fullTf
          case ast of
            SerialList _ _ _ _ e | scalarElement e -> builtLiteral m ast fullTf lit
            _ -> return lit
    nativeExpr m (MonoTuple v rs) =
      TupleN
        <$> inferVar v
        <*> mapM (nativeExpr m . snd) rs
    nativeExpr m (MonoRecord o v@(Idx _ name) ps rs) = do
      -- each parameter at its declared position, as the weave tags it
      gscope <- MM.getGeneralScope
      erasedAt <- erasureIn lang
      let param (sl, Idx i a) = case a of
            TyA t -> retagArg sl <$> inferType (Idx i t)
            KiA k -> return (KiA (groundK k))
      RecordN o
        <$> inferVar v
        <*> erasedOr (erasedAt name (length ps)) (zipSame (argKinds gscope name (length ps)) ps) param
        <*> mapM (secondM (nativeExpr m . snd)) rs
    nativeExpr _ (MonoLog v x) = LogN <$> inferVar v <*> pure x
    nativeExpr _ (MonoReal v x) = RealN <$> inferVar v <*> pure x
    nativeExpr m (MonoInt v@(Idx vIdx vTv) x)
      | langName lang /= "r" = IntN <$> inferVar v <*> pure x
      | otherwise = do
          tf <- inferType (Idx vIdx (VarT vTv))
          ast <- Serial.makeSerialAST m lang tf
          -- an R double cannot hold every 64-bit integer, so the builder
          -- reads the digits
          let digits = StrN <$> inferVar (Idx vIdx BT.str) <*> pure (T.pack (show x))
          case ast of
            SerialPrim _ PI64 -> digits >>= builtLiteral m ast tf
            SerialPrim _ PU64 -> digits >>= builtLiteral m ast tf
            SerialPrim _ PUInt -> digits >>= builtLiteral m ast tf
            _ -> IntN <$> inferVar v <*> pure x
    nativeExpr _ (MonoStr v x) = StrN <$> inferVar v <*> pure x
    -- The complete type comes from the declaration, not from the arm being
    -- built: a constructor names one arm, but the value's wire form
    -- describes them all. Inference is what reads the declaration -- and,
    -- for a parameterized `data`, what instantiates its parameters with
    -- this constructor's own type arguments before reading the arms.
    nativeExpr _ (MonoEnum v@(Idx vidx _) n i) = do
      tf <- inferType v
      case tf of
        EnumF{} -> return $ EnumN tf n i
        _ -> MM.throwSourcedError vidx $
               "Constructor" <+> squotes (pretty n)
                 <+> "does not resolve to an enum:" <+> pretty tf
    nativeExpr args (MonoVariant v@(Idx vidx _) n i xs) = do
      tf <- inferType v
      case tf of
        VariantF{} -> VariantN tf n i <$> mapM (nativeExpr args) xs
        _ -> MM.throwSourcedError vidx $
               "Constructor" <+> squotes (pretty n)
                 <+> "does not resolve to a sum type:" <+> pretty tf
    -- MonoNull now carries an Indexed Type for the full type the
    -- Null inhabits (e.g. @?(BTree Int)@). Use @inferType@ (=
    -- @inferConcreteType@) rather than @inferVar@ so the resulting
    -- @TypeF@ preserves the alias's args; the bare-TVar @inferVar@
    -- path collapsed parameterised aliases through their body's head
    -- and lost the args (see the @PolyNull@ comment in Namespace.hs).
    nativeExpr _ (MonoNull v) = NullN <$> inferType v
    nativeExpr m (MonoIf cond thenE elseE) = nativeIfWith m cond thenE elseE >>= lastClauseUntested
    nativeExpr _ (MonoDoBlock _ _) =
      error "morloc bug: a suspension reached serialization unlowered (Suspension.lowerSuspensions runs first)"
    nativeExpr m (MonoEval t e) = EvalN <$> inferType t <*> nativeExpr m e
    -- A cast runs only where the newtype has its representation's native form
    -- (NEWT-7), so natively it is its argument.
    nativeExpr m (MonoCoerce (CoerceNewtype _ _) _ e) = nativeExpr m e
    nativeExpr m (MonoCoerce c t e) = CoerceN c <$> inferType t <*> nativeExpr m e
    -- SIDE-4: otherwise the gather goes through a temp-file stream.
    nativeExpr m (MonoIntrinsic t IntrGather [f]) = do
      tf <- inferType t
      f' <- nativeExpr m f
      ast <- Serial.makeSerialAST m lang tf
      sch <- Serial.schemaOfHeld m lang ast
      entries <- MM.gets stateNativeRecEntries
      native <- holdsNatively ast
      let staysHere = maybe False (not . handleCrosses entries) (gatherHandles f)
      return $ case () of
        _ | Serial.isSerializable ast && native && staysHere -> IntrinsicN tf IntrGatherNative (SlotSchema sch) [f']
          | Serial.isSerializable ast -> IntrinsicN tf IntrGather (SlotSchema sch) [f']
          | otherwise -> WireToNativeN tf ast IntrGather sch [f']
    nativeExpr m (MonoIntrinsic t@(Idx tidx _) IntrGatherPut [h, v]) = do
      tf <- inferType t
      h' <- nativeExpr m h
      v' <- nativeExpr m v
      let vtf = typeFof v'
      Serial.checkWriteDataType tidx IntrGatherPut (Serial.containsFunF vtf) (pretty (renderTypeFName vtf))
      ast <- Serial.makeSerialAST m lang vtf
      sch <- Serial.schemaOfHeld m lang ast
      native <- holdsNatively ast
      if Serial.isSerializable ast && native
        then return $ IntrinsicN tf IntrGatherPutNative (SlotSchema sch) [h', v']
        else do
          wire <- packDataArg m v'
          case wire of
            [w] -> do
              wast <- Serial.makeSerialAST m lang (typeFof w)
              wsch <- Serial.schemaOfHeld m lang wast
              return $ IntrinsicN tf IntrGatherPut (SlotSchema wsch) [h', w]
            _ -> MM.throwCompilerBugAt tidx "@gatherput: the batch did not pack to one value"
    -- FOLD-9: a fold in a forking pool whose handle crosses pools steps its
    -- batches from a temp-file stream; every other fold holds its slots here.
    nativeExpr m (MonoIntrinsic t@(Idx tidx _) IntrFold [ini, step, comb, f]) = do
      tf <- inferType t
      es <- mapM (nativeExpr m) [ini, step, comb, f]
      ltf <- case es of
        [_, s', _, _] | FunF [_, l] _ <- typeFof s' -> return l
        _ -> MM.throwCompilerBugAt tidx "@fold: its step is not a function of an accumulator and a batch"
      msch <- batchSchema m ltf
      entries <- MM.gets stateNativeRecEntries
      let crosses = maybe True (handleCrosses entries) (gatherHandles f)
      forks <- MM.registeredLang LR.registryForkWorkers lang
      if forks && crosses
        then case msch of
          Just sch -> return $ IntrinsicN tf IntrFoldFile (SlotSchema sch) es
          Nothing ->
            MM.throwSourcedError tidx $
              "A" <+> pretty (langName lang) <+> "fold fed from another pool keeps its batches in a file,"
                <+> "but its batch type" <+> squotes (pretty (renderTypeFName ltf)) <+> "has no wire form here."
        else return $ IntrinsicN tf IntrFold (maybe NoSlot SlotSchema msch) es
    -- SIDE-10: a batch with no wire form here carries no schema.
    nativeExpr m (MonoIntrinsic t@(Idx tidx _) IntrFoldPut [s', h, c]) = do
      tf <- inferType t
      es <- mapM (nativeExpr m) [s', h, c]
      case es of
        [_, _, c'] -> do
          let ctf = typeFof c'
          Serial.checkWriteDataType tidx IntrFoldPut (Serial.containsFunF ctf) (pretty (renderTypeFName ctf))
          msch <- batchSchema m ctf
          return $ IntrinsicN tf IntrFoldPut (maybe NoSlot SlotSchema msch) es
        _ -> MM.throwCompilerBugAt tidx "@foldput expects 3 args"
    -- Runtime intrinsics (save/load, streams, @try, ...). The C functions
    -- are eager; an intrinsic declared with a suspension result reaches
    -- here as the body of the closure manifold that suspends it
    -- ('Suspension.lowerSuspensions'), typed by its result.
    nativeExpr m (MonoIntrinsic t@(Idx tidx gt) intr es)
      | intr `elem` [IntrSave, IntrSaveJ, IntrLoad, IntrRead, IntrUnpack,
                     IntrOpen, IntrClose, IntrFSchema,
                     IntrFLength, IntrStreamLayout, IntrNext, IntrStream,
                     IntrWrite, IntrSinkWrite, IntrAppend, IntrConcat, IntrFlush,
                     IntrStdin, IntrStdout, IntrStderr, IntrThrow, IntrNoMatch,
                     IntrTell, IntrTmpfile,
                     IntrReplay, IntrTry, IntrChannel, IntrSpawn, IntrSettle, IntrNarrow] = do
          when (intrinsicReads intr /= NoData) $
            Serial.checkReadDataType tidx intr gt
          tf <- inferType t
          when (intrinsicReads intr /= NoData) $
            Serial.makeSerialAST m lang tf >>= Serial.checkReadDataAST tidx intr (pretty gt)
          esBase <- mapM (nativeExpr m) es
          let writeCheck d =
                let dtf = typeFof d
                in Serial.checkWriteDataType tidx intr (Serial.containsFunF dtf) (pretty (renderTypeFName dtf))
          sequence_ [writeCheck d | (k, d) <- indexed esBase, Stored k `elem` intrinsicWrites intr]
          -- @try's body must reach mlc_try as a no-arg callable; see
          -- 'thunkifyForTry' below.
          let es' = case intr of
                IntrTry -> map (thunkifyForTry (stripTryF tf)) esBase
                _       -> esBase
          -- @try itself already IS the wrap; wrapping it again would
          -- nest a Try inside a Try and hand the lowering a payload
          -- type where it expects the variant.
          -- C++ and Rust build @narrow's Try themselves, so the value it
          -- converts is read once, outside a suspension, and may move.
          let buildsOwnTry = intr == IntrTry || (intr == IntrNarrow && langName lang `elem` ["cpp", "rust"])
              isFallible = intrinsicIsFallible intr && not buildsOwnTry
          -- The operands of a call that gets an implicit @try are evaluated
          -- before it, so a failure in one is not the call's own; packing one
          -- is part of the call (FAIL-3).
          (operandLets, operands) <-
            if isFallible
              then first concat . unzip <$> mapM bindOperand es'
              else return ([], es')
          es'' <- packDataOperands m intr operands
          msch <- intrinsicSchema m intr tf es''
          let innerTf = tf
              -- A fallible intrinsic's own call still produces the bare
              -- value; the Try is built around it below. Everything from
              -- here to the wrap therefore works with the PAYLOAD type --
              -- in particular the result packer, which is keyed on the
              -- user-facing type and would find nothing against a Try.
              payloadTf
                | intrinsicIsFallible intr = stripTryF innerTf
                | otherwise = innerTf
          -- @try produces the Try itself, so it keeps the variant type and
          -- takes no result packer: whatever packing its body needed has
          -- already happened inside the body.
          mAst <- if intr == IntrTry
                    then return Nothing
                    else resultSerialAst m intr payloadTf
          -- @replay hands each frame to its function, so the frame, not the
          -- result, is the value a packer finishes: the function's batch.
          mAst' <- case (intr, es'') of
            (IntrReplay, [_, f']) | FunF [batchTf] _ <- typeFof f' -> do
              ast <- Serial.makeSerialAST m lang batchTf
              return $ if Serial.isSerializable ast then Nothing else Just ast
            _ -> return mAst
          packed <- case (mAst', msch) of
                (Just ast, SlotSchema sch) -> return $ WireToNativeN payloadTf ast intr sch es''
                (Just _, _) | intr == IntrReplay -> MM.throwCompilerBug $
                  "@" <> pretty (intrinsicName intr) <+> "needs a packer but has no schema"
                _ -> return $ IntrinsicN (if buildsOwnTry then innerTf else payloadTf) intr msch es''
          -- Reuse @try rather than a bespoke wrap: converting a raised
          -- failure into an Ok/Err value is exactly what it does, and
          -- routing through it keeps one lowering (and one per-language
          -- mlc_try) instead of two. The packer runs inside the body, so a
          -- packer that raises is caught like any other failure.
          let wrapped
                | isFallible =
                    bindAround innerTf operandLets (IntrinsicN innerTf IntrTry NoSlot [thunkifyForTry payloadTf packed])
                | otherwise = packed
              -- a block keeps its place among the parts of a step, which
              -- pure work need not
              bindAround
                | performsEffect intr = inBlock
                | otherwise = \_ binds e -> foldr (uncurry nativeLetN) e binds
          return wrapped
    nativeExpr m (MonoIntrinsic t@(Idx tidx _) intr es) = do
      tf <- inferType t
      es' <- mapM (nativeExpr m) es
      case es' of
        d : _ | intr `elem` [IntrEq, IntrLe] -> do
          ast <- Serial.makeSerialAST m lang (typeFof d)
          Serial.checkComparable tidx intr (pretty (renderTypeFName (typeFof d))) ast
        _ -> return ()
      when (intrinsicIsFallible intr) $
        MM.throwCompilerBugAt tidx $ "@" <> pretty (intrinsicName intr) <+> "can fail but its call builds no Try"
      es'' <- packDataOperands m intr es'
      msch <- intrinsicSchema m intr tf es''
      mAst <- resultSerialAst m intr tf
      return $ case (mAst, msch) of
        (Just ast, SlotSchema sch) -> WireToNativeN tf ast intr sch es''
        _ -> IntrinsicN tf intr msch es''

    -- An R literal takes the form the R decoder gives its type (NATIVE-9):
    -- the runtime builder decides it from the schema, as the decoder does.
    -- A list of scalars and an I64/U64/UInt scalar go through it; R's own literal
    -- syntax already gives the decoder's form for other scalars and for
    -- lists of compound values (an R list), which spec-native-9-2 checks.
    builtLiteral :: Int -> SerialAST -> TypeF -> NativeExpr -> MorlocMonad NativeExpr
    builtLiteral m ast tf lit = do
      ws <- either MM.throwError return (Serial.wireSchema m ast)
      return (IntrinsicN tf IntrConform (SlotSchema ws) [lit])

    scalarElement :: SerialAST -> Bool
    scalarElement e = case e of
      SerialPrim {} -> True
      SerialEnum {} -> True
      _ -> False

    -- @try's body reaches mlc_try as a callable of no arguments. All the work
    -- of the body runs inside it (FAIL-3): a body is passed as it stands only
    -- when it is a suspension already built, a closure or a local. Any other
    -- is wrapped in a 'DoBlockN', an inline lambda in the same scope, which
    -- also runs the suspension the body computes, unless the @try's payload is
    -- itself that suspension.
    thunkifyForTry :: TypeF -> NativeExpr -> NativeExpr
    thunkifyForTry payload e = case (e, typeFof e) of
      (DoBlockN _ _, _) -> e
      (_, FunF [] t)
        | layers (typeFof e) > layers payload -> if built e then e else DoBlockN t (EvalN t e)
      (_, t) -> DoBlockN t e
      where
        layers :: TypeF -> Int
        layers (FunF [] t) = 1 + layers t
        layers _ = 0
        built (ManN (NativeManifold _ _ (ManifoldPart _ []) _)) = True
        built (LetVarN {}) = True
        built (BndVarN {}) = True
        built _ = False

    -- An operand as a local, with the let that binds it if it computes
    -- something.
    bindOperand :: NativeExpr -> MorlocMonad ([(Int, NativeExpr)], NativeExpr)
    bindOperand e = case e of
      LetVarN {} -> return ([], e)
      BndVarN {} -> return ([], e)
      LogN {} -> return ([], e)
      IntN {} -> return ([], e)
      RealN {} -> return ([], e)
      StrN {} -> return ([], e)
      _ -> do
        i <- MM.getCounter
        return ([(i, e)], letVarN (typeFof e) i KeptRead)

    -- Lets around an expression in a block run where it stands, so what they
    -- bind lives no longer than the block.
    inBlock :: TypeF -> [(Int, NativeExpr)] -> NativeExpr -> NativeExpr
    inBlock _ [] e = e
    inBlock t binds e = EvalN t (DoBlockN t (foldr (uncurry nativeLetN) e binds))

    -- The runtime takes the values an intrinsic stores or encodes in wire form,
    -- so each is packed as an argument that crosses pools is.
    packDataOperands :: Int -> Intrinsic -> [NativeExpr] -> MorlocMonad [NativeExpr]
    packDataOperands m intr args = concat <$> mapM pack (indexed args)
      where
        pack (k, arg)
          | any (`elem` intrinsicWrites intr) [Stored k, Encoded k] = packDataArg m arg
          | otherwise = return [arg]

    -- Pack a single data arg through its language's unpacker if it has
    -- a Packable instance. Returns either a single-element list with the
    -- wrapped expression or the original arg unchanged.
    packDataArg :: Int -> NativeExpr -> MorlocMonad [NativeExpr]
    packDataArg m dataArg = do
      ast <- Serial.makeSerialAST m lang (typeFof dataArg)
      case ast of
        _ | Serial.isSerializable ast -> return [dataArg]
          | otherwise -> return [NativeToWireN (Serial.unpackedAsTypeF (Serial.serialAstToType ast)) ast dataArg]

    -- An intrinsic that reads data returns its value in its wire form, as
    -- the runtime decodes it. Where a packer builds the native form
    -- at any level, the serial AST is returned so the value is finished as a
    -- received argument is.
    resultSerialAst :: Int -> Intrinsic -> TypeF -> MorlocMonad (Maybe SerialAST)
    resultSerialAst m intr resultTf
      | intrinsicReads intr == DecodedData = do
          ast <- Serial.makeSerialAST m lang resultTf
          return $ if Serial.isSerializable ast then Nothing else Just ast
      | otherwise = return Nothing

    -- The handle a @gather hands its function, and every name it is bound
    -- to below; Nothing where the function is not a manifold.
    gatherHandles :: MonoExpr -> Maybe (Set.Set Int)
    gatherHandles (MonoManifold _ form _ body) =
      Just (aliases body (Set.fromList [i | Arg i _ <- manifoldBound form]))
    gatherHandles _ = Nothing

    -- A gather keeps its batches natively only if every use of its handle
    -- is seen and stays in this pool. Uses are followed through recursive
    -- calls that take a native entry of this pool, into the heads they
    -- run. A handle, or a value holding it, given to another pool, to a
    -- remote worker, or to a function whose body is not seen (any other
    -- recursive call, a function value, a spawned call) must be a real
    -- stream, so that its writer can reach it.
    handleCrosses :: Map.Map Int Int -> Set.Set Int -> Bool
    handleCrosses entries hs = or [crossing (letManifolds b) x | b <- bodies, x <- subExprs b]
      where
        owners = Map.fromList [(v, k) | (k, v) <- Map.toList entries]
        -- The head a recursive call runs here, if it runs one natively.
        localHead r = do
          k <- if Map.member r entries then Just r else Map.lookup r owners
          hds <- Map.lookup k heads
          if all inPool hds then Just (k, hds) else Nothing
        inPool (MonoHead l _ _ form _) = LR.coLocated reg lang l && form /= HeadManifoldFormRemoteWorker
        recTargets b = [r | MonoExe _ (RecCallP r _) <- subExprs b]
        reached = go Set.empty [e0]
          where
            go seen new =
              let ks = Set.fromList [k | b <- new, r <- recTargets b, Just (k, _) <- [localHead r]]
                  fresh = Set.difference ks seen
               in if Set.null fresh
                    then seen
                    else go (Set.union seen fresh) [b | k <- Set.toList fresh, MonoHead _ _ _ _ b <- Map.findWithDefault [] k heads]
        bodies = e0 : [b | k <- Set.toList reached, MonoHead _ _ _ _ b <- Map.findWithDefault [] k heads]
        params r = maybe [] (\(_, hds) -> [[i | Arg i _ <- as] | MonoHead _ _ as _ _ <- hds]) (localHead r)
        cs = carriers params bodies hs
        holds' e = any (`Set.member` cs) (varsIn e)
        crossing lets (MonoApp f es) | opaque lets f = any holds' es
        crossing _ (MonoPoolCall _ _ _ _ ctx) = any (`Set.member` cs) [i | Arg i _ <- ctx]
        crossing _ (MonoIntrinsic _ IntrSpawn es) = any holds' es
        crossing _ _ = False
        opaque _ MonoManifold {} = False
        opaque _ (MonoExe _ SrcCallP {}) = False
        opaque lets (MonoExe _ (LocalCallP w)) = not (Map.member w lets)
        opaque _ (MonoExe _ (RecCallP r _)) = isNothing (localHead r)
        opaque _ _ = True

    -- C++ and Rust hold a gather's batches by their static types; Python
    -- in a plain list, each batch given @load's form as it is put (NATIVE-9),
    -- so not a list whose own form is hinted (a numpy array).
    holdsNatively :: SerialAST -> MorlocMonad Bool
    holdsNatively ast = case langName lang of
      "py" -> do
        form <- either MM.throwError return (Serial.schemaRootForm ast)
        return $ case form of
          (h, True) -> h `elem` ["", "<list>"]
          _ -> False
      l -> return (l `elem` ["cpp", "rust"])

    -- The schema of a batch with a wire form; Nothing for one without.
    batchSchema :: Int -> TypeF -> MorlocMonad (Maybe WireSchema)
    batchSchema m btf = do
      ast <- Serial.makeSerialAST m lang btf
      if Serial.isSerializable ast
        then Just <$> Serial.schemaOfHeld m lang ast
        else return Nothing

    -- Compute the schema string for runtime intrinsics
    intrinsicSchema :: Int -> Intrinsic -> TypeF -> [NativeExpr] -> MorlocMonad IntrSlot
    -- @save's data is the third positional arg (after the level and path).
    intrinsicSchema m IntrSave _ (_levelArg : _pathArg : dataArg : _) = do
      ast <- Serial.makeSerialAST m lang (typeFof dataArg)
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @savej's data is the second positional arg (after the path).
    intrinsicSchema m intr _ (_pathArg : dataArg : _)
      | intr == IntrSaveJ = do
          ast <- Serial.makeSerialAST m lang (typeFof dataArg)
          SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- INTR-10, INTR-11: the value is read as its source type and written
    -- as its target, which share a layout.
    intrinsicSchema m intr tf (dataArg:_)
      | intr `elem` [IntrWiden, IntrNarrow] = do
          srcAst <- Serial.makeSerialAST m lang (typeFof dataArg)
          dstAst <- Serial.makeSerialAST m lang (if intr == IntrNarrow then stripTryF tf else tf)
          unless (Serial.isSerializable srcAst && Serial.isSerializable dstAst) $
            MM.throwSourcedError m $
              "@" <> pretty (intrinsicName intr) <+> "of a value whose type holds a type with a packer of its own is not implemented"
          SlotConvert <$> Serial.schemaOfHeld m lang srcAst <*> Serial.schemaOfHeld m lang dstAst
    intrinsicSchema m intr _ (dataArg:_)
      | intr `elem` [IntrHash, IntrShow, IntrEq, IntrLe] = do
          ast <- Serial.makeSerialAST m lang (typeFof dataArg)
          SlotSchema <$> Serial.schemaOfHeld m lang ast
    intrinsicSchema m intr _ _
      | intr `elem` [IntrSchema, IntrTypeof, IntrVersion, IntrCompiled, IntrLang] =
          MM.throwCompilerBugAt m (pretty (intrinsicName intr) <+> "reached a pool; it is a string literal by now")
    intrinsicSchema m IntrLoad tf _ = do
      -- For @load, the result type is Try Str a; the schema is for a.
      let dataType = stripTryF tf
      ast <- Serial.makeSerialAST m lang dataType
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    intrinsicSchema m IntrRead tf _ = do
      -- For @read, the result type is Try Str a; the schema is for a.
      let dataType = stripTryF tf
      ast <- Serial.makeSerialAST m lang dataType
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @unpack's result is the decoded value itself, which may be any type,
    -- a user Try included, so nothing is stripped.
    intrinsicSchema m IntrUnpack tf _ = do
      ast <- Serial.makeSerialAST m lang tf
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @conform gives a literal the form the decoder gives this type.
    intrinsicSchema m IntrConform tf _ = do
      ast <- Serial.makeSerialAST m lang tf
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    intrinsicSchema m IntrIFileWalk tf _ = do
      -- The schema describes the result type the walker materializes
      -- (the per-language wrapper deserializes the voidstar via
      -- from_voidstar<T>). For bracket-index/struct chains the result
      -- is a single element type; for bracket-slice it is a list type.
      -- Either way, the result type carries the right shape.
      let dataType = stripTryF tf
      ast <- Serial.makeSerialAST m lang dataType
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    intrinsicSchema m IntrNext tf _ = do
      -- @next yields the sub-packet as `[a]`; the list type is serialised so
      -- the per-language from_voidstar call materialises it correctly.
      let dataType = stripTryF tf
      ast <- Serial.makeSerialAST m lang dataType
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @replay reads the stream a sub-packet at a time, each as the list its
    -- storage schema describes.
    intrinsicSchema m IntrReplay _ (handleArg : _)
      | Just (v, a) <- unwrapHandleHead (typeFof handleArg) =
          SlotSchema <$> renderStorageSchema m v a
    -- @channel carries the storage schema of the stream it returns.
    intrinsicSchema m IntrChannel tf _
      | Just (v, a) <- unwrapHandleHead (stripTryF tf) =
          SlotSchema <$> renderStorageSchema m v a
    -- @spawn hands its producer the channel as that producer's OStream
    -- argument, encoded with the schema the producer decodes it by.
    intrinsicSchema m IntrSpawn _ [_, fnArg]
      | FunF [ostreamT] _ <- typeFof fnArg = do
          ast <- Serial.makeSerialAST m lang ostreamT
          SlotSchema <$> Serial.schemaOfHeld m lang ast
    intrinsicSchema m IntrStreamLayout tf _ = do
      -- @streamLayout yields `[(U64,U64,U64)]`; the list-of-triple type is
      -- serialised so the per-language from_voidstar call materialises it
      -- (an ordinary composite, as for @next).
      let dataType = stripTryF tf
      ast <- Serial.makeSerialAST m lang dataType
      SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @write's data arg (at index 2, after level Int and handle) carries `[a]`;
    -- schema describes that list type so to_voidstar produces the right
    -- voidstar layout for the runtime's flatten_to_buffer.
    intrinsicSchema m intr _ (_levelArg : _handleArg : dataArg : _)
      | isWrite intr = do
          ast <- Serial.makeSerialAST m lang (typeFof dataArg)
          SlotSchema <$> Serial.schemaOfHeld m lang ast
    -- @open names what the file stores: an OStream writes it into the
    -- header, and an IFile or IStream checks the file against it.
    intrinsicSchema m IntrOpen tf _ = case unwrapHandleHead tf of
      Just (v, a) -> SlotSchema <$> renderStorageSchema m v a
      Nothing -> return NoSlot
    intrinsicSchema m IntrAppend tf _ = case unwrapHandleHead tf of
      Just (v, a) -> SlotSchema <$> renderStorageSchema m v a
      Nothing     -> return NoSlot
    intrinsicSchema m intr tf _
      | intr `elem` [IntrStdin, IntrStdout, IntrStderr] =
          case unwrapHandleHead tf of
            Just (v, a) -> SlotSchema <$> renderStorageSchema m v a
            Nothing     -> return NoSlot
    -- @close on a Str path (not a handle) is a registered-temp-file unlink.
    -- Mark it so the translator emits mlc_unlink_tmp; handle closes carry no
    -- schema and fall through to the generic close.
    intrinsicSchema _ IntrClose _ (argNE : _)
      | isStrHead (typeFof argNE) = return SlotCloseTmp
      where
        isStrHead (VarF (FV v _)) = v == BT.str
        isStrHead _ = False
    intrinsicSchema _ _ _ _ = return NoSlot

    renderStorageSchema :: Int -> TVar -> TypeF -> MorlocMonad WireSchema
    renderStorageSchema m v a = do
      stored <- maybe (MM.throwCompilerBugAt m ("not a handle type:" <+> pretty v)) return (BT.handleStorageTypeF v a)
      ast <- Serial.makeSerialAST m lang stored
      Serial.schemaOfHeld m lang ast

    -- The payload of a Try's Ok arm, or the type unchanged when it is not
    -- one. Intrinsics that report failure as data wrap their result, but
    -- the schema a runtime entry point needs is still the inner one.
    stripTryF :: TypeF -> TypeF
    stripTryF (VariantF _ _ arms)
      | Just [payload] <- lookup BT.tryOkCtor arms = payload
    stripTryF other = other

    unwrapHandleHead :: TypeF -> Maybe (TVar, TypeF)
    -- The handle now arrives inside the Try the intrinsic returns, so peel
    -- the Ok arm before reading the head.
    unwrapHandleHead (VariantF _ _ arms)
      | Just [payload] <- lookup BT.tryOkCtor arms = unwrapHandleHead payload
    unwrapHandleHead (AppF (VarF (FV v _)) (tyArgs -> a : _)) = Just (v, a)
    unwrapHandleHead _ = Nothing

    -- Render a TypeF as a user-facing Morloc type string (for @typeof).
    -- Uses the general type variable name (not the language-concrete one),
    -- matching what the user wrote in their source.
    -- The name is the general type's rendering, so it matches what the
    -- nexus prints for the same expression. The concrete type is mapped
    -- back onto the general constructors by its general-side names.
    renderTypeFName :: TypeF -> Text
    renderTypeFName = render . pretty . go
      where
        go (UnkF (FV t _)) = UnkT t
        go (VarF (FV t _)) = VarT t
        go (NamF o (FV t _) params rs) = NamT o t (map arg params) [(k, go v) | (k, v) <- rs]
        go (RecF (FV t _) []) = VarT t
        go (RecF (FV t _) params) = AppT (VarT t) (map arg params)
        go (EnumF (FV t _) [] _) = VarT t
        go (EnumF (FV t _) params _) = AppT (VarT t) (map arg params)
        go (VariantF (FV t _) [] _) = VarT t
        go (VariantF (FV t _) params _) = AppT (VarT t) (map arg params)
        go (AppF con args) = AppT (go con) (map arg args)
        go (FunF args ret) = FunT (map go args) (go ret)
        go (OptionalF t) = OptionalT (go t)
        arg (TyA x) = TyA (go x)
        arg (KiA (RowK cols)) = TyA (NamT NamRecord anonRecordVar [] [(k, go x) | (k, x) <- cols])
        arg (KiA k) = KiA (kargType k)

    lowerCacheBody ::
      SerializationState ->
      Int ->
      Text ->
      Int ->
      [Arg None] ->
      MonoExpr ->
      MorlocMonad SerialExpr
    lowerCacheBody state m lbl midx args body = do
      body' <- serialExpr m body
      args' <- mapM (\(Arg i _) -> do
                        arg@(Arg _ tm) <- typeArg state i
                        sa <- case tm of
                          Native tf -> Serial.makeSerialAST m lang tf
                          Serial tf -> Serial.makeSerialAST m lang tf
                          Passthrough -> MM.throwSourcedError midx
                            $ "The cached call under label" <+> squotes (pretty lbl)
                            <+> "depends on a value this language cannot read, so it has no cache key"
                          Function _ _ -> MM.throwSourcedError midx
                            $ "The cached call under label" <+> squotes (pretty lbl)
                            <+> "depends on a function value, which has no cache key;"
                            <+> "label a call whose inputs are data"
                        return (arg, sa)
                    ) args
      t' <- serialResultType "CacheBody" body'
      case t' of
        FunF _ _ -> MM.throwCompilerBug $ "a cache wrap around a function value, label" <+> squotes (pretty lbl)
        _ -> return ()
      resSa <- Serial.makeSerialAST m lang t'
      return $ CacheBodyS t' resSa lbl midx args' body'

    -- | The serial type a wrapped body produces (a call into another pool
    -- carries its type as a function of its already applied arguments).
    serialResultType :: MDoc -> SerialExpr -> MorlocMonad TypeF
    serialResultType what body' = case extractSerial (typeSof body') of
      Just tf -> return tf
      Nothing -> MM.throwCompilerBug $
        what <+> "body must lower to a serial form, found" <+> pretty (typeSof body')

    -- | Parallel of 'lowerCacheBody' for the debug-trace wrap. Pairs
    -- each arg with its 'SerialAST' so the catch block can serialize
    -- the arg into a packet before dumping. Passthrough / function
    -- args are silently skipped here (with @SerialNone@) rather than
    -- throwing -- their omission from the trace is acceptable, and
    -- failing the build would defeat --debug's purpose as a
    -- diagnostic tool.
    lowerDebugWrap :: Int -> Int -> [Arg None] -> MonoExpr -> MorlocMonad SerialExpr
    lowerDebugWrap m midx args body = do
      body' <- serialExpr m body
      args' <- debugWrapArgs Serialized m args
      -- The TypeF stored on DebugWrapS is unused at codegen; pick
      -- whichever serial type we can recover from the body. AppPoolS
      -- (a remote-dispatch body) has typeSof = FunctionS _ (SerialS
      -- t), not SerialS t directly, so peel a function result if
      -- present.
      t' <- serialResultType "DebugWrap" body'
      return $ DebugWrapS t' midx args' body'

    -- Debug-trace is best-effort: an arg whose type the typemap
    -- can't infer (e.g. untyped passthrough into a remote-dispatch
    -- sub-manifold) is silently dropped rather than crashing the
    -- build. Same for passthrough/function args, which have no
    -- wire form to dump.
    debugWrapArgs :: SerializationState -> Int -> [Arg None] -> MorlocMonad [(Arg TypeM, SerialAST)]
    debugWrapArgs state m args = fmap catMaybes . forM args $ \(Arg i _) ->
      case Map.lookup i typemap of
        Nothing -> return Nothing
        Just _ -> do
          arg@(Arg _ tm) <- typeArg state i
          case tm of
            Native tf -> Just . (,) arg <$> Serial.makeSerialAST m lang tf
            Serial tf -> Just . (,) arg <$> Serial.makeSerialAST m lang tf
            Passthrough -> return Nothing
            Function _ _ -> return Nothing

    extractSerial :: TypeS -> Maybe TypeF
    extractSerial (SerialS tf) = Just tf
    extractSerial (FunctionS _ inner) = extractSerial inner
    extractSerial _ = Nothing

    typeArg ::
      SerializationState ->
      Int ->
      MorlocMonad (Arg TypeM)
    typeArg s i = case (s, Map.lookup i typemap) of
      (Serialized, Just (Right t)) -> do
        t' <- inferHeld t
        return $ Arg i (case t' of UnkF _ -> Passthrough; _ -> Serial t')
      (Serialized, Nothing) -> return $ Arg i Passthrough
      (Serialized, Just (Left t)) -> do
        MM.sayVVV $ "typeArg universal inference of unindexed type " <> pretty t
        t' <- inferTypeUniversal t
        return $ Arg i (Serial t')
      (Unserialized, Just (Right t)) -> do
        t' <- inferType t
        return $ Arg i (Native t')
      (Unserialized, Nothing) -> error "Bug: untyped non-passthrough value"
      (Unserialized, Just (Left t)) -> do
        MM.sayVVV $ "typeArg universal inference of unindexed type " <> pretty t
        t' <- inferTypeUniversal t
        return $ Arg i (Native t')

    makeTypemap :: Int -> MonoExpr -> Map.Map Int (Either Type (Indexed Type))
    makeTypemap _ (MonoLetVar t i) = Map.singleton i (Right t)
    makeTypemap parentIndex (MonoBndVar (B t) i) = Map.singleton i (Right (Idx parentIndex t))
    makeTypemap _ (MonoBndVar (C t) i) = Map.singleton i (Right t)
    makeTypemap _ (MonoManifold midx (manifoldBound -> ys) _ e) =
      Map.union (Map.fromList [(i, Left t) | (Arg i (Just t)) <- ys]) (makeTypemap midx e)
    makeTypemap parentIdx (MonoLet _ e1 e2) = Map.union (makeTypemap parentIdx e1) (makeTypemap parentIdx e2)
    makeTypemap parentIdx (MonoReturn e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoEval _ e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoDoBlock _ e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoCoerce _ _ e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoIntrinsic _ _ es) = Map.unionsWith mergeTypes (map (makeTypemap parentIdx) es)
    makeTypemap parentIdx (MonoIf cond thenE elseE) =
      Map.unionsWith mergeTypes [makeTypemap parentIdx cond, makeTypemap parentIdx thenE, makeTypemap parentIdx elseE]
    makeTypemap parentIdx (MonoLoop _ _ e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoLoopContinue es) = Map.unionsWith mergeTypes (map (makeTypemap parentIdx) es)
    -- A locally-defined function value (a closure) applied via 'LocalCallP j':
    -- record j's FUNCTION type from the head annotation. Without this the
    -- closure index has no typemap entry, so the arg machinery treats it as a
    -- serializable scalar and tries to serialize the closure (functions have no
    -- wire form). The head's 'Idx' carries the function type 'FunT ins out'.
    makeTypemap _ (MonoApp (MonoExe hg@(Idx idx _) (LocalCallP j)) es) =
      Map.unionsWith mergeTypes (Map.singleton j (Right hg) : map (makeTypemap idx) es)
    makeTypemap _ (MonoApp (MonoExe hg@(Idx idx _) (PapplyP j)) es) =
      Map.unionsWith mergeTypes (Map.singleton j (Right hg) : map (makeTypemap idx) es)
    makeTypemap _ (MonoApp (MonoExe (ann -> idx) _) es) = Map.unionsWith mergeTypes (map (makeTypemap idx) es)
    makeTypemap parentIdx (MonoApp e es) = Map.unionsWith mergeTypes (map (makeTypemap parentIdx) (e : es))
    makeTypemap _ (MonoPat (ann -> idx) app) = Map.unionsWith mergeTypes (map (makeTypemap idx) (toList app))
    makeTypemap parentIdx (MonoCacheBody _ _ _ e) = makeTypemap parentIdx e
    makeTypemap parentIdx (MonoDebugWrap _ _ e) = makeTypemap parentIdx e
    makeTypemap _ (MonoList (ann -> idx) _ es) = Map.unionsWith mergeTypes (map (makeTypemap idx) es)
    makeTypemap _ (MonoTuple (ann -> idx) (map snd -> es)) = Map.unionsWith mergeTypes (map (makeTypemap idx) es)
    makeTypemap _ (MonoRecord _ (ann -> idx) _ (map (snd . snd) -> es)) = Map.unionsWith mergeTypes (map (makeTypemap idx) es)
    -- A constructor's arguments are ordinary expressions and must be walked
    -- like any other container's. Falling to the catch-all leaves them
    -- unregistered, so a manifold built around one receives its arguments
    -- serialized while the body expects native values.
    makeTypemap _ (MonoVariant (ann -> idx) _ _ es) = Map.unionsWith mergeTypes (map (makeTypemap idx) es)
    makeTypemap _ _ = Map.empty

    mergeTypes :: Either Type (Indexed Type) -> Either Type (Indexed Type) -> Either Type (Indexed Type)
    mergeTypes (Right t) _ = Right t
    mergeTypes _ (Right t) = Right t
    mergeTypes x _ = x

    serializeS :: MDoc -> Int -> NativeExpr -> MorlocMonad SerialExpr
    serializeS _ m se = do
      refuseHostFunction m se
      SerializeS <$> Serial.makeWireSerialAST m lang (typeFof se) <*> pure se

    inferState :: MonoExpr -> SerializationState
    inferState (MonoApp MonoPoolCall {} _) = Serialized
    inferState (MonoApp MonoExe {} _) = Unserialized
    inferState (MonoPat {}) = Unserialized
    inferState (MonoApp (MonoManifold _ _ _ e) _) = inferState e
    inferState (MonoLet _ _ e) = inferState e
    inferState (MonoReturn e) = inferState e
    -- A function-valued manifold (non-empty bound args) is a first-class
    -- closure -- a NATIVE value, whatever its body does internally. Following
    -- into the body (as the saturated 'ManifoldFull' case must) would report
    -- 'Serialized' whenever an arm crosses a language boundary, driving a
    -- spurious closure reify at the let binding even though the closure is
    -- consumed locally. Agrees with 'unwrapLetDef', which keeps such a manifold
    -- whole for native-partial lowering.
    -- A Preserved manifold is one that must survive lowering as a real
    -- function -- it carries a user label, so codegen has to have something
    -- to wrap. That makes it a native value at its binding site for the same
    -- reason a closure is, whatever its body does internally. Reporting
    -- 'Serialized' here sends the binding down 'serialExpr', which strips the
    -- very manifold 'unwrapLetDef' just decided to keep (the keep-guard tests
    -- @m /= currentM@, and unwrapLetDef hands back the manifold's own index),
    -- and the label then has no manifold to attach to in either pool.
    inferState (MonoManifold _ form kind e)
      | kind == Preserved = Unserialized
      | isClosureForm form = Unserialized
      | otherwise = inferState e
    inferState (MonoIf _ thenE _) = inferState thenE
    inferState (MonoLoop _ _ e) = inferState e
    inferState MonoPoolCall {} = Unserialized
    inferState MonoBndVar {} = Unserialized
    inferState _ = Unserialized

{- | Unwrap structural MonoManifold/MonoReturn wrappers from a let definition.
MonoManifold contributes its index (for type lookups); MonoReturn is the
manifold's return semantics, which is meaningless in a let-binding context.

Manifolds tagged 'Preserved' carry observability hooks and survive the
strip -- the kind was set once at 'PolyManifold' construction in
'Express.hs' and threaded through 'Segment.hs'. The 'm /= currentM'
guard is the same self-wrap collision guard used in 'serialExpr'.

A function-valued manifold ('ManifoldPart'/'ManifoldPass' -- non-empty
bound args) is a first-class closure and also survives the strip: it must
reach 'lowerManifold' so the manifold becomes a standalone def and the
let-binding is materialized as its native partial (functools.partial /
std::bind / R closure). Stripping it would splice the lambda body inline
with its parameters unbound. 'ManifoldFull' (empty bound -- a saturated
call producing a value) keeps the strip.
-}
unwrapLetDef :: Int -> MonoExpr -> (Int, MonoExpr)
unwrapLetDef currentM orig@(MonoManifold m _ kind _)
  | kind == Preserved && m /= currentM = (m, orig)
unwrapLetDef currentM orig@(MonoManifold m form _ _)
  | isClosureForm form && m /= currentM = (m, orig)
unwrapLetDef _ (MonoManifold m _ _ (MonoReturn e)) = (m, e)
unwrapLetDef _ (MonoManifold m _ _ e) = (m, e)
unwrapLetDef m (MonoReturn e) = (m, e)
unwrapLetDef m e = (m, e)

naturalizeN :: MDoc -> Int -> Lang -> TypeF -> SerialExpr -> MorlocMonad NativeExpr
naturalizeN _ m lang t se =
  DeserializeN t <$> Serial.makeWireSerialAST m lang t <*> pure se

class IsSerializable a where
  asNode :: a -> RNode
  -- a let around all of the body, unlike the two below
  serialAround :: Int -> SerialExpr -> a -> a
  nativeAround :: Int -> NativeExpr -> a -> a
  serialLet :: Int -> SerialExpr -> a -> a
  nativeLet :: Int -> NativeExpr -> a -> a

instance IsSerializable SerialExpr where
  asNode = RS
  serialAround = SerialLetS
  nativeAround = nativeLetS
  -- When the body is a 'CacheBodyS', push the new let-binding inside
  -- the cache wrap so the wrapped computation (and its dependencies)
  -- runs only on a cache miss. This is critical for 'cache: true':
  -- without it, 'wireSerial.letWrap' inserts the manifold's
  -- deserialization lets AROUND the cache check, so the
  -- 'morloc.get_value' calls run unconditionally and defeat the
  -- point of caching.
  serialLet i se (CacheBodyS t resSa lbl m args inner) =
    CacheBodyS t resSa lbl m args (SerialLetS i se inner)
  -- Same push-in for 'DebugWrapS': lets MUST live inside the try
  -- frame so the catch block fires on deserialization failures, not
  -- just on body failures. If lets were hoisted outside, the wrap
  -- would silently never see exceptions raised by 'morloc.get_value'.
  serialLet i se (DebugWrapS t m args inner) =
    DebugWrapS t m args (SerialLetS i se inner)
  serialLet i se body = SerialLetS i se body
  nativeLet i ne (CacheBodyS t resSa lbl m args inner) =
    CacheBodyS t resSa lbl m args (nativeLetS i ne inner)
  nativeLet i ne (DebugWrapS t m args inner) =
    DebugWrapS t m args (nativeLetS i ne inner)
  nativeLet i ne body = nativeLetS i ne body

instance IsSerializable NativeExpr where
  asNode = RN
  serialAround = SerialLetN
  nativeAround = nativeLetN
  serialLet i se (DebugWrapN t m args inner) = DebugWrapN t m args (SerialLetN i se inner)
  serialLet i se body = SerialLetN i se body
  nativeLet i ne (DebugWrapN t m args inner) = DebugWrapN t m args (nativeLetN i ne inner)
  nativeLet i ne body = nativeLetN i ne body

type D a = (Map.Map Int Request, a)

-- | Read the variable a let only renames in place of the let's own, so that the
-- forms its uses need are asked of that variable, which may have them.
dropAliases :: SerialManifold -> MorlocMonad SerialManifold
dropAliases sm = snd <$> foldSerialManifoldM fm sm
  where
    defs = makeMonoidFoldDefault Set.empty Set.union
    fm =
      FoldManifoldM
        { opSerialManifoldM = monoidSerialManifold defs
        , opNativeManifoldM = monoidNativeManifold defs
        , opSerialExprM = serialAlias
        , opNativeExprM = nativeAlias
        , opSerialArgM = monoidSerialArg defs
        , opNativeArgM = monoidNativeArg defs
        }
    -- each tree comes with the variables its loops reassign, which an alias
    -- of one does not follow
    serialAlias e = case e of
      NativeLetS_ i _ (_, a) (cs, b) | Just j <- lasting cs =<< nativeTrivialVar a -> return (cs, renameSEWith True i j b)
      SerialLetS_ i (_, a) (cs, b) | Just j <- lasting cs =<< serialTrivialVar a -> return (cs, renameSEWith True i j b)
      LoopS_ _ ids _ -> first (Set.union (Set.fromList ids)) <$> monoidSerialExpr defs e
      _ -> monoidSerialExpr defs e
    nativeAlias e = case e of
      NativeLetN_ i _ (_, a) (cs, b) | Just j <- lasting cs =<< nativeTrivialVar a -> return (cs, renameNEWith True i j b)
      SerialLetN_ i (_, a) (cs, b) | Just j <- lasting cs =<< serialTrivialVar a -> return (cs, renameNEWith True i j b)
      _ -> monoidNativeExpr defs e
    lasting cs j = if Set.member j cs then Nothing else Just j

wireSerial :: Lang -> SerialManifold -> MorlocMonad SerialManifold
wireSerial lang sm0@(SerialManifold m0 _ _ _ _) = dropAliases sm0 >>= foldSerialManifoldM fm >>= nameUnpacked . snd
  where
    defs = makeMonoidFoldDefault Map.empty (Map.unionWith (<>))

    fm =
      FoldManifoldM
        { opSerialManifoldM = wireSerialManifold
        , opNativeManifoldM = wireNativeManifold
        , opSerialExprM = wireSerialExpr
        , opNativeExprM = wireNativeExpr
        , opSerialArgM = monoidSerialArg defs
        , opNativeArgM = monoidNativeArg defs
        }

    wireSerialManifold :: SerialManifold_ (D SerialExpr) -> MorlocMonad (D SerialManifold)
    wireSerialManifold (SerialManifold_ m _ form headForm (req, e)) =
      case loopCarriedTypes e of
        Nothing -> do
          let form' = afirst (specialize req) form
              req' = keepLate form' req (Map.map fst (manifoldToMap form'))
          e' <- letWrap m form' req e
          return (req', SerialManifold m lang form' headForm e')
        -- A native loop: a carried slot used only serially (a foreign-call
        -- argument) never records a native type, so 'prepareArg' gave it
        -- 'L PassthroughS'. Recover each carried slot's native type from the
        -- continue value that reassigns it, then patch the form so the slot
        -- carries its native type and force it 'NativeContent', so 'letWrap'
        -- deserializes the entry packet into the native 'nvarNamer' local the
        -- continue reassigns and the loop's per-iteration re-serialization reads
        -- (see the 'LoopS_' handler).
        Just carriedTM -> do
          let form1 = patchCarriedForm carriedTM form
              reqForced = foldr (\i -> Map.insert i NativeContent) req (Map.keys carriedTM)
              form' = afirst (specialize reqForced) form1
              req' = Map.map fst (manifoldToMap form')
          e' <- letWrap m form' reqForced e
          return (req', SerialManifold m lang form' headForm e')

    -- Native types of loop-carried slots, read positionally from the continue
    -- value that reassigns each slot. Requires the wired body (native leaves).
    carriedTypes :: LoopBody NativeExpr se b -> Maybe (Map.Map Int TypeF)
    carriedTypes body = Map.fromList . map (fmap typeFof) <$> firstContinue body

    -- 'carriedTypes' resolved on a manifold body spine; 'Nothing' if the body has
    -- no native loop. The loop sits on the spine ('addLoopWraps' makes it the
    -- whole body, possibly under structural wrappers).
    loopCarriedTypes :: SerialExpr -> Maybe (Map.Map Int TypeF)
    loopCarriedTypes (LoopS _ _ body) = carriedTypes body
    loopCarriedTypes (ReturnS x) = loopCarriedTypes x
    loopCarriedTypes (SerialLetS _ _ x) = loopCarriedTypes x
    loopCarriedTypes (NativeLetS _ _ x) = loopCarriedTypes x
    loopCarriedTypes (CacheBodyS _ _ _ _ _ x) = loopCarriedTypes x
    loopCarriedTypes (DebugWrapS _ _ _ x) = loopCarriedTypes x
    loopCarriedTypes _ = Nothing

    -- Make the continue-derived native type authoritative for every serial
    -- carried slot: recover the type of a serial-only slot (which 'prepareArg'
    -- left 'L PassthroughS') and override a stale base-occurrence type with the
    -- plain type the continue actually circulates. Function-typed slots
    -- (native-only closures, a carried suspension among them) are left alone.
    patchCarriedForm ::
      Map.Map Int TypeF ->
      ManifoldForm (Or TypeS TypeF) TypeS ->
      ManifoldForm (Or TypeS TypeF) TypeS
    patchCarriedForm carriedTM = afirst patch
      where
        patch i (L _) | Just tf <- Map.lookup i carriedTM, not (isFunF tf) = L (SerialS tf)
        patch _ orT = orT
        isFunF (FunF {}) = True
        isFunF _ = False

    wireNativeManifold :: NativeManifold_ (D NativeExpr) -> MorlocMonad (D NativeManifold)
    wireNativeManifold (NativeManifold_ m _ _ form (req, e)) = do
      -- A closure captures values, never packets: a capture is part of the
      -- closure's wire form (reified with it, handed back to its body by the
      -- home pool's dispatch), and only a native value has one. A recursion's
      -- native entry is called with one value per argument ('RecCallP'
      -- below). A body that needs the packet, for a call into another pool,
      -- serializes the value when it runs ('letWrap'), once per run.
      nativeEntry <- elem m . Map.elems <$> MM.gets stateNativeRecEntries
      let form0 = if isClosureForm form || nativeEntry then afirst (const nativeCapture) form else form
          form' = afirst (specialize req) form0
          made = Map.map fst (manifoldToMap form')
          req' = if nativeEntry then made else keepLate form' req made
      e' <- letWrap m form' req e
      return (req', nativeManifold m lang form' e')
      where
        nativeCapture (LR _ t) = R t
        nativeCapture (L (SerialS t)) = R t
        nativeCapture o = o

    wireSerialExpr (LetVarS_ t i) = return (Map.singleton i SerialContent, LetVarS t i)
    wireSerialExpr (BndVarS_ t i) = return (Map.singleton i SerialContent, BndVarS t i)
    wireSerialExpr (AppPoolS_ t p@(PoolCall _ _ _ pargs) args) = do
      let req1 = Map.unionsWith (<>) (map fst args)
          req2 = Map.fromList [(i, requestOf tm) | Arg i tm <- pargs]
          req3 = Map.unionWith (<>) req1 req2
      return (req3, AppPoolS t p (map snd args))
    wireSerialExpr (AppRecS_ t mid args) = do
      let req = Map.unionsWith (<>) (map fst args)
      return (req, AppRecS t mid (map snd args))
    wireSerialExpr (AppForeignRecS_ t mid socket args) = do
      let req = Map.unionsWith (<>) (map fst args)
      return (req, AppForeignRecS t mid socket (map snd args))
    wireSerialExpr (SerialLetS_ i (req1, se1) (req2, se2)) =
      (,) (Map.unionWith (<>) req1 req2) <$> bindSerial (asked i req2) i se1 se2
    wireSerialExpr (NativeLetS_ i _ (req1, ne1) (req2, se2)) =
      (,) (Map.unionWith (<>) req1 req2) <$> bindNative (asked i req2) i ne1 se2
    -- Native-loop reconciliation. The default 'monoidSerialExpr' rebuilds a
    -- 'LoopS' body verbatim, skipping the serial<->native wiring the other cases
    -- get. Three fixes:
    --   (c) an internal 'LoopSLet' consumed natively downstream (a foreign-call
    --       result destructured by a '.0'/'.1' projection) is naturalized,
    --       mirroring the non-loop 'SerialLetS_' reconciliation.
    --   (b) a carried slot used serially (a foreign-call argument, read by index
    --       's<i>') is stale after the first iteration -- the entry packet is
    --       never reassigned. Re-serialize the CURRENT native value at the top of
    --       every iteration ('LoopSLet i (serialize (BndVarN i))'), shadowing the
    --       entry packet so the index-based foreign-call read is fresh. The
    --       carried native type comes from the continue value that reassigns the
    --       slot ('wireSerialManifold' patches the form + forces 'letWrap' so the
    --       'nvarNamer' local actually exists).
    --   (a) force every carried slot 'NativeContent' so 'letWrap' deserializes
    --       each entry packet into that native local.
    wireSerialExpr (LoopS_ t ids body) = do
      (mergedReq, body') <- wireLoop RLS body
      -- (a) force every carried slot 'NativeContent' so 'letWrap' deserializes
      -- each entry packet into the native local the continue reassigns.
      let req' = Map.union (Map.fromList [(i, NativeContent) | i <- ids]) mergedReq
      return (req', LoopS t ids body')
    wireSerialExpr e = monoidSerialExpr defs e

    -- Wire a loop body (serial 'LoopS' or native 'LoopN'), returning the
    -- merged request map of its leaves and the rewired body. The default
    -- 'monoidSerialExpr' would rebuild a loop body verbatim, skipping the
    -- serial<->native wiring the other cases get. Two fixes:
    --   (c) an internal 'LoopSLet' consumed natively downstream (a foreign-call
    --       result destructured by a '.0'/'.1' projection) is naturalized,
    --       mirroring the non-loop 'SerialLetS_' reconciliation.
    --   (b) a carried slot used serially (a foreign-call argument, read by index
    --       's<i>') is stale after the first iteration. Re-serialize the CURRENT
    --       native value at the top of every iteration ('LoopSLet i (serialize
    --       (BndVarN i))'). The carried native type comes from the continue
    --       value that reassigns the slot.
    -- The caller forces the carried slots native where they are bound.
    wireLoop ::
      MFunctor b =>
      (LoopBody NativeExpr SerialExpr b -> RNode) ->
      LoopBody (D NativeExpr) (D SerialExpr) (D b) ->
      MorlocMonad (Map.Map Int Request, LoopBody NativeExpr SerialExpr b)
    wireLoop node body = do
      (mergedReq, body') <- wireLoopBody body
      let carriedTM = maybe Map.empty id (carriedTypes body')
          serialUsed = [(i, r) | i <- Map.keys carriedTM, let r = asksSerial (asked i mergedReq), r /= Never]
      -- (b) Re-serialize each serially-used carried slot from its CURRENT native
      -- value at the top of every iteration, shadowing the stale entry packet: the
      -- foreign call reads its args by index 's<i>' (see the loop-carry lowering
      -- in Grammars/Translator/Generic.hs 'lcMakeLoop'), so the packet must be
      -- refreshed from the reassigned 'nvarNamer' local.
      body'' <-
        foldlM
          ( \b (i, r) ->
              let tf = carriedTM Map.! i
                  placed se
                    | r == Late, convertsLate conv (node b) = placeLoopConversion node conv b
                    | otherwise = LoopSLet i se b
                    where conv = Conversion i tf (Right se)
               in placed <$> serializeS "loop-reserialize" m0 tf (bndVarN tf i KeptRead)
          )
          body'
          serialUsed
      return (mergedReq, body'')
      where
        serialInner (SerialS tf) = Just tf
        serialInner (FunctionS _ (SerialS tf)) = Just tf
        serialInner _ = Nothing

        -- Wire the loop body bottom-up, returning the merged request map of the
        -- subtree alongside the rewired body (so a 'LoopSLet's downstream request
        -- is the child's returned map -- no per-node re-fold). (c) An internal
        -- 'LoopSLet' consumed natively downstream is naturalized, mirroring the
        -- non-loop 'SerialLetS_' reconciliation.
        wireLoopBody (LoopIf (rc, ne) tb eb) = do
          (rt, tb') <- wireLoopBody tb
          (re, eb') <- wireLoopBody eb
          return (Map.unionsWith (<>) [rc, Map.map later rt, Map.map later re], LoopIf ne tb' eb')
        -- Native->serial reconciliation (mirrors the non-loop 'NativeLetS_', and
        -- the opposite of the 'LoopSLet' naturalize above): a native loop-local
        -- consumed serially downstream -- e.g. a destructured tuple component
        -- ('.0'/'.1' of a carried tuple) passed to a foreign-call leaf, which the
        -- emitter reads by index 's<i>' -- needs a serial form bound at its own
        -- (branch-local) scope. It cannot be hoisted to the loop top like a
        -- carried slot ('serialUsed'), because the local does not exist there.
        wireLoopBody (LoopNLet i (rn, ne) b) = do
          (rb, b') <- wireLoopBody b
          let tf = typeFof ne
          leaf <- case asked i rb of
            Request _ Never -> return (loopNLet i ne b')
            -- a function value has no wire form
            _ | not (notFunction tf) -> return (loopNLet i ne b')
            Request Never Now -> (\se -> LoopSLet i se b') <$> serializeS "loop-nat-to-ser" m0 tf ne
            Request _ r -> do
              sv <- serializeS "loop-nat-to-ser" m0 tf (letVarN tf i KeptRead)
              return . loopNLet i ne $
                if r == Late && convertsLate (Conversion i tf (Right sv)) (node b')
                  then placeLoopConversion node (Conversion i tf (Right sv)) b'
                  else LoopSLet i sv b'
          return (Map.unionWith (<>) rn rb, leaf)
        wireLoopBody (LoopSLet i (rs, se) b) = do
          (rb, b') <- wireLoopBody b
          leaf <- case (asked i rb, serialInner (typeSof se)) of
            (Request n r, Just tf) | n /= Never -> do
              ast <- Serial.makeWireSerialAST m0 lang tf
              let ne = DeserializeN tf ast (LetVarS (Just tf) i)
                  conv = Conversion i tf (Left ne)
              return $
                if n == Late && notFunction tf && convertsLate conv (node b')
                  then LoopSLet i se (placeLoopConversion node conv b')
                  else
                    if r == Never
                      then loopNLet i (DeserializeN tf ast se) b'
                      else LoopSLet i se (loopNLet i ne b')
            _ -> return (LoopSLet i se b')
          return (Map.unionWith (<>) rs rb, leaf)
        wireLoopBody (LoopBase (rb, x)) = return (rb, LoopBase x)
        wireLoopBody (LoopContinue nes) =
          return (Map.unionsWith (<>) (map (fst . snd) nes), LoopContinue (map (fmap snd) nes))

    wireNativeExpr ::
      NativeExpr_ (D NativeManifold) (D SerialExpr) (D NativeExpr) (D SerialArg) (D NativeArg) ->
      MorlocMonad (D NativeExpr)
    wireNativeExpr (LetVarN_ t i r o) = return (Map.singleton i NativeContent, LetVarON t i r o)
    wireNativeExpr (BndVarN_ t i r o) = return (Map.singleton i NativeContent, BndVarON t i r o)
    -- A function value applied through its index is a native use of that
    -- variable: a closure that arrived as a packet (a parameter of function
    -- type, reflected from another pool) must be deserialized before the
    -- call, exactly as a variable read would have it.
    wireNativeExpr (AppExeN_ t exe@(LocalCallP i) (unzip -> (reqs, es))) =
      return (Map.unionsWith (<>) (Map.singleton i NativeContent : reqs), AppExeN t exe es)
    wireNativeExpr (AppExeN_ t exe@(PapplyP i) (unzip -> (reqs, es))) =
      return (Map.unionsWith (<>) (Map.singleton i NativeContent : reqs), AppExeN t exe es)
    wireNativeExpr (SerialLetN_ i (req1, se1) (req2, ne2)) =
      (,) (Map.unionWith (<>) req1 req2) <$> bindSerial (asked i req2) i se1 ne2
    wireNativeExpr (NativeLetN_ i _ (req1, ne1) (req2, ne2)) =
      (,) (Map.unionWith (<>) req1 req2) <$> bindNative (asked i req2) i ne1 ne2
    -- A native loop's carried locals are bound by the loop itself, so they
    -- leave the request map here; what the loop asks of the enclosing scope
    -- is what its initializers read.
    wireNativeExpr (LoopN_ t _ starts body) = do
      let fresh = map fst starts
      (mergedReq, body') <- wireLoop RLN body
      let initReq = Map.unionsWith (<>) (map (fst . snd) starts)
          req' = Map.unionWith (<>) initReq (foldr Map.delete mergedReq fresh)
      return (req', loopN t (map (second snd) starts) body')
    wireNativeExpr (DoBlockN_ t (req, e)) = return (Map.map later req, DoBlockN t e)
    wireNativeExpr (IfN_ t cm (rc, c) (ra, a) (rb, b)) =
      return (Map.unionsWith (<>) [rc, Map.map later ra, Map.map later rb], IfNC t cm c a b)
    wireNativeExpr e = monoidNativeExpr defs e

    asked :: Int -> Map.Map Int Request -> Request
    asked = Map.findWithDefault (Request Never Never)

    -- What a manifold asks of its scope is late if its body asks it late.
    -- A closure needs its captures when it is built, whatever its body does.
    keepLate :: ManifoldForm a b -> Map.Map Int Request -> Map.Map Int Request -> Map.Map Int Request
    keepLate form inner = Map.mapWithKey $ \i r -> maybe r (meet r) (Map.lookup i inner)
      where
        meet (Request n0 s0) (Request n1 s1) =
          Request (if isClosureForm form then n0 else keep n0 n1) (keep s0 s1)
        keep Now Late = Late
        keep a _ = a

    specialize :: Map.Map Int Request -> Int -> Or TypeS TypeF -> Or TypeS TypeF
    specialize req i r = case (Map.lookup i req, r) of
      -- A native-only arg (no serial side) -- e.g. a captured function value,
      -- which has no wire form -- must stay native regardless of the request.
      -- Downgrading it to Passthrough would make a later pass try to serialize
      -- the closure.
      (_, R t) -> R t
      (Nothing, _) -> L PassthroughS
      (Just (Request Never _), LR t _) -> L t
      (Just (Request _ Never), LR _ t) -> R t
      _ -> r

    letWrap ::
      (MFunctor e, IsSerializable e, HasRequest t, MayHaveTypeF t) =>
      Int ->
      ManifoldForm (Or TypeS TypeF) t ->
      Map.Map Int Request ->
      e ->
      MorlocMonad e
    letWrap m form0 req0 e0 = do
      foldlM wrapAsNeeded e0 (Map.toList req0)
      where
        formMap = manifoldToMap form0

        wrapAsNeeded :: (MFunctor e, IsSerializable e) => e -> (Int, Request) -> MorlocMonad e
        wrapAsNeeded e (i, req) = case Map.lookup i formMap of
          Just (Request Now Never, Just t)
            | asksSerial req /= Never -> do
                sv <- serializeS "wan 1" m t (bndVarN t i KeptRead)
                let conv = Conversion i t (Right sv)
                return $
                  if asksSerial req == Late && convertsLate conv (asNode e)
                    then placeConversion conv e
                    else serialLet i sv e
          Just (Request Never Now, Just t)
            | asksNative req /= Never -> do
                ast <- Serial.makeWireSerialAST m lang t
                let ne = DeserializeN t ast (BndVarS (Just t) i)
                    conv = Conversion i t (Left ne)
                return $
                  if asksNative req == Late && notFunction t && convertsLate conv (asNode e)
                    then placeConversion conv e
                    else nativeLet i ne e
          _ -> return e

    notFunction :: TypeF -> Bool
    notFunction (FunF {}) = False
    notFunction _ = True

    -- Bind a serial value for a body that asks these forms of it.
    bindSerial ::
      (MFunctor e, IsSerializable e) => Request -> Int -> SerialExpr -> e -> MorlocMonad e
    bindSerial req i se body
      | asksNative req == Never = return (serialAround i se body)
      | otherwise = do
          tf <- case typeSof se of
            SerialS t -> return t
            FunctionS _ (SerialS t) -> return t
            _ -> MM.throwCompilerBug "a let of a packet with no type is read natively"
          ast <- Serial.makeWireSerialAST m0 lang tf
          let ne = DeserializeN tf ast (LetVarS (Just tf) i)
              conv = Conversion i tf (Left ne)
          return $
            if asksNative req == Late && notFunction tf && convertsLate conv (asNode body)
              then serialAround i se (placeConversion conv body)
              else
                if asksSerial req == Never
                  then nativeAround i (DeserializeN tf ast se) body
                  else serialAround i se (nativeAround i ne body)

    -- Bind a native value for a body that asks these forms of it.
    bindNative ::
      (MFunctor e, IsSerializable e) => Request -> Int -> NativeExpr -> e -> MorlocMonad e
    bindNative req i ne body = case req of
      Request _ Never -> return (nativeAround i ne body)
      Request Never Now -> (\sv -> serialAround i sv body) <$> serializeS "b" m0 tf ne
      _ -> do
        sv <- serializeS "b" m0 tf (letVarN tf i KeptRead)
        let conv = Conversion i tf (Right sv)
        return . nativeAround i ne $
          if asksSerial req == Late && convertsLate conv (asNode body)
            then placeConversion conv body
            else serialAround i sv body
      where
        tf = typeFof ne

    manifoldToMap ::
      (HasRequest t, MayHaveTypeF t) =>
      ManifoldForm (Or TypeS TypeF) t ->
      Map.Map Int (Request, Maybe TypeF)
    manifoldToMap form = f form
      where
        -- 'typeMofRs' splits an argument carried in both forms ('LR') into a
        -- serial and a native entry under the same index. Combining them is
        -- what tells a caller the manifold wants both: keeping only the last
        -- reports one form, and the caller then passes one argument where the
        -- callee's signature declares two.
        combineRequest (r1, t1) (r2, t2) = (r1 <> r2, maybe t2 Just t1)
        mapRequestFromXs xs = Map.fromListWith combineRequest [(i, (requestOf t, mayHaveTypeF t)) | (Arg i t) <- typeMofRs xs]
        mapRequestFromYs ys = Map.fromListWith combineRequest [(i, (requestOf t, mayHaveTypeF t)) | (Arg i t) <- ys]

        f (ManifoldFull xs) = mapRequestFromXs xs
        f (ManifoldPass ys) = mapRequestFromYs ys
        f (ManifoldPart xs ys) = Map.union (mapRequestFromXs xs) (mapRequestFromYs ys)

    serializeS :: MDoc -> Int -> TypeF -> NativeExpr -> MorlocMonad SerialExpr
    serializeS _ m t se = do
      refuseHostFunction m se
      SerializeS <$> Serial.makeWireSerialAST m lang t <*> pure se

-- | When a form of a variable is read: never, only where the expression may
-- not run (in a suspension or an arm of a conditional), or surely.
data Ask = Never | Late | Now
  deriving (Ord, Eq, Show)

-- | The forms of a variable that an expression reads.
data Request = Request {asksNative :: Ask, asksSerial :: Ask}
  deriving (Ord, Eq, Show)

pattern NativeContent, SerialContent :: Request
pattern NativeContent = Request Now Never
pattern SerialContent = Request Never Now

class HasRequest a where
  requestOf :: a -> Request

instance HasRequest TypeM where
  requestOf Passthrough = SerialContent
  requestOf (Serial _) = SerialContent
  requestOf (Native _) = NativeContent
  requestOf (Function _ _) = NativeContent

instance HasRequest SerialExpr where
  requestOf _ = SerialContent

instance HasRequest NativeExpr where
  requestOf _ = NativeContent

instance HasRequest SerialArg where
  requestOf _ = SerialContent

instance HasRequest NativeArg where
  requestOf _ = NativeContent

instance HasRequest TypeS where
  requestOf _ = SerialContent

instance HasRequest TypeF where
  requestOf _ = NativeContent

instance Semigroup Request where
  Request a b <> Request c d = Request (max a c) (max b d)

-- | A request made where its expression may not run.
later :: Request -> Request
later (Request a b) = Request (min Late a) (min Late b)

-- | A conversion of a variable to its other form, with the type of its value.
data Conversion = Conversion
  { convVar :: Int
  , convType :: TypeF
  , convTo :: Either NativeExpr SerialExpr
  }

-- | Convert a variable in each suspension and conditional arm that reads the
-- form, and nowhere else: a conversion can fail, and is work only its reader
-- needs (EVAL-4). A loop that reads the form of a variable from outside it
-- converts once, before the loop.
placeConversion :: MFunctor a => Conversion -> a -> a
placeConversion conv = place
  where
    i = convVar conv

    place :: MFunctor b => b -> b
    place = mgatedMap gate step

    gate = defaultValue
      { gateNativeExpr = not . stops . RN
      , gateSerialExpr = not . stops . RS
      , gateNativeManifold = \(NativeManifold _ _ form _) -> entered form
      , gateSerialManifold = \(SerialManifold _ _ form _ _) -> entered form
      }
    stops n = bindsForm conv n || case n of
      RN DoBlockN {} -> True
      RN IfN {} -> True
      RN LoopN {} -> True
      RS LoopS {} -> True
      _ -> False
    -- a closure is given a value, never a packet
    entered :: ManifoldForm a b -> Bool
    entered form = isRight (convTo conv) || not (isClosureForm form)

    step = defaultValue
      { mapNativeExpr = stepN
      , mapSerialExpr = stepS
      , mapNativeManifold = \n@(NativeManifoldM m l md form e) -> if entered form then NativeManifoldM m l md (afirst given form) e else n
      , mapSerialManifold = \n@(SerialManifold m l form h e) -> if entered form then SerialManifold m l (afirst given form) h e else n
      }
    -- a manifold is given the form the variable has, and converts it inside
    given j r
      | j /= i = r
      | otherwise = case (convTo conv, r) of
          (Right _, L (SerialS _)) -> R (convType conv)
          (Right _, LR _ t) -> R t
          -- a packet no one reads is not made
          (Right _, L PassthroughS) -> R (convType conv)
          (Left _, R t) -> L (SerialS t)
          (Left _, LR t _) -> L t
          _ -> r

    bindN = either (nativeLetN i) (SerialLetN i) (convTo conv)
    bindS = either (nativeLetS i) (SerialLetS i) (convTo conv)
    stepN e = case e of
      DoBlockN t b -> DoBlockN t (regionN b)
      IfNC t cm c a b -> IfNC t cm (place c) (regionN a) (regionN b)
      LoopNS t sl starts body
        | readsForm conv True (RLN body) -> bindN e
        | otherwise -> LoopNS t sl (map (second place) starts) (placeLoopConversion RLN conv body)
      _ -> e
    stepS e = case e of
      LoopS t ids body
        | readsForm conv True (RLS body) -> bindS e
        | otherwise -> LoopS t ids (placeLoopConversion RLS conv body)
      _ -> e
    regionN b
      | readsForm conv False (RN b) = bindN b
      | otherwise = place b

-- | A variable unpacked in several regions is a local of its own in each.
nameUnpacked :: SerialManifold -> MorlocMonad SerialManifold
nameUnpacked sm = do
  seen <- MM.liftIO (newIORef Set.empty)
  let own :: MFunctor a => (Int -> NativeExpr -> a -> a) -> Int -> NativeExpr -> a -> MorlocMonad a
      own bind i a b = ownWith (nativeReadsAs i) bind i a b

      ownWith :: (Int -> a -> a) -> (Int -> NativeExpr -> a -> a) -> Int -> NativeExpr -> a -> MorlocMonad a
      ownWith renamed bind i a b
        | DeserializeN _ _ x <- a, serialTrivialVar x == Just i = do
            again <- Set.member i <$> MM.liftIO (readIORef seen)
            MM.liftIO (modifyIORef' seen (Set.insert i))
            if again
              then (\j -> bind j a (renamed j b)) <$> MM.getCounter
              else return (bind i a b)
        | otherwise = return (bind i a b)

      loopBody :: MFunctor b => LoopBody NativeExpr SerialExpr b -> MorlocMonad (LoopBody NativeExpr SerialExpr b)
      loopBody body = case body of
        LoopIf c a b -> LoopIf c <$> loopBody a <*> loopBody b
        LoopNLetB i bd a b -> do
          b' <- loopBody b
          let inLoop j = trimap (nativeReadsAs i j) (nativeReadsAs i j) (nativeReadsAs i j)
          ownWith inLoop (\j x y -> LoopNLetB j bd x y) i a b'
        LoopSLet i a b -> LoopSLet i a <$> loopBody b
        LoopBase _ -> return body
        LoopContinue _ -> return body

      defs = makeMonoidFoldDefault () (\_ _ -> ())
      serialNode e = do
        (_, e') <- monoidSerialExpr defs e
        (,) () <$> case e' of
          NativeLetBS i bd a b -> own (\j -> NativeLetBS j bd) i a b
          LoopS t ids body -> LoopS t ids <$> loopBody body
          _ -> return e'
      nativeNode e = do
        (_, e') <- monoidNativeExpr defs e
        (,) () <$> case e' of
          NativeLetBN i bd a b -> own (\j -> NativeLetBN j bd) i a b
          LoopNS t sl starts body -> LoopNS t sl starts <$> loopBody body
          _ -> return e'
  snd
    <$> foldSerialManifoldM
      FoldManifoldM
        { opSerialManifoldM = monoidSerialManifold defs
        , opNativeManifoldM = monoidNativeManifold defs
        , opSerialExprM = serialNode
        , opNativeExprM = nativeNode
        , opSerialArgM = monoidSerialArg defs
        , opNativeArgM = monoidNativeArg defs
        }
      sm

-- | Read another local wherever the native form of a variable is read; reads
-- of its serial form stay.
nativeReadsAs :: MFunctor a => Int -> Int -> a -> a
nativeReadsAs i j = mmap defaultValue
  { mapNativeExpr = inNative
  , mapSerialExpr = inSerial
  , mapNativeManifold = \(NativeManifoldM m l md form e) -> NativeManifoldM m l md (inForm form) e
  , mapSerialManifold = \(SerialManifold m l form h e) -> SerialManifold m l (inForm form) h e
  }
  where
    ri k = if k == i then j else k
    inNative e = case e of
      LetVarON t k r o -> LetVarON t (ri k) r o
      BndVarON t k r o -> BndVarON t (ri k) r o
      AppExeN t exe xs -> AppExeN t (inExe exe) xs
      ExeN t exe -> ExeN t (inExe exe)
      DebugWrapN t m args b -> DebugWrapN t m [(typed a, ast) | (a, ast) <- args] b
      _ -> e
    inExe exe = case exe of
      LocalCallP k -> LocalCallP (ri k)
      PapplyP k -> PapplyP (ri k)
      _ -> exe
    inSerial e = case e of
      AppPoolS t (PoolCall m sock f ctx) xs -> AppPoolS t (PoolCall m sock f (map typed ctx)) xs
      CacheBodyS t sa lbl m args b -> CacheBodyS t sa lbl m [(typed a, ast) | (a, ast) <- args] b
      DebugWrapS t m args b -> DebugWrapS t m [(typed a, ast) | (a, ast) <- args] b
      _ -> e
    typed (Arg k t) = Arg (if asksNative (requestOf t) == Now then ri k else k) t
    inForm :: ManifoldForm (Or TypeS TypeF) c -> ManifoldForm (Or TypeS TypeF) c
    inForm form = case form of
      ManifoldFull xs -> ManifoldFull (concatMap byForm xs)
      ManifoldPart xs ys -> ManifoldPart (concatMap byForm xs) ys
      ManifoldPass ys -> ManifoldPass ys
    byForm a@(Arg k t)
      | k /= i = [a]
      | otherwise = case t of
          R x -> [Arg j (R x)]
          LR x y -> [Arg i (L x), Arg j (R y)]
          L _ -> [a]

-- | 'placeConversion' for the body of a loop, whose arms are regions too.
placeLoopConversion ::
  MFunctor b => (LoopBody NativeExpr SerialExpr b -> RNode) -> Conversion -> LoopBody NativeExpr SerialExpr b -> LoopBody NativeExpr SerialExpr b
placeLoopConversion node conv = go
  where
    place :: MFunctor c => c -> c
    place = placeConversion conv
    go body
      | bindsForm conv (node body) = body
      | otherwise = case body of
          LoopIf c a b -> LoopIf (place c) (arm a) (arm b)
          LoopNLetB j bd x b -> LoopNLetB j bd (place x) (go b)
          LoopSLet j x b -> LoopSLet j (place x) (go b)
          LoopBase x -> LoopBase (place x)
          LoopContinue xs -> LoopContinue (map (second place) xs)
    arm b
      | readsForm conv False (node b) = either (loopNLet i) (LoopSLet i) (convTo conv) b
      | otherwise = go b
    i = convVar conv

-- | Whether a node binds the form a conversion makes, so that what it holds
-- reads that one.
bindsForm :: Conversion -> RNode -> Bool
bindsForm (Conversion i _ (Right _)) n = case n of
  RS (SerialLetS j _ _) -> i == j
  RN (SerialLetN j _ _) -> i == j
  RLS (LoopSLet j _ _) -> i == j
  RLN (LoopSLet j _ _) -> i == j
  _ -> False
bindsForm (Conversion i _ (Left _)) n = case rnodeLet n of
  Just (j, _, _) -> i == j
  _ -> False

-- | Whether a tree reads the form a conversion makes: anywhere, or only where
-- it surely runs.
readsForm :: Conversion -> Bool -> RNode -> Bool
readsForm conv@(Conversion i _ to) anywhere = go
  where
    native = isLeft to
    go n
      | bindsForm conv n = False
      | otherwise = readsHere n || any go (children n)
    readsHere n = case n of
      RS (LetVarS _ j) -> not native && i == j
      RS (BndVarS _ j) -> not native && i == j
      RN (LetVarN _ j _) -> native && i == j
      RN (BndVarN _ j _) -> native && i == j
      RN (AppExeN _ (LocalCallP j) _) -> native && i == j
      RN (AppExeN _ (PapplyP j) _) -> native && i == j
      RS (AppPoolS _ (PoolCall _ _ _ ctx) _) ->
        or [(if native then asksNative else asksSerial) (requestOf t) == Now | Arg j t <- ctx, i == j]
      RNM (NativeManifold _ _ form _) | native, isClosureForm form -> i `elem` [j | Arg j _ <- typeMofForm form]
      _ -> False
    children n = case n of
      RN (DoBlockN _ _) | not anywhere -> []
      RN (IfN _ c _ _) | not anywhere -> [RN c]
      RLS (LoopIf c _ _) | not anywhere -> [RN c]
      RLN (LoopIf c _ _) | not anywhere -> [RN c]
      RNM (NativeManifold _ _ form _) | native, isClosureForm form -> []
      _ -> filter (not . isUse) (rnodeChildren n)
    isUse (RUse _) = True
    isUse _ = False

-- | The most conversions one run of a tree makes once 'placeConversion' has
-- placed them, where a suspension that is not the argument of a @try may run
-- more than once.
conversionsMade :: Conversion -> RNode -> Int
conversionsMade conv = go
  where
    go n
      | bindsForm conv n = 0
      | otherwise = case n of
          RN (IntrinsicN _ IntrTry _ [DoBlockN _ b]) -> region (RN b)
          RN (DoBlockN _ b) -> 2 * region (RN b)
          RN (IfN _ c a b) -> go (RN c) + max (region (RN a)) (region (RN b))
          RLS (LoopIf c a b) -> go (RN c) + max (region (RLS a)) (region (RLS b))
          RLN (LoopIf c a b) -> go (RN c) + max (region (RLN a)) (region (RLN b))
          RN (LoopN _ starts body) -> sum (map (go . RN . snd) starts) + loop (RLN body)
          RS (LoopS _ _ body) -> loop (RLS body)
          _ -> sum (map go (rnodeChildren n))
    region n = if readsForm conv False n then 1 else go n
    loop n = if readsForm conv True n then 1 else 0

-- | Whether to convert a variable where the form is read, not where the
-- variable is bound: where that adds no conversion.
convertsLate :: Conversion -> RNode -> Bool
convertsLate conv n = conversionsMade conv n <= 1

data SerializationState = Serialized | Unserialized
  deriving (Show, Eq, Ord)

-- | A body whose value is returned, after any lets it binds first.
endsInReturn :: MonoExpr -> Bool
endsInReturn (MonoReturn _) = True
endsInReturn (MonoLet _ _ e2) = endsInReturn e2
endsInReturn (MonoDebugWrap _ _ e) = endsInReturn e
-- A loop's value is the manifold's result: every base leaf breaks out with it.
endsInReturn (MonoLoop {}) = True
endsInReturn _ = False

-- | A function made by host code has no wire form, and placement keeps it in
-- its pool (HOST-9); serializing one here is a fault of the compiler.
refuseHostFunction :: Int -> NativeExpr -> MorlocMonad ()
refuseHostFunction m e = case e of
  BndVarN _ i _ -> refuseHostVar m i
  LetVarN _ i _ -> refuseHostVar m i
  TupleN _ xs -> mapM_ (refuseHostFunction m) xs
  ListN _ _ xs -> mapM_ (refuseHostFunction m) xs
  RecordN _ _ _ rs -> mapM_ (refuseHostFunction m . snd) rs
  VariantN _ _ _ xs -> mapM_ (refuseHostFunction m) xs
  IfN _ _ a b -> refuseHostFunction m a >> refuseHostFunction m b
  CoerceN _ _ x -> refuseHostFunction m x
  EvalN _ x -> refuseHostFunction m x
  NativeLetN _ _ x -> refuseHostFunction m x
  SerialLetN _ _ x -> refuseHostFunction m x
  ReturnN x -> refuseHostFunction m x
  DoBlockN _ x -> refuseHostFunction m x
  DebugWrapN _ _ _ x -> refuseHostFunction m x
  MapOptionalN _ _ _ x -> refuseHostFunction m x
  IntrinsicN _ _ _ xs -> mapM_ (refuseHostFunction m) xs
  NativeToWireN _ _ x -> refuseHostFunction m x
  ManN {} -> return ()
  LoopN {} -> return ()
  AppExeN {} -> return ()
  PatN {} -> return ()
  DeserializeN {} -> return ()
  WireToNativeN {} -> return ()
  ExeN {} -> return ()
  LogN {} -> return ()
  RealN {} -> return ()
  IntN {} -> return ()
  StrN {} -> return ()
  EnumN {} -> return ()
  NullN {} -> return ()

refuseHostVar :: Int -> Int -> MorlocMonad ()
refuseHostVar m i = do
  hostArgs <- MM.gets stateHostFunctionArgs
  CM.when (Set.member i hostArgs) $
    MM.throwCompilerBugAt m
      "a function made by host code would be serialized here; placement keeps such a function in its pool (HOST-9)"

-- | The variable an expression names, if it is one.
monoVarIndex :: MonoExpr -> Maybe Int
monoVarIndex (MonoBndVar _ i) = Just i
monoVarIndex (MonoLetVar _ i) = Just i
monoVarIndex _ = Nothing

-- | Every variable named anywhere in an expression, captures included.
varsIn :: MonoExpr -> [Int]
varsIn e = concatMap here (subExprs e)
  where
    here (MonoBndVar _ i) = [i]
    here (MonoLetVar _ i) = [i]
    here (MonoManifold _ form _ _) = [i | Arg i _ <- manifoldContext form]
    here (MonoPoolCall _ _ _ _ ctx) = [i | Arg i _ <- ctx]
    here (MonoCacheBody _ _ args _) = [i | Arg i _ <- args]
    here (MonoDebugWrap _ args _) = [i | Arg i _ <- args]
    here (MonoExe _ (LocalCallP i)) = [i]
    here (MonoExe _ (PapplyP i)) = [i]
    here _ = []

-- | The names a set of variables is also bound to: a let of one of them, or
-- a manifold applied to one of them, directly or through a let-bound name.
aliases :: MonoExpr -> Set.Set Int -> Set.Set Int
aliases body s0 = go s0
  where
    lets = letManifolds body
    step s = Set.union s . Set.fromList $ concatMap (more s) (subExprs body)
    more s (MonoLet j rhs _) | Just i <- monoVarIndex rhs, Set.member i s = [j]
    more s (MonoApp (MonoManifold _ form _ _) args) = bound s form args
    more s (MonoApp (MonoExe _ (LocalCallP w)) args) | Just form <- Map.lookup w lets = bound s form args
    more _ _ = []
    bound s form args =
      [j | (Arg j _, a) <- zipPrefix (manifoldBound form) args, Just i <- [monoVarIndex a], Set.member i s]
    go s = let s' = step s in if Set.size s' == Set.size s then s else go s'

-- | The let-bound manifolds of an expression, by the name they are bound to.
letManifolds :: MonoExpr -> Map.Map Int (ManifoldForm None (Maybe Type))
letManifolds body = Map.fromList [(j, form) | MonoLet j (MonoManifold _ form _ _) _ <- subExprs body]

-- | The names bound, in a set of bodies, to a value that holds one of a set
-- of variables: a let whose right side names one, or a parameter of a
-- manifold applied to one, directly, through a let-bound name, or through a
-- recursive call whose parameter lists are given.
carriers :: (Int -> [[Int]]) -> [MonoExpr] -> Set.Set Int -> Set.Set Int
carriers params bodies = go
  where
    lets = Map.unions (map letManifolds bodies)
    step s = Set.union s . Set.fromList $ concatMap (more s) (concatMap subExprs bodies)
    touches s e = any (`Set.member` s) (varsIn e)
    more s (MonoLet j rhs _) | touches s rhs = [j]
    more s (MonoApp (MonoManifold _ form _ _) args) = bound s [j | Arg j _ <- manifoldBound form] args
    more s (MonoApp (MonoExe _ (LocalCallP w)) args) | Just form <- Map.lookup w lets = bound s [j | Arg j _ <- manifoldBound form] args
    more s (MonoApp (MonoExe _ (RecCallP r _)) args) = concatMap (\ps -> bound s ps args) (params r)
    more _ _ = []
    bound s ps args = [j | (j, a) <- zipPrefix ps args, touches s a]
    go s = let s' = step s in if Set.size s' == Set.size s then s else go s'

-- | An expression and every expression below it.
subExprs :: MonoExpr -> [MonoExpr]
subExprs e = e : concatMap subExprs (monoChildren e)
