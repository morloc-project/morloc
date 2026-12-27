{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.LambdaEval
Description : Beta-reduce applied lambdas in the codegen AST
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Performs beta-reduction on lambda applications in the 'AnnoS' tree so
that the code generator sees only fully-applied function calls or
unapplied lambdas, never @(\\x -> body) arg@.
-}
module Morloc.CodeGenerator.LambdaEval
  ( applyPoolLambdas
  , reducePoolLambdas
  , finishPoolLambdas
  , unfoldKnownCalls
  , foldKnownCons
  , applyNexusLambdas
  , bindHeldOperands
  , reindexTree
  ) where

import Morloc.Data.Zip (indexed, zip3Same, zipPrefix, zipSame)
import Morloc.CodeGenerator.Namespace
import Morloc.Frontend.Namespace (newIndex)
import Morloc.Intrinsics (intrinsicIsFallible, performsEffectAt)
import qualified Morloc.Monad as MM
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Control.Monad (when)
import Data.Foldable (toList)
import Morloc.CodeGenerator.Serial (containsFunT)
import Morloc.CodeGenerator.Value (etaParts, isSuspension, isValue, isValueOrMaker, looksUp)
import Morloc.CodeGenerator.EffectBoundary (declaredFun, declaredSignature)
import Morloc.CodeGenerator.IFile (typeHeadIsIFile)
import qualified Morloc.BaseTypes as BT
import qualified Morloc.Data.Text as MT
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)

-- {- | Remove lambdas introduced through substitution
--
-- For example:
--
--  bif x = add x 10
--  bar py :: "int" -> "int"
--  bar y = add y 30
--  f z = bar (bif z)
--
-- In Treeify.hs, the morloc declarations will be substituted in as lambdas. But
-- we want to preserve the link to any annotations (in this case, the annotation
-- that `bar` should be in terms of python ints). The morloc declarations can be
-- substituted in as follows:
--
--  f z = (\y -> add y 30) ((\x -> add x 10) z)
--
-- The indices for bif and bar that link the annotations to the functions are
-- relative to the lambda expressions, so this substitution preserves the link.
-- Typechecking can proceed safely.
--
-- The expression can be simplified:
--
--  f z = (\y -> add y 30) ((\x -> add x 10) z)
--  f z = (\y -> add y 30) (add z 10)            -- [z / x]
--  f z = add (add z 10) 30                      -- [add z 10 / y]
--
-- The simplified expression is what should be written in the generated code. It
-- would also be easier to typecheck and debug. So should these substitutions be
-- done immediately after parsing? We need to preserve
--  1. links to locations in the original source code (for error messages)
--  2. type annotations.
--  3. declaration names for generated comments and subcommands
--
-- Here is the original expression again, but annotated and indexed
--
--  (\x -> add_2 x_3 10_4)_1
--  (\y -> add_6 y_7 30_8)_5
--  (\z -> bar_10 (bif_11 z_12))_9
--
--  1: name="bif"
--  5: name="bar", type="int"@py -> "int"@py
--  9: name="f"
--
-- Each add is also associated with a type defined in a signature in an
-- unmentioned imported library, but those will be looked up by the typechecker
-- and will not be affected by rewriting.
--
-- Substitution requires reindexing. A definition can be used multiple times and
-- we need to distinguish between the use cases.
--
-- Replace bif and bar with their definition and create fresh indices:
--
--  (\z -> (\y -> add_18 y_19 30_20)_17 ((\x -> add_14 x_15 10_16)_13 z_12)_9
--
--  13,1: name="bif"
--  17,5: name="bar", type="int"@py -> "int"@py
--  9: name="f"
--
-- Now we can substitute for y
--
--  (\z -> add_18 ((\x -> add_14 x_15 10_16)_13 z_12)_9 30_20)
--
-- But this destroyed index 17 and the link to the python annotation. We can
-- preserve the type by splitting the annotation of bar.
--
--  13,1: name="bif"
--  18,17,5: name="bar"
--  12: "int"@py
--  13: "int"@py
--  9: name="f"
--
-- Index 18 should be associated with the *name* "bar", but not the type, since it
-- has been applied. The type of bar is now split between indices 12 and 13.
--
-- This case works fine, but it breaks down when types are polymorphic. If the
-- annotation of bar had been `a -> a`, then how would we type 12 and 13? We can't
-- say that `12 :: forall a . a` and `13 :: forall a . a`, since this
-- eliminates the constraint that the `a`s must be the same.
--
-- If instead we rewrite lambdas after typechecking, then everything works out.
--
-- Thus reduce is done here, rather than in Treeify.hs or Desugar.hs.
--
-- Lambda application can also NOT be done before collapsing from Many to One in
-- AnnoS. The reason is that in ((VarS (Many es)) 42), the values in es
-- may contain `CallS src` or `LamS vs e` types. The CallS terms cannot be
-- reduced but the lambdas can. So applying here would lead to divergence.
--
-- It also must be done BEFORE conversion to ExprM in `express`, where manifolds
-- are resolved.
-- -}
-- | Beta-reduce a tree, then give every function value the arity of its
-- type (see 'saturate').
applyLambdas :: Bool -> AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
applyLambdas ai e = reduceRoot ai e >>= saturateAt True ai

-- | 'applyLambdas' for a tree the nexus evaluates.
applyNexusLambdas :: AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
applyNexusLambdas e = expandShortCalls return e >>= splitLongCalls return >>= applyLambdas True >>= splitLongCalls return >>= bindCallOperands

-- | 'applyLambdas' for a tree that becomes a pool: each function passed to a
-- source is also given the grouping the source calls it with.
applyPoolLambdas :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
applyPoolLambdas e = reducePoolLambdas e >>= finishPoolLambdas

-- | The reducing half of 'applyPoolLambdas': beta reduction and
-- case-of-known-constructor ('foldKnownCons'). 'unfoldKnownCalls' runs
-- between the halves, over every pool tree.
reducePoolLambdas :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
reducePoolLambdas e = expandShortCalls freshPoolAnno e >>= splitLongCalls freshPoolAnno >>= applyLambdas False >>= foldKnownCons

-- | The rest of 'applyPoolLambdas', after 'reducePoolLambdas'.
finishPoolLambdas :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
finishPoolLambdas e =
  keepInPlace e
    >>= splitLongCalls freshPoolAnno
    >>= groupCallbacks

-- | Evaluate the operands of a held intrinsic, and the arguments of a recursive
-- call that returns a suspension, where the call is written (EVAL-1),
-- not at each run of it: each that computes something is bound by a let
-- around it. An intrinsic run on the spot keeps its operands, which
-- 'Morloc.CodeGenerator.Serialize' evaluates before the call. A pool tree takes
-- this after its languages are placed, so that the lets do not change where the
-- call runs.
bindHeldOperands :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
bindHeldOperands = go
  where
    go (AnnoS g c (EvalS (AnnoS gx cx (IntrinsicS intr xs)))) =
      AnnoS g c . EvalS . AnnoS gx cx . IntrinsicS intr <$> mapM go xs
    go (AnnoS g c (EvalS (AnnoS gx cx (AppS f@(AnnoS _ _ (CallS _)) xs)))) =
      AnnoS g c . EvalS . AnnoS gx cx . AppS f <$> mapM go xs
    go (AnnoS g@(Idx _ t) c (IntrinsicS intr xs)) | performsEffectAt intr t =
      mapM go xs >>= bindOperands (if intr == IntrTry then heldInPlace else isValue) freshPoolAnno g c (IntrinsicS intr)
    go (AnnoS g@(Idx _ t) c (AppS f@(AnnoS _ _ (CallS _)) xs)) | isSuspension t =
      mapM go xs >>= bindOperands isValue freshPoolAnno g c (AppS f)
    go (AnnoS g c e) = AnnoS g c <$> mapExprSM go e

-- | Evaluate the operands of an intrinsic whose call can fail before the call,
-- so a failure in one is not the call's own (FAIL-3).
bindCallOperands :: AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
bindCallOperands (AnnoS g c e) = do
  e' <- mapExprSM bindCallOperands e
  case e' of
    IntrinsicS intr xs | intrinsicIsFallible intr -> bindOperands heldInPlace return g c (IntrinsicS intr) xs
    EvalS x -> run x
    _ -> return (AnnoS g c e')
  where
    -- the operands' lets go around the run, so what is run is the call
    run x = if endsInCall x then return (force x) else return (AnnoS g c (EvalS x))
    endsInCall (AnnoS _ _ (LetS _ _ b)) = endsInCall b
    endsInCall (AnnoS _ _ (IntrinsicS intr _)) = intrinsicIsFallible intr
    endsInCall _ = False
    force (AnnoS (Idx i _) ci (LetS v a b)) = AnnoS (Idx i (typeOf g)) ci (LetS v a (force b))
    force x = AnnoS g c (EvalS x)
    typeOf (Idx _ t) = t

-- | An operand that stays where it is: a value, the body a @\@try@ runs, or on
-- the nexus, which binds no function, a function.
heldInPlace :: AnnoS (Indexed Type) One a -> Bool
heldInPlace x@(AnnoS (Idx _ t) _ _) = isValue x || isFunctionType t || isSuspension t

-- | A call with each operand not kept in place bound by a let
-- around it, given how to annotate a node made beside another. The outermost
-- let is the node the call was, so it keeps its index.
bindOperands ::
  (AnnoS (Indexed Type) One a -> Bool) -> (a -> MorlocMonad a) -> Indexed Type -> a -> ([AnnoS (Indexed Type) One a] -> ExprS (Indexed Type) One a) -> [AnnoS (Indexed Type) One a] -> MorlocMonad (AnnoS (Indexed Type) One a)
bindOperands inPlace fresh g0 c0 call xs0 = do
  (binds, xs) <- unzip <$> mapM operand xs0
  lets g0 c0 (concat binds) (call xs)
  where
    -- an operand is read in the call's language
    operand x@(AnnoS (Idx i t) _ _)
      | inPlace x = return ([], x)
      | otherwise = do
          v <- freshClosureName (EV "arg")
          i' <- newIndex i
          c' <- fresh c0
          return ([(v, x)], AnnoS (Idx i' t) c' (LetBndS v))
    lets g c [] e = return (AnnoS g c e)
    lets g@(Idx i t) c ((v, x) : rest) e = do
      i' <- newIndex i
      c' <- fresh c
      AnnoS g c . LetS v x <$> lets (Idx i' t) c' rest e

freshPoolAnno :: Indexed Lang -> MorlocMonad (Indexed Lang)
freshPoolAnno (Idx _ l) = (`Idx` l) <$> MM.getCounter

-- | APP-1: a call that gives its head fewer arguments than the head takes is
-- a partial application, written @\vs -> f xs vs@ as the typechecker writes
-- one it can see. The typechecker cannot see it where the head's type was a
-- variable when the call was checked (@apply1 f = f 1@ with @apply1 ::
-- (Int -> a) -> a@ given a function of two numbers). A source takes the
-- arguments of its declared signature, up to a type variable or an effect
-- (HOST-1, HOST-2), at its instance's types for a class method (HOST-10);
-- any other function takes those of its type. @fresh@ renews a concrete
-- annotation for a node the expansion adds.
expandShortCalls ::
  (a -> MorlocMonad a) ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
expandShortCalls fresh e0 = do
  scope <- MM.getGeneralScope
  let go (AnnoS g@(Idx gi t) c e) = do
        e' <- mapExprSM go e
        case (e', declaredFun scope t) of
          (AppS f xs, FunT rest r) -> do
            k <- headArity scope (length xs) f
            case k of
              Just n
                | n > length xs
                , length rest >= n - length xs -> do
                    let (missing, rest') = splitAt (n - length xs) rest
                        r' = if null rest' then r else FunT rest' r
                    names <- mapM (\_ -> (\i -> EV ("eta@@" <> MT.show' i)) <$> MM.getCounter) missing
                    bnds <- mapM (\(v, vt) -> (\i ci -> AnnoS (Idx i vt) ci (BndS v)) <$> newIndex gi <*> fresh c) (zipSame names missing)
                    appG <- newIndex gi
                    appC <- fresh c
                    return (AnnoS (Idx gi (FunT missing r')) c (LamS names (AnnoS (Idx appG r') appC (AppS f (xs <> bnds)))))
              _ -> return (AnnoS g c e')
          _ -> return (AnnoS g c e')
  go e0
  where
    -- the number of arguments a call's head takes, where that is more than
    -- the call gives it; Nothing where it is not a function
    headArity scope given f@(AnnoS (Idx _ ft) _ _) = case calledHead f of
      Just isrc -> case declaredFun scope ft of
        FunT own _ | length own > given -> sourceArity isrc
        _ -> return Nothing
      -- a function's own type: flat, or grouped where it is staged
      Nothing -> return $ case ft of
        FunT ins _ -> Just (length ins)
        _ -> Nothing

-- | HOST-1, HOST-2: a call that gives a source more arguments than its
-- declared signature takes, as beta reduction leaves one (a function of two
-- numbers given to a parameter is a source that returns a function), calls
-- the source with those it takes and applies what it returns to the rest:
-- @src xs1 xs2@ is @(src xs1) xs2@, the source typed by its declared
-- groups. Where the rest are exactly the parameters of a lambda around the
-- call, as 'expandShortCalls' writes one, the lambda is @src xs1@ itself, so
-- the source runs once, where it is applied (APP-3). A call that gives the
-- source all it takes is a call that runs, not a partial application, so its
-- head is typed by those groups too: 'Morloc.CodeGenerator.Value.isValue'
-- reads the difference from the type. @fresh@ renews a concrete annotation
-- for the call the split adds.
splitLongCalls ::
  (a -> MorlocMonad a) ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
splitLongCalls fresh e0 = do
  scope <- MM.getGeneralScope
  let split f xs = case (calledHead f, f) of
        (Just isrc, AnnoS (Idx _ ft) _ _)
          | not (null xs)
          , FunT own out <- declaredFun scope ft
          , length own >= length xs -> do
              k <- sourceArity isrc
              return $ case k of
                Just n | n > 0, n <= length xs, n < length own ->
                  Just (n, retype (FunT (take n own) (FunT (drop n own) out)) f, FunT (drop n own) out)
                _ -> Nothing
        _ -> return Nothing
      go (AnnoS g c e) = do
        e' <- mapExprSM go e
        case e' of
          LamS vs (AnnoS _ _ (AppS f xs))
            | not (null vs)
            , (pre, post) <- splitAt (length xs - length vs) xs
            , map bndName post == map Just vs
            , not (any (mentions vs) pre) -> do
                r <- split f xs
                case r of
                  Just (n, f', _) | n == length pre -> return (AnnoS g c (AppS f' pre))
                  _ -> splitHere g c e'
          _ -> splitHere g c e'
      splitHere g@(Idx gi _) c e' = case e' of
        AppS f xs -> do
          r <- split f xs
          case r of
            Just (n, f', _) | n == length xs -> return (AnnoS g c (AppS f' xs))
            Just (n, f', innerT) -> do
              let (now, later) = splitAt n xs
              innerG <- newIndex gi
              innerC <- fresh c
              return (AnnoS g c (AppS (AnnoS (Idx innerG innerT) innerC (AppS f' now)) later))
            Nothing -> return (AnnoS g c e')
        _ -> return (AnnoS g c e')
  go e0
  where
    bndName (AnnoS _ _ (BndS v)) = Just v
    bndName _ = Nothing
    mentions vs x = any (`elem` vs) [v | AnnoS _ _ (BndS v) <- nodesOf x]
    nodesOf n@(AnnoS _ _ x) = n : foldExprS nodesOf x
    -- a source head and the wrappers above it take the type of its groups
    retype t (AnnoS (Idx i _) c x) = AnnoS (Idx i t) c $ case x of
      VarS v (One y) -> VarS v (One (retype t y))
      LabelS k y -> LabelS k (retype t y)
      _ -> x

-- | The source a call's head calls, through the wrappers a reference carries.
calledHead :: AnnoS g One c -> Maybe (Indexed Source)
calledHead (AnnoS _ _ x) = case x of
  VarS _ (One y) -> calledHead y
  LabelS _ y -> calledHead y
  ExeS (SrcCall isrc) -> Just isrc
  _ -> Nothing

-- | The arguments a source takes: those of its declared signature, up to a
-- type variable or an effect (HOST-1, HOST-2), at its instance's types for
-- a class method (HOST-10).
sourceArity :: Indexed Source -> MorlocMonad (Maybe Int)
sourceArity (Idx si src) = do
  scope <- MM.getGeneralScope
  (_, declared) <- declaredSignature (Written si) src
  return $ case declaredFun scope <$> declared of
    Just (FunT ins _) -> Just (length ins)
    _ -> Nothing

-- | Reduce the root of a tree. A root of function type -- a command, a shared
-- specialization, a recursive helper -- is called with every input of its
-- type, so it is the lambda over those inputs, whatever its body computes
-- first: @let k = e in \\x -> b@ is @\\w -> let k = e in b[w/x]@, and a
-- partial application is applied to the rest. One call is one evaluation of
-- the root, so work the body does before the function it returns runs once
-- per call either way. The lambda keeps the root's index, by which the root
-- is named, configured and called.
reduceRoot :: Bool -> AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
reduceRoot ai n@(AnnoS g@(Idx gi (FunT ts r)) c e) = case e of
  ExeS _ -> reduce ai n
  CallS _ -> reduce ai n
  LamS vs body -> case params vs body of
    (ps, inner)
      | length ps >= length ts -> AnnoS g c . LamS ps <$> reduce ai inner
      | otherwise -> do
          let extra = drop (length ps) ts
          ws <- mapM (const (freshClosureName (EV "w"))) extra
          app <- applyTo (FunT extra r) inner ws extra
          AnnoS g c . LamS (ps <> ws) <$> reduce ai app
  _ -> do
    ws <- mapM (const (freshClosureName (EV "w"))) ts
    gi' <- newIndex gi
    app <- applyTo (FunT ts r) (AnnoS (Idx gi' (FunT ts r)) c e) ws ts
    AnnoS g c . LamS ws <$> reduce ai app
  where
    -- directly nested lambdas are one parameter list, up to the type's
    params vs (AnnoS _ _ (LamS ws body))
      | length vs < length ts = params (vs <> ws) body
    params vs body = (vs, body)
    applyTo ft f ws wts = do
      argIdxs <- mapM (const (newIndex gi)) ws
      appIdx <- newIndex gi
      let args = [AnnoS (Idx ix wt) c (BndS w) | (ix, w, wt) <- zip3Same argIdxs ws wts]
          AnnoS (Idx fi _) fc fe = f
      return (AnnoS (Idx appIdx r) c (AppS (AnnoS (Idx fi ft) fc fe) args))
reduceRoot ai n = reduce ai n

-- | A lambda left with fewer parameters than its type has arguments is a
-- function value whose body computes the function it returns. Every use that
-- applies it has been reduced; what remains is passed or stored whole, and a
-- function value is called with all of its type's arguments, so it takes
-- them all: @\x -> e@ at @a -> b -> c@ becomes @\x w -> e w@. A lambda not at
-- the root of its tree also gets a stage entry ('stateStageEntries').
saturate :: Bool -> AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
saturate = saturateAt False

saturateAt :: Bool -> Bool -> AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
-- a lambda whose body is directly another lambda takes both parameter lists:
-- nothing runs between them
saturateAt top ai (AnnoS g c (LamS vs (AnnoS _ _ (LamS ws body)))) =
  saturateAt top ai (AnnoS g c (LamS (vs ++ ws) body))
saturateAt top ai (AnnoS g@(Idx gi t@(FunT ts r)) c (LamS vs body))
  | length vs < length ts
  , not (isLam body) = do
      let extra = drop (length vs) ts
      ws <- mapM (\_ -> freshClosureName (EV "w")) extra
      body' <- saturate ai body
      argIdxs <- mapM (const (newIndex gi)) extra
      appIdx <- newIndex gi
      let args = [AnnoS (Idx ix wt) c (BndS w) | (ix, w, wt) <- zip3Same argIdxs ws extra]
          app = AnnoS (Idx appIdx r) c (AppS body' args)
      app' <- reduce ai app
      let flatLam = AnnoS g c (LamS (vs ++ ws) app')
      if ai || top
        then return flatLam
        else do
          -- the stage entry: the lambda as written, taking the parameters
          -- before the stage point and returning the closure of the rest
          stageBody <- reindexTree body'
          sIdx <- newIndex gi
          sName <- freshClosureName (EV "stage")
          letIdx <- newIndex gi
          let stageT = FunT (take (length vs) ts) (FunT extra r)
              stageLam = AnnoS (Idx sIdx stageT) c (LamS vs stageBody)
          recordStage gi (length vs) sIdx
          return (AnnoS (Idx letIdx t) c (LetS sName stageLam flatLam))
-- A staged recursive function used as a value is, like a staged lambda, its
-- flat entry with its stage entry beside it. Realize writes one that captures
-- values as a lambda over its parameters calling it with the captured values
-- first ('Morloc.CodeGenerator.Realize.etaExpandCallS'), and the typechecker
-- writes a partial application of it as a lambda over the rest; both are
-- @\vs -> v (pre ++ vs)@. The staged value is built over the captured values,
-- and the arguments the program applies are a partial application of it, whose
-- stage the runtime runs when it has the arguments before the stage point.
saturateAt top ai n@(AnnoS (Idx gi t@(FunT ts r)) c (LamS vs (AnnoS _ _ (AppS (AnnoS _ _ (CallS v)) xs))))
  | not (ai || top)
  , length vs == length ts
  , (pre, post) <- splitAt (length xs - length vs) xs
  , map bndName post == map Just vs =
      MM.gets (Map.lookup v . stateRecStages) >>= \stage -> case stage of
        Just (k, stageV, ncap)
          | ncap <= length pre
          , (caps, user) <- splitAt ncap pre
          , fullTs <- [ut | AnnoS (Idx _ ut) _ _ <- user] ++ ts
          , k < length fullTs -> do
              value <- stagedValue gi c v stageV k caps fullTs r
              if null user
                then return value
                else do
                  fName <- freshClosureName (EV "f")
                  headIdx <- newIndex gi
                  appIdx <- newIndex gi
                  letIdx <- newIndex gi
                  let partial = AnnoS (Idx appIdx t) c (AppS (AnnoS (Idx headIdx (FunT fullTs r)) c (LetBndS fName)) user)
                  return (AnnoS (Idx letIdx t) c (LetS fName value partial))
        _ -> return n
  where
    bndName (AnnoS _ _ (BndS x)) = Just x
    bndName _ = Nothing
-- a staged recursive function used as a value, capturing nothing
saturateAt top ai (AnnoS g@(Idx gi (FunT ts r)) c (CallS v))
  | not (ai || top) = MM.gets (Map.lookup v . stateRecStages) >>= \stage -> case stage of
      Just (k, stageV, 0) | k < length ts -> stagedValue gi c v stageV k [] ts r
      _ -> return (AnnoS g c (CallS v))
-- the function of an application is applied, not a value
saturateAt _ ai (AnnoS g c (AppS f xs)) = do
  f' <- case f of
    AnnoS _ _ (CallS _) -> return f
    _ -> saturate ai f
  AnnoS g c . AppS f' <$> mapM (saturate ai) xs
saturateAt _ ai (AnnoS g c e) = AnnoS g c <$> mapExprSM (saturate ai) e

-- | The value of staged recursive function @v@ (stage entry @stageV@, first
-- stage point @k@) over captured values @caps@, at parameter types @ts@ and
-- result @r@: @let stage = \as -> stageV caps as in \ys -> v caps ys@, the
-- flat lambda recorded as a staged closure.
stagedValue ::
  Int -> a -> EVar -> EVar -> Int -> [AnnoS (Indexed Type) One a] -> [Type] -> Type ->
  MorlocMonad (AnnoS (Indexed Type) One a)
stagedValue gi c v stageV k caps ts r = do
  let capTs = [ct | AnnoS (Idx _ ct) _ _ <- caps]
      restT = FunT (drop k ts) r
  as <- mapM (const (freshClosureName (EV "a"))) (take k ts)
  ys <- mapM (const (freshClosureName (EV "y"))) ts
  capsS <- mapM reindexTree caps
  capsF <- mapM reindexTree caps
  aIdxs <- mapM (const (newIndex gi)) as
  yIdxs <- mapM (const (newIndex gi)) ys
  sHead <- newIndex gi
  sApp <- newIndex gi
  fHead <- newIndex gi
  fApp <- newIndex gi
  fIdx <- newIndex gi
  letIdx <- newIndex gi
  sIdx <- newIndex gi
  sName <- freshClosureName (EV "stage")
  let bnds idxs names types = [AnnoS (Idx ix bt) c (BndS x) | (ix, x, bt) <- zip3Same idxs names types]
      stageCall = AnnoS (Idx sApp restT) c (AppS (AnnoS (Idx sHead (FunT (capTs ++ take k ts) restT)) c (CallS stageV)) (capsS ++ bnds aIdxs as (take k ts)))
      flatCall = AnnoS (Idx fApp r) c (AppS (AnnoS (Idx fHead (FunT (capTs ++ ts) r)) c (CallS v)) (capsF ++ bnds yIdxs ys ts))
      stageLam = AnnoS (Idx sIdx (FunT (take k ts) restT)) c (LamS as stageCall)
      flatLam = AnnoS (Idx fIdx (FunT ts r)) c (LamS ys flatCall)
  recordStage fIdx k sIdx
  return (AnnoS (Idx letIdx (FunT ts r)) c (LetS sName stageLam flatLam))

-- | Record flat entry @flat@ as staged after @k@ arguments, with stage entry
-- @stage@.
recordStage :: Int -> Int -> Int -> MorlocMonad ()
recordStage flat k stage =
  MM.modify' (\st -> st { stateStageEntries = Map.insert flat (k, stage) (stateStageEntries st) })

-- | Hand each function a source is passed in the grouping the source calls it
-- with: every argument of the parameter's type at once (HOST-2), where only
-- an effect or a type variable of the signature ends the arguments. A
-- parameter @(a -> b -> c)@ instantiated at @c = d -> e@ is called with two
-- arguments, so a function taking three is passed as @\a b -> g a b@: a
-- partial application of it, which runs any stage it reaches ('mlc_papply').
groupCallbacks :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
groupCallbacks = go
  where
    go (AnnoS g c (AppS f xs)) = do
      f' <- go f
      xs' <- mapM go xs
      scope <- MM.getGeneralScope
      declared <- maybe (return Nothing) (fmap snd . uncurry declaredSignature) (sourceOf f)
      let arity p = case declaredFun scope p of
            FunT as@(_ : _) _ -> [length as]
            _ -> []
          gss = case declaredFun scope <$> declared of
            Just (FunT ps _) -> map arity ps
            _ -> []
      xs'' <- sequence [regroup x gs | (x, gs) <- zipPrefix xs' (gss ++ repeat [])]
      return (AnnoS g c (AppS f' xs''))
    go (AnnoS g c e) = AnnoS g c <$> mapExprSM go e

    sourceOf (AnnoS _ _ (ExeS (SrcCall (Idx si src)))) = Just (Written si, src)
    sourceOf (AnnoS _ _ (VarS _ (One x))) = sourceOf x
    sourceOf (AnnoS _ _ (LabelS _ x)) = sourceOf x
    sourceOf _ = Nothing

    -- the function in the written groups: @\a1..an -> g a1..an@, where that
    -- partial application is itself grouped by the groups after the first
    regroup x@(AnnoS (Idx gi (FunT ins out)) c _) (n : rest)
      | n > 0, n < length ins = do
          let (here, more) = splitAt n ins
              restT = FunT more out
          gName <- freshClosureName (EV "g")
          as <- mapM (const (freshClosureName (EV "a"))) here
          aIdxs <- mapM (const (newIndex gi)) here
          headIdx <- newIndex gi
          appIdx <- newIndex gi
          lamIdx <- newIndex gi
          letIdx <- newIndex gi
          let args = [AnnoS (Idx ix at) c (BndS a) | (ix, a, at) <- zip3Same aIdxs as here]
              call = AnnoS (Idx appIdx restT) c (AppS (AnnoS (Idx headIdx (FunT ins out)) c (LetBndS gName)) args)
          call' <- regroup call rest
          let AnnoS (Idx _ callT) _ _ = call'
              t' = FunT here callT
          return (AnnoS (Idx letIdx t') c (LetS gName x (AnnoS (Idx lamIdx t') c (LamS as call'))))
    regroup x _ = return x

-- | An argument to evaluate once: a value as it is, anything else reduced and
-- bound to a fresh name, returned with its binding.
bindArg :: Bool -> AnnoS (Indexed Type) One a -> MorlocMonad ([(EVar, AnnoS (Indexed Type) One a)], AnnoS (Indexed Type) One a)
bindArg ai x@(AnnoS (Idx xi xt) xc _)
  | isValue x || (ai && isValueOrMaker x) = return ([], x)
  | otherwise = do
      x' <- reduce ai x
      v <- freshClosureName (EV "arg")
      ri <- newIndex xi
      return ([(v, x')], AnnoS (Idx ri xt) xc (LetBndS v))

reduce ::
  -- | @alwaysInline@: on the nexus (gAST) path this is True. The pure nexus
  -- evaluator has no pool to hold a native closure and cannot serialize a
  -- function value, so every let-bound lambda MUST be inlined there,
  -- regardless of how many times it is used. On the pool (rAST) path it is
  -- False, so a multiply-referenced lambda is kept shared (see the LetS-of-LamS
  -- clause) to avoid exponential inlining.
  Bool ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
-- Beta-reduce empty lambdas and empty applications.
reduce ai (AnnoS g1 _ (AppS (AnnoS _ _ (LamS [] (AnnoS _ c2 e))) [])) =
  reduce ai $ AnnoS g1 c2 e
-- Over-applied curried lambda. Beta-reducing `(\base -> \y -> ..) 3 x`
-- consumes `base`, leaving `AppS (LamS [] (\y -> ..)) [x]` -- an empty
-- lambda layer still standing between the remaining args and the function
-- it returns. Unwrap it so the inner lambda meets the leftover args (the
-- empty-args clause above only fires when no args remain, so without this
-- the LamS survives to codegen and errors with "unexpected LamS").
reduce ai (AnnoS g1 c1 (AppS (AnnoS _ _ (LamS [] body)) es@(_ : _))) =
  reduce ai $ AnnoS g1 c1 (AppS body es)
reduce ai (AnnoS g1 _ (AppS (AnnoS _ c2 e) [])) =
  reduce ai $ AnnoS g1 c2 e
-- A labeled function applied. Its arguments are evaluated by the caller,
-- before the hooks; the label then wraps exactly one call of the function,
-- at its type's arity, and any further arguments apply to its result. Applied
-- to fewer, the label stays on the function the application computes.
reduce ai (AnnoS g@(Idx gi appT) c (AppS (AnnoS (Idx _ ft) lc (LabelS k f)) es@(_ : _))) = do
  (binds, es') <- unzip <$> mapM (bindArg ai) es
  let n = case ft of
        FunT ts _ -> length ts
        _ -> 0
      (now, rest) = splitAt n es'
  callIdx <- newIndex gi
  labelIdx <- newIndex gi
  let callT = case (ft, rest) of
        (FunT ts r, []) | length now < length ts -> FunT (drop (length now) ts) r
        (FunT _ r, _) -> r
        _ -> appT
  call <- reduce ai (AnnoS (Idx callIdx callT) c (AppS f now))
  -- a partial application that computes its function (a staged one) computes
  -- it once, here, and the label wraps the calls of the function it built
  labeled <-
    if length now < n && not (isValue call)
      then do
        v <- freshClosureName (EV "labeled")
        refIdx <- newIndex gi
        letIdx <- newIndex gi
        let ref = AnnoS (Idx refIdx callT) c (LetBndS v)
        return (AnnoS (Idx letIdx callT) lc (LetS v call (AnnoS (Idx labelIdx callT) lc (LabelS k ref))))
      else return (AnnoS (Idx labelIdx callT) lc (LabelS k call))
  result <- case rest of
    [] -> return labeled
    _ -> reduce ai (AnnoS (Idx gi appT) c (AppS labeled rest))
  wrapLets g c (concat binds) result
-- A partial application the typechecker eta-expanded, @\\vs -> f pre vs@,
-- with a head known to be a lambda: it is the application @f pre@, which the
-- strict beta rule below evaluates once, running the work @f@ does before its
-- remaining parameters and keeping any later stage of it.
reduce ai n@(AnnoS g c (LamS _ _))
  | Just (f, pre) <- etaParts n
  , isKnownLambda f =
      -- the application computes what the lambda did, and keeps its index
      -- (an export's root is named by it)
      reduce ai (AnnoS g c (AppS f pre))
-- The same, with a function value held in a variable as the head: it is the
-- partial application @f pre@, its arguments evaluated once, first; the pool
-- runtime runs @f@'s stage entry when it has one ('PapplyP').
reduce ai n@(AnnoS g@(Idx gIdx _) c (LamS _ _))
  | not ai
  , Just (f@(AnnoS _ _ fe), pre) <- etaParts n
  , isLocalVar fe = do
      (binds, pre') <- unzip <$> mapM (bindArg ai) pre
      pre'' <- mapM (reduce ai) pre'
      let AnnoS (Idx _ lamT) _ _ = n
      wrapLets (Idx gIdx lamT) c (concat binds) (AnnoS g c (AppS f pre''))
  where
    isLocalVar (BndS _) = True
    isLocalVar (LetBndS _) = True
    isLocalVar _ = False
-- The same, with a head that is not a known lambda (a variable, a call): the
-- partial application stays, and its arguments are evaluated once, before
-- the function is built.
reduce ai n@(AnnoS g@(Idx gIdx _) c (LamS vs (AnnoS ga ca (AppS _ xs))))
  | Just (f, pre) <- etaParts n
  , any (not . isValue) pre = do
      (binds, pre') <- unzip <$> mapM (bindArg ai) pre
      let post = drop (length pre) xs
      inner <- reduce ai (AnnoS g c (LamS vs (AnnoS ga ca (AppS f (pre' ++ post)))))
      let AnnoS (Idx _ innerT) _ _ = inner
      wrapLets (Idx gIdx innerT) c (concat binds) inner
-- Push an application through a let in function position. A let-expression
-- whose body evaluates to a function (e.g. a top-level binding written as
-- `f = let v = ... in <function>`) ends up in function position when f is
-- applied. Without this rewrite, a LamS hidden inside the let body never
-- meets its arguments at the AppS-of-LamS pattern below, so beta-reduction
-- is skipped and code generation later errors with "unexpected LamS".
--
--   (let v = e1 in body) args  =>  let v = e1 in (body args)
--
-- The new inner AppS keeps the outer application's index and contextual
-- annotation (g1, c1) since it computes the same value as the original.
-- The outer let keeps its own annotations.
reduce ai (AnnoS g1@(Idx _ appT) c1 (AppS (AnnoS (Idx gLet _) cLet (LetS v e1 body)) es)) =
  reduce ai $
    AnnoS (Idx gLet appT) cLet $
      LetS v e1 (AnnoS g1 c1 (AppS body es))
-- Beta-reduce an applied lambda. An argument is evaluated once, at the
-- application (EVAL-1), so only a value may be
-- substituted into the body: substituting anything else would evaluate it at
-- each reference, or never if there is none. A value is substituted when its
-- parameter is used at most once (a move: 'substituteAnnoS' reuses the
-- argument for the first occurrence and clones only the extras, which keeps a
-- chain of reductions linear) or on the nexus path (which holds no closures);
-- otherwise it is bound once and shared. Any other argument is bound once by
-- a @let@, whatever the reference count.
reduce ai
  ( AnnoS
      i1@(Idx i1n i1t)
      tb1
      ( AppS
          ( AnnoS
              (Idx i2 (FunT (tv : tas) tb2))
              _
              (LamS (v : vs) e2)
            )
          (e1 : es)
        )
    ) = do
    -- The application of a named function is a call of it: the value it
    -- reduces to keeps the application's index, which takes the function's
    -- name for the failure trace (DIAG-5).
    MM.modify' $ \st -> case Map.lookup i2 (stateName st) of
      Just name | Map.notMember i1n (stateName st) ->
        st { stateName = Map.insert i1n name (stateName st)
           , stateNameSource = Map.insert i1n i2 (stateNameSource st)
           }
      _ -> st
    -- A non-value is normalized here, once, to decide whether it reduces
    -- to a value; the result is reused below.
    let raw = isValue e1
    e1n0 <- if raw then return e1 else reduce ai e1
    -- A suspension built from arguments that are not values: the arguments
    -- are evaluated now, once, and the suspension built from their values.
    (hoisted, e1n) <- hoistThunkArgs e1n0
    let normalized x = if raw then reduce ai x else return x
    wrapLets i1 tb1 hoisted =<< case () of
      _ | isFunctionType tv, AnnoS (Idx ti _) tc (IntrinsicS intr msg) <- e1n, isThrowIntrinsic intr ->
            retypeThrow intr ti i1t tc msg
        -- the nexus holds no suspension, so there the work is bound and what
        -- remains substituted
        | ai, isSuspension tv, not (isValue e1n) -> do
            pieces <- splitFunctionArg e1n
            case pieces of
              Just (binds, x) -> substituteSplit binds x
              Nothing
                | isValueOrMaker e1 -> substituteSplit [] e1n
                | otherwise -> share normalized v e1n e2
        | isValue e1n && (ai || nrefs <= 1 || isScalarLiteral e1n) ->
            substituteAnnoS v e1n e2 >>= reduce ai . rebuild
        | ai && isValueOrMaker e1n -> substituteSplit [] e1n
        | isValue e1n -> share normalized v e1n e2
        -- A function built by a computation, on the nexus path. The pure
        -- nexus evaluator holds data only, never a function value, so the
        -- computation's strict parts are bound once here and what remains,
        -- a choice among function values, is substituted.
        | isFunctionType tv && ai -> do
            pieces <- splitFunctionArg e1n
            case pieces of
              Just (binds, fn) -> substituteSplit binds fn
              Nothing ->
                MM.throwSourcedError (annIdx e1n)
                  "This argument computes a function, and a command evaluated without a language pool cannot hold a function value; import a language so the command runs in a pool, or pass the function directly."
        -- A function built by a computation, in a pool: its strict parts are
        -- bound once and the remaining choice among values is substituted;
        -- failing that, it is computed once into a closure, and every use
        -- receives a lambda that calls it.
        | isFunctionType tv -> splitFunctionArg e1n >>= \pieces -> case pieces of
          Just (binds, fn) -> substituteSplit binds fn
          Nothing -> do
            f <- freshClosureName v
            lam <- etaCall f tv e1n
            e2' <- substituteAnnoS v lam e2
            inner <- reduce ai (rebuild e2')
            letIx <- newIndex i1n
            return (AnnoS (Idx letIx i1t) tb1 (LetS f e1n inner))
        -- A container holding function values, on the nexus path: its
        -- elements are bound once, in order, and the container of their
        -- values is substituted, so no function value is ever held.
        | ai && containsFunT tv -> splitFunctionArg e1n >>= \pieces -> case pieces of
          Just (binds, x) -> substituteSplit binds x
          Nothing -> share normalized v e1n e2
        | otherwise -> share normalized v e1n e2
  where
    nrefs = countRefs v e2
    annIdx (AnnoS (Idx gi _) _ _) = gi
    substituteSplit binds fn = do
      e2' <- substituteAnnoS v fn e2
      inner <- reduce ai (rebuild e2')
      wrapLets i1 tb1 binds inner
    -- Bind the argument once as @let v = e1 in e2@ (references rebound to
    -- let-form; see 'rebindBndToLet'). @!@ / @<-@ forces are hoisted into their
    -- own let bindings upstream (Restructure.hoistEvals, Desugar.desugarDo), so
    -- @e1@ is never a raw forced effect.
    share normalized x e1n body = do
      e1' <- normalized e1n
      e2r <- rebindBndToLet x body
      inner <- reduce ai (rebuild e2r)
      letIx <- newIndex i1n
      return (AnnoS (Idx letIx i1t) tb1 (LetS x e1' inner))
    -- The residual application with one parameter/argument pair consumed.
    -- The residual lambda is a value built at the application site, so it
    -- carries the application's annotation (its language), not the
    -- definition's: left partially applied, it is the closure this site
    -- constructs.
    rebuild body =
      AnnoS i1 tb1 (AppS (AnnoS (Idx i2 (FunT tas tb2)) tb1 (LamS vs body)) es)
-- Normalize a computed-function head before applying. The head may reduce to a
-- 'LetS' or 'LamS' only AFTER its own lambda-evaluation -- e.g. forcing an
-- effectful do-block, @!{ _ <- eff; \\y -> .. }@ applied, cancels
-- @EvalS (DoBlockS ..)@ (below) to @let _ = !eff in \\y -> ..@. The structural
-- recursion at the bottom would process such a head but not re-examine the
-- application, leaving a 'LetS'/'LamS' in function position that codegen
-- rejects. Process the head first; if it became a let or lambda, re-dispatch so
-- push-through / beta-reduction fires. Heads that stay a bound variable, a
-- source call, or a forced non-do-block ('LetBndS', 'BndS', 'EvalS' of a plain
-- value) fall through unchanged and are handled at codegen.
reduce ai (AnnoS g c (AppS headA es)) = do
  headA' <- reduce ai headA
  case headA' of
    AnnoS _ _ (LetS {}) -> reduce ai (AnnoS g c (AppS headA' es))
    AnnoS _ _ (LamS {}) -> reduce ai (AnnoS g c (AppS headA' es))
    -- Forcing an effectful generator whose result is a function --
    -- @!(let v = !eff in \\y -> ..) x@ -- leaves an @EvalS (LetS ..)@ head
    -- whose body is a lambda. Push the application through the let so the
    -- lambda meets its arguments (and beta-reduces); the effect stays forced by
    -- the let's own bound @!eff@. Without this the function-typed let reaches
    -- the eta path in 'express', which re-applies it and rejects the LetS head.
    AnnoS _ _ (EvalS (AnnoS (Idx gLet _) cLet (LetS v e1 body))) ->
      reduce ai $ AnnoS (Idx gLet (annT g)) cLet $ LetS v e1 (AnnoS g c (AppS body es))
    -- A conditional choosing a function, applied: the condition is evaluated
    -- once, then the chosen function is applied to the arguments, each
    -- evaluated once before the choice.
    AnnoS _ _ (IfS cond th el) -> do
      (binds, es') <- unzip <$> mapM (bindArg ai) es
      esCopy <- mapM reindexTree es'
      let Idx _ appT = g
          branch b@(AnnoS (Idx bi _) bc _) xs = do
            ix <- newIndex bi
            reduce ai (AnnoS (Idx ix appT) bc (AppS b xs))
      th' <- branch th es'
      el' <- branch el esCopy
      wrapLets g c (concat binds) (AnnoS g c (IfS cond th' el'))
    -- A throw, applied: its arguments are evaluated, then it throws, at the
    -- type of the application.
    AnnoS (Idx ti _) tc (IntrinsicS intr msg) | isThrowIntrinsic intr -> do
      binds <- concat <$> mapM (fmap fst . bindArg ai) es
      wrapLets g c binds =<< retypeThrow intr ti (annT g) tc msg
    _ -> AnnoS g c . AppS headA' <$> mapM (reduce ai) es
  where
    annT (Idx _ t) = t
-- On the nexus path, a field of a container literal that computes nothing is
-- the element itself, so a function it holds reaches its uses as a lambda.
reduce ai (AnnoS g c (PatS fg fc ev app)) = do
  app' <- traverse (reduce ai) app
  return $ case app' of
    PatGet sel [] x
      | ai, Just (AnnoS _ cy y) <- project sel x -> AnnoS g cy y
    _ -> AnnoS g c (PatS fg fc ev app')
  where
    project sel x
      | isValue x = field sel x
      | otherwise = Nothing
    field SelectorEnd x = Just x
    field (SelectorIdx (i, sub) []) (AnnoS _ _ (TupS xs))
      | i >= 0, i < length xs = field sub (xs !! i)
    field (SelectorKey (k, sub) []) (AnnoS _ _ (NamS rs)) = lookup (Key k) rs >>= field sub
    field _ _ = Nothing
-- Inline let-bound lambdas (a right-hand side that reduces to one included),
-- using the same inline-vs-share @countRefs@ guard as the beta-redex clause
-- above. A singly-used lambda is beta-reduced away; a multiply-used one is
-- kept shared (each reference a 'LetBndS' lowered to a native closure call,
-- 'LocalCallP'). On the nexus path (@ai@) it is always inlined, since the
-- pure evaluator has no native closure to share.
reduce ai (AnnoS g c (LetS v e1 e2)) = do
  e1' <- reduce ai e1
  if isLam e1' && (ai || countRefs v e2 <= 1)
    then do
      inner <- substituteAnnoS v e1' e2 >>= reduce ai
      let AnnoS _ _ innerExpr = inner
      return (AnnoS g c innerExpr)
    else AnnoS g c . LetS v e1' <$> reduce ai e2
-- Cancel force-suspend: !{e} --> e. Keep the OUTER general type (the
-- EvalS already strips the effect wrapper) but the INNER concrete
-- annotation, so the chain's chosen language survives fusion.
reduce ai (AnnoS g _ (EvalS (AnnoS _ cInner (DoBlockS e)))) = do
  e' <- reduce ai e
  let AnnoS _ _ inner = e'
  return (AnnoS g cInner inner)
-- Every other node: recurse structurally.
reduce ai (AnnoS g c e) = AnnoS g c <$> mapExprSM (reduce ai) e

-- | A computed function value or suspension, split into the data it must evaluate now (a
-- let's right-hand side, a conditional's condition, a container's elements)
-- and a remainder that computes nothing when substituted: a value, a
-- conditional choosing among values, or a container of values. 'Nothing'
-- when the computation has no such form.
splitFunctionArg ::
  AnnoS (Indexed Type) One a ->
  MorlocMonad (Maybe ([(EVar, AnnoS (Indexed Type) One a)], AnnoS (Indexed Type) One a))
splitFunctionArg x@(AnnoS (Idx gi t) c ex)
  | isValue x = return (Just ([], x))
  | otherwise = case ex of
      LetS w rhs body -> fmap (\(bs, body') -> ((w, rhs) : bs, body')) <$> splitFunctionArg body
      IfS cond th el
        | Just th' <- choice th
        , Just el' <- choice el -> do
            (bc, cond') <- bindData cond
            return (Just (bc, AnnoS (Idx gi t) c (IfS cond' th' el')))
      TupS xs -> Just <$> bindAll xs (AnnoS (Idx gi t) c . TupS)
      LstS xs -> Just <$> bindAll xs (AnnoS (Idx gi t) c . LstS)
      NamS rs -> Just <$> bindAll (map snd rs) (AnnoS (Idx gi t) c . NamS . zipSame (map fst rs))
      CoerceS k y -> fmap (fmap (AnnoS (Idx gi t) c . CoerceS k)) <$> splitFunctionArg y
      -- a suspended call computes its operands now and runs later
      IntrinsicS intr xs | intr /= IntrTry, performsEffectAt intr t -> Just <$> bindAll xs (AnnoS (Idx gi t) c . IntrinsicS intr)
      _ -> return Nothing
  where
    bindAll xs rebuildWith = do
      pieces <- mapM bindData xs
      return (concatMap fst pieces, rebuildWith (map snd pieces))
    choice y@(AnnoS g' c' ey)
      | isValue y = Just y
      | IfS cond th el <- ey, isValue cond = do
          th' <- choice th
          el' <- choice el
          return (AnnoS g' c' (IfS cond th' el'))
      | otherwise = Nothing

-- | A value as it is, or a fresh let-bound variable for anything else, with
-- its binding.
bindData ::
  AnnoS (Indexed Type) One a ->
  MorlocMonad ([(EVar, AnnoS (Indexed Type) One a)], AnnoS (Indexed Type) One a)
bindData y@(AnnoS (Idx gi t) c _)
  | isValue y = return ([], y)
  | otherwise = do
      name <- freshClosureName (EV "arg")
      refIx <- newIndex gi
      return ([(name, y)], AnnoS (Idx refIx t) c (LetBndS name))

-- | @let v = e1 in e2@, unless @e1@ is a conditional between record or tuple
-- literals and @e2@ reads @v@ only one field at a time: then each field it
-- reads is bound to a conditional of its own, between the arms' fields, and
-- no record is built (scalar replacement). A field nothing reads is dropped
-- only where both arms hold a value for it. A condition that computes is
-- bound once, before the fields. Pool path only.
bindLet ::
  (EVar -> EVar) -> Indexed Type -> Indexed Lang -> EVar -> AnnoS (Indexed Type) One (Indexed Lang) -> AnnoS (Indexed Type) One (Indexed Lang) ->
  MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
bindLet resolve g c v e1 e2 = case e1 of
  AnnoS _ ic (IfS cond th el)
    | same ic
    , Just fa <- fieldsOf th
    , Just fb <- fieldsOf el
    , Map.keysSet fa == Map.keysSet fb
    , all (\(AnnoS _ fc _) -> same fc) (Map.elems fa <> Map.elems fb)
    , not (Map.null fa) -> do
        names <- mapM (\_ -> freshClosureName v) fa
        e2' <- projectTo names e2
        if countRefs v e2' /= 0
          then plain
          else do
            let used = Map.filter (\w -> countRefs w e2' > 0) names
                dropped = Map.keys (Map.difference names used)
            if not (all (\k -> maybe False isValue (Map.lookup k fa) && maybe False isValue (Map.lookup k fb)) dropped)
              then plain
              else do
                (condBinds, condRef) <- if isValue cond then return ([], return cond) else do
                  cv <- freshClosureName v
                  let AnnoS (Idx ci ct) cc _ = cond
                  return ([(cv, cond)], (\ri -> AnnoS (Idx ri ct) cc (LetBndS cv)) <$> newIndex ci)
                fields <- sequence
                  [ do
                      cr <- condRef
                      let AnnoS (Idx ai' at) ac _ = a
                      ix <- newIndex ai'
                      return (w, AnnoS (Idx ix at) ac (IfS cr a b))
                  | (k, w) <- Map.toList used
                  , Just a <- [Map.lookup k fa]
                  , Just b <- [Map.lookup k fb]
                  ]
                foldM (\body (w, rhs) -> do
                          ix <- newIndex (let Idx gi _ = g in gi)
                          bindLet resolve (Idx ix (let Idx _ t = g in t)) c w rhs body)
                      e2' (reverse fields) >>= wrapLets g c condBinds
  AnnoS _ ic (IfS cond th el)
    | same ic
    , any endsInPart [th, el]
    , countRefs v e2 > 0
    , small e2 -> do
        let roots = Set.fromList (map resolve (concatMap rootsOf [th, el]))
            clear x = Set.null (Set.intersection roots (Set.fromList (map resolve (rootsOf x))))
        -- the body may name what the arms refer into only after its reads of
        -- v, which run first (EVAL-2)
        body <-
          if clear e2
            then return (Just ([], e2))
            else do
              h <- hoistReads Set.empty v e2
              return $ case h of
                Just (binds, rest) | not (null binds), countRefs v rest == 0 -> Just (binds, rest)
                _ -> Nothing
        case body of
          Nothing -> plain
          Just (binds, rest) -> do
            let Idx gi t = g
            e2' <- wrapLets g c binds rest
            e2b <- reindexTree e2'
            ia <- newIndex gi
            ib <- newIndex gi
            a <- bindLet resolve (Idx ia t) c v th e2'
            b <- bindLet resolve (Idx ib t) c v el e2b
            return (AnnoS g c (IfS cond a b))
  -- let v = (let y = a in b) in e2 is let y = a in let v = b in e2, where e2
  -- does not name y
  AnnoS (Idx yi _) yc (LetS y a b)
    | same yc
    , countRefs y e2 == 0
    , not (Set.member y (boundIn e2))
    , v /= y -> do
        let Idx _ t = g
        ix <- newIndex yi
        let resolve' w = case a of
              AnnoS _ _ (BndS u) | w == y -> resolve u
              AnnoS _ _ (LetBndS u) | w == y -> resolve u
              _ -> resolve w
        inner <- bindLet resolve' (Idx ix t) c v b e2
        return (AnnoS g c (LetS y a inner))
  _ -> plain
  where
    plain = return (AnnoS g c (LetS v e1 e2))
    same (Idx _ l) = let Idx _ l0 = c in l == l0
    -- an arm a reader could read in place: a local, a part of one, or a let
    -- chain ending in one
    endsInPart (AnnoS _ _ x) = case x of
      BndS _ -> True
      LetBndS _ -> True
      PatS _ _ _ (PatGet _ [] r) -> endsInPart r
      IntrinsicS IntrCtorField (r : _) -> endsInPart r
      IntrinsicS IntrListElem (r : _) -> endsInPart r
      LetS _ _ b -> endsInPart b
      IfS _ a b -> endsInPart a || endsInPart b
      _ -> False
    -- the locals an arm names: the body may not name them, since a reference
    -- into one would keep it from moving there
    rootsOf (AnnoS _ _ x) = case x of
      BndS w -> [w]
      LetBndS w -> [w]
      _ -> foldExprS rootsOf x
    -- a body small enough to copy into each arm, holding no function value
    small x = size x <= 96
    size (AnnoS _ _ x) = case x of
      LamS _ _ -> 100
      DoBlockS _ -> 100
      _ -> 1 + getSum (foldExprS (Sum . size) x)
    fieldsOf (AnnoS _ _ (NamS rs)) = Just (Map.fromList [(Right (unKey k), x) | (k, x) <- rs])
    fieldsOf (AnnoS _ _ (TupS xs)) = Just (Map.fromList [(Left i, x) | (i, x) <- zip [0 :: Int ..] xs])
    fieldsOf _ = Nothing
    single (SelectorKey (k, SelectorEnd) []) = Just (Right k)
    single (SelectorIdx (i, SelectorEnd) []) = Just (Left i)
    single _ = Nothing
    projectTo names = go
      where
        go e0@(AnnoS pg pc (PatS _ _ ev (PatGet sel [] (AnnoS _ _ (LetBndS v')))))
          | v' == v, Nothing <- patReceiver ev, Just k <- single sel, Just w <- Map.lookup k names = return (AnnoS pg pc (LetBndS w))
          | otherwise = return e0
        go e0@(AnnoS _ _ (LamS vs _)) | v `elem` vs = return e0
        go (AnnoS lg lc (LetS v' x y)) | v == v' = (\x' -> AnnoS lg lc (LetS v' x' y)) <$> go x
        go (AnnoS lg lc e) = AnnoS lg lc <$> mapExprSM go e

-- | Whether evaluating an expression performs an effect.
performs :: AnnoS g One c -> Bool
performs (AnnoS _ _ x) = case x of
  EvalS _ -> True
  LamS _ _ -> False
  DoBlockS _ -> False
  _ -> getAny (foldExprS (Any . performs) x)

-- | The reads of @v@ in an expression, each the largest part that names @v@
-- and no local the expression binds, bound to lets of their own, with the
-- expression reading those lets. Nothing if a read of @v@ is the local
-- alone, or sits under a lambda, a suspension, a forced effect, a
-- conditional's arm or a @try.
hoistReads :: Set.Set EVar -> EVar -> AnnoS (Indexed Type) One c -> MorlocMonad (Maybe ([(EVar, AnnoS (Indexed Type) One c)], AnnoS (Indexed Type) One c))
hoistReads outer v e0 = do
  found <- MM.liftIO (newIORef [])
  failed <- MM.liftIO (newIORef False)
  effected <- MM.liftIO (newIORef False)
  let sure (AnnoS _ _ x) = case x of
        BndS _ -> True
        LetBndS _ -> True
        PatS _ _ _ app -> not (looksUp app) && all sure app
        _ -> False
      names (AnnoS _ _ x) = case x of
        BndS w -> Set.singleton w
        LetBndS w -> Set.singleton w
        _ -> foldExprS names x
      opaque (AnnoS _ _ x) = case x of
        LamS _ _ -> True
        DoBlockS _ -> True
        EvalS _ -> True
        _ -> getAny (foldExprS (Any . opaque) x)
      go bound n@(AnnoS g c x)
        | countRefs v n == 0 = when (performs n) (MM.liftIO (writeIORef effected True)) >> return n
        | otherwise = case x of
            BndS _ -> MM.liftIO (writeIORef failed True) >> return n
            LetBndS _ -> MM.liftIO (writeIORef failed True) >> return n
            LamS _ _ -> MM.liftIO (writeIORef failed True) >> return n
            DoBlockS _ -> MM.liftIO (writeIORef failed True) >> return n
            LetS w a b -> do
              a' <- go bound a
              b' <- go (Set.insert w bound) b
              return (AnnoS g c (LetS w a' b'))
            _
              | Set.null (Set.intersection bound (names n)), not (opaque n) -> do
                  -- a read that can fail stays after an effect written before
                  -- it (EVAL-4)
                  late <- MM.liftIO (readIORef effected)
                  when (late && not (sure n)) $ MM.liftIO (writeIORef failed True)
                  t <- freshClosureName v
                  let Idx gi ty = g
                  ri <- newIndex gi
                  MM.liftIO (modifyIORef found ((t, n) :))
                  return (AnnoS (Idx ri ty) c (LetBndS t))
            -- a part read in a region that may not run, or whose failure a
            -- @try catches, stays there (EVAL-4)
            IfS _ a b | countRefs v a + countRefs v b > 0 -> MM.liftIO (writeIORef failed True) >> return n
            IntrinsicS IntrTry _ -> MM.liftIO (writeIORef failed True) >> return n
            EvalS y -> do
              y' <- go bound y
              MM.liftIO (writeIORef effected True)
              return (AnnoS g c (EvalS y'))
            _ -> AnnoS g c <$> mapExprSM (go bound) x
  e' <- go outer e0
  bad <- MM.liftIO (readIORef failed)
  binds <- MM.liftIO (readIORef found)
  -- one read only: two would compute what a single arm computed once
  return (if bad || length binds > 1 then Nothing else Just (reverse binds, e'))

-- | Rewrite every let of the pool tree with 'bindLet', innermost first, so a
-- reader reads a value in place rather than a copy of it (OWN-6).
--
-- A let whose right-hand side is itself a let is floated out of it, as
-- 'bindLet' does. Each level is returned as a 'Spine', so that the lets
-- already floated out of a right-hand side move again as one piece, not one
-- let at a time, and a deep chain is rewritten in linear time.
keepInPlace :: AnnoS (Indexed Type) One (Indexed Lang) -> MorlocMonad (AnnoS (Indexed Type) One (Indexed Lang))
keepInPlace e0 = spineTree <$> go Map.empty Map.empty e0
  where
    -- @aliases@ maps a let bound to another local to the local it names;
    -- @parts@ maps a let bound to a part of locals to those locals
    go aliases parts (AnnoS g c (LetS v e1 e2)) = do
      r1 <- go aliases parts e1
      let resolve w = Map.findWithDefault w w aliases
          named1 = spineNamed r1
          aliases' = case spineTop r1 of
            Just (AnnoS _ _ (BndS w)) -> Map.insert v (resolve w) aliases
            Just (AnnoS _ _ (LetBndS w)) -> Map.insert v (resolve w) aliases
            _ -> aliases
          parts'
            | spinePartOf r1 = Map.insert v (Set.fromList (map resolve named1)) parts
            | otherwise = parts
      e2' <- spineTree <$> go aliases' parts' e2
      let resolve' w = Map.findWithDefault w w aliases'
      -- a read of a part of what e1 names, after it, runs first (OWN-2,
      -- EVAL-2), unless e1 performs an effect (EVAL-4)
      early <-
        if performs e1
          then return Nothing
          else readFirst v resolve' parts' (Set.fromList (map resolve' named1)) e2'
      case early of
        Just (binds, rest) -> do
          inner <- floatLet resolve' g c v r1 rest
          leafSpine <$> wrapLets g c binds (spineTree inner)
        Nothing -> floatLet resolve' g c v r1 e2'
    go aliases parts (AnnoS g c e) = leafSpine <$> goOther aliases parts g c e

    -- the lets of @r1@ that may leave the right-hand side of @v@, which
    -- @body@ follows, are floated out of it, and 'bindLet' gives @v@ what is
    -- left; the same conditions as the float of 'bindLet'
    floatLet resolve g@(Idx gi t) c v r1 body
      | not (Seq.null (spNodes r1))
      , not (Set.null (Set.intersection (spVars r1) blocked)) || any (/= lang) (spLangs r1) =
          leafSpine <$> bindLet resolve g c v (spineTree r1) body
      | otherwise = do
          let (tailNodes, core) = floatable Seq.empty (spCore r1)
              r = foldl spineSnoc r1 tailNodes
          case Seq.viewr (spIdx r) of
            Seq.EmptyR -> leafSpine <$> bindLet resolve g c v core body
            idxs Seq.:> lastIx -> do
              let resolve'' w = resolve (Map.findWithDefault w w (spAliases r))
              x <- bindLet resolve'' (Idx lastIx t) c v core body
              return r {spIdx = gi Seq.<| idxs, spLang = Just c, spCore = x}
      where
        Idx _ lang = c
        bodyBinders = boundIn body
        blocked = Set.insert v (Set.fromList (namedIn body) <> bodyBinders)
        floatable acc (AnnoS (Idx yi _) yc@(Idx _ yl) (LetS y a b))
          | yl == lang
          , countRefs y body == 0
          , not (Set.member y bodyBinders)
          , v /= y = floatable (acc Seq.|> (yi, yc, y, a)) b
        floatable acc x = (acc, x)

    spineTop r
      | Seq.null (spNodes r) = Just (spCore r)
      | otherwise = Nothing
    spineNamed r = concatMap (\(_, _, a) -> namedIn a) (toList (spNodes r)) <> namedIn (spCore r)
    spinePartOf r = case (Seq.viewr (spNodes r), spCore r) of
      (_ Seq.:> (_, w, a), AnnoS _ _ (LetBndS w')) | w == w' -> partOf a
      _ -> partOf (spCore r)

    goOther aliases parts g c e = do
      e' <- mapExprSM (fmap spineTree . go aliases parts) e
      return $ case e' of
        -- a map of a representation cast is the container itself: the cast
        -- runs only where the newtype has no form of its own, so it changes
        -- no value there, and map id is id (NEWT-10)
        IntrinsicS IntrMap [f, xs]
          | Just _ <- castDir f -> let AnnoS _ _ xe = xs in AnnoS g c xe
        AppS (AnnoS _ _ (ExeS (SrcCall (Idx _ src)))) [f, xs]
          | srcAlias src == EV "map"
          , Just _ <- castDir f -> let AnnoS _ _ xe = xs in AnnoS g c xe
        _ -> AnnoS g c e'
      where
        castDir (AnnoS _ fc (LamS [x] (AnnoS _ _ (CoerceS (CoerceNewtype dir _) (AnnoS _ _ body)))))
          | sameLang fc, isVar x body = Just dir
        castDir _ = Nothing
        isVar x (BndS y) = x == y
        isVar x (LetBndS y) = x == y
        isVar _ _ = False
        sameLang (Idx _ l) = let Idx _ l0 = c in l == l0
    namedIn (AnnoS _ _ x) = case x of
      BndS w -> [w]
      LetBndS w -> [w]
      _ -> foldExprS namedIn x
    partOf (AnnoS _ _ x) = case x of
      PatS _ _ _ (PatGet _ [] r) -> isLocal r || partOf r
      IntrinsicS IntrCtorField (r : _) -> isLocal r || partOf r
      IntrinsicS IntrListElem (r : _) -> isLocal r || partOf r
      IfS _ a b -> partOf a || partOf b
      LetS w a (AnnoS _ _ (LetBndS w')) | w == w' -> partOf a
      LetS _ _ b -> partOf b
      _ -> False
    isLocal (AnnoS _ _ x) = case x of
      BndS _ -> True
      LetBndS _ -> True
      _ -> False
    -- the one part of the body that reads a let referring into what the
    -- right-hand side names, hoisted, if there is exactly one
    readFirst v resolve parts named body =
      case [y | (y, roots) <- Map.toList parts, not (Set.null (Set.intersection roots named)), countRefs y body > 0] of
        [y] | not (Set.member (resolve y) named) -> hoistReads (Set.singleton v) y body >>= \h -> return $ case h of
          Just (binds, rest) | not (null binds), countRefs y rest == 0 -> Just (binds, rest)
          _ -> Nothing
        _ -> return Nothing

type PoolTree = AnnoS (Indexed Type) One (Indexed Lang)

-- | A tree as the lets on its spine and the expression below them. Node
-- @j@ of the spine is the let at index @j@ of 'spIdx', and every let has
-- the type of the expression below them all and, once floated, the
-- language annotation of the let it was floated out of ('spLang'). 'spVars', 'spLangs' and
-- 'spAliases' summarize the lets: their names, their languages, and for a
-- let bound to another local, the local it names, followed through the lets
-- before it.
data Spine = Spine
  { spNodes :: Seq.Seq (Indexed Lang, EVar, PoolTree)
  , spIdx :: Seq.Seq Int
  , spLang :: Maybe (Indexed Lang)
  , spCore :: PoolTree
  , spVars :: Set.Set EVar
  , spLangs :: Set.Set Lang
  , spAliases :: Map.Map EVar EVar
  }

leafSpine :: PoolTree -> Spine
leafSpine x = Spine Seq.empty Seq.empty Nothing x Set.empty Set.empty Map.empty

spineSnoc :: Spine -> (Int, Indexed Lang, EVar, PoolTree) -> Spine
spineSnoc r (i, yc@(Idx _ l), y, a) =
  r
    { spNodes = spNodes r Seq.|> (yc, y, a)
    , spIdx = spIdx r Seq.|> i
    , spVars = Set.insert y (spVars r)
    , spLangs = Set.insert l (spLangs r)
    , spAliases = case a of
        AnnoS _ _ (BndS u) -> Map.insert y (Map.findWithDefault u u (spAliases r)) (spAliases r)
        AnnoS _ _ (LetBndS u) -> Map.insert y (Map.findWithDefault u u (spAliases r)) (spAliases r)
        _ -> spAliases r
    }

spineTree :: Spine -> PoolTree
spineTree (Spine nodes idxs lang core _ _ _) =
  let AnnoS (Idx _ t) _ _ = core
   in foldr (\(i, (yc, y, a)) b -> AnnoS (Idx i t) (fromMaybe yc lang) (LetS y a b)) core (Seq.zip idxs nodes)

-- | The names an expression binds, by a let or a lambda.
boundIn :: AnnoS g One c -> Set.Set EVar
boundIn (AnnoS _ _ x) = case x of
  LetS w a b -> Set.insert w (boundIn a <> boundIn b)
  LamS ws b -> Set.fromList ws <> boundIn b
  _ -> foldExprS boundIn x

-- | A constructor or list literal a name is known to hold: its language,
-- shape and fields, or no fields where only its tag or length may be
-- answered.
data KnownCon = KnownCon Lang KnownShape (Maybe [PoolTree])

data KnownShape = KnownCtor MT.Text | KnownList Int

-- | OWN-11: a tag test or field read of a constructor literal, a length
-- test or constant-index read of a list literal, or one of these of a let
-- bound to such a literal, is the answer it must give, and a conditional
-- on a known condition is its chosen arm. A let-bound literal's fields
-- that are not atoms are bound to lets of their own where the literal was
-- (EVAL-1, EVAL-3); a list element nothing reads is dropped. The literal's
-- let is dropped once nothing reads it. Pool path only; every read, the
-- literal and its fields in one language.
foldKnownCons :: PoolTree -> MorlocMonad PoolTree
foldKnownCons = go Map.empty
  where
    go env (AnnoS g c e) = case e of
      LetS v e1 e2 -> do
        e1' <- go env e1
        letKnown env g c v e1' e2
      LamS vs b -> AnnoS g c . LamS vs <$> go (foldr unbind env vs) b
      IntrinsicS IntrTagTest [s, nm@(AnnoS _ _ (StrS name))] -> do
        s' <- go env s
        return $ case known env s' of
          Just (_, KnownCon l (KnownCtor cn) _) | l == langOfAnno c -> AnnoS g c (LogS (cn == name))
          _ -> AnnoS g c (IntrinsicS IntrTagTest [s', nm])
      IntrinsicS IntrListLenTest [s, k@(AnnoS _ _ (IntS _ n))] -> do
        s' <- go env s
        return $ case known env s' of
          Just (_, KnownCon l (KnownList len) _) | l == langOfAnno c -> AnnoS g c (LogS (toInteger len == n))
          _ -> AnnoS g c (IntrinsicS IntrListLenTest [s', k])
      IntrinsicS IntrListElem [s, ix@(AnnoS _ _ (IntS _ i))] -> do
        s' <- go env s
        case known env s' of
          Just (shared, KnownCon l (KnownList _) (Just fs))
            | l == langOfAnno c
            , i >= 0
            , (f : _) <- drop (fromInteger i) fs
            , langOfAnno (annOf f) == l ->
                if shared then reindexTree f else return f
          _ -> return (AnnoS g c (IntrinsicS IntrListElem [s', ix]))
      IntrinsicS IntrCtorField [s, nm@(AnnoS _ _ (StrS name)), ix@(AnnoS _ _ (IntS _ i))] -> do
        s' <- go env s
        case known env s' of
          Just (shared, KnownCon l (KnownCtor cn) (Just fs))
            | l == langOfAnno c
            , cn == name
            , (f : _) <- drop (fromInteger i) fs
            , i >= 0
            , langOfAnno (annOf f) == l ->
                if shared then reindexTree f else return f
          _ -> return (AnnoS g c (IntrinsicS IntrCtorField [s', nm, ix]))
      IfS cond a b -> do
        cond' <- go env cond
        case cond' of
          AnnoS _ _ (LogS True) -> go env a
          AnnoS _ _ (LogS False) -> go env b
          _ -> AnnoS g c <$> (IfS cond' <$> go env a <*> go env b)
      _ -> AnnoS g c <$> mapExprSM (go env) e

    -- the constructor or list a subject is known to be, and whether its
    -- fields are shared by several reads
    known _ s@(AnnoS _ sc (ConS _ n _ xs))
      | isValue s = Just (False, KnownCon (langOfAnno sc) (KnownCtor n) (Just xs))
    known _ s@(AnnoS _ sc (LstS xs))
      | isValue s = Just (False, KnownCon (langOfAnno sc) (KnownList (length xs)) (Just xs))
    known env (AnnoS _ _ (BndS w)) = (,) True <$> Map.lookup w env
    known env (AnnoS _ _ (LetBndS w)) = (,) True <$> Map.lookup w env
    known _ _ = Nothing

    letKnown env g@(Idx gi t) c v e1' e2 = case floatLets e1' of
      -- let v = (let y = a in b) in e2 is let y = a in let v = b in e2,
      -- where e2 does not name y
      (lets@(_ : _), core)
        | Just _ <- literal core
        , all (\(_, _, y, _) -> countRefs y e2 == 0) lets -> do
            inner <- letKnown (foldr (\(_, _, y, _) -> unbind y) env lets) g c v core e2
            foldrM (\(_, yc, y, a) body -> do
                      ix <- newIndex gi
                      return (AnnoS (Idx ix t) yc (LetS y a body)))
                   inner lets
      _ -> case e1' of
        AnnoS gc cc _
          | Just (shape, xs, rebuild) <- literal e1'
          , l <- langOfAnno c
          , langOfAnno cc == l
          , all (\x -> langOfAnno (annOf x) == l && not (hasEval x)) xs ->
              if foldable l shape v e2
                then do
                  pieces <- mapM atomize xs
                  let atoms = map snd pieces
                  e2' <- go (Map.insert v (KnownCon l shape (Just atoms)) (unbind v env)) e2
                  let body =
                        if countRefs v e2' == 0
                          then e2'
                          else AnnoS g c (LetS v (AnnoS gc cc (rebuild atoms)) e2')
                      dropped rhs = case shape of
                        KnownList _ -> True
                        KnownCtor _ -> isValue rhs
                  foldrM (\(w, rhs) b ->
                            if dropped rhs && countRefs w b == 0
                              then return b
                              else do
                                ix <- newIndex gi
                                letKnown env (Idx ix t) c w rhs b)
                         body (concatMap fst pieces)
                -- other reads remain: only the tag or length is known
                else do
                  e2' <- go (Map.insert v (KnownCon l shape Nothing) (unbind v env)) e2
                  return $
                    if countRefs v e2' == 0 && isValue e1'
                      then e2'
                      else AnnoS g c (LetS v e1' e2')
        AnnoS _ _ (BndS w) | Just kc <- Map.lookup w env -> alias kc
        AnnoS _ _ (LetBndS w) | Just kc <- Map.lookup w env -> alias kc
        _ -> do
          ungrouped <- splitGroup g c v e1' e2
          case ungrouped of
            Just e' -> go env e'
            Nothing -> AnnoS g c . LetS v e1' <$> go (unbind v env) e2
      where
        alias kc = do
          e2' <- go (Map.insert v kc (unbind v env)) e2
          return (if countRefs v e2' == 0 then e2' else AnnoS g c (LetS v e1' e2'))

    literal (AnnoS _ _ (ConS tv n k xs)) = Just (KnownCtor n, xs, ConS tv n k)
    literal (AnnoS _ _ (LstS xs)) = Just (KnownList (length xs), xs, LstS)
    literal _ = Nothing

    floatLets (AnnoS yg yc (LetS y a b)) = let (ls, core) = floatLets b in ((yg, yc, y, a) : ls, core)
    floatLets x = ([], x)

    -- a field as an atom: itself, or a reference to a let it is bound to
    atomize x@(AnnoS (Idx xi xt) xc _)
      | isAtom x = return ([], x)
      | otherwise = do
          w <- freshClosureName (EV "field")
          ri <- newIndex xi
          return ([(w, x)], AnnoS (Idx ri xt) xc (LetBndS w))

    isAtom (AnnoS _ _ x) = case x of
      BndS _ -> True
      LetBndS _ -> True
      IntS _ _ -> True
      RealS _ _ -> True
      LogS _ -> True
      UniS -> True
      NullS -> True
      _ -> False

    hasEval (AnnoS _ _ x) = case x of
      EvalS _ -> True
      _ -> getAny (foldExprS (Any . hasEval) x)

    unbind w = Map.filter (\(KnownCon _ _ fs) -> not (any (names w) (concat fs))) . Map.delete w
    names w (AnnoS _ _ x) = case x of
      BndS u -> u == w
      LetBndS u -> u == w
      _ -> getAny (foldExprS (Any . names w) x)

    -- every reference to v in e is the subject of a read of its shape in
    -- language l, or names an alias whose references all are
    foldable l shape v e = let n = countRefs v e in n > 0 && n == readsOf l shape v e
    readsOf l shape v (AnnoS _ c x) = case (shape, x) of
      (KnownCtor _, IntrinsicS IntrTagTest [s, AnnoS _ _ (StrS _)])
        | isRef v s, langOfAnno c == l -> 1
      (KnownCtor _, IntrinsicS IntrCtorField (s : rest@[AnnoS _ _ (StrS _), AnnoS _ _ (IntS _ _)]))
        | isRef v s, langOfAnno c == l -> 1 + sum (map (readsOf l shape v) rest)
      (KnownList _, IntrinsicS IntrListLenTest [s, AnnoS _ _ (IntS _ _)])
        | isRef v s, langOfAnno c == l -> 1
      (KnownList _, IntrinsicS IntrListElem [s, AnnoS _ _ (IntS _ _)])
        | isRef v s, langOfAnno c == l -> 1
      (_, LamS vs _) | v `elem` vs -> 0
      (_, LetS w a b)
        | isRef v a -> (if foldable l shape w b then 1 else 0) + (if w == v then 0 else readsOf l shape v b)
        | w == v -> readsOf l shape v a
      _ -> getSum (foldExprS (Sum . readsOf l shape v) x)
    isRef v (AnnoS _ _ (BndS w)) = v == w
    isRef v (AnnoS _ _ (LetBndS w)) = v == w
    isRef _ _ = False

    annOf (AnnoS _ c _) = c

-- | OWN-11: a let of a getter of several fields, where every
-- reference to the let reads one field of the tuple it would build and
-- only reads it: each field read is bound to a getter of its own, and no
-- tuple is built. What the getter reads, where it is no local, is bound
-- first. Nothing where a reference may keep a field, since the
-- whole tuple may be moved out of the local at once (OWN-5).
splitGroup :: Indexed Type -> Indexed Lang -> EVar -> PoolTree -> PoolTree -> MorlocMonad (Maybe PoolTree)
splitGroup (Idx gi t) c v e1 e2 = case e1 of
  AnnoS (Idx _ out) ic (PatS (Idx fi _) fc ev (PatGet sel [] recv@(AnnoS (Idx ri recvT) rc _)))
    | not (selectorHasBracket sel)
    , paths@(_ : _ : _) <- ungroup sel
    , Nothing <- patReceiver ev
    , all ((== l) . langOfAnno) [ic, fc, rc]
    , AppT (VarT h) args <- out
    , ts <- tyArgs args
    , h == BT.tuple (length paths)
    , length ts == length paths
    , total <- countRefs v e2
    , total > 0
    , not (Set.member v (boundIn e2))
    , total == fieldReads e2 -> do
        isIFile <- typeHeadIsIFile recvT
        if isIFile then return Nothing else do
          names <- mapM (\_ -> freshClosureName v) paths
          e2' <- redirect names e2
          (bound, r) <-
            if isLocal recv
              then let AnnoS _ _ x = recv in return ([], x)
              else (\w -> ([(w, recv)], LetBndS w)) <$> freshClosureName v
          reads' <- foldrM
            (\(w, path, ft) body ->
              if countRefs w body == 0 then return body else do
                [li, xi, fi', ri'] <- mapM newIndex [gi, gi, fi, ri]
                let getter = AnnoS (Idx xi ft) ic (PatS (Idx fi' (FunT [recvT] ft)) fc ev (PatGet (selectorOf path) [] (AnnoS (Idx ri' recvT) rc r)))
                return (AnnoS (Idx li t) c (LetS w getter body)))
            e2' (zip3Same names paths ts)
          Just <$> foldrM (\(w, x) body -> (\li -> AnnoS (Idx li t) c (LetS w x body)) <$> newIndex gi) reads' bound
  _ -> return Nothing
  where
    l = langOfAnno c
    isLocal (AnnoS _ _ x) = case x of
      BndS w -> w /= v
      LetBndS w -> w /= v
      _ -> False
    isRef (AnnoS _ _ x) = case x of
      BndS w -> w == v
      LetBndS w -> w == v
      _ -> False
    -- the field a read of the tuple names, and the path past it
    fieldRead (AnnoS _ pc (PatS _ _ ev (PatGet sel [] s)))
      | isRef s
      , langOfAnno pc == l
      , Nothing <- patReceiver ev
      , not (selectorHasBracket sel)
      , [Left i : rest] <- ungroup sel =
          Just (i, rest)
    fieldRead _ = Nothing
    one x = maybe 0 (const 1) (fieldRead x)
    -- the reads of a field that keep nothing
    fieldReads :: PoolTree -> Int
    fieldReads (AnnoS _ xc x) = case x of
      LamS _ _ -> 0
      DoBlockS _ -> 0
      AppS f xs
        | Just _ <- calledHead f, AnnoS _ fc _ <- f, langOfAnno fc == l, langOfAnno xc == l -> sum (map one xs) + inner xs
      IntrinsicS intr (s : rest)
        | intr `elem` [IntrTagTest, IntrCtorField, IntrListElem, IntrListLenTest] -> one s + inner (s : rest)
      _ -> getSum (foldExprS (Sum . fieldReads) x)
    inner = sum . map fieldReads
    redirect names e = case fieldRead e of
      Just (i, rest) | (w : _) <- drop i names, AnnoS xg xc (PatS (Idx pf (FunT _ r)) pc ev (PatGet _ [] (AnnoS (Idx si _) sc _))) <- e ->
        return $ case rest of
          [] -> AnnoS xg xc (LetBndS w)
          _ -> AnnoS xg xc (PatS (Idx pf (FunT [fieldType i] r)) pc ev (PatGet (selectorOf rest) [] (AnnoS (Idx si (fieldType i)) sc (LetBndS w))))
      _ | AnnoS xg xc x <- e -> AnnoS xg xc <$> mapExprSM (redirect names) x
    fieldType i = case e1 of
      AnnoS (Idx _ (AppT _ args)) _ _ | (ft : _) <- drop i (tyArgs args) -> ft
      AnnoS (Idx _ out) _ _ -> out
    selectorOf = foldr step SelectorEnd
    step (Left i) s = SelectorIdx (i, s) []
    step (Right k) s = SelectorKey (k, s) []

langOfAnno :: Indexed Lang -> Lang
langOfAnno (Idx _ l) = l

-- | OWN-11: a call of a self-recursive helper that passes a constructor
-- literal, or a let bound to one whose fields are atoms, at a parameter the
-- helper tag-tests, calls a copy of the helper that takes the
-- constructor's fields in that parameter's place, with the constructor
-- written into its body and reduced there ('foldKnownCons'). The copy is
-- one step of the helper: it calls the helper, not itself. It keeps the
-- helper's name, so a failure in it is traced as one in the helper
-- (DIAG-5). A copy that still holds the constructor is not made. Declined,
-- as 'StaticArgs' declines: a labeled call, a helper holding a label, a
-- staged helper, a mutually recursive one, a call in the helper itself, a
-- call or helper in another language, and a helper larger than
-- 'maxUnfoldSize'.
unfoldKnownCalls :: [PoolTree] -> MorlocMonad [PoolTree]
unfoldKnownCalls trees = do
  stateNames <- MM.gets stateName
  stages <- MM.gets stateRecStages
  let named = [(v, t) | t@(AnnoS (Idx gi _) _ _) <- trees, Just v <- [Map.lookup gi stateNames]]
      calls = Map.fromListWith Set.union [(v, Set.fromList (callsOf t)) | (v, t) <- named]
      callees w = Set.toList (Map.findWithDefault Set.empty w calls)
      reach seen [] = seen
      reach seen (w : ws)
        | Set.member w seen = reach seen ws
        | otherwise = reach (Set.insert w seen) (callees w <> ws)
      mutual v = any (\w -> w /= v && Set.member v (reach Set.empty [w])) (callees v)
      helpers = Map.fromList
        [ (v, (t, length vs, matched))
        | (v, t@(AnnoS (Idx _ (FunT ts _)) _ (LamS vs body))) <- named
        , length ts == length vs
        , v `elem` callees v
        , not (Map.member v stages)
        , not (mutual v)
        , not (hasLabel body)
        , treeSize body <= maxUnfoldSize
        , let matched = [i | (i, p) <- indexed vs, tagTested p body]
        , not (null matched)
        ]
  if Map.null helpers
    then return trees
    else do
      copiesRef <- MM.liftIO (newIORef Map.empty)
      madeRef <- MM.liftIO (newIORef [])
      trees' <- mapM (unfoldIn helpers copiesRef madeRef) trees
      made <- MM.liftIO (readIORef madeRef)
      return (trees' <> made)
  where
    unfoldIn helpers copiesRef madeRef t@(AnnoS (Idx gi _) _ _) = do
      self <- Map.lookup gi <$> MM.gets stateName
      changed <- MM.liftIO (newIORef False)
      let walk known (AnnoS g c e) = case e of
            -- the call a label wraps is the labeled call
            LabelS k (AnnoS ag ac (AppS f xs)) ->
              AnnoS g c . LabelS k . AnnoS ag ac <$> (AppS <$> walk known f <*> mapM (walk known) xs)
            AppS f@(AnnoS (Idx fi _) fc (CallS h)) xs
              | Just hp@(AnnoS _ hc _, n, matched) <- Map.lookup h helpers
              , Just h /= self
              , length xs == n
              , langOfAnno fc == langOfAnno c
              , langOfAnno hc == langOfAnno c -> do
                  xs' <- mapM (walk known) xs
                  case [(i, a) | (i, x) <- indexed xs', i `elem` matched, Just a <- [conArg known x]] of
                    ((i, (lets, shared, tv, cn, k, fields)) : _) -> do
                      made <- copyFor copiesRef madeRef h hp i tv cn k [ft | AnnoS (Idx _ ft) _ _ <- fields]
                      case made of
                        Nothing -> return (AnnoS g c (AppS f xs'))
                        Just (name, ft) -> do
                          fields' <- if shared then mapM reindexTree fields else return fields
                          let (pre, rest) = splitAt i xs'
                              call = AnnoS g c (AppS (AnnoS (Idx fi ft) fc (CallS name)) (pre <> fields' <> drop 1 rest))
                              Idx gIdx gT = g
                          MM.liftIO (writeIORef changed True)
                          foldrM (\(y, yc, a) body -> do
                                    ix <- newIndex gIdx
                                    return (AnnoS (Idx ix gT) yc (LetS y a body)))
                                 call lets
                    [] -> return (AnnoS g c (AppS f xs'))
            LetS v a b -> do
              a' <- walk known a
              let known' = case a' of
                    AnnoS _ _ (ConS tv cn k fs) | all isAtomNode fs -> Map.insert v (tv, cn, k, fs) (forget v known)
                    _ -> forget v known
              AnnoS g c . LetS v a' <$> walk known' b
            LamS vs b -> AnnoS g c . LamS vs <$> walk (foldr forget known vs) b
            _ -> AnnoS g c <$> mapExprSM (walk known) e
      t' <- walk Map.empty t
      done <- MM.liftIO (readIORef changed)
      if done then foldKnownCons t' else return t'

    -- a name rebound: neither it nor a constructor whose fields name it
    -- is known below
    forget w = Map.filter (\(_, _, _, fs) -> not (any (isNamed w) fs)) . Map.delete w

    -- the constructor an argument is: a literal, after the lets that
    -- compute its fields, or a let bound to one
    conArg known (AnnoS _ yc x) = case x of
      ConS tv cn k fs -> Just ([], False, tv, cn, k, fs)
      LetS y a b -> (\(ls, sh, tv, cn, k, fs) -> ((y, yc, a) : ls, sh, tv, cn, k, fs)) <$> conArg known b
      BndS w -> fromKnown <$> Map.lookup w known
      LetBndS w -> fromKnown <$> Map.lookup w known
      _ -> Nothing
      where
        fromKnown (tv, cn, k, fs) = ([], True, tv, cn, k, fs)

    -- the copy of helper h taking constructor cn's fields at parameter i:
    -- one made before, a new one, or none
    copyFor copiesRef madeRef h (ht, _, _) i tv cn k fieldTs = do
      copies <- MM.liftIO (readIORef copiesRef)
      case Map.lookup (h, i, cn) copies of
        Just r -> return r
        Nothing
          | Map.size (Map.filterWithKey (\(h', _, _) _ -> h' == h) copies) >= maxKnownCopies -> return Nothing
          | otherwise -> do
              r <- makeCopy madeRef h ht i tv cn k fieldTs
              MM.liftIO (modifyIORef copiesRef (Map.insert (h, i, cn) r))
              return r

    makeCopy madeRef h ht@(AnnoS (Idx source _) _ _) i tv cn k fieldTs = do
      copy <- reindexTree ht >>= freshBinders
      case copy of
        AnnoS (Idx gi (FunT ts r)) hc (LamS vs body)
          | (preVs, p : postVs) <- splitAt i vs
          , (preTs, pT : postTs) <- splitAt i ts -> do
              fs <- mapM (const (freshClosureName (EV "field"))) fieldTs
              fieldNodes <- sequence [(\ix -> AnnoS (Idx ix ft) hc (BndS f)) <$> newIndex gi | (f, ft) <- zipSame fs fieldTs]
              conIdx <- newIndex gi
              letIdx <- newIndex gi
              body' <- rebindBndToLet p body
              let AnnoS (Idx _ bodyT) _ _ = body
              folded <- foldKnownCons (AnnoS (Idx letIdx bodyT) hc (LetS p (AnnoS (Idx conIdx pT) hc (ConS tv cn k fieldNodes)) body'))
              case folded of
                AnnoS _ _ (LetS w _ _) | w == p -> return Nothing
                _ -> do
                  let ft = FunT (preTs <> fieldTs <> postTs) r
                      name = EV (unEVar h <> "`known" <> MT.show' gi)
                  MM.modify' $ \st ->
                    st { stateName = Map.insert gi name (stateName st)
                       , stateNameSource = Map.insert gi source (stateNameSource st)
                       , stateRecursionTargets = Map.insert name gi (stateRecursionTargets st)
                       }
                  MM.liftIO (modifyIORef madeRef (<> [AnnoS (Idx gi ft) hc (LamS (preVs <> fs <> postVs) folded)]))
                  return (Just (name, ft))
        _ -> return Nothing

    isAtomNode (AnnoS _ _ x) = case x of
      BndS _ -> True
      LetBndS _ -> True
      IntS _ _ -> True
      RealS _ _ -> True
      LogS _ -> True
      UniS -> True
      NullS -> True
      _ -> False

    callsOf (AnnoS _ _ e) = case e of
      CallS w -> [w]
      _ -> concat (foldExprS (\x -> [callsOf x]) e)
    hasLabel (AnnoS _ _ e) = case e of
      LabelS _ _ -> True
      _ -> getAny (foldExprS (Any . hasLabel) e)
    treeSize (AnnoS _ _ e) = 1 + getSum (foldExprS (Sum . treeSize) e)
    -- a tag test of p, or of a let naming p
    tagTested p (AnnoS _ _ e) = case e of
      IntrinsicS IntrTagTest (s : _) | isNamed p s -> True
      LetS w a b | isNamed p a -> tagTested w b || tagTested p b
      _ -> getAny (foldExprS (Any . tagTested p) e)
    isNamed p (AnnoS _ _ (BndS w)) = w == p
    isNamed p (AnnoS _ _ (LetBndS w)) = w == p
    isNamed _ _ = False

-- | The most copies 'unfoldKnownCalls' makes of one helper.
maxKnownCopies :: Int
maxKnownCopies = 16

-- | The largest helper body 'unfoldKnownCalls' copies.
maxUnfoldSize :: Int
maxUnfoldSize = 64

-- | A tree with every name it binds renamed fresh, so a copy put inside
-- another binds no name twice on a path (see 'Realize.renameShadowing').
freshBinders :: AnnoS g One c -> MorlocMonad (AnnoS g One c)
freshBinders = go Map.empty
  where
    go m (AnnoS g c e) = AnnoS g c <$> case e of
      BndS v -> return (BndS (Map.findWithDefault v v m))
      LetBndS v -> return (LetBndS (Map.findWithDefault v v m))
      LamS vs b -> do
        vs' <- mapM freshClosureName vs
        LamS vs' <$> go (foldr (uncurry Map.insert) m (zipSame vs vs')) b
      LetS v a b -> do
        a' <- go m a
        v' <- freshClosureName v
        LetS v' a' <$> go (Map.insert v v' m) b
      _ -> mapExprSM (go m) e

isLam :: AnnoS g f c -> Bool
isLam (AnnoS _ _ (LamS _ _)) = True
isLam _ = False

-- | A throw at another type.
retypeThrow :: Intrinsic -> Int -> Type -> c -> [AnnoS (Indexed Type) One c] -> MorlocMonad (AnnoS (Indexed Type) One c)
retypeThrow intr from t c msg = do
  ix <- newIndex from
  return (AnnoS (Idx ix t) c (IntrinsicS intr msg))

-- | Split a suspension-building application into the arguments that are not
-- values (to be bound by lets, returned in order) and the application of the
-- function to values. Anything else is returned unchanged.
hoistThunkArgs ::
  AnnoS (Indexed Type) One a ->
  MorlocMonad ([(EVar, AnnoS (Indexed Type) One a)], AnnoS (Indexed Type) One a)
hoistThunkArgs e@(AnnoS g@(Idx _ (EffectT _ _)) c (AppS f xs))
  | isValue f && not (all isValue xs) = do
      pieces <- mapM hoistThunkArg xs
      return (concatMap fst pieces, AnnoS g c (AppS f (map snd pieces)))
  | otherwise = return ([], e)
hoistThunkArgs (AnnoS g@(Idx _ (EffectT _ _)) c (PatS fg fc ev app))
  | not (all isValue app) = do
      pieces <- traverse hoistThunkArg app
      return (foldMap fst pieces, AnnoS g c (PatS fg fc ev (fmap snd pieces)))
hoistThunkArgs e = return ([], e)

hoistThunkArg ::
  AnnoS (Indexed Type) One a ->
  MorlocMonad ([(EVar, AnnoS (Indexed Type) One a)], AnnoS (Indexed Type) One a)
hoistThunkArg x
  | isValue x = return ([], x)
  | otherwise = do
      -- a nested suspension builder: its own arguments first
      (inner, x') <- hoistThunkArgs x
      (bs, y) <- bindData x'
      return (inner <> bs, y)

-- | @let v1 = e1 in ... let vn = en in body@, each let annotated like the
-- application it came from.
wrapLets ::
  Indexed Type -> a -> [(EVar, AnnoS (Indexed Type) One a)] -> AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
wrapLets _ _ [] body = return body
wrapLets i@(Idx gi t) c ((v, rhs) : rest) body = do
  inner <- wrapLets i c rest body
  letIx <- newIndex gi
  return (AnnoS (Idx letIx t) c (LetS v rhs inner))

isFunctionType :: Type -> Bool
isFunctionType (FunT _ _) = True
isFunctionType _ = False

-- | A copy of a tree with fresh indices carrying the state of those they copy.
--
-- A staged lambda inside the tree is staged in the copy too: its stage entry
-- is the copy of its stage entry.
reindexTree :: AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
reindexTree t0 = do
  renamedRef <- MM.liftIO (newIORef Map.empty)
  let go (AnnoS (Idx gi t) c e) = do
        gi' <- newIndex gi
        MM.liftIO (modifyIORef renamedRef (Map.insert gi gi'))
        AnnoS (Idx gi' t) c <$> mapExprSM go e
  t' <- go t0
  renamed <- MM.liftIO (readIORef renamedRef)
  entries <- MM.gets stateStageEntries
  let copied =
        Map.fromList
          [ (gi', (k, s'))
          | (gi, gi') <- Map.toList renamed
          , Just (k, s) <- [Map.lookup gi entries]
          , Just s' <- [Map.lookup s renamed]
          ]
  MM.modify' (\st -> st {stateStageEntries = Map.union copied (stateStageEntries st)})
  return t'

-- | A fresh let-name for the closure a function-typed argument computes.
freshClosureName :: EVar -> MorlocMonad EVar
freshClosureName (EV v) = do
  k <- MM.getCounter
  return (EV (v <> "`c" <> MT.show' k))

-- | @\ys -> f ys@ at type @t@: a lambda value that calls the let-bound
-- closure @f@. Built with the annotations of the expression @f@ is bound to.
etaCall :: EVar -> Type -> AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
etaCall f t@(FunT ins out) (AnnoS (Idx gi _) c _) = do
  ys <- mapM (const (freshClosureName (EV "eta"))) ins
  lamIx <- newIndex gi
  appIx <- newIndex gi
  headIx <- newIndex gi
  argIxs <- mapM (\_ -> newIndex gi) ins
  let args = [AnnoS (Idx ix ty) c (BndS y) | (ix, ty, y) <- zip3Same argIxs ins ys]
      call = AnnoS (Idx appIx out) c (AppS (AnnoS (Idx headIx t) c (LetBndS f)) args)
  return (AnnoS (Idx lamIx t) c (LamS ys call))
-- not a function type: the closure is referenced directly
etaCall f _ (AnnoS (Idx gi t) c _) = do
  headIx <- newIndex gi
  return (AnnoS (Idx headIx t) c (LetBndS f))

-- | Count free references to @v@, using the same shadowing rules as
-- 'substituteAnnoS' -- i.e. the number of sites 'substituteAnnoS' would
-- replace. Recursion stops at any binder that shadows @v@ (a lambda binding
-- @v@, or an inner let of @v@), matching the substitution's shadow handling.
countRefs :: EVar -> AnnoS (Indexed Type) One a -> Int
countRefs v = go
  where
    go (AnnoS _ _ (BndS v'))     | v == v'     = 1
    go (AnnoS _ _ (LetBndS v'))  | v == v'     = 1
    go (AnnoS _ _ (LamS vs _))   | v `elem` vs = 0
    go (AnnoS _ _ (LetS v' e1 _)) | v == v'    = go e1
    go (AnnoS _ _ e)                           = getSum (foldExprS (Sum . go) e)

-- | Traverse every FREE reference to @v@ (as 'BndS' or 'LetBndS'), applying
-- @act@ to each such node; stop at any binder that shadows @v@ (a 'LamS'
-- binding @v@, or an inner 'LetS' of @v@). This is the shared "free occurrence
-- of @v@" rule behind 'substituteAnnoS' and 'rebindBndToLet' (and, as a fold,
-- 'countRefs') -- keeping it in one place guarantees they agree on exactly
-- which references they touch, the correctness precondition of the
-- 'reduce' share branch.
onFreeRef ::
  EVar ->
  (AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)) ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
onFreeRef v act = f
  where
    f e0@(AnnoS _ _ (BndS v'))     | v == v'     = act e0
    f e0@(AnnoS _ _ (LetBndS v'))  | v == v'     = act e0
    f e0@(AnnoS _ _ (LamS vs _))   | v `elem` vs = return e0  -- shadowed
    -- a non-recursive let shadows v in its body, not in its right-hand side
    f (AnnoS g c (LetS v' e1 e2)) | v == v'      = (\e1' -> AnnoS g c (LetS v' e1' e2)) <$> f e1
    f (AnnoS g c e)                              = AnnoS g c <$> mapExprSM f e

-- | Substitute every free reference to @v@ with @r@. The FIRST free occurrence
-- reuses @r@ as-is (a move, no copy); every SUBSEQUENT occurrence gets a
-- REINDEXED copy with fresh manifold ids. Reindexing exists only to stop
-- several inserted copies from collapsing to one manifold at codegen (each site
-- would then see the first site's value, e.g. a producer
-- @\\sink -> do { sink a; sink b }@); a single occurrence has nothing to
-- disambiguate, so it is moved rather than copied. Reusing the original for one
-- site and cloning only the extras keeps a chain of reductions linear -- a
-- singly-used parameter never re-copies its (growing) argument -- while still
-- giving every extra site a distinct manifold. Correct for any reference count,
-- so callers need not branch on it. See the module header ("Substitution
-- requires reindexing").
substituteAnnoS ::
  EVar ->
  AnnoS (Indexed Type) One a ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
substituteAnnoS v r target = do
  reused <- MM.liftIO (newIORef False)
  let next = do
        seen <- MM.liftIO (readIORef reused)
        if seen
          then reindexAnnoS r
          else MM.liftIO (writeIORef reused True) >> return r
  onFreeRef v (const next) target

-- | A lambda, possibly reached through the names and labels around it.
isKnownLambda :: AnnoS g One c -> Bool
isKnownLambda (AnnoS _ _ (LamS _ _)) = True
isKnownLambda (AnnoS _ _ (VarS _ (One x))) = isKnownLambda x
isKnownLambda (AnnoS _ _ (LabelS _ x)) = isKnownLambda x
isKnownLambda _ = False

-- | Rebind @v@ from lambda-form to let-form: rewrite each free reference to
-- @LetBndS v@, keeping its index and type. Used by the 'reduce' share
-- branch when it turns @(\\v -> e2) e1@ into @let v = e1 in e2@: @v@ was a
-- lambda parameter, but a let variable is lowered through 'express''s
-- 'LetBndS' clause.
rebindBndToLet ::
  EVar ->
  AnnoS (Indexed Type) One a ->
  MorlocMonad (AnnoS (Indexed Type) One a)
rebindBndToLet v = onFreeRef v (\(AnnoS g c _) -> return (AnnoS g c (LetBndS v)))

-- | Assign fresh indices to every node of an 'AnnoS' subtree, preserving each
-- node's type annotation. Uses 'newIndex', which copies ALL index-keyed state
-- (source map, manifold config/label, name, signatures, ...) from the old
-- index to the fresh one -- so an inserted copy keeps its log label, cache
-- config, and diagnostics, not just its srcloc. Used by 'substituteAnnoS' so
-- each inserted copy of a definition/lambda gets distinct manifold ids while
-- retaining its per-manifold metadata.
reindexAnnoS :: AnnoS (Indexed Type) One a -> MorlocMonad (AnnoS (Indexed Type) One a)
reindexAnnoS (AnnoS (Idx i t) c e) = do
  i' <- newIndex i
  e' <- mapExprSM reindexAnnoS e
  return (AnnoS (Idx i' t) c e')

-- A literal that costs nothing to write at each use, so binding it once to
-- share it saves nothing; a string or a container is built at each use.
isScalarLiteral :: AnnoS e f c -> Bool
isScalarLiteral (AnnoS _ _ e) = case e of
  IntS _ _ -> True
  RealS _ _ -> True
  LogS _ -> True
  NullS -> True
  UniS -> True
  _ -> False
