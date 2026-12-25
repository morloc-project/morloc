{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Suspend
Description : Make the body of a function that returns a suspension part of it
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A term whose declared result is a suspension, and a lambda that returns one,
computes nothing when it is
applied: its whole body is part of the suspension it returns, so a failure in
the body is raised where the suspension is run (EFF-14). Here the body @b@ of
each implementation is written @do !b@, before any pass moves or inlines it.
The arguments of an application are still evaluated at the application
(EVAL-1).
-}
module Morloc.Frontend.Suspend
  ( suspendBodies
  ) where

import qualified Data.Map as Map
import Morloc.CodeGenerator.Value (etaParts, isValue)
import Morloc.Data.Zip (zipSame)
import Morloc.Frontend.Namespace
import qualified Data.Text as T
import qualified Morloc.Monad as MM

type Node = AnnoS (Indexed Type) Many Int

-- | Suspend the bodies of every term in a tree.
suspendBodies :: Node -> MorlocMonad Node
suspendBodies root = do
  GMap idmap sigmap <- MM.gets stateSignatures
  classVars <- MM.gets (ieMethods . stateInstances)
  let -- the number of arguments a term takes before the suspension its
      -- signature says it returns
      declared ci t = case Map.lookup ci idmap >>= (`Map.lookup` sigmap) of
        Just (Monomorphic tt) | Just et <- termGeneral tt -> suspends (etype et)
        Just (Polymorphic _ v et)
          | Just n <- suspends (etype et) -> Just n
          -- a method's instance decides what a variable of its class is
          | VarU r <- result (etype et), r `elem` maybe [] snd (Map.lookup v classVars) -> suspendsAt t
          | otherwise -> Nothing
        _ -> suspendsAt t
      go x@(AnnoS g@(Idx _ t) ci e) = case e of
        VarS v alts -> do
          alts' <- traverse term alts
          AnnoS g ci . VarS v <$> maybe return (traverse . implementation) (declared ci t) alts'
        -- a lambda is declared by its own type; one the typechecker wrote for
        -- a partial application is that application, whose arguments are
        -- evaluated where it is written (APP-3)
        LamS vs _ | Nothing <- etaParts x, Just n <- suspendsAt t -> do
          x' <- AnnoS g ci <$> mapExprSM go e
          if n >= length vs then implementation n x' else return x'
        _ -> AnnoS g ci <$> mapExprSM go e
      -- the parameters of a term, whose signature says what it returns
      term (AnnoS g ci e) = case e of
        LamS vs b -> AnnoS g ci . LamS vs <$> term b
        LetS v a b -> AnnoS g ci <$> (LetS v <$> go a <*> term b)
        _ -> go (AnnoS g ci e)
  go root
  where
    suspends t = case t of
      ForallU _ x -> suspends x
      FunU ts r -> (length ts +) <$> suspends r
      EffectU _ _ -> Just 0
      _ -> Nothing
    result t = case t of
      ForallU _ x -> result x
      FunU _ r -> result r
      _ -> t
    suspendsAt t = case t of
      FunT ts r -> (length ts +) <$> suspendsAt r
      EffectT _ _ -> Just 0
      _ -> Nothing

-- | An implementation that takes @n@ arguments and returns a suspension, as one
-- lambda of all @n@ over a do-block. Work written between two parameters is
-- moved into the block, so applying the function to any number of arguments
-- does none of it. A sourced function runs when its suspension does, and stays
-- as it is.
implementation :: Int -> Node -> MorlocMonad Node
implementation 0 x = suspended x
implementation _ x@(AnnoS _ _ (ExeS _)) = return x
implementation n x@(AnnoS g ci _) = do
  gathered <- parameters n x
  case gathered of
    Just (vs, body) -> AnnoS g ci . LamS vs <$> suspended body
    Nothing -> return x

-- | The @n@ parameters of a function and its body, which holds the lets the
-- function was written with between them. A function named, built or chosen by a
-- computation is applied to parameters made for it.
parameters :: Int -> Node -> MorlocMonad (Maybe ([EVar], Node))
parameters 0 x = return (Just ([], x))
parameters n x@(AnnoS (Idx gi t) ci e) = case e of
  LamS vs b
    | length vs <= n -> fmap (\(ws, b') -> (vs <> ws, b')) <$> parameters (n - length vs) b
    | otherwise -> return Nothing
  LetS v a b -> parameters n b >>= traverse (\(vs, b') -> (,) vs <$> node (nodeType b') (LetS v a b'))
  _ | FunT ts r <- t, length ts <= n -> do
        vs <- mapM (\_ -> (\k -> EV ("full`" <> T.pack (show k))) <$> MM.getCounter) ts
        refs <- mapM (\(v, ty) -> node ty (BndS v)) (zipSame vs ts)
        applied <- node r (AppS x refs)
        fmap (\(ws, b) -> (vs <> ws, b)) <$> parameters (n - length ts) applied
    | otherwise -> return Nothing
  where
    node ty y = (\i c -> AnnoS (Idx i ty) c y) <$> plainIndex gi <*> plainIndex ci
    nodeType (AnnoS (Idx _ ty) _ _) = ty

-- | A computation of a suspension as the suspension that does it when run.
suspended :: Node -> MorlocMonad Node
suspended x
  | isValue x = return x
  | otherwise = block x

block :: Node -> MorlocMonad Node
block x@(AnnoS (Idx gi t) ci e) = case (t, e) of
  (_, DoBlockS _) -> return x
  (EffectT _ r, _) -> do
    gi' <- plainIndex gi
    ci' <- plainIndex ci
    AnnoS (Idx gi t) ci . DoBlockS <$> run (Idx gi' r) ci' x
  _ -> return x

-- | Run a computation of a suspension: in each arm of a conditional and in
-- the body of a let, so that the suspension a branch makes is run there.
run :: Indexed Type -> Int -> Node -> MorlocMonad Node
run g ci (AnnoS (Idx gi t) xi e) = case e of
  DoBlockS b -> return b
  LetS v a b -> AnnoS g ci . LetS v a <$> inner b
  IfS c a b -> AnnoS g ci <$> (IfS c <$> inner a <*> inner b)
  _ -> do
    gi' <- plainIndex gi
    xi' <- plainIndex xi
    return (AnnoS g ci (EvalS (AnnoS (Idx gi' t) xi' e)))
  where
    inner y@(AnnoS (Idx i ty) c _) = case ty of
      EffectT _ r -> do
        i' <- plainIndex i
        c' <- plainIndex c
        run (Idx i' r) c' y
      _ -> MM.throwCompilerBug "a branch of a suspension is not a suspension"

-- | A fresh index carrying @parent@'s state, never an export.
plainIndex :: Int -> MorlocMonad Int
plainIndex parent = do
  i <- newIndex parent
  MM.modify' (\s -> s {stateExports = filter (/= i) (stateExports s)})
  return i
