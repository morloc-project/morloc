{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Constant
Description : Replace intrinsics whose value is fixed at compile time with literals
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

INTR-4: @schema, @typeof, @version and @compiled are string constants, and
the argument of @schema and @typeof is never evaluated. They become literals
before bindings are placed, so a binding used only as such an argument has
no use left; a pure `let` whose every use was such an argument is dropped.
@lang is a constant of the pool its value is used in: a `let` bound to it is
substituted into each use, and each use is replaced where code is placed.
-}
module Morloc.CodeGenerator.Constant
  ( foldConstants
  , compiledStamp
  ) where

import Control.Monad.State (gets)
import Control.Monad.State.Strict (StateT, modify', runStateT)
import Control.Monad.Trans.Class (lift)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Serial (generalSchemaText)
import Morloc.Frontend.Share (sequencing)
import qualified Morloc.Monad as MM
import qualified Morloc.Version as V

type Node = AnnoS (Indexed Type) Many Int

-- | What a folded subtree says about its let-bound names: their uses before
-- and after folding, and whether evaluating it performs an effect.
data Info = Info
  { usesBefore :: Map.Map EVar Int
  , usesAfter :: Map.Map EVar Int
  , isPure :: Bool
  }

foldConstants :: Node -> MorlocMonad Node
foldConstants = fmap fst . go Set.empty

-- The set holds the names bound to @lang in scope.
go :: Set.Set EVar -> Node -> MorlocMonad (Node, Info)
go langVars n@(AnnoS g@(Idx i _) c e) = case e of
  IntrinsicS IntrSchema [x@(AnnoS (Idx _ t) _ _)] -> erased x . StrS <$> generalSchemaText i t
  IntrinsicS IntrTypeof [x@(AnnoS (Idx _ t) _ _)] -> return $ erased x (StrS (typeofText t))
  IntrinsicS IntrVersion [] -> return $ erased n (StrS (T.pack V.versionStr))
  IntrinsicS IntrCompiled [] -> erased n . StrS <$> compiledStamp
  LetBndS v
    | Set.member v langVars -> return (AnnoS g c (IntrinsicS IntrLang []), Info (one v) Map.empty True)
    | otherwise -> return (n, Info (one v) (one v) True)
  LetS v rhs body -> do
    (rhs', ri) <- go langVars rhs
    let langVars' = if isLang rhs' then Set.insert v langVars else Set.delete v langVars
    (body', bi) <- go langVars' body
    let count = Map.findWithDefault 0 v
        before = Map.unionWith (+) (usesBefore ri) (Map.delete v (usesBefore bi))
        bodyAfter = Map.delete v (usesAfter bi)
    return $
      if count (usesBefore bi) > 0 && count (usesAfter bi) == 0 && isPure ri && not (sequencing v)
        then (body', Info before bodyAfter (isPure bi))
        else (AnnoS g c (LetS v rhs' body'), Info before (Map.unionWith (+) (usesAfter ri) bodyAfter) (isPure ri && isPure bi))
  _ -> do
    (e', infos) <- runStateT (mapExprSM visit e) []
    case e' of
      -- a named value that is @lang is @lang written at this use
      VarS _ (Many _ alts@(_ : _)) | all (isLang . snd) alts ->
        return (AnnoS g c (IntrinsicS IntrLang []), Info Map.empty Map.empty True)
      _ -> folded e' infos
  where
    folded e' infos = do
      let pureHere = case e of
            EvalS _ -> False
            LamS _ _ -> True
            DoBlockS _ -> True
            _ -> all isPure infos
      return
        ( AnnoS g c e'
        , Info (Map.unionsWith (+) (map usesBefore infos)) (Map.unionsWith (+) (map usesAfter infos)) pureHere
        )
    visit :: Node -> StateT [Info] MorlocM Node
    visit x = do
      (x', info) <- lift (go langVars x)
      modify' (info :)
      return x'
    -- the literal replacing an intrinsic whose argument is never evaluated
    erased x lit = (AnnoS g c lit, Info (uses x) Map.empty True)
    one v = Map.singleton v 1
    isLang (AnnoS _ _ (IntrinsicS IntrLang [])) = True
    isLang _ = False

-- | The free uses of let-bound names in a subtree that is not folded.
uses :: Node -> Map.Map EVar Int
uses (AnnoS _ _ e) = case e of
  LetBndS v -> Map.singleton v 1
  LetS v rhs body -> Map.unionWith (+) (uses rhs) (Map.delete v (uses body))
  _ -> Map.unionsWith (+) (foldExprS (\x -> [uses x]) e)

-- | The value of @compiled: when compilation started (INTR-5).
compiledStamp :: MorlocMonad Text
compiledStamp = gets stateCompiledAt >>= \case
  Just s -> return s
  Nothing -> MM.throwCompilerBug "@compiled has no start time; the compiler state was not initialized by runMorlocMonad"
