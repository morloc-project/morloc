{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Projection
Description : The one view of a projection of a variable

A projection reads a part of a value in place: a getter, a field of a
constructor's arm, or an element of a list, applied to a variable or to
another projection. The planner, the marking and the checker read the
three node shapes through 'outerStep'.
-}
module Morloc.CodeGenerator.Projection
  ( Step (..)
  , StepKind (..)
  , RootKind (..)
  , Projection (..)
  , outerStep
  , projectionSteps
  , projection
  , stepGetPath
  , stepHasNoBounds
  , isPlaceStep
  , isCtorStep
  , ctorFieldOf
  ) where

import qualified Data.Text as T
import Data.Text (Text)
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc (pretty, render, (<+>))
import Morloc.Monad (compilerBugMsg)

-- | What one step of a projection reads.
data StepKind
  = StepGet Selector [NativeArg]
  -- ^ a getter: its selector and its bracket bounds
  | StepCtor Text Integer
  -- ^ a field of a constructor's arm: the arm and the field
  | StepElem Integer
  -- ^ an element of a list
  deriving (Show)

-- | A step, with the expression that takes it.
data Step = Step
  { stepKind :: StepKind
  , stepNode :: NativeExpr
  }
  deriving (Show)

data RootKind = RootLet | RootBound
  deriving (Show, Eq)

-- | A variable and the steps read out of it, from the variable outward.
data Projection = Projection
  { projRoot :: Int
  , projRootKind :: RootKind
  , projSteps :: [Step]
  }
  deriving (Show)

-- | The step an expression takes, and the expression it takes it from. A
-- constructor field or list element whose arguments are not the ones it
-- takes is a compiler bug.
outerStep :: HasCallStack => NativeExpr -> Maybe (Step, NativeExpr)
outerStep e = case e of
  IntrinsicN _ IntrCtorField _ args -> case args of
    [s, StrN _ n, IntN _ k] -> Just (Step (StepCtor n k) e, s)
    _ -> malformed "IntrCtorField" args
  IntrinsicN _ IntrListElem _ args -> case args of
    [s, IntN _ k] -> Just (Step (StepElem k) e, s)
    _ -> malformed "IntrListElem" args
  PatN _ (PatGet sel bounds (NativeArgExpr s)) -> Just (Step (StepGet sel bounds) e, s)
  _ -> Nothing
  where
    malformed name args =
      error . T.unpack . render $
        compilerBugMsg callStack (pretty (name :: Text) <+> "with arguments of an impossible shape:" <+> pretty (show args))

-- | The expression the steps of an expression read from, past every step,
-- and the steps from that expression outward. An expression that is not a
-- projection is its own base, with no steps.
projectionSteps :: HasCallStack => NativeExpr -> (NativeExpr, [Step])
projectionSteps = go []
  where
    go acc e = case outerStep e of
      Just (st, s) -> go (st : acc) s
      Nothing -> (e, acc)

-- | The projection an expression is, when its base is a variable. A
-- variable is a projection with no steps.
projection :: HasCallStack => NativeExpr -> Maybe Projection
projection e = case projectionSteps e of
  (LetVarON _ j _ _, steps) -> Just (Projection j RootLet steps)
  (BndVarON _ j _ _, steps) -> Just (Projection j RootBound steps)
  _ -> Nothing

-- | The one path a getter with no bracket reads.
stepGetPath :: Step -> Maybe [Either Int Text]
stepGetPath st = case stepKind st of
  StepGet sel []
    | not (selectorHasBracket sel)
    , [k] <- ungroup sel ->
        Just k
  _ -> Nothing

-- | A step with no bracket bounds.
stepHasNoBounds :: Step -> Bool
stepHasNoBounds st = case stepKind st of
  StepGet _ bounds -> null bounds
  _ -> True

-- | A constructor field, a list element, or a getter of one path with no
-- bracket.
isPlaceStep :: Step -> Bool
isPlaceStep st = case stepKind st of
  StepGet {} -> isJust (stepGetPath st)
  _ -> True

isCtorStep :: Step -> Bool
isCtorStep st = case stepKind st of
  StepCtor {} -> True
  _ -> False

-- | The field a constructor-field step reads.
ctorFieldOf :: Step -> Maybe Integer
ctorFieldOf st = case stepKind st of
  StepCtor _ k -> Just k
  _ -> Nothing
