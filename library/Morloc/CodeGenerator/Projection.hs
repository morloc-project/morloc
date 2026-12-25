{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Morloc.CodeGenerator.Projection
Description : The one view of a projection of a variable

A projection reads a part of a value in place: a getter, a field of a
constructor's arm, or an element of a list, applied to a variable or to
another projection. The planner, the marking and the checker read the
three node shapes through 'outerStep', and ask three questions of an
expression: which variable it reads ('readRootOf', for liveness), which
variables it may refer into ('aliasRootOf', 'aliasRootsOf'), and which
exact part of a variable it is ('placeOf'), from which follow the parts a
let may take ('takeShapeOf').
-}
module Morloc.CodeGenerator.Projection
  ( Step (..)
  , StepKind (..)
  , RootKind (..)
  , outerStep
  , projectionSteps
  , stepGetPath
  , stepHasNoBounds
  , PStep (..)
  , placeStep
  , PKey (..)
  , pathKeys
  , pathsOverlap
  , Place (..)
  , placeOf
  , TakeShape (..)
  , takeShapeOf
  , rootCtorField
  , readRootOf
  , aliasRootOf
  , aliasRootsOf
  , aliasRootPastLets
  ) where

import qualified Data.Text as T
import Data.Text (Text)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.Set as Set
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax (pattern NativeLetN, pattern LetVarN, pattern BndVarN, pattern IfN)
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

-- | One step of a place.
data PStep
  = PField [Either Int Text]
  -- ^ one field of a tuple or record, by its path
  | PCtor Text Integer
  -- ^ a field of a constructor's arm: the arm and the field
  | PElem Integer
  -- ^ a list element at a constant index
  deriving (Show, Eq)

-- | The place step a step is: a constructor field, a list element, or a
-- getter of one path with no bracket.
placeStep :: Step -> Maybe PStep
placeStep st = case stepKind st of
  StepCtor n i -> Just (PCtor n i)
  StepElem i -> Just (PElem i)
  StepGet {} -> PField <$> stepGetPath st

-- | One key of a path: a field of a tuple or record, a field of a
-- constructor's arm, or a list element.
data PKey
  = KField (Either Int Text)
  | KCtor Text Integer
  | KElem Integer
  deriving (Show, Eq, Ord)

-- | The keys a path reads, one per field, so that a getter of a field of a
-- field and two getters in turn have the same keys.
pathKeys :: [PStep] -> [PKey]
pathKeys = concatMap keys
  where
    keys st = case st of
      PField ks -> map KField ks
      PCtor n i -> [KCtor n i]
      PElem i -> [KElem i]

-- | Whether two paths from one root may reach a common part: the keys of
-- one are a prefix of the keys of the other.
pathsOverlap :: [PStep] -> [PStep] -> Bool
pathsOverlap a b = ka `isPrefixOf` kb || kb `isPrefixOf` ka
  where
    ka = pathKeys a
    kb = pathKeys b

-- | An exact part of a variable: the variable, its kind and type, and the
-- steps from it outward, each with the expression that takes it.
data Place = Place
  { plRoot :: Int
  , plRootKind :: RootKind
  , plRootType :: TypeF
  , plPath :: NonEmpty (PStep, NativeExpr)
  }

-- | The place an expression reads in place, when it is one: a variable
-- read through at least one step, every step a constructor field, a
-- list element, or a getter of one path with no bracket. A getter of more
-- than one path builds a new value, and a slice is never a place.
placeOf :: HasCallStack => NativeExpr -> Maybe Place
placeOf e = case projectionSteps e of
  (LetVarON t j _ _, steps) -> build j RootLet t steps
  (BndVarON t j _ _, steps) -> build j RootBound t steps
  _ -> Nothing
  where
    build j k t steps = Place j k t <$> (nonEmpty =<< traverse (\st -> (\p -> (p, stepNode st)) <$> placeStep st) steps)

-- | The parts a let may take out of its subject (OWN-5).
data TakeShape
  = TakeField [Either Int Text]
  -- ^ one field of a tuple or record, or the whole value of a held variable
  | TakeCtor RootKind Text Integer
  -- ^ a field of an arm of the variable, and the variable's kind
  | TakeElem Integer
  -- ^ an element of a list
  | TakeElemCtor Integer Text Integer
  -- ^ a field of an arm of an element of a list
  deriving (Show, Eq)

takeShapeOf :: Place -> Maybe TakeShape
takeShapeOf p = case plPath p of
  (PField k, _) :| [] -> Just (TakeField k)
  (PCtor n f, _) :| [] -> Just (TakeCtor (plRootKind p) n f)
  (PElem i, _) :| [] -> Just (TakeElem i)
  (PElem i, _) :| [(PCtor n f, _)] -> Just (TakeElemCtor i n f)
  _ -> Nothing

-- | The field of its root's arm a place of constructor fields reads,
-- however deep.
rootCtorField :: Place -> Maybe Integer
rootCtorField p = case plPath p of
  (PCtor _ f, _) :| rest | all (isCtor . fst) rest -> Just f
  _ -> Nothing
  where
    isCtor PCtor {} = True
    isCtor _ = False

-- | The variable an expression reads, through any step and any coercion:
-- a read of the variable for liveness.
readRootOf :: HasCallStack => NativeExpr -> Maybe Int
readRootOf e = case e of
  LetVarN _ j _ -> Just j
  BndVarN _ j _ -> Just j
  _ | Just (_, x) <- outerStep e -> readRootOf x
  CoerceN _ _ x -> readRootOf x
  _ -> Nothing

-- | The variable an expression may refer into: through every step with no
-- bracket bounds, and through the lets it binds for itself to the variable
-- its value is, which may be one of those lets. A let bound to a part of
-- another value names that value in turn, so a closure over every let finds
-- each value an expression may refer into. Every place has its root here.
aliasRootOf :: HasCallStack => NativeExpr -> Maybe Int
aliasRootOf e = case e of
  NativeLetN _ _ b -> aliasRootOf b
  LetVarN _ j _ -> Just j
  BndVarN _ j _ -> Just j
  _ | Just (st, x) <- outerStep e, stepHasNoBounds st -> aliasRootOf x
  _ -> Nothing

-- | 'aliasRootOf' past the lets an expression binds for itself: a let
-- whose value is its own variable refers into what its right-hand side
-- refers into.
aliasRootPastLets :: HasCallStack => NativeExpr -> Maybe Int
aliasRootPastLets e = case e of
  NativeLetN i r b -> case aliasRootPastLets b of
    Just j | j == i -> aliasRootPastLets r
    x -> x
  LetVarN _ j _ -> Just j
  BndVarN _ j _ -> Just j
  _ | Just (st, x) <- outerStep e, stepHasNoBounds st -> aliasRootPastLets x
  _ -> Nothing

-- | The variables a value may be or refer into: 'aliasRootOf', also
-- through either arm of a conditional and a coercion.
aliasRootsOf :: HasCallStack => NativeExpr -> Set.Set Int
aliasRootsOf e = case e of
  _ | Just (st, x) <- outerStep e -> if stepHasNoBounds st then aliasRootsOf x else Set.empty
  LetVarN _ j _ -> Set.singleton j
  BndVarN _ j _ -> Set.singleton j
  NativeLetN _ _ b -> aliasRootsOf b
  IfN _ _ a b -> aliasRootsOf a <> aliasRootsOf b
  CoerceN _ _ x -> aliasRootsOf x
  _ -> Set.empty
