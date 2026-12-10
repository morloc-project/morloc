{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Forms
Description : The forms of a segment and how each takes and returns values

A native manifold with a second form (OWN-7) is lowered twice: once in its
by-reference form, and once in a form that takes the parameters it may keep
by value. 'segmentForms' gives each form of a segment with the pool plan it
is prepared under; 'formModes' decides, for one form of one manifold, how it
takes each parameter and returns its result, and 'annotateModes' writes that
decision into every native manifold of a form's segment. The C++ and Rust
members print the decision a node carries.
-}
module Morloc.CodeGenerator.Forms
  ( FormCaps (..)
  , SegmentForms (..)
  , segmentForms
  , emittedForms
  , formModes
  , formResult
  , twinPositions
  , callForm
  , callArgOwn
  , demoteRefCalls
  , callTakes
  , byValuePlan
  , annotateModes
  , withContextTransfers
  , modesOf
  , paramModesOf
  , resultModeOf
  , ownedParams
  , lentCallFaults
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack (HasCallStack, callStack)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), argBaseRead, nativeManifoldsUnder, rnodeChildren)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (LentResult (..), PoolPlan (..))
import Morloc.Data.Doc (pretty, render, (<+>))
import Morloc.Data.Zip (indexed, zipSame)
import Morloc.Monad (compilerBugMsg)

-- | What a member may take by value: a parameter of a type worth moving
-- (C++: not a scalar, not a function value), and whether the by-value form
-- returns its result as the by-reference form does (C++) or owned (Rust),
-- and whether a manifold that is not fully applied has a by-value form
-- (C++).
data FormCaps = FormCaps
  { fcMoves :: TypeM -> Bool
  , fcByValueLends :: Bool
  , fcPartialTwins :: Bool
  }

-- | The forms of a segment: the by-reference form, and the by-value form of
-- each manifold that has one, each prepared under its own plan.
data SegmentForms a = SegmentForms
  { sfRef :: a
  , sfByValue :: Map.Map Int a
  }

-- | The forms of a segment, each prepared by @prepare@ given its plan and
-- the manifold whose by-value form it is.
segmentForms :: FormCaps -> PoolPlan -> SerialManifold -> (PoolPlan -> Maybe Int -> a) -> SegmentForms a
segmentForms caps pp m0 prepare =
  SegmentForms
    { sfRef = prepare pp Nothing
    , sfByValue =
        Map.fromList
          [ (m, prepare (byValuePlan caps pp m args) (Just m))
          | NativeManifoldM m _ _ form _ <- nativeManifoldsUnder (RSM m0)
          , fcPartialTwins caps || isFull form
          , let args = typeMofForm form
          , not (null (twinPositions caps pp m args))
          ]
    }

isFull :: ManifoldForm a b -> Bool
isFull form = case form of
  ManifoldFull _ -> True
  _ -> False

-- | The forms of a segment its pool emits, given the manifolds an earlier
-- segment already defined: the by-reference form, then each by-value form
-- of a manifold not yet defined.
emittedForms :: Set.Set Int -> SegmentForms a -> [a]
emittedForms done sf = sfRef sf : [f | (m, f) <- Map.toList (sfByValue sf), Set.notMember m done]

-- | The positions of manifold @m@'s parameters its by-value form takes
-- (OWN-7): those of its second form worth moving.
twinPositions :: FormCaps -> PoolPlan -> Int -> [Arg TypeM] -> [Int]
twinPositions caps pp m args =
  [j | (j, Arg _ t) <- indexed args, Set.member j two, fcMoves caps t]
  where
    two = Map.findWithDefault Set.empty m (ppTwoForm pp)

-- | The plan of manifold @m@'s by-value form: the plan with the parameters
-- that form takes added to those @m@ takes by value.
byValuePlan :: FormCaps -> PoolPlan -> Int -> [Arg TypeM] -> PoolPlan
byValuePlan caps pp m args =
  pp {ppByValue = Map.insertWith Set.union m (Set.fromList (twinPositions caps pp m args)) (ppByValue pp)}

-- | How form @tag@ of manifold @m@ takes each of its parameters and returns
-- its result (OWN-7, OWN-8).
formModes :: FormCaps -> PoolPlan -> FormTag -> Int -> [Arg TypeM] -> Modes
formModes caps pp tag m args = Modes tag (map param (indexed args)) result []
  where
    taken = case tag of
      FormByValue -> Set.fromList (twinPositions caps pp m args)
      FormRef -> Set.empty
    byValue = Map.findWithDefault Set.empty m (ppByValue pp)
    always = Map.findWithDefault Set.empty m (ppKeptAlways pp)
    param :: (Int, Arg TypeM) -> ParamMode
    param (j, Arg _ t)
      | Set.member j taken = if Set.member j always then ParamTakeKept else ParamTake
      | Set.member j byValue, fcMoves caps t = ParamCopy
      | otherwise = ParamBorrow
    result = formResult caps pp tag m

-- | How form @tag@ of manifold @m@ returns its result (OWN-8).
formResult :: FormCaps -> PoolPlan -> FormTag -> Int -> ResultMode
formResult caps pp tag m = case Map.lookup m (ppLent pp) of
  Just lr | tag == FormRef || fcByValueLends caps -> ResultLent (map fst (lrParams lr))
  _ -> ResultOwned

-- | A form's segment with every native manifold's modes set: manifold
-- @twin@ in its by-value form, every other in its by-reference form.
annotateModes :: FormCaps -> PoolPlan -> Maybe Int -> SerialManifold -> SerialManifold
annotateModes caps pp twin = mmap (defaultValue {mapNativeManifold = onNM})
  where
    onNM (NativeManifoldM m l _ form e) =
      let tag = if Just m == twin then FormByValue else FormRef
          unset = [TUnset | _ <- typeMofRs (manifoldContext form)]
       in NativeManifoldM m l (withContextTransfers unset (formModes caps pp tag m (typeMofForm form))) form e

-- | Modes with the decisions at the context arguments replaced.
withContextTransfers :: [Transfer] -> Modes -> Modes
withContextTransfers os (Modes tag ps r _) = Modes tag ps r os
withContextTransfers _ ModesUnset = ModesUnset

-- | The modes of a native manifold of a C++ or Rust pool, which every such
-- manifold has once its form is annotated.
modesOf :: (HasCallStack) => Text -> Int -> Modes -> (FormTag, [ParamMode], ResultMode)
modesOf _ _ (Modes tag ps r _) = (tag, ps, r)
modesOf lang m ModesUnset =
  error (T.unpack (render (compilerBugMsg callStack (pretty lang <+> "manifold m" <> pretty m <+> "has no modes" <> "; unreachable after validateBound"))))

-- | 'modesOf''s parameter modes.
paramModesOf :: (HasCallStack) => Text -> Int -> Modes -> [ParamMode]
paramModesOf lang m md = let (_, ps, _) = modesOf lang m md in ps

-- | 'modesOf''s result mode.
resultModeOf :: (HasCallStack) => Text -> Int -> Modes -> ResultMode
resultModeOf lang m md = let (_, _, r) = modesOf lang m md in r

-- | The form a call of a manifold with by-value positions @ps@ uses, given
-- each argument's ownership in order (OWN-7): by value iff every position
-- in @ps@ is owned; Nothing where an unknown argument could decide it.
callForm :: Set.Set Int -> [ArgOwn] -> Maybe CallForm
callForm ps args
  | Set.null ps || length at < Set.size ps || ANotOwned `elem` at = Just CallRef
  | AUnknown `elem` at = Nothing
  | otherwise = Just CallByValue
  where
    at = [a | (j, a) <- indexed args, Set.member j ps]

-- | How a call hands over an argument, given how it hands over a read of
-- a local of a type with a transfer: a call result is owned, and a part of
-- a value ('AUnknown') is decided only when it is lowered.
callArgOwn :: (TypeM -> Transfer -> ArgOwn) -> CallArg -> ArgOwn
callArgOwn readOwn a = case a of
  CallContext t o -> readOwn t o
  CallExpr (NativeArgManifold _) -> AOwned
  CallExpr (NativeArgExpr e) -> expr e
  where
    expr e = case e of
      _ | Just (t, o, _) <- argBaseRead e -> readOwn (Native t) o
      NativeLetBN {} -> ANotOwned
      CoerceN {} -> ANotOwned
      ReturnN _ -> ANotOwned
      SerialLetN {} -> ANotOwned
      PatN _ (PatGet _ [] _) -> AUnknown
      IntrinsicN _ IntrCtorField _ (_ : _) -> AUnknown
      IntrinsicN _ IntrListElem _ (_ : _) -> AUnknown
      _ -> AOwned

-- | The argument positions a call of manifold @m@ with these arguments
-- takes by value (OWN-7): those every form takes, and those only the
-- by-value form takes when the call uses it.
callTakes :: PoolPlan -> (CallArg -> ArgOwn) -> Int -> [NativeArg] -> Set.Set Int
callTakes pp own m args
  | callForm twin (map (own . CallExpr) args) == Just CallByValue = always <> twin
  | otherwise = always
  where
    always = Map.findWithDefault Set.empty m (ppByValue pp)
    twin = Map.findWithDefault Set.empty m (ppTwoForm pp)

-- | Set 'TKeep' at each moved base read ('argBaseRead') of a call whose
-- form is 'CallRef', at the positions in the manifold's @ppTwoForm@ (OWN-7).
-- The call a let lent from a call binds is always 'CallRef' (OWN-8): only
-- that form lends its result in every member.
demoteRefCalls :: PoolPlan -> (CallArg -> ArgOwn) -> SerialManifold -> SerialManifold
demoteRefCalls pp own = mmap (defaultValue {mapNativeManifold = onNM, mapNativeExpr = onNE, mapSerialExpr = onSE})
  where
    twin m = Map.findWithDefault Set.empty m (ppTwoForm pp)
    byRef m args = callForm (twin m) (map own args) == Just CallRef
    keep ps j o = if Set.member j ps && o == TMove then TKeep else o
    onNM nm@(NativeManifoldM _ _ _ (ManifoldFull rs) _)
      | Modes _ _ _ ts <- modesOfNM nm
      , length ts == length (typeMofRs rs)
      , byRef (idOfNM nm) [CallContext t o | (Arg _ t, o) <- zipSame (typeMofRs rs) ts] =
          forceNM nm
    onNM nm = nm
    forceNM (NativeManifoldM m l (Modes tag ps r ts) form@(ManifoldFull _) e) =
      NativeManifoldM m l (Modes tag ps r [keep (twin m) j o | (j, o) <- indexed ts]) form e
    forceNM nm = nm
    modesOfNM (NativeManifoldM _ _ md _ _) = md
    idOfNM (NativeManifoldM m _ _ _ _) = m
    forceCall e = case e of
      AppExeN t exe@(RecCallP m _) xs -> AppExeN t exe [arg (twin m) j x | (j, x) <- indexed xs]
      ManN nm -> ManN (forceNM nm)
      _ -> e
    lentCall bd = case bd of
      Bind (LetLent LentCall _) -> True
      _ -> False
    onNE e = case e of
      AppExeN _ (RecCallP m _) xs
        | byRef m (map CallExpr xs) -> forceCall e
      NativeLetBN i bd rhs b
        | lentCall bd -> NativeLetBN i bd (forceCall rhs) b
      LoopNS t sl starts body -> LoopNS t sl starts (onLoop body)
      _ -> e
    onSE e = case e of
      NativeLetBS i bd rhs b
        | lentCall bd -> NativeLetBS i bd (forceCall rhs) b
      LoopS t ids body -> LoopS t ids (onLoop body)
      _ -> e
    onLoop body = case body of
      LoopIf c a b -> LoopIf c (onLoop a) (onLoop b)
      LoopNLetB i bd rhs b -> LoopNLetB i bd (if lentCall bd then forceCall rhs else rhs) (onLoop b)
      LoopSLet i x b -> LoopSLet i x (onLoop b)
      _ -> body
    arg ps j x = case x of
      NativeArgExpr e | Just (_, o, set) <- argBaseRead e -> NativeArgExpr (set (keep ps j o))
      _ -> x

-- | Each let lent from a call (OWN-8) whose call does not take the
-- by-reference form, located.
lentCallFaults :: Text -> PoolPlan -> (CallArg -> ArgOwn) -> SerialManifold -> [Text]
lentCallFaults lang pp own sm = concatMap here (universe (RSM sm))
  where
    universe n = n : concatMap universe (rnodeChildren n)
    here n = case n of
      RN (NativeLetBN i bd rhs _) -> check i bd rhs
      RS (NativeLetBS i bd rhs _) -> check i bd rhs
      RLN (LoopNLetB i bd rhs _) -> check i bd rhs
      RLS (LoopNLetB i bd rhs _) -> check i bd rhs
      _ -> []
    check i bd rhs = case bd of
      Bind (LetLent LentCall _)
        | Just (m, args) <- callOf rhs
        , callForm (twin m) (map own args) /= Just CallRef ->
            [lang <> ": let n" <> T.pack (show i) <> " is lent from a call of m" <> T.pack (show m) <> " that does not take the by-reference form (OWN-8)"]
      _ -> []
    twin m = Map.findWithDefault Set.empty m (ppTwoForm pp)
    callOf rhs = case rhs of
      AppExeN _ (RecCallP m _) xs -> Just (m, map CallExpr xs)
      ManN (NativeManifoldM m _ (Modes _ _ _ ts) (ManifoldFull rs) _)
        | length ts == length (typeMofRs rs) -> Just (m, [CallContext t o | (Arg _ t, o) <- zipSame (typeMofRs rs) ts])
      _ -> Nothing

-- | The parameters each native manifold of a segment takes as its own
-- value (any 'ParamMode' but 'ParamBorrow'), as its modes say, less the
-- carried slots of the loops in its own body.
ownedParams :: SerialManifold -> Map.Map Int (Set.Set Int)
ownedParams sm =
  Map.fromListWith
    Set.intersection
    [ (m, Set.fromList [i | (Arg i _, pm) <- zipSame (typeMofForm form) ps, pm /= ParamBorrow] `Set.difference` slots (RN e))
    | NativeManifoldM m _ (Modes _ ps _ _) form e <- nativeManifoldsUnder (RSM sm)
    , length ps == length (typeMofForm form)
    ]
  where
    slots n = here n <> Set.unions [slots c | c <- rnodeChildren n, not (manifold c)]
    here n = case n of
      RN (LoopNS _ _ starts _) -> Set.fromList (map fst starts)
      RS (LoopS _ ids _) -> Set.fromList ids
      _ -> Set.empty
    manifold c = case c of
      RNM _ -> True
      RSM _ -> True
      _ -> False
