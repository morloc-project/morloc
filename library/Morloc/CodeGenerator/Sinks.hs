{- |
Module      : Morloc.CodeGenerator.Sinks
Description : What the position of each read does with the value it reads

A read of a native local hands its value to the expression around it. That
position is its sink: one that only reads the value, one that keeps it (the
value is stored, returned, carried or taken by value), one that gives it to
a callee that may take it, or one that captures it into a value built there.
A read may move only at a sink that is not 'SRead' (OWN-2, OWN-3, OWN-5,
OWN-7); 'mapReadsAt' hands each read of a manifold's own body its sink.
-}
module Morloc.CodeGenerator.Sinks
  ( Sink (..)
  , SinkCaps (..)
  , planSinkCaps
  , movesAt
  , callSink
  , appSink
  , contextSinks
  , mapReadsAt
  , mapReadsAtS
  ) where

import qualified Data.Set as Set
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Ownership (PoolPlan, byValueOf, twoFormOf)
import Morloc.CodeGenerator.Projection (outerStep)
import Morloc.Data.Zip (indexed)

-- | Where a read hands its value.
data Sink
  = SRead
  -- ^ only reads it: a test, a guard, an operand, an argument taken by
  -- reference
  | SKeep
  -- ^ keeps it: an element of a value built, a let's value, a returned or
  -- serialized value, a conditional's arm, a loop's start, next or final
  -- value, a setter's receiver and new values, the subject of a projection
  -- (OWN-5), and a parameter a native manifold takes by value (OWN-7)
  | SGive
  -- ^ gives it to a callee that may take it: a whole argument of a sourced
  -- call that is not an operator, or of a closure call (CPP-1, RUST-5), or
  -- the value @widen or @narrow converts
  | SCapture
  -- ^ captures it into a closure (OWN-3)
  deriving (Eq, Show)

-- | What a member's sinks depend on: the parameter positions form @tag@ of
-- native manifold @m@ takes by value, whether a closure of manifold @m@
-- holds its captures, and whether a sourced operator takes its operands by
-- value.
data SinkCaps = SinkCaps
  { scTakes :: Int -> FormTag -> Set.Set Int
  , scCaptureHolds :: Int -> Bool
  , scOperandGiven :: Source -> Bool
  }

-- | Sink caps whose by-value positions are a pool plan's: those every form
-- takes, and in the by-value form those of the second form too (OWN-7).
planSinkCaps :: PoolPlan -> (Int -> Bool) -> (Source -> Bool) -> SinkCaps
planSinkCaps pp = SinkCaps takes
  where
    takes m tag =
      byValueOf pp m
        <> (if tag == FormByValue then twoFormOf pp m else Set.empty)

-- | Whether a read may move at a sink.
movesAt :: Sink -> Bool
movesAt s = s /= SRead

-- | The sink of argument @j@ of a call of form @tag@ of native manifold @m@.
callSink :: SinkCaps -> Int -> FormTag -> Int -> Sink
callSink caps m tag j = if Set.member j (scTakes caps m tag) then SKeep else SRead

-- | The sinks of a native manifold's context arguments as it is built, in
-- the order of 'typeMofRs': a fully applied one's as a call of it that may
-- take its by-value form, a closure's as captures.
contextSinks :: SinkCaps -> NativeManifold -> [Sink]
contextSinks caps (NativeManifoldM m _ _ form _) = case form of
  ManifoldFull rs -> [callSink caps m FormByValue j | (j, _) <- indexed (typeMofRs rs)]
  ManifoldPart rs _ -> [if scCaptureHolds caps m then SCapture else SRead | _ <- typeMofRs rs]
  ManifoldPass _ -> []

-- | Rewrite each read of a native expression with @onRead@, given its sink,
-- and each native manifold built in it with @onBuild@, without entering
-- nested manifolds. The expression itself is at sink @s@.
mapReadsAt :: SinkCaps -> (Sink -> NativeExpr -> NativeExpr) -> (NativeManifold -> NativeManifold) -> Sink -> NativeExpr -> NativeExpr
mapReadsAt caps onRead onBuild = go
  where
    goS = mapReadsAtS caps onRead onBuild
    arg s a = case a of
      NativeArgExpr x -> NativeArgExpr (go s x)
      NativeArgManifold nm -> NativeArgManifold (onBuild nm)
    go s e = case e of
      LetVarON {} -> onRead s e
      BndVarON {} -> onRead s e
      ManN nm -> ManN (onBuild nm)
      AppExeN t exe args -> AppExeN t exe [arg (appSink caps exe j) a | (j, a) <- indexed args]
      _ | Just (_, _) <- outerStep e -> projectionAt e
      PatN t app -> PatN t $ case app of
        PatSet sel recv vals -> PatSet sel (arg SKeep recv) (fmap (arg SKeep) vals)
        _ -> fmap (arg SRead) app
      ReturnN x -> ReturnN (go SKeep x)
      SerialLetN i se b -> SerialLetN i (goS se) (go s b)
      NativeLetBN i bd r b -> NativeLetBN i bd (go SKeep r) (go s b)
      DeserializeN t a se -> DeserializeN t a (goS se)
      ListN v ps xs -> ListN v ps (map (go SKeep) xs)
      TupleN v xs -> TupleN v (map (go SKeep) xs)
      RecordN o v ps kvs -> RecordN o v ps [(k, go SKeep x) | (k, x) <- kvs]
      VariantN t n i xs -> VariantN t n i (map (go SKeep) xs)
      DoBlockN t x -> DoBlockN t (go SKeep x)
      DebugWrapN t m args x -> DebugWrapN t m args (go SKeep x)
      EvalN t x -> EvalN t (go SRead x)
      CoerceN c t x -> CoerceN c t (go SKeep x)
      IfNC t cm c a b -> IfNC t cm (go SRead c) (go SKeep a) (go SKeep b)
      IntrinsicN t IntrGatherPutNative sl [h, v] -> IntrinsicN t IntrGatherPutNative sl [go SRead h, go SKeep v]
      IntrinsicN t intr sl [x] | intr `elem` [IntrWiden, IntrNarrow] -> IntrinsicN t intr sl [go SGive x]
      IntrinsicN t intr sl xs -> IntrinsicN t intr sl (map (go SRead) xs)
      MapOptionalN t w src x -> MapOptionalN t w src (go SRead x)
      WireToNativeN t a intr w xs -> WireToNativeN t a intr w (map (go SRead) xs)
      NativeToWireN t a x -> NativeToWireN t a (go SKeep x)
      LoopNS t sl starts body -> LoopNS t sl [(i, go SKeep x) | (i, x) <- starts] (loopAt go goS (go SKeep) body)
      ExeN {} -> e
      LogN {} -> e
      RealN {} -> e
      IntN {} -> e
      StrN {} -> e
      EnumN {} -> e
      NullN {} -> e
    -- OWN-5: the subject of a projection read at its last read gives up the
    -- part read; bracket bounds and a list element's index are read
    projectionAt e = case e of
      IntrinsicN t intr sl (subj : rest) -> IntrinsicN t intr sl (go SKeep subj : map (go SRead) rest)
      PatN t (PatGet sel bounds recv) -> PatN t (PatGet sel (map (arg SRead) bounds) (arg SKeep recv))
      _ -> e

-- | 'mapReadsAt' over a serial expression.
mapReadsAtS :: SinkCaps -> (Sink -> NativeExpr -> NativeExpr) -> (NativeManifold -> NativeManifold) -> SerialExpr -> SerialExpr
mapReadsAtS caps onRead onBuild = goS
  where
    go = mapReadsAt caps onRead onBuild
    sarg a = case a of
      SerialArgExpr x -> SerialArgExpr (goS x)
      SerialArgManifold _ -> a
    goS e = case e of
      ManS _ -> e
      AppPoolS t pc args -> AppPoolS t pc (map sarg args)
      AppRecS t m xs -> AppRecS t m (map goS xs)
      AppForeignRecS t m sock xs -> AppForeignRecS t m sock (map goS xs)
      CacheBodyS t a l m args b -> CacheBodyS t a l m args (goS b)
      DebugWrapS t m args b -> DebugWrapS t m args (goS b)
      ReturnS x -> ReturnS (goS x)
      SerialLetS i a b -> SerialLetS i (goS a) (goS b)
      NativeLetBS i bd r b -> NativeLetBS i bd (go SKeep r) (goS b)
      LetVarS {} -> e
      BndVarS {} -> e
      SerializeS a x -> SerializeS a (go SKeep x)
      LoopS t ids body -> LoopS t ids (loopAt go goS goS body)

-- | A loop body: a guard is read; a let's value, a next value and a final
-- value are kept.
loopAt :: (Sink -> NativeExpr -> NativeExpr) -> (SerialExpr -> SerialExpr) -> (b -> b) -> LoopBody NativeExpr SerialExpr b -> LoopBody NativeExpr SerialExpr b
loopAt go goS base = walk
  where
    walk body = case body of
      LoopIf c a b -> LoopIf (go SRead c) (walk a) (walk b)
      LoopNLetB i bd r k -> LoopNLetB i bd (go SKeep r) (walk k)
      LoopSLet i se k -> LoopSLet i (goS se) (walk k)
      LoopBase b -> LoopBase (base b)
      LoopContinue xs -> LoopContinue [(i, go SKeep x) | (i, x) <- xs]

-- | The sink of argument @j@ of an application, where a native manifold
-- call may take its by-value form.
appSink :: SinkCaps -> ExecutableExpressionPool -> Int -> Sink
appSink caps exe j = case exe of
  SrcCallP _ src
    | srcOperator src -> if scOperandGiven caps src then SGive else SRead
    | otherwise -> SGive
  LocalCallP _ -> SGive
  PapplyP _ -> SRead
  RecCallP m _ -> callSink caps m FormByValue j
