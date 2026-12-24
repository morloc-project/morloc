{- |
Module      : Morloc.CodeGenerator.CallOrder
Description : Bind call arguments to lets so a call's last reading argument reads last (EVAL-2, OWN-2)
-}
module Morloc.CodeGenerator.CallOrder
  ( orderCallArgs
  , orderSegments
  ) where

import qualified Control.Monad.State.Strict as CMS
import Data.Text (Text)
import Morloc.CodeGenerator.Grammars.Translator.Imperative (RNode (..), freshIndexAfter, rnodeChildren)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.SegmentShape (Segment, resegment, segmentBody)
import Morloc.Data.Zip (indexed)

-- | 'orderCallArgs' over a pool's segments, before its plan (EVAL-2, OWN-2).
orderSegments :: Text -> (TypeF -> Bool) -> [Segment] -> Either [Text] [Segment]
orderSegments lang cheap segs = traverse (\s -> resegment lang s (orderCallArgs cheap base (segmentBody s))) segs
  where
    base = maximum (0 : map (freshIndexAfter . RSM . segmentBody) segs)

-- | Bind call arguments given the types whose reads never move, lets indexed from @base@ (EVAL-2, OWN-2).
orderCallArgs :: (TypeF -> Bool) -> Int -> SerialManifold -> SerialManifold
orderCallArgs cheap base sm
  | not (anyNode (RSM sm)) = sm
  | otherwise = snd (CMS.evalState (surroundFoldSerialManifoldM around fold sm) (max base (freshIndexAfter (RSM sm))))
  where
    anyNode n = candidate n || any anyNode (rnodeChildren n)
    candidate (RN (AppExeN _ _ args)) = not (null (hoistedIn args))
    candidate _ = False
    rebuild = makeMonoidFoldDefault () (\_ _ -> ())
    fold =
      FoldWithManifoldM
        { opFoldWithSerialManifoldM = const (monoidSerialManifold rebuild)
        , opFoldWithNativeManifoldM = const (monoidNativeManifold rebuild)
        , opFoldWithSerialExprM = const (monoidSerialExpr rebuild)
        , opFoldWithNativeExprM = const (monoidNativeExpr rebuild)
        , opFoldWithSerialArgM = const (monoidSerialArg rebuild)
        , opFoldWithNativeArgM = const (monoidNativeArg rebuild)
        }
    around = defaultValue {surroundNativeManifoldM = siteN, surroundSerialManifoldM = siteS}

    siteN :: (NativeManifold -> CMS.State Int ((), NativeManifold)) -> NativeManifold -> CMS.State Int ((), NativeManifold)
    siteN f (NativeManifoldM m l md fo e) = spineN e >>= f . NativeManifoldM m l md fo
    siteS :: (SerialManifold -> CMS.State Int ((), SerialManifold)) -> SerialManifold -> CMS.State Int ((), SerialManifold)
    siteS f (SerialManifold m l fo hf e) = spineS e >>= f . SerialManifold m l fo hf

    spineS :: SerialExpr -> CMS.State Int SerialExpr
    spineS e = case e of
      NativeLetBS i bd rhs body -> NativeLetBS i bd <$> spineN rhs <*> spineS body
      SerialLetS i rhs body -> SerialLetS i rhs <$> spineS body
      ReturnS x -> ReturnS <$> spineS x
      SerializeS ast x -> SerializeS ast <$> spineN x
      DebugWrapS t m as x -> DebugWrapS t m as <$> spineS x
      CacheBodyS t ast lbl m as x -> CacheBodyS t ast lbl m as <$> spineS x
      _ -> return e

    spineN :: NativeExpr -> CMS.State Int NativeExpr
    spineN e = case e of
      NativeLetBN i bd rhs body -> NativeLetBN i bd <$> spineN rhs <*> spineN body
      DebugWrapN t m as x -> DebugWrapN t m as <$> spineN x
      IfNC t cm c a b -> IfNC t cm c <$> spineN a <*> spineN b
      ReturnN x -> bound ReturnN x
      _ -> bound id e
    bound wrap x = do
      (binds, x') <- order x
      return (foldr (\(k, r) acc -> NativeLetBN k BindUnset r acc) (wrap x') binds)

    order :: NativeExpr -> CMS.State Int ([(Int, NativeExpr)], NativeExpr)
    order e@(AppExeN t exe args) = case boundIn args of
      [] -> return ([], e)
      bs
        | and [pos `elem` bs || pureArg a | (pos, a) <- indexed (take (maximum bs) args)] -> do
            lowered <- mapM (\(pos, a) -> if pos `elem` bs then bindArg a else return ([], a)) (indexed args)
            return (concatMap fst lowered, AppExeN t exe (map snd lowered))
        | otherwise -> return ([], e)
    order e = return ([], e)

    boundIn args = [pos | (pos, a) <- indexed args, pos `elem` hoistedIn args, not (isFunction (typeFof (argExpr a)))]

    hoistedIn args =
      let argReads = map callReads args
       in [pos | (pos, Just vs) <- indexed argReads, any (\v -> any (maybe False (elem v)) (drop (pos + 1) argReads)) vs]

    callReads (NativeArgManifold (NativeManifoldM _ _ _ (ManifoldFull rs) _)) =
      Just [i | Arg i (Native tf) <- typeMofRs rs, not (cheap tf), not (isFunction tf)]
    callReads _ = Nothing

    bindArg :: NativeArg -> CMS.State Int ([(Int, NativeExpr)], NativeArg)
    bindArg a = do
      k <- CMS.get
      CMS.put (k + 1)
      return ([(k, argExpr a)], NativeArgExpr (LetVarON (typeFof (argExpr a)) k KeptRead TUnset))

-- | Whether evaluating an argument calls nothing and has no effect.
pureArg :: NativeArg -> Bool
pureArg = pureExpr . argExpr
  where
    pureExpr e = case e of
      LetVarON {} -> True
      BndVarON {} -> True
      ExeN {} -> True
      LogN {} -> True
      RealN {} -> True
      IntN {} -> True
      StrN {} -> True
      EnumN {} -> True
      NullN {} -> True
      ManN (NativeManifoldM _ _ _ (ManifoldFull _) _) -> False
      ManN _ -> True
      TupleN _ xs -> all pureExpr xs
      ListN _ _ xs -> all pureExpr xs
      RecordN _ _ _ kxs -> all (pureExpr . snd) kxs
      VariantN _ _ _ xs -> all pureExpr xs
      PatN _ (PatGet _ [] x) -> pureArg x
      _ -> False

argExpr :: NativeArg -> NativeExpr
argExpr (NativeArgManifold nm) = ManN nm
argExpr (NativeArgExpr e) = e

isFunction :: TypeF -> Bool
isFunction (FunF _ _) = True
isFunction _ = False
