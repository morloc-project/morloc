{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Reduce
Description : Resolve @datafile paths
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Walks the SerialManifold tree after serialization and replaces @datafile
with its resolved path. Other intrinsics pass through unchanged.
-}
module Morloc.CodeGenerator.Reduce (reduce) where

import Data.Text (Text)
import Control.Monad.State (gets)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import Morloc.Monad (throwCompilerBug)
import Morloc.ProgramBuilder.Paths (resolveDatafileAgainstRoot)

reduce :: SerialManifold -> MorlocMonad SerialManifold
reduce = reduceManifold

reduceManifold :: SerialManifold -> MorlocMonad SerialManifold
reduceManifold (SerialManifold m lang form hf se) =
  SerialManifold m lang form hf <$> reduceSerialExpr se

reduceSerialExpr :: SerialExpr -> MorlocMonad SerialExpr
reduceSerialExpr (ManS sm) = ManS <$> reduceManifold sm
reduceSerialExpr (AppPoolS t pc args) =
  AppPoolS t pc <$> mapM reduceSerialArg args
reduceSerialExpr (AppRecS t i args) =
  AppRecS t i <$> mapM reduceSerialExpr args
reduceSerialExpr (AppForeignRecS t i sock args) =
  AppForeignRecS t i sock <$> mapM reduceSerialExpr args
reduceSerialExpr (ReturnS se) = ReturnS <$> reduceSerialExpr se
reduceSerialExpr (SerialLetS i e1 e2) =
  SerialLetS i <$> reduceSerialExpr e1 <*> reduceSerialExpr e2
reduceSerialExpr (NativeLetBS i bd ne se) =
  NativeLetBS i bd <$> reduceNativeExpr ne <*> reduceSerialExpr se
reduceSerialExpr (SerializeS ast ne) =
  SerializeS ast <$> reduceNativeExpr ne
reduceSerialExpr (CacheBodyS t resSa lbl mid args body) =
  CacheBodyS t resSa lbl mid args <$> reduceSerialExpr body
reduceSerialExpr (DebugWrapS t mid args body) =
  DebugWrapS t mid args <$> reduceSerialExpr body
-- Reduce descends INTO each loop-body leaf (peepholes on the per-iteration
-- guard/let/base/continue work) but the loop is a scope barrier.
reduceSerialExpr (LoopS t ids body) =
  LoopS t ids
    <$> trimapM reduceNativeExpr reduceSerialExpr reduceSerialExpr body
reduceSerialExpr e@(LetVarS {}) = return e
reduceSerialExpr e@(BndVarS {}) = return e

reduceSerialArg :: SerialArg -> MorlocMonad SerialArg
reduceSerialArg (SerialArgManifold sm) = SerialArgManifold <$> reduceManifold sm
reduceSerialArg (SerialArgExpr se) = SerialArgExpr <$> reduceSerialExpr se

reduceNativeManifold :: NativeManifold -> MorlocMonad NativeManifold
reduceNativeManifold (NativeManifoldM m lang md form ne) =
  NativeManifoldM m lang md form <$> reduceNativeExpr ne

reduceNativeExpr :: NativeExpr -> MorlocMonad NativeExpr
-- @datafile: resolve relative path to installed data file location
reduceNativeExpr (IntrinsicN t IntrDatafile _ [pathArg]) = do
  pathArg' <- reduceNativeExpr pathArg
  case extractStr pathArg' of
    Just relPath -> do
      -- Data files are mirrored beside sources at the ROOT; resolve against
      -- the source root (shared with the nexus side via Paths).
      mRoot <- gets stateBuildRoot
      return $ makeStr t (resolveDatafileAgainstRoot mRoot relPath)
    Nothing -> throwCompilerBug "@datafile reached code generation without a literal path"
-- runtime intrinsics: recurse into children but keep the intrinsic node
reduceNativeExpr (IntrinsicN t intr msch es) =
  IntrinsicN t intr msch <$> mapM reduceNativeExpr es
-- recursive cases
reduceNativeExpr (ManN nm) = ManN <$> reduceNativeManifold nm
reduceNativeExpr (AppExeN t exe args) =
  AppExeN t exe <$> mapM reduceNativeArg args
reduceNativeExpr (PatN t app) =
  PatN t <$> mapM reduceNativeArg app
reduceNativeExpr (ReturnN ne) = ReturnN <$> reduceNativeExpr ne
reduceNativeExpr (SerialLetN i se ne) =
  SerialLetN i <$> reduceSerialExpr se <*> reduceNativeExpr ne
reduceNativeExpr (NativeLetBN i bd ne1 ne2) =
  NativeLetBN i bd <$> reduceNativeExpr ne1 <*> reduceNativeExpr ne2
reduceNativeExpr (DeserializeN t ast se) =
  DeserializeN t ast <$> reduceSerialExpr se
reduceNativeExpr (ListN fv t es) =
  ListN fv t <$> mapM reduceNativeExpr es
reduceNativeExpr (TupleN fv es) =
  TupleN fv <$> mapM reduceNativeExpr es
reduceNativeExpr (VariantN t n i es) =
  VariantN t n i <$> mapM reduceNativeExpr es
reduceNativeExpr (RecordN o fv tps rs) =
  RecordN o fv tps <$> mapM (\(k, ne) -> (,) k <$> reduceNativeExpr ne) rs
reduceNativeExpr (DoBlockN t ne) = DoBlockN t <$> reduceNativeExpr ne
reduceNativeExpr (EvalN t ne) = EvalN t <$> reduceNativeExpr ne
reduceNativeExpr (DebugWrapN t mid args ne) = DebugWrapN t mid args <$> reduceNativeExpr ne
reduceNativeExpr (CoerceN c t ne) = CoerceN c t <$> reduceNativeExpr ne
reduceNativeExpr (IfNC t cm c th el) =
  IfNC t cm <$> reduceNativeExpr c <*> reduceNativeExpr th <*> reduceNativeExpr el
reduceNativeExpr (MapOptionalN t wt src ne) =
  MapOptionalN t wt src <$> reduceNativeExpr ne
reduceNativeExpr (WireToNativeN t s intr sch nes) =
  WireToNativeN t s intr sch <$> mapM reduceNativeExpr nes
reduceNativeExpr (NativeToWireN t s ne) =
  NativeToWireN t s <$> reduceNativeExpr ne
reduceNativeExpr (LoopNS t sl starts body) =
  LoopNS t sl
    <$> mapM (\(i, e) -> (,) i <$> reduceNativeExpr e) starts
    <*> trimapM reduceNativeExpr reduceSerialExpr reduceNativeExpr body
reduceNativeExpr e@(LetVarN {}) = return e
reduceNativeExpr e@(BndVarN {}) = return e
reduceNativeExpr e@(ExeN {}) = return e
reduceNativeExpr e@(LogN {}) = return e
reduceNativeExpr e@(RealN {}) = return e
reduceNativeExpr e@(IntN {}) = return e
reduceNativeExpr e@(StrN {}) = return e
reduceNativeExpr e@(EnumN {}) = return e
reduceNativeExpr e@(NullN {}) = return e

reduceNativeArg :: NativeArg -> MorlocMonad NativeArg
reduceNativeArg (NativeArgManifold nm) = NativeArgManifold <$> reduceNativeManifold nm
reduceNativeArg (NativeArgExpr ne) = NativeArgExpr <$> reduceNativeExpr ne

makeStr :: TypeF -> Text -> NativeExpr
makeStr (VarF fv) x = StrN fv x
makeStr _ x = StrN (FV (TV "Str") (CV "str")) x

-- | Extract the string value from a StrN node
extractStr :: NativeExpr -> Maybe Text
extractStr (StrN _ x) = Just x
extractStr _ = Nothing
