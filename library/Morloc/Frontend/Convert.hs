{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Convert
Description : The type relation of @widen and @narrow (INTR-10, INTR-11)
-}
module Morloc.Frontend.Convert
  ( ConvDir (..)
  , convDirOf
  , convertMismatch
  ) where

import Data.Char (toUpper)
import qualified Data.Set as Set
import Data.Word (Word8)
import qualified Morloc.BaseTypes as BT
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import Morloc.Data.Zip (zipSame)
import Morloc.Namespace.Expr (Intrinsic (..))
import Morloc.Namespace.Prim (MDoc)
import Morloc.Namespace.Type
import qualified Morloc.TypeEval as TE
import Numeric (showHex)

data ConvDir = Widen | Narrow
  deriving (Show, Eq)

convDirOf :: Intrinsic -> Maybe ConvDir
convDirOf IntrWiden = Just Widen
convDirOf IntrNarrow = Just Narrow
convDirOf _ = Nothing

-- | Nothing when a value of the first type converts to the second in the
-- given direction; otherwise why not, naming the first place they differ.
convertMismatch :: Scope -> ConvDir -> TypeU -> TypeU -> Maybe MDoc
convertMismatch scope dir src dst =
  case (opaque Set.empty src, opaque Set.empty dst) of
    (Just t, _) -> Just (holds t)
    (_, Just t) -> Just (holds t)
    _ -> go src dst
  where
    holds t = "a value of" <+> squotes (pretty t) <+> "is not data that can be converted"

    norm = TE.unWhnf . TE.whnf scope

    alphabet t = case norm t of
      VarU v -> map snd <$> dataSymbolsOfName scope v
      _ -> Nothing

    isVar v t = case norm t of
      VarU w -> w == v
      _ -> False

    listOf t = case norm t of
      AppU (VarU v) [e] | v == BT.list -> Just e
      _ -> Nothing

    differ a b why =
      Just $ squotes (pretty a) <+> "does not convert to" <+> squotes (pretty b) <> ":" <+> why

    go a0 b0 =
      let a = norm a0
          b = norm b0
       in case () of
            _
              | Just sa <- alphabet a, Just sb <- alphabet b -> symbols a0 b0 sa sb
              | Just _ <- alphabet a, isVar BT.u8 b -> Nothing
              | isVar BT.u8 a, Just _ <- alphabet b ->
                  if dir == Narrow then Nothing
                  else differ a0 b0 "a U8 may hold a byte that is not a symbol; use @narrow"
              | Just e <- listOf a, Just sa <- alphabet e, isVar BT.str b ->
                  if all (< 0x80) sa then Nothing
                  else differ a0 b0 "a symbol above 0x7F is not text"
              | isVar BT.str a, Just e <- listOf b, Just _ <- alphabet e ->
                  if dir == Narrow then Nothing
                  else differ a0 b0 "a Str may hold a byte that is not a symbol; use @narrow"
              | isVar BT.str a, Just e <- listOf b, isVar BT.u8 e -> Nothing
            _ -> case (a, b) of
              (OptionalU x, OptionalU y) -> go x y
              (AppU ha xs, AppU hb ys)
                | ha == hb, length xs == length ys -> firstOf (map (uncurry go) (zipSame xs ys))
              (NamU ka na _ fa, NamU kb nb _ fb)
                | ka == kb, na == nb, map fst fa == map fst fb ->
                    firstOf (map (uncurry go) (zipSame (map snd fa) (map snd fb)))
              -- A record as its fields (a literal's type) and as its name
              -- applied to arguments.
              (NamU _ na ps _, _) | Just ys <- argsOf na b, length ps == length ys -> firstOf (zipWith go ps ys)
              (_, NamU _ nb ps _) | Just xs <- argsOf nb a, length ps == length xs -> firstOf (zipWith go xs ps)
              _
                | a == b -> Nothing
                | otherwise -> differ a0 b0 "they differ in more than their alphabets"

    symbols a b sa sb = case dir of
      Widen -> case filter (`notElem` sb) sa of
        [] -> Nothing
        missing -> differ a b ("it has no symbol" <+> hsep (map sym missing))
      Narrow
        | any (`elem` sb) sa -> Nothing
        | otherwise -> differ a b "they share no symbol"

    sym :: Word8 -> MDoc
    sym w
      | w >= 0x21 && w < 0x7F = squotes (pretty (toEnum (fromIntegral w) :: Char))
      | otherwise = "0x" <> pretty (map toUpper (pad (showHex w "")))
    pad h = replicate (2 - length h) '0' <> h

    argsOf n t = case t of
      VarU v | v == n -> Just []
      AppU (VarU v) xs | v == n -> Just xs
      _ -> Nothing

    firstOf xs = case [m | Just m <- xs] of
      (m : _) -> Just m
      [] -> Nothing

    -- The first part of a type that is no data: a function, an effect, a
    -- stream, file, cell or table handle. `data` types and newtypes are
    -- followed into their constructors and wire parents.
    opaque seen t0 = case norm t0 of
      t@(FunU _ _) -> Just t
      t@(EffectU _ _) -> Just t
      t@(ForallU _ _) -> Just t
      t@(ExistU {}) -> Just t
      OptionalU x -> opaque seen x
      NamU _ _ ps fs -> firstOf (map (opaque seen) (ps <> map snd fs))
      t@(AppU (VarU v) xs)
        | v `elem` [BT.ifileVar, BT.istreamVar, BT.ostreamVar, BT.cellVar] || BT.isTableVar v -> Just t
        | otherwise -> firstOf (map (opaque seen) xs) `orElse` named seen v
      t@(VarU v)
        | BT.isTableVar v -> Just t
        | otherwise -> named seen v
      _ -> Nothing

    named seen v
      | Set.member v seen = Nothing
      | Just cs <- dataCtorsOfName scope v =
          firstOf [opaque (Set.insert v seen) f | (_, fs) <- cs, f <- fs]
      | Just entries <- Map.lookup v scope
      , ((_, body, _, _, TypedefNewtype) : _) <- entries =
          opaque (Set.insert v seen) body
      | otherwise = Nothing

    orElse (Just x) _ = Just x
    orElse Nothing y = y
