{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Typecheck.RowConditions
Description : When a condition on sets of names holds (TAB-7)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A row operator is defined only where a condition on names holds: the parts
of @r1 + r2@ share no name, @r@ has the name of @ProjectField r f@ and those
of @Restrict r l@. 'holds' decides such a condition where names may be
unknown, given others assumed.
-}
module Morloc.Typecheck.RowConditions
  ( holds
  ) where

import Morloc.Namespace.Prim
import Morloc.Namespace.Type
import qualified Morloc.BaseTypes as BT

-- | A part of a set of names: one name, or a block of names known only by the
-- type that stands for them, less the parts removed from it. A block may be
-- known to lie within other sets.
data Part = Part
  { partBase :: Base
  , partLess :: [Part]
  , partWithin :: [[Part]]
  }

data Base
  = Name TypeU
  | Block TypeU
  | Unknown
  -- ^ equal to nothing, itself included

-- | The parts of a set of names, which together are exactly the set.
parts :: TypeU -> [Part]
parts s = case s of
  SetLitU es -> map name es
  SetUnionU a b -> parts a <> parts b
  SetDiffU a b -> less (parts b) (parts a)
  SetInterU a b -> [Part (Block s) [] [parts a, parts b]]
  ListToSetU l -> listParts l
  KeysU r -> rowParts r
  _ -> [block s]

rowParts :: TypeU -> [Part]
rowParts r = case r of
  RecVoidU -> [Part Unknown [] []]
  RecEmptyU -> []
  RecExtendU k _ rest -> name (StrLitU k) : rowParts rest
  RecUnionU a b -> rowParts a <> rowParts b
  RecSingletonU f _ -> [name f]
  RecDiffListU a l -> less (listParts l) (rowParts a)
  RecRestrictU a l -> [Part (Block (KeysU r)) [] [rowParts a, listParts l]]
  RecIntersectU a b -> [Part (Block (KeysU r)) [] [rowParts a, rowParts b]]
  _ -> [block (KeysU r)]

listParts :: TypeU -> [Part]
listParts l = case l of
  ListVoidU -> [Part Unknown [] []]
  ListLitU es -> map name es
  ListAppU a b -> listParts a <> listParts b
  AppU (VarU v) [f] | v == BT.list, isName f -> [name f]
  _ | isName l -> [name l]
  _ -> [block (ListToSetU l)]
  where
    isName f = case f of
      StrLitU _ -> True
      StrVarU _ -> True
      _ -> False

name :: TypeU -> Part
name StrVoidU = Part Unknown [] []
name f = Part (Name f) [] []

block :: TypeU -> Part
block t = Part (Block t) [] []

less :: [Part] -> [Part] -> [Part]
less removed ps = [p {partLess = removed <> partLess p} | p <- ps]

-- | Whether a condition is shown to hold for every value of its variables
-- that meets the assumed ones. False is no proof that it fails.
holds :: [Constraint] -> Constraint -> Bool
holds assumed c = case c of
  Constraint _ _ -> False
  CMember f s -> all (`inside` parts s) [name f]
  CSubset a s -> all (`inside` parts s) (parts a)
  CDisjoint a b -> and [apart steps p q | p <- parts a, q <- parts b]
  where
    inside = within steps
    -- an assumption can lead back to itself
    steps = 6 :: Int

    given = [(parts a, parts b) | CDisjoint a b <- assumed]
    contained = [(parts a, parts b) | CSubset a b <- assumed] <> [([name f], parts s) | CMember f s <- assumed]

    -- a part that lies in one of a set's
    within n p set
      | n <= 0 = False
      | otherwise =
          any (same n p) set
            || or [all (\q -> within (n - 1) q set) w | w <- partWithin p]
            || or [any (same n p) a && all (\q -> within (n - 1) q set) b | (a, b) <- contained]

    -- a part that lies in another of the same base
    same n p q = sameBase (partBase p) (partBase q) && all (removed n p) (partLess q)

    -- nothing of the part lies in what is removed
    removed n p m = n > 0 && (any (same (n - 1) m) (partLess p) || apart (n - 1) p m)

    apart n p q
      | n <= 0 = False
      | otherwise =
          distinct (partBase p) (partBase q)
            || within (n - 1) p (partLess q)
            || within (n - 1) q (partLess p)
            || or [(any (same (n - 1) p) a && any (same (n - 1) q) b) || (any (same (n - 1) q) a && any (same (n - 1) p) b) | (a, b) <- given]
            || or [all (\p' -> apart (n - 1) p' q) w | w <- partWithin p]
            || or [all (apart (n - 1) p) w | w <- partWithin q]

sameBase :: Base -> Base -> Bool
sameBase (Name a) (Name b) = a == b
sameBase (Block a) (Block b) = a == b
sameBase _ _ = False

distinct :: Base -> Base -> Bool
distinct (Name (StrLitU a)) (Name (StrLitU b)) = a /= b
distinct _ _ = False
