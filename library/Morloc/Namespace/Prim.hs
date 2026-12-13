{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Namespace.Prim
Description : Foundation types with zero dependency on other Namespace modules
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Primitive types (newtypes for names, keys, paths) and small data structures
(DAG, GMap, Or, None, etc.) used across the compiler. Re-exports
"Morloc.Internal" so that downstream modules get the proto-prelude for free.
-}
module Morloc.Namespace.Prim
  ( -- ** re-exports
    module Morloc.Internal

    -- ** Synonyms
  , MDoc
  , DAG

    -- ** Other functors
  , None (..)
  , One (..)
  , Or (..)

    -- ** Other classes
  , Three (..)
  , Defaultable (..)

    -- ** Indexed
  , IndexedGeneral (..)
  , Indexed

    -- ** Newtypes
  , MVar (..)
  , EVar (..)
  , ctorTermName
  , ctorUserName
  , isCtorTermName
  , TVar (..)
  , tvarIdentifier
  , nativeTypeName
  , isTypeVariableName
  , ClassName (..)
  , CVar (..)
  , Key (..)
  , Label (..)
  , SrcName (..)
  , Path
  , Code (..)
  , TimeInSeconds (..)
  , DirTree (File, Dir, Failed)
  , AnchoredDirTree ((:/))
  , failures
  , writeDirectoryWith

    -- ** Data
  , GMap (..)
  , GMapRet (..)

    -- ** Source locations
  , SrcLoc (..)

    -- ** Typeclasses
  , HasOneLanguage (..)

    -- ** Language
  , Lang (..)

    -- ** Kinds
  , Kind (..)
  ) where

import Data.Aeson (FromJSON (..))
import Data.Char (isAlphaNum)
import qualified Data.Aeson as Aeson
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as DT
import Morloc.Data.Doc
import Morloc.Internal
import Morloc.Language (Lang (..))
import System.Directory.Tree (AnchoredDirTree ((:/)), DirTree (Dir, Failed, File), failures, writeDirectoryWith)
import Text.Read (readMaybe)

---- Kinds

-- | Kind of a type variable.
--
-- - 'KindType' - proper type variable (the default)
-- - 'KindNat' - natural number (for dimensions, e.g. Vector n a)
-- - 'KindInt' - integer: the value a label @x\@Int@ binds (POLY-3)
-- - 'KindStr' - string literal at the type level (for column names, e.g. f@Str
--               in the Stage 2 tables refactor). See plans/tables/04-str-solver-scope.md.
-- - 'KindRec' - row-polymorphic record schema (for column maps, e.g. r@Rec in
--               Table n r). See plans/tables/10-rec-solver-decidability.md.
-- - 'KindList' - ordered, position-preserving sequence parameterised by an
--               element kind (e.g. List Str for column-name lists).
-- - 'KindSet' - unordered, duplicate-free collection parameterised by an
--               element kind (e.g. Set Str for the keys of a Rec).
data Kind
  = KindType
  | KindNat
  | KindInt
  | KindStr
  | KindRec
  | KindList Kind
  | KindSet Kind
  deriving (Show, Ord, Eq)

---- Typeclasses

-- | Types that are associated with exactly one language
class HasOneLanguage a where
  langOf :: a -> Maybe Lang
  langOf' :: a -> Lang

  langOf x = Just (langOf' x)
  langOf' x = fromJust (langOf x)

-- | Types with a sensible default (used for initial state, config, etc.)
class Defaultable a where
  defaultValue :: a

---- Type definitions

-- | Unannotated pretty-printer document
type MDoc = Doc ()

{- | A directed acyclic graph. Each key maps to a node value and a list of
@(child-key, edge-data)@ pairs. The structure is not enforced to be acyclic;
'Morloc.Data.DAG.synthesize' detects cycles at runtime.
-}
type DAG key edge node = Map key (node, [(key, edge)])

{- | A two-level map: outer keys -> inner keys -> values. Multiple outer keys
may share the same inner key. See "Morloc.Data.GMap" for operations.
-}
data GMap a b c = GMap (Map a b) (Map b c)
  deriving (Show, Ord, Eq)

-- | Result of a 'GMap' lookup
data GMapRet c
  = -- | Outer key not found
    GMapNoFst
  | -- | Inner key not found (possible bug)
    GMapNoSnd
  | -- | Successful lookup
    GMapJust c
  deriving (Show, Ord, Eq)

-- | Source location span for error reporting
data SrcLoc = SrcLoc
  { srcLocPath :: Maybe Path
  , srcLocLine :: Int
  , srcLocCol :: Int
  , srcLocEndLine :: Int
  , srcLocEndCol :: Int
  }
  deriving (Show, Ord, Eq)

-- | Module name (e.g., @\"math\"@, @\"bio.algo\"@)
newtype MVar = MV {unMVar :: Text} deriving (Show, Eq, Ord)

-- | Term\/expression variable name
newtype EVar = EV {unEVar :: Text} deriving (Show, Eq, Ord)

-- | The term a constructor of a `data` type is bound to: its name keyed by
-- its type, so that two types may share a constructor name (SUM-2). Any
-- namespace prefix stays in front.
ctorTermName :: TVar -> Text -> EVar
ctorTermName (TV t) c = EV (c <> "%" <> t)

-- | The name a constructor term is written as: 'ctorTermName' undone.
ctorUserName :: EVar -> EVar
ctorUserName v@(EV x)
  | isCtorTermName v = EV (fst (DT.breakOn "%" x))
  | otherwise = v

-- | Whether a term is a constructor's ('ctorTermName'). An operator never
-- starts with a letter, so a namespaced operator holding @%@ is not one.
isCtorTermName :: EVar -> Bool
isCtorTermName (EV x) =
  let base = snd (DT.breakOnEnd "." (fst (DT.breakOn "%" x)))
   in DT.isInfixOf "%" x && maybe False (isUpper . fst) (DT.uncons base)

-- | Type variable name
newtype TVar = TV {unTVar :: Text} deriving (Show, Eq, Ord)

-- | A type name as a compiled language prints it. A name of the form of a
-- module-qualified type (@lib.P@) is the generated type's name and is
-- spelled as an identifier; anything else is the user's own spelling.
nativeTypeName :: Text -> Text
nativeTypeName t
  | DT.any (== '.') t && DT.all (\c -> c == '.' || c == '-' || c == '_' || (c < '\x80' && isAlphaNum c)) t =
      tvarIdentifier (TV t)
  | otherwise = t

-- | A type variable starts with a lowercase letter. A type name starts with
-- an uppercase one, or is module-qualified (@lib.P@, @.lib.P@), and a
-- qualified name always contains a dot, which no variable does.
isTypeVariableName :: Text -> Bool
isTypeVariableName t = case DT.uncons t of
  Just (c, _) -> isLower c && not (DT.any (== '.') t)
  Nothing -> False

-- | A type name as an identifier in generated code. A name that is already
-- an identifier is unchanged; a module-qualified name (@lib.P@, @.lib.P@) is
-- escaped under a prefix no type name can start with, so distinct names stay
-- distinct.
tvarIdentifier :: TVar -> Text
tvarIdentifier (TV t)
  | DT.all plain t = t
  | otherwise = "mlcq_" <> DT.concatMap esc t
  where
    plain c = c == '_' || (c < '\x80' && isAlphaNum c)
    esc c
      | c == '_' = "__"
      | c == '.' = "_d"
      | c == '-' = "_h"
      | c < '\x80' && isAlphaNum c = DT.singleton c
      | otherwise = "_u" <> DT.pack (show (fromEnum c)) <> "_"

-- | Typeclass name
newtype ClassName = ClassName {unClassName :: Text} deriving (Show, Eq, Ord)

-- | Concrete type name (language-specific)
newtype CVar = CV {unCVar :: Text} deriving (Show, Eq, Ord)

-- | Record field key
newtype Key = Key {unKey :: Text} deriving (Show, Eq, Ord)

-- | Source label for grouping manifold configurations
newtype Label = Label {unLabel :: Text} deriving (Show, Eq, Ord)

{- | Name of a foreign function (may contain characters illegal in morloc,
e.g., the R function @file.exists@)
-}
newtype SrcName = SrcName {unSrcName :: Text} deriving (Show, Eq, Ord)

-- | A blob of generated code
newtype Code = Code {unCode :: Text} deriving (Show, Eq, Ord)

-- | Duration in seconds (parsed from SLURM time format)
newtype TimeInSeconds = TimeInSeconds {unTimeInSeconds :: Int} deriving (Show, Eq, Ord)

-- | Filesystem path (String because filepath libraries expect String)
type Path = String

-- | A three-way sum type
data Three a b c = A a | B b | C c
  deriving (Ord, Eq, Show)

-- | A type carrying no information (used as a placeholder edge type in DAGs)
data None = None
  deriving (Show)

-- | A single wrapped value
newtype One a = One {unOne :: a}
  deriving (Show)

-- | A value that may be left, right, or both
data Or a b = L a | R b | LR a b
  deriving (Ord, Eq, Show)

-- | 'IndexedGeneral' specialized to 'Int' keys
type Indexed = IndexedGeneral Int

-- | A value paired with an index
data IndexedGeneral k a = Idx k a
  deriving (Show, Ord, Eq)

---- Fundamental class instances

instance Functor (IndexedGeneral k) where
  fmap f (Idx i x) = Idx i (f x)

instance Functor One where
  fmap f (One x) = One (f x)

instance Traversable One where
  traverse f (One x) = One <$> f x

instance Foldable One where
  foldr f b (One a) = f a b

instance Bifunctor Or where
  bimapM f _ (L a) = L <$> f a
  bimapM _ g (R a) = R <$> g a
  bimapM f g (LR a b) = LR <$> f a <*> g b

instance Bifoldable Or where
  bilistM f _ (L a) = f a |>> return
  bilistM _ g (R b) = g b |>> return
  bilistM f g (LR a b) = do
    c1 <- f a
    c2 <- g b
    return [c1, c2]

instance Annotated IndexedGeneral where
  val (Idx _ x) = x
  ann (Idx i _) = i
  annotate i x = Idx i x

-- Custom FromJSON instance for TimeInSeconds
instance FromJSON TimeInSeconds where
  parseJSON (Aeson.String t) = case parseSlurmTime (DT.unpack t) of
    Just seconds -> return $ TimeInSeconds seconds
    Nothing -> fail $ "Invalid SLURM time format: " ++ DT.unpack t
  parseJSON _ = fail "Expected a string for SLURM time"

-- Convert SLURM time string (e.g., "01-00:00:00") to seconds
parseSlurmTime :: String -> Maybe Int
parseSlurmTime str = case splitOn "-" str of
  [days, hms] -> do
    d <- readMaybe days :: Maybe Int
    s <- parseHMS hms
    return $ d * 86400 + s
  [hms] -> parseHMS hms -- No days specified
  _ -> Nothing

-- Helper to parse "HH:MM:SS" into seconds
parseHMS :: String -> Maybe Int
parseHMS hms = case splitOn ":" hms of
  [hours, minutes, seconds] -> do
    h <- readMaybe hours :: Maybe Int
    m <- readMaybe minutes :: Maybe Int
    s <- readMaybe seconds :: Maybe Int
    return $ h * 3600 + m * 60 + s
  _ -> Nothing

----- Pretty instances -------------------------------------------------------

instance Pretty Kind where
  pretty KindType = "Type"
  pretty KindNat = "Nat"
  pretty KindInt = "Int"
  pretty KindStr = "Str"
  pretty KindRec = "Rec"
  pretty (KindList k) = "List " <> pretty k
  pretty (KindSet k) = "Set " <> pretty k

instance Pretty SrcLoc where
  pretty (SrcLoc path ln col endLn endCol)
    | ln == endLn && col == endCol =
        maybe "<unknown>" pretty path <> ":" <> pretty ln <> ":" <> pretty col
    | ln == endLn =
        maybe "<unknown>" pretty path <> ":" <> pretty ln <> ":" <> pretty col <> "-" <> pretty endCol
    | otherwise =
        maybe "<unknown>" pretty path
          <> ":"
          <> pretty ln
          <> ":"
          <> pretty col
          <> "-"
          <> pretty endLn
          <> ":"
          <> pretty endCol

instance (Pretty a, Pretty b) => Pretty (Or a b) where
  pretty (L x) = parens ("L" <+> pretty x)
  pretty (R x) = parens ("R" <+> pretty x)
  pretty (LR x y) = parens ("LR" <+> pretty x <> "," <+> pretty y)

instance Pretty EVar where
  pretty (EV v) = pretty v

instance Pretty MVar where
  pretty = pretty . unMVar

instance Pretty TimeInSeconds where
  pretty = pretty . unTimeInSeconds

instance Pretty TVar where
  pretty (TV v) = pretty v

instance Pretty ClassName where
  pretty = pretty . unClassName

instance Pretty Key where
  pretty (Key v) = pretty v

instance Pretty CVar where
  pretty v = pretty (unCVar v)

instance Pretty Label where
  pretty (Label v) = pretty v

instance Pretty SrcName where
  pretty = pretty . unSrcName

instance Pretty Code where
  pretty = pretty . unCode

instance Pretty None where
  pretty None = "()"

instance (Pretty a) => Pretty (One a) where
  pretty (One x) = pretty x

instance (Pretty k, Pretty a) => Pretty (IndexedGeneral k a) where
  pretty (Idx i x) = parens (pretty i <> ":" <+> pretty x)

instance (Pretty k1, Pretty k2, Pretty v) => Pretty (GMap k1 k2 v) where
  pretty (GMap m1 m2) = "GMap" <+> (align . vsep $ [pretty (Map.toList m1), pretty (Map.toList m2)])
