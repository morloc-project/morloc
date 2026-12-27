{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.LangRegistry
Description : Language registry loaded from lang.yaml and languages.yaml
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Provides metadata about all supported languages. Built from embedded
lang.yaml files at startup and extended with discovered plugin languages
at parse time.
-}
module Morloc.LangRegistry
  ( LangRegistry (..)
  , LangRegistryEntry (..)
  , TypeKinds (..)
  , KindSpec (..)
  , ClassKind (..)
  , noTypeKinds
  , classKindForms
  , emptyRegistry
  , buildDefaultRegistry
  , extendRegistry
  , lookupLang
  , lookupByAlias
  , buildLangMap
  , poolOf
  , coLocated
  , registryPreference
  , registrySerialType
  , registryIsCompiled
  , registryRunCommand
  , registryAllowStringNull
  , registryNulLanguages
  , registryForkWorkers
  , IntegerHold (..)
  , registryIntegerHolds
  , registryMakeExtension
  , registryMakeSourcePoolName
  , parseLangYamlFile
  , parseLanguagesYaml
  , parseLangYamlEntry
  , langYamlMetaKeys
  , onlyKeys
  ) where

import Data.Aeson ((.!=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Y
import Morloc.Language (Lang (..))

data LangRegistry = LangRegistry
  { lrEntries :: Map Text LangRegistryEntry -- keyed by canonical name
  , lrAliases :: Map Text Text -- alias -> canonical name
  -- | The realizer's language preference, most preferred first (COST-16).
  , lrLanguageOrder :: [Text]
  }
  deriving (Show)

data LangRegistryEntry = LangRegistryEntry
  { lreExtension :: !String
  , lreIsCompiled :: !Bool
  , lreRunCommand :: ![Text]
  , lreSerialType :: !Text
  , lrePreamble :: ![Text]
  -- | Whether the language can carry a Str with interior NUL bytes.
  -- False means the morloc runtime rejects NUL-bearing Strs at the
  -- boundary into a pool of this language. Defaults to True so older
  -- lang.yaml files without the key keep their permissive behaviour.
  , lreAllowStringNull :: !Bool
  -- | The language's pool forks its workers (NET-9, FOLD-9).
  , lreForkWorkers :: !Bool
  -- | The pool host language for a co-located "member" language. When set
  -- (e.g. futhark's @host: cpp@), this language has no pool of its own; its
  -- manifolds are compiled into the host language's pool binary and a call
  -- across the boundary is in-process, not a socket foreign call. Nothing for
  -- ordinary languages, which host their own pool. See 'poolOf'.
  , lreHost :: !(Maybe Text)
  -- | The record kinds the language generates definitions for (GEN-2).
  , lreTypeKinds :: !TypeKinds
  -- | The integers a type of the language holds unchanged, by its native
  -- name or by the morloc type it stands for. A type with no entry has no
  -- limit of its own.
  , lreIntegerHolds :: !(Map Text IntegerHold)
  }
  deriving (Show)

-- | The integers a native type holds unchanged: those of a range, or those a
-- double represents exactly.
data IntegerHold = HoldsRange Integer Integer | HoldsDouble
  deriving (Show, Eq)

instance Aeson.FromJSON IntegerHold where
  parseJSON (Aeson.String "double") = return HoldsDouble
  parseJSON v = do
    bounds <- Aeson.parseJSON v
    case bounds of
      [lo, hi] | lo <= hi -> return (HoldsRange lo hi)
      _ -> fail "an entry of integer_holds is `double` or a pair [least, greatest]"

-- | A language's record kinds and its default kind (GEN-2), from the
-- @generated_types@ section of its lang.yaml.
data TypeKinds = TypeKinds
  { tkRecordDefault :: Maybe Text
  , tkRecordKinds :: Map Text KindSpec
  , tkPrefix :: Maybe Text
  -- ^ The package or namespace a class kind's generated classes live under
  -- (GEN-4), for languages whose names are dotted module paths.
  }
  deriving (Show, Eq)

-- | One kind: the form text the compiler carries for a record of this
-- kind, and the strings a program may still write for it (GEN-3).
data KindSpec = KindSpec
  { ksForm :: Text
  , ksLegacy :: [Text]
  , ksClass :: Maybe ClassKind
  -- ^ Set when a record of this kind is an instance of a generated class.
  }
  deriving (Show, Eq)

-- | How a generated class holds its fields (GEN-11).
data ClassKind = DataclassKind | PydanticKind
  deriving (Show, Eq, Ord)

noTypeKinds :: TypeKinds
noTypeKinds = TypeKinds Nothing Map.empty Nothing

-- | The forms of a language's class kinds (GEN-11), with each one's class.
classKindForms :: TypeKinds -> Map Text ClassKind
classKindForms tk = Map.fromList [(ksForm k, c) | k <- Map.elems (tkRecordKinds tk), Just c <- [ksClass k]]

instance Aeson.FromJSON TypeKinds where
  parseJSON = Aeson.withObject "generated_types" $ \o -> do
    onlyKeys "generated_types" ["records", "prefix"] o
    prefix <- o .:? "prefix"
    recs <- o .:? "records"
    case recs of
      Nothing -> return noTypeKinds {tkPrefix = prefix}
      Just r -> flip (Aeson.withObject "generated_types.records") r $ \ro -> do
        onlyKeys "generated_types.records" ["default", "kinds"] ro
        def <- ro .: "default"
        kinds <- ro .: "kinds"
        if not (Map.member def kinds)
          then fail $ "generated_types.records.default names `" <> T.unpack def <> "`, which is not one of its kinds"
          else
            if any (isJust . ksClass) (Map.elems kinds) && isNothing prefix
              then fail "generated_types declares a class kind but no prefix for its classes"
              else return (TypeKinds (Just def) kinds prefix)

instance Aeson.FromJSON KindSpec where
  parseJSON = Aeson.withObject "record kind" $ \o -> do
    onlyKeys "record kind" ["form", "legacy", "class"] o
    cls <- o .:? "class"
    cls' <- case cls :: Maybe Text of
      Nothing -> return Nothing
      Just "dataclass" -> return (Just DataclassKind)
      Just "pydantic" -> return (Just PydanticKind)
      Just other -> fail $ "record kind class `" <> T.unpack other <> "` is not one of dataclass, pydantic"
    KindSpec <$> o .: "form" <*> o .:? "legacy" .!= [] <*> pure cls'

-- | Refuse an object holding a key outside the given set, so a misspelled
-- key in a descriptor is an error rather than silently ignored.
onlyKeys :: String -> [Text] -> Aeson.Object -> Y.Parser ()
onlyKeys what allowed o = case [k | k <- map AK.toText (KM.keys o), k `notElem` allowed] of
  [] -> return ()
  ks -> fail $ what <> " has unknown keys " <> show ks <> "; its keys are " <> show allowed

emptyRegistry :: LangRegistry
-- | No languages and no preference, until languages.yaml is read.
emptyRegistry = LangRegistry Map.empty Map.empty []

-- | Build the default registry from embedded lang.yaml files and languages.yaml
buildDefaultRegistry :: [(String, Text)] -> Text -> Either String LangRegistry
buildDefaultRegistry langFiles languagesText = do
  langs <- mapM parseLangYaml langFiles
  order <- parseLanguagesYaml languagesText
  let entries = Map.fromList [(lymName ly, entryFromYaml ly) | ly <- langs]
      aliases =
        Map.fromList $
          concatMap (\ly -> [(a, lymName ly) | a <- lymAliases ly] ++ [(lymName ly, lymName ly)]) langs
  return
    order
      { lrEntries = entries
      , lrAliases = aliases
      }

-- | Extend the registry with a new language entry (for plugins)
extendRegistry :: Text -> LangRegistryEntry -> [Text] -> LangRegistry -> LangRegistry
extendRegistry name entry newAliases reg =
  reg
    { lrEntries = Map.insert name entry (lrEntries reg)
    , lrAliases = Map.union (lrAliases reg) (Map.fromList $ (T.toLower name, name) : [(T.toLower a, name) | a <- newAliases])
    }

lookupLang :: Text -> LangRegistry -> Maybe LangRegistryEntry
lookupLang name reg = Map.lookup name (lrEntries reg)

-- | Look up by alias, returning (canonical name, entry)
lookupByAlias :: Text -> LangRegistry -> Maybe (Text, LangRegistryEntry)
lookupByAlias alias reg = do
  canonical <- Map.lookup (T.toLower alias) (lrAliases reg)
  entry <- Map.lookup canonical (lrEntries reg)
  return (canonical, entry)

{- | Build a map from all aliases (lowercased) to Lang values.
Used by the parser to resolve language names.
-}
buildLangMap :: LangRegistry -> Map Text Lang
buildLangMap reg =
  Map.fromList
    [ (alias, Lang canonical (lreExtension entry))
    | (alias, canonical) <- Map.toList (lrAliases reg)
    , Just entry <- [Map.lookup canonical (lrEntries reg)]
    ]

-- | The pool a language's manifolds compile into. A "member" language with a
-- @host:@ (e.g. futhark -> cpp) shares the host's pool binary; every other
-- language hosts its own pool (identity). Used to collapse co-located members
-- into one pool so a cross-member call is in-process, not a socket call.
poolOf :: LangRegistry -> Lang -> Lang
poolOf reg l =
  case Map.lookup (langName l) (lrEntries reg) >>= lreHost of
    Just hostName -> case Map.lookup hostName (lrEntries reg) of
      Just entry -> Lang hostName (lreExtension entry)
      Nothing -> l
    Nothing -> l

-- | True when two languages compile into the same pool binary.
coLocated :: LangRegistry -> Lang -> Lang -> Bool
coLocated reg a b = poolOf reg a == poolOf reg b

-- | A language's place in the preference order, 0 most preferred; a
-- language not listed comes after every listed one (COST-16).
registryPreference :: LangRegistry -> Text -> Int
registryPreference reg name = length (takeWhile (/= name) (lrLanguageOrder reg))

registrySerialType :: LangRegistry -> Text -> Text
registrySerialType reg name = case Map.lookup name (lrEntries reg) of
  Just entry -> lreSerialType entry
  Nothing -> "bytes"

registryIsCompiled :: LangRegistry -> Text -> Maybe Bool
registryIsCompiled reg name = lreIsCompiled <$> lookupLang name reg

registryRunCommand :: LangRegistry -> Text -> Maybe [Text]
registryRunCommand reg name = lreRunCommand <$> lookupLang name reg

-- | True if the language can carry a Str with interior NUL bytes. The
-- runtime uses this to decide whether to scan inbound/outbound Str
-- payloads at every cross-pool boundary.
registryAllowStringNull :: LangRegistry -> Text -> Maybe Bool
registryAllowStringNull reg name = lreAllowStringNull <$> lookupLang name reg

-- | The pool languages whose native strings can hold a NUL byte. A hosted
-- guest has no pool of its own.
registryNulLanguages :: LangRegistry -> [Text]
registryNulLanguages = Map.keys . Map.filter (\e -> lreAllowStringNull e && isNothing (lreHost e)) . lrEntries

-- | True if the language's pool forks a worker per call (FOLD-9).
registryForkWorkers :: LangRegistry -> Text -> Maybe Bool
registryForkWorkers reg name = lreForkWorkers <$> lookupLang name reg

-- | What a language's type holds, as its native name and as the morloc type
-- it stands for say it.
registryIntegerHolds :: LangRegistry -> Text -> [Text] -> Maybe [IntegerHold]
registryIntegerHolds reg name types = holds <$> lookupLang name reg
  where
    holds entry = [h | t <- types, Just h <- [Map.lookup t (lreIntegerHolds entry)]]

registryMakeExtension :: LangRegistry -> Text -> String
registryMakeExtension reg name = case Map.lookup name (lrEntries reg) of
  Just entry -> lreExtension entry
  Nothing -> T.unpack name

registryMakeSourcePoolName :: LangRegistry -> Text -> String -> String
registryMakeSourcePoolName reg name base =
  base <> "." <> registryMakeExtension reg name

-- internal YAML types

data LangYamlMeta = LangYamlMeta
  { lymName :: Text
  , lymExtension :: String
  , lymAliases :: [Text]
  , lymIsCompiled :: Bool
  , lymRunCommand :: [Text]
  , lymSerialType :: Text
  , lymPreamble :: [Text]
  , lymAllowStringNull :: Bool
  , lymForkWorkers :: Bool
  , lymHost :: Maybe Text
  , lymTypeKinds :: TypeKinds
  , lymIntegerHolds :: Map Text IntegerHold
  }
  deriving (Show)

-- | The keys of lang.yaml read here. The descriptor's own keys (@ld*@) are
-- checked by 'Morloc.CodeGenerator.LanguageDescriptor'.
langYamlMetaKeys :: [Text]
langYamlMetaKeys =
  [ "name", "extension", "aliases", "is_compiled", "run_command", "serial_type", "preamble"
  , "allow_string_null", "fork_workers", "host", "generated_types", "integer_holds", "build"
  ]

instance Aeson.FromJSON LangYamlMeta where
  parseJSON = Aeson.withObject "lang.yaml" $ \o -> do
    case [k | k <- map AK.toText (KM.keys o), k `notElem` langYamlMetaKeys, not ("ld" `T.isPrefixOf` k)] of
      [] -> return ()
      ks -> fail $ "lang.yaml has unknown keys " <> show ks <> "; its keys are " <> show langYamlMetaKeys <> " and the descriptor's ld* keys"
    LangYamlMeta
      <$> o .: "name"
      <*> o .: "extension"
      <*> o .:? "aliases" .!= []
      <*> o .:? "is_compiled" .!= False
      <*> o .:? "run_command" .!= []
      <*> o .:? "serial_type" .!= "bytes"
      <*> o .:? "preamble" .!= []
      <*> o .: "allow_string_null"
      <*> o .:? "fork_workers" .!= False
      <*> o .:? "host"
      <*> o .:? "generated_types" .!= noTypeKinds
      <*> o .:? "integer_holds" .!= Map.empty

newtype LanguagesYaml = LanguagesYaml {lysLanguageOrder :: [Text]}
  deriving (Show)

instance Aeson.FromJSON LanguagesYaml where
  parseJSON = Aeson.withObject "LanguagesYaml" $ \o -> LanguagesYaml <$> o .: "language_order"

entryFromYaml :: LangYamlMeta -> LangRegistryEntry
entryFromYaml ly =
  LangRegistryEntry
    { lreExtension = lymExtension ly
    , lreIsCompiled = lymIsCompiled ly
    , lreRunCommand = lymRunCommand ly
    , lreSerialType = lymSerialType ly
    , lrePreamble = lymPreamble ly
    , lreAllowStringNull = lymAllowStringNull ly
    , lreForkWorkers = lymForkWorkers ly
    , lreHost = lymHost ly
    , lreTypeKinds = lymTypeKinds ly
    , lreIntegerHolds = lymIntegerHolds ly
    }

-- | Parse a lang.yaml file from the filesystem, returning (canonical name, extension)
parseLangYamlFile :: FilePath -> IO (Either String (Text, String))
parseLangYamlFile path = fmap (\(n, e, _) -> (n, lreExtension e)) <$> parseLangYamlEntry path

-- | Parse a lang.yaml file from the filesystem into its registry entry:
-- canonical name, entry and aliases.
parseLangYamlEntry :: FilePath -> IO (Either String (Text, LangRegistryEntry, [Text]))
parseLangYamlEntry path = do
  content <- TE.decodeUtf8 <$> BS.readFile path
  return $ case parseLangYaml (path, content) of
    Left err -> Left err
    Right meta -> Right (lymName meta, entryFromYaml meta, lymAliases meta)

parseLangYaml :: (String, Text) -> Either String LangYamlMeta
parseLangYaml (name, content) =
  case Y.decodeEither' (TE.encodeUtf8 content) of
    Left err -> Left $ "Failed to parse lang.yaml for " ++ name ++ ": " ++ Y.prettyPrintParseException err
    Right meta -> Right meta

parseLanguagesYaml :: Text -> Either String LangRegistry
parseLanguagesYaml content =
  case Y.decodeEither' (TE.encodeUtf8 content) of
    Left err -> Left $ "Failed to parse languages.yaml: " ++ Y.prettyPrintParseException err
    Right lys ->
      Right $
        LangRegistry
          { lrEntries = Map.empty
          , lrAliases = Map.empty
          , lrLanguageOrder = lysLanguageOrder lys
          }
