{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Grammars.Translator.Generic
Description : Descriptor-driven translator for dynamically-typed languages
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Generic translator that generates pool code for dynamically-typed interpreted
languages based on a LangDescriptor. All language-specific behavior is driven
by descriptor fields -- no hardcoded language-specific code.
-}
module Morloc.CodeGenerator.Grammars.Translator.Generic
  ( translate
  , manifoldName
  ) where

import Morloc.Data.Zip (zipWithSame)
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Grammars.Common
import Morloc.CodeGenerator.Grammars.Translator.Imperative
  (
  Low (..)
  , LowN
  , LowS
  , LoopResult (..)
  , infixOperator
  , plainSourcedCall
  , containsClosure
  , IAccessor (..)
  , IExpr (..)
  , IType
  , IOwnership (..)
  , IProgram (..)
  , IStmt (..)
  , IndexM
  , LowerConfig (..)
  , buildProgram
  , defaultDeserialize
  , defaultFoldRules
  , defaultSerialize
  , WireUse (..)
  , nativeToWire
  , wireToNative
  , schemaIdOf
  )
import Morloc.CodeGenerator.Grammars.Translator.PseudoCode (pseudocodeSerialManifold)
import qualified Morloc.CodeGenerator.Stubs as Stubs
import Morloc.CodeGenerator.Grammars.Translator.PyClasses (DataShape (..), PyClasses (..), pyCtorRef, pythonClasses)
import Morloc.CodeGenerator.GenDefs (GenDef (..), genDefs)
import qualified Data.Set as Set
import Morloc.CodeGenerator.LanguageDescriptor
import qualified Morloc.CodeGenerator.Serial as Serial
import Morloc.CodeGenerator.LogTemplate (RenderedTemplate (..), collectRenderedTemplates)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.LetSyntax
import qualified Data.Map.Strict as Map
import qualified Morloc.Build.Params as BP
import qualified Morloc.Config as MC
import Morloc.Data.Doc
import qualified Morloc.Data.Text as MT
import qualified Morloc.DataFiles as DF
import qualified Morloc.LangRegistry as LR
import qualified Morloc.Language as ML
import qualified Morloc.Version as MV
import qualified Morloc.Data.PoolHash as PH
import Morloc.Monad (asks, gets, newIndex, runIndex, getSchemaTable, registerSchemaIndex, recordSchemaFault, getSchemaFault)
import qualified Morloc.Monad as MM
import Morloc.Quasi
import qualified System.Directory as Dir
import System.FilePath (addTrailingPathSeparator, dropExtension, isAbsolute, normalise, splitDirectories, takeBaseName, takeDirectory)
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isDigit)
import Numeric (showHex)
import GHC.Stack (HasCallStack, callStack)

-- | Simple template substitution: replace {{key}} with value
substituteT :: Text -> [(Text, Text)] -> Text
substituteT = foldl (\t (k, v) -> T.replace ("{{" <> k <> "}}") v t)

translate :: Lang -> [Source] -> [SerialManifold] -> MorlocMonad Script
translate lang srcs es = do
  desc0 <- loadDescriptorForLang lang
  -- The program's generated classes in this language (GEN-11), which the
  -- record constructors build by name.
  registry0 <- gets stateLangRegistry
  generated <- gets stateGeneratedClasses
  let classPrefix = LR.lrEntries registry0 Map.!? ML.langName lang >>= LR.tkPrefix . LR.lreTypeKinds
      langClasses =
        Map.fromList
          [ (q, k)
          | Just p <- [classPrefix]
          , (q, (k, _)) <- Map.toList generated
          , (p <> ".") `MT.isPrefixOf` q
          ]
      desc = desc0 {ldGeneratedClasses = Map.map classKindName langClasses}
  general <- gets stateGeneralTypedefs
  let parameterized =
        Set.fromList
          [ q
          | (q, (_, v)) <- Map.toList generated
          , Map.member q langClasses
          , Just ((ps, _, _, _, _) : _) <- [Map.lookup v general]
          , not (null ps)
          ]
  generatedData <- gets stateGeneratedData
  dataDecls <-
    sequence
      [ maybe (MM.throwCompilerBug ("the generated `data` type" <+> pretty v <+> "has no declaration")) (\(_, ctors) -> return (q, v, ctors)) (dataDeclOfName general v)
      | Just p <- [classPrefix]
      , (q, v) <- Map.toList generatedData
      , (p <> ".") `MT.isPrefixOf` q
      ]
  let datas =
        Map.fromList
          [ (q, if all (null . snd) ctors
                  then EnumShape (maybe (EnumTags (map fst ctors)) EnumSymbols (dataSymbolsOfName general v))
                  else VariantShape [(n, length fs) | (n, fs) <- ctors])
          | (q, v, ctors) <- dataDecls
          ]
  (declaredDefs, _) <- genDefs lang (Set.fromList [v | (q, (_, v)) <- Map.toList generated, Map.member q langClasses])
  let classOf = Map.fromList [(v, q) | (q, (_, v)) <- Map.toList generated, Map.member q langClasses]
      -- A declaration names a nested record by its kind; a use, by its class.
      byClass t = case t of
        NamF o (FV g c) ps rs -> NamF o (FV g (maybe c CV (Map.lookup g classOf))) (map (fmap byClass) ps) [(k, byClass x) | (k, x) <- rs]
        _ -> mapChildren byClass t
      -- A record the language cannot declare on its own has no definition
      -- here; a use of it is refused where its type is resolved.
      declared = Map.fromList [(q, [(k, byClass t) | (k, t) <- gdFields gd]) | (q, (_, v)) <- Map.toList generated, Map.member q langClasses, Just gd <- [Map.lookup v declaredDefs]]
  pyClasses <- either (MM.throwRejected . vsep . map pretty) return $
    pythonClasses langClasses parameterized datas (Set.fromList (ldKeywords desc)) declared es
  home <- pretty <$> asks MC.configHome
  lib <- MT.pack <$> asks MC.configLibrary
  state <- MT.pack <$> asks MC.configState
  let opt = home <> "/opt"

  -- translate source imports
  -- The class modules load ahead of every sourced file, which may import them.
  let sourceFiles = zip [1 ..] (nubOrdOn normalise (mapMaybe srcPath srcs))
      aliases = sourcedAliases desc sourceFiles srcs
  sourceDocs <- mapM (uncurry (translateSource desc)) sourceFiles
  let includeDocs = map pretty (pcLoad pyClasses) <> sourceDocs <> map (bindAlias desc) (Map.toList aliases)
      dataOf =
        Map.fromList
          [ (v, q)
          | Just p <- [classPrefix]
          , (q, v) <- Map.toList generatedData
          , (p <> ".") `MT.isPrefixOf` q
          ]
      publicOf gv = maybe (Map.lookup gv dataOf) Just (Map.lookup gv classOf)
  Stubs.writeStubs
    lang
    Stubs.noNative
      { Stubs.nvPublic = publicOf
      , Stubs.nvSpell = Stubs.dynamicSpell lang publicOf
      , Stubs.nvPyKind = \gv -> Map.lookup gv classOf >>= \q -> classKindName <$> Map.lookup q langClasses
      }

  debugLog (vsep (map pseudocodeSerialManifold es) <> "\n")

  reservesLocals lang desc
  -- build src name function
  let srcNamer src = fromMaybe (qualifiedSrcName desc lib src) (pretty <$> sourcedAlias aliases src)

  -- add language-specific preamble from registry
  registry <- gets stateLangRegistry
  let preambleTemplates = case LR.lookupLang (ML.langName lang) registry of
        Just entry -> LR.lrePreamble entry
        Nothing -> []
  homeDir <- asks MC.configHome
  let preambleDocs = map (substitutePreamble home lib state opt homeDir) preambleTemplates

  debugInfo <- makeManifoldDebugInfoLookup lang
  traceInfo <- makeTraceLabelLookup lang
  debugMode <- gets stateDebugTrace
  closureAsts <- computeClosureSchemas lang es
  let wireAsts = wireCodecAsts (concat [caps <> bnds <> [res] | (caps, bnds, res) <- Map.elems closureAsts] <> programSerialAsts es)
      (mDocs, (schemas, schemaFault, closureTable)) = runIndex 0 $ do
        registerClosureSchema desc
        docs <- mapM (translateSegment desc srcNamer debugInfo traceInfo debugMode) es
        convs <- mapM (wireConverter desc (genericLowerConfig desc srcNamer debugInfo traceInfo debugMode)) wireAsts
        closures <- traverse (renderClosureCodecs desc) closureAsts
        tbl <- getSchemaTable
        fault <- getSchemaFault
        return ((docs, convs), (tbl, fault, closures))
  labels <- collectLogLabels <$> gets stateManifoldConfig
  templates <- collectRenderedTemplates lang
  mapM_ MM.throwError schemaFault
  -- Keep the preamble (runtime bootstrap) at module top / parent load, and pass
  -- the user includes separately so interpreted pools can defer them past the
  -- worker fork (macOS fork-safety); see 'ipIncludes'.
  stageTable <- stageTableEntries
  let program = (buildProgram labels templates preambleDocs includeDocs (fst mDocs) es schemas closureTable) {ipStageTable = stageTable, ipWireConverters = map render (snd mDocs)}

  let code = printProgram desc program
  let exefile = ML.makeExecutablePoolName lang
  let rendered = T.replace "__MORLOC_VERSION__" (MT.pack MV.versionStr) (render code)

  let poolSubdir = getPoolSubdir lang
  hooks <- sourceHookCommands lang desc srcs

  return $
    Script
      { scriptBase = "pool"
      , scriptLang = lang
      , scriptCode =
          "." :/ Dir "pools"
            ( Dir poolSubdir [File exefile (Code rendered)]
                : [Dir "types" [Dir "py" (fileTree (pcFiles pyClasses))] | not (null (pcFiles pyClasses))]
            )
      , scriptMake = hooks
      }
  where
    classKindName LR.PydanticKind = "pydantic"
    classKindName LR.DataclassKind = "dataclass"

    substitutePreamble :: MDoc -> Text -> Text -> MDoc -> Path -> Text -> MDoc
    substitutePreamble homeDoc libText stateText optDoc _homeDir t =
      pretty
        . T.replace "{{home}}" (render homeDoc)
        . T.replace "{{lib}}" libText
        . T.replace "{{state}}" stateText
        . T.replace "{{opt}}" (render optDoc)
        $ t

-- | The build commands of the language's per-source hooks (SRC-7), for each
-- file the pool sources. @check@ hooks run only under @<lang>:check=on@.
sourceHookCommands :: Lang -> LangDescriptor -> [Source] -> MorlocMonad [SysCommand]
sourceHookCommands lang desc srcs = do
  let langKey = ML.langName lang
  params <- gets stateLangParams
  checkOn <- case BP.lookupParam langKey "check" params of
    Nothing -> return False
    Just "off" -> return False
    Just "on" -> return True
    Just v ->
      MM.throwRejected . pretty $
        "unknown " <> langKey <> ":check value '" <> v <> "'; expected one of on, off"
  paths <- liftIO $ mapM Dir.makeAbsolute (unique (mapMaybe srcPath srcs))
  return
    [ cmd
    | path <- paths
    , hook <- ldSourceHooks desc
    , cmd <- case hook of
        HookRemove pat -> [SysRemoveMatching (T.unpack (fillPath id path pat))]
        HookCheck c -> [SysRun (Code (fillPath shellQuote path c)) | checkOn]
    ]
  where
    fillPath q path t =
      substituteT
        t
        [ ("path", q (T.pack path))
        , ("dir", q (T.pack (takeDirectory path)))
        , ("stem", q (T.pack (takeBaseName path)))
        ]
    shellQuote t = "'" <> T.replace "'" "'\\''" t <> "'"

{- | Load the language descriptor for a language.
Tries embedded lang.yaml first, then falls back to filesystem.
If the pool template is empty, loads it from the embedded or filesystem pool file.
-}
loadDescriptorForLang :: Lang -> MorlocMonad LangDescriptor
loadDescriptorForLang lang = do
  let name = ML.langName lang
      ext = ML.langExtension lang
  desc <- loadDescriptorByName name
  -- if pool template is empty, load from embedded or filesystem pool file
  if T.null (ldPoolTemplate desc)
    then do
      poolText <- loadPoolTemplate name ext
      return desc {ldPoolTemplate = poolText}
    else return desc
  where
    loadDescriptorByName :: T.Text -> MorlocMonad LangDescriptor
    loadDescriptorByName name =
      case lookup (T.unpack name) [(n, DF.embededFileText ef) | (n, ef) <- DF.langRegistryFiles] of
        Just yamlText -> case loadLangDescriptorFromText yamlText of
          Left err ->
            MM.throwCompilerBug $
              "Failed to parse embedded lang.yaml for " <> pretty name <> ": " <> pretty err
          Right desc -> return desc
        Nothing -> do
          -- try filesystem
          home <- asks MC.configHome
          let descPath = home </> "lang" </> T.unpack name </> "lang.yaml"
          result <- liftIO $ loadLangDescriptor descPath
          case result of
            Left err ->
              MM.throwFailed $
                "Failed to load language descriptor for " <> pretty name <> ": " <> pretty err
            Right desc -> return desc

    loadPoolTemplate :: T.Text -> String -> MorlocMonad T.Text
    loadPoolTemplate name ext =
      -- try embedded pool template first
      case lookupEmbeddedPool name of
        Just t -> return t
        Nothing -> do
          -- try filesystem
          home <- asks MC.configHome
          let poolPath = home </> "lang" </> T.unpack name </> "pool." <> ext
          liftIO $ MT.readFile poolPath

    lookupEmbeddedPool :: T.Text -> Maybe T.Text
    lookupEmbeddedPool "py" = Just $ DF.embededFileText (DF.poolTemplateGeneric "py")
    lookupEmbeddedPool "r" = Just $ DF.embededFileText (DF.poolTemplateGeneric "r")
    lookupEmbeddedPool "cpp" = Just $ DF.embededFileText (DF.poolTemplate "cpp")
    lookupEmbeddedPool _ = Nothing

{- | Per-language pool subdirectory name (e.g. pools/py/, pools/cpp/).
One pool directory per pool language within a program's build directory.
-}
getPoolSubdir :: Lang -> String
getPoolSubdir = ML.poolDirKey

debugLog :: Doc ann -> MorlocMonad ()
debugLog d = do
  verbosity <- gets stateVerbosity
  when (verbosity > 0) $ (liftIO . putDoc) d

translateSource :: LangDescriptor -> Int -> Path -> MorlocMonad MDoc
translateSource desc index p = do
  MM.requireSourceFile p
  let p' = MT.stripPrefixIfPresent "./" (MT.pack p)
  if ldQualifiedImports desc
    then do
      lib <- MT.pack <$> asks MC.configLibrary
      let tmpl = ldImportTemplate desc
          ns = render (makeNamespace (sourceNamespacePrefix desc) lib p)
          -- A file outside both the program's tree and the module plane has
          -- no dotted module name, so the pool is given its path.
          rel = planeRelative lib p
          outside = ".." `elem` splitDirectories rel || isAbsolute rel
          modPath = if outside then p' else render (makeImportPath lib p)
      return . pretty $
        substituteT
          tmpl
          [ ("namespace", ns)
          , ("module_path", modPath)
          ]
    else do
      let tmpl = ldImportTemplate desc
      return . pretty $ substituteT tmpl [("path", p'), ("index", MT.show' index)]

-- | The name generated code uses for each name a sourced file gives, by the
-- file's normalised path and that name, where the language's files keep their
-- own names ('ldSourcedNameTemplate'). An operator is numbered, since an
-- alias is always called as a function.
sourcedAliases :: LangDescriptor -> [(Int, Path)] -> [Source] -> Map.Map (Path, Text) (Int, Text)
sourcedAliases desc files srcs
  | MT.null (ldSourcedNameTemplate desc) = Map.empty
  | otherwise = Map.fromList (map alias (zip [1 :: Int ..] names))
  where
    index = Map.fromList [(normalise p, i) | (i, p) <- files]
    names = Set.toList (Set.fromList [(i, normalise p, unSrcName (srcName s), srcOperator s) | s <- srcs, Just p <- [srcPath s], Just i <- [Map.lookup (normalise p) index]])
    alias (k, (i, p, n, isOp))
      | isOp && n `elem` ldBuiltinOperators desc = ((p, n), (i, n))
      | otherwise = ((p, n), (i, ldManifoldPrefix desc <> "src" <> MT.show' i <> "_" <> if isOp then MT.show' k else n))

sourcedAlias :: Map.Map (Path, Text) (Int, Text) -> Source -> Maybe Text
sourcedAlias aliases src = do
  p <- srcPath src
  snd <$> Map.lookup (normalise p, unSrcName (srcName src)) aliases

bindAlias :: LangDescriptor -> ((Path, Text), (Int, Text)) -> MDoc
bindAlias desc ((_, name), (index, alias)) =
  pretty $
    substituteT
      (ldSourcedNameTemplate desc)
      [("alias", alias), ("index", MT.show' index), ("name", MT.replace "\"" "\\\"" (MT.replace "\\" "\\\\" name))]

-- | Generated locals are named under the manifold prefix (Common's namers),
-- so a language must reserve it: otherwise a sourced function could share a
-- local's name and be shadowed by it.
reservesLocals :: Lang -> LangDescriptor -> MorlocMonad ()
reservesLocals lang desc
  | any (`MT.isPrefixOf` ldManifoldPrefix desc) (ldReservedPrefixes desc) = return ()
  | otherwise =
      MM.throwRejected $
        "The lang.yaml of" <+> pretty lang <+> "must list its ldManifoldPrefix"
          <+> squotes (pretty (ldManifoldPrefix desc)) <+> "in ldReservedPrefixes:"
          <+> "the generated code names its locals under it"

-- | Prefix for the pool-side name a sourced file is bound to.
--
-- A source file's name is chosen by the user and must not have to dodge
-- either the generated helper variables ('ldHelperVarPrefix') or anything
-- the pool template itself binds. Reserving @<helper prefix>src_@ keeps the
-- two apart: helper variables are @__morloc_cache_key@ and the like, never
-- @__morloc_src_*@.
sourceNamespacePrefix :: LangDescriptor -> Text
sourceNamespacePrefix desc = ldHelperVarPrefix desc <> "src_"

-- | The name a call emits for a source: a source with no file is a builtin,
-- qualified by the language's builtin qualifier unless it is an operator; a
-- file's source is qualified by the file's namespace where the language
-- imports files as namespaces.
qualifiedSrcName :: LangDescriptor -> Text -> Source -> MDoc
qualifiedSrcName desc lib src = case srcPath src of
  Nothing
    | srcOperator src -> pretty (srcName src)
    | otherwise -> pretty (ldBuiltinQualifier desc) <> pretty (srcName src)
  Just path
    | ldQualifiedImports desc -> makeNamespace (sourceNamespacePrefix desc) lib path <> "." <> pretty (srcName src)
    | otherwise -> pretty (srcName src)

-- | The binding a sourced file's module gets in the pool: the prefix and an
-- injective escape of the file's normalised path relative to the module
-- plane, without its extension (`_` is doubled, each other character that
-- cannot appear in an identifier is spelled out, case is kept).
makeNamespace :: Text -> Text -> Path -> MDoc
makeNamespace prefix lib p = pretty prefix <> pretty (MT.concatMap escape (MT.pack (dropExtension (planeRelative lib p))))
  where
    escape c
      | c == '_' = "__"
      | c == '/' = "_s"
      | c == '-' = "_d"
      | c == '.' = "_o"
      | isAsciiAlnum c = MT.singleton c
      | otherwise = "_x" <> MT.pack (showHex (fromEnum c) "") <> "_"

-- | The dotted module name of a sourced file (case kept, extension dropped),
-- which the pool imports so package-relative imports work; a file whose
-- directories have a dot in their names has none, and the pool is given its
-- path to load by location.
makeImportPath :: Text -> Path -> MDoc
makeImportPath lib p
  | any ('.' `elem`) dirs = pretty rel
  | otherwise = pretty (MT.intercalate "." (map MT.pack (splitDirectories (dropExtension rel))))
  where
    rel = planeRelative lib p
    dirs = init (splitDirectories rel)

-- | A sourced path, normalised, relative to the module plane when it lies
-- under it.
planeRelative :: Text -> Path -> Path
planeRelative lib p =
  let np = normalise p
   in fromMaybe np (stripPrefix (addTrailingPathSeparator (normalise (MT.unpack lib))) np)

isAsciiAlnum :: Char -> Bool
isAsciiAlnum c = isAsciiLower c || isAsciiUpper c || isDigit c

translateSegment ::
  LangDescriptor ->
  (Source -> MDoc) ->
  (Int -> (Text, Text)) ->
  (Int -> Maybe (Text, Text)) ->
  Bool ->
  SerialManifold ->
  IndexM MDoc
translateSegment desc srcNamer debugInfo traceInfo debugMode m0 =
  let cfg = genericLowerConfig desc srcNamer debugInfo traceInfo debugMode
   in renderPoolDocs <$> foldWithSerialManifoldM (defaultFoldRules cfg) m0

-- | The name of a manifold's function in a descriptor's language.
manifoldName :: LangDescriptor -> Int -> MDoc
manifoldName desc i = pretty (ldManifoldPrefix desc) <> viaShow i

-- | Build a LowerConfig from a LangDescriptor, a source-name function,
-- and a manifold debug-info lookup (precomputed from 'stateName' and
-- 'stateSourceMap' by the caller because IndexM has no access to
-- MorlocMonad). The lookup is closed over by 'lcDebugWrap'.
genericLowerConfig ::
  LangDescriptor ->
  (Source -> MDoc) ->
  (Int -> (Text, Text)) ->
  (Int -> Maybe (Text, Text)) ->
  Bool ->
  LowerConfig IndexM
genericLowerConfig desc srcNamer debugInfo traceInfo debugMode = cfg
  where
    -- A Python constructor of a generated `data` class (GEN-12).
    ctorRef ty n = pretty (pyCtorRef (Set.fromList (ldKeywords desc)) (render ty) n)
    -- Shared arg-schema list + result-schema doc for the two reflect hooks;
    -- mlc_reflect and mlc_reflect_from_tuple differ only in whether the wire
    -- tuple has already been parsed.
    reflectSchemas ins out = do
      args <- mapM (codecDoc desc) ins
      res <- codecDoc desc out
      return (codecList desc args, res)

    forkCheckedCall x = case T.splitOn "$CALL" (ldForkCheck desc) of
      [pre, post] -> pretty pre <> x <> pretty post
      _ -> x -- empty: the descriptor parser refuses any other form

    cfg =
      LowerConfig
        { lcLocalPrefix = ldManifoldPrefix desc
        , lcSrcName = srcNamer
        , lcOperator = \src l@(_, _, x) r@(_, _, y) ->
            if MT.null (ldSourcedNameTemplate desc) || render (srcNamer src) == unSrcName (srcName src)
              then infixOperator src l r
              else srcNamer src <> tupled [x, y]
        , lcApplySrcGroup = \f as -> f <+> tupled as
        , lcFoldStep = \_ x -> x
        , lcFoldCombine = \_ x -> x
        , lcForkChecked = \_ x -> forkCheckedCall x
        , lcPackerCall = \f x -> forkCheckedCall (f <> parens x)
        , lcCrossingCall = \f x -> forkCheckedCall (f <> parens x)
        , lcSourcedResult = \_ _ _ x -> x
        , lcSourcedCall = \src _ as -> plainSourcedCall (lcSrcName cfg src) as
        , lcSourcedArg = \_ _ _ x -> x
        , lcConstArg = \_ _ x -> x
        , lcOwnership = \_ -> return Owned
        , lcLendable = const False
        , lcArgManifoldOwnership = \_ -> return Owned
        , lcBindCallArgs = ldLazyArgs desc
        , lcOwnArg = \_ _ x -> x
        , lcReadArg = \_ x -> x
        -- A Python constructor is an attribute of its type's generated
        -- class (GEN-12): a class to call, or the one value of a
        -- constructor with no fields. R builds a list of the constructor's
        -- name and its fields.
        , lcVariantLit = \ty n _ xs ->
            if ldEnumLitByName desc
              then "list" <> tupled [dquotes (pretty n), "list" <> tupled xs]
              else if null xs then ctorRef ty n else ctorRef ty n <> tupled xs
        , lcEnumLit = \ty arms n i -> case arms of
          -- An R alphabet value is its symbol's raw byte (NATIVE-8).
          EnumSymbols _ | ldEnumLitByName desc -> "as.raw" <> parens (pretty i)
          EnumSymbols _ -> ctorRef ty n
          EnumTags names ->
            if ldEnumLitByName desc
              -- An R enum value is an ordered factor: its whole level set
              -- plus a code into it. A literal has to be built the same
              -- way, or the same morloc value has one R type when it is
              -- read off the wire and another when it is written here --
              -- and then `==` compares an integer code against a string
              -- and `<` compares constructor names alphabetically.
              then "factor" <> tupled
                     [ dquotes (pretty n)
                     , "levels =" <+> "c" <> tupled (map (dquotes . pretty) names)
                     , "ordered = TRUE"
                     ]
              -- A Python enumeration's member (GEN-12).
              else ctorRef ty n
        -- A Python constructor's class carries its tag, so a value of any
        -- other form fails the test rather than passing it (GEN-12).
        , lcNoArmMatched =
            if ldEnumLitByName desc
              then Nothing
              else Just (\ty subj -> "_mlc_wrong_data_form" <> tupled [dquotes ty, subj])
        , lcVariantTagTest = \_ n i subj ->
            if ldEnumLitByName desc
              then parens (subj <> "[[1]]" <+> "==" <+> dquotes (pretty n))
              else parens (parens subj <> "._mlc_tag" <+> "==" <+> pretty i)
        , lcCtorField = \_ _ _ _ i subj ->
            if ldEnumLitByName desc
              -- R indexes from one, so a field's position is its wire index
              -- plus one; the wire index is what the compiler carries.
              then subj <> "[[2]][[" <> pretty (i + 1) <> "]]"
              else parens subj <> ".f" <> pretty i
        -- An R value is found by its label, whatever its levels; a Python
        -- member's value is its tag, and a uint8 element is its own.
        , lcEnumWireByte = \_ arms subj -> case arms of
          _ | not (ldEnumLitByName desc) ->
                parens ("lambda __mlc_v: int(getattr(__mlc_v, \"value\", __mlc_v))") <> parens subj
          EnumSymbols _ -> "as.integer" <> parens subj
          EnumTags names ->
            parens ("match" <> tupled ["as.character" <> parens subj, "c" <> tupled (map (dquotes . pretty) names)] <+> "- 1L")
        -- An R enum value is a factor, and R matches a factor to a
        -- character by label -- so comparing against the bare name runs the
        -- same test the factor-to-factor form would, without building a
        -- level set to run it against.
        , lcEnumTagTest = \ty arms n i subj ->
            if ldEnumLitByName desc
              then case arms of
                EnumSymbols _ -> parens (subj <+> "==" <+> "as.raw" <> parens (pretty i))
                EnumTags _ -> parens (subj <+> "==" <+> dquotes (pretty n))
              -- A member, or the uint8 an element of a Vector of the
              -- enumeration is read as (NATIVE-7); a member never equals an
              -- int.
              else parens (subj <+> "is" <+> ctorRef ty n <+> "or" <+> subj <+> "==" <+> pretty i)
        , lcListLenTest = \subj n ->
            if MT.null (ldListLengthTemplate desc)
              then error $ "language " <> MT.unpack (ldName desc)
                     <> " declares no ldListLengthTemplate, so it cannot match a list pattern"
              else parens
                (pretty (substituteT (ldListLengthTemplate desc) [("expr", render subj)])
                  <+> "==" <+> pretty n)
        , lcListElem = \_ subj i -> case ldIndexStyle desc of
            ZeroBracket -> parens subj <> "[" <> pretty i <> "]"
            OneBracket -> parens subj <> "[" <> pretty (i + 1) <> "]"
            OneDoubleBracket -> parens subj <> "[[" <> pretty (i + 1) <> "]]"
        , lcCoerceOptional = id
        , lcTypeOf = \_ -> return Nothing
        , lcSerialAstType = \_ -> return Nothing
        , lcDeserialAstType = \_ -> return Nothing
        , lcRawDeserialAstType = \_ -> return Nothing
        , lcTypeMOf = \_ -> return Nothing
        , lcPackerName = srcNamer
        , lcUnpackerName = srcNamer
        , lcBorrowPackArg = \_ -> False
        , lcLendPart = \_ -> False
        , lcWireListIter = (,)
        , lcRecordAccessor = \nt (FV _ c) _ _ r k -> return (genericRecordAccessor desc nt c r k, True)
        , lcWireField = \_ _ _ x -> return x
        , lcDeserialRecordAccessor = \_ k v -> case ldKeyAccess desc of
            "double_bracket" -> v <> "[[" <> dquotes (pretty k) <> "]]"
            _ -> v <> "[" <> dquotes (pretty k) <> "]"
        , lcTupleAccessor = \i v -> case ldIndexStyle desc of
            ZeroBracket -> v <> "[" <> pretty i <> "]"
            OneBracket -> v <> "[" <> pretty (i + 1) <> "]"
            OneDoubleBracket -> [idoc|#{v}[[#{pretty (i + 1)}]]|]
        , lcNewIndex = newIndex
        , lcPrintExpr = genericPrintExpr desc
        , lcPrintStmt = genericPrintStmt desc
        , lcEvalPattern = \t ats app -> return $ genericEvalPattern desc t (if null ats then Nothing else Just (last ats)) app
        , lcTakeGetter = \_ _ _ -> return Nothing
        , lcListConstructor = \_ v _ es -> return $ case ldListStyle desc of
            BracketList -> list es
            FunctionCallList -> pretty (ldGenericListFn desc) <> tupled es
            TypeDependentList -> case v of
              (FV _ (CV typeName))
                | typeName `elem` ldAtomicTypes desc -> pretty (ldAtomicListFn desc) <> tupled es
              _ -> pretty (ldGenericListFn desc) <> tupled es
        , lcTupleConstructor = case ldTupleConstructor desc of
            "" -> tupled
            name -> \es -> pretty name <> tupled es
        , lcRecordConstructor = \_ _ (FV _ cname) _ rs ->
            return $
              defaultValue
                { poolExpr = genericRecordCtor desc cname [(pretty k, v) | (k, v) <- rs]
                }
        , lcTakeSetter = \_ _ _ _ -> return Nothing
        , lcMoveRead = \_ _ -> Nothing
        , lcTwinCall = \_ _ -> return Nothing
        , lcFormProbe = \_ _ -> return (\_ c -> c)
        , lcCallResult = \_ _ -> return ResultOwned
        , lcOwnLent = id
        , lcContextOwnership = \_ _ -> Owned
        , lcMoveWhereAccepted = \_ _ x -> x
        , lcKeepSlot = \_ _ v -> return v
        , lcStoreField = \_ v -> return v
        , lcApplyClosure = \callee args -> callee <> tupled args
        , lcPapply = \_ _ callee args ->
            return $ pool desc "mlc_papply" <> tupled
              [ callee
              , case ldListStyle desc of
                  BracketList -> list args
                  _ -> pretty (ldGenericListFn desc) <> tupled args
              ]
        , lcForeignCall = \socketFile mid args ->
            let midDoc = pretty mid <> pretty (ldForeignCallIntSuffix desc)
                argsDoc = case ldListStyle desc of
                  BracketList -> list args
                  _ -> pretty (ldGenericListFn desc) <> tupled args
             in pretty (ldForeignCallFn desc)
                  <> tupled [makeGenericSocketPath desc socketFile, midDoc, argsDoc]
        , lcRemoteCall = genericRemoteCall desc
        , lcCacheBody = genericCacheBody desc cfg
        , lcDebugWrap = genericDebugWrap desc cfg debugInfo
        , lcMakeIf = genericMakeIf desc cfg
        , lcMakeIfLadder = genericMakeIfLadder desc cfg
        , lcLentIf = \_ -> return False
        , lcLentArm = \_ _ _ d -> return d
        , lcLentReturn = \_ _ _ x -> return x
        , lcShortCircuit = \isAnd a b ->
            a <+> pretty (if isAnd then ldAndOp desc else ldOrOp desc) <+> b
        , lcChainLadder = genericChainLadder desc
        , lcMakeLoop = \res _ -> genericMakeLoop desc cfg res
        , lcMakeLet = \namer i _ _ e1 e2 -> return $ genericMakeLet desc namer i e1 e2
        , lcReleaseStmt = \v -> pretty (ldReleasePacketFn desc) <> "(" <> pretty v <> ")"
        -- The packet buffer is the language's to manage, so there is
        -- nothing to hold back.
        , lcReleaseBorrowedStmt = \v -> pretty (ldReleasePacketFn desc) <> "(" <> pretty v <> ")"
        , lcReturn = \e -> pretty $ substituteT (ldReturnTemplate desc) [("expr", render e)]
        , lcFrameReturn = \_ _ _ _ _ -> return Nothing
        , lcDupPacket = id
        , lcOwnedArg = \e -> if T.null (ldOwnedArgFn desc) then e else pretty (ldOwnedArgFn desc) <> "(" <> e <> ")"
        , lcLoopBorrow = \_ _ _ -> return Nothing
        , lcLoopLetRhs = \_ _ _ _ d -> return d
        , lcLetRhs = \_ _ _ d -> return d
        , lcOwnPacketDecl = \v e ->
            if T.null (ldOwnedArgFn desc)
              then Nothing
              else Just (v <+> pretty (ldAssignOp desc) <+> pretty (ldOwnedArgFn desc) <> "(" <> e <> ")", v)
        , lcMakeCallback = genericMakeCallback desc cfg
        , lcMakeDoBlock = \_ -> genericMakeDoBlock desc cfg
        , lcMakeTry = genericMakeTry desc
        , lcTryArms = genericTryArms desc
        , lcSerialize = \_ v s ->
            if runsPacker s
              then crossingRegion desc cfg v (\h -> defaultSerialize cfg h s)
              else defaultSerialize cfg v s
        , lcDeserialize = \_ v s ->
            let read' h = (\(e, stmts) -> defaultValue {poolExpr = e, poolPriorLines = stmts}) <$> defaultDeserialize cfg h s
             in if runsPacker s || importsTable cfg s
                  then (\d -> (poolExpr d, poolPriorLines d)) <$> crossingRegion desc cfg v read'
                  else defaultDeserialize cfg v s
        , lcReifyClosure = \v _ ->
            return $ pool desc "mlc_reify" <> tupled [v, dquotes (pretty (ldName desc))]
        , lcReflectClosure = \pkt s ->
            case s of
              SerialClosure ins out -> do
                tupleSchema <- schemaRefOf desc s
                (argListDoc, resDoc) <- reflectSchemas ins out
                return $
                  pool desc "mlc_reflect"
                    <> tupled [pkt, tupleSchema, argListDoc, resDoc]
              _ -> error "lcReflectClosure: expected SerialClosure"
        , lcReflectClosureParsed = \tup s ->
            case s of
              SerialClosure ins out -> do
                (argListDoc, resDoc) <- reflectSchemas ins out
                return $
                  pool desc "mlc_reflect_from_tuple" <> tupled [tup, argListDoc, resDoc]
              _ -> error "lcReflectClosureParsed: expected SerialClosure"
        -- A language that supports producing crossing closures (a non-empty
        -- 'ldClosureRegisterEntry', i.e. Python and R) reifies/reflects a closure
        -- nested in ANY aggregate (record/list/tuple/optional) via the shared
        -- engine -- its dict/list records are structural, so all shapes divert.
        , lcDivertNestedClosure =
            \s -> not (T.null (ldClosureRegisterEntry desc)) && containsClosure s
        , lcMakeFunction = \m _ mname args _ priorLines body headForm _ ->
            let makeExt (Just HeadManifoldFormRemoteWorker) = "_remote"
                makeExt _ = ""
                fullName = render (mname <> makeExt headForm)
                argsText = render (hsep (punctuate "," (map (argNamer (ldManifoldPrefix desc)) args)))
                header =
                  pretty $
                    substituteT
                      (ldFuncDefHeader desc)
                      [ ("name", fullName)
                      , ("args", argsText)
                      ]
                -- A language that reads its trace from the call stack labels
                -- each named function once, where it is defined (EMIT-3).
                frameLabel = case traceInfo m of
                  Just (nameOut, srclocStr)
                    | not debugMode, not (T.null (ldFrameLabelStmt desc)) ->
                        let srclocSuffix = if T.null srclocStr then "" else ", " <> srclocStr
                            label = nameOut <> " [" <> ldName desc <> "] (mid=" <> MT.pack (show m) <> srclocSuffix <> ")"
                            esc = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"
                         in [pretty (substituteT (ldFrameLabelStmt desc) [("fname", fullName), ("label", esc label)])]
                  _ -> []
             in return . Just . vsep . (: frameLabel) $ case ldBlockStyle desc of
                  IndentBlock ->
                    nest 4 (vsep [header, vsep (priorLines <> [body])])
                  BraceBlock ->
                    block 4 header (vsep (priorLines <> [body]))
        , lcClosureSig = \_ -> return ""
        , lcManifoldName = manifoldName desc
        , lcMakePass = \m _sig _ mname _ ->
            return . pretty $
              substituteT (ldPassTemplate desc)
                [("fn", render mname), ("mid", T.pack (show m))]
        , lcMakeLambda = \m _sig _ mname contextArgs boundArgs ->
            let ctxNames = map (argNamer (ldManifoldPrefix desc) . fst) contextArgs
                bndNames = map (argNamer (ldManifoldPrefix desc)) boundArgs
                tmpl = ldPartialTemplate desc
                fnText = render mname
                allArgsList = ctxNames <> bndNames
                fnWithCtxList = mname : ctxNames
                fnWithCtx = render (hsep (punctuate "," fnWithCtxList))
                allArgs = render (hsep (punctuate "," allArgsList))
                boundArgsText = render (hsep (punctuate "," bndNames))
                -- {{mid}} and {{captured_list}} let a language that cannot
                -- introspect its closures (R) tag them with their manifold id and
                -- captured values at construction, for later reification.
                midText = T.pack (show m)
                -- Each context value bound again in the closure's own scope,
                -- for a language whose closures capture names rather than
                -- values (R): a later rebinding of the name, as a loop
                -- carrying it does, must not reach a closure already built.
                bindContext = T.concat
                  [ n <> " " <> ldAssignOp desc <> " " <> n <> "; "
                  | n <- map render ctxNames ]
                capturedList = render $ case ldListStyle desc of
                  BracketList -> list ctxNames
                  _ -> pretty (ldGenericListFn desc) <> tupled ctxNames
             in return . pretty $
                  substituteT
                    tmpl
                    [ ("fn", fnText)
                    , ("fn_with_context", fnWithCtx)
                    , ("all_args", allArgs)
                    , ("bound_args", boundArgsText)
                    , ("mid", midText)
                    , ("captured_list", capturedList)
                    , ("bind_context", bindContext)
                    ]
        , lcRegisterSchema = registerSchemaIndex
        , lcSchemaFault = recordSchemaFault
        , lcTableImportFn = ldTableImportFn desc
        }

-- | A record value from its fields: an instance of its generated class
-- (GEN-11), built without validation for a pydantic model, or the
-- language's record container.
genericRecordCtor :: LangDescriptor -> CVar -> [(MDoc, MDoc)] -> MDoc
genericRecordCtor desc (CV c) kvs = case Map.lookup c (ldGeneratedClasses desc) of
  Just "pydantic" -> pretty c <> ".model_construct" <> args
  Just _ -> pretty c <> args
  Nothing -> pretty (ldRecordConstructor desc) <> args
  where
    args = tupled [k <+> "=" <+> v | (k, v) <- kvs]

{- | Record access: for languages with ldDictStyleRecords=True,
use bracket access for NamRecord and dot access for others.
-}
genericRecordAccessor :: LangDescriptor -> NamType -> CVar -> MDoc -> MDoc -> MDoc
genericRecordAccessor desc namType (CV constructor) record field
  | Map.member constructor (ldGeneratedClasses desc) = record <> "." <> field
  | ldDictStyleRecords desc = case namType of
      NamRecord -> record <> "[" <> dquotes field <> "]"
      _ -> record <> "." <> field
  | otherwise = case ldFieldAccess desc of
      DotAccess -> record <> "." <> field
      DollarAccess -> record <> "$" <> field

-- | Reference an entry of the pool's schema table, 'mlc_schema_table', by
-- the schema ID returned from 'lcRegisterSchema'. Adjusts the index
-- for languages whose containers are 1-based.
genericSchemaRef :: LangDescriptor -> Int -> MDoc
genericSchemaRef desc sid = case ldIndexStyle desc of
  ZeroBracket -> pool desc "mlc_schema_table" <> "[" <> pretty sid <> "]"
  OneBracket -> pool desc "mlc_schema_table" <> "[" <> pretty (sid + 1) <> "]"
  OneDoubleBracket -> pool desc "mlc_schema_table" <> "[[" <> pretty (sid + 1) <> "]]"

-- | Wrap a labeled manifold's body in a cache check. The body's
-- serialized result is what lands on disk, so cross-pool and
-- intra-pool callers share the same format. Syntax (if/else shape,
-- null literal, assignment operator) is taken from the language
-- descriptor.
genericCacheBody ::
  LangDescriptor ->
  LowerConfig IndexM ->
  SerialAST ->
  Text ->
  Int ->
  [(Arg TypeM, SerialAST)] ->
  PoolDocs ->
  IndexM PoolDocs
genericCacheBody desc cfg resSa lbl midx args bodyPool = do
  let intr = pretty (ldIntrinsicPrefix desc)
      assign = pretty (ldAssignOp desc)
      hp = pretty (ldHelperVarPrefix desc)
      keyVar = hp <> "cache_key"
      cachedVar = hp <> "cached"
      resultVar = hp <> "cache_result"
      labelLit = dquotes (pretty lbl)
  preparedArgs <- mapM (prepareCacheArg desc cfg) args
  resSchemaId <- schemaIdOf cfg resSa
  let resSchemaRef = genericSchemaRef desc resSchemaId
      argRefs = [r | (r, _, _) <- preparedArgs]
      schemaRefs = [s | (_, s, _) <- preparedArgs]
      serializeStmts = concatMap (\(_, _, ss) -> ss) preparedArgs
      genericList xs = case ldListStyle desc of
        BracketList -> list xs
        _ -> pretty (ldGenericListFn desc) <> tupled xs
      packetList = genericList argRefs
      schemaList = genericList schemaRefs
      assignLine v rhs = v <+> assign <+> rhs
      midxLit = pretty midx <> pretty (ldIntLiteralSuffix desc)
      keyCompute = assignLine keyVar
        (intr <> "cache_key_compute" <> tupled [midxLit, packetList, schemaList])
      cacheLookup = assignLine cachedVar
        (intr <> "cache_lookup" <> tupled [keyVar, labelLit])
      hitLines =
        [ intr <> "cache_record_hit()"
        , assignLine resultVar cachedVar
        ]
      missLines =
        [ intr <> "cache_record_miss()" ]
        ++ poolPriorLines bodyPool
        ++ [ assignLine resultVar (poolExpr bodyPool)
           , intr <> "cache_store"
               <> tupled [keyVar, labelLit, resultVar, resSchemaRef]
           , intr <> "cache_record_store()"
           ]
      condE = pretty $ substituteT (ldNullCheckTemplate desc)
        [("expr", render cachedVar)]
      ifBlock = case ldBlockStyle desc of
        IndentBlock -> vsep
          [ "if" <+> condE <> ":"
          , indent 4 (vsep hitLines)
          , "else:"
          , indent 4 (vsep missLines)
          ]
        BraceBlock -> vsep
          [ "if" <+> parens condE <+> "{"
          , indent 4 (vsep hitLines)
          , "} else {"
          , indent 4 (vsep missLines)
          , "}"
          ]
      priorLines = serializeStmts ++ [keyCompute, cacheLookup, ifBlock]
  return $ defaultValue
    { poolExpr = resultVar
    , poolPriorLines = priorLines
    , poolCompleteManifolds = poolCompleteManifolds bodyPool
    , poolPriorExprs = poolPriorExprs bodyPool
    , poolReturnFlag = poolReturnFlag bodyPool
    , poolLent = Nothing
    , poolThunk = Nothing
    }

-- | Debug-trace wrap. Wraps the manifold body in a per-language
-- try/catch. On exception the catch block serializes each arg via
-- its 'SerialAST', invokes @morloc_debug_record_frame@, and
-- re-raises. Zero cost on the happy path: only the try-frame
-- overhead.
--
-- Branches on 'ldBlockStyle' to render either Python (try:/except:)
-- or R (tryCatch). C++ is handled by 'cppDebugWrap' in the C++
-- translator; control never reaches here for it.
genericDebugWrap ::
  LangDescriptor ->
  LowerConfig IndexM ->
  (Int -> (Text, Text)) ->
  Maybe TypeF ->
  Int ->
  [(Arg TypeM, SerialAST)] ->
  PoolDocs ->
  IndexM PoolDocs
genericDebugWrap desc cfg debugInfo _ midx args bodyPool = do
  let intr = pretty (ldIntrinsicPrefix desc)
      assign = pretty (ldAssignOp desc)
      hp = pretty (ldHelperVarPrefix desc)
      resultVar = hp <> "debug_result"
      excVar = hp <> "debug_e"
      midxLit = pretty midx <> pretty (ldIntLiteralSuffix desc)
      (nameStr, srclocStr) = debugInfo midx
      nameLit = dquotes (pretty (escapeStringLit nameStr))
      srclocLit = dquotes (pretty (escapeStringLit srclocStr))
      langLit = dquotes (pretty (escapeStringLit (ldName desc)))
  preparedArgs <- mapM (prepareCacheArg desc cfg) args
  let argRefs = [r | (r, _, _) <- preparedArgs]
      schemaRefs = [s | (_, s, _) <- preparedArgs]
      catchSerializeStmts = concatMap (\(_, _, ss) -> ss) preparedArgs
      genericList xs = case ldListStyle desc of
        BracketList -> list xs
        _ -> pretty (ldGenericListFn desc) <> tupled xs
      packetList = genericList argRefs
      schemaList = genericList schemaRefs
      recordCall = intr <> "debug_record_frame"
        <> tupled [midxLit, nameLit, srclocLit, langLit, packetList, schemaList]
      catchStmts = catchSerializeStmts ++ [recordCall]
      -- An argument that cannot be packed is left out of the dump: its
      -- failure neither replaces the original nor ends the run.
      caught = tupled ["Exception", intr <> "MorlocConversionFailure"]
      catchBlock = case ldBlockStyle desc of
        IndentBlock -> vsep
          -- Python
          [ "try:"
          , indent 4 (vsep (poolPriorLines bodyPool
              ++ [resultVar <+> assign <+> poolExpr bodyPool]))
          , "except" <+> caught <+> "as" <+> excVar <> ":"
          , indent 4 (excVar <> "_quiet" <+> assign <+> intr <> "quiet_conversions(True)")
          , indent 4 "try:"
          , indent 8 (vsep catchStmts)
          , indent 4 ("except" <+> caught <> ":")
          , indent 8 "pass"
          , indent 4 (intr <> "quiet_conversions" <> parens (excVar <> "_quiet"))
          , indent 4 "raise"
          ]
        BraceBlock -> vsep
          -- R: tryCatch returns the body's value; we assign the whole
          -- thing.
          [ resultVar <+> assign <+> "tryCatch({"
          , indent 4 (vsep (poolPriorLines bodyPool ++ [poolExpr bodyPool]))
          , "}, error = function(" <> excVar <> ") {"
          , indent 4 (intr <> "mlc_record_arguments(function() {")
          , indent 8 (vsep catchStmts)
          , indent 4 "})"
          , indent 4 "stop(" <> excVar <> ")"
          , "})"
          ]
  return $ defaultValue
    { poolExpr = resultVar
    , poolPriorLines = [catchBlock]
    , poolCompleteManifolds = poolCompleteManifolds bodyPool
    , poolPriorExprs = poolPriorExprs bodyPool
    , poolReturnFlag = poolReturnFlag bodyPool
    , poolLent = Nothing
    , poolThunk = Nothing
    }

-- | For a single cache arg produce: (the packet expression, the
-- reference to its schema table entry, any supporting statements). Native args
-- are serialized through 'lcSerialize' into a packet; serial args
-- pass through by name.
prepareCacheArg ::
  LangDescriptor ->
  LowerConfig IndexM ->
  (Arg TypeM, SerialAST) ->
  IndexM (MDoc, MDoc, [MDoc])
prepareCacheArg desc cfg (a@(Arg _ tm), sa) = do
  schemaId <- schemaIdOf cfg sa
  let schemaRef = genericSchemaRef desc schemaId
  case tm of
    Native _ -> do
      -- The packet exists only to key and store the cache entry.
      -- A failure is raised: the body reads the value, not the packet, so a key
      -- made of the failure would stand for every value that fails alike.
      pd <- lcSerialize cfg Nothing (argNamer (ldManifoldPrefix desc) a) sa
      return (lcOwnedArg cfg (poolExpr pd), schemaRef, poolPriorLines pd)
    _ -> return ((argNamer (ldManifoldPrefix desc)) a, schemaRef, [])

-- | Whether converting a value calls a source function. A closure converts
-- what it captures itself.
runsPacker :: SerialAST -> Bool
runsPacker (SerialPack _ _) = True
runsPacker (SerialClosure _ _) = False
runsPacker s = any runsPacker (serialChildren s)

-- | Whether a value read from another language is made into a table of a
-- library other than the runtime's own.
importsTable :: LowerConfig IndexM -> SerialAST -> Bool
importsTable cfg s = case s of
  SerialObject _ NamTable (FV _ (CV cv)) _ _ -> isJust (lcTableImportFn cfg) && not (T.null cv)
  _ -> False

-- | A conversion of @v@ that calls source code: what that code raises is a
-- failed conversion (FAIL-7). The value is evaluated first, since its own
-- failure is not.
crossingRegion :: LangDescriptor -> LowerConfig IndexM -> MDoc -> (MDoc -> IndexM PoolDocs) -> IndexM PoolDocs
crossingRegion desc cfg v convert = do
  (bound, h) <-
    if T.all (\c -> isAlphaNum c || c == '_' || c == '.') (render v)
      then return ([], v)
      else (\n -> ([n <+> assign <+> v], n)) <$> fresh
  docs <- convert h
  result <- fresh
  -- in such a language a name may hold work not yet done
  let forced = [v | null bound, ldLazyArgs desc]
      region = case ldBlockStyle desc of
        IndentBlock ->
          [ "try:"
          , indent 4 (vsep (poolPriorLines docs <> [result <+> assign <+> poolExpr docs]))
          , "except Exception as" <+> excVar <> ":"
          , indent 4 (intr <> "conversion_failed" <> parens excVar)
          ]
        BraceBlock ->
          [ result <+> assign <+> intr <> "mlc_cross(function() {"
          , indent 4 (vsep (poolPriorLines docs <> [poolExpr docs]))
          , "})"
          ]
  return $ docs {poolExpr = result, poolPriorLines = bound <> forced <> [vsep region]}
  where
    fresh = helperNamer (ldManifoldPrefix desc) <$> lcNewIndex cfg
    assign = pretty (ldAssignOp desc)
    intr = pretty (ldIntrinsicPrefix desc)
    excVar = pretty (ldHelperVarPrefix desc) <> "cross_e"

-- | Remote call with template-driven resource packing
genericRemoteCall :: LangDescriptor -> MDoc -> Int -> RemoteResources -> [MDoc] -> IndexM PoolDocs
genericRemoteCall desc socketFile mid res args = do
  let resMem = T.pack . show $ fromMaybe (-1) (remoteResourcesMemory res)
      resTime = T.pack . show $ maybe (-1) unTimeInSeconds (remoteResourcesTime res)
      resCPU = T.pack . show $ fromMaybe (-1) (remoteResourcesThreads res)
      resGPU = T.pack . show $ fromMaybe 0 (remoteResourcesGpus res)
      remoteFn =
        if T.null (ldRemoteCallFn desc)
          then pretty (ldForeignCallFn desc)
          else pretty (ldRemoteCallFn desc)
      resPacked =
        pretty $
          substituteT
            (ldResourcePackTemplate desc)
            [ ("mem", resMem)
            , ("time", resTime)
            , ("cpus", resCPU)
            , ("gpus", resGPU)
            ]
      argsDoc = case ldListStyle desc of
        BracketList -> list args
        _ -> pretty (ldGenericListFn desc) <> tupled args
      call =
        remoteFn
          <> tupled
            [ pretty mid <> pretty (ldForeignCallIntSuffix desc)
            , dquotes socketFile
            , dquotes ".morloc-cache"
            , resPacked
            , argsDoc
            ]
  return $ defaultValue {poolExpr = call}

makeGenericSocketPath :: LangDescriptor -> MDoc -> MDoc
makeGenericSocketPath desc socketFileBasename =
  let tmpl = ldSocketPathTemplate desc
      socketText = render (dquotes socketFileBasename)
   in pretty $ substituteT tmpl [("socket", socketText)]

-- | A block that runs when the condition holds.
renderIfBlock :: LangDescriptor -> MDoc -> [MDoc] -> MDoc
renderIfBlock desc g body = case ldBlockStyle desc of
  IndentBlock -> nest 4 (vsep (("if" <+> g <> ":") : body))
  BraceBlock -> vsep ["if" <+> parens g <+> "{", indent 4 (vsep body), "}"]

-- | A chain's ladder (EMIT-4): one flag, and a flat block per rung.
genericChainLadder :: LangDescriptor -> Bool -> MDoc -> MDoc -> [([MDoc], MDoc)] -> MDoc
genericChainLadder desc isAnd flag firstRung rungs = vsep ((flag <+> assign <+> firstRung) : map rung rungs)
  where
    assign = pretty (ldAssignOp desc)
    undecided = if isAnd then flag else pretty (ldNotOp desc) <+> flag
    rung (stmts, e) = renderIfBlock desc undecided (stmts <> [flag <+> assign <+> e])

-- | A chain of guards as one flat block (EMIT-5): a flag records that an
-- arm was taken, and each later test runs only while it is unset. The
-- block holds only conditionals, which add no loop to the nesting Python
-- counts.
genericMakeIfLadder :: LangDescriptor -> LowerConfig IndexM -> NativeExpr -> Guards -> IndexM (MDoc, MDoc)
genericMakeIfLadder desc cfg _ (Guards (c1, _, t1) rungs (_, e)) = do
  v <- (helperNamer (ldManifoldPrefix desc)) <$> lcNewIndex cfg
  done <- (helperNamer (ldManifoldPrefix desc)) <$> lcNewIndex cfg
  let assign x y = x <+> pretty (ldAssignOp desc) <+> y
      terminated x = case ldBlockStyle desc of
        IndentBlock -> x
        BraceBlock -> x <> ";"
      arm t = poolPriorLines t <> [assign v (poolExpr t), assign done (pretty (ldBoolTrue desc))]
      undecided = pretty (ldNotOp desc) <+> done
      rung (pre, c, _, t) = renderIfBlock desc undecided (pre <> [renderIfBlock desc c (arm t)])
      ladder =
        vsep $
          [ terminated (assign v (pretty (ldNullLiteral desc)))
          , terminated (assign done (pretty (ldBoolFalse desc)))
          , renderIfBlock desc c1 (arm t1)
          ]
            <> map rung (toList rungs)
            <> [renderIfBlock desc undecided (poolPriorLines e <> [assign v (poolExpr e)])]
  return (v, ladder)

-- | Generic if/else rendering for descriptor-driven languages
genericMakeIf :: LangDescriptor -> LowerConfig IndexM -> NativeExpr -> PoolDocs -> PoolDocs -> PoolDocs -> IndexM PoolDocs
genericMakeIf desc cfg _ condDocs thenDocs elseDocs = do
  idx <- lcNewIndex cfg
  let v = (helperNamer (ldManifoldPrefix desc)) idx
      condE = poolExpr condDocs
      thenE = poolExpr thenDocs
      elseE = poolExpr elseDocs
      thenBlock = poolPriorLines thenDocs <> [v <+> pretty (ldAssignOp desc) <+> thenE]
      elseBlock = poolPriorLines elseDocs <> [v <+> pretty (ldAssignOp desc) <+> elseE]
      ifStmt = case ldBlockStyle desc of
        IndentBlock ->
          vsep
            [ v <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc)
            , nest 4 (vsep ("if" <+> condE <> ":" : thenBlock))
            , nest 4 (vsep ("else:" : elseBlock))
            ]
        BraceBlock ->
          vsep
            [ v <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc) <> ";"
            , "if" <+> parens condE <+> "{"
            , indent 4 (vsep thenBlock)
            , "} else {"
            , indent 4 (vsep elseBlock)
            , "}"
            ]
  return $
    PoolDocs
      { poolCompleteManifolds = poolCompleteManifolds condDocs <> poolCompleteManifolds thenDocs <> poolCompleteManifolds elseDocs
      , poolExpr = v
      , poolPriorLines = poolPriorLines condDocs <> [ifStmt]
      , poolPriorExprs = poolPriorExprs condDocs <> poolPriorExprs thenDocs <> poolPriorExprs elseDocs
      , poolReturnFlag = poolReturnFlag condDocs || poolReturnFlag thenDocs || poolReturnFlag elseDocs
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }

-- Native tail-loop assembly. Walks the 'LoopBody' decision tree, emitting
-- @<result> = null; while(true){ <body> }@ where the body renders guards to
-- if/else, lets to assignments, a base leaf to @result = base; break@, and a
-- continue leaf to @<compute each new value into a temp>; <reassign the
-- loop-carried native locals>@. Loop-carried locals are the manifold's native
-- param vars (@nvarNamer id@), reassigned each iteration; computing continue
-- values into temps before any reassignment avoids the parallel-assignment
-- hazard when one continue value reads another loop var. The pre-declared
-- result local carries the base value out through @break@.
genericMakeLoop ::
  LangDescriptor ->
  LowerConfig IndexM ->
  LoopResult ->
  [(Int, Maybe PoolDocs)] ->
  LoopBody LowN LowS PoolDocs ->
  IndexM PoolDocs
genericMakeLoop desc cfg _ carried body0 = do
  resultIdx <- lcNewIndex cfg
  let resultVar = (helperNamer (ldManifoldPrefix desc)) resultIdx
  bodyLines <- walkLB resultVar body0
  -- A native loop's locals start from their initializers.
  let initLines = concat [poolPriorLines d <> [(nvarNamer (ldManifoldPrefix desc)) i <+> assign <+> poolExpr d] | (i, Just d) <- carried]
      resultDecl = resultVar <+> assign <+> pretty (ldNullLiteral desc)
      whileDoc = renderWhile bodyLines
      leaves = loopBodyLeaves (trimap lowDocs lowDocs id body0) <> [d | (_, Just d) <- carried]
  return $
    PoolDocs
      { poolCompleteManifolds = concatMap poolCompleteManifolds leaves
      , poolExpr = resultVar
      , poolPriorLines = initLines <> [resultDecl, whileDoc]
      , poolPriorExprs = concatMap poolPriorExprs leaves
      , poolReturnFlag = True
      , poolLent = Nothing
      , poolThunk = Nothing
      , poolChain = Nothing
      }
  where
    assign = pretty (ldAssignOp desc)
    trueLit = pretty (ldBoolTrue desc)
    -- Emit the statements for one loop-body subtree.
    walkLB resultVar = go
      where
        go (LoopBase seDocs) =
          return $ poolPriorLines seDocs <> [resultVar <+> assign <+> poolExpr seDocs, "break"]
        -- A slot whose new value is itself is left alone.
        go (LoopContinue conts) = do
          let contDocs = [(i, lowDocs x) | (i, x) <- conts]
              changed = [(i, cd) | (i, cd) <- contDocs, not (sameLocal i cd)]
          tmpVars <- map (helperNamer (ldManifoldPrefix desc)) <$> mapM (const (lcNewIndex cfg)) changed
          let priors = concatMap (poolPriorLines . snd) contDocs
              tmpAssigns = zipWithSame (\tv (_, cd) -> tv <+> assign <+> poolExpr cd) tmpVars changed
              reassigns = zipWithSame (\(i, _) tv -> (nvarNamer (ldManifoldPrefix desc)) i <+> assign <+> tv) changed tmpVars
          return $ priors <> tmpAssigns <> reassigns
        go (LoopNLet i (Low _ neDocs) b) = do
          rest <- go b
          return $ poolPriorLines neDocs <> [(nvarNamer (ldManifoldPrefix desc)) i <+> assign <+> poolExpr neDocs] <> rest
        go (LoopSLet i (Low _ seDocs) b) = do
          rest <- go b
          return $ poolPriorLines seDocs <> [(svarNamer (ldManifoldPrefix desc)) i <+> assign <+> poolExpr seDocs] <> rest
        -- Every branch ends the iteration, so the else branch follows the
        -- guarded one rather than nesting in it (EMIT-5).
        go (LoopIf (Low _ guardDocs) t e) = do
          tLines <- go t
          eLines <- go e
          let next = [pretty (ldContinueStmt desc) | not (loopBodyBreaks t)]
          return $ poolPriorLines guardDocs <> [renderIfBlock desc (poolExpr guardDocs) (tLines <> next)] <> eLines
        sameLocal i d = null (poolPriorLines d) && render (poolExpr d) == render ((nvarNamer (ldManifoldPrefix desc)) i)
    renderWhile bodyLines = case ldBlockStyle desc of
      IndentBlock -> nest 4 (vsep (("while" <+> trueLit <> ":") : bodyLines))
      BraceBlock -> vsep ["while" <+> parens trueLit <+> "{", indent 4 (vsep bodyLines), "}"]
-- Build a suspended do-block thunk. When the thunk form can hold
-- statements (non-empty ldDoBlockBlock, e.g. an R closure body) the
-- prior statements are absorbed into that block. When it cannot (empty
-- ldDoBlockBlock, e.g. a Python lambda) and there ARE prior statements,
-- emit a named local def as a hoisted line and reference it (uncalled)
-- so its body runs only when the thunk is forced; hoisting the
-- statements into the enclosing scope instead would run the effect
-- before a handler. With no prior statements a plain expression thunk
-- (ldDoBlockExpr) always suffices.
genericMakeDoBlock :: LangDescriptor -> LowerConfig IndexM -> TypeF -> [MDoc] -> MDoc -> IndexM ([MDoc], MDoc)
genericMakeDoBlock desc cfg _ stmts expr
  | not (T.null suspendBlock) = case stmts of
      [] -> return ([], exprThunk)
      _ ->
        let body = render (vsep (stmts <> [expr]))
         in return ([], pretty $ substituteT suspendBlock [("body", body)])
  | null stmts = return ([], exprThunk)
  | otherwise = namedLocalDef desc cfg "" stmts expr
  where
    suspendBlock = ldDoBlockBlock desc
    exprThunk = pretty $ substituteT (ldDoBlockExpr desc) [("expr", render expr)]

-- | A one-argument function as a named local def, which holds statements in
-- every generic language.
genericMakeCallback :: LangDescriptor -> LowerConfig IndexM -> MDoc -> Maybe IType -> [MDoc] -> MDoc -> IndexM ([MDoc], MDoc)
genericMakeCallback desc cfg param _ = namedLocalDef desc cfg param

-- | A function of @args@ defined as a hoisted line, and its name.
namedLocalDef :: LangDescriptor -> LowerConfig IndexM -> MDoc -> [MDoc] -> MDoc -> IndexM ([MDoc], MDoc)
namedLocalDef desc cfg args stmts expr = do
  idx <- lcNewIndex cfg
  let nm = (helperNamer (ldManifoldPrefix desc)) idx
      header = pretty $ substituteT (ldFuncDefHeader desc) [("name", render nm), ("args", render args)]
      retLine = pretty $ substituteT (ldReturnTemplate desc) [("expr", render expr)]
      def = case ldBlockStyle desc of
        BraceBlock -> block 4 header (vsep (stmts <> [retLine]))
        IndentBlock -> nest 4 (vsep [header, vsep (stmts <> [retLine])])
  return ([def], nm)

-- | @try body@ as a call to the language's mlc_try helper with two unary
-- lambdas. The parameter names avoid a leading underscore, which R does
-- not accept in an identifier. Expression-shaped on purpose: a statement form would need a
-- declared result variable, which Python and R cannot spell in an
-- expression position and C++ would need the result type for.
genericMakeTry :: LangDescriptor -> Maybe (TypeF, [MDoc], MDoc) -> MDoc -> Maybe MDoc -> (MDoc -> MDoc) -> (MDoc -> MDoc) -> MDoc
genericMakeTry desc _ thunk _ okWrap errWrap =
  pretty (ldIntrinsicPrefix desc) <> "mlc_try" <> tupled [thunk, okArm, errArm]
  where
    (okArm, errArm) = genericTryArms desc Nothing okWrap errWrap

genericTryArms :: LangDescriptor -> Maybe MDoc -> (MDoc -> MDoc) -> (MDoc -> MDoc) -> (MDoc, MDoc)
genericTryArms desc _ okWrap errWrap = (lam "mlcTryV" (okWrap "mlcTryV"), lam "mlcTryM" (errWrap "mlcTryM"))
  where
    lam arg body =
      pretty $ substituteT (ldLambdaTemplate desc)
        [("args", arg), ("body", render body)]

genericMakeLet :: LangDescriptor -> (Int -> MDoc) -> Int -> PoolDocs -> PoolDocs -> PoolDocs
genericMakeLet desc namer i p1 p2 =
  let rs = poolPriorLines p1 ++ [namer i <+> pretty (ldAssignOp desc) <+> poolExpr p1] ++ poolPriorLines p2
   in PoolDocs
        { poolCompleteManifolds = poolCompleteManifolds p1 <> poolCompleteManifolds p2
        , poolExpr = poolExpr p2
        , poolPriorLines = rs
        , poolPriorExprs = poolPriorExprs p1 <> poolPriorExprs p2
        , poolReturnFlag = poolReturnFlag p1 || poolReturnFlag p2
        , poolLent = Nothing
        , poolThunk = Nothing
        , poolChain = Nothing
        }

-- | Generic expression printer driven by descriptor
genericPrintExpr :: LangDescriptor -> IExpr -> MDoc
genericPrintExpr desc = go
  where
    signed negative d = if negative then parens d else d

    go (IVar v) = pretty v
    go (IBoolLit True) = pretty (ldBoolTrue desc)
    go (IBoolLit False) = pretty (ldBoolFalse desc)
    go (INullLit _) = pretty (ldNullLiteral desc)
    -- A language that does not distinguish its unit from its none
    -- spells both the same way.
    go IUnitLit = pretty (ldNullLiteral desc)
    -- Python and R bind `**`, `^` and `%op%` tighter than unary minus, so a
    -- negative literal is printed parenthesized to stay one operand.
    go (IIntLit t i)
      | suffixed = signed (i < 0) (viaShow i <> pretty (ldIntLiteralSuffix desc))
      | Just tmpl <- t >>= (`Map.lookup` ldIntLiteralWide desc) =
          pretty (T.replace "{{n}}" (T.pack (show i)) tmpl)
      | otherwise = signed (i < 0) (viaShow i)
      where
        suffixed = maybe True (`notElem` ldIntLiteralPlainTypes desc) t
          && maybe True (abs i <=) (ldIntLiteralSuffixLimit desc)
    go (IRealLit _ (RealFinite r)) = signed (r < 0) (viaShow r)
    go (IRealLit _ RealPosInf) = pretty (ldRealPosInf desc)
    go (IRealLit _ RealNegInf) = parens (pretty (ldRealNegInf desc))
    go (IRealLit _ RealNaN)    = pretty (ldRealNaN desc)
    go (IStrLit Nothing s) = checkNul s `seq` textEsc' s
    go (IStrLit (Just t) s) = case Map.lookup t (ldStrLiteralMap desc) of
      Just prefix -> checkNul s `seq` pretty prefix <> textEsc' s
      Nothing -> error $ "Cannot render string literal with concrete type "
        ++ show t ++ " in language " ++ show (ldName desc)
        ++ ". Add an entry to ldStrLiteralMap in lang.yaml."
    go (IListLit es) = case ldListStyle desc of
      BracketList -> list (map go es)
      FunctionCallList -> pretty (ldGenericListFn desc) <> tupled (map go es)
      TypeDependentList -> pretty (ldGenericListFn desc) <> tupled (map go es)
    go (ITupleLit es) = case ldTupleConstructor desc of
      "" -> tupled (map go es)
      name -> pretty name <> tupled (map go es)
    go (IRecordLit _ (FV _ cname) entries) =
      genericRecordCtor desc cname [(pretty k, go e) | (k, e) <- entries]
    go (IAccess e (IIdx i)) = case ldIndexStyle desc of
      ZeroBracket -> go e <> "[" <> pretty i <> "]"
      OneBracket -> go e <> "[" <> pretty (i + 1) <> "]"
      OneDoubleBracket -> go e <> "[[" <> pretty (i + 1) <> "]]"
    go (IAccess e (IKey k)) = case ldKeyAccess desc of
      "double_bracket" -> go e <> "[[" <> dquotes (pretty k) <> "]]"
      _ -> go e <> "[" <> dquotes (pretty k) <> "]"
    go (IAccess e (IField f)) = case ldFieldAccess desc of
      DotAccess -> go e <> "." <> pretty f
      DollarAccess -> go e <> "$" <> pretty f
    go (ISerCall sid e) =
      pretty (ldSerializeFn desc) <> "(" <> go e <> ", " <> schemaRef sid <> ")"
    -- A language that cannot hold an interior NUL takes a third argument
    -- saying whether this particular value's type carries a string at all.
    -- The flag is what lets the receiving binder skip the walk entirely for a
    -- type with no strings in it, which is most of them. Languages that
    -- tolerate NULs keep the two-argument form and are untouched.
    --
    -- The argument is always present for such a language rather than emitted
    -- only when true: the deserializer's arity has to be fixed, since the
    -- binder registers it with a declared argument count.
    go (IDesCall sid _ hasStr e) =
      let nulGuard
            | ldAllowStringNull desc = ""
            | hasStr = ", " <> pretty (ldBoolTrue desc)
            | otherwise = ", " <> pretty (ldBoolFalse desc)
       in pretty (ldDeserializeFn desc) <> "(" <> go e <> ", " <> schemaRef sid <> nulGuard <> ")"
    go (ICall f Nothing argGroups) =
      pretty f <> hsep (map (tupled . map go) argGroups)
    go (ICall f (Just _) argGroups) =
      pretty f <> hsep (map (tupled . map go) argGroups)
    go (IForeignCall _ _ _) = error "use IRawExpr for generic foreign calls"
    go (IRemoteCall _ _ _ _) = error "use IRawExpr for generic remote calls"
    go (ILambda args body) =
      let argsText = render (hsep (punctuate "," (map pretty args)))
          bodyText = render (go body)
       in pretty $
            substituteT
              (ldLambdaTemplate desc)
              [ ("args", argsText)
              , ("body", bodyText)
              ]
    go (IRawExpr d) = pretty d
    go (IEval e) = go e <> "()"
    go (IIntrinsicHash sid e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_hash(" <> go e <> ", " <> schemaRef sid <> ")"
    go (IIntrinsicCompare intr sid a b) =
      let prefix = ldIntrinsicPrefix desc
       in "(" <> pretty prefix <> "mlc_compare(" <> go a <> ", " <> go b <> ", " <> schemaRef sid <> ")"
            <> (if intr == IntrEq then " == 0)" else " <= 0)")
    go (IIntrinsicSave fmt sid level e path) =
      let prefix = ldIntrinsicPrefix desc
          saveFn :: Text
          saveFn = case fmt of
            SaveJson     -> "mlc_save_json"
            SaveVoidstar -> "mlc_save_voidstar"
       in pretty prefix <> pretty saveFn
            <> "(" <> go e
            <> ", " <> schemaRef sid
            <> ", " <> go level
            <> ", " <> go path
            <> ")"
    go (IIntrinsicLoad sid _ path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_load(" <> schemaRef sid <> ", " <> go path <> ")"
    go (IIntrinsicShow sid e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_show(" <> go e <> ", " <> schemaRef sid <> ")"
    go (IIntrinsicConvert check _ _ src dst _ _ e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_convert(" <> go e <> ", " <> schemaRef src <> ", " <> schemaRef dst
            <> ", " <> (if check then "1" else "0") <> ")"
    go (IIntrinsicRead sid _ e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_read(" <> schemaRef sid <> ", " <> go e <> ")"
    go (IIntrinsicUnpack sid _ e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_unpack(" <> schemaRef sid <> ", " <> go e <> ")"
    go (IIntrinsicConform sid e) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_conform(" <> go e <> ", " <> schemaRef sid <> ")"
    go (IIntrinsicOpenIFile sid path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_ifile("
            <> schemaRef sid <> ", " <> go path <> ")"
    go (IIntrinsicClose h) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_close(" <> go h <> ")"
    go (IIntrinsicUnlinkTemp path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_unlink_tmp(" <> go path <> ")"
    go (IIntrinsicFSchema path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_fschema(" <> go path <> ")"
    go (IIntrinsicFLength handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_ifile_length(" <> go handle <> ")"
    go (IIntrinsicNext sid _ handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_next("
            <> schemaRef sid <> ", " <> go handle <> ")"
    go (IIntrinsicStreamLayout sid _ handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_stream_layout("
            <> schemaRef sid <> ", " <> go handle <> ")"
    go (IIntrinsicStream handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_stream(" <> go handle <> ")"
    go (IIntrinsicOpenOStream sid path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_ostream("
            <> schemaRef sid <> ", " <> go path <> ")"
    go (IIntrinsicOpenIStream sid path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_istream("
            <> schemaRef sid <> ", " <> go path <> ")"
    go (IIntrinsicWrite sink sid level value handle) =
      let call
            | sink = pool desc "mlc_sink_write("
            | otherwise = pretty (ldIntrinsicPrefix desc) <> "mlc_write("
       in call
            <> schemaRef sid <> ", " <> go level
            <> ", " <> go value <> ", " <> go handle <> ")"
    go (IIntrinsicAppend sid path) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_append("
            <> schemaRef sid <> ", " <> go path <> ")"
    go (IIntrinsicConcat paths dest) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_concat("
            <> go paths <> ", " <> go dest <> ")"
    go (IIntrinsicChannel sid) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_channel(" <> schemaRef sid <> ")"
    -- The producer is reified by the pool, which alone knows its closures.
    go (IIntrinsicSpawn sid handle fn) =
      pool desc "mlc_spawn" <> "(" <> go fn <> ", " <> go handle <> ", " <> schemaRef sid <> ")"
    go (IIntrinsicSettle handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_settle(" <> go handle <> ")"
    go (IIntrinsicFlush handle) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_flush(" <> go handle <> ")"
    go IIntrinsicTell =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_tell()"
    go IIntrinsicTmpfile =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_tmpfile()"
    go (IIntrinsicGather native sid _ fn) =
      pool desc (if native then "mlc_gather_native" else "mlc_gather") <> "(" <> schemaRef sid <> ", " <> go fn <> ")"
    go (IIntrinsicGatherPut sid handle value) =
      pretty (ldIntrinsicPrefix desc) <> "mlc_gather_put(" <> go handle <> ", " <> schemaRef sid <> ", " <> go value <> ")"
    go (IIntrinsicFold file msid _ _ ini step comb fn) =
      pool desc (if file then "mlc_fold_file" else "mlc_fold") <> "(" <> schemaOrNull msid <> ", "
        <> go ini <> ", " <> go step <> ", " <> go comb <> ", " <> go fn <> ")"
    go (IIntrinsicFoldPut msid _ _ step handle value) =
      pool desc "mlc_fold_put" <> "(" <> schemaOrNull msid <> ", " <> go step <> ", " <> go handle <> ", " <> go value <> ")"
    go (IIntrinsicReplay _ sid _ handle fn) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_replay("
            <> schemaRef sid <> ", " <> go handle <> ", " <> go fn <> ")"
    go (IIntrinsicStdin sid) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_stdin(" <> schemaRef sid <> ")"
    go (IIntrinsicStdout sid) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_stdout(" <> schemaRef sid <> ")"
    go (IIntrinsicStderr sid) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_open_stderr(" <> schemaRef sid <> ")"
    go (IIntrinsicThrow _ msg) =
      let prefix = ldIntrinsicPrefix desc
       in pretty prefix <> "mlc_throw(" <> go msg <> ")"
    -- Unified pattern walker. Path string + handle + variable runtime
    -- args (bracket bounds) marshalled by the per-language wrapper into
    -- the C ABI (mlc_ifile_walk handle path args n_args). Python and R
    -- lower the args as a list of (has_value, value) tuples; the
    -- per-language wrapper unpacks them. Container syntax follows
    -- ldListStyle: Python uses [..], R uses list(..). The args are
    -- complex objects (Optional Int64), so for TypeDependentList we
    -- always pick the generic container, not the atomic one.
    go (IIntrinsicIFileWalk sid _ pathExpr handle runtimeArgs) =
      let prefix = ldIntrinsicPrefix desc
          elems = map go runtimeArgs
          argList = case ldListStyle desc of
            BracketList -> "[" <> hsep (punctuate "," elems) <> "]"
            _ -> pretty (ldGenericListFn desc) <> tupled elems
       in pretty prefix <> "mlc_ifile_walk("
            <> schemaRef sid <> ", "
            <> go handle <> ", "
            <> go pathExpr <> ", "
            <> argList <> ")"

    schemaRef = genericSchemaRef desc
    -- A batch with no wire form has no schema (SIDE-10).
    schemaOrNull = maybe (pretty (ldNullLiteral desc)) schemaRef

    -- Backstop for a NUL reaching a pool that cannot represent one.
    --
    -- User-written literals are rejected upstream, in Express, where the
    -- literal still has a source position and the message can name the file
    -- and line. Reaching here therefore means a NUL was introduced by the
    -- compiler itself after that check -- an invariant violation, not a
    -- mistake in the user's program -- so this aborts as a bug rather than
    -- pretending to diagnose the source.
    checkNul :: Text -> ()
    checkNul s
      | ldAllowStringNull desc = ()
      | T.any (== '\0') s =
          error $
            "morloc bug: a NUL byte reached the "
              ++ show (ldName desc)
              ++ " printer in a Str literal. User-written literals are"
              ++ " rejected in Express.checkStringNul, so this one was"
              ++ " synthesized after that check."
      | otherwise = ()

-- | Generic statement printer driven by descriptor
genericPrintStmt :: LangDescriptor -> IStmt -> MDoc
genericPrintStmt desc = go
  where
    printE = genericPrintExpr desc

    go (IAssign v Nothing e) = pretty v <+> pretty (ldAssignOp desc) <+> printE e
    go (IAssign v (Just _) e) = pretty v <+> pretty (ldAssignOp desc) <+> printE e
    go (IMapList resultVar _ iterVar collection bodyStmts yieldExpr) =
      case ldMapStyle desc of
        LoopAppend ->
          vsep
            [ pretty resultVar <+> pretty (ldAssignOp desc) <+> "[]"
            , nest
                4
                ( vsep
                    ( ("for" <+> pretty iterVar <+> "in" <+> printE collection <> ":")
                        : map go bodyStmts
                        ++ [pretty resultVar <> ".append(" <> printE yieldExpr <> ")"]
                    )
                )
            ]
        ApplyCallback ->
          block
            4
            ( pretty resultVar <+> pretty (ldAssignOp desc) <+> "lapply("
                <> printE collection
                <> "," <+> "function("
                <> pretty iterVar
                <> ")"
            )
            (vsep (map go bodyStmts ++ [printE yieldExpr]))
            <> ")"
        ListComprehension ->
          vsep
            [ pretty resultVar <+> pretty (ldAssignOp desc) <+> "["
                <> printE yieldExpr
                  <+> "for"
                  <+> pretty iterVar
                  <+> "in"
                  <+> printE collection
                <> "]"
            ]
    go (IReturn e) = pretty $ substituteT (ldReturnTemplate desc) [("expr", render (printE e))]
    go (IExprStmt e) = printE e
    go (IIf resultVar _ condExpr thenStmts thenExpr elseStmts elseExpr) =
      case ldBlockStyle desc of
        IndentBlock ->
          vsep
            [ pretty resultVar <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc)
            , nest 4 (vsep ("if" <+> printE condExpr <> ":" : map go thenStmts ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE thenExpr]))
            , nest 4 (vsep ("else:" : map go elseStmts ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE elseExpr]))
            ]
        BraceBlock ->
          vsep
            [ pretty resultVar <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc) <> ";"
            , "if" <+> parens (printE condExpr) <+> "{"
            , indent 4 (vsep (map go thenStmts ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE thenExpr <> ";"]))
            , "} else {"
            , indent 4 (vsep (map go elseStmts ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE elseExpr <> ";"]))
            , "}"
            ]
    go (IIfNotNull resultVar _ source unwrapVar _ bodyStmts bodyExpr) =
      let srcVar = unwrapVar <> "_src"
          srcDoc = pretty srcVar
          srcBind = srcDoc <+> pretty (ldAssignOp desc) <+> printE source
          condDoc = pretty $ substituteT (ldNullCheckTemplate desc) [("expr", render srcDoc)]
          bindUnwrap = pretty unwrapVar <+> pretty (ldAssignOp desc) <+> srcDoc
       in case ldBlockStyle desc of
            IndentBlock ->
              vsep
                [ srcBind
                , pretty resultVar <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc)
                , nest 4
                    ( vsep
                        ( ("if" <+> condDoc <> ":")
                            : bindUnwrap
                            : map go bodyStmts
                            ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE bodyExpr]
                        )
                    )
                ]
            BraceBlock ->
              vsep
                [ srcBind <> ";"
                , pretty resultVar <+> pretty (ldAssignOp desc) <+> pretty (ldNullLiteral desc) <> ";"
                , "if" <+> parens condDoc <+> "{"
                , indent 4 (vsep (bindUnwrap <> ";" : map go bodyStmts ++ [pretty resultVar <+> pretty (ldAssignOp desc) <+> printE bodyExpr <> ";"]))
                , "}"
                ]
    go (IFunDef _ _ _ _) = error "IFunDef not yet implemented for generic printer"

-- | Assemble a complete pool file from descriptor, template, and IProgram
printProgram :: LangDescriptor -> IProgram -> MDoc
printProgram desc prog =
  format
    (ldPoolTemplate desc)
    (ldBreakMarker desc)
    sections
  where
    -- Four sections fill the template's four `<<<BREAK>>>` markers in order:
    -- (1) module-top preamble + data tables, (2) the user includes -- which
    -- interpreted templates place inside a deferred post-fork loader, (3)
    -- manifolds, (4) dispatch.
    sections =
      [ vsep (map pretty (ipSources prog) ++ [schemaTableInit, closureSchemaInit] ++ map pretty (ipWireConverters prog) ++ [closureTableInit, stageTableInit])
      , vsep (map pretty (ipIncludes prog))
      , vsep (map pretty (ipManifolds prog) ++ logRebindings)
      , templateDispatch
      ]

    -- Per-closure captured-argument schemas, keyed by manifold id. Consulted by
    -- the pool's reify helper to serialize each captured value when a closure
    -- crosses a language boundary. Emitted only for languages that support
    -- producing crossing closures (a non-empty 'ldClosureRegisterEntry').
    closureTableInit
      | T.null (ldClosureRegisterEntry desc) = mempty
      | Map.null (ipClosureTable prog) = mempty
      | otherwise =
          vsep $
            pretty (ldClosureTableHeader desc)
              : [ pretty $
                    substituteT
                      (ldClosureTableEntry desc)
                      [ ("mid", T.pack (show mid))
                      , ("caps", render (closureLangList (map pretty caps)))
                      , ("bnds", render (closureLangList (map pretty bnds)))
                      ]
                | (mid, (caps, bnds, _)) <- Map.toAscList (ipClosureTable prog)
                ]

    -- The stage table ('StageEntry'): flat mid -> (context size, stage
    -- point, stage mid).
    stageEntries = [(f, [n, k, st]) | (f, StageEntry n k st) <- Map.toAscList (ipStageTable prog)]
    stageTableInit = case ldListStyle desc of
      BracketList ->
        "mlc_stage_table = {"
          <> hsep (punctuate "," [pretty f <> ": " <> tupled (map pretty xs) | (f, xs) <- stageEntries])
          <> "}"
      _ ->
        "mlc_stage_table <- list("
          <> hsep (punctuate "," [dquotes (pretty f) <> " = c" <> tupled (map (\x -> pretty x <> "L") xs) | (f, xs) <- stageEntries])
          <> ")"

    -- Render a list literal of schema strings in the language's own style
    -- (Python brackets vs the generic list function), for the closure table and
    -- registration entries.
    closureLangList xs = case ldListStyle desc of
      BracketList -> list xs
      _ -> pretty (ldGenericListFn desc) <> tupled xs

    -- Force-register each closure manifold in the local dispatch table so a
    -- boundary-crossing closure can be applied by a foreign pool via
    -- foreign_call on its manifold id. Emitted after the dispatch table is
    -- defined (in 'templateDispatch') so the entries are available.
    closureRegistrations
      | T.null (ldClosureRegisterEntry desc) = mempty
      | Map.null (ipClosureTable prog) = mempty
      | otherwise =
          vsep
            [ pretty $
                substituteT
                  (ldClosureRegisterEntry desc)
                  [ ("mid", T.pack (show mid))
                  , ("args", render (closureLangList (map pretty (caps <> bnds))))
                  , ("res", res)
                  ]
            | (mid, (caps, bnds, res)) <- Map.toAscList (ipClosureTable prog)
            ]

    -- Rebind each labeled manifold function name to a logging shim. Placed
    -- immediately after the manifold definitions so any later reference
    -- (other manifolds calling this one, the dispatch table, partials
    -- passed into higher-order stdlib functions) resolves to the wrapped
    -- version. The shim is the per-language @__mlc_wrap_log@ helper; the
    -- three template strings are passed as arguments and the helper
    -- formats them on emission with the runtime values for @{date}@,
    -- @{runtime}@, and @{id}@. A fifth argument carries the benchmark
    -- identity when the label is measured, or the language's null when
    -- it is not.
    logRebindings :: [MDoc]
    logRebindings
      | T.null (ldLogWrap desc) = []
      | otherwise =
          [ manifoldName desc i <+> pretty (ldAssignOp desc) <+> wrapFn desc
              <> tupled
                [ quoteString (renderedGroup tmpl)
                , quoteOrNone (renderedStart tmpl)
                , quoteOrNone (renderedPass tmpl)
                , quoteOrNone (renderedFail tmpl)
                , quoteOrNone (renderedBenchKey tmpl)
                , manifoldName desc i
                ]
          | (i, tmpl) <- Map.toAscList (ipLogTemplates prog)
          ]

    -- The wrap helper varies per language (Python: @__mlc_wrap_log@; R:
    -- @.__morloc$.mlc_wrap_log@). The 'ldLogWrap' field carries the helper as
    -- generated code refers to it; an empty string opts the language out of
    -- logging.
    wrapFn :: LangDescriptor -> MDoc
    wrapFn d = pretty (ldLogWrap d)

    quoteOrNone :: Maybe Text -> MDoc
    quoteOrNone Nothing = pretty (ldNullLiteral desc)
    quoteOrNone (Just t) = dquotes (pretty (escapeQuotes "\"" "\\\"" (escapeStringLit t)))

    -- Always-present string (e.g. the label group name). Empty strings
    -- render as a normal "" literal; downstream pool helpers treat
    -- empty as "skip the per-label tee".
    quoteString :: Text -> MDoc
    quoteString t = dquotes (pretty (escapeQuotes "\"" "\\\"" (escapeStringLit t)))

    closureSchemaInit
      | T.null (ldClosureRegisterEntry desc) = mempty
      | otherwise = "mlc_closure_schema" <+> pretty (ldAssignOp desc) <+> genericSchemaRef desc closureSchemaId

    schemaTableInit
      | null (ipSchemaTable prog) = mempty
      | T.null (ldSchemaTableFn desc) =
          "mlc_schema_table = " <> langList [dquotes (pretty c) | (c, _) <- ipSchemaTable prog]
      | otherwise =
          "mlc_schema_table = " <> pretty (ldSchemaTableFn desc)
            <> parens (langList [pair [dquotes (pretty c), maybe (pretty (ldNullLiteral desc)) (dquotes . pretty) g] | (c, g) <- ipSchemaTable prog])

    langList entries = case ldListStyle desc of
      BracketList -> list entries
      _ -> pretty (ldGenericListFn desc) <> tupled entries

    pair entries = case ldListStyle desc of
      BracketList -> tupled entries
      _ -> pretty (ldGenericListFn desc) <> tupled entries

    templateDispatch = vsep [localD, remoteD, closureRegistrations]
      where
        renderEntry :: Text -> DispatchEntry -> MDoc
        renderEntry entryTmpl (DispatchEntry i _ _) =
          pretty $
            substituteT entryTmpl [("mid", T.pack (show i)), ("name", render (manifoldName desc i))]

        localD =
          let hdr = ldDispatchLocalHeader desc
              entryTmpl = ldDispatchLocalEntry desc
              ftr = ldDispatchLocalFooter desc
              entries = map (renderEntry entryTmpl) (ipLocalDispatch prog)
           in if T.null hdr && T.null entryTmpl
                then mempty
                else
                  align . vsep $
                    filter
                      (not . isEmpty)
                      [ pretty hdr
                      , vsep entries
                      , pretty ftr
                      ]

        remoteD =
          let hdr = ldDispatchRemoteHeader desc
              entryTmpl = ldDispatchRemoteEntry desc
              ftr = ldDispatchRemoteFooter desc
              entries = map (renderEntry entryTmpl) (ipRemoteDispatch prog)
           in if T.null hdr && T.null entryTmpl
                then mempty
                else
                  align . vsep $
                    filter
                      (not . isEmpty)
                      [ pretty hdr
                      , vsep entries
                      , pretty ftr
                      ]

    isEmpty d = T.null (render d)

-- | Generic pattern evaluation
genericEvalPattern :: LangDescriptor -> TypeF -> Maybe TypeF -> PatApp MDoc -> MDoc
genericEvalPattern desc _ _ (PatText firstStr xs) =
  case ldPatternStyle desc of
    FStringPattern ->
      let qt = pretty (ldQuoteTerminator desc)
          esc = escapeQuotes (ldQuoteTerminator desc) (ldQuoteTerminatorEsc desc) . escapeStringLit
      in "f" <> qt <> hcat (pretty (esc firstStr) : [("{" <> x <> "}" <> pretty (esc s)) | (x, s) <- xs]) <> qt
    ConcatCall ->
      let qt = ldQuoteTerminator desc
          esc = escapeQuotes qt (ldQuoteTerminatorEsc desc) . escapeStringLit
          wrap t = pretty qt <> pretty t <> pretty qt
      in pretty (ldConcatFn desc)
        <> tupled (wrap (esc firstStr) : concat [[x, wrap (esc s)] | (x, s) <- xs])
-- getters (always have exactly one argument)
genericEvalPattern desc _ recv (PatGet (ungroup -> [ss]) [] m) =
  hcat (m : writeTypedSelector desc recv ss)
genericEvalPattern desc _ recv (PatGet (ungroup -> sss) [] m) =
  case ldTupleConstructor desc of
    "" -> tupled [hcat (m : writeTypedSelector desc recv ss) | ss <- sss]
    name -> pretty name <> tupled [hcat (m : writeTypedSelector desc recv ss) | ss <- sss]
-- PatternStruct with bracket steps inside the Selector. App args
-- are [bracket_bounds..., receiver] (DFS order, last is receiver).
-- Walks the Selector recursively, threading the bracket-args list
-- through siblings, and emits per-step native code: field access for
-- field steps, language-native bracket syntax (or morloc_at/slice
-- helper) for bracket steps. Multi-sibling groups produce a tuple.
genericEvalPattern desc _ _ (PatGet s bracketArgs receiver) =
  fst (walkGenericSelectorBrackets desc receiver bracketArgs s)
-- setters
genericEvalPattern desc t0 _ (PatSet s0 m0 xs0) =
  patternSetter makeTuple makeRecord accessTuple accessRecord (\_ _ v -> v) keep m0 t0 s0 (toList xs0)
  where
    -- dynamically-typed members copy by value at the runtime level, so an
    -- unchanged leaf needs no explicit clone
    keep _ _ _ v = v

    makeTuple _ xs = case ldTupleConstructor desc of
      "" -> tupled xs
      name -> pretty name <> tupled xs

    makeRecord t fields =
      let cname = case t of
            NamF _ (FV _ c) _ _ -> c
            _ -> CV ""
       in genericRecordCtor desc cname [(pretty k, x) | ((k, _), x) <- fields]

    accessTuple _ m i = case ldIndexStyle desc of
      ZeroBracket -> m <> "[" <> pretty i <> "]"
      OneBracket -> m <> "[" <> pretty (i + 1) <> "]"
      OneDoubleBracket -> m <> "[[" <> pretty (i + 1) <> "]]"

    accessRecord (NamF o (FV _ cname) _ _) d k =
      genericRecordAccessor desc o cname d (pretty k)
    accessRecord t _ _ = error $ "Invalid record type: " <> show t
-- Bracket index: receiver[index]. Emits native indexing syntax per
-- language. Args are [index, receiver].
genericEvalPattern desc _ _ (PatIndex i m) =
  case ldIndexStyle desc of
    ZeroBracket -> m <> "[" <> i <> "]"
    OneBracket -> m <> "[(" <> i <> ") + 1]"
    OneDoubleBracket -> m <> "[[(" <> i <> ") + 1]]"
-- Bracket slice: receiver[start:stop:step]. For now uses native Python-style
-- slicing where the language supports it. Args are [start, stop, step, receiver].
-- start/stop/step may be Null (rendered as a language-specific null).
genericEvalPattern desc _ _ (PatSlice start stop step m) =
  case ldIndexStyle desc of
    ZeroBracket -> m <> "[" <> start <> ":" <> stop <> ":" <> step <> "]"
    -- Non-zero-based languages (R) don't have native Python-style step
    -- slicing. Emit a fallback that will need a runtime helper.
    _ -> "morloc_slice" <> tupled [start, stop, step, m]

-- | A getter's steps, each a field read by attribute where the record at
-- that step is a generated class (GEN-11) and by the language's key access
-- otherwise. Where a step's type is unknown the key access is used, which
-- a generated class also answers.
writeTypedSelector :: LangDescriptor -> Maybe TypeF -> [Either Int Text] -> [MDoc]
writeTypedSelector _ _ [] = []
writeTypedSelector desc t (s : ss) = case (s, t) of
  (Right k, Just (NamF _ (FV _ (CV c)) _ rs))
    | Map.member c (ldGeneratedClasses desc) -> ("." <> pretty k) : writeTypedSelector desc (lookup (Key k) rs) ss
    | otherwise -> writeSelector desc s : writeTypedSelector desc (lookup (Key k) rs) ss
  (Left i, Just (AppF _ args)) -> writeSelector desc s : writeTypedSelector desc (nth i (tyArgs args)) ss
  _ -> writeSelector desc s : writeTypedSelector desc Nothing ss
  where
    nth i xs = case drop i xs of
      (x : _) -> Just x
      [] -> Nothing

writeSelector :: LangDescriptor -> Either Int Text -> MDoc
writeSelector desc (Right k) = case ldKeyAccess desc of
  "double_bracket" -> "[[" <> dquotes (pretty k) <> "]]"
  _ -> "[" <> dquotes (pretty k) <> "]"
writeSelector desc (Left i) = case ldIndexStyle desc of
  ZeroBracket -> "[" <> pretty i <> "]"
  OneBracket -> "[" <> pretty (i + 1) <> "]"
  OneDoubleBracket -> "[[" <> pretty (i + 1) <> "]]"

-- | Walk a 'Selector' that may contain bracket steps, emitting
-- per-step native source code for a dynamically-typed member driven by
-- its 'LangDescriptor'. See 'walkSelectorBrackets'.
walkGenericSelectorBrackets :: LangDescriptor -> MDoc -> [MDoc] -> Selector -> (MDoc, [MDoc])
walkGenericSelectorBrackets desc =
  walkSelectorBrackets
    (\rcv k -> rcv <> writeSelector desc (Right k))
    (\rcv i -> rcv <> writeSelector desc (Left i))
    (\idx rcv -> case ldIndexStyle desc of
        ZeroBracket -> rcv <> "[" <> idx <> "]"
        OneBracket -> rcv <> "[(" <> idx <> ") + 1]"
        OneDoubleBracket -> rcv <> "[[(" <> idx <> ") + 1]]")
    (\start stop step rcv -> case ldIndexStyle desc of
        ZeroBracket -> rcv <> "[" <> start <> ":" <> stop <> ":" <> step <> "]"
        _ -> "morloc_slice" <> tupled [start, stop, step, rcv])
    (\results -> case ldTupleConstructor desc of
        "" -> tupled results
        name -> pretty name <> tupled results)
-- | A wire codec as the language's runtime reads it: a schema string for
-- a value, or a closure codec (the closure tuple's schema, its arguments'
-- codecs, its result's codec) for a function value, applied recursively so
-- a function whose result is a suspension is described all the way down.
-- | Whether a value of this wire form is converted on its way to and from
-- the wire: it holds a value of a type with a packer.
needsWireConversion :: SerialAST -> Bool
needsWireConversion s = case s of
  SerialClosure _ _ -> False
  _ -> not (null [() | SerialPack _ _ <- Serial.serialSubtrees s])

-- | The name of the generated function converting a value of this wire form
-- to (@to@) or from (@from@) the wire.
wireConverterName :: Text -> SerialAST -> MDoc
wireConverterName dir s = pretty ("mlc_wire_" <> dir <> "_" <> PH.hashText (MT.pack (show s)))

-- | The wire forms whose codecs convert their values: those a closure
-- captures, takes or returns, at any depth, that hold a packed value.
wireCodecAsts :: [SerialAST] -> [SerialAST]
wireCodecAsts roots = nubOrdOn show (filter needsWireConversion (Serial.wireRoots roots))

-- | Every wire form the program's manifolds serialize or deserialize.
programSerialAsts :: [SerialManifold] -> [SerialAST]
programSerialAsts = concatMap (MM.runIdentity . foldSerialManifoldM fm)
  where
    fm =
      defaultValue
        { opSerialExprM = \e -> return $ case e of
            SerializeS_ s xs -> s : xs
            _ -> foldlSE (<>) [] e
        , opNativeExprM = \e -> return $ case e of
            DeserializeN_ _ s xs -> s : xs
            WireToNativeN_ _ s _ _ xss -> s : concat xss
            NativeToWireN_ _ s xs -> s : xs
            _ -> foldlNE (<>) [] e
        }

-- | The two functions a wire codec calls: one turns a native value into its
-- wire form (packers applied, closures reified), the other the reverse.
wireConverter :: LangDescriptor -> LowerConfig IndexM -> SerialAST -> IndexM MDoc
wireConverter desc cfg s = do
  (toStmts, toExpr) <- nativeToWire cfg WireReturned "v" s
  (fromExpr, fromStmts) <- wireToNative cfg "w" s
  return (vsep [def (wireConverterName "to" s) "v" toStmts toExpr, def (wireConverterName "from" s) "w" fromStmts fromExpr])
  where
    def name arg stmts e =
      let header = pretty (substituteT (ldFuncDefHeader desc) [("name", render name), ("args", arg)])
          body = map (genericPrintStmt desc) stmts <> [pretty (substituteT (ldReturnTemplate desc) [("expr", render (genericPrintExpr desc e))])]
          scope = substituteT (ldWireConverterScope desc) [("name", render name)]
          defn = case ldBlockStyle desc of
            IndentBlock -> nest 4 (vsep (header : body))
            BraceBlock -> block 4 header (vsep body)
       in if T.null scope then defn else vsep [defn, pretty scope]

codecDoc :: LangDescriptor -> SerialAST -> IndexM MDoc
codecDoc desc s@(SerialClosure ins out) = do
  sch <- schemaRefOf desc s
  args <- mapM (codecDoc desc) ins
  res <- codecDoc desc out
  return (pool desc "mlc_closure_codec" <> tupled [sch, codecList desc args, res])
codecDoc desc s
  | needsWireConversion s = do
      sch <- schemaRefOf desc s
      return (pool desc "mlc_wire_codec" <> tupled [sch, wireConverterName "to" s, wireConverterName "from" s])
  | otherwise = schemaRefOf desc s

-- | The pool's schema table entry of a tree's wire schema.
schemaRefOf :: LangDescriptor -> SerialAST -> IndexM MDoc
schemaRefOf desc s =
  genericSchemaRef desc
    <$> either (\e -> recordSchemaFault e >> return 0) registerSchemaIndex (Serial.wireSchemaOf s)

-- | The table entry 'mlc_closure_schema' names in a language that produces
-- crossing closures.
closureSchemaId :: Int
closureSchemaId = 0

-- | Register the closure tuple's schema as the table's first entry, in a
-- language that produces crossing closures.
registerClosureSchema :: HasCallStack => LangDescriptor -> IndexM ()
registerClosureSchema desc
  | T.null (ldClosureRegisterEntry desc) = return ()
  | otherwise = case Serial.wireSchemaOf Serial.closureTuple of
      Left e -> recordSchemaFault e
      Right ws -> do
        sid <- registerSchemaIndex ws
        when (sid /= closureSchemaId) $
          recordSchemaFault (Fault Nothing (MM.compilerBugMsg callStack ("the closure tuple schema is table entry" <+> pretty sid)))

-- | A name the pool runtime defines, as generated code refers to it.
pool :: LangDescriptor -> Text -> MDoc
pool desc name = pretty (ldPoolQualifier desc <> name)

-- | A list of codecs in the language's own list style.
codecList :: LangDescriptor -> [MDoc] -> MDoc
codecList desc xs = case ldListStyle desc of
  BracketList -> list xs
  _ -> pretty (ldGenericListFn desc) <> tupled xs

-- | The closure table entry of one manifold, rendered: captured codecs,
-- bound codecs, result codec.
renderClosureCodecs :: LangDescriptor -> ([SerialAST], [SerialAST], SerialAST) -> IndexM ([Text], [Text], Text)
renderClosureCodecs desc (caps, bnds, res) = do
  cs <- mapM (fmap render . codecDoc desc) caps
  bs <- mapM (fmap render . codecDoc desc) bnds
  r <- render <$> codecDoc desc res
  return (cs, bs, r)

