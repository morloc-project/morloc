{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.LanguageDescriptor
Description : Language descriptor for generic code generation
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Defines a descriptor format that captures the syntactic differences between
dynamically-typed interpreted languages. Used by the generic translator to
generate pool code without language-specific Haskell modules.
-}
module Morloc.CodeGenerator.LanguageDescriptor
  ( LangDescriptor (..)
  , IndexStyle (..)
  , FieldAccessStyle (..)
  , BlockStyle (..)
  , MapStyle (..)
  , ListStyle (..)
  , PatternStyle (..)
  , SourceHook (..)
  , loadLangDescriptor
  , loadLangDescriptorFromText
  , defaultLangDescriptor
  , matchNamePattern
  , declaredNamePatterns
  , declaredReservedPrefixes
  , declaredReservedNames
  , declaredManifoldPrefix
  , SourceRules (..)
  , declaredSourceRules
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Y
import qualified Morloc.LangRegistry as LR
import GHC.Generics (Generic)
import qualified Text.Parsec as P

-- | How to access tuple/list elements by index
data IndexStyle
  = ZeroBracket -- e[i]     (Python, JS, Lua)
  | OneBracket -- e[i+1]   (R-like with [], 1-indexed)
  | OneDoubleBracket -- e[[i+1]] (R with [[]], 1-indexed)
  deriving (Eq, Show, Generic)

-- | How to access record fields
data FieldAccessStyle
  = DotAccess -- e.field  (Python, JS)
  | DollarAccess -- e$field  (R)
  deriving (Eq, Show, Generic)

-- | Block structure for function definitions
data BlockStyle
  = IndentBlock -- Python-style: header + indented body
  | BraceBlock -- R/JS-style: header { body }
  deriving (Eq, Show, Generic)

-- | List iteration / map style
data MapStyle
  = LoopAppend -- for x in col: result.append(...)
  | ApplyCallback -- lapply(col, function(x) ...)
  | ListComprehension -- [body for x in col]
  deriving (Eq, Show, Generic)

-- | List constructor style
data ListStyle
  = BracketList -- [a, b, c]
  | FunctionCallList -- list(a, b, c)
  | TypeDependentList -- c(a,b) for atomic types, list(a,b) for complex
  deriving (Eq, Show, Generic)

-- | String interpolation / pattern style
data PatternStyle
  = FStringPattern -- f"prefix{var}suffix"
  | ConcatCall -- paste0("prefix", var, "suffix") or string(...)
  deriving (Eq, Show, Generic)

-- | A build step run for each file the language sources (SRC-7). In both,
-- @{{path}}@, @{{dir}}@ and @{{stem}}@ name the file, its directory and its
-- name without extension.
data SourceHook
  = -- | Delete the files matching a path; @*@ is allowed in its last component.
    HookRemove Text
  | -- | A shell command that fails the build on a non-zero exit, run only when
    -- the build parameter @<lang>:check=on@ is given.
    HookCheck Text
  deriving (Eq, Show, Generic)

instance Y.FromJSON SourceHook where
  parseJSON = Y.withObject "SourceHook" $ \obj -> case KM.toList obj of
    [(k, Y.String v)]
      | k == AesonKey.fromText "remove" -> pure (HookRemove v)
      | k == AesonKey.fromText "check" -> pure (HookCheck v)
    _ -> fail "a build hook is one of {remove: PATH} or {check: COMMAND}"

-- | Complete language descriptor
data LangDescriptor = LangDescriptor
  { -- Identity
    ldName :: !Text
  , ldExtension :: !String
  , -- Anchored regex (subset) a sourced *identifier* must match in this
    -- language; emitted verbatim. Empty = no check.
    ldNamePattern :: !Text
  , -- Anchored regex (subset) a sourced *operator* symbol must match
    -- (e.g. "+", "//"); operator vs identifier is decided by the symbol,
    -- so "foo" and "+" are valid but "foo+" matches neither. Empty = no
    -- check.
    ldOperatorPattern :: !Text
  , -- Literals
    ldBoolTrue :: !Text
  , ldBoolFalse :: !Text
  , ldNullLiteral :: !Text
  , -- Predicate template for "the expression is not null", with {{expr}}
    -- placeholder. Used by IIfNotNull when lifting an inner transformation
    -- through an Optional. Examples: "{{expr}} is not None" (Python),
    -- "!is.null({{expr}})" (R). C++ handles its own form in CppPrinter.
    ldNullCheckTemplate :: !Text
  , -- The length of a list, with {{expr}} placeholder: "len({{expr}})"
    -- (Python), "length({{expr}})" (R). Used by list patterns. Empty means
    -- the language cannot match a list pattern.
    ldListLengthTemplate :: !Text
  , -- Non-finite Real literals: idiomatic source-level expressions for
    -- +Inf, -Inf, and NaN in the target language. Used by IRealLit
    -- printing when the literal payload is non-finite.
    ldRealPosInf :: !Text
  , ldRealNegInf :: !Text
  , ldRealNaN :: !Text
  , -- Constructors
    ldListStyle :: !ListStyle
  , ldTupleConstructor :: !Text -- "tuple" or "list" or ""
  , ldRecordConstructor :: !Text -- "dict" or "OrderedDict" or "list"
  , -- Access styles
    ldIndexStyle :: !IndexStyle
  , ldKeyAccess :: !Text -- "bracket" -> e["k"], "double_bracket" -> e[["k"]]
  , ldFieldAccess :: !FieldAccessStyle
  , -- Serialize/deserialize function names
    ldSerializeFn :: !Text -- "morloc.put_value" or ".__morloc$morloc_put_value"
  , ldDeserializeFn :: !Text -- "morloc.get_value" or ".__morloc$morloc_get_value"
  , ldReleasePacketFn :: !Text -- "morloc.release_packet_shm" or equivalent
  , ldOwnedArgFn :: !Text -- wraps a packet made for one call's argument list so it is released once the call returns; "" where the language cannot scope it
  , -- Intrinsic function prefix (for mlc_show, mlc_hash, etc.)
    ldIntrinsicPrefix :: !Text -- "morloc." or "morloc_" or "MorlocRuntime."
  , -- Prefix for codegen-emitted helper variable names. Used to keep
    -- internal vars (cache wraps, log shims, etc.) out of any source
    -- namespace a user might claim. Languages that forbid leading
    -- underscore in identifiers (R) use a leading dot instead.
    ldHelperVarPrefix :: !Text -- "__morloc_" for Python/C++, ".morloc_" for R
  , -- Foreign call template
    ldForeignCallFn :: !Text -- "morloc.foreign_call" or ".__morloc$morloc_foreign_call"
  , ldForeignCallIntSuffix :: !Text -- "L" for R, "" for others
  , ldIntLiteralSuffix :: !Text -- "L" for R, "" for others
  , ldIntLiteralSuffixLimit :: !(Maybe Integer)
    -- ^ The suffix is written only on a literal whose magnitude is at most
    -- this (R: 2147483647, since an R integer is 32-bit and its minimum is NA)
  , ldIntLiteralPlainTypes :: ![Text]
    -- ^ Concrete types whose integer literals never take the suffix
    -- (R: "numeric", which is a double)
  , ldIntLiteralWide :: !(Map.Map Text Text)
    -- ^ Concrete type -> template for a literal that takes no suffix, with
    -- {{n}} for its digits (R: bit64 -> bit64::as.integer64("{{n}}"))
  , -- Remote call
    ldRemoteCallFn :: !Text -- "morloc.remote_call" or ".__morloc$morloc_remote_call"
  , -- Record access
    ldDictStyleRecords :: !Bool -- True: NamRecord/dict use bracket access, others use dot (Python)
  , ldEnumLitByName :: !Bool
    -- ^ How a `data` constructor is written as a value. True: by NAME, as
    -- R does, where an enum is a factor and a factor compares equal to its
    -- level label. False: by TAG, as Python does, where the runtime hands
    -- the pool a plain int and the ordinal is the value.
  , -- Import syntax
    ldQualifiedImports :: !Bool -- True: qualify source names with module path (Python)
  , -- Pool template
    ldPoolTemplate :: !Text -- pool template content
  , ldBreakMarker :: !Text -- "# <<<BREAK>>>"
  , ldCommentMarker :: !Text -- "#" or "//" or "--"
  , -- Execution
    ldRunCommand :: ![Text] -- command to run pool, e.g. ["python3"]
  , ldIsCompiled :: !Bool
  , -- NUL-in-Str policy. False means the morloc runtime rejects any
    -- attempt to send a Str containing an interior NUL byte across the
    -- boundary into a pool of this language. Languages whose native
    -- string type is length-prefixed (Python, C++) set this to
    -- True; languages where strings are NUL-terminated by convention
    -- (C) or whose stdlib refuses NUL strings (R) set it to False.
    ldAllowStringNull :: !Bool
  , -- True when the language passes an argument unevaluated and runs it only
    -- when the callee first reads it (R's promises). Morloc calls by value,
    -- so each computed argument is bound to a local before its call.
    ldLazyArgs :: !Bool
  , -- FORK-17: a call of user code with the fork check around it, the call
    -- written as $CALL; empty when the pool checks some other way.
    ldForkCheck :: !Text
  , -- Converter from an Arrow record batch to a module's mapped table type
    ldTableImportFn :: !(Maybe Text) -- e.g. "mlc_table_import"
  , -- The program's generated record classes (GEN-11): qualified name to
    -- kind ("dataclass" or "pydantic"). Set by the compiler, never by lang.yaml.
    ldGeneratedClasses :: !(Map.Map Text Text)
  , -- Build steps run per sourced file (lang.yaml @build: per_source:@)
    ldSourceHooks :: ![SourceHook]
  , -- == Template fields (Layer 1 & 2) ==

    -- Assignment
    ldAssignOp :: !Text -- "=" or "<-"
  , ldAndOp :: !Text -- the short-circuit and: "and" or "&&"
  , ldOrOp :: !Text -- the short-circuit or: "or" or "||"
  , ldNotOp :: !Text -- boolean negation: "not" or "!"
  , ldContinueStmt :: !Text -- next iteration of a loop: "continue" or "next"
  , -- Lambda
    ldLambdaTemplate :: !Text -- e.g. "lambda {{args}}: {{body}}"
  , -- Do-block (effect wrapper)
    ldDoBlockExpr :: !Text -- e.g. "(lambda: {{expr}})"
  , ldDoBlockBlock :: !Text -- e.g. "function(){\n{{body}}\n}" or "" for pass-through
  , -- Partial application
    ldPartialTemplate :: !Text -- e.g. "functools.partial({{fn_with_context}})"
  , ldPassTemplate :: !Text
    -- ^ A manifold function used as a value with nothing captured.
    -- Substitutions: {{fn}} (the manifold name) and {{mid}} (its index), so
    -- a language that cannot introspect its functions (R) can tag the value
    -- for later reification.
  , -- Import
    ldSourcedNameTemplate :: !Text
    -- ^ Binds {{alias}} to what the sourced file numbered {{index}} calls
    -- {{name}}, for a language whose sourced files each keep their own names.
    -- Empty where a sourced name is used as it is.
  , ldBuiltinOperators :: ![Text]
    -- ^ With 'ldSourcedNameTemplate', the operators of the language itself:
    -- written infix, and bound to themselves, which the pool checks.
  , ldImportTemplate :: !Text -- e.g. "{{namespace}} = importlib.import_module(\"{{module_path}}\")"
  , -- Socket path
    ldSocketPathTemplate :: !Text -- e.g. "_mlc_socket_paths[{{socket}}]"
  , -- Resource packing for remote calls
    ldResourcePackTemplate :: !Text -- e.g. "struct.pack('iiii', {{mem}}, {{time}}, {{cpus}}, {{gpus}})"
  , -- Return statement
    ldReturnTemplate :: !Text -- e.g. "return({{expr}})"
  , -- Function definition
    ldFuncDefHeader :: !Text -- e.g. "def {{name}}({{args}}):"
  , ldManifoldPrefix :: !Text
    -- ^ A manifold's function is this prefix followed by its id.
  , ldReservedPrefixes :: ![Text]
    -- ^ Prefixes no sourced name may start with.
  , ldPoolQualifier :: !Text
    -- ^ Prepended to a name the pool runtime defines where generated code
    -- refers to it (R: the runtime's environment).
  , ldBuiltinQualifier :: !Text
    -- ^ Prepended to a source with no file (a builtin), so it cannot resolve
    -- to a name the pool defines (Python: its `builtins` module).
  , ldKeywords :: ![Text]
    -- ^ Words of the language that are not names; no source may be named
    -- by one.
  , ldBlockStyle :: !BlockStyle
  , ldFrameLabelStmt :: !Text
    -- ^ Written after a named function's definition, for a language that
    -- reads its trace from the call stack (EMIT-3): {{fname}} the generated
    -- function, {{label}} its trace label. Empty for none.
  , -- Pattern/string interpolation support
    ldPatternStyle :: !PatternStyle
  , ldConcatFn :: !Text -- For ConcatCall: "paste0", "string"
  , ldQuoteTerminator :: !Text -- String delimiter: "\"" for R/C++, "\"\"\"" for Python
  , ldQuoteTerminatorEsc :: !Text -- Escaped form: "\\\"" for R/C++, "\\\"\\\"\\\"" for Python
  , -- List constructor support
    ldAtomicTypes :: ![Text] -- For TypeDependentList: ["integer", "numeric", ...]
  , ldAtomicListFn :: !Text -- For TypeDependentList: "c"
  , ldGenericListFn :: !Text -- For FunctionCallList/TypeDependentList: "list"
  , -- Map iteration style (kept as enum - needs different code structure)
    ldMapStyle :: !MapStyle
  , -- String literal type map: concrete type -> literal prefix
    -- e.g. {"bytes": "b"} for Python (b"hello"), empty for C++/R
    ldStrLiteralMap :: !(Map.Map Text Text)
  , -- Dispatch table templates
    ldDispatchLocalHeader :: !Text -- e.g. "dispatch = {"
  , ldDispatchLocalEntry :: !Text -- e.g. "    {{mid}}: {{name}},"
  , ldDispatchLocalFooter :: !Text -- e.g. "}"
  , ldDispatchRemoteHeader :: !Text -- e.g. "remote_dispatch = {"
  , ldDispatchRemoteEntry :: !Text -- e.g. "    {{mid}}: {{name}},"
  , ldDispatchRemoteFooter :: !Text -- e.g. "}"
  , ldLogWrap :: !Text
    -- ^ Wrap a dispatch entry's callable expression for per-label logging.
    -- Substitutions: {{label}} (the label string literal value) and {{inner}}
    -- (the unwrapped callable expression, including any "_remote" suffix).
    -- Empty disables wrapping. Example for Python:
    -- @"__mlc_log(\"{{label}}\", {{inner}})"@.
  , ldClosureRegisterEntry :: !Text
    -- ^ Per-closure force-registration statement, giving each defunctionalized
    -- closure a home-pool dispatch entry so a boundary-crossing closure can be
    -- called back via @foreign_call@ on its manifold id. Substitutions:
    -- {{mid}} (manifold id), {{args}} (list literal of the full argument
    -- schema strings, captured ++ bound), {{res}} (result schema string).
    -- Empty means the language does not yet support producing crossing
    -- closures, and no closure table is emitted. Example for Python:
    -- @"dispatch[{{mid}}] = mlc_make_closure_dispatch({{mid}}, {{args}}, {{res}})"@.
  , ldClosureTableHeader :: !Text
    -- ^ Statement that initializes the per-pool @mlc_closure_table@ (mid ->
    -- captured-argument schemas), consulted by the reify helper. Emitted once
    -- before the per-closure entries; empty where the pool template
    -- initializes the table (R). Example Python: @"mlc_closure_table = {}"@.
  , ldClosureTableEntry :: !Text
    -- ^ Per-closure entry populating @mlc_closure_table@. Substitutions: {{mid}}
    -- and {{caps}} (list literal of the captured-argument schema strings).
    -- Example Python: @"mlc_closure_table[{{mid}}] = {{caps}}"@; R:
    -- @"mlc_closure_table[[\"{{mid}}\"]] <- {{caps}}"@.
  , ldWireConverterScope :: !Text
    -- ^ Statement after the definition of a wire converter (a function a
    -- closure codec names) that gives it the scope of generated code, where
    -- the pool's runtime code is defined in a scope of its own.
    -- Substitution: {{name}}. Example for R:
    -- @"environment({{name}}) <- globalenv()"@; empty for Python.
  , ldSchemaTableFn :: !Text
    -- ^ The runtime function that parses the pool's schema table once, given
    -- a list of (hinted, hint-free or null) text pairs. Empty: the table is a
    -- list of the hinted texts. Example for Python: @"morloc.schema_table"@.
  }
  deriving (Eq, Show, Generic)

-- YAML instances

instance Y.FromJSON IndexStyle where
  parseJSON = Y.withText "IndexStyle" $ \t -> case t of
    "zero_bracket" -> pure ZeroBracket
    "one_bracket" -> pure OneBracket
    "one_double_bracket" -> pure OneDoubleBracket
    _ -> fail $ "Unknown IndexStyle: " <> T.unpack t

instance Y.FromJSON FieldAccessStyle where
  parseJSON = Y.withText "FieldAccessStyle" $ \t -> case t of
    "dot" -> pure DotAccess
    "dollar" -> pure DollarAccess
    _ -> fail $ "Unknown FieldAccessStyle: " <> T.unpack t

instance Y.FromJSON BlockStyle where
  parseJSON = Y.withText "BlockStyle" $ \t -> case t of
    "indent" -> pure IndentBlock
    "braces" -> pure BraceBlock
    _ -> fail $ "Unknown BlockStyle: " <> T.unpack t

instance Y.FromJSON MapStyle where
  parseJSON = Y.withText "MapStyle" $ \t -> case t of
    "loop_append" -> pure LoopAppend
    "apply_callback" -> pure ApplyCallback
    "list_comprehension" -> pure ListComprehension
    _ -> fail $ "Unknown MapStyle: " <> T.unpack t

instance Y.FromJSON ListStyle where
  parseJSON = Y.withText "ListStyle" $ \t -> case t of
    "bracket" -> pure BracketList
    "function_call" -> pure FunctionCallList
    "type_dependent" -> pure TypeDependentList
    _ -> fail $ "Unknown ListStyle: " <> T.unpack t

instance Y.FromJSON PatternStyle where
  parseJSON = Y.withText "PatternStyle" $ \t -> case t of
    "fstring" -> pure FStringPattern
    "concat_call" -> pure ConcatCall
    _ -> fail $ "Unknown PatternStyle: " <> T.unpack t

-- | Custom FromJSON that injects defaults for optional fields.
instance Y.FromJSON LangDescriptor where
  parseJSON = Y.withObject "LangDescriptor" $ \obj -> do
    let ins k v = KM.insertWith (\_ old -> old) (AesonKey.fromText k) v
        -- Unconditional insert: always overwrites. Use for remapping
        -- a yaml field name (e.g. "allow_string_null") to its Haskell
        -- field name ("ldAllowStringNull"). Must run BEFORE the
        -- defaulting `ins` for the same key so the user-supplied value
        -- wins.
        setK k v = KM.insert (AesonKey.fromText k) v
        -- Map registry metadata fields to descriptor fields if not already present
        nameVal = KM.lookup (AesonKey.fromText "name") obj
        extVal = KM.lookup (AesonKey.fromText "extension") obj
        runCmdVal = KM.lookup (AesonKey.fromText "run_command") obj
        isCompiledVal = KM.lookup (AesonKey.fromText "is_compiled") obj
        allowNullVal = KM.lookup (AesonKey.fromText "allow_string_null") obj
        sourceHooksVal = case KM.lookup (AesonKey.fromText "build") obj of
          Just (Y.Object b) -> KM.lookup (AesonKey.fromText "per_source") b
          _ -> Nothing
        -- ins keeps old value if key exists, so insert specific overrides first
        withDefaults =
          maybe id (ins "ldName") nameVal
            . maybe id (ins "ldExtension") extVal
            . maybe id (ins "ldRunCommand") runCmdVal
            . maybe id (ins "ldIsCompiled") isCompiledVal
            . maybe id (setK "ldAllowStringNull") allowNullVal
            . maybe id (setK "ldSourceHooks") sourceHooksVal
            . ins "ldSourceHooks" (Y.Array mempty)
            . ins "ldLazyArgs" (Y.Bool False)
            . ins "ldForkCheck" (Y.String "")
            . ins "ldTableImportFn" Y.Null
            . ins "ldGeneratedClasses" (Y.Object mempty)
            . ins "ldRealPosInf" (Y.String "")
            . ins "ldListLengthTemplate" (Y.String "")
            . ins "ldRealNegInf" (Y.String "")
            . ins "ldRealNaN" (Y.String "")
            . ins "ldIntLiteralSuffix" (Y.String "")
            . ins "ldAndOp" (Y.String "&&")
            . ins "ldOrOp" (Y.String "||")
            . ins "ldNotOp" (Y.String "!")
            . ins "ldContinueStmt" (Y.String "continue")
            . ins "ldIntLiteralSuffixLimit" Y.Null
            . ins "ldIntLiteralPlainTypes" (Y.Array mempty)
            . ins "ldIntLiteralWide" (Y.Object mempty)
            . ins "ldIntrinsicPrefix" (Y.String "")
            . ins "ldHelperVarPrefix" (Y.String "__morloc_")
            . ins "ldRemoteCallFn" (Y.String "")
            . ins "ldReleasePacketFn" (Y.String "morloc.release_packet_shm")
            . ins "ldOwnedArgFn" (Y.String "")
            . ins "ldDictStyleRecords" (Y.Bool False)
            . ins "ldEnumLitByName" (Y.Bool False)
            . ins "ldQualifiedImports" (Y.Bool False)
            . ins "ldRunCommand" (Y.Array mempty)
            . ins "ldIsCompiled" (Y.Bool False)
            -- Template field defaults
            . ins "ldNamePattern" (Y.String "")
            . ins "ldOperatorPattern" (Y.String "")
            . ins "ldAssignOp" (Y.String "=")
            . ins "ldLambdaTemplate" (Y.String "({{args}}) -> {{body}}")
            . ins "ldDoBlockExpr" (Y.String "(() -> {{expr}})")
            . ins "ldDoBlockBlock" (Y.String "")
            . ins "ldPartialTemplate" (Y.String "({{bound_args}}) -> {{fn}}({{all_args}})")
            . ins "ldPassTemplate" (Y.String "{{fn}}")
            . ins "ldImportTemplate" (Y.String "")
            . ins "ldSourcedNameTemplate" (Y.String "")
            . ins "ldBuiltinOperators" (Y.Array mempty)
            . ins "ldSocketPathTemplate" (Y.String "")
            . ins "ldResourcePackTemplate" (Y.String "[{{mem}}, {{time}}, {{cpus}}, {{gpus}}]")
            . ins "ldReturnTemplate" (Y.String "return({{expr}})")
            . ins "ldFuncDefHeader" (Y.String "")
            . ins "ldBlockStyle" (Y.String "indent")
            . ins "ldFrameLabelStmt" (Y.String "")
            . ins "ldPatternStyle" (Y.String "fstring")
            . ins "ldConcatFn" (Y.String "")
            . ins "ldQuoteTerminator" (Y.String "\"")
            . ins "ldQuoteTerminatorEsc" (Y.String "\\\"")
            . ins "ldAtomicTypes" (Y.Array mempty)
            . ins "ldAtomicListFn" (Y.String "")
            . ins "ldGenericListFn" (Y.String "list")
            . ins "ldStrLiteralMap" (Y.Object mempty)
            . ins "ldMapStyle" (Y.String "loop_append")
            . ins "ldDispatchLocalHeader" (Y.String "")
            . ins "ldDispatchLocalEntry" (Y.String "")
            . ins "ldDispatchLocalFooter" (Y.String "")
            . ins "ldDispatchRemoteHeader" (Y.String "")
            . ins "ldDispatchRemoteEntry" (Y.String "")
            . ins "ldDispatchRemoteFooter" (Y.String "")
            . ins "ldLogWrap" (Y.String "")
            . ins "ldManifoldPrefix" (Y.String "m")
            . ins "ldReservedPrefixes" (Y.Array mempty)
            . ins "ldPoolQualifier" (Y.String "")
            . ins "ldBuiltinQualifier" (Y.String "")
            . ins "ldKeywords" (Y.Array mempty)
            . ins "ldClosureRegisterEntry" (Y.String "")
            . ins "ldClosureTableHeader" (Y.String "")
            . ins "ldClosureTableEntry" (Y.String "")
            . ins "ldWireConverterScope" (Y.String "")
            . ins "ldSchemaTableFn" (Y.String "")
            $ obj
        descriptorOnly = foldr (KM.delete . AesonKey.fromText) withDefaults ("ldReservedNames" : LR.langYamlMetaKeys)
    d <- Aeson.genericParseJSON Aeson.defaultOptions {Aeson.rejectUnknownFields = True} (Y.Object descriptorOnly)
    let check = ldForkCheck d
    if T.null check || T.count "$CALL" check == 1
      then return d
      else fail "ldForkCheck must name the call as $CALL exactly once"

-- | Load a language descriptor from a YAML file
loadLangDescriptor :: FilePath -> IO (Either String LangDescriptor)
loadLangDescriptor path = do
  result <- Y.decodeFileEither path
  return $ case result of
    Left err -> Left $ Y.prettyPrintParseException err
    Right desc -> Right desc

-- | Load a language descriptor from YAML text
loadLangDescriptorFromText :: Text -> Either String LangDescriptor
loadLangDescriptorFromText content =
  case Y.decodeEither' (TE.encodeUtf8 content) of
    Left err -> Left $ Y.prettyPrintParseException err
    Right desc -> Right desc

-- | Default descriptor
defaultLangDescriptor :: Text -> String -> LangDescriptor
defaultLangDescriptor name ext =
  LangDescriptor
    { ldName = name
    , ldExtension = ext
    , ldNamePattern = ""
    , ldOperatorPattern = ""
    , ldBoolTrue = "True"
    , ldBoolFalse = "False"
    , ldNullLiteral = "None"
    , ldNullCheckTemplate = "{{expr}} is not None"
    , ldListLengthTemplate = "len({{expr}})"
    , ldRealPosInf = "float('inf')"
    , ldRealNegInf = "float('-inf')"
    , ldRealNaN = "float('nan')"
    , ldListStyle = BracketList
    , ldTupleConstructor = ""
    , ldRecordConstructor = "dict"
    , ldIndexStyle = ZeroBracket
    , ldKeyAccess = "bracket"
    , ldFieldAccess = DotAccess
    , ldSerializeFn = "morloc.put_value"
    , ldDeserializeFn = "morloc.get_value"
    , ldReleasePacketFn = "morloc.release_packet_shm"
    , ldOwnedArgFn = ""
    , ldIntrinsicPrefix = ""
    , ldHelperVarPrefix = "__morloc_"
    , ldForeignCallFn = "morloc.foreign_call"
    , ldForeignCallIntSuffix = ""
    , ldIntLiteralSuffix = ""
    , ldAndOp = "&&"
    , ldOrOp = "||"
    , ldNotOp = "!"
    , ldContinueStmt = "continue"
    , ldIntLiteralSuffixLimit = Nothing
    , ldIntLiteralPlainTypes = []
    , ldIntLiteralWide = Map.empty
    , ldRemoteCallFn = ""
    , ldDictStyleRecords = False
    , ldEnumLitByName = False
    , ldQualifiedImports = False
    , ldPoolTemplate = ""
    , ldBreakMarker = "# <<<BREAK>>>"
    , ldCommentMarker = "#"
    , ldRunCommand = []
    , ldIsCompiled = False
    , ldAllowStringNull = True
    , ldLazyArgs = False
    , ldForkCheck = ""
    , ldTableImportFn = Nothing
    , ldGeneratedClasses = Map.empty
    , ldSourceHooks = []
    , -- Template fields
      ldAssignOp = "="
    , ldLambdaTemplate = "({{args}}) -> {{body}}"
    , ldDoBlockExpr = "(() -> {{expr}})"
    , ldDoBlockBlock = ""
    , ldPartialTemplate = "({{bound_args}}) -> {{fn}}({{all_args}})"
    , ldPassTemplate = "{{fn}}"
    , ldImportTemplate = ""
    , ldSourcedNameTemplate = ""
    , ldBuiltinOperators = []
    , ldSocketPathTemplate = ""
    , ldResourcePackTemplate = "[{{mem}}, {{time}}, {{cpus}}, {{gpus}}]"
    , ldReturnTemplate = "return({{expr}})"
    , ldFuncDefHeader = ""
    , ldBlockStyle = IndentBlock
    , ldFrameLabelStmt = ""
    , ldPatternStyle = FStringPattern
    , ldConcatFn = ""
    , ldQuoteTerminator = "\""
    , ldQuoteTerminatorEsc = "\\\""
    , ldAtomicTypes = []
    , ldAtomicListFn = ""
    , ldGenericListFn = "list"
    , ldStrLiteralMap = Map.empty
    , ldMapStyle = LoopAppend
    , ldDispatchLocalHeader = ""
    , ldDispatchLocalEntry = ""
    , ldDispatchLocalFooter = ""
    , ldDispatchRemoteHeader = ""
    , ldDispatchRemoteEntry = ""
    , ldDispatchRemoteFooter = ""
    , ldLogWrap = ""
    , ldManifoldPrefix = "m"
    , ldReservedPrefixes = []
    , ldPoolQualifier = ""
    , ldBuiltinQualifier = ""
    , ldKeywords = []
    , ldClosureRegisterEntry = ""
    , ldClosureTableHeader = ""
    , ldClosureTableEntry = ""
    , ldWireConverterScope = ""
    , ldSchemaTableFn = ""
    }

-- | The identifier and operator patterns a lang.yaml declares
-- (ldNamePattern, ldOperatorPattern). Both must be present, non-empty and
-- valid patterns: a sourced name is emitted verbatim into the pool, so a
-- language whose names cannot be checked is refused rather than trusted.
declaredNamePatterns :: Text -> Either String (Text, Text)
declaredNamePatterns content = do
  v <- either (Left . Y.prettyPrintParseException) Right (Y.decodeEither' (TE.encodeUtf8 content))
  (name, op) <-
    AesonTypes.parseEither
      (Aeson.withObject "lang.yaml" $ \o -> (,) <$> o Aeson..: "ldNamePattern" <*> o Aeson..: "ldOperatorPattern")
      (v :: Aeson.Value)
  mapM_ valid [("ldNamePattern", name), ("ldOperatorPattern", op)]
  return (name, op)
  where
    valid (key, pat)
      | T.null pat = Left (key <> " is empty")
      | otherwise = either (\e -> Left (key <> ": " <> e)) (const (Right ())) (matchNamePattern pat "")

-- | The name prefixes a lang.yaml reserves for the names its pool defines
-- (ldReservedPrefixes); none when the key is absent.
declaredReservedPrefixes :: Text -> Either String [Text]
declaredReservedPrefixes content = do
  v <- either (Left . Y.prettyPrintParseException) Right (Y.decodeEither' (TE.encodeUtf8 content))
  AesonTypes.parseEither
    (Aeson.withObject "lang.yaml" $ \o -> fmap (maybe [] id) (o Aeson..:? "ldReservedPrefixes"))
    (v :: Aeson.Value)

-- | The prefix a lang.yaml gives its manifolds' names (ldManifoldPrefix);
-- "m" when the key is absent.
declaredManifoldPrefix :: Text -> Either String Text
declaredManifoldPrefix content = do
  v <- either (Left . Y.prettyPrintParseException) Right (Y.decodeEither' (TE.encodeUtf8 content))
  AesonTypes.parseEither
    (Aeson.withObject "lang.yaml" $ \o -> fmap (maybe "m" id) (o Aeson..:? "ldManifoldPrefix"))
    (v :: Aeson.Value)

-- | The exact names a lang.yaml reserves for its pool (ldReservedNames);
-- none when the key is absent.
declaredReservedNames :: Text -> Either String [Text]
declaredReservedNames content = do
  v <- either (Left . Y.prettyPrintParseException) Right (Y.decodeEither' (TE.encodeUtf8 content))
  AesonTypes.parseEither
    (Aeson.withObject "lang.yaml" $ \o -> fmap (maybe [] id) (o Aeson..:? "ldReservedNames"))
    (v :: Aeson.Value)

-- | What a lang.yaml says a sourced symbol may be, read in one decode: its
-- name and operator patterns (both required and valid), the prefixes and
-- names its pool reserves, and its keywords, which are not names.
data SourceRules = SourceRules
  { srNamePattern :: Text
  , srOperatorPattern :: Text
  , srReservedPrefixes :: [Text]
  , srReservedNames :: [Text]
  , srKeywords :: [Text]
  }

declaredSourceRules :: Text -> Either String SourceRules
declaredSourceRules content = do
  v <- either (Left . Y.prettyPrintParseException) Right (Y.decodeEither' (TE.encodeUtf8 content))
  rules <-
    either (\e -> Left (stripJsonPath e <> "; a language's lang.yaml gives ldNamePattern and ldOperatorPattern")) Right $ AesonTypes.parseEither
      ( Aeson.withObject "lang.yaml" $ \o ->
          SourceRules
            <$> o Aeson..: "ldNamePattern"
            <*> o Aeson..: "ldOperatorPattern"
            <*> (maybe [] id <$> o Aeson..:? "ldReservedPrefixes")
            <*> (maybe [] id <$> o Aeson..:? "ldReservedNames")
            <*> (maybe [] id <$> o Aeson..:? "ldKeywords")
      )
      (v :: Aeson.Value)
  mapM_ validPattern [("ldNamePattern", srNamePattern rules), ("ldOperatorPattern", srOperatorPattern rules)]
  return rules
  where
    stripJsonPath e = maybe e T.unpack (T.stripPrefix "Error in $: " (T.pack e))
    validPattern (key, pat)
      | T.null pat = Left (key <> " is empty")
      | otherwise = either (\e -> Left (key <> ": " <> e)) (const (Right ())) (matchNamePattern pat "")

-- Anchored regex-subset matcher. The pattern lives entirely in the
-- language descriptor (lang.yaml); no language-specific identifier rule
-- is hardcoded here. Supported subset: literal characters, '\'-escape,
-- '.' (any char), character classes '[...]' / '[^...]' with 'a-z'
-- ranges, groups '(...)', and the postfix quantifiers '*', '+', '?'. The
-- whole input must match (implicitly anchored at both ends). A group
-- matches at least one character. A pattern that fails to parse is an
-- error.
data RNode
  = RChar Char
  | RAny
  | RClass Bool [(Char, Char)]
  | RGroup [RNode]
  | RStar RNode
  | RPlus RNode
  | ROpt RNode

matchNamePattern :: Text -> Text -> Either String Bool
matchNamePattern pat input =
  case P.parse (pRegex <* P.eof) "name-pattern" (T.unpack pat) of
    Left err -> Left ("invalid pattern " <> show (T.unpack pat) <> ": " <> show err)
    Right ns -> Right (any null (matchNodes ns (T.unpack input)))
  where
    pRegex :: P.Parsec String () [RNode]
    pRegex = P.many pQuant

    pQuant :: P.Parsec String () RNode
    pQuant = do
      a <- pAtom
      P.option
        a
        ( P.choice
            [ RStar a <$ P.char '*'
            , RPlus a <$ P.char '+'
            , ROpt a <$ P.char '?'
            ]
        )

    pAtom :: P.Parsec String () RNode
    pAtom =
      P.choice
        [ P.char '\\' >> RChar <$> P.anyChar
        , RAny <$ P.char '.'
        , pClass
        , RGroup <$> P.between (P.char '(') (P.char ')') pRegex
        , RChar <$> P.noneOf "\\.[]()*+?"
        ]

    pClass :: P.Parsec String () RNode
    pClass = do
      _ <- P.char '['
      neg <- P.option False (True <$ P.char '^')
      rs <- P.many1 pRange
      _ <- P.char ']'
      return (RClass neg rs)

    pRange :: P.Parsec String () (Char, Char)
    pRange = do
      lo <- P.noneOf "]"
      P.option
        (lo, lo)
        (P.try (P.char '-' >> P.noneOf "]" >>= \hi -> return (lo, hi)))

-- Match a node list against a string, returning every possible
-- unconsumed suffix; the overall match succeeds iff some suffix is
-- empty. Atoms and groups always consume at least one character, so the
-- RStar recursion strictly shrinks the input and terminates.
matchNodes :: [RNode] -> String -> [String]
matchNodes [] s = [s]
matchNodes (RStar n : rest) s =
  matchNodes rest s ++ [r | s' <- stepAtom n s, r <- matchNodes (RStar n : rest) s']
matchNodes (RPlus n : rest) s =
  [r | s' <- stepAtom n s, r <- matchNodes (RStar n : rest) s']
matchNodes (ROpt n : rest) s =
  matchNodes rest s ++ [r | s' <- stepAtom n s, r <- matchNodes rest s']
matchNodes (n : rest) s =
  [r | s' <- stepAtom n s, r <- matchNodes rest s']

-- Consume exactly one input character with a non-quantified atom.
stepAtom :: RNode -> String -> [String]
stepAtom _ [] = []
stepAtom (RChar c) (x : xs) = [xs | x == c]
stepAtom RAny (_ : xs) = [xs]
stepAtom (RClass neg ranges) (x : xs) =
  [xs | any (\(a, b) -> a <= x && x <= b) ranges /= neg]
stepAtom (RGroup ns) s = [r | r <- matchNodes ns s, length r < length s]
stepAtom RStar {} _ = []
stepAtom RPlus {} _ = []
stepAtom ROpt {} _ = []
