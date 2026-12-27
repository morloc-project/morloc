{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

{- |
Module      : CppPrinter
Description : Pretty-print the imperative IR as C++ source code
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Converts 'IStmt' and 'IExpr' IR nodes into C++ source text. Handles
type rendering, struct definitions, forward declarations, and C++
idioms (templates, shared_ptr, std::variant).
-}
module Morloc.CodeGenerator.Pools.CAbi.Members.CppPrinter
  ( printExpr
  , cppEscapeString
  , printStmt
  , printStmts

    -- * Pool-level rendering
  , printDispatch
  , printProgram

    -- * Struct/serializer rendering
  , printStructTypedef
  , printMarshalDecls
  , armName
  , armNameText
  , printCppEnumDecl
  , printCppEnumCheck
  , alphabetNamespace
  , printCppVariantDecl
  , printCppVariantArms
  , printCppVariantSerializers
  , printSerializer
  , printSerializerWith
  , printDeserializer
  , printDeserializerWith
  , printHandleDecl
  , printHandleDefs
  , handleFields
  , WireField (..)
  , printArmMarshallers
  , printRecordMarshallers
  , printFieldConv
  , printFieldNoConv
  , FieldConv (..)
  , printTemplateHeader
  , printRecordTemplate
  ) where

import Morloc.Data.Zip (indexed, mapIndexed)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showOct)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Morloc.CodeGenerator.Grammars.Common (DispatchEntry (..), manNamer)
import Morloc.CodeGenerator.Grammars.Translator.Imperative
import Morloc.CodeGenerator.Namespace (EnumArms (..), armTags, Intrinsic (..), MDoc, RealLit (..), SaveFormat (..))
import Morloc.Data.Doc
import Morloc.DataFiles as DF
import Morloc.Quasi

printExpr :: IExpr -> MDoc
printExpr (IVar v) = pretty v
printExpr (IBoolLit True) = "true"
printExpr (IBoolLit False) = "false"
-- When the storage type is known, emit a value-initialised expression
-- of that type (`std::optional<int>{}`, `std::shared_ptr<X>{}`). The
-- type hint produced by `cppTypeOf` already accounts for the recursive
-- shared_ptr indirection, so `IType{}` produces a null value for both
-- the non-recursive optional and the recursive shared_ptr storage.
-- Crucially, the typed form survives template-argument deduction at
-- call sites (e.g. `morloc_fromMaybe<A>(std::optional<A>)`), where bare
-- @std::nullopt@ has type `std::nullopt_t` and cannot pin `A`.
-- Fall back to @std::nullopt@ when no hint is available; in that path
-- the value is only ever assigned to a slot whose type is locally
-- declared, where the implicit conversion from nullopt_t suffices.
printExpr (INullLit (Just t)) = renderIType t <> "{}"
printExpr (INullLit Nothing) = "std::nullopt"
printExpr IUnitLit = "mlc::Unit{}"
printExpr (IIntLit Nothing i) = viaShow i
printExpr (IIntLit (Just t) i)
  | t == "int" = viaShow i
  | otherwise = "static_cast<" <> pretty t <> ">(" <> viaShow i <> ")"
printExpr (IRealLit Nothing r) = renderRealLit r
printExpr (IRealLit (Just t) r)
  | t == "double" = renderRealLit r
  | otherwise = "static_cast<" <> pretty t <> ">(" <> renderRealLit r <> ")"
-- Use the (ptr, size) std::string constructor so embedded NUL bytes in the
-- literal survive. The one-argument form interprets the buffer as a C-string
-- and would truncate at the first NUL.
printExpr (IStrLit _ s) = [idoc|std::string(#{textEsc' s}, #{pretty (utf8Length s)})|]
printExpr (IListLit es) = encloseSep "{" "}" "," (map printExpr es)
printExpr (ITupleLit es) = "std::make_tuple" <> tupled (map printExpr es)
printExpr (IRecordLit _ _ entries) =
  encloseSep "{" "}" "," (map (printExpr . snd) entries)
printExpr (IAccess e (IIdx i)) = "std::get<" <> pretty i <> ">(" <> printExpr e <> ")"
printExpr (IAccess e (IKey _)) = printExpr e -- should not be reached for C++
printExpr (IAccess e (IField f)) = printExpr e <> "." <> pretty f
printExpr (ISerCall sid e) = [idoc|_put_value(#{printExpr e}, mlc_schema_table[#{pretty sid}])|]
printExpr (IDesCall sid (Just rawtype) _ e) = [idoc|_get_value<#{renderIType rawtype}>(#{printExpr e}, mlc_schema_table[#{pretty sid}])|]
printExpr (IDesCall sid Nothing _ e) = [idoc|_get_value(#{printExpr e}, mlc_schema_table[#{pretty sid}])|]
printExpr (ICall f Nothing argGroups) =
  pretty f <> hsep (map (tupled . map printExpr) argGroups)
printExpr (ICall f (Just ts) argGroups) =
  pretty f
    <> encloseSep "<" ">" "," (map renderIType ts)
    <> hsep (map (tupled . map printExpr) argGroups)
printExpr (IForeignCall _ _ _) = error "use IRawExpr for C++ foreign calls"
printExpr (IRemoteCall _ _ _ _) = error "use IRawExpr for C++ remote calls"
printExpr (ILambda args body) =
  "[&]("
    <> hsep (punctuate "," ["auto" <+> pretty a | a <- args])
    <> "){return "
    <> printExpr body
    <> ";}"
printExpr (IRawExpr d) = pretty d
printExpr (IEval e) = printExpr e <> "()"
printExpr (IIntrinsicHash sid e) =
  [idoc|_mlc_hash(#{printExpr e}, mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicCompare intr sid a b) =
  [idoc|(_mlc_compare(#{printExpr a}, #{printExpr b}, mlc_schema_table[#{pretty sid}]) #{if intr == IntrEq then "==" else "<=" :: MDoc} 0)|]
printExpr (IIntrinsicSave SaveJson sid level e path) =
  [idoc|_mlc_save_json(#{printExpr e}, mlc_schema_table[#{pretty sid}], #{printExpr level}, #{printExpr path})|]
printExpr (IIntrinsicSave SaveVoidstar sid level e path) =
  [idoc|_mlc_save_voidstar(#{printExpr e}, mlc_schema_table[#{pretty sid}], #{printExpr level}, #{printExpr path})|]
printExpr (IIntrinsicLoad sid (Just t) path) =
  [idoc|_mlc_load<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
printExpr (IIntrinsicLoad sid Nothing path) =
  [idoc|_mlc_load(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
printExpr (IIntrinsicShow sid e) =
  [idoc|_mlc_show(#{printExpr e}, mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicChannel sid) =
  [idoc|_mlc_open_channel(mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicSpawn sid h f) =
  [idoc|_mlc_spawn(#{printExpr f}, #{printExpr h}, mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicSettle h) =
  [idoc|_mlc_settle(#{printExpr h})|]
printExpr (IIntrinsicGather native sid (Just t) f) =
  [idoc|#{gatherFn native}<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr f})|]
printExpr (IIntrinsicGather native sid Nothing f) =
  [idoc|#{gatherFn native}(mlc_schema_table[#{pretty sid}], #{printExpr f})|]
printExpr (IIntrinsicGatherPut sid h v) =
  [idoc|_mlc_gather_put(mlc_schema_table[#{pretty sid}], #{printExpr h}, #{printExpr v})|]
printExpr (IIntrinsicFold True _ _ _ _ _ _ _) =
  error "morloc bug: a C++ fold was given the file route, which only Python and R folds take (FOLD-9)"
printExpr (IIntrinsicFold False (Just sid) mb ml ini step comb f) =
  [idoc|_mlc_fold#{foldTypes mb ml}(mlc_schema_table[#{pretty sid}], #{printExpr ini}, #{printExpr step}, #{printExpr comb}, #{printExpr f})|]
printExpr (IIntrinsicFold False Nothing mb ml ini step comb f) =
  [idoc|_mlc_fold_schemaless#{foldTypes mb ml}(#{printExpr ini}, #{printExpr step}, #{printExpr comb}, #{printExpr f})|]
printExpr (IIntrinsicFoldPut (Just sid) mb ml step h v) =
  [idoc|_mlc_fold_put#{foldTypes mb ml}(mlc_schema_table[#{pretty sid}], #{printExpr step}, #{printExpr h}, #{printExpr v})|]
printExpr (IIntrinsicFoldPut Nothing mb ml step h v) =
  [idoc|_mlc_fold_put_schemaless#{foldTypes mb ml}(#{printExpr step}, #{printExpr h}, #{printExpr v})|]
printExpr (IIntrinsicReplay _ sid (Just t) h f) =
  [idoc|_mlc_replay<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr h}, #{printExpr f})|]
printExpr (IIntrinsicReplay _ sid Nothing h f) =
  [idoc|_mlc_replay(mlc_schema_table[#{pretty sid}], #{printExpr h}, #{printExpr f})|]
printExpr (IIntrinsicConvert _ bytewise _ src dst (Just t) arms e) =
  fn <> "<" <> renderIType t <> ">" <> tupled args
  where
    schemas = ["mlc_schema_table[" <> pretty src <> "]", "mlc_schema_table[" <> pretty dst <> "]"]
    (fn, args) = case arms of
      Nothing
        | bytewise -> ("_mlc_widen_bytes", [printExpr e])
        | otherwise -> ("_mlc_widen", printExpr e : schemas)
      Just (ok, err) -> (if bytewise then "_mlc_narrow_bytes" else "_mlc_narrow", printExpr e : schemas <> [printExpr ok, printExpr err])
printExpr (IIntrinsicConvert _ _ _ _ _ Nothing _ _) =
  error "morloc bug: @widen or @narrow lowered with no C++ result type"
printExpr (IIntrinsicRead sid (Just t) e) =
  [idoc|_mlc_read<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr e})|]
printExpr (IIntrinsicRead sid Nothing e) =
  [idoc|_mlc_read(mlc_schema_table[#{pretty sid}], #{printExpr e})|]
printExpr (IIntrinsicUnpack sid (Just t) e) =
  [idoc|_mlc_unpack<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr e})|]
printExpr (IIntrinsicUnpack sid Nothing e) =
  [idoc|_mlc_unpack(mlc_schema_table[#{pretty sid}], #{printExpr e})|]
-- A C++ value is decoded into its declared type, so a literal already has
-- the decoder's form.
printExpr (IIntrinsicConform _ e) = printExpr e
printExpr (IIntrinsicOpenIFile sid path) =
  [idoc|_mlc_open_ifile(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
-- @close and the temp-file unlink return void in the runtime, but their
-- morloc type is `()`, and a call can land anywhere a value is consumed: a
-- branch arm, a let, the tail of a manifold that returns `mlc::Unit`. Only
-- the serialize boundary supplies the unit beside a void call, so the unit
-- is supplied here instead and every consumer sees a value.
printExpr (IIntrinsicClose h) =
  [idoc|([&](){ _mlc_close(#{printExpr h}); return mlc::Unit{}; }())|]
printExpr (IIntrinsicUnlinkTemp path) =
  [idoc|([&](){ _mlc_unlink_tmp(#{printExpr path}); return mlc::Unit{}; }())|]
printExpr (IIntrinsicFSchema path) =
  [idoc|_mlc_fschema(#{printExpr path})|]
printExpr (IIntrinsicFLength h) =
  [idoc|_mlc_ifile_length(#{printExpr h})|]
printExpr (IIntrinsicIFileWalk sid (Just t) pathExpr h runtimeArgs) =
  let argList = "{" <> hcat (punctuate "," (map printExpr runtimeArgs)) <> "}"
   in [idoc|_mlc_ifile_walk<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr h}, #{printExpr pathExpr}, #{argList})|]
printExpr (IIntrinsicIFileWalk sid Nothing pathExpr h runtimeArgs) =
  let argList = "{" <> hcat (punctuate "," (map printExpr runtimeArgs)) <> "}"
   in [idoc|_mlc_ifile_walk(mlc_schema_table[#{pretty sid}], #{printExpr h}, #{printExpr pathExpr}, #{argList})|]
printExpr (IIntrinsicNext sid (Just t) h) =
  [idoc|_mlc_next<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr h})|]
printExpr (IIntrinsicNext sid Nothing h) =
  [idoc|_mlc_next(mlc_schema_table[#{pretty sid}], #{printExpr h})|]
printExpr (IIntrinsicStreamLayout sid (Just t) h) =
  [idoc|_mlc_stream_layout<#{renderIType t}>(mlc_schema_table[#{pretty sid}], #{printExpr h})|]
printExpr (IIntrinsicStreamLayout sid Nothing h) =
  [idoc|_mlc_stream_layout(mlc_schema_table[#{pretty sid}], #{printExpr h})|]
printExpr (IIntrinsicStream h) =
  [idoc|_mlc_stream(#{printExpr h})|]
printExpr (IIntrinsicOpenOStream sid path) =
  [idoc|_mlc_open_ostream(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
printExpr (IIntrinsicOpenIStream sid path) =
  [idoc|_mlc_open_istream(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
printExpr (IIntrinsicWrite sink sid level value handle) =
  (if sink then "_mlc_sink_write" else "_mlc_write") <> [idoc|(mlc_schema_table[#{pretty sid}], #{printExpr level}, #{printExpr value}, #{printExpr handle})|]
printExpr (IIntrinsicAppend sid path) =
  [idoc|_mlc_append(mlc_schema_table[#{pretty sid}], #{printExpr path})|]
printExpr (IIntrinsicConcat paths dest) =
  [idoc|_mlc_concat(#{printExpr paths}, #{printExpr dest})|]
printExpr (IIntrinsicFlush h) =
  [idoc|_mlc_flush(#{printExpr h})|]
printExpr IIntrinsicTell =
  [idoc|_mlc_tell()|]
printExpr IIntrinsicTmpfile =
  [idoc|_mlc_tmpfile()|]
printExpr (IIntrinsicStdin sid) =
  [idoc|_mlc_open_stdin(mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicStdout sid) =
  [idoc|_mlc_open_stdout(mlc_schema_table[#{pretty sid}])|]
printExpr (IIntrinsicStderr sid) =
  [idoc|_mlc_open_stderr(mlc_schema_table[#{pretty sid}])|]
-- With its result type known, a raise converts to exactly that type: the
-- catch-all conversion of an untyped raise is ambiguous wherever the type has
-- several assignment operators (std::vector, std::string).
printExpr (IIntrinsicThrow (Just t) msg) =
  [idoc|_mlc_throw_as<#{renderIType t}>(#{printExpr msg})|]
printExpr (IIntrinsicThrow Nothing msg) =
  [idoc|_mlc_throw(#{printExpr msg})|]

-- C++ non-finite literals: rely on the C99 macros INFINITY and NAN. They are
-- float-typed per C99 but convert losslessly to double; non-default Real
-- types are wrapped in static_cast<T>(...) by the IRealLit caller above.
renderRealLit :: RealLit -> MDoc
renderRealLit (RealFinite r) = viaShow r
renderRealLit RealPosInf = "INFINITY"
renderRealLit RealNegInf = "-INFINITY"
renderRealLit RealNaN    = "NAN"

printStmt :: IStmt -> MDoc
printStmt (IAssign v Nothing e) = "auto" <+> pretty v <+> "=" <+> printExpr e <> ";"
printStmt (IAssign v (Just t) e) = renderIType t <+> pretty v <+> "=" <+> printExpr e <> ";"
-- C++ uses an indexed for loop with push_back
-- The collection is evaluated once, before the loop: it may be a call.
printStmt (IMapList resultVar resultType iterVar collection bodyStmts yieldExpr) =
  vsep
    [ resultDecl
    , block
        4
        ""
        ( vsep
            [ [idoc|auto&& #{pretty iterVar}_c = #{printExpr collection};|]
            , block
                4
                [idoc|for(size_t #{pretty iterVar}_idx = 0; #{pretty iterVar}_idx < #{pretty iterVar}_c.size(); #{pretty iterVar}_idx++)|]
                ( vsep
                    ( [idoc|const auto& #{pretty iterVar} = #{pretty iterVar}_c[#{pretty iterVar}_idx];|]
                        : map printStmt bodyStmts
                        ++ [[idoc|#{pretty resultVar}.push_back(#{printExpr yieldExpr});|]]
                    )
                )
            ]
        )
    ]
  where
    resultDecl = case resultType of
      Just t -> [idoc|#{renderIType t} #{pretty resultVar};|]
      Nothing -> printStmt (IAssign resultVar Nothing (IListLit []))
printStmt (IIf resultVar resultType condExpr thenStmts thenExpr elseStmts elseExpr) =
  vsep
    [ resultDecl
    , block 4 [idoc|if(#{printExpr condExpr})|]
        (vsep (map printStmt thenStmts ++ [[idoc|#{pretty resultVar} = #{printExpr thenExpr};|]]))
    , block 4 "else"
        (vsep (map printStmt elseStmts ++ [[idoc|#{pretty resultVar} = #{printExpr elseExpr};|]]))
    ]
  where
    resultDecl = case resultType of
      Just t -> [idoc|#{renderIType t} #{pretty resultVar};|]
      Nothing -> [idoc|auto #{pretty resultVar};|]
printStmt (IIfNotNull resultVar resultType source unwrapVar unwrapType bodyStmts bodyExpr) =
  vsep
    [ srcDecl
    , resultDecl
    , block 4 [idoc|if(#{pretty srcVar}.has_value())|]
        ( vsep
            ( unwrapDecl
                : map printStmt bodyStmts
                ++ [[idoc|#{pretty resultVar} = #{printExpr bodyExpr};|]]
            )
        )
    ]
  where
    srcVar = unwrapVar <> "_src"
    -- The optional and its value are only read here, so both are references.
    srcDecl = [idoc|auto&& #{pretty srcVar} = #{printExpr source};|]
    resultDecl = case resultType of
      Just t -> [idoc|#{renderIType t} #{pretty resultVar} = std::nullopt;|]
      Nothing -> [idoc|auto #{pretty resultVar} = std::nullopt;|]
    unwrapDecl = case unwrapType of
      Just t -> [idoc|const #{renderIType t}& #{pretty unwrapVar} = #{pretty srcVar}.value();|]
      Nothing -> [idoc|const auto& #{pretty unwrapVar} = #{pretty srcVar}.value();|]
printStmt (IReturn e) = "return(" <> printExpr e <> ");"
printStmt (IExprStmt e) = printExpr e <> ";"
printStmt (IFunDef _ _ _ _) = error "IFunDef not yet implemented for C++ printer"

printStmts :: [IStmt] -> [MDoc]
printStmts = map printStmt

-- | Render C++ dispatch functions from structured dispatch entries.
printDispatch :: [DispatchEntry] -> [DispatchEntry] -> [Int] -> MDoc
printDispatch locals remotes closureMids =
  [idoc|uint8_t* local_dispatch(uint32_t mid, const uint8_t** args){
    switch(mid){
        #{align (vsep localCases)}
        default:
            std::ostringstream oss;
            oss << "Invalid local manifold id: " << mid;
            throw std::runtime_error(oss.str());
    }
}

uint8_t* remote_dispatch(uint32_t mid, const uint8_t** args){
    switch(mid){
        #{align (vsep remoteCases)}
        default:
            std::ostringstream oss;
            oss << "Invalid remote manifold id: " << mid;
            throw std::runtime_error(oss.str());
    }
}|]
  where
    -- Closure force-registration: each closure mid dispatches to its serial
    -- wrapper (deserialize -> call native closure body -> serialize) so a
    -- foreign pool can apply a boundary-crossing closure via foreign_call.
    localCases = map (makeCase "") locals ++ map makeClosureCase closureMids
    remoteCases = map (makeCase "_remote") remotes

    makeClosureCase :: Int -> MDoc
    makeClosureCase i =
      "case" <+> pretty i <> ":" <+> "return mlc_closure_dispatch_" <> pretty i <> "(args);"

    -- The dispatch case is just a direct return; per-label logging is
    -- injected at the manifold definition (see lcMakeFunction in
    -- executable/CppTranslator.hs) so callers via std::bind / direct symbol
    -- reference all see the wrapped behavior. The label field on the
    -- DispatchEntry is unused here.
    makeCase :: MDoc -> DispatchEntry -> MDoc
    makeCase suffix (DispatchEntry i n _) =
      "case" <+> pretty i
        <> ":"
          <+> "return"
          <+> manNamer i
        <> suffix
        <> tupled ["args[" <> pretty j <> "]" | j <- take n ([0 ..] :: [Int])]
        <> ";"

-- | Assemble a complete C++ pool file from an IProgram and C++-specific extras.
printProgram :: [MDoc] -> [MDoc] -> [MDoc] -> IProgram -> MDoc
printProgram serialization signatures closureWrappers prog =
  format
    (DF.embededFileText (DF.poolTemplate "cpp"))
    "// <<<BREAK>>>"
    [ vsep (map pretty (ipSources prog))
    , vsep (schemaTableDecl : serialization)
    , vsep signatures
    , vsep (map pretty (ipManifolds prog) ++ closureWrappers)
    , printDispatch (ipLocalDispatch prog) (ipRemoteDispatch prog) (Map.keys (ipClosureTable prog))
    ]
  where
    schemas = ipSchemaTable prog
    cppStr = dquotes . pretty . cppEscapeString
    n = length schemas
    schemaTableDecl
      | n == 0 = "void _init_schemas() {}"
      | otherwise = vsep
          [ "static Schema* const* mlc_schema_table = nullptr;"
          , "void _init_schemas() {"
          , indent 4 $ vsep
              [ "static const char* const _schema_concrete[] = {"
              , indent 4 $ vsep [cppStr c <> "," | (c, _) <- schemas]
              , "};"
              , "static const char* const _schema_general[] = {"
              , indent 4 $ vsep [maybe "nullptr" cppStr g <> "," | (_, g) <- schemas]
              , "};"
              , "char* err = NULL;"
              , "mlc_schema_table = mlc_parse_schema_table(_schema_concrete, _schema_general, " <> pretty n <> ", &err);"
              , "if (err != NULL) mlc_defect_take(err);"
              ]
          , "}"
          ]

-- | The body of a C++ string literal holding a text: quote and backslash
-- escaped, control characters as three-digit octal escapes.
cppEscapeString :: Text -> Text
cppEscapeString = T.concatMap esc
  where
    esc '\\' = "\\\\"
    esc '"' = "\\\""
    esc c
      | fromEnum c < 32 || c == '\DEL' = T.pack ('\\' : pad (showOct (fromEnum c) ""))
      | otherwise = T.singleton c
    pad o = replicate (3 - length o) '0' ++ o

printTemplateHeader :: [MDoc] -> MDoc
printTemplateHeader [] = ""
printTemplateHeader ts = "template" <+> encloseSep "<" ">" "," ["class" <+> t | t <- ts]

printRecordTemplate :: [MDoc] -> MDoc
printRecordTemplate [] = ""
printRecordTemplate ts = encloseSep "<" ">" "," ts

-- | Render a C++ struct definition.
-- | Emit a payload-bearing `data` type: one struct per arm, wrapped in a
-- struct holding a @std::variant@.
--
-- Each arm gets its OWN struct rather than sharing a tuple, because two arms
-- may carry identical field types and must still be distinguishable -- a
-- @std::variant<double, double>@ could not tell @Circle@ from @Radius@.
--
-- The wrapper is a struct rather than a bare alias so the type can be
-- forward-declared: a recursive arm holds the wrapper by value behind the
-- variant's @std::shared_ptr@, and an alias to @std::variant<...>@ cannot be
-- named before its alternatives are complete. Arms are made by
-- @mlc::make_arm@, so releasing a deep chain takes bounded stack (STATE-8).
-- | The marshalling node of a generated type: the @MlcNode@ specialization
-- with its three walk steps declared.
--
-- The whole class goes out before any step body, so a body that reaches
-- this type -- an arm holding it, a record field of it -- finds a complete
-- class to name. Bodies follow as out-of-line member definitions, which is
-- how two generated types can marshal each other in either order.
printMarshalDecls :: [MDoc] -> MDoc -> MDoc
printMarshalDecls params name =
  vsep
    [ specializationHeader params
    , "struct MlcNode<" <> name <> "> {"
    , indent 4 $ vsep
        [ "static void size_step(MlcSizeWalk& w, const Schema* schema, const"
            <+> name <> "& obj, size_t idx);"
        , "static void write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const"
            <+> name <> "& obj, size_t idx);"
        , "static void read_step(MlcReadWalk& w, const Schema* schema, const void* data,"
            <+> name <> "* out, size_t idx);"
        ]
    , "};"
    ]

-- | @template<>@ for an explicit specialization, the parameter list for a
-- partial one.
specializationHeader :: [MDoc] -> MDoc
specializationHeader [] = "template<>"
specializationHeader params = printTemplateHeader params

-- | The header of an out-of-line member of a specialization: an explicit
-- specialization's members take none, a partial one's repeat its parameters.
memberHeader :: [MDoc] -> MDoc
memberHeader [] = ""
memberHeader params = printTemplateHeader params <> line

-- | The forward declarations and wrapper for a variant.
--
-- Emitted for EVERY variant before ANY arm body, because an arm may hold
-- another `data` type by value and would otherwise need that type's wrapper
-- to already exist. Splitting the two phases removes the ordering question
-- entirely, rather than answering it with a topological sort.
-- | Emit a C++ @enum class@ for an argument-free @data@ type.
--
-- A one-byte underlying type with explicit discriminants makes the native
-- value and the wire tag the same byte, so a constructor's declaration
-- ordinal needs no translation. Marshalling comes from the generic
-- one-byte path; only the declaration is emitted here.
--
-- An alphabet is instead an alias of @uint8_t@, with its symbols as
-- constants in a namespace of their own and a check of a run of bytes
-- (GEN-15).
printCppEnumDecl :: MDoc -> EnumArms -> MDoc
printCppEnumDecl name (EnumSymbols ss) =
  vsep
    [ "using" <+> name <+> "= ::std::uint8_t;"
    , "namespace" <+> pretty (alphabetNamespace (render name)) <+> "{"
    , indent 4 $ vsep $
        ["inline constexpr ::std::uint8_t" <+> pretty c <+> "=" <+> pretty b <> ";" | (c, b) <- ss]
          <> [ "inline ::std::size_t first_bad(const ::std::uint8_t* p, ::std::size_t n) {"
             , indent 4 $ vsep
                 [ "for (::std::size_t i = 0; i < n; i++) {"
                 , indent 4 ("switch (p[i]) {" <+> hsep ["case" <+> pretty b <> ":" | (_, b) <- ss] <+> "continue; default: return i; }")
                 , "}"
                 , "return n;"
                 ]
             , "}"
             ]
    , "}"
    ]
printCppEnumDecl name arms =
  vsep
    [ "enum class" <+> name <+> ": uint8_t {"
    , indent 4 (vsep [pretty c <+> "=" <+> pretty i <> "," | (c, i) <- armTags arms])
    , "};"
    ]

-- | The build-time check that a user's enum numbers its constructors by their
-- tags (CPP-10). A number standing in for the enum has none to check.
printCppEnumCheck :: Int -> MDoc -> EnumArms -> MDoc
printCppEnumCheck k name arms =
  vsep
    [ "template <typename T> constexpr bool" <+> check <> "() {"
    , indent 4 $ vsep
        [ "if constexpr (::std::is_enum_v<T>) {"
        , indent 4 $ vsep
            [ "static_assert(static_cast<long long>(T::" <> pretty c <> ") ==" <+> pretty i <> ", \"the C++ enum `" <> name
                <> "`, mapped to a morloc type, must number `" <> pretty c <> "` as" <+> pretty i
                <> ", its place in the morloc type: remove the enum's numbers, or make them equal\");"
            | (c, i) <- armTags arms ]
        , "}"
        , "return true;"
        ]
    , "}"
    , "static_assert(" <> check <> "<" <> name <> ">());"
    ]
  where
    check = "mlc_enum_check_" <> pretty k

-- | The namespace holding an alphabet's symbol constants: its name in lower
-- case, with a trailing underscore where that is reserved (GEN-15).
alphabetNamespace :: Text -> Text
alphabetNamespace n =
  let l = T.toLower n
   in if Set.member l cppReserved then l <> "_" else l

-- | C++20 keywords and alternative tokens, and the namespaces the standard
-- library and the runtime occupy.
cppReserved :: Set.Set Text
cppReserved = Set.fromList
  [ "alignas", "alignof", "and", "and_eq", "asm", "auto", "bitand", "bitor", "bool", "break", "case", "catch"
  , "char", "char8_t", "char16_t", "char32_t", "class", "compl", "concept", "const", "consteval", "constexpr"
  , "constinit", "const_cast", "continue", "co_await", "co_return", "co_yield", "decltype", "default", "delete"
  , "do", "double", "dynamic_cast", "else", "enum", "explicit", "export", "extern", "false", "float", "for"
  , "friend", "goto", "if", "inline", "int", "long", "mutable", "namespace", "new", "noexcept", "not", "not_eq"
  , "nullptr", "operator", "or", "or_eq", "private", "protected", "public", "register", "reinterpret_cast"
  , "requires", "return", "short", "signed", "sizeof", "static", "static_assert", "static_cast", "struct"
  , "switch", "template", "this", "thread_local", "throw", "true", "try", "typedef", "typeid", "typename"
  , "union", "unsigned", "using", "virtual", "void", "volatile", "wchar_t", "while", "xor", "xor_eq"
  , "std", "mlc"
  ]

-- | A variant's wrapper and its arms' forward declarations; with template
-- parameters, the wrapper and each arm are templates over them.
printCppVariantDecl :: [MDoc] -> MDoc -> [(Text, [MDoc])] -> MDoc
printCppVariantDecl params name arms =
  vsep
    [ vsep [templ <> "struct" <+> armName name c <> ";" | (c, _) <- arms]
    , templ <> "struct" <+> name <+> "{"
    , indent 4 ("std::variant<"
                  <> hsep (punctuate "," ["std::shared_ptr<const " <> armName self c <> ">" | (c, _) <- arms])
                  <> "> v;")
    , "};"
    ]
  where
    templ = templatePrefix params
    self = name <> printRecordTemplate params

-- | The arm bodies, emitted after every wrapper exists.
printCppVariantArms :: [MDoc] -> MDoc -> [(Text, [MDoc])] -> MDoc
printCppVariantArms params name arms = vsep [armStruct c ts | (c, ts) <- arms]
  where
    armStruct c ts =
      vsep
        [ templatePrefix params <> "struct" <+> armName name c <+> "{"
        , indent 4 (vsep [t <+> "f" <> pretty i <> ";" | (i, t) <- indexed ts])
        , "};"
        ]

templatePrefix :: [MDoc] -> MDoc
templatePrefix [] = ""
templatePrefix params = printTemplateHeader params <> " "

-- | The struct that holds one arm's fields: the wrapper's name with
-- @_<Constructor>@ appended to its HEAD. For a plain name that is
-- @Shape_Circle@; for a template instantiation the suffix goes before the
-- argument list, so @MyBox<int>@ has the arm @MyBox_Full<int>@ -- a
-- template of its own, taking the wrapper's arguments. A user who maps a
-- parameterized @data@ writes the arms to that convention.
armName :: MDoc -> Text -> MDoc
armName n c = pretty (armNameText (render n) c)

armNameText :: Text -> Text -> Text
armNameText n c =
  let (headT, args) = T.breakOn "<" n
  in headT <> "_" <> c <> args

-- | Emit the three walk steps of a variant wrapper.
--
-- The slot layout lives in the runtime; these only pick an arm. An arm with
-- fields hands its struct to the walk, which the arm's own node marshals.
printCppVariantSerializers :: [MDoc] -> MDoc -> [(Text, [MDoc])] -> MDoc
printCppVariantSerializers params name arms =
  vsep [sizeFn, "", toFn, "", fromFn]
  where
    idxArms = indexed arms

    armPayload i = "*std::get<" <> pretty i <> ">(obj.v)"

    sizeFn =
      vsep
        [ memberHeader params <> "void MlcNode<" <> name <> ">::size_step(MlcSizeWalk& w, const Schema* schema, const"
            <+> name <> "& obj, size_t) {"
        , indent 4 $ vsep
            [ "static_assert(mlc::const_arms<decltype(obj.v)>::value,"
            , indent 4 ("\"CPP-6: every arm of a data type is a std::shared_ptr<const T>\");")
            , "switch (obj.v.index()) {"
            , indent 4 $ vsep
                [ "case" <+> pretty i <> ":" <+>
                    (if null ts
                       then "w.total += schema->width; break;"
                       else "w.variant_payload(schema, schema->parameters["
                              <> pretty i <> "], " <> armPayload i <> "); break;")
                | (i, (_, ts)) <- idxArms ]
            , "}"
            ]
        , "}"
        ]

    toFn =
      vsep
        [ memberHeader params <> "void MlcNode<" <> name <> ">::write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const"
            <+> name <> "& obj, size_t) {"
        , indent 4 $ vsep
            [ "switch (obj.v.index()) {"
            , indent 4 $ vsep
                [ "case" <+> pretty i <> ":" <+>
                    (if null ts
                       then "write_variant_nullary(dest," <+> pretty i <> "); break;"
                       else "w.variant_payload(dest, schema->parameters["
                              <> pretty i <> "]," <+> pretty i <> ", " <> armPayload i <> "); break;")
                | (i, (_, ts)) <- idxArms ]
            , "}"
            ]
        , "}"
        ]

    fromFn =
      vsep
        [ memberHeader params <> "void MlcNode<" <> name <> ">::read_step(MlcReadWalk& w, const Schema* schema, const void* data,"
            <+> name <> "* out, size_t) {"
        , indent 4 $ vsep
            [ "switch (read_variant_tag(data)) {"
            , indent 4 $ vsep
                [ "case" <+> pretty i <> ":" <+>
                    (if null ts
                       then "out->v = mlc::make_arm<" <> armName name c <> ">(); break;"
                       else "{ auto arm = mlc::make_arm<" <> armName name c
                              <> ">(); out->v = arm; w.variant_payload(schema->parameters["
                              <> pretty i <> "], data, arm.get()); break; }")
                | (i, (c, ts)) <- idxArms ]
            , indent 0 ("default: throw std::runtime_error(\"" <> name
                          <> ": no constructor for this tag\");")
            , "}"
            ]
        , "}"
        ]

-- | A field marshalled through its wire form, built from @obj.fN@ and
-- rebuilt from @mlc_r@.
data WireField = WireField
  { wfToWire :: [MDoc]
  , wfWire :: MDoc
  , wfRawType :: MDoc
  , wfFromWire :: [MDoc]
  , wfNative :: MDoc
  }

-- | The three walk steps of an arm struct whose fields @f0..@ have the given
-- types; a field with a 'WireField' crosses as its wire form.
printArmMarshallers :: MDoc -> [(MDoc, Maybe WireField)] -> MDoc
printArmMarshallers rtype fields =
  vsep
    [ step "write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const" "& obj, size_t)" [] writeField
    , step "read_step(MlcReadWalk& w, const Schema* schema, const void* data," "* out, size_t)" [] readField
    , step "size_step(MlcSizeWalk& w, const Schema* schema, const" "& obj, size_t)" ["w.total += schema->width;"] sizeField
    ]
  where
    step sig post prelude fieldDoc =
      vsep
        [ "void MlcNode<" <> rtype <> ">::" <> sig <+> rtype <> post
        , "{"
        , indent 4 (vsep (prelude <> mapIndexed fieldDoc fields))
        , "}"
        ]
    key i = "f" <> pretty i
    param i = "schema->parameters[" <> pretty i <> "]"
    dst i = "(char*)dest + schema->offsets[" <> pretty i <> "]"
    src i = "(const char*)data + schema->offsets[" <> pretty i <> "]"
    -- GEN-14: the field's wire form, made once per write and shared by the
    -- size and write walks.
    kept i wf =
      [ "auto mlc_make = [&] {"
      , indent 4 (vsep (wfToWire wf <> ["return " <> wfWire wf <> ";"]))
      , "};"
      , "const auto& mlc_w = mlc_converted<std::decay_t<decltype(mlc_make())>>(w, " <> param i <> ", &obj."
          <> key i <> ", &mlc_field_tag<" <> rtype <> ", " <> pretty i <> ">, mlc_make);"
      ]
    writeField :: Int -> (MDoc, Maybe WireField) -> MDoc
    writeField i (_, Nothing) = "w.child(" <> param i <> ", " <> dst i <> ", obj." <> key i <> ");"
    writeField i (_, Just wf) =
      braces' (kept i wf <> ["w.child(" <> param i <> ", " <> dst i <> ", mlc_w);"])
    sizeField :: Int -> (MDoc, Maybe WireField) -> MDoc
    sizeField i (_, Nothing) = "w.child(" <> param i <> ", obj." <> key i <> ", true);"
    sizeField i (_, Just wf) =
      braces' (kept i wf <> ["w.child(" <> param i <> ", mlc_w, true);"])
    readField :: Int -> (MDoc, Maybe WireField) -> MDoc
    readField i (_, Nothing) = "w.child(" <> param i <> ", " <> src i <> ", &out->" <> key i <> ");"
    readField i (t, Just wf) =
      braces'
        [ "auto mlc_raw = std::make_shared<" <> wfRawType wf <> ">();"
        , "w.keep.push_back(mlc_raw);"
        , "w.after(+[](MlcReadWalk&, const Schema*, const void* mlc_d, void* mlc_o, size_t) {"
        , indent 4 $ vsep $
            ["const" <+> wfRawType wf <> "& mlc_r = *static_cast<const" <+> wfRawType wf <> "*>(mlc_d);"]
              <> wfFromWire wf
              <> ["*static_cast<" <> t <> "*>(mlc_o) = " <> wfNative wf <> ";"]
        , "}, schema, mlc_raw.get(), &out->" <> key i <> ");"
        , "w.child(" <> param i <> ", " <> src i <> ", mlc_raw.get());"
        ]
    braces' xs = vsep ["{", indent 4 (vsep xs), "}"]

printStructTypedef ::
  [MDoc] -> -- template parameters (e.g., ["T"])
  MDoc -> -- the name of the structure (e.g., "Person")
  Bool -> -- whether it declares a defaulted equality
  [(MDoc, MDoc)] -> -- key and type for all fields
  MDoc
printStructTypedef params rname eq fields = vsep [template, struct]
  where
    template = printTemplateHeader params
    struct =
      block
        4
        ("struct" <+> rname)
        (vsep ([t <+> k <> ";" | (k, t) <- fields] <> [equality | eq]))
        <> ";"
    equality = "bool operator==(const" <+> rname <> "&) const = default;"

-- | The struct holding a handle's fields: @R_fields@ for @R@, and for a
-- template instance the suffix goes before the arguments (@R_fields<int>@).
handleFields :: MDoc -> MDoc
handleFields n = armName n "fields"

-- | A record that refers to itself, declared as a handle to its fields
-- (CPP-6). A template over parameters defines its constructors in the
-- class, and takes its fields only as exactly its fields type: deciding
-- whether the handle can be moved must not instantiate the fields struct,
-- which holds the handle.
printHandleDecl :: [MDoc] -> MDoc -> MDoc
printHandleDecl params name =
  vsep
    [ templatePrefix params <> "struct" <+> name
    , "{"
    , "    std::shared_ptr<const " <> fields <> "> p;"
    , indent 4 (vsep ctors)
    , "    explicit " <> name <> "(std::shared_ptr<const " <> fields <> "> q) : p(std::move(q)) {}"
    , "    " <> name <> "(const " <> name <> "&) = default;"
    , "    " <> name <> "(" <> name <> "&&) noexcept = default;"
    , "    " <> name <> "& operator=(const " <> name <> "&) = default;"
    , "    " <> name <> "& operator=(" <> name <> "&&) noexcept = default;"
    , "    const " <> fields <> "* operator->() const { return p.get(); }"
    , "    const " <> fields <> "& operator*() const { return *p; }"
    , "};"
    ]
  where
    fields = handleFields (name <> printRecordTemplate params)
    ctors
      | null params = [name <> "();", "explicit " <> name <> "(" <> fields <> " f);"]
      | otherwise =
          [ name <> "() {"
          , "    static const auto mlc_empty = std::shared_ptr<const " <> fields <> ">(std::make_shared<" <> fields <> ">());"
          , "    p = mlc_empty;"
          , "}"
          , "template <class F> requires std::is_same_v<F, " <> fields <> ">"
          , "#ifdef MLC_REC_HPP"
          , "explicit " <> name <> "(F f) : p(mlc::make_arm<" <> fields <> ">(std::move(f))) {}"
          , "#else"
          , "explicit " <> name <> "(F f) : p(std::make_shared<" <> fields <> ">(std::move(f))) {}"
          , "#endif"
          ]

-- | The definitions of a handle's constructors, after its fields struct; a
-- template's are in its class.
printHandleDefs :: [MDoc] -> MDoc -> MDoc
printHandleDefs (_ : _) _ = ""
printHandleDefs [] name =
  vsep
    [ "inline " <> name <> "::" <> name <> "() {"
    , "    static const auto mlc_empty = std::shared_ptr<const " <> fields <> ">(std::make_shared<" <> fields <> ">());"
    , "    p = mlc_empty;"
    , "}"
    , "#ifdef MLC_REC_HPP"
    , "inline " <> name <> "::" <> name <> "(" <> fields <> " f) : p(mlc::make_arm<" <> fields <> ">(std::move(f))) {}"
    , "#else"
    , "inline " <> name <> "::" <> name <> "(" <> fields <> " f) : p(std::make_shared<" <> fields <> ">(std::move(f))) {}"
    , "#endif"
    ]
  where
    fields = handleFields name

-- | Render the write step of a struct: each field into its slot.
printSerializer ::
  [MDoc] -> -- template parameters
  MDoc -> -- type of thing being serialized
  [(MDoc, MDoc)] -> -- key and type for all fields
  MDoc
printSerializer = printSerializerWith False

-- | The write step of a struct, or of a handle (CPP-6) when the flag is set.
printSerializerWith ::
  Bool ->
  [MDoc] ->
  MDoc ->
  [(MDoc, MDoc)] ->
  MDoc
printSerializerWith handle params rtype fields =
  [idoc|
#{memberHeader params}void MlcNode<#{rtype}>::write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const #{rtype}& obj, size_t)
{
#{block 4 "" (vsep (mapIndexed writeField (map fst fields)))}
}
|]
  where
    writeField :: Int -> MDoc -> MDoc
    writeField idx key =
      [idoc|w.child(schema->parameters[#{pretty idx}], (char*)dest + schema->offsets[#{pretty idx}], obj#{member}#{key});|]
    member = if handle then "->" else "." :: MDoc

-- | Render the read and size steps of a struct.
printDeserializer ::
  [MDoc] -> -- template parameters
  MDoc -> -- type of thing being deserialized
  [(MDoc, MDoc)] -> -- key and type for all fields
  MDoc
printDeserializer = printDeserializerWith False

-- | The read and size steps of a struct, or of a handle (CPP-6) when the
-- flag is set.
printDeserializerWith ::
  Bool ->
  [MDoc] ->
  MDoc ->
  [(MDoc, MDoc)] ->
  MDoc
printDeserializerWith handle params rtype fields =
  [idoc|
#{memberHeader params}void MlcNode<#{rtype}>::read_step(MlcReadWalk& w, const Schema* schema, const void* data, #{rtype}* out, size_t)
{
#{block 4 "" (vsep (open <> mapIndexed readField (map fst fields)))}
}

#{memberHeader params}void MlcNode<#{rtype}>::size_step(MlcSizeWalk& w, const Schema* schema, const #{rtype}& obj, size_t)
{
    w.total += schema->width;
#{block 4 "" (vsep (mapIndexed sizeField (map fst fields)))}
}
|]
  where
    open =
      [ "auto mlc_node = mlc::make_arm<" <> handleFields rtype <> ">();" | handle ]
        <> [ "*out = " <> rtype <> "(mlc_node);" | handle ]
    target = if handle then "mlc_node->" else "out->" :: MDoc
    readField :: Int -> MDoc -> MDoc
    readField idx key =
      [idoc|w.child(schema->parameters[#{pretty idx}], (const char*)data + schema->offsets[#{pretty idx}], &#{target}#{key});|]

    -- A field's fixed width lies inside the record's, so only its tail counts.
    member = if handle then "->" else "." :: MDoc
    sizeField :: Int -> MDoc -> MDoc
    sizeField idx key =
      [idoc|w.child(schema->parameters[#{pretty idx}], obj#{member}#{key}, true);|]

-- | How a record's field reaches the wire (GEN-14).
data FieldConv
  = NoConv
  -- ^ written as it is held
  | AlwaysConv
  -- ^ through its 'MlcFieldConv' specialisation
  | ConvByInstance
  -- ^ through its specialisation for the instance at hand, if it has one

-- | The write, read and size steps of a generated record, each field
-- converted as its mode says. A converted value is made once per write
-- (GEN-14): the size walk makes it and the write walk reuses it.
printRecordMarshallers :: Bool -> [MDoc] -> MDoc -> [(MDoc, FieldConv)] -> MDoc
printRecordMarshallers handle params rtype fields =
  vsep
    [ step "write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const" "& obj, size_t)" [] writeField
    , step "read_step(MlcReadWalk& w, const Schema* schema, const void* data," "* out, size_t)" open readField
    , step "size_step(MlcSizeWalk& w, const Schema* schema, const" "& obj, size_t)" ["w.total += schema->width;"] sizeField
    ]
  where
    step sig post prelude fieldDoc =
      vsep
        [ memberHeader params <> "void MlcNode<" <> rtype <> ">::" <> sig <+> rtype <> post
        , "{"
        , indent 4 (vsep (prelude <> mapIndexed fieldDoc fields))
        , "}"
        ]
    member = if handle then "->" else "." :: MDoc
    open =
      [ "auto mlc_node = mlc::make_arm<" <> handleFields rtype <> ">();" | handle ]
        <> [ "*out = " <> rtype <> "(mlc_node);" | handle ]
    target = if handle then "mlc_node->" else "out->" :: MDoc
    param i = "schema->parameters[" <> pretty i <> "]"
    dst i = "(char*)dest + schema->offsets[" <> pretty i <> "]"
    src i = "(const char*)data + schema->offsets[" <> pretty i <> "]"
    conv i = "using mlc_c = MlcFieldConv<" <> rtype <> ", " <> pretty i <> ">;"
    made i key = "const auto& mlc_v = mlc_converted<typename mlc_c::raw>(w, " <> param i <> ", &obj" <> member <> key <> ", &mlc_field_tag<" <> rtype <> ", " <> "mlc_c::index>, [&] { return mlc_c::to_raw(obj" <> member <> key <> "); });"
    byMode i mode plain converted = case mode of
      NoConv -> plain
      AlwaysConv -> braces' (conv i : converted)
      ConvByInstance ->
        vsep
          [ "if constexpr (MlcFieldConv<" <> rtype <> ", " <> pretty i <> ">::converts) {"
          , indent 4 (vsep (conv i : converted))
          , "} else {"
          , indent 4 plain
          , "}"
          ]
    writeField i (key, mode) =
      byMode i mode
        ("w.child(" <> param i <> ", " <> dst i <> ", obj" <> member <> key <> ");")
        [made i key, "w.child(" <> param i <> ", " <> dst i <> ", mlc_v);"]
    sizeField i (key, mode) =
      byMode i mode
        ("w.child(" <> param i <> ", obj" <> member <> key <> ", true);")
        [made i key, "w.child(" <> param i <> ", mlc_v, true);"]
    readField i (key, mode) =
      byMode i mode
        ("w.child(" <> param i <> ", " <> src i <> ", &" <> target <> key <> ");")
        [ "auto mlc_raw = std::make_shared<typename mlc_c::raw>();"
        , "w.keep.push_back(mlc_raw);"
        , "w.after(+[](MlcReadWalk&, const Schema*, const void* mlc_d, void* mlc_o, size_t) {"
        , "    *static_cast<typename mlc_c::native*>(mlc_o) = mlc_c::from_raw(*static_cast<const typename mlc_c::raw*>(mlc_d));"
        , "}, schema, mlc_raw.get(), &" <> target <> key <> ");"
        , "w.child(" <> param i <> ", " <> src i <> ", mlc_raw.get());"
        ]
    braces' xs = vsep ["{", indent 4 (vsep xs), "}"]

-- | The conversion of one field of one record instance (GEN-14): its native
-- type, the type it is written as, and the statements and expression each
-- way (from @mlc_x@, the field, and from @mlc_r@, the written value).
printFieldConv :: MDoc -> Int -> MDoc -> MDoc -> ([MDoc], MDoc) -> ([MDoc], MDoc) -> MDoc
printFieldConv rtype i native raw (toStmts, toE) (fromStmts, fromE) =
  vsep
    [ "template<>"
    , "struct MlcFieldConv<" <> rtype <> ", " <> pretty i <> "> {"
    , indent 4 $ vsep
        [ "static constexpr bool converts = true;"
        , "static constexpr size_t index = " <> pretty i <> ";"
        , "using native = " <> native <> ";"
        , "using raw = " <> raw <> ";"
        , "static raw to_raw(const native& mlc_x) {"
        , indent 4 (vsep (toStmts <> ["return " <> toE <> ";"]))
        , "}"
        , "static native from_raw(const raw& mlc_r) {"
        , indent 4 (vsep (fromStmts <> ["return " <> fromE <> ";"]))
        , "}"
        ]
    , "};"
    ]

-- | The field of an instance that is written as it is held (GEN-14).
printFieldNoConv :: MDoc -> Int -> MDoc
printFieldNoConv rtype i =
  vsep
    [ "template<>"
    , "struct MlcFieldConv<" <> rtype <> ", " <> pretty i <> "> {"
    , "    static constexpr bool converts = false;"
    , "};"
    ]

gatherFn :: Bool -> MDoc
gatherFn True = "_mlc_gather_native"
gatherFn False = "_mlc_gather_file"

-- | The accumulator and batch types of a fold, which its helper cannot
-- deduce from a callable.
foldTypes :: Maybe IType -> Maybe IType -> MDoc
foldTypes (Just b) (Just l) = "<" <> renderIType b <> ", " <> renderIType l <> ">"
foldTypes _ _ = ""

