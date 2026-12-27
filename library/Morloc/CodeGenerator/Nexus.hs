{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.CodeGenerator.Nexus
Description : Generate the @manifest.json@ file consumed by the pre-compiled nexus
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Produces the standalone @manifest.json@ that the shared nexus binary reads
at startup, plus the thin shell launcher wrappers that point at it. The
manifest describes all exported subcommands, their argument types, help
text, and which (build-dir-relative) pool executables to dispatch to.
-}
module Morloc.CodeGenerator.Nexus
  ( generate
  , integerInRange
  , base64Length
  , usedWorkingTrees
  ) where

import Morloc.Intrinsics (intrinsicIsFallible)
import qualified Morloc.Env as Env
import Data.Foldable (toList)
import Morloc.Data.Zip (indexed, indexedFrom, zipExact, zipSame)
import qualified Control.Monad as CM
import Morloc.CodeGenerator.DimContract (dimConstraints)
import Morloc.System (shellQuote)
import qualified Control.Monad.State as CMS
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Decoding.ByteString as AesonDec
import qualified Data.Aeson.Decoding.Tokens as AesonTok
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import Data.Word (Word64, Word8)
import qualified Data.Map as Map
import qualified Data.Scientific as DS
import Data.Set (Set)
import qualified Data.List as List
import qualified System.Directory as SD
import System.FilePath (addTrailingPathSeparator)
import qualified System.FilePath as FP
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as MT
import qualified Morloc.Build.Params as BP
import qualified Data.Text.Encoding as TE
import qualified Data.Time.Clock.POSIX as Time
import qualified Data.Vector as V
import qualified Morloc.BaseTypes as MBT
import qualified Morloc.CodeGenerator.Docstrings as Docstrings
import Morloc.CodeGenerator.Docstrings (underOptional)
import qualified Morloc.CodeGenerator.Infer as Infer
import Morloc.CodeGenerator.LogTemplate (RenderedRunLog (..), renderRunLogTemplate)
import Morloc.CodeGenerator.Namespace
import Morloc.CodeGenerator.Express (recursiveTargetOf)
import qualified Morloc.CodeGenerator.EnvSpec as ES
import qualified Morloc.CodeGenerator.IFile as IFile
import qualified Morloc.CodeGenerator.NumericLiteral as NL
import qualified Morloc.CodeGenerator.Serial as Serial
import Morloc.CodeGenerator.SchemaText (WireFault (..), maxSchemaDepth)
import Morloc.CodeGenerator.Serial (WireScalar (..), WireShape (..), wireShape, generalTypeToSerialAST, generalWireOf)
import qualified Morloc.Config as MC
import Morloc.Data.Doc (concatWith, hardline, indent, line, pretty, render, squotes, vcat, (<+>))
import Morloc.Data.Json
import qualified Morloc.LangRegistry as LR
import qualified Morloc.Data.GMap as GMap
import qualified Morloc.Data.PoolHash as PoolHash
import qualified Morloc.Language as ML
import qualified Morloc.Frontend.Instances as FI
import Morloc.Typecheck.Internal (indexMethods, sliceMethods)
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE
import qualified Morloc.Version
import Morloc.ProgramBuilder.Build (BuildDirs (..), resolveBuildDirs)
import Morloc.ProgramBuilder.Paths (buildDirName, resolveDatafileAgainstRoot)

-- ======================================================================
-- Data types
-- ======================================================================

cLang :: ML.Lang
cLang = Lang "c" "c"

data FData = FData
  { fdataSocket :: Socket
  , fdataSubcommand :: Text
    -- ^ CLI subcommand name (post `--' @name` rename if any).
  , fdataTermName :: Text
    -- ^ Original term name at the Haskell/morloc source level.
    -- Distinct from 'fdataSubcommand' when the user wrote a
    -- `--' @name` docstring atom to expose a different name on the
    -- CLI. Terminal-action mangling (`mangleTerminalName`) at
    -- desugar time uses the ORIGINAL term name, so downstream
    -- consumers (manifest terminals emission, parent-arg-doc
    -- inheritance) must use this field, NOT 'fdataSubcommand', to
    -- reconstruct the mangled child name.
  , fdataMid :: Int
  , fdataType :: Type
  , fdataSubSockets :: [Socket]
  , fdataArgSchemas :: [WireSchema]
  , fdataArgAsts :: [SerialAST]
    -- ^ Per-arg SerialAST, index-aligned with 'fdataArgSchemas'.
  , fdataReturnAst :: SerialAST
    -- ^ The return's SerialAST. Says which constructors this command
    -- actually packs, which the type glossary needs and cannot get from
    -- the signature alone.
  , fdataReturnSchema :: Text
  , fdataReturnGeneralSchema :: Text
    -- ^ The return's wire schema with concrete-type hints stripped.
    -- 'fdataReturnSchema' is what the pool speaks and is what dispatch
    -- uses; this is what the interface publishes, so it does not move
    -- when the implementation language does.
  , fdataCmdDocSet :: CmdDocSet
  , fdataDims :: [Text]
  }

-- | The arm field schemas of each argument of a command, as its final
-- argument list (after inheritance) documents it: a sum-type argument's,
-- else none. The lists are aligned, which 'generate' has checked.
argArmSchemas :: [CmdArg] -> [SerialAST] -> MorlocMonad [[(Text, [Text])]]
argArmSchemas args asts = mapM one (zipSame args asts)
  where
    one (CmdArgAlt _, ast) = altArmFieldSchemas ast
    one _ = return []

wireOf :: Int -> SerialAST -> MorlocMonad WireSchema
wireOf i = MM.liftEither . Serial.wireSchema i


data GastData = GastData
  { commandName :: Text
    -- ^ CLI subcommand name (post `--' @name` rename if any).
  , commandTermName :: Text
    -- ^ Original term name. Same rationale as 'fdataTermName'.
  , commandMid :: Int
  , commandDims :: [Text]
    -- ^ The @dims@ constraints of its input (DIM-3).
  , commandType :: Type
  , commandDocs :: CmdDocSet
  , commandExpr :: NexusExpr
  , commandReturnSchema :: Text
  , commandReturnGeneralSchema :: Text
    -- ^ Hint-stripped return schema. Same role as
    -- 'fdataReturnGeneralSchema'.
  , commandArgSchemas :: [WireSchema]
  , commandArgAsts :: [SerialAST]
    -- ^ Per-arg SerialAST, index-aligned with 'commandArgSchemas'.
  , commandReturnAst :: SerialAST
    -- ^ Same role as 'fdataReturnAst'.
  }

-- | Slice of a parent command's 'CmdDocSet' that internal
-- (`mlcp_<parent>_<long>`) terminal-action commands inherit. The
-- internal's 'Frontend/Desugar' synthesis emits an @AssE@ without a
-- @SigE@, so its own 'CmdDocSet' has default 'cmdDocArgs' and empty
-- return-doc description. Kept out of the slice: the internal's
-- return Type differs (parent may return @Set Str@, internal
-- @<IO> ()@); 'cmdDocTerminals' must stay empty to prevent recursive
-- composition; 'cmdDocDesc' / 'cmdDocName' stay the internal's own.
data ParentDocSlice = ParentDocSlice
  { parentArgs :: [CmdArg]
  , parentRetDesc :: [Text]
  }

-- | Uniform accessor over 'FData' / 'GastData' so terminal-action
-- inheritance doesn't repeat itself for the two shapes.
class HasCmdDocSet a where
  termNameOf   :: a -> EVar
  docSetOf     :: a -> CmdDocSet
  setDocSet    :: CmdDocSet -> a -> a
  argAstsOf    :: a -> [SerialAST]

instance HasCmdDocSet FData where
  termNameOf = EV . fdataTermName
  docSetOf = fdataCmdDocSet
  setDocSet ds fd = fd { fdataCmdDocSet = ds }
  argAstsOf = fdataArgAsts

instance HasCmdDocSet GastData where
  termNameOf = EV . commandTermName
  docSetOf = commandDocs
  setDocSet ds g = g { commandDocs = ds }
  argAstsOf = commandArgAsts

-- | A replay entry ('mangleReplayName') reads files the stage of a
-- multi-output run wrote: every argument is a packet file to load, except
-- an @IFile@, which is the file itself and is handed on by its path.
stageReplayArgs :: HasCmdDocSet a => Set.Set EVar -> a -> a
stageReplayArgs replayEntries x
  | Set.member (termNameOf x) replayEntries
  , Just pairs <- zipExact (cmdDocArgs ds) (argAstsOf x) =
      setDocSet ds { cmdDocArgs = map (uncurry stage) pairs } x
  | otherwise = x
  where
    ds = docSetOf x
    stage (CmdArgPos r) ast
      | underOptional (wireShape ast) /= WIFile = CmdArgPos r { argPosDocSource = Just SourceFile }
    stage a _ = a

-- | Map from each compiler-synthesized `--' @with` internal command
-- name (the mangled `mlcp_<parent>_<long>`) to the parent's inherit
-- slice. Keying uses the ORIGINAL term name: 'synthWithBinding'
-- mangles pre-rename, so a parent renamed by its name directive still exposes its
-- child as @mlcp_<termname>_<long>@.
buildTerminalParentArgMap :: [FData] -> [GastData] -> Map.Map EVar ParentDocSlice
buildTerminalParentArgMap fdata gasts =
  Map.fromList (concatMap entriesFor fdata ++ concatMap entriesFor gasts)
  where
    entriesFor :: HasCmdDocSet a => a -> [(EVar, ParentDocSlice)]
    entriesFor x =
      let ds = docSetOf x
          slice = ParentDocSlice
                    { parentArgs = cmdDocArgs ds
                    , parentRetDesc = snd (cmdDocRet ds)
                    }
       in [ (mangleTerminalName (termNameOf x) (wsLong w), slice)
          | w <- cmdDocTerminals ds
          ]

inheritParentArgDocs :: HasCmdDocSet a => Map.Map EVar ParentDocSlice -> a -> a
inheritParentArgDocs parentMap x =
  case Map.lookup (termNameOf x) parentMap of
    Just slice -> setDocSet (applyParentSlice slice (docSetOf x)) x
    Nothing    -> x

-- | Where what a command writes is described: a program command's own
-- signature, or the signature of an action's handler. A command's parse
-- entry writes what the command writes; an action's entries, fresh, replayed
-- or parsed, write what its handler returns.
data OutputOrigin = FromCommand EVar | FromAction EVar Text

originOf :: Map.Map EVar (EVar, CompanionRole) -> EVar -> OutputOrigin
originOf companions ev = case Map.lookup ev companions of
  Nothing -> FromCommand ev
  Just (c, RoleParse Nothing) -> FromCommand c
  Just (c, RoleParse (Just long)) -> FromAction c long
  Just (c, RoleAction long) -> FromAction c long
  Just (c, RoleReplay long) -> FromAction c long

-- | Give every command the return encoding (WIRE-13) of its origin, and a
-- parse entry its command's media type.
inheritOutputOrigins :: HasCmdDocSet a => [FData] -> [GastData] -> [a] -> MorlocMonad [a]
inheritOutputOrigins fdata gasts xs = do
  companions <- MM.gets stateCompanionOf
  actionSigs <- MM.gets stateActionSigs
  let commands = Map.fromList $ [(termNameOf x, (fdataMid x, docSetOf x)) | x <- fdata]
                              <> [(termNameOf x, (commandMid x, docSetOf x)) | x <- gasts]
      inherit x = do
        let ev = termNameOf x
            ds = docSetOf x
        case originOf companions ev of
          FromCommand c
            | c == ev -> do
                when (isInternalTerminalName (unEVar ev)) $
                  MM.throwCompilerBug ("the internal command" <+> pretty ev <+> "has no origin")
                return x
            | otherwise -> case Map.lookup c commands of
                Just (_, cds) -> return $ setDocSet ds
                  { cmdDocRetMime = cmdDocRetMime cds
                  , cmdDocRetEncoding = cmdDocRetEncoding cds
                  } x
                Nothing -> MM.throwCompilerBug ("the command" <+> pretty c <+> "of" <+> pretty ev <+> "is missing")
          FromAction c long -> case Map.lookup c commands of
            Nothing -> MM.throwCompilerBug ("the command" <+> pretty c <+> "of" <+> pretty ev <+> "is missing")
            Just (i, _) -> do
              -- an unsigned handler's return carries no docstring (DOC-3)
              enc <- maybe (return Nothing) (Docstrings.returnEncoding i . snd) (Map.lookup (c, long) actionSigs)
              return $ setDocSet ds {cmdDocRetEncoding = enc} x
  mapM inherit xs

-- | Overlay a parent's slice onto an internal command's own
-- 'CmdDocSet': parent arg specs replace the internal's defaults;
-- parent's return-doc description fills the internal's only when the
-- internal has none. Return Type stays the internal's own.
applyParentSlice :: ParentDocSlice -> CmdDocSet -> CmdDocSet
applyParentSlice slice ds =
  let (retT, retDesc) = cmdDocRet ds
      retDesc' = if null retDesc then parentRetDesc slice else retDesc
   in ds
        { cmdDocArgs = parentArgs slice
        , cmdDocRet = (retT, retDesc')
        }

data NexusExpr
  = AppX Text NexusExpr [NexusExpr]
  | CallX Text Text [NexusExpr]
  -- ^ a call of a named function: result schema, name, arguments
  | NamedX [(Text, NexusExpr)] NexusExpr
  -- ^ the named functions an expression calls (callees first), and the
  -- expression
  | LamX [Text] NexusExpr
  | BndX Text Text
  | PatX Text Pattern
  | LstX Text [NexusExpr]
  | TupX Text [NexusExpr]
  | NamX Text [(Text, NexusExpr)]
  | StrX Text Text
  | LitX LitType Text
  | EnumX Text Int
  -- ^ a constructor of an enum: its schema and its tag byte
  | ShowX Text NexusExpr  -- schema (return type = Str), child expression
  | ReadX Text NexusExpr  -- schema (return type = ?a), child expression
  | HashX Text NexusExpr  -- schema + child -> Str (xxhash hex)
  | CompareX Text Text NexusExpr -- "eq" or "le", schema (Bool), the pair compared
  | ConvertX Text Text NexusExpr -- "widen" or "narrow", target schema, the value
  | SaveX SaveFormat Text NexusExpr NexusExpr NexusExpr
  -- ^ format + schema + level + value + path -> (). For a voidstar save
  -- the level is a 0-9 zstd-preset expression evaluated at runtime; for
  -- JSON it is always a zero literal, since a JSON file carries no
  -- compression.
  | LoadX Text NexusExpr  -- schema + path -> ?a
  | OptX Text NexusExpr   -- ?T schema wrapping a child of inner type T
                          -- (Just-coerce: at runtime sets tag=1 and writes
                          -- the child into the optional's inner slot).
  | OptNullX Text         -- absent ?T: at runtime sets tag=0 and leaves the
                          -- inner slot zero. Schema is the outer ?T schema so
                          -- the slot has the right width inside arrays/records.
  | TagTestX Text NexusExpr Int
  | CtorFieldX Text NexusExpr Int Int
  | ListLenTestX Text NexusExpr Int
      -- ^ schema (Bool), list, length: does the list have exactly this many
      -- elements. Emitted only by the desugar's list-pattern lowering.
  | CtorMakeX Text Int [NexusExpr]
      -- ^ schema (Bool), subject, constructor. Compares the one-byte tags of
      -- two `data` values. The nexus answers this itself: the tag is a byte
      -- it already holds, so a pattern match on an enum in a pure morloc
      -- function costs no pool dispatch. Emitted only by the desugar's
      -- constructor-pattern lowering.
  | MapX Text NexusExpr NexusExpr  -- schema (return type = List b), lambda, list.
                                   -- Emits the runtime Map intrinsic: per-element
                                   -- loop applying the lambda body to each input
                                   -- element. Only the desugar's bracket-accessor
                                   -- lowering generates this; there is no
                                   -- user-facing @map syntax.
  -- The schema in each variant is the result type's schema. For
  -- handle-returning intrinsics the schema is the IFile a type (which
  -- newtypes to UInt64 = "u8" at the wire level). For bracket/struct
  -- access the schema is the materialised result type.
  | OpenX     Text Word8 NexusExpr  -- schema, kind byte, path expr -> handle
  | CloseX    NexusExpr             -- handle expr -> () (no schema needed)
  | FSchemaX  Text NexusExpr        -- schema (Str), path expr -> schema string
  | FLengthX  Text NexusExpr        -- schema (Int), handle expr -> total element count
  | IFileWalkX Text NexusExpr Text [NexusExpr]
      -- ^ Unified IFile pattern walker: result schema, handle, path
      -- string (e.g. ".1.[]"), runtime args in DFS order. Each bracket
      -- step in the path consumes args (1 for `.[]`, 3 for `.[:]`).
  | NextX     Text NexusExpr        -- result schema ([a]), IStream handle expr
  | StreamLayoutX Text NexusExpr    -- result schema ([(U64,U64,U64)]), IFile handle expr
  | StreamX   Text NexusExpr        -- result schema (IStream a), IFile handle expr
  | OpenOStreamX Text NexusExpr     -- element schema, path expr (typed OStream open)
  | WriteX    Text NexusExpr NexusExpr NexusExpr -- value [a] schema, level, value, handle
  | AppendX   Text NexusExpr        -- element schema, path expr
  | ConcatX   NexusExpr NexusExpr   -- paths [Str], dest Str
  | FlushX    NexusExpr             -- handle expr -> () (force buffer flush)
  | StdinX    Text                  -- element schema (a) -- @stdin :: <IO> IStream a
  | StdoutX   Text                  -- element schema (a) -- @stdout :: <IO> OStream a
  | StderrX   Text                  -- element schema (a) -- @stderr :: <IO> OStream a
  | ThrowX    NexusExpr             -- message expr -> raise MorlocError with msg
  | TryX      Text NexusExpr
    -- ^ result schema (@Try Str a@), body. Evaluate the body under a
    -- catch and materialize @Ok value@ or @Err message@ into the result.
  | CondX     Text [([(Text, NexusExpr)], NexusExpr, NexusExpr)] NexusExpr
    -- ^ result schema, arms, else value: a chain of guards as one node, so
    -- its manifest depth does not grow with its length (EMIT-5). An arm is
    -- the lets written before its test, which scope over the rest of the
    -- chain, its test and its value.
  | ChainX    Text Bool [([(Text, NexusExpr)], NexusExpr)]
    -- ^ Bool schema, and (@True@) or or, operands each with the lets
    -- written before it: a chain of one short-circuit operator as one node
    -- (EMIT-5).
  | LetsX     Text [(Text, NexusExpr)] NexusExpr
    -- ^ result schema, lets in order, body: a run of nested lets as one
    -- node (EMIT-5).
  | IfX       Text NexusExpr NexusExpr NexusExpr
    -- ^ result schema, condition (Bool), then-branch, else-branch. The
    -- pure-nexus conditional: evaluate the condition and materialize the
    -- taken branch. The condition is currently a Bool literal or a bound
    -- Bool argument -- the pure evaluator has no comparison operators yet.

data LitType = F32X | F64X | I8X | I16X | I32X | I64X | U8X | U16X | U32X | U64X | BoolX | NullX | IntX

-- ======================================================================
-- Data extraction
-- ======================================================================

makeFData ::
  (AnnoS (Indexed Type) One (Indexed Lang), CmdDocSet) ->
  MorlocMonad (Type, Int, Lang, CmdDocSet, [Socket])
makeFData (e@(AnnoS (Idx i t) (Idx _ lang) _), d) = do
  sockets <- findSockets e
  return (t, i, lang, d, sockets)

findSockets :: AnnoS e One (Indexed Lang) -> MorlocMonad [Socket]
findSockets rAST = do
  registry <- MM.gets stateLangRegistry
  -- Collapse guest members onto their pool host (futhark -> cpp) so a
  -- co-located member never enumerates its own socket/pool in the manifest.
  return . map (MC.setupServerAndSocket registry) . unique . map (LR.poolOf registry) $ findAllLangsSAnno rAST

findAllLangsSAnno :: (Foldable f) => AnnoS e f (Indexed Lang) -> [Lang]
findAllLangsSAnno = foldAnnoS (\(AnnoS _ (Idx _ lang) _) -> [lang])

-- | A `@mime` return must serialize as raw bytes or text -- the shapes the
-- daemon's HTTP body and the CLI `-f raw` path emit verbatim: `Str`, `[Str]`,
-- `Vector U8`, `[Vector U8]`. Classified on the SerialAST (post-alias and
-- packer-transparent) so it can't drift from the alias name; mirrors the accepted
-- shapes of @json.rs::write_voidstar_raw@.
mediaSerialValid :: SerialAST -> Bool
mediaSerialValid ast
  | WList (WAlphabet _) <- wireShape ast = True
  | WList (WList (WAlphabet _)) <- wireShape ast = True
mediaSerialValid ast = case unwrapPack ast of
  SerialPrim _ PStr -> True
  SerialList _ _ _ _ inner -> case unwrapPack inner of
    SerialPrim _ PU8 -> True   -- Vector U8
    SerialPrim _ PStr -> True  -- [Str]
    SerialList _ _ _ _ inner2 -> case unwrapPack inner2 of
      SerialPrim _ PU8 -> True -- [Vector U8]
      _ -> False
    _ -> False
  _ -> False
  where
    unwrapPack (SerialPack _ (_, inner)) = unwrapPack inner
    unwrapPack x = x

-- | Reject a `@mime` on a return that is not raw-serializable (see
-- 'mediaSerialValid'). A media type means "these bytes/text are format X"; if the
-- value is not a byte/text sequence the daemon's raw HTTP path would fail at
-- runtime, so it is caught here at compile time instead.
validateReturnMime :: Int -> Maybe Text -> SerialAST -> MorlocMonad ()
validateReturnMime _ Nothing _ = return ()
validateReturnMime i (Just mime) ast
  | mediaSerialValid ast = return ()
  | otherwise = MM.throwSourcedError i $
      "The @mime type (" <> pretty mime <> ") is on a return that does not"
      <> " serialize as raw bytes or text; @mime requires the type to reduce to"
      <> " Str, Vector U8 or an alphabet sequence (or a list thereof)."

getFData :: (Type, Int, Lang, CmdDocSet, [Socket]) -> MorlocMonad FData
getFData (t, i, lang, doc0, sockets) = do
  mayName <- MM.metaName i
  name' <- case mayName of
    Just n -> return n
    Nothing -> MM.throwSourcedError i "No name in FData"
  -- Same guard as annotateGasts, applied to sourced exports. Without
  -- it, higher-order arguments slip through and fall out of
  -- Serial.makeSerialAST as an unlocalized raw-TypeF dump.
  checkExportedHigherOrder i name' t
  (argHosted, returnHosted) <- makeSerialASTs i lang t
  let argAsts = map snd argHosted
      returnAst = snd returnHosted
  argWire0 <- mapM (checkOneWire i lang) argHosted
  returnWire <- checkOneWire i lang returnHosted
  let returnSchema  = wsConcrete returnWire
      returnGeneral = wsGeneral returnWire
  -- Validate wire-shape constraints and default values now that the
  -- SerialASTs are in hand. The rendered schema texts are reused
  -- here so the validator never re-renders.
  let doc = doc0 { cmdDocArgs = stdinArgs (cmdDocArgs doc0) argAsts }
  validateArgSpecs i (cmdDocArgs doc) argAsts (map wsConcrete argWire0)
  validateReturnMime i (cmdDocRetMime doc) returnAst
  dims <- dimConstraints i
  registry <- MM.gets stateLangRegistry
  let socket = MC.setupServerAndSocket registry lang
  return $
    FData
      { fdataSocket = socket
      , fdataSubcommand = maybe (unEVar name') id (cmdDocName doc)
      , fdataTermName = unEVar name'
      , fdataMid = i
      , fdataDims = dims
      , fdataType = t
      , fdataSubSockets = sockets
      , fdataArgSchemas = argWire0
      , fdataArgAsts = argAsts
      , fdataReturnAst = returnAst
      , fdataReturnSchema = returnSchema
      , fdataReturnGeneralSchema = returnGeneral
      , fdataCmdDocSet = doc
      }

-- ======================================================================
-- Schema building
-- ======================================================================

-- | Build SerialASTs for a function's argument list (or a single
-- non-function type). The rendered schema text is derived from
-- the same AST at the call sites, so 'validateArgSpecs' (operating on
-- the AST) and the manifest emitter (operating on the rendered text)
-- never go out of sync.
-- | The wire forms of a command's arguments and result. The program's
-- caller is a host that only has values: a suspension at the root of an
-- argument is built from the value it supplies, and the suspension at the
-- root of the result is run for it, so both cross the boundary as their
-- result type. A suspension below the root has no such form
-- ('checkExportedHigherOrder' rejects it before this runs).
makeSerialASTs :: Int -> Lang -> Type -> MorlocMonad ([(Type, SerialAST)], (Type, SerialAST))
makeSerialASTs mid lang t0 = do
  let host t = do
        rt <- hostRootAt mid t
        ast <- makeSerialAST mid lang rt
        return (rt, ast)
  case t0 of
    FunT ts t -> (,) <$> mapM host ts <*> host t
    t -> (,) [] <$> host t

-- | INTR-4, FMT-12: a command's value has one wire form, whether a pool
-- or the nexus reads it. A pool's tree and the nexus's for the same type
-- must give one hint-free text; a difference is a compiler bug. Gives
-- the pool's wire schema.
checkOneWire :: Int -> Lang -> (Type, SerialAST) -> MorlocMonad WireSchema
checkOneWire mid lang (t, ast) = do
  poolWire <- wireOf mid ast
  let poolText = wsGeneral poolWire
  nexusText <-
    (Right <$> (Serial.generalAstOf mid t >>= fmap wsGeneral . generalWireOf mid))
      `MM.catchError` (return . Left)
  case nexusText of
    Right txt | txt == poolText -> return poolWire
    Right txt ->
      MM.throwCompilerBugAt mid $
        "the" <+> pretty lang <+> "pool and the nexus write" <+> pretty t
          <+> "differently:" <+> pretty poolText <+> "and" <+> pretty txt
    Left e ->
      MM.throwCompilerBugAt mid $
        "the" <+> pretty lang <+> "pool writes" <+> pretty t <+> "as" <+> pretty poolText
          <> ", but the nexus has no wire form for it:" <+> errorBody e
  where
    errorBody e = case e of
      Rejected _ msg -> msg
      EnvFailed msg -> msg
      Fault _ msg -> msg

-- | The type a value has on the host side of the program boundary: the
-- result of a root suspension, the value itself otherwise. The boundary
-- pass reads only a written root suspension, so one spelled through a name
-- is a compiler bug.
hostRootAt :: Int -> Type -> MorlocMonad Type
hostRootAt _ (EffectT _ t) = return t
hostRootAt i t = do
  scope <- MM.gets stateGeneralTypedefs
  case typeOf (TE.unWhnf (TE.whnf scope (type2typeu t))) of
    EffectT _ _ ->
      MM.throwCompilerBugAt i $
        "the exported type" <+> pretty t <+> "names a root suspension through an alias, which the export boundary does not see"
    _ -> return t

-- | 'hostRootAt' without the check.
hostRoot :: Type -> Type
hostRoot (EffectT _ t) = t
hostRoot t = t

makeSerialAST :: Int -> Lang -> Type -> MorlocMonad SerialAST
makeSerialAST mid lang t = do
  ft <- Infer.inferConcreteTypeUniversal lang mid t
  Serial.makeSerialAST mid lang ft

-- | SerialASTs for a pure (gast) function's return + argument types.
-- The 'FunT' input puts the return type first, then arguments. The
-- source index `i` is the export's manifold id; threaded into
-- 'generalTypeToSerialAST' so any "cannot serialize" error carets at
-- the export rather than surfacing as an unlocalized SystemError.
makeGastSerialASTs :: Int -> Type -> MorlocMonad (SerialAST, [SerialAST])
makeGastSerialASTs i (FunT ts t) = do
  serialAsts <- mapM (generalTypeToSerialAST i) (t : ts)
  case serialAsts of
    (s : ss) -> return (s, ss)
    [] -> error "makeGastSerialASTs: FunT produced empty serial AST list"
makeGastSerialASTs i t = do
  s <- generalTypeToSerialAST i t
  return (s, [])

-- | Reject main-module exports whose type carries a function in argument or
-- return position. The nexus turns each such export into a CLI subcommand
-- and passes arguments as serialized data on the command line; closures
-- have no wire form. Library modules can still export higher-order
-- functions -- the restriction applies only to exports of the main module
-- being compiled. Names the offending position (argument N or return
-- type) and echoes the full signature so the user can locate the fix.
checkExportedHigherOrder :: Int -> EVar -> Type -> MorlocMonad ()
checkExportedHigherOrder i name t = do
  mapM_ (hostRootAt i) (case t of FunT ts ret -> ret : ts; _ -> [t])
  scope <- MM.gets stateGeneralTypedefs
  let containsFunT = Serial.containsFunTIn scope
      -- A suspension at the root of an argument or result is adapted at the
      -- program boundary (built from, or run for, the caller); one nested in
      -- a container, an optional or another suspension has no value form the
      -- caller could send or receive.
      nestedSuspension = Serial.containsEffectTIn scope . hostRoot
      findOffender :: Type -> Maybe (MDoc, Type)
      findOffender (FunT ts ret) =
        case [(n, a) | (n, a) <- indexedFrom 1 ts, containsFunT a] of
          ((n, a) : _) -> Just ("argument" <+> pretty n <+> "is a function", a)
          [] | containsFunT ret ->
               Just ("return type contains a function", ret)
             | otherwise -> case [(n, a) | (n, a) <- indexedFrom 1 ts, nestedSuspension a] of
                 ((n, a) : _) -> Just ("argument" <+> pretty n <+> "holds a suspension below its root", a)
                 [] | nestedSuspension ret ->
                      Just ("return type holds a suspension below its root", ret)
                    | otherwise -> Nothing
      findOffender ty
        | containsFunT ty = Just ("exported value is or contains a function", ty)
        | nestedSuspension ty = Just ("exported value holds a suspension below its root", ty)
        | otherwise = Nothing
  case findOffender t of
    Nothing -> return ()
    Just (locDesc, offender) ->
      MM.throwSourcedError i $
        "Cannot generate a CLI subcommand for" <+> squotes (pretty name)
          <+> "--" <+> locDesc <> ":"
          <> line <> indent 2 (pretty offender)
          <> line
          <> line <> "Full signature:"
          <> line <> indent 2 (pretty name <+> "::" <+> pretty t)
          <> line
          <> line <> vcat
              [ "Exports from the top-level module become CLI subcommands in"
              , "the compiled nexus. Subcommand arguments and results are"
              , "passed as serialized data on the command line, so they"
              , "cannot contain functions -- there is no wire form for a"
              , "closure."
              ]

-- | A constructor's wire tag, read off the subject's own type. The
-- typechecker has already resolved the name against that type, so a miss
-- here is a compiler bug.
nexusCtorTag :: AnnoS (Indexed Type) One () -> Text -> MorlocMonad Int
nexusCtorTag (AnnoS (Idx i t) _ _) n = do
  scope <- MM.gets stateGeneralTypedefs
  case TE.ctorTag scope (TE.whnf scope (type2typeu t)) n of
    Just k -> return k
    _ -> MM.throwCompilerBugAt i $
      "no tag for constructor" <+> squotes (pretty n)

-- ======================================================================
-- Pure expression extraction
-- ======================================================================

annotateGasts :: (AnnoS (Indexed Type) One (), CmdDocSet) -> MorlocMonad GastData
annotateGasts (x0@(AnnoS (Idx i gtype) _ _), docs0) = do
  mayName <- MM.metaName i
  gname <- case mayName of
    Nothing -> MM.throwSourcedError i $ "No name found for call-free function"
    (Just n') -> return n'

  checkExportedHigherOrder i gname gtype

  (retAst, argAsts) <- makeGastSerialASTs i gtype
  returnWire <- generalWireOf i retAst
  argWire0 <- mapM (generalWireOf i) argAsts
  let returnSchema  = wsConcrete returnWire
      returnGeneral = wsGeneral returnWire
  let docs = docs0 { cmdDocArgs = stdinArgs (cmdDocArgs docs0) argAsts }
  validateArgSpecs i (cmdDocArgs docs) argAsts (map wsConcrete argWire0)
  validateReturnMime i (cmdDocRetMime docs) retAst
  dims <- dimConstraints i
  expr <- toNexusExpr x0

  return $
    GastData
      { commandName = maybe (unEVar gname) id (cmdDocName docs)
      , commandTermName = unEVar gname
      , commandMid = i
      , commandDims = dims
      , commandType = gtype
      , commandDocs = docs
      , commandExpr = expr
      , commandReturnSchema = returnSchema
      , commandReturnGeneralSchema = returnGeneral
      , commandArgSchemas = argWire0
      , commandArgAsts = argAsts
      , commandReturnAst = retAst
      }
  where
    -- Wrap a fallible intrinsic so the `Try` its type now promises is built
    -- here rather than raised. The raw node is emitted at the INNER type --
    -- its schema, its width, its handler all stay as they were -- and TryX
    -- evaluates it into the Ok arm, converting a user throw into the Err
    -- arm. This mirrors what the pool lowering does with mlc_try, and for
    -- the same reason: the runtime entry points still signal failure by
    -- raising, and rewriting all of them would be a much larger change.
    withTryResult :: Intrinsic -> Type -> (Type -> MorlocMonad NexusExpr) -> MorlocMonad NexusExpr
    withTryResult intr t build
      | not (intrinsicIsFallible intr) = build t
      | otherwise = do
          scope <- MM.getGeneralScope
          case tryInner scope t of
            Just inner -> TryX <$> type2schema t <*> build inner
            Nothing -> MM.throwCompilerBug $ "@" <> pretty (intrinsicName intr) <+> "can fail but is used at" <+> pretty t
      where
        tryInner scope (EffectT _ inner) = tryInner scope inner
        tryInner _ (AppT (VarT v) [_, TyA a]) | v == MBT.tryVar = Just a
        tryInner scope x = TE.reduceType scope (type2typeu x) >>= tryInner scope . typeOf

    -- PAT-5: the nexus brackets only a value that is a list on the wire.
    -- Another receiver an instance accepts is reached only through that
    -- instance, in a pool.
    requireListReceiver methods pev r@(AnnoS (Idx ri rt) _ _) = do
      Infer.requireDetermined ri rt
      ast <- generalTypeToSerialAST i rt
      env <- MM.gets stateInstances
      library <- MM.asks configLibrary
      let native = case patReceiver pev of
            Just ev -> maybe False (FI.nativeServes library env ev) (FI.evidenceMethod methods ev)
            Nothing -> True
      case wireShape ast of
        WList _ | native -> return ()
        _ -> needsInstance "A bracket step on" r
    needsInstance :: MDoc -> AnnoS (Indexed Type) One () -> MorlocMonad a
    needsInstance what (AnnoS (Idx ri rt) _ _) =
      MM.throwSourcedError ri $ what <+> pretty rt <+> "needs its instance, which no language here can call"

    type2schema :: Type -> MorlocMonad Text
    type2schema t = generalTypeToSerialAST i t >>= fmap wsConcrete . generalWireOf i

    -- Construct an IFileWalkX node for a unified IFile pattern walk.
    -- Used by every IFile-routing case in toNexusExpr (BracketSlice,
    -- BracketIndex, PatternStruct) so the path-encoding logic is in one
    -- place.
    -- A suspension held as a value has no representation in the nexus
    -- evaluator, which has no closure values; it must be run in place
    -- (bound with <-) or realized in a pool.
    patAppX t ft app =
      AppX
        <$> type2schema t
        <*> (PatX <$> type2schema (funResult ft) <*> pure (patAppPattern app))
        <*> mapM toNexusExpr (toList app)
      where
        funResult (FunT _ r) = r
        funResult r = r

    heldSuspension :: MDoc -> AnnoS (Indexed Type) One () -> MorlocMonad ()
    heldSuspension how (AnnoS (Idx ix (EffectT _ _)) _ _) =
      MM.throwSourcedError ix $
        "A suspension" <+> how <+> "in code the program evaluates itself cannot be held:"
          <+> "the evaluator runs a suspension where it is written and cannot run it later."
          <+> "Run it first (x <- e), or give the function a language (source) so a pool holds it."
    heldSuspension _ _ = return ()

    letBinds :: [(EVar, AnnoS (Indexed Type) One ())] -> MorlocMonad [(Text, NexusExpr)]
    letBinds = mapM (\(v, e1) -> heldSuspension "bound with let" e1 >> (,) (render (pretty v)) <$> toNexusExpr e1)

    writeCheck :: Int -> Intrinsic -> AnnoS (Indexed Type) One () -> MorlocMonad ()
    writeCheck ix intr (AnnoS (Idx _ vt) _ _) = do
      scope <- MM.gets stateGeneralTypedefs
      Serial.checkWriteDataType ix intr (Serial.containsEffectTIn scope vt || Serial.containsFunTIn scope vt) (pretty vt)

    emitIFileWalkX
      :: Type
      -> AnnoS (Indexed Type) One ()
      -> [IFile.WalkStep]
      -> [AnnoS (Indexed Type) One ()]
      -> MorlocMonad NexusExpr
    emitIFileWalkX resultT handleE steps runtimeArgs =
      IFileWalkX
        <$> type2schema resultT
        <*> toNexusExpr handleE
        <*> pure (IFile.walkStepsToPath steps)
        <*> mapM toNexusExpr runtimeArgs

    toNexusExpr :: AnnoS (Indexed Type) One () -> MorlocMonad NexusExpr
    -- Pure-path bracket validation: each non-Null bound must resolve
    -- to a wire integer type. There is no per-language IndexLike
    -- instance to fall back on in the nexus runtime, so anything
    -- non-integral is rejected at codegen with a clear message.
    -- @(Null :: ?Int64)@ (from the desugar's empty-bound annotation),
    -- bare integer literals, and explicit @(_ :: Int*)@ annotations
    -- all pass.
    -- IFile pattern detection at the nexus path: any pattern on an
    -- IFile-typed receiver routes to the unified IFile walker rather
    -- than the generic Array/Tuple dispatch. The receiver is a u64
    -- handle, not an in-memory structure; the standard apply_*
    -- functions would cast garbage. Mirrors Express.hs's pool-path
    -- IFile detection.
    toNexusExpr (AnnoS (Idx _ t) _ (PatS (Idx _ ft) _ pev app@(PatSlice sE eE pE rE))) = do
      validateBracketBound "start" sE
      validateBracketBound "stop"  eE
      validateBracketBound "step"  pE
      if recvIsIFile rE
        then emitIFileWalkX t rE IFile.bracketSliceSteps [sE, eE, pE]
        else do
          requireListReceiver sliceMethods pev rE
          patAppX t ft app
    toNexusExpr (AnnoS (Idx _ t) _ (PatS (Idx _ ft) _ pev app@(PatIndex iE rE))) = do
      validateBracketBound "index" iE
      if recvIsIFile rE
        then emitIFileWalkX t rE IFile.bracketIndexSteps [iE]
        else do
          requireListReceiver indexMethods pev rE
          patAppX t ft app
    -- A getter on an IFile receiver routes to the walker. A selector's
    -- bracket bounds are in DFS order.
    toNexusExpr (AnnoS (Idx _ t) _ (PatS (Idx _ ft) _ pev app@(PatGet sel bounds rE))) = do
      mapM_ (validateBracketBound "bracket") bounds
      if recvIsIFile rE
        then do
          steps <- IFile.selectorToWalkSteps (annoIdx rE) sel
          emitIFileWalkX t rE steps bounds
        else case patReceiver pev of
          Just _ -> needsInstance "A getter on" rE
          Nothing -> patAppX t ft app
    toNexusExpr (AnnoS (Idx _ t) _ (PatS (Idx _ ft) _ _ app)) = do
      mapM_ (heldSuspension "passed as an argument") app
      patAppX t ft app
    -- a shared specialization the nexus calls by name
    toNexusExpr (AnnoS (Idx _ t) _ (AppS (AnnoS _ _ (CallS v)) es)) = do
      mapM_ (heldSuspension "passed as an argument") es
      CallX <$> type2schema t <*> pure (render (pretty v)) <*> mapM toNexusExpr es
    toNexusExpr (AnnoS (Idx _ t) _ (AppS e es)) = do
      mapM_ (heldSuspension "passed as an argument") es
      AppX <$> type2schema t <*> toNexusExpr e <*> mapM toNexusExpr es
    toNexusExpr (AnnoS _ _ (LamS vs e)) = LamX (map (render . pretty) vs) <$> toNexusExpr e
    toNexusExpr (AnnoS (Idx _ t) _ (BndS v)) = BndX <$> type2schema t <*> pure (render (pretty v))
    toNexusExpr (AnnoS (Idx _ t) _ (LstS es)) = do
      mapM_ (heldSuspension "stored in a list") es
      LstX <$> type2schema t <*> mapM toNexusExpr es
    -- TupS construction. Multi-field patterns are no longer fragmented
    -- at desugar time (they emit a unified PatS (PatGet ...)
    -- instead), so any TupS reaching here is a user-written tuple
    -- literal or the legacy fall-back form for mixed-kind groups that
    -- can't be unified. Standard per-element rendering applies.
    toNexusExpr (AnnoS (Idx _ t) _ (TupS es)) =
      TupX <$> type2schema t <*> mapM toNexusExpr es
    toNexusExpr (AnnoS (Idx _ t) _ (NamS rs)) =
      NamX <$> type2schema t <*> mapM (\(k, e) -> (,) (unKey k) <$> toNexusExpr e) rs
    toNexusExpr (AnnoS (Idx _ t) _ (StrS v)) = StrX <$> type2schema t <*> pure v
    -- litIx (not the wrapping AnnoS index) drives overflow diagnostics
    -- so the caret lands on the literal itself, not the enclosing term.
    toNexusExpr (AnnoS (Idx _ t) _ (RealS litIx v)) =
      resolveNumericToLitX litIx t (NL.RealSrc v)
    toNexusExpr (AnnoS (Idx _ t) _ (IntS litIx v)) =
      resolveNumericToLitX litIx t (NL.IntSrc v)
    -- A constructor of an all-nullary type is its tag byte, with the
    -- enum's schema, so a value saved or sent records its type ('EnumX').
    --
    -- The test is on the TYPE, not on this constructor's arity: a nullary
    -- arm of a payload-bearing type still has the 16-byte tagged-pointer
    -- form, and emitting a one-byte literal for it would leave the payload
    -- relptr to be read from whatever follows. Express.hs makes the same
    -- distinction for the pool path.
    toNexusExpr (AnnoS (Idx ix t) _ (ConS tv n ordinal xs)) = do
      scope <- MM.gets stateGeneralTypedefs
      if TE.dataIsEnum scope (TE.whnf scope (VarU tv))
        then case TE.ctorTag scope (TE.whnf scope (VarU tv)) n of
          Just tag -> EnumX <$> type2schema t <*> pure tag
          Nothing -> MM.throwCompilerBugAt ix $ "no tag for constructor" <+> squotes (pretty n)
        else do
          sch <- type2schema t
          fields <- mapM toNexusExpr xs
          return (CtorMakeX sch ordinal fields)
    toNexusExpr (AnnoS _ _ (LogS True)) = return $ LitX BoolX "1"
    toNexusExpr (AnnoS _ _ (LogS False)) = return $ LitX BoolX "0"
    toNexusExpr (AnnoS _ _ UniS) = return $ LitX NullX "0"
    -- A bare NullS lowers to a width-1 'z' literal. When the surrounding type
    -- is a (possibly Effect-wrapped) Optional, that 1-byte schema does not fit
    -- the optional's wider tag+inner slot, which corrupts list/record/tuple
    -- evaluation in the runtime. Emit OptNullX with the outer ?T schema so
    -- the slot has the correct width.
    toNexusExpr (AnnoS (Idx _ t) _ NullS) = case stripEffect t of
      OptionalT _ -> OptNullX <$> type2schema t
      _           -> return $ LitX NullX "0"
    toNexusExpr (AnnoS (Idx _ t) _ (LetBndS v)) = BndX <$> type2schema t <*> pure (render (pretty v))
    -- A run of lets is one node, however long (EMIT-5).
    toNexusExpr e@(AnnoS (Idx _ t) _ (LetS _ _ _)) =
      let (binds, body) = letRun e
       in LetsX <$> type2schema t <*> letBinds binds <*> toNexusExpr body
    -- A chain of three or more operands of one short-circuit operator is
    -- a chain node; any other chain of conditionals in else position is a
    -- chain of guards, which every conditional is (EMIT-5).
    toNexusExpr e@(AnnoS (Idx _ ift) _ (IfS cond thenB elseB)) = case shortChain e of
      Just (isAnd, operands@(_ : _ : _ : _)) ->
        ChainX <$> type2schema ift <*> pure isAnd
          <*> mapM (\(bs, o) -> (,) <$> letBinds bs <*> toNexusExpr o) operands
      _ -> case guardArms e of
        (arms@(_ : _ : _), final) ->
          CondX <$> type2schema ift
            <*> mapM (\(bs, c, t) -> (,,) <$> letBinds bs <*> toNexusExpr c <*> toNexusExpr t) arms
            <*> toNexusExpr final
        _ ->
          IfX <$> type2schema ift
            <*> toNexusExpr cond
            <*> toNexusExpr thenB
            <*> toNexusExpr elseB
    -- The nexus evaluator has no closure values, so it runs a suspension
    -- where it is written. That is the law's own rule at a force, since
    -- running a suspension just built is running its body; every other
    -- position, where the suspension would be held and run later, zero
    -- times or more than once, is refused above.
    toNexusExpr (AnnoS _ _ (DoBlockS e)) = toNexusExpr e
    toNexusExpr (AnnoS _ _ (EvalS e)) = toNexusExpr e
    toNexusExpr (AnnoS (Idx i _) _ (LabelS _ _)) =
      MM.throwSourcedError i
        "A label needs a language pool to run its hooks, and this command runs without one; label a sourced function, or a function that calls one."
    -- CoerceToOptional changes the value's runtime layout: the voidstar
    -- slot becomes a relptr (RELNULL = absent, otherwise points to T's
    -- body). The eval path allocates T at the cursor and stores the
    -- relptr; here at the pure-nexus level we just materialize the
    -- wrapping explicitly so the downstream evaluator sees a real
    -- Optional node to populate.
    toNexusExpr (AnnoS (Idx _ t) _ (CoerceS CoerceToOptional e)) = do
      outerSchema <- type2schema t
      childX <- toNexusExpr e
      return $ OptX outerSchema childX
    -- A newtype and its representation share a wire form.
    toNexusExpr (AnnoS _ _ (CoerceS (CoerceNewtype _ _) e)) = toNexusExpr e
    -- IntrMap: the desugar-emitted implicit map for bracket-accessor
    -- chains. The runtime evaluator's Map intrinsic handles this as a
    -- per-element loop over the input array, applying the lambda body
    -- without any pool dispatch.
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrMap [funcE, listE])) =
      MapX <$> type2schema t <*> toNexusExpr funcE <*> toNexusExpr listE
    -- An intrinsic only the compiler writes ('viewInternal'). A constructor
    -- arrives as a NAME, its tag the position in its type's declaration
    -- order, which the subject's schema carries; a list element read is a
    -- bracket index the guarding length test has put in range.
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS intr args))
      | Malformed <- viewInternal intr args =
          MM.throwCompilerBugAt ix $ "malformed" <+> pretty (show intr) <+> "intrinsic"
      | Internal app <- viewInternal intr args = case app of
          TagTest subjE _ n -> do
            sch <- type2schema t
            subj <- toNexusExpr subjE
            TagTestX sch subj <$> nexusCtorTag subjE n
          TagTestOf {} ->
            MM.throwCompilerBugAt ix "a pattern's constructor reference reached code generation"
          CtorField subjE _ n _ idx -> do
            sch <- type2schema t
            subj <- toNexusExpr subjE
            tag <- nexusCtorTag subjE n
            return (CtorFieldX sch subj tag idx)
          ListLenTest subjE _ n -> do
            sch <- type2schema t
            subj <- toNexusExpr subjE
            return (ListLenTestX sch subj n)
          ListElem subjE idxE -> do
            sch <- type2schema t
            idx <- toNexusExpr idxE
            subj <- toNexusExpr subjE
            return (AppX sch (PatX sch PatternBracketIndex) [idx, subj])
          -- the byte is the constructor's tag, found by testing each tag
          -- of the subject, bound once
          WireByte subjE@(AnnoS (Idx _ st) _ _) -> do
            scope <- MM.gets stateGeneralTypedefs
            (final, tested) <- case reverse . map snd . armTags <$> TE.enumArms scope (TE.whnf scope (type2typeu st)) of
              Just (k : rest) -> return (k, reverse rest)
              _ -> MM.throwCompilerBugAt ix "a wire byte of a type that is not an enumeration"
            sch <- type2schema t
            subjSch <- type2schema st
            boolSch <- type2schema (VarT MBT.bool)
            subj <- toNexusExpr subjE
            let var = "__mlc_wirebyte" <> MT.pack (show ix)
                ref = BndX subjSch var
                lit k = LitX U8X (MT.pack (show k))
                arm (i, k) = (if i == (0 :: Int) then [(var, subj)] else [], TagTestX boolSch ref k, lit k)
            return $ case tested of
              [] -> LetsX sch [(var, subj)] (lit final)
              _ -> CondX sch (map arm (indexed tested)) (lit final)
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrShow [arg])) =
      ShowX <$> type2schema t <*> toNexusExpr arg
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrRead [arg])) =
      Serial.checkReadDataType ix IntrRead t >>
      withTryResult IntrRead t (\inner -> ReadX <$> type2schema inner <*> toNexusExpr arg)
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS intr [a@(AnnoS (Idx _ ta) _ _), b]))
      | intr `elem` [IntrEq, IntrLe] = do
          generalTypeToSerialAST ix ta >>= Serial.checkComparable ix intr (pretty ta)
          pairSchema <- type2schema (AppT (VarT (MBT.tuple 2)) [TyA ta, TyA ta])
          pair <- TupX pairSchema <$> mapM toNexusExpr [a, b]
          CompareX (intrinsicName intr) <$> type2schema t <*> pure pair
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS intr [arg@(AnnoS (Idx _ ta) _ _)]))
      | intr `elem` [IntrWiden, IntrNarrow] =
          withTryResult intr t (\target -> do
            srcAst <- generalTypeToSerialAST ix ta
            dstAst <- generalTypeToSerialAST ix target
            unless (Serial.isSerializable srcAst && Serial.isSerializable dstAst) $
              MM.throwSourcedError ix $
                "@" <> pretty (intrinsicName intr) <+> "of a value whose type holds a type with a packer of its own is not implemented"
            ConvertX (intrinsicName intr) <$> type2schema target <*> toNexusExpr arg)
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrHash [arg])) =
      HashX <$> type2schema t <*> toNexusExpr arg
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrSave [levelExpr, path, valExpr])) =
      writeCheck ix IntrSave valExpr >>
      withTryResult IntrSave t (\inner -> SaveX SaveVoidstar
        <$> type2schema inner
        <*> toNexusExpr levelExpr
        <*> toNexusExpr valExpr
        <*> toNexusExpr path)
    -- @savej takes source args in (path, value) order for
    -- partial-application ergonomics. It carries no compression level;
    -- emit a zero literal so the nexus dispatch (which always reads a
    -- level field from save_expr) has a uniform shape.
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrSaveJ [path, valExpr])) =
      writeCheck ix IntrSaveJ valExpr >>
      withTryResult IntrSaveJ t (\inner -> SaveX SaveJson
        <$> type2schema inner
        <*> pure (LitX IntX "0")
        <*> toNexusExpr valExpr
        <*> toNexusExpr path)
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrLoad [path])) =
      Serial.checkReadDataType ix IntrLoad t >>
      withTryResult IntrLoad t (\inner -> LoadX <$> type2schema inner <*> toNexusExpr path)
    -- @open: an IFile or IStream node carries the handle's schema, whose key
    -- is what the file must store; an OStream node carries what it writes.
    toNexusExpr (AnnoS (Idx iOpen t) _ (IntrinsicS IntrOpen [path])) =
      -- The handle type is inside the Try now, so the kind dispatch reads
      -- the inner type while the node's own result stays the Try.
      Serial.checkReadDataType iOpen IntrOpen t >>
      withTryResult IntrOpen t (\handleT -> do
      let peelHead (AppT h _) = peelHead h
          peelHead ot = ot
          head_ = peelHead handleT
          elemT = case handleT of
            AppT _ (TyA a : _) -> a
            _ -> handleT
      case head_ of
        VarT v
          | v == MBT.ifileVar   ->
              OpenX <$> type2schema handleT <*> pure MBT.mlcKindIFile <*> toNexusExpr path
          | v == MBT.istreamVar ->
              OpenX <$> type2schema handleT <*> pure MBT.mlcKindIStream <*> toNexusExpr path
          | v == MBT.ostreamVar ->
              OpenOStreamX <$> (handleStorageOf iOpen (AppT (VarT v) [TyA elemT]) >>= type2schema)
                           <*> toNexusExpr path
          | otherwise ->
              MM.throwSourcedError iOpen $
                "@open: result type must be IFile/IStream/OStream, got " <> pretty v
        _ ->
          MM.throwSourcedError iOpen $
            "@open: unsupported handle type" <+> pretty (show t))
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrClose [handle])) =
      withTryResult IntrClose t $ \_ -> CloseX <$> toNexusExpr handle
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrFSchema [path])) =
      withTryResult IntrFSchema t $ \inner -> FSchemaX <$> type2schema inner <*> toNexusExpr path
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrFLength [handle])) =
      withTryResult IntrFLength t $ \inner -> FLengthX <$> type2schema inner <*> toNexusExpr handle
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrNext [handle])) =
      Serial.checkReadDataType ix IntrNext t >>
      withTryResult IntrNext t (\inner -> NextX <$> type2schema inner <*> toNexusExpr handle)
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrStreamLayout [handle])) =
      withTryResult IntrStreamLayout t $ \inner -> StreamLayoutX <$> type2schema inner <*> toNexusExpr handle
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrStream [handle])) =
      StreamX <$> type2schema t <*> toNexusExpr handle
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS w [levelE, handleE, valE@(AnnoS (Idx _ valT) _ _)]))
      | isWrite w =
      writeCheck ix w valE >>
      withTryResult w t (\_ -> WriteX
        <$> type2schema valT
        <*> toNexusExpr levelE
        <*> toNexusExpr valE
        <*> toNexusExpr handleE)
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrAppend [pathE])) =
      withTryResult IntrAppend t $ \inner ->
        AppendX <$> (handleStorageOf ix inner >>= type2schema) <*> toNexusExpr pathE
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrConcat [pathsE, destE])) =
      withTryResult IntrConcat t $ \_ -> ConcatX <$> toNexusExpr pathsE <*> toNexusExpr destE
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrFlush [handle])) =
      withTryResult IntrFlush t $ \_ -> FlushX <$> toNexusExpr handle
    toNexusExpr (AnnoS _ _ (IntrinsicS i [msg])) | isThrowIntrinsic i =
      ThrowX <$> toNexusExpr msg
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrTry [body])) =
      TryX <$> type2schema t <*> toNexusExpr body
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrStdin _)) =
      Serial.checkReadDataType ix IntrStdin t >>
      withTryResult IntrStdin t (\inner ->
        StdinX <$> (handleStorageOf ix inner >>= type2schema))
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrStdout _)) =
      StdoutX <$> (handleStorageOf ix t >>= type2schema)
    toNexusExpr (AnnoS (Idx ix t) _ (IntrinsicS IntrStderr _)) =
      StderrX <$> (handleStorageOf ix t >>= type2schema)
    -- @ifile_walk: synthesised by Express.hs on pool-bound manifolds.
    -- Args: [pathExpr (Str lit), handle, runtime args...]. The nexus
    -- path normally constructs IFileWalkX directly from a pattern +
    -- IFile-receiver detection (see toNexusExpr cases above); this
    -- handler exists to support any future site that synthesises the
    -- IntrinsicS form directly.
    toNexusExpr (AnnoS (Idx walkIdx t) _ (IntrinsicS IntrIFileWalk (pathExpr : handle : runtimeArgs))) = do
      pathText <- case pathExpr of
        AnnoS _ _ (StrS s) -> return s
        _ -> MM.throwCompilerBugAt walkIdx "the path of an IFile walk is not a string literal"
      IFileWalkX
        <$> type2schema t
        <*> toNexusExpr handle
        <*> pure pathText
        <*> mapM toNexusExpr runtimeArgs
    -- INTR-4: @lang outside any pool.
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrLang _)) =
      StrX <$> type2schema t <*> pure "morloc"
    -- @datafile path: resolve a literal path string against the install
    -- directory, as the pool side does.
    toNexusExpr (AnnoS (Idx _ t) _ (IntrinsicS IntrDatafile [pathExpr])) = do
      resolved <- resolveDatafilePath pathExpr
      StrX <$> type2schema t <*> pure resolved
    -- @tmpfile is synthesized only by the whole-list with:/render: handler.
    -- The nexus interpreter has no gather-to-tempfile evaluator yet, so a
    -- pure (all-morloc) whole-form command is rejected with a clear message.
    -- Foreign-dispatched whole-form commands go through the pool path and are
    -- unaffected.
    -- @unpack appears only in the entries synthesized for `@parse`, where
    -- it decodes an argument handed over as packet bytes. The nexus
    -- interpreter holds no packets, so such an entry must run in a pool.
    toNexusExpr (AnnoS (Idx iUnpack _) _ (IntrinsicS IntrUnpack _)) =
      MM.throwSourcedError iUnpack $
        "a command with `@parse` arguments must dispatch to a foreign pool;"
          <+> "here the command and its parsers are all morloc code. Call a"
          <+> "foreign function in the command or in its parsers."
    toNexusExpr (AnnoS (Idx iTmp _) _ (IntrinsicS intr _))
      | intr `elem` [IntrTmpfile, IntrGather, IntrGatherPut, IntrGatherNative, IntrGatherPutNative] =
          MM.throwSourcedError iTmp $
            "the whole-list `@with`/`@render` handler currently requires a command"
              <+> "that dispatches to a foreign pool; a pure (all-morloc) whole-form"
              <+> "command is not yet supported. Add the `@stream` modifier for"
              <+> "per-batch streaming, or involve a foreign function in the"
              <+> "command body."
    -- A fold's slots are held in the pool where its step runs. The nexus
    -- interpreter holds none, so a pure (all-morloc) folding command is
    -- rejected here rather than falling off the evaluator.
    toNexusExpr (AnnoS (Idx iCell _) _ (IntrinsicS intr _))
      | intr `elem` [IntrFold, IntrFoldFile, IntrFoldPut] =
          MM.throwSourcedError iCell $
            "a folding `@render`/`@with` handler currently requires a command"
              <+> "that dispatches to a foreign pool; a pure (all-morloc) fold"
              <+> "is not yet supported. Involve a foreign function in the"
              <+> "command body, or drop `@fold` for the whole-list form."
    -- @replay appears only in replay entries that drive a saved stream frame
    -- by frame, and realization always gives those a pool.
    toNexusExpr (AnnoS (Idx iReplay _) _ (IntrinsicS IntrReplay _)) =
      MM.throwCompilerBugAt iReplay
        "@replay reached the nexus evaluator; a frame-driven replay entry must run in a pool"
    -- A streaming @parse argument's producer runs concurrently in a pool.
    toNexusExpr (AnnoS (Idx iSpawn _) _ (IntrinsicS intr _))
      | intr `elem` [IntrChannel, IntrSpawn, IntrSettle] =
          MM.throwSourcedError iSpawn $
            "a command with a streamed `@parse` argument currently requires"
              <+> "a command or parser that dispatches to a foreign pool;"
              <+> "involve a foreign function in either."
    toNexusExpr (AnnoS (Idx ix _) _ (IntrinsicS intr _)) =
      MM.throwCompilerBugAt ix $ "@" <> pretty (intrinsicName intr) <> " has no nexus-side handler"
    -- one used as a value is the lambda that calls it
    toNexusExpr (AnnoS (Idx _ (FunT ts r)) _ (CallS v)) = do
      args <- CM.forM ts $ \t -> do
        k <- MM.getCounter
        s <- type2schema t
        return ("call`" <> MT.pack (show k), s)
      rs <- type2schema r
      return $ LamX (map fst args) (CallX rs (render (pretty v)) [BndX s x | (x, s) <- args])
    toNexusExpr (AnnoS (Idx _ t) _ (CallS v)) = BndX <$> type2schema t <*> pure (render (pretty v))
    toNexusExpr _ = error $ "Unreachable value of type reached"

-- | The names a tree calls ('CallS').
calledNames :: AnnoS g One c -> [EVar]
calledNames t = [v | AnnoS _ _ (CallS v) <- annoNodes t]

-- Resolve a numeric literal against the target type and map the shared
-- resolver's decision to nexus LitType wire markers. F32X/F64X carry
-- the textual RealLit form ("inf"/"-inf"/"nan"/decimal); IntX uses the
-- literal's decimal Integer.
resolveNumericToLitX :: Int -> Type -> NL.NumLitSrc -> MorlocMonad NexusExpr
resolveNumericToLitX litIx t src = do
  s <- generalTypeToSerialAST litIx t
  resolved <- NL.resolveNumericLiteral litIx src s
  return $ case resolved of
    NL.ResolvedInt NL.I8   n -> LitX I8X  (MT.pack (show n))
    NL.ResolvedInt NL.I16  n -> LitX I16X (MT.pack (show n))
    NL.ResolvedInt NL.I32  n -> LitX I32X (MT.pack (show n))
    NL.ResolvedInt NL.I64  n -> LitX I64X (MT.pack (show n))
    NL.ResolvedInt NL.IVar n -> LitX IntX (MT.pack (show n))
    NL.ResolvedInt NL.U8   n -> LitX U8X  (MT.pack (show n))
    NL.ResolvedInt NL.U16  n -> LitX U16X (MT.pack (show n))
    NL.ResolvedInt NL.U32  n -> LitX U32X (MT.pack (show n))
    NL.ResolvedInt NL.U64  n -> LitX U64X (MT.pack (show n))
    NL.ResolvedInt NL.UVar n -> LitX U64X (MT.pack (show n))
    NL.ResolvedReal NL.F32 r -> LitX F32X (MT.pack (showRealLit r))
    NL.ResolvedReal NL.F64 r -> LitX F64X (MT.pack (showRealLit r))

-- | Storage type of an intrinsic's `<IO> (Handle a)` result. Peels the
-- effect + handle head and delegates to 'MBT.handleStorageType'; a type
-- that is not a handle is a compiler bug.
handleStorageOf :: Int -> Type -> MorlocMonad Type
handleStorageOf i t = case stripEffect t of
  AppT (VarT v) (TyA a : _) | Just stored <- MBT.handleStorageType v a -> return stored
  other -> MM.throwCompilerBugAt i ("not a handle type:" <+> pretty other)

-- Resolve a literal @datafile path in the nexus against the source root,
-- where data files are mirrored, as the pools do.
resolveDatafilePath :: AnnoS (Indexed Type) One () -> MorlocMonad Text
resolveDatafilePath (AnnoS _ _ (StrS rel)) = do
  BuildDirs _ root _ <- resolveBuildDirs
  return (resolveDatafileAgainstRoot (Just root) rel)
resolveDatafilePath _ =
  MM.throwCompilerBug "@datafile reached the nexus without a literal path"

-- ======================================================================
-- CLI argument serialization
-- ======================================================================

-- | Encode a single source atom as a JSON string.
sourceAtomJson :: SourceAtom -> Text
sourceAtomJson SourceInline = jsonStr "inline"
sourceAtomJson SourceFile   = jsonStr "file"

-- | Encode a single form atom as a JSON string.
formAtomJson :: FormAtom -> Text
formAtomJson FormPacket    = jsonStr "packet"
formAtomJson FormBytes     = jsonStr "bytes"
formAtomJson FormBytesOnly = jsonStr "bytes-only"
formAtomJson FormList      = jsonStr "list"
formAtomJson FormTable     = jsonStr "table"

-- | Encode a single check as `{"kind": ..., "value": ...}`. Each future
-- check kind adds a constructor and a matching JSON shape; the runtime
-- decoder dispatches on the `kind` field.
checkJson :: Check -> Text
checkJson (CheckPath (PathPerm p)) =
  jsonObj [("kind", jsonStr "path"), ("value", jsonStr p)]

-- | Resolve the outer source field to emit. `auto` is the internal
-- sentinel meaning "use the runtime classifier"; it is never written
-- by users (the parser rejects `@source auto`) but the manifest uses
-- it as the default for list / compound types where the classifier
-- handles inline-or-file dispatch.
resolvedSourceJson :: Maybe SourceAtom -> Maybe WireShape -> Text
resolvedSourceJson (Just a) _ = sourceAtomJson a
resolvedSourceJson Nothing mshape = case fmap underOptional mshape of
      Just (WScalar _) -> sourceAtomJson SourceInline
      Just WStr        -> sourceAtomJson SourceInline
      -- An IFile's command-line form is the path the pool opens, never
      -- the file's contents.
      Just WIFile      -> sourceAtomJson SourceInline
      -- A constructor is always written literally on the command line;
      -- there is no reading under which `A` names a file.
      Just WEnum       -> sourceAtomJson SourceInline
      _                -> jsonStr "auto"

-- | Emit the outer form atom, or `"auto"` when none is set. `auto` is
-- the runtime sentinel for "use the classifier"; it is never written
-- by users.
resolvedFormJson :: Maybe FormAtom -> Text
resolvedFormJson Nothing  = jsonStr "auto"
resolvedFormJson (Just a) = formAtomJson a

-- | Emit the per-element source atom or `"inline"` (the default).
resolvedListSourceJson :: Maybe SourceAtom -> Text
resolvedListSourceJson Nothing  = sourceAtomJson SourceInline
resolvedListSourceJson (Just a) = sourceAtomJson a

-- | Emit the per-element form atom or `"auto"` (the classifier).
resolvedListFormJson :: Maybe FormAtom -> Text
resolvedListFormJson Nothing  = jsonStr "auto"
resolvedListFormJson (Just a) = formAtomJson a

-- | Emit a list of checks as a JSON array.
checksJson :: [Check] -> Text
checksJson cs = jsonArr (map checkJson cs)

-- | The CLI-shape fields shared by positional and option args. The
-- wire schema (when known) drives the default source: scalar
-- primitives and Str default to `"inline"`, everything else defaults
-- to the classifier sentinel `"auto"`.
ioShapeFields :: Maybe WireShape
              -> Bool
              -> Maybe SourceAtom
              -> Maybe FormAtom
              -> [Check]
              -> Maybe SourceAtom
              -> Maybe FormAtom
              -> [Check]
              -> [(Text, Text)]
ioShapeFields mschema many mSrc mForm cks mLSrc mLForm lcks =
  [ ("source",      resolvedSourceJson mSrc mschema)
  , ("form",        resolvedFormJson mForm)
  , ("checks",      checksJson cks)
  , ("list_source", resolvedListSourceJson mLSrc)
  , ("list_form",   resolvedListFormJson mLForm)
  , ("list_checks", checksJson lcks)
  , ("format",      jsonMaybeStr
                      (renderFormatHint mschema many mSrc mForm cks
                         mLSrc mLForm lcks))
  ]

-- | One-line user-facing "Format:" hint describing how to type input
-- for an argument that uses a non-default `@source` / `@form` /
-- `@check.*` / `@list.*` configuration. Returns 'Nothing' when the
-- default contract applies (the type line is then enough).
renderFormatHint :: Maybe WireShape -> Bool
                 -> Maybe SourceAtom -> Maybe FormAtom -> [Check]
                 -> Maybe SourceAtom -> Maybe FormAtom -> [Check]
                 -> Maybe Text
renderFormatHint mschema many mSrc mForm cks mLSrc mLForm lcks
  | many = Just "one or more argv tokens, each parsed as the element type"
  | mForm == Just FormTable = Just
      "path to a table whose header row names its columns (CSV or TSV), Arrow IPC, Parquet or a morloc packet; `-` reads stdin"
  | otherwise = case fmap underOptional mschema of
      Nothing -> Nothing
      Just s -> case s of
        -- The legal values are already listed in the argument's own
        -- help text, so a format hint would only repeat them.
        WEnum   -> Nothing
        WStr    -> strFormatHint mSrc cks
        WIFile  -> Just "path to a morloc data or stream file"
        WList e -> listFormatHint e mForm cks mLSrc mLForm lcks
        _       -> Nothing

-- | Format hint for `Str` arguments. Always produces a hint: `Str` is
-- the one type where argv is genuinely ambiguous (is this the value or
-- a path to it?), so the default reading is stated rather than left to
-- be inferred from the absence of a line.
strFormatHint :: Maybe SourceAtom -> [Check] -> Maybe Text
strFormatHint mSrc cks
  | mSrc == Just SourceFile =
      Just "read the value from the file at this path"
  | otherwise = case cks of
      (CheckPath (PathPerm p) : _) -> Just (pathCheckHint p)
      _                            -> Just "literal string"

-- | Map a path-permission mode to a user-facing phrase. The four
-- accepted modes are r / w / x / rw; see 'parseCheck' for the
-- pre-open predicates each mode names.
pathCheckHint :: Text -> Text
pathCheckHint p = case MT.unpack p of
  "r"  -> "path to a readable file"
  "w"  -> "path to a writable file (created if it does not exist)"
  "x"  -> "path to a file that does not yet exist (parent must be writable)"
  "rw" -> "path to a readable and writable existing file"
  _    -> "must satisfy path mode `" <> p <> "`"

-- | Format hint for a list argument. Considers the outer
-- `@form` / `@check.*` first, then per-element overrides.
listFormatHint :: WireShape -> Maybe FormAtom -> [Check]
               -> Maybe SourceAtom -> Maybe FormAtom -> [Check]
               -> Maybe Text
listFormatHint elemSchema mForm _cks mLSrc mLForm lcks =
  case mForm of
    Just FormList ->
      Just (formListHint elemSchema mLSrc mLForm lcks)
    Just FormBytes ->
      Just (bytesHint elemSchema Hybrid)
    Just FormBytesOnly ->
      Just (bytesHint elemSchema Raw)
    Just FormPacket ->
      Just (bytesHint elemSchema Packet)
    _ -> Nothing

-- | Internal enum for the three bytes-family display variants.
data BytesVariant = Hybrid | Raw | Packet

-- | Format hint for `@form bytes` / `bytes-only` / `packet`.
bytesHint :: WireShape -> BytesVariant -> Text
bytesHint elemSchema variant = case variant of
  Hybrid -> "path to readable file (morloc packet or " <> packedDescr elemSchema <> ")"
  Raw    -> "path to readable " <> packedDescr elemSchema
  Packet -> "path to morloc packet"

-- | A short phrase describing the binary layout of a fixed-width scalar.
packedDescr :: WireShape -> Text
packedDescr (WScalar (WUInt 1)) = "raw binary"
packedDescr (WScalar (WSInt n)) = "packed int" <> MT.pack (show (8 * n))
packedDescr (WScalar (WUInt n)) = "packed uint" <> MT.pack (show (8 * n))
packedDescr (WScalar (WFloat n)) = "packed f" <> MT.pack (show (8 * n))
packedDescr (WScalar WBool) = "packed booleans (0/1)"
packedDescr (WAlphabet _) = "raw symbols"
packedDescr _ = "packed bytes"

-- | Format hint for `@form list`: file with newline-delimited
-- elements, optionally with per-element overrides.
formListHint :: WireShape -> Maybe SourceAtom -> Maybe FormAtom -> [Check] -> Text
formListHint elemSchema mLSrc mLForm lcks =
  let base = baseLine elemSchema mLSrc mLForm
      checkSuffix = case lcks of
        (CheckPath (PathPerm p) : _) -> "; " <> pathCheckHint p
        _                            -> ""
  in base <> checkSuffix
  where
    baseLine es ms mf = case mf of
      Just FormPacket ->
        "path to text file; each line a morloc packet filename"
      Just FormBytes ->
        "path to text file; each line a " <> "morloc packet or " <> packedDescr (innerOrSelf es)
      Just FormBytesOnly ->
        "path to a text file; each line a path to " <> packedDescr (innerOrSelf es)
      _ -> case ms of
        Just SourceFile ->
          "path to a text file; each line is one value"
        _ -> defaultPerLine es

    defaultPerLine es = case underOptional es of
      WStr      -> "path to text file with one string per line"
      WIFile    -> "path to text file with one file path per line"
      WEnum     -> "path to text file with one constructor name per line"
      WAlphabet _ -> "path to text file with one symbol per line"
      WList (WAlphabet _) -> "path to text file with one string of symbols per line"
      WScalar _ -> "path to text file with one value per line"
      WList _   -> "path to text file with one JSON array per line"
      _         -> "path to file with one row per line: JSON, or cells without a header"

    -- For `[[UInt8]]` etc., the bytes-family description uses the
    -- innermost element width.
    innerOrSelf es = case underOptional es of
      WList inner -> inner
      _           -> es

-- | The wire shape of each field of an unrolled record, keyed by field name.
groupEntryShapes :: SerialAST -> [(Key, WireShape)]
groupEntryShapes ast0 = case peelPack ast0 of
    SerialObject _ _ _ _ kids -> [(k, wireShape child) | (k, child) <- kids]
    _ -> []
  where
    peelPack (SerialPack _ (_, inner)) = peelPack inner
    peelPack x                          = x

-- | The `parse` field of an argument with `@parse` formats: each format's
-- name and extensions, and whether the nexus supplies a path at which the
-- parsed value is staged (for an @IFile@ argument; an @IStream@ is read
-- while its parser runs).
parseFields :: [ParseSpec] -> Type -> [(Text, Text)]
parseFields [] _ = []
parseFields ps t =
  [ ( "parse"
    , jsonObj
        [ ("formats", jsonArr [ jsonObj [("name", jsonStr (psName p)), ("exts", jsonStrArr (psExts p))] | p <- ps ])
        , ("stage", jsonBool (isStream t))
        ]
    )
  ]
  where
    isStream (OptionalT x) = isStream x
    isStream (AppT (VarT v) _) = v == MBT.ifileVar
    isStream _ = False

-- | Serialize a 'CmdArg' to JSON.
--
--   * @mEmit@         written into the "schema" field. 'Nothing' skips
--                     the field entirely (group entries pass 'Nothing'
--                     because the group's schema is authoritative).
--   * @mShape@        the wire shape that picks the defaults (source,
--                     quoted, format hint). A group entry has one but
--                     emits no schema.
--   * @mGeneral@      hint-stripped form of @mEmit@, emitted alongside
--                     it as "general_schema".
--   * @armSchemas@    per-field wire schemas of a 'CmdArgAlt''s arms.
--   * @entryShapes@   per-entry wire shapes of a 'CmdArgGrp'.
argToJson :: Text -> Maybe Text -> Maybe Text -> Maybe WireShape -> [(Key, Text)] -> [(Key, WireShape)] -> CmdArg -> Text
argToJson key mEmit mGeneral mShape _ _ (CmdArgPos r) =
  jsonObj $
    [ ("kind", jsonStr "pos"), ("key", jsonStr key) ]
    ++ schemaField mEmit mGeneral
    ++ [ ("type", jsonStr (typeDescStr (argPosDocType r)))
       , ("name", jsonMaybeStr (argPosDocName r))
       , ("metavar", jsonMaybeStr (argPosDocMetavar r))
       , ("quoted", jsonBool (isQuotedArg (argPosDocSource r) (argPosDocMany r) mShape))
       , ("many", jsonBool (argPosDocMany r))
       , ("stdin", jsonBool (argPosDocStdin r))
       , ("desc", jsonStrArr (argPosDocDesc r))
       , ("constraints", constraintsJsonFor (argPosDocType r))
       , ("metadata", metadataEmpty)
       ]
    ++ ioShapeFields mShape (argPosDocMany r)
         (argPosDocSource r) (argPosDocForm r) (argPosDocChecks r)
         (argPosDocListSource r) (argPosDocListForm r) (argPosDocListChecks r)
    ++ parseFields (argPosDocParse r) (argPosDocType r)
argToJson key mEmit mGeneral mShape _ _ (CmdArgOpt r) =
  jsonObj $
    [ ("kind", jsonStr "opt"), ("key", jsonStr key) ]
    ++ schemaField mEmit mGeneral
    ++ [ ("type", jsonStr (typeDescStr (argOptDocType r)))
       , ("metavar", jsonStr (argOptDocMetavar r))
       , ("quoted", jsonBool (isQuotedArg (argOptDocSource r) (argOptDocMany r) mShape))
       , ("many", jsonBool (argOptDocMany r))
       , ("short", cliOptShortJson (argOptDocArg r))
       , ("long", cliOptLongJson (argOptDocArg r))
       , ("default", jsonStr (argOptDocDefault r))
       , ("desc", jsonStrArr (argOptDocDesc r))
       , ("constraints", constraintsJsonFor (argOptDocType r))
       , ("metadata", metadataEmpty)
       ]
    ++ ioShapeFields mShape (argOptDocMany r)
         (argOptDocSource r) (argOptDocForm r) (argOptDocChecks r)
         (argOptDocListSource r) (argOptDocListForm r) (argOptDocListChecks r)
    ++ parseFields (argOptDocParse r) (argOptDocType r)
argToJson key _ _ _ _ _ (CmdArgFlag r) =
  jsonObj
    [ ("kind", jsonStr "flag")
    , ("key", jsonStr key)
    , ("short", cliOptShortJson (argFlagDocOpt r))
    , ("long", cliOptLongJson (argFlagDocOpt r))
    , ("long_rev", flagRevJson (argFlagDocOptRev r))
    , ("short_rev", flagRevShortJson (argFlagDocOptRev r))
    , ("default", jsonStr (argFlagDocDefault r))
    , ("desc", jsonStrArr (argFlagDocDesc r))
    , ("metadata", metadataEmpty)
    ]
argToJson key mEmit mGeneral _ armSchemas _ (CmdArgAlt r) =
  jsonObj $
    [ ("kind", jsonStr "alt"), ("key", jsonStr key) ]
    ++ schemaField mEmit mGeneral
    ++ [ ("type", jsonStr (typeDescStr (altDocType r)))
       , ("metavar", jsonStr (altDocMetavar r))
       , ("desc", jsonStrArr (altDocDesc r))
       , ("required", jsonBool (altDocRequired r))
       , ("default", maybe jsonNull jsonStr (altDocDefault r))
       , ("arms", jsonArr [armJson arm | arm <- altDocArms r])
       , ("metadata", metadataEmpty)
       ]
  where
    -- A field's schema is keyed by its constructor and position.
    armJson arm =
      jsonObj
        [ ("ctor", jsonStr (altArmCtor arm))
        , ("long", jsonStr (altArmLong arm))
        , ("desc", jsonStrArr (altArmDesc arm))
        , ("fields", jsonArr
            [ jsonObj
                [ ("type", jsonStr (typeDescStr ft))
                , ("schema", maybe jsonNull jsonStr
                    (lookup (Key (altArmCtor arm <> "/" <> MT.pack (show i))) armSchemas))
                ]
            | (i, ft) <- indexed (altArmFields arm)
            ])
        ]
argToJson key mEmit mGeneral _ _ entryShapes (CmdArgGrp r) =
  jsonObj $
    [ ("kind", jsonStr "grp"), ("key", jsonStr key) ]
    ++ schemaField mEmit mGeneral
    ++ [ ("type", jsonStr (render (pretty (recDocType r))))
       , ("metavar", jsonStr (recDocMetavar r))
       , ("desc", jsonStrArr (recDocDesc r))
       , ("group_opt", grpOptJson (recDocOpt r))
       , ("entries", jsonArr [grpEntryJson fieldKey v | (fieldKey, v) <- recDocEntries r])
       , ("constraints", constraintsJsonFor (recDocType r))
       , ("metadata", metadataEmpty)
       ]
  where
    grpOptJson Nothing = jsonNull
    grpOptJson (Just opt) =
      jsonObj
        [ ("short", cliOptShortJson opt)
        , ("long", cliOptLongJson opt)
        ]

    -- The group's schema covers its entries; each entry's shape still
    -- picks its own defaults. An unrolled field is addressed by its record
    -- field name, so that is both the entry's key and the published key of
    -- the option backing it.
    grpEntryJson fieldKey entry =
      jsonObj
        [ ("key", jsonStr (unKey fieldKey))
        , ("arg", argToJson (unKey fieldKey) Nothing Nothing
                    (lookup fieldKey entryShapes) [] []
                    (either CmdArgFlag CmdArgOpt entry))
        ]

-- | The two schema slots for a typed arg. Spliced by 'argToJson' into
-- the per-variant field list in a consistent position. @schema@ is the concrete
-- (pool-resolved) form the runtime dispatches on; @general_schema@ is
-- the same form with concrete-type hints stripped, which is what the
-- machine-readable help publishes as the interface's data contract.
-- Emitting both keeps dispatch exact without publishing a contract
-- that moves when the implementation language does.
schemaField :: Maybe Text -> Maybe Text -> [(Text, Text)]
schemaField Nothing _ = []
schemaField (Just s) mGen =
  ("schema", jsonStr s)
    : maybe [] (\g -> [("general_schema", jsonStr g)]) mGen

-- | Compute the `quoted` flag emitted for a typed CLI arg. The flag
-- tells the nexus to JSON-wrap the argv string before handing it to
-- the runtime, so a bare Str like `Joe Dirt` becomes `"Joe Dirt"` for
-- the JSON parser. With `@source file` the argv is a path, read
-- unquoted. An IFile's argv is the path its handle names, so it is
-- quoted the same way as a Str.
isQuotedArg :: Maybe SourceAtom -> Bool -> Maybe WireShape -> Bool
isQuotedArg mSource many mshape =
  case mshape of
    Nothing -> False
    Just s
      | mSource == Just SourceFile -> False
      | many -> case s of
          WList e -> underOptional e `elem` [WStr, WIFile]
          _ -> False
      | otherwise -> underOptional s `elem` [WStr, WIFile]

-- ======================================================================
-- Argument spec validation (compile-time)
-- ======================================================================
--
-- 'validateArgSpecs' is invoked once per command (remote or pure)
-- after the SerialASTs and rendered schema text are computed. It
-- enforces the wire-shape constraints that depend on the schema
-- (and therefore cannot be checked at the docstring-resolution
-- stage), and type-checks each option's 'default:' value against
-- its SerialAST.

-- | Top-level validator. Walks each CmdArg in lockstep with its
-- SerialAST and the already-rendered schema text. The caller renders
-- the schemas once for the manifest; the validator reuses them rather
-- than re-rendering.
validateArgSpecs :: Int -> [CmdArg] -> [SerialAST] -> [Text] -> MorlocMonad ()
validateArgSpecs i cmdargs asts schemas = do
  case zipExact cmdargs asts >>= (`zipExact` schemas) of
    Nothing ->
      MM.throwCompilerBug $
        "command at index" <+> pretty i <+> "has" <+> pretty (length cmdargs)
          <+> "documented arguments," <+> pretty (length asts) <+> "wire forms and"
          <+> pretty (length schemas) <+> "schemas"
    Just entries -> do
      loc <- Docstrings.argLocPrefix i
      mapM_ (validateOne loc) (indexedFrom 1 entries)
  where
    validateOne :: MDoc -> (Int, ((CmdArg, SerialAST), Text)) -> MorlocMonad ()
    validateOne loc (n, ((arg, ast), schemaText)) = do
      let argLoc = loc <> "argument #" <> pretty n
      case arg of
        CmdArgPos r -> do
          checkStdinWire argLoc r ast
          checkManyWire argLoc (argPosDocMany r) ast schemaText
          checkArgShape argLoc ast schemaText arg
          checkTableForm argLoc (argPosDocForm r) ast
        CmdArgOpt r -> do
          checkManyWire argLoc (argOptDocMany r) ast schemaText
          checkDefault  argLoc ast (argOptDocDefault r)
          checkArgShape argLoc ast schemaText arg
          checkTableOption argLoc (argOptDocForm r)
        CmdArgFlag _ -> return ()
        CmdArgGrp r  -> validateGroup argLoc r ast
        CmdArgAlt r  -> validateAlt argLoc r ast

    checkTableForm :: MDoc -> Maybe FormAtom -> SerialAST -> MorlocMonad ()
    checkTableForm argLoc (Just FormTable) ast = case tableFormProblem ast of
      Nothing -> return ()
      Just e  -> MM.throwRejected $ argLoc <> ": " <> pretty e
    checkTableForm _ _ _ = return ()

    checkTableOption :: MDoc -> Maybe FormAtom -> MorlocMonad ()
    checkTableOption argLoc (Just FormTable) = MM.throwRejected $ argLoc
      <> ": `@form table` is only for a positional argument; an option's"
      <> " `@default` is JSON, which a table argument does not read"
    checkTableOption _ _ = return ()

    checkArgShape :: MDoc -> SerialAST -> Text -> CmdArg -> MorlocMonad ()
    checkArgShape argLoc ast schemaText arg =
      case Docstrings.validateCmdArg (wireShape ast) schemaText arg of
        Right _ -> return ()
        Left e  -> MM.throwRejected $ argLoc <> ": " <> pretty e

-- | Why `@form table` cannot read a value of this type, if it cannot
-- (CLI-13): it reads a `Table`, or a list of records whose fields are
-- table cells. An enum is a cell of a record list but not of a table.
tableFormProblem :: SerialAST -> Maybe Text
tableFormProblem ast = case ast of
  SerialObject _ NamTable _ _ cols -> firstBad False cols
  SerialList _ _ _ _ (SerialObject _ o _ _ fields) | o /= NamTable -> firstBad True fields
  SerialList {} ->
    Just "`@form table` reads a list of records; this list's elements are not records"
  _ -> Just "`@form table` reads a `Table` or a list of records"
  where
    firstBad enumOk entries = listToMaybe
      [ "`@form table`: field `" <> unKey k <> "` cannot be a table cell"
          <> " (a cell holds Str, Bool, Int, a sized number, Real"
          <> (if enumOk then ", an enum" else "") <> ", or an optional of one)"
      | (k, a) <- entries, not (cell enumOk a) ]
    cell enumOk (SerialOptional _ a) = scalar enumOk a
    cell enumOk a = scalar enumOk a
    scalar enumOk a = case a of
      SerialPrim {}   -> True
      SerialEnum _ _ (EnumTags _) -> enumOk
      SerialEnum _ _ (EnumSymbols _) -> False
      _               -> False

-- | CLI-3: an `@stdin` argument names a file, `-` or nothing for stdin. A
-- `Str` is that path, read as `@check.path r`; an alphabet sequence is the
-- file's symbols, read as `@source file` (CLI-22).
stdinArgs :: [CmdArg] -> [SerialAST] -> [CmdArg]
stdinArgs args asts = maybe args (map (uncurry stdinArg)) (zipExact args asts)
  where
    stdinArg (CmdArgPos r) ast
      | argPosDocStdin r = CmdArgPos $ case wireShape ast of
          WList (WAlphabet _) | isNothing (argPosDocSource r) -> r {argPosDocSource = Just SourceFile}
          WStr | not (any isPathCheck (argPosDocChecks r)) ->
            r {argPosDocChecks = argPosDocChecks r <> [CheckPath (PathPerm "r")]}
          _ -> r
    stdinArg a _ = a
    isPathCheck (CheckPath _) = True

-- | CLI-3: an `@stdin` argument is a `Str` or an alphabet sequence, and an
-- alphabet sequence there is read from its file, never inline.
checkStdinWire :: MDoc -> ArgPosDocSet -> SerialAST -> MorlocMonad ()
checkStdinWire loc r ast
  | not (argPosDocStdin r) = return ()
  | WStr <- wireShape ast = return ()
  | WList (WAlphabet _) <- wireShape ast, argPosDocSource r == Just SourceFile = return ()
  | WList (WAlphabet _) <- wireShape ast = MM.throwRejected $
      loc <> ": an `@stdin` alphabet sequence is read from a file or stdin, never inline;"
        <+> "drop its `@source`."
  | otherwise = MM.throwRejected $
      loc <> ": `@stdin` is only for a `Str` or an alphabet sequence argument; this one is"
        <+> pretty (Docstrings.shapeName (wireShape ast)) <> "."

-- | `@many` requires an array wire type.
checkManyWire :: MDoc -> Bool -> SerialAST -> Text -> MorlocMonad ()
checkManyWire _   False _ _ = return ()
checkManyWire loc True ast schema
  | WList _ <- wireShape ast = return ()
  | otherwise = MM.throwRejected $
      loc <> ": `@many` requires a list-typed argument (wire schema"
        <> " starting with `a`); got `" <> pretty schema <> "`. Remove"
        <> " `@many` or change the type to a list."

-- | Parse the default text as JSON and structurally validate it
-- against the SerialAST. Parser failures are surfaced verbatim --
-- being explicit about the message's origin is preferable to
-- rewriting the parser's framing, which varies between aeson
-- versions.
checkDefault :: MDoc -> SerialAST -> Text -> MorlocMonad ()
checkDefault loc ast defaultText =
  case Aeson.eitherDecodeStrict (TE.encodeUtf8 defaultText) of
    Left e -> MM.throwRejected $ formatBlock
      [ loc <> ": default value is not valid JSON, parser message:"
      , pretty (MT.pack e)
      , "Default text:"
      , pretty (truncateForMsg defaultText)
      ]
    Right value -> do
      let spelling = jsonSpelling defaultText
      case jsRepeated spelling of
        ((p, k) : _) -> MM.throwRejected $
          loc <> ": default" <> pathAt p <> " gives the key `" <> pretty k <> "` more than once"
        [] -> validateValueAgainstAST (Set.fromList (jsSpelled spelling)) loc (RecEnv Map.empty) rootPath ast value

-- | Whether a list of this element is a byte list on the wire.
wireByte :: SerialAST -> Bool
wireByte (SerialPrim _ PU8) = True
wireByte (SerialPack _ (_, inner)) = wireByte inner
wireByte _ = False

-- | The number of bytes a base64 string decodes to, as the runtime reads
-- it (WIRE-12): the standard or URL-safe alphabet, not both; padded or
-- not, but padding complete; no whitespace; unused bits zero.
base64Length :: Text -> Either Text Int
base64Length s = do
  let body = MT.takeWhile (/= '=') s
      pad = MT.length s - MT.length body
      urlSafe = MT.any (`elem` ("-_" :: String)) body
      alphabet = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> (if urlSafe then "-_" else "+/")
      sextet c = maybe 0 id (List.elemIndex c alphabet)
      n = MT.length body
  CM.unless (MT.all (`elem` alphabet) body) $
    Left "it holds a character outside the base64 alphabet"
  CM.unless (MT.all (== '=') (MT.drop n s)) $
    Left "`=` appears before its end"
  CM.when (pad > 0 && (pad > 2 || MT.length s `mod` 4 /= 0)) $
    Left "its padding is incomplete or too long"
  CM.when (n `mod` 4 == 1) $
    Left "its length is not a whole number of bytes"
  let lastBits = if n == 0 then 0 else sextet (MT.last body)
      unused = case n `mod` 4 of
        2 -> lastBits `mod` 16
        3 -> lastBits `mod` 4
        _ -> 0
  CM.unless (unused == 0) $
    Left "its last character has unused bits set"
  return (n * 3 `div` 4)

-- | An unrolled `data` argument's arms must be the type's constructors as
-- the wire knows them, in the same order and with the same field counts;
-- the default, if any, must be a value of the type.
validateAlt :: MDoc -> AltDocSet -> SerialAST -> MorlocMonad ()
validateAlt loc r ast = do
  wireArms <- case altVariantArms ast of
    Just as -> return as
    Nothing | isAlphabet ast -> MM.throwRejected $
      loc <> ": `@unroll` does not apply to an alphabet, which is read as its symbols (CLI-22)"
    Nothing -> MM.throwRejected $
      loc <> ": `@unroll` needs a `data`-typed argument, but the wire form is not one"
  let declared = [(altArmCtor a, length (altArmFields a)) | a <- altDocArms r]
  when (declared /= [(n, length fs) | (n, fs) <- wireArms]) $
    MM.throwCompilerBug $
      loc <> ": the constructors of the unrolled `data` disagree with its wire form"
  case [n | (_, fs) <- altArmFieldAsts ast, f <- fs, n <- Serial.unboundRefs f] of
    [] -> return ()
    (n : _) -> MM.throwCompilerBug $
      loc <> ": an arm field's wire schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it"
  CM.forM_ (altDocDefault r) (checkDefault loc ast)

-- | Whether a character is a symbol of an alphabet: its code point is the
-- byte (WIRE-14).
alphabetElem :: SerialAST -> Bool
alphabetElem (SerialEnum _ _ (EnumSymbols _)) = True
alphabetElem _ = False

isSymbol :: [(Text, Word8)] -> Char -> Bool
isSymbol ss c = fromEnum c <= 255 && toEnum (fromEnum c) `elem` map snd ss

-- | An alphabet's symbols as a JSON string would spell them.
symbolSet :: [(Text, Word8)] -> Text
symbolSet ss = TE.decodeUtf8 (BSL.toStrict (Aeson.encode (MT.pack [toEnum (fromIntegral b) | (_, b) <- ss])))

-- | The arms of the variant or enum an argument's serial AST is built on,
-- looking through the optional an omittable argument wraps it in.
altVariantArms :: SerialAST -> Maybe [(Text, [SerialAST])]
altVariantArms (SerialPack _ (_, inner)) = altVariantArms inner
altVariantArms (SerialOptional _ inner) = altVariantArms inner
altVariantArms (SerialVariant _ _ _ _ as) = Just as
altVariantArms (SerialEnum _ _ (EnumTags ns)) = Just [(n, []) | n <- ns]
altVariantArms (SerialEnum _ _ (EnumSymbols _)) = Nothing
altVariantArms _ = Nothing

isAlphabet :: SerialAST -> Bool
isAlphabet (SerialPack _ (_, inner)) = isAlphabet inner
isAlphabet (SerialOptional _ inner) = isAlphabet inner
isAlphabet (SerialEnum _ _ (EnumSymbols _)) = True
isAlphabet _ = False

-- | The hint-free wire schema of each field of each arm, each made self-contained:
-- an arm's field may refer back to the type it belongs to, and the nexus
-- reads a field's value on its own.
altArmFieldSchemas :: SerialAST -> MorlocMonad [(Text, [Text])]
altArmFieldSchemas ast = mapM (\(n, fs) -> (,) n <$> mapM (fmap wsGeneral . MM.liftEither . Serial.wireSchemaOf) fs) (altArmFieldAsts ast)

altArmFieldAsts :: SerialAST -> [(Text, [SerialAST])]
altArmFieldAsts ast0 = case peelPack ast0 of
    v@(SerialVariant {}) | SerialVariant _ _ _ _ as <- Serial.closedLayer v -> as
    SerialEnum _ _ (EnumTags ns) -> [(n, []) | n <- ns]
    _ -> []
  where
    peelPack (SerialPack _ (_, inner)) = peelPack inner
    peelPack (SerialOptional _ inner) = peelPack inner
    peelPack x = x

-- Recurse into the entries of an unrolled record group, matching them
-- against the SerialObject's per-field parameters.
validateGroup :: MDoc -> RecDocSet -> SerialAST -> MorlocMonad ()
validateGroup loc r ast = case peelGroupAst ast of
  Just obj@(SerialObject {}) | SerialObject _ _ _ _ asts <- Serial.closedLayer obj -> do
    let entries = recDocEntries r
    CM.forM_ entries $ \(k, entry) -> do
      let entryLoc = loc <> "/field " <> pretty (unKey k)
      case lookup k asts of
        Nothing -> MM.throwCompilerBug $
          entryLoc <> ": no schema field for unrolled record entry"
        Just subAst | (n : _) <- Serial.unboundRefs subAst -> MM.throwCompilerBug $
          entryLoc <> ": the field's wire schema refers back to" <+> squotes (pretty n) <+> "outside any declaration of it"
        Just subAst -> case entry of
          Right opt -> do
            subSchema <- wsConcrete <$> MM.liftEither (Serial.wireSchemaOf subAst)
            checkManyWire entryLoc (argOptDocMany opt) subAst subSchema
            checkDefault entryLoc subAst (argOptDocDefault opt)
            when (argOptDocForm opt == Just FormTable) $ MM.throwRejected $
              entryLoc <> ": `@form table` is only for a positional argument, not a field of an unrolled record"
            case Docstrings.validateCmdArg (wireShape subAst) subSchema (CmdArgOpt opt) of
              Right _ -> return ()
              Left e  -> MM.throwRejected $ entryLoc <> ": " <> pretty e
          Left _ -> return ()
  _ -> return ()
  where
    -- A group's AST may be wrapped in a SerialPack (newtype-over-record).
    peelGroupAst (SerialPack _ (_, inner)) = peelGroupAst inner
    peelGroupAst a = Just a

-- ----------------------------------------------------------------------
-- Default-value validation
-- ----------------------------------------------------------------------

-- | Recursive-type env: the nearest enclosing node binding each id, with
-- the env it was bound under.
newtype RecEnv = RecEnv (Map.Map RecId (SerialAST, RecEnv))

-- | The "JSON path" within the default value at which validation is
-- currently happening, innermost step first, used to anchor mismatch
-- diagnostics. Local to this module; do NOT confuse with
-- 'Morloc.Namespace.Prim.Path' (the filesystem-path alias used elsewhere).
type JsonPath = [JsonStep]

data JsonStep = JsonIndex Int | JsonKey Text
  deriving (Eq, Ord)

-- | Read the tokens of a JSON text: the paths of its numbers written with a
-- fraction or an exponent, and of its objects that give a key twice. The
-- runtime reads an integer only in plain integer form, so such a number is
-- refused where an integer is expected; a repeated key is refused, since
-- which of its values is read is not specified.
data JsonSpelling = JsonSpelling
  { jsSpelled :: [JsonPath]
  , jsRepeated :: [(JsonPath, Text)]
  }

instance Semigroup JsonSpelling where
  JsonSpelling a b <> JsonSpelling c d = JsonSpelling (a <> c) (b <> d)

instance Monoid JsonSpelling where
  mempty = JsonSpelling [] []

jsonSpelling :: Text -> JsonSpelling
jsonSpelling t = fst (tok [] (AesonDec.bsToTokens (TE.encodeUtf8 t)))
  where
    tok :: JsonPath -> AesonTok.Tokens k e -> (JsonSpelling, Maybe k)
    tok _ (AesonTok.TkLit _ k) = (mempty, Just k)
    tok _ (AesonTok.TkText _ k) = (mempty, Just k)
    tok p (AesonTok.TkNumber n k) = case n of
      AesonTok.NumInteger _ -> (mempty, Just k)
      _ -> (JsonSpelling [p] [], Just k)
    tok p (AesonTok.TkArrayOpen a) = arr p 0 a
    tok p (AesonTok.TkRecordOpen r) = obj p Set.empty r
    tok _ (AesonTok.TkErr _) = (mempty, Nothing)

    arr :: JsonPath -> Int -> AesonTok.TkArray k e -> (JsonSpelling, Maybe k)
    arr p i (AesonTok.TkItem ts) = case tok (JsonIndex i : p) ts of
      (xs, Just rest) -> let (ys, k) = arr p (i + 1) rest in (xs <> ys, k)
      (xs, Nothing) -> (xs, Nothing)
    arr _ _ (AesonTok.TkArrayEnd k) = (mempty, Just k)
    arr _ _ (AesonTok.TkArrayErr _) = (mempty, Nothing)

    obj :: JsonPath -> Set Text -> AesonTok.TkRecord k e -> (JsonSpelling, Maybe k)
    obj p seen (AesonTok.TkPair key ts) =
      let name = AesonKey.toText key
          again = JsonSpelling [] [(p, name) | Set.member name seen]
       in case tok (JsonKey name : p) ts of
            (xs, Just rest) -> let (ys, k) = obj p (Set.insert name seen) rest in (again <> xs <> ys, k)
            (xs, Nothing) -> (again <> xs, Nothing)
    obj _ _ (AesonTok.TkRecordEnd k) = (mempty, Just k)
    obj _ _ (AesonTok.TkRecordErr _) = (mempty, Nothing)

-- | Walk a JSON value against a SerialAST. Errors point at the path,
-- the expected wire shape, and a (truncated) snippet of the offending
-- value.
validateValueAgainstAST :: Set JsonPath -> MDoc -> RecEnv -> JsonPath -> SerialAST -> Aeson.Value -> MorlocMonad ()
validateValueAgainstAST spelled loc env0 path ast value
  | integerAst ast, Aeson.Number n <- value, DS.isInteger n, path `Set.member` spelled =
      MM.throwRejected $ formatBlock
        [ loc <> ": default" <> pathAt path <> " is an integer written with a"
            <> " fraction or an exponent; write it in plain integer form."
        , "Expected: " <> pretty (expectedJsonShape ast)
        ]
  | otherwise = case (ast, value) of
  -- SerialPack: newtype/alias is transparent for default validation;
  -- the user writes the JSON shape of the underlying packed type.
  (SerialPack _ (_, inner), _) ->
    validateValueAgainstAST spelled loc env path inner value

  -- Primitives.
  (SerialNull _,    Aeson.Null)     -> return ()
  (SerialPrim _ PBool, Aeson.Bool _)   -> return ()
  (SerialPrim _ PStr,  Aeson.String _) -> return ()
  -- Stream-handle types at the JSON CLI boundary appear as the path
  -- string the receiving pool will re-open. Same wire shape as
  -- a Str.
  (SerialIFile _ _,   Aeson.String _) -> return ()
  (SerialOStream _ _, Aeson.String _) -> return ()
  (SerialIStream _ _, Aeson.String _) -> return ()
  (SerialPrim _ p, v)
    | primIsReal p -> checkRealLike loc path ast v
    | Just (lo, hi) <- primIntRange p -> checkInteger loc path ast (Just lo, Just hi) v
  (SerialPrim _ PInt, v) -> checkInteger loc path ast (Nothing, Nothing) v

  -- Optional: null OR the inner type's value.
  (SerialOptional _ _,     Aeson.Null) -> return ()
  (SerialOptional _ inner, v)          -> validateValueAgainstAST spelled loc env path inner v

  -- A `data` value is written as its constructor name, matching what the
  -- runtime's JSON reader accepts. An enum is the bare name. A
  -- payload-bearing arm is a single-key object keyed by the arm name,
  -- whose value lists the arm's fields; an arm taking no arguments is
  -- still spelled bare. An unlisted name falls through to the mismatch
  -- reporter, which names the whole legal set.
  (SerialEnum _ _ (EnumTags ctors), Aeson.String name)
    | name `elem` ctors -> return ()
  -- An alphabet value is a one-character string, a sequence a string of its
  -- symbols, each character the byte of its code point (WIRE-14).
  (SerialEnum _ _ (EnumSymbols ss), Aeson.String s)
    | [c] <- MT.unpack s, isSymbol ss c -> return ()
  (SerialList _ _ _ dim (SerialEnum _ _ (EnumSymbols ss)), Aeson.String s)
    | MT.all (isSymbol ss) s
    , case dim of
        Just (NatLitK n) -> n == fromIntegral (MT.length s)
        _ -> True -> return ()
  (SerialVariant _ _ _ _ arms, Aeson.String name)
    | Just [] <- lookup name arms -> return ()
  (SerialVariant _ _ _ _ arms, Aeson.Object o)
    | [(k, fieldsVal)] <- KM.toList o
    , Just fieldAsts <- lookup (AesonKey.toText k) arms
    , Aeson.Array vs <- fieldsVal
    , Just pairs <- zipExact fieldAsts (V.toList vs) ->
        CM.forM_ (indexed pairs) $ \(j, (subAst, v)) ->
          validateValueAgainstAST spelled loc env (JsonIndex j : JsonKey (AesonKey.toText k) : path) subAst v

  -- A byte list may also be a base64 string (WIRE-12).
  (SerialList _ _ _ dim elemAst, Aeson.String s) | wireByte elemAst ->
    case base64Length s of
      Left msg -> MM.throwRejected $ formatBlock
        [ loc <> ": default" <> pathAt path <> " is not a base64 string: " <> pretty msg
        , "Expected: " <> pretty (expectedJsonShape ast)
        ]
      Right len -> case dim of
        Just (NatLitK n) | fromIntegral len /= n ->
          MM.throwRejected $
            loc <> ": default" <> pathAt path <> " decodes to " <> pretty len
              <> " bytes, expected " <> pretty n <> "."
        _ -> return ()

  -- Lists: array, with an optional fixed-length constraint. An alphabet
  -- sequence is only ever a string (WIRE-14).
  (SerialList _ _ _ dim elemAst, Aeson.Array arr) | not (alphabetElem elemAst) -> do
    case dim of
      Just (NatLitK n) | fromIntegral (V.length arr) /= n ->
        MM.throwRejected $ formatBlock
          [ loc <> ": default" <> pathAt path <> " is an array of length "
              <> pretty (V.length arr) <> ", expected length "
              <> pretty n <> "."
          , "Expected: " <> pretty (expectedJsonShape ast)
          , "Got: " <> pretty (truncateForMsg (jsonGotDisplay value))
          ]
      _ -> return ()
    CM.forM_ (indexed (V.toList arr)) $ \(j, v) ->
      validateValueAgainstAST spelled loc env (JsonIndex j : path) elemAst v

  -- Tuples: array of exactly the right length.
  (SerialTuple _ _ subs, Aeson.Array arr)
    | Just pairs <- zipExact subs (V.toList arr) ->
        CM.forM_ (indexed pairs) $ \(j, (subAst, v)) ->
          validateValueAgainstAST spelled loc env (JsonIndex j : path) subAst v
    | otherwise ->
        MM.throwRejected $ formatBlock
          [ loc <> ": default" <> pathAt path <> " is an array of length "
              <> pretty (V.length arr) <> ", expected tuple of length "
              <> pretty (length subs) <> "."
          , "Expected: " <> pretty (expectedJsonShape ast)
          , "Got: " <> pretty (truncateForMsg (jsonGotDisplay value))
          ]

  -- Records: object form. The names obey WIRE-17: a field whose type is
  -- optional may be left out, and every name is a field. All the problems
  -- are reported at once.
  (SerialObject _ _ _ _ fields, Aeson.Object obj) -> do
    let missing = [k | (k, t) <- fields
                     , not (isOptional t)
                     , not (KM.member (AesonKey.fromText (unKey k)) obj)]
        unknown = [k | k <- map (Key . AesonKey.toText) (KM.keys obj)
                     , k `notElem` map fst fields]
        plural ks = if length ks == 1 then "" else "s"
        problems =
          ["is missing required key" <> plural missing <> " " <> renderKeyList missing | not (null missing)]
            <> ["has unknown key" <> plural unknown <> " " <> renderKeyList unknown | not (null unknown)]
    case problems of
      []  -> CM.forM_ fields $ \(k, fieldAst) ->
        case KM.lookup (AesonKey.fromText (unKey k)) obj of
          Just fv -> validateValueAgainstAST spelled loc env
                       (JsonKey (unKey k) : path) fieldAst fv
          Nothing -> return ()
      _ -> MM.throwRejected $ formatBlock
        [ loc <> ": default" <> pathAt path <> " "
            <> pretty (MT.intercalate " and " problems) <> "."
        , "Expected: " <> pretty (expectedJsonShape ast)
        , "Got " <> pretty (jsonKind value) <> ": "
            <> pretty (truncateForMsg (jsonGotDisplay value))
        ]

  -- Recursive back-reference: look up the binding, recurse.
  (SerialRef r (FV v _) _, _) -> backRef r v

  -- SerialUnknown: opaque type, cannot validate; allow anything.
  (SerialUnknown _, _) -> return ()

  -- Anything else is a type mismatch.
  _ -> typeMismatch loc path ast value
  where
    isOptional (SerialOptional _ _) = True
    isOptional _ = False

    env = case (serialBinder ast, env0) of
      (Just r, RecEnv m) -> RecEnv (Map.insert r (ast, env0) m)
      (Nothing, _) -> env0

    backRef r v = case env of
      RecEnv m | Just (bound, outer) <- Map.lookup r m ->
        validateValueAgainstAST spelled loc outer path bound value
      _ -> MM.throwCompilerBug $
        loc <> ": unbound back-reference `" <> pretty (unTVar v)
          <> "` reached default-value validator" <> pathAt path

-- | Mismatch reporter. Describes the offending JSON value's kind
-- (Object / Array / String / Number / Bool / Null) AND the full
-- expected JSON shape derived from the SerialAST so the diagnostic
-- carries the same information whether the user wrote a primitive,
-- a string, a list, or a nested record. Laid out in three blocks
-- separated by blank lines so the terminal-wrap doesn't smear them.
typeMismatch :: MDoc -> JsonPath -> SerialAST -> Aeson.Value -> MorlocMonad ()
typeMismatch loc path expectedAst value =
  MM.throwRejected $ formatBlock
    [ loc <> ": default" <> pathAt path <> " has the wrong shape."
    , "Expected: " <> pretty (expectedJsonShape expectedAst)
    , "Got " <> pretty (jsonKind value) <> ": "
        <> pretty (truncateForMsg (jsonGotDisplay value))
    ]

-- | Render the "at <path>" suffix for diagnostics. The root path is
-- the empty MDoc ('rootPath'); descents prepend their own delimiter
-- (`.` for record fields, `[i]` for list / tuple elements), so the
-- suffix only appears once we've actually walked into a field or
-- element.
pathAt :: JsonPath -> MDoc
pathAt [] = ""
pathAt p = " at " <> mconcat (map step (reverse p))
  where
    step (JsonIndex j) = "[" <> pretty j <> "]"
    step (JsonKey k) = "." <> pretty k

-- | The empty root JSON path. Centralised so the "no descent yet"
-- sentinel is constructed in one place rather than as a stringly
-- literal scattered across call sites.
rootPath :: JsonPath
rootPath = []

integerAst :: SerialAST -> Bool
integerAst a = case a of
  SerialPrim _ p -> primIsInteger p
  _ -> False

-- | Lay out a validator diagnostic as one summary line followed by
-- blank-separated detail blocks. Keeps Expected / Got on their own
-- lines so terminal wrap doesn't muddle them.
formatBlock :: [MDoc] -> MDoc
formatBlock = concatWith (\a b -> a <> hardline <> hardline <> b)

-- | Render a list of record keys in JSON-array shape, e.g.
-- @["alpha", "beta"]@. Used in the missing-keys diagnostic to mirror
-- the JSON formality.
renderKeyList :: [Key] -> Text
renderKeyList ks = "[" <> MT.intercalate ", " ["\"" <> unKey k <> "\"" | k <- ks] <> "]"

-- | "Got" display for an Aeson value. For 'Aeson.String' we want the
-- raw string content -- showing the JSON-encoded form would add an
-- extra layer of quotes and backslash escapes that the user did NOT
-- write and that obscures the actual value. For non-strings the
-- canonical JSON encoding is the right thing.
jsonGotDisplay :: Aeson.Value -> Text
jsonGotDisplay (Aeson.String s) = s
jsonGotDisplay v                = jsonSnippet v

-- | Compact human-readable name for a JSON value's kind. Goes into
-- the mismatch diagnostic so the user can immediately tell what they
-- wrote at the top level (e.g. a JSON String containing JSON object
-- text vs. a real JSON object).
jsonKind :: Aeson.Value -> Text
jsonKind (Aeson.Null)     = "null"
jsonKind (Aeson.Bool _)   = "JSON Bool"
jsonKind (Aeson.Number _) = "JSON Number"
jsonKind (Aeson.String _) = "JSON String"
jsonKind (Aeson.Array _)  = "JSON Array"
jsonKind (Aeson.Object _) = "JSON Object"

-- | Render a SerialAST as the expected JSON shape, in a JSON-Schema-ish
-- syntax that names every field and element type. Primitives use their
-- bare morloc type names (no range annotations) -- the range info is
-- only relevant when the JSON value IS a number and its value falls
-- out of bounds, which is reported separately by 'rangeMismatch' using
-- 'expectedRange'.
expectedJsonShape :: SerialAST -> Text
expectedJsonShape = go
  where
    go (SerialPack _ (_, s))         = go s
    go (SerialNull _)                = "null"
    go (SerialPrim _ p)              = unTVar (MBT.primTVar p)
    -- Name the legal set: for a closed constructor list the whole
    -- vocabulary fits in the message, which is the point of carrying
    -- the names rather than the ordinals.
    go (SerialEnum _ _ (EnumTags ns)) = "one of " <> MT.intercalate ", " ns
    go (SerialEnum _ _ (EnumSymbols ss)) = "one symbol of " <> symbolSet ss
    go (SerialList _ _ _ _ (SerialEnum _ _ (EnumSymbols ss))) = "a string of the symbols " <> symbolSet ss
    go (SerialVariant _ _ _ _ as)      = "one of " <> MT.intercalate ", " (map fst as)
    go (SerialIFile _ _)             = "IFile path (Str)"
    go (SerialOStream _ _)           = "OStream path (Str)"
    go (SerialIStream _ _)           = "IStream path (Str)"
    go (SerialClosure _ _)           = "function value"
    go (SerialOptional _ s)          = go s <> " | null"
    go (SerialList _ _ _ Nothing s)    = "[" <> go s <> "]"
    go (SerialList _ _ _ (Just (NatLitK n)) s) =
      "[" <> go s <> "] of length " <> MT.pack (show n)
    go (SerialList _ _ _ _ s)          = "[" <> go s <> "]"
    go (SerialTuple _ _ ss)          =
      "(" <> MT.intercalate ", " (map go ss) <> ")"
    go (SerialObject _ _ _ _ fields) =
      "{ " <> MT.intercalate ", " [unKey k <> ": " <> go v | (k, v) <- fields] <> " }"
    go (SerialRef _ (FV (TV name) _) _) = name <> " (recursive)"
    go (SerialUnknown _)             = "Unknown"

-- | Numeric range description, used ONLY by 'rangeMismatch' to spell
-- the legal bounds when the user's number falls outside the type's
-- range. Only invoked from the integer arms of 'checkInteger', so
-- non-numeric nodes here are a compiler bug, not a runtime case.
expectedRange :: MDoc -> SerialAST -> MorlocMonad Text
expectedRange loc (SerialPack _ (_, s)) = expectedRange loc s
expectedRange _ (SerialPrim _ PInt) = return "any integer (BigInt)"
expectedRange _ (SerialPrim _ p)
  | Just (lo, hi) <- primIntRange p =
      let name = unTVar (MBT.primTVar p)
          label = if lo < 0 then "Int" <> MT.drop 1 name else name
       in return $ label <> " in " <> MT.pack (show lo) <> " .. " <> MT.pack (show hi)
expectedRange loc ast = MM.throwCompilerBug $
  loc <> ": the range reporter was given a value that is not an integer:" <+> pretty (expectedJsonShape ast)

-- | Accept a JSON Number OR one of the three special-string forms
-- morloc uses on the wire for non-finite IEEE-754 values
-- (`"inf"` / `"-inf"` / `"nan"`).
checkRealLike :: MDoc -> JsonPath -> SerialAST -> Aeson.Value -> MorlocMonad ()
checkRealLike _   _    _   (Aeson.Number _) = return ()
checkRealLike _   _    _   (Aeson.String s)
  | s `elem` ["inf", "-inf", "nan"]         = return ()
checkRealLike loc path ast v                = typeMismatch loc path ast v

-- | Integer check with optional bounds; `Int` has none. An out-of-range
-- value is reported by 'rangeMismatch'.
checkInteger
  :: MDoc -> JsonPath -> SerialAST
  -> (Maybe Integer, Maybe Integer)  -- (lo, hi)
  -> Aeson.Value
  -> MorlocMonad ()
checkInteger loc path ast (mlo, mhi) (Aeson.Number n)
  | DS.isInteger n =
      if integerInRange (mlo, mhi) n
        then return ()
        else rangeMismatch loc path ast (Aeson.Number n)
  | otherwise = typeMismatch loc path ast (Aeson.Number n)
checkInteger loc path ast _ v = typeMismatch loc path ast v

-- | Range mismatch: the JSON IS a number, but its value falls outside
-- the type's allowed range. Distinguished from 'typeMismatch' so the
-- diagnostic says "out of range" rather than "wrong shape" and uses
-- 'expectedRange' (which spells the legal numeric bounds) instead of
-- 'expectedJsonShape'.
rangeMismatch :: MDoc -> JsonPath -> SerialAST -> Aeson.Value -> MorlocMonad ()
rangeMismatch loc path ast value = do
  range <- expectedRange loc ast
  MM.throwRejected $ formatBlock
    [ loc <> ": default" <> pathAt path <> " is out of range."
    , "Expected: " <> pretty range
    , "Got: " <> pretty (truncateForMsg (jsonGotDisplay value))
    ]

-- | Whether an integral number lies within the bounds. The number is
-- compared by sign and digit count first and built only when it is no
-- wider than the bound, so a literal such as @1e1000000000@ costs nothing.
integerInRange :: (Maybe Integer, Maybe Integer) -> DS.Scientific -> Bool
integerInRange (mlo, mhi) n =
  maybe True ((/= LT) . against) mlo && maybe True ((/= GT) . against) mhi
  where
    c = DS.coefficient n
    width b = length (show (abs b))
    against b
      | c == 0 = compare 0 b
      | c > 0 && b <= 0 = GT
      | c < 0 && b >= 0 = LT
      | toInteger (width c) + toInteger (DS.base10Exponent n) > toInteger (width b) + 1 = if c > 0 then GT else LT
      | otherwise = compare (truncate n :: Integer) b

-- | Truncating display of a Text value (default text or JSON snippet)
-- for inclusion in error messages. Keeps diagnostics readable when the
-- user pastes a multi-KB JSON literal.
truncateForMsg :: Text -> Text
truncateForMsg t
  | MT.length t <= 80 = t
  | otherwise = MT.take 77 t <> "..."

-- | Render a JSON Value as a single-line snippet for error messages.
jsonSnippet :: Aeson.Value -> Text
jsonSnippet = TE.decodeUtf8 . BSL.toStrict . Aeson.encode

-- | The "type:" slot for a CLI arg. Holds a type and nothing else:
-- the same string is read by `--help`, by `--json-help`, and by any
-- consumer of the manifest, so a human-readable gloss here would have
-- to be parsed back out. How argv is interpreted -- verbatim string,
-- path to read, packed bytes -- is the `format:` slot's job; see
-- 'renderFormatHint'.
typeDescStr :: Type -> Text
typeDescStr = renderCliType

-- | Render a type for a CLI caller: rewrite the parts that 'pretty'
-- shows as internal placeholders, then let 'pretty' do the rendering so
-- the list and tuple sugar (@[a]@, @(a, b)@) is preserved.
renderCliType :: Type -> Text
renderCliType = render . pretty . cliDisplayType

-- | The rewrite behind 'renderCliType'. Two cases differ from the
-- source-level type:
--
--   * A @Table@'s column schema lowers to an anonymous record named
--     @Rec@ (see 'typeOf' for @RecExtendU@), which 'pretty' prints as
--     the bare constructor name. @Table _ (Rec)@ names nothing a caller
--     can act on, so the row is spelled out:
--     @Table {name = Str, count = Int}@. A user record actually named
--     @Rec@ would be rewritten too; that name already collides with the
--     compiler's anonymous row.
--
--   * Placeholders of a non-Type kind ('VoidT') are erased and carry no
--     runtime content. They print as @_@ and
--     are dropped from an application's arguments; a literal dimension
--     (@Vector 4 Int@) is real information and is kept.
--
-- The spelled-out row is carried as a 'VarT' holding already-rendered
-- text. That is a display device: the rewritten type is handed straight
-- to 'pretty' and never escapes this function.
cliDisplayType :: Type -> Type
cliDisplayType t0 = case t0 of
  NamT NamRecord v [] fields | v == anonRecordVar ->
    VarT (TV ("{" <> MT.intercalate ", "
                     [unKey k <> " = " <> renderCliType ft | (k, ft) <- fields]
                 <> "}"))
  AppT f ts -> case filter (not . isPhantomSlot) (map (fmap cliDisplayType) ts) of
    []  -> cliDisplayType f
    ts' -> AppT (cliDisplayType f) ts'
  NamT o v ps fields ->
    NamT o v (map (fmap cliDisplayType) ps) [(k, cliDisplayType ft) | (k, ft) <- fields]
  FunT ts t -> FunT (map cliDisplayType ts) (cliDisplayType t)
  EffectT es t -> EffectT es (cliDisplayType t)
  OptionalT t -> OptionalT (cliDisplayType t)
  _ -> t0
  where
    isPhantomSlot (KiA (VoidT _)) = True
    isPhantomSlot _ = False

-- | Strip outer wrappers that don't change a type's "name kind" identity
-- (Optional and Effect wrappers are transparent for record/object/table
-- classification). Used by 'surfaceNamKind'.
stripSurface :: Type -> Type
stripSurface (OptionalT t) = stripSurface t
stripSurface (EffectT _ t) = stripSurface t
stripSurface t             = t

-- | Peel only the 'EffectT' wrappers, leaving any 'OptionalT' visible.
-- Used by the bare-Null lowering to detect when a 'NullS' literal sits in
-- an optional position (and therefore needs the wider OptNullX layout).
stripEffect :: Type -> Type
stripEffect (EffectT _ t) = stripEffect t
stripEffect t             = t

-- | Validate a bracket bound's type for the pure-runtime path. NullS
-- bounds and integer-typed bounds pass; anything else raises a sourced
-- codegen error citing the inferred type and the bound's role
-- (start / stop / step / index).
validateBracketBound :: Text -> AnnoS (Indexed Type) One () -> MorlocMonad ()
validateBracketBound role (AnnoS (Idx i t) _ _) = do
  Infer.requireDetermined i t
  gscope <- MM.getGeneralScope
  let integral u = case u of
        OptionalU x -> integral x
        EffectU _ x -> integral x
        _ -> isIntegralPureBound (typeOf u) || case TE.reduceType gscope u of
          Just u' | u' /= u -> integral u'
          _ -> False
  if integral (type2typeu t)
    then return ()
    else MM.throwSourcedError i $
      "Bracket" <+> pretty role <+> "bound must be an integer wire type"
      <+> "in pure morloc (one of Int, UInt, I8/16/32/64, U8/16/32/64);"
      <+> "got" <+> pretty t

-- | True if the receiver expression has an IFile-headed type. Used to
-- route bracket and struct patterns through the IFile runtime walker
-- rather than the generic Array/Tuple dispatch.
recvIsIFile :: AnnoS (Indexed Type) One () -> Bool
recvIsIFile (AnnoS (Idx _ t) _ _) = MBT.isIFileHead t

-- | Manifold index of an AnnoS subtree (used to anchor sourced errors
-- on the closest source span).
annoIdx :: AnnoS (Indexed Type) One () -> Int
annoIdx (AnnoS (Idx i _) _ _) = i

-- | True if 't' is an integer wire type, possibly wrapped in a single
-- 'OptionalT' (the @(Null :: ?Int64)@ shape from the desugar's empty
-- bound annotation) and/or 'EffectT' layers.
isIntegralPureBound :: Type -> Bool
isIntegralPureBound t = case peel t of
  VarT (TV n) -> n `elem`
    [ "Int"
    , "I8", "I16", "I32", "I64"
    , "UInt", "U8", "U16", "U32", "U64"
    ]
  _ -> False
  where
    peel (OptionalT inner) = peel inner
    peel (EffectT _ inner) = peel inner
    peel inner             = inner

-- | If a type's surface form is a named type, return its 'NamType' tag.
-- Otherwise Nothing. Single source of the @kind@ constraint.
surfaceNamKind :: Type -> Maybe NamType
surfaceNamKind t = case stripSurface t of
  NamT o _ _ _ -> Just o
  _            -> Nothing

-- | Lowercase label for a 'NamType' constructor, used as the value of
-- the @kind@ constraint in the manifest.
namTagLabel :: NamType -> Text
namTagLabel NamRecord = "record"
namTagLabel NamObject = "object"
namTagLabel NamTable  = "table"

-- | The types a command's help actually shows.
--
-- The glossary defines the names a reader meets, so it is built from what is
-- rendered rather than from the whole signature. An option group is the case
-- where those differ: the record is destructured into individual options, so
-- its own name appears nowhere and defining it only raises a question the help
-- never asked. Its field types do appear, beside each option, so those are
-- what it contributes.
cmdSignatureTypes :: Maybe Type -> CmdDocSet -> [Type]
cmdSignatureTypes mStream doc =
  concatMap argTypes (cmdDocArgs doc)
    -- A streaming command returns @()@ and its data leaves through a sink, so
    -- the help shows the batch. Collect from what is shown.
    <> [fromMaybe (fst (cmdDocRet doc)) mStream]
  where
    argTypes (CmdArgPos r) = [argPosDocType r]
    argTypes (CmdArgOpt r) = [argOptDocType r]
    argTypes (CmdArgFlag _) = [VarT MBT.bool]
    -- A group is destructured into individual options, so the record's own
    -- name is printed only when it also carries an aggregate option to accept
    -- the whole thing. Its field types are printed either way, beside each
    -- option.
    argTypes (CmdArgGrp r) =
      [recDocType r | isJust (recDocOpt r)]
        <> case recDocType r of
             NamT _ _ _ fields -> map snd fields
             _ -> []
    -- An unrolled `data` prints its type beside every arm, and each arm's
    -- field types beside its values.
    argTypes (CmdArgAlt r) = altDocType r : concatMap altArmFields (altDocArms r)

-- | Constructors this command hands to a pack function, taken from the
-- serialization it will actually run. A name can appear in a signature and
-- still never reach a packer -- unit is the common case, since it
-- serializes as null -- so the signature alone cannot decide which
-- packable definitions the help should publish.
packedConstructors :: [SerialAST] -> Set.Set Text
packedConstructors = Set.fromList . concatMap go
  where
    -- The general name, not the concrete one: a packable definition is
    -- keyed by the morloc constructor, while an FVar prints as whatever
    -- the implementation language calls it.
    generalName (FV gv _) = render (pretty gv)

    go s = case s of
      SerialPack v (_, x) -> generalName v : go x
      _ -> concatMap go (serialChildren s)

-- | What the glossary says about a `data` type: its type parameters, its
-- own description and, per constructor in declaration order, the
-- constructor's name, its field types as the help renders them, and its
-- description.
data DataTypeDoc = DataTypeDoc [Text] [Text] [(Text, [Type], [Text])]

-- | What the glossary says about a record or object: its kind, its type
-- parameters, and its fields as declared, laid out in those parameters
-- with transparent aliases resolved to what they name.
data RecordTypeDoc = RecordTypeDoc NamType [Text] [(Key, Type)]

-- | Every record and object declared anywhere in the program, keyed by
-- the name its values print under: the constructor, which for
-- @record Foo = Bar {..}@ is @Bar@. A name declared more than once is
-- left out, as every other reader of the scope leaves it unresolved.
collectRecordTypes :: MorlocMonad (Map.Map Text RecordTypeDoc)
collectRecordTypes = do
  scope <- MM.gets stateGeneralTypedefs
  fmap (Map.fromList . catMaybes) . CM.forM (Map.elems scope) $ \entries ->
    case entries of
      [(vs, body@(NamU _ _ _ _), _, _, TypedefNewtype)] -> do
        resolved <- Docstrings.resolveNestedTypes (typeOf body)
        return $ case resolved of
          NamT o con _ fields ->
            Just (render (pretty con), RecordTypeDoc o [unTVar p | Left (p, _) <- vs] fields)
          _ -> Nothing
      _ -> return Nothing

-- | Every `data` type declared anywhere in the program, keyed by name.
collectDataTypes :: MorlocMonad (Map.Map Text DataTypeDoc)
collectDataTypes = do
  scope <- MM.gets stateGeneralTypedefs
  fmap Map.fromList . sequence $
    [ do
        ctors <- CM.forM (zipSame table (map snd ctorDocs)) $
          \((name, fieldTs), vars) -> do
            fts <- mapM (Docstrings.resolveNestedTypes . typeOf) fieldTs
            return (name, fts, docLines vars)
        return (unTVar v, DataTypeDoc params (docLines typeDoc) ctors)
    | (v, entries) <- Map.toList scope
    , (vs, body, ArgDocData typeDoc ctorDocs, _, TypedefEnum) <- entries
    , Just table <- [dataBodyCtors body]
    , let params = [unTVar p | Left (p, _) <- vs]
    ]

-- | The glossary for one command: every named type its signature mentions,
-- defined once and generically.
--
-- A record is stated from its declaration and a @data@ from its constructor
-- table. A type whose wire form comes from a @Packable@ instance has no
-- structure in the signature at all -- the name is opaque there -- so its
-- definition is taken from the instance, which states the wire form
-- generically in the constructor's own parameters. Only an anonymous row,
-- which has no declaration, is read off the signature itself.
namedTypesJson :: Set.Set Text -> [Serial.PackerInstance] -> Map.Map Text RecordTypeDoc -> Map.Map Text DataTypeDoc -> [Type] -> Text
namedTypesJson packedHeads instances recordTypes dataTypes ts =
  jsonArr
    ( map oneNamed recordEntries
        <> dataEntries
        <> packableEntries ts
    )
  where
    -- Records in the order the help meets them: those the signature walk
    -- reaches, then those reached by name alone, through another
    -- definition's field or a constructor's field.
    recordEntries = filter (isShown . defName) (dedup (walked <> declared))

    defName (_, nm, _, _) = nm

    -- A record the signature walk reaches is stated from its declaration
    -- when it has one. The declaration carries the parameters and lays
    -- the fields out in them; the signature carries whatever the
    -- typechecker left there, which is the declaration's layout when the
    -- value passes through and one use site's instantiation when the
    -- command builds it.
    walked = dedup [fromDeclaration d | d <- concatMap collect ts]

    fromDeclaration (o, nm, fields) = case Map.lookup nm recordTypes of
      Just (RecordTypeDoc o' params fields') -> (o', nm, params, fields')
      Nothing -> (o, nm, [], fields)

    declared =
      [ (o, nm, params, fields)
      | (nm, RecordTypeDoc o params fields) <- Map.toList recordTypes
      ]

    -- A `data` type is a bare name wherever it appears, so the names the
    -- help shows are searched for it directly. Its constructors' field
    -- types may name further types, which the closure must reach.
    dataEntries =
      [ oneData nm d
      | (nm, d) <- Map.toList dataTypes
      , Set.member nm shownNames
      ]

    oneData nm (DataTypeDoc params desc ctors) =
      jsonObj
        [ ("name", jsonStr nm)
        , ("kind", jsonStr "data")
        , ("parameters", jsonArr (map jsonStr params))
        , ("desc", jsonStrArr desc)
        , ("constructors", jsonArr
            [ jsonObj
                [ ("name", jsonStr c)
                , ("fields", jsonArr (map (jsonStr . renderCliType) fts))
                , ("desc", jsonStrArr cdesc)
                ]
            | (c, fts, cdesc) <- ctors
            ])
        ]

    -- A definition earns its place by defining a name the reader actually
    -- meets. A type can appear in a signature without appearing in the help:
    -- an option group is destructured into flags, an anonymous record row is
    -- printed inline as the table's columns, and a streaming command's @()@ is
    -- replaced by its batch. Defining those raises a question the help never
    -- asked.
    isShown :: Text -> Bool
    isShown nm = Set.member nm shownNames

    -- Printing a definition prints the names in its field types, so the
    -- set the help shows has to close over itself: a record reached only
    -- through another record's field is still a name the reader meets and
    -- still needs defining. Seeded from the signature and grown until it
    -- stops changing.
    shownNames :: Set.Set Text
    shownNames = grow seed
      where
        seed = Set.fromList (concatMap (namesOf . renderCliType) ts)
        grow s0 =
          let s1 = Set.union s0 . Set.fromList $
                     [ n
                     | (_, nm, _, fields) <- walked <> declared
                     , Set.member nm s0
                     , (_, ft) <- fields
                     , n <- namesOf (renderCliType ft)
                     ]
                     <> [ n
                        | (nm, DataTypeDoc _ _ ctors) <- Map.toList dataTypes
                        , Set.member nm s0
                        , (_, fts, _) <- ctors
                        , ft <- fts
                        , n <- namesOf (renderCliType ft)
                        ]
          in if Set.size s1 == Set.size s0 then s0 else grow s1

    namesOf :: Text -> [Text]
    namesOf = MT.split (\c -> not (isNameChar c))

    isNameChar c = c == '_' || c `elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'])

    collect :: Type -> [(NamType, Text, [(Key, Type)])]
    collect = go []
      where
        -- `seen` guards a record whose field type refers back to it;
        -- the definition is emitted once and the back-reference renders
        -- as the name.
        go seen t = case t of
          NamT o v ps fields
            | render (pretty v) `elem` seen -> []
            | otherwise ->
                let nm = render (pretty v)
                    seen' = nm : seen
                in (o, nm, fields)
                     : concatMap (go seen') (tyArgs ps)
                     <> concatMap (go seen' . snd) fields
          AppT f as -> go seen f <> concatMap (go seen) (tyArgs as)
          FunT as b -> concatMap (go seen) as <> go seen b
          EffectT _ b -> go seen b
          OptionalT b -> go seen b
          _ -> []

    dedup = dedupOn defName

    oneNamed (o, nm, params, fields) =
      jsonObj
        [ ("name", jsonStr nm)
        , ("kind", jsonStr (namTagLabel o))
        , ("parameters", jsonArr (map jsonStr params))
        , ("fields", jsonArr
            [ jsonObj [("key", jsonStr (unKey k)), ("type", jsonStr (renderCliType ft))]
            | (k, ft) <- fields
            ])
        ]

    -- Every constructor named anywhere in the signature, head-first.
    headNames :: Type -> [TVar]
    headNames t = case t of
      VarT v -> [v]
      AppT f as -> headNames f <> concatMap headNames (tyArgs as)
      FunT as b -> concatMap headNames as <> headNames b
      EffectT _ b -> headNames b
      OptionalT b -> headNames b
      NamT _ _ ps fs -> concatMap headNames (tyArgs ps) <> concatMap (headNames . snd) fs
      _ -> []

    packableEntries :: [Type] -> [Text]
    packableEntries sigTs =
      let wanted = Set.fromList (concatMap headNames sigTs)
       in map onePackable . dedupOn fst $
            [ (extractKey (Serial.piHead pin), pin)
            | pin <- instances
            , Set.member (extractKey (Serial.piHead pin)) wanted
            , isShown (render (pretty (extractKey (Serial.piHead pin))))
            , Set.member
                (render (pretty (extractKey (Serial.piHead pin))))
                packedHeads
            ]

    dedupOn f = go Set.empty
      where
        go _ [] = []
        go seen (x : rest)
          | Set.member (f x) seen = go seen rest
          | otherwise = x : go (Set.insert (f x) seen) rest

    -- The instance states head and wire form over the same variables, so the
    -- parameter list is read off the head and the wire form is left generic:
    -- one entry serves every use of the constructor.
    peelU (ForallU _ t) = peelU t
    peelU t = t

    onePackable (v, pin) =
      let headBody = peelU (Serial.piHead pin)
          wireBody = peelU (Serial.piWire pin)
          params = case headBody of
            AppU _ as -> [render (pretty a) | a <- as]
            _ -> []
       in jsonObj
            [ ("name", jsonStr (render (pretty v)))
            , ("kind", jsonStr "packable")
            , ("parameters", jsonArr (map jsonStr params))
            , ("equals", jsonStr (render (pretty wireBody)))
            ]

-- | Build the JSON @constraints@ array for a surface type. Only the
-- @kind@ constraint is populated today; future constraints (min, max,
-- regex, length, ...) will append to this list.
constraintsJsonFor :: Type -> Text
constraintsJsonFor t = jsonArr $ catMaybes
  [ (\nt -> jsonObj
      [ ("type", jsonStr "kind")
      , ("value", jsonStr (namTagLabel nt))
      ]) <$> surfaceNamKind t
  ]

-- | An empty @metadata@ slot. Always emitted so consumers never have to
-- check presence.
metadataEmpty :: Text
metadataEmpty = jsonObj []

cliOptShortJson :: CliOpt -> Text
cliOptShortJson (CliOptShort c) = jsonStr (MT.singleton c)
cliOptShortJson (CliOptBoth c _) = jsonStr (MT.singleton c)
cliOptShortJson _ = jsonNull

cliOptLongJson :: CliOpt -> Text
cliOptLongJson (CliOptLong l) = jsonStr l
cliOptLongJson (CliOptBoth _ l) = jsonStr l
cliOptLongJson _ = jsonNull

-- | The reverse spelling of a boolean flag, split across two manifest
-- slots the same way the forward spelling is. A single slot could only
-- carry one of the two names, which silently dropped the short option
-- from `@false -q/--quiet` and dropped `@false -q` altogether.
flagRevJson :: Maybe CliOpt -> Text
flagRevJson Nothing = jsonNull
flagRevJson (Just (CliOptLong l)) = jsonStr l
flagRevJson (Just (CliOptBoth _ l)) = jsonStr l
flagRevJson _ = jsonNull

flagRevShortJson :: Maybe CliOpt -> Text
flagRevShortJson (Just (CliOptShort c)) = jsonStr (MT.singleton c)
flagRevShortJson (Just (CliOptBoth c _)) = jsonStr (MT.singleton c)
flagRevShortJson _ = jsonNull

-- ======================================================================
-- Expression tree serialization
-- ======================================================================

bindsJson :: [(Text, NexusExpr)] -> Text
bindsJson bs = jsonArr [jsonObj [("name", jsonStr n), ("value", exprToJson v)] | (n, v) <- bs]

-- | A chain element's lets, left out when there are none.
withBinds :: [(Text, NexusExpr)] -> [(Text, Text)] -> Text
withBinds [] fields = jsonObj fields
withBinds bs fields = jsonObj (("binds", bindsJson bs) : fields)

-- | The lets at the head of an expression, in order, and what they scope
-- over.
letRun :: AnnoS (Indexed Type) One () -> ([(EVar, AnnoS (Indexed Type) One ())], AnnoS (Indexed Type) One ())
letRun (AnnoS _ _ (LetS v e1 body)) = let (bs, rest) = letRun body in ((v, e1) : bs, rest)
letRun e = ([], e)

-- | The operands of a chain of one short-circuit operator (BASE-3), each
-- with the lets written before it: @c && rest@ is
-- @if c then rest else False@ and @c || rest@ is @if c then True else rest@.
shortChain ::
  AnnoS (Indexed Type) One () ->
  Maybe (Bool, [([(EVar, AnnoS (Indexed Type) One ())], AnnoS (Indexed Type) One ())])
shortChain e = case e of
  AnnoS _ _ (IfS c x (AnnoS _ _ (LogS False))) -> Just (True, ([], c) : operands True x)
  AnnoS _ _ (IfS c (AnnoS _ _ (LogS True)) x) -> Just (False, ([], c) : operands False x)
  _ -> Nothing
  where
    operands op x =
      let (bs, x') = letRun x
       in case shortChain x' of
            Just (op', (_, c1) : rest) | op' == op -> (bs, c1) : rest
            _ -> [([], x)]

-- | The arms of a chain of conditionals nested in else position, each with
-- the lets written before its test, and the value when no test holds.
guardArms ::
  AnnoS (Indexed Type) One () ->
  ( [([(EVar, AnnoS (Indexed Type) One ())], AnnoS (Indexed Type) One (), AnnoS (Indexed Type) One ())]
  , AnnoS (Indexed Type) One ()
  )
guardArms = go []
  where
    go bs (AnnoS _ _ (IfS c t x)) =
      let (bs', x') = letRun x
       in case x' of
            AnnoS _ _ (IfS {}) -> let (arms, final) = go bs' x' in ((bs, c, t) : arms, final)
            _ -> ([(bs, c, t)], x)
    go _ e = ([], e)

exprToJson :: NexusExpr -> Text
exprToJson (LitX lt v) =
  jsonObj
    [ ("tag", jsonStr "lit")
    , ("schema", jsonStr (litSchemaStr lt))
    , ("lit_type", jsonStr (litSchemaStr lt))
    , ("value", jsonStr v)
    ]
-- The byte is read as a U8 and carries the enum's schema, so a value saved
-- or sent records its type.
exprToJson (EnumX schema ordinal) =
  jsonObj
    [ ("tag", jsonStr "lit")
    , ("schema", jsonStr schema)
    , ("lit_type", jsonStr (litSchemaStr U8X))
    , ("value", jsonStr (MT.pack (show ordinal)))
    ]
exprToJson (StrX schema v) =
  jsonObj
    [ ("tag", jsonStr "str")
    , ("schema", jsonStr schema)
    , ("value", jsonStr v)
    ]
exprToJson (LstX schema es) =
  jsonObj
    [ ("tag", jsonStr "container")
    , ("schema", jsonStr schema)
    , ("elements", jsonArr (map exprToJson es))
    ]
exprToJson (TupX schema es) =
  jsonObj
    [ ("tag", jsonStr "container")
    , ("schema", jsonStr schema)
    , ("elements", jsonArr (map exprToJson es))
    ]
exprToJson (NamX schema entries) =
  jsonObj
    [ ("tag", jsonStr "container")
    , ("schema", jsonStr schema)
    , ("elements", jsonArr (map (exprToJson . snd) entries))
    ]
exprToJson (AppX schema func args) =
  jsonObj
    [ ("tag", jsonStr "app")
    , ("schema", jsonStr schema)
    , ("func", exprToJson func)
    , ("args", jsonArr (map exprToJson args))
    ]
exprToJson (CallX schema name args) =
  jsonObj
    [ ("tag", jsonStr "call")
    , ("schema", jsonStr schema)
    , ("name", jsonStr name)
    , ("args", jsonArr (map exprToJson args))
    ]
exprToJson (NamedX fs body) =
  jsonObj
    [ ("tag", jsonStr "named")
    , ("functions", jsonArr [jsonObj [("name", jsonStr n), ("expr", exprToJson e)] | (n, e) <- fs])
    , ("body", exprToJson body)
    ]
exprToJson (LamX vars body) =
  jsonObj
    [ ("tag", jsonStr "lambda")
    , ("vars", jsonStrArr vars)
    , ("body", exprToJson body)
    ]
exprToJson (BndX schema var) =
  jsonObj
    [ ("tag", jsonStr "bound")
    , ("schema", jsonStr schema)
    , ("var", jsonStr var)
    ]
exprToJson (TagTestX schema subjExpr tag) =
  jsonObj
    [ ("tag", jsonStr "tagtest")
    , ("schema", jsonStr schema)
    , ("subject", exprToJson subjExpr)
    , ("tag_ordinal", jsonInt (fromIntegral tag))
    ]
exprToJson (CtorMakeX schema tag fields) =
  jsonObj
    [ ("tag", jsonStr "ctormake")
    , ("schema", jsonStr schema)
    , ("tag_ordinal", jsonInt (fromIntegral tag))
    , ("fields", jsonArr (map exprToJson fields))
    ]
exprToJson (CtorFieldX schema subjExpr tag idx) =
  jsonObj
    [ ("tag", jsonStr "ctorfield")
    , ("schema", jsonStr schema)
    , ("subject", exprToJson subjExpr)
    , ("tag_ordinal", jsonInt (fromIntegral tag))
    , ("field_index", jsonInt (fromIntegral idx))
    ]
exprToJson (ListLenTestX schema subjExpr n) =
  jsonObj
    [ ("tag", jsonStr "listlentest")
    , ("schema", jsonStr schema)
    , ("subject", exprToJson subjExpr)
    , ("length", jsonInt (fromIntegral n))
    ]
exprToJson (MapX schema funcExpr listExpr) =
  jsonObj
    [ ("tag", jsonStr "map")
    , ("schema", jsonStr schema)
    , ("func", exprToJson funcExpr)
    , ("list", exprToJson listExpr)
    ]
exprToJson (ShowX schema child) =
  jsonObj
    [ ("tag", jsonStr "show")
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (ReadX schema child) =
  jsonObj
    [ ("tag", jsonStr "read")
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (ConvertX tag schema child) =
  jsonObj
    [ ("tag", jsonStr tag)
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (CompareX tag schema child) =
  jsonObj
    [ ("tag", jsonStr tag)
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (HashX schema child) =
  jsonObj
    [ ("tag", jsonStr "hash")
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (SaveX fmt schema level value path) =
  jsonObj
    [ ("tag", jsonStr "save")
    , ("format", jsonStr (saveFormatName fmt))
    , ("schema", jsonStr schema)
    , ("level", exprToJson level)
    , ("value", exprToJson value)
    , ("path", exprToJson path)
    ]
exprToJson (LoadX schema child) =
  jsonObj
    [ ("tag", jsonStr "load")
    , ("schema", jsonStr schema)
    , ("child", exprToJson child)
    ]
exprToJson (OpenX schema kind path) =
  jsonObj
    [ ("tag", jsonStr "open")
    , ("schema", jsonStr schema)
    , ("kind", jsonInt (fromIntegral kind))
    , ("path", exprToJson path)
    ]
exprToJson (CloseX handle) =
  jsonObj
    [ ("tag", jsonStr "close")
    , ("handle", exprToJson handle)
    ]
exprToJson (FSchemaX schema path) =
  jsonObj
    [ ("tag", jsonStr "fschema")
    , ("schema", jsonStr schema)
    , ("path", exprToJson path)
    ]
exprToJson (FLengthX schema handle) =
  jsonObj
    [ ("tag", jsonStr "flen")
    , ("schema", jsonStr schema)
    , ("handle", exprToJson handle)
    ]
exprToJson (IFileWalkX schema handle path runtimeArgs) =
  jsonObj
    [ ("tag", jsonStr "ifile_walk")
    , ("schema", jsonStr schema)
    , ("handle", exprToJson handle)
    , ("path", jsonStr path)
    , ("args", jsonArr (map exprToJson runtimeArgs))
    ]
exprToJson (NextX schema handle) =
  jsonObj
    [ ("tag", jsonStr "next")
    , ("schema", jsonStr schema)
    , ("handle", exprToJson handle)
    ]
exprToJson (StreamLayoutX schema handle) =
  jsonObj
    [ ("tag", jsonStr "streamlayout")
    , ("schema", jsonStr schema)
    , ("handle", exprToJson handle)
    ]
exprToJson (StreamX schema handle) =
  jsonObj
    [ ("tag", jsonStr "stream")
    , ("schema", jsonStr schema)
    , ("handle", exprToJson handle)
    ]
exprToJson (OpenOStreamX schema path) =
  jsonObj
    [ ("tag", jsonStr "open_ostream")
    , ("schema", jsonStr schema)
    , ("path", exprToJson path)
    ]
exprToJson (WriteX schema level value handle) =
  jsonObj
    [ ("tag", jsonStr "write")
    , ("schema", jsonStr schema)
    , ("level", exprToJson level)
    , ("value", exprToJson value)
    , ("handle", exprToJson handle)
    ]
exprToJson (AppendX schema path) =
  jsonObj
    [ ("tag", jsonStr "append")
    , ("schema", jsonStr schema)
    , ("path", exprToJson path)
    ]
exprToJson (ConcatX paths dest) =
  jsonObj
    [ ("tag", jsonStr "concat")
    , ("paths", exprToJson paths)
    , ("dest", exprToJson dest)
    ]
exprToJson (FlushX handle) =
  jsonObj
    [ ("tag", jsonStr "flush")
    , ("handle", exprToJson handle)
    ]
exprToJson (StdinX schema) =
  jsonObj
    [ ("tag", jsonStr "stdin")
    , ("schema", jsonStr schema)
    ]
exprToJson (StdoutX schema) =
  jsonObj
    [ ("tag", jsonStr "stdout")
    , ("schema", jsonStr schema)
    ]
exprToJson (StderrX schema) =
  jsonObj
    [ ("tag", jsonStr "stderr")
    , ("schema", jsonStr schema)
    ]
exprToJson (ThrowX msg) =
  jsonObj
    [ ("tag", jsonStr "throw")
    , ("msg", exprToJson msg)
    ]
exprToJson (TryX schema body) =
  jsonObj
    [ ("tag", jsonStr "try")
    , ("schema", jsonStr schema)
    , ("body", exprToJson body)
    ]
exprToJson (CondX schema arms elseX) =
  jsonObj
    [ ("tag", jsonStr "cond")
    , ("schema", jsonStr schema)
    , ("cases", jsonArr [withBinds bs [("cond", exprToJson c), ("then", exprToJson t)] | (bs, c, t) <- arms])
    , ("else", exprToJson elseX)
    ]
exprToJson (ChainX schema isAnd args) =
  jsonObj
    [ ("tag", jsonStr "chain")
    , ("schema", jsonStr schema)
    , ("and", jsonBool isAnd)
    , ("args", jsonArr [withBinds bs [("arg", exprToJson a)] | (bs, a) <- args])
    ]
exprToJson (LetsX schema binds body) =
  jsonObj
    [ ("tag", jsonStr "lets")
    , ("schema", jsonStr schema)
    , ("binds", bindsJson binds)
    , ("body", exprToJson body)
    ]
exprToJson (IfX schema cond thenX elseX) =
  jsonObj
    [ ("tag", jsonStr "if")
    , ("schema", jsonStr schema)
    , ("cond", exprToJson cond)
    , ("then", exprToJson thenX)
    , ("else", exprToJson elseX)
    ]
exprToJson (OptX schema child) =
  jsonObj
    [ ("tag", jsonStr "container")
    , ("schema", jsonStr schema)
    , ("elements", jsonArr [exprToJson child])
    ]
exprToJson (OptNullX schema) =
  jsonObj
    [ ("tag", jsonStr "container")
    , ("schema", jsonStr schema)
    , ("elements", jsonArr [])
    ]
exprToJson (PatX schema (PatternText p ps)) =
  jsonObj
    [ ("tag", jsonStr "interpolation")
    , ("schema", jsonStr schema)
    , ("strings", jsonStrArr (p : ps))
    ]
exprToJson (PatX schema (PatternStruct sel)) =
  jsonObj
    [ ("tag", jsonStr "pattern")
    , ("schema", jsonStr schema)
    , ("pattern", selectorToJson sel)
    ]
-- Bracket patterns (index, slice). When these appear at the nexus
-- boundary (a partially-applied accessor exposed as a top-level value),
-- emit a pattern record the nexus interprets opaquely. The nexus does
-- not execute the bracket operation itself; the call always dispatches
-- to a pool manifold that contains the resolved bracket call.
exprToJson (PatX schema PatternBracketIndex) =
  jsonObj
    [ ("tag", jsonStr "pattern")
    , ("schema", jsonStr schema)
    , ("pattern", jsonObj [("type", jsonStr "bracket_index")])
    ]
exprToJson (PatX schema PatternBracketSlice) =
  jsonObj
    [ ("tag", jsonStr "pattern")
    , ("schema", jsonStr schema)
    , ("pattern", jsonObj [("type", jsonStr "bracket_slice")])
    ]

selectorToJson :: Selector -> Text
selectorToJson SelectorEnd = jsonObj [("type", jsonStr "end")]
selectorToJson (SelectorIdx t ts) =
  jsonObj
    [ ("type", jsonStr "idx")
    , ("selectors", jsonArr [idxSel i s | (i, s) <- t : ts])
    ]
  where
    idxSel i sub =
      jsonObj
        [ ("index", jsonInt i)
        , ("sub", selectorToJson sub)
        ]
selectorToJson (SelectorKey t ts) =
  jsonObj
    [ ("type", jsonStr "key")
    , ("selectors", jsonArr [keySel k s | (k, s) <- t : ts])
    ]
  where
    keySel k sub =
      jsonObj
        [ ("key", jsonStr k)
        , ("sub", selectorToJson sub)
        ]
-- Bracket steps inside a Selector chain: emitted as their own JSON
-- nodes. The runtime's apply_getter walks into them, consumes one
-- bracket runtime arg (index for bracket_index; three for
-- bracket_slice), and continues with the bracket result.
--
-- 'bracket_index' carries a "sub" selector that runs on the indexed
-- element. 'bracket_slice' is terminal (slice returns a list; any
-- per-element walk is morloc's IntrMap territory, not a single
-- selector walk).
selectorToJson (SelectorBracketIndex sub) =
  jsonObj
    [ ("type", jsonStr "bracket_index")
    , ("sub", selectorToJson sub)
    ]
selectorToJson SelectorBracketSlice =
  jsonObj
    [ ("type", jsonStr "bracket_slice")
    ]

litSchemaStr :: LitType -> Text
litSchemaStr F32X = "f4"
litSchemaStr F64X = "f8"
litSchemaStr I8X = "i1"
litSchemaStr I16X = "i2"
litSchemaStr I32X = "i4"
litSchemaStr I64X = "i8"
litSchemaStr U8X = "u1"
litSchemaStr U16X = "u2"
litSchemaStr U32X = "u4"
litSchemaStr U64X = "u8"
litSchemaStr BoolX = "b"
litSchemaStr NullX = "z"
litSchemaStr IntX = "j"

-- ======================================================================
-- Manifest builder
-- ======================================================================

-- | Bag of inputs to 'buildManifest'. New top-level manifest fields
-- get a record field here and a corresponding emission in the JSON
-- object below; the call site changes once and the function arity
-- stays at one.
data ManifestInputs = ManifestInputs
  { miConfig              :: !Config
  , miProgramName         :: !String
  , miBuildTime           :: !Int
  , miDaemonSets          :: ![(Lang, LR.LangRegistryEntry)]
  , miFData               :: ![FData]
  , miArgArms             :: !(Map.Map Text [[(Text, [Text])]])
    -- ^ Each command's arm field schemas per argument, by term name
  , miGasts               :: ![GastData]
  , miLangToPool          :: !(Lang -> Int)
  , miIndexToGroup        :: !(Map.Map Int Text)
  , miGroupDescs          :: !(Map.Map Text [Text])
  , miModuleDoc           :: ![Text]
  , miModuleEpilogues     :: ![[Text]]
  , miUnsafeSkipNullCheck :: !Bool
  , miUnsafeSkipUtf8Check :: !Bool
  , miInlineSize          :: !(Maybe Int64)
  , miNoShm               :: !Bool
  , miTmpdir              :: !(Maybe Path)
  , miEnvPrefix           :: !(Maybe FilePath)
  , miSourceHashes        :: !(Map.Map Lang [(FilePath, Word64)])
    -- ^ Per pool language that loads its sources at run time, each sourced
    -- file's absolute path and content hash (SRC-8).
  , miRebuild             :: !(Maybe RebuildRecipe)
    -- ^ How to repeat an installed program's build
  , miWorkspace           :: !(Maybe Path)
    -- ^ The workspace file the build read (PKG-20)
  , miTrees               :: ![(Text, Path)]
    -- ^ Each package the build read from its working tree, and the tree
  , miBuildParams         :: !Text
    -- ^ Fingerprint of the resolved build parameters (@-X lang:key=value@),
    -- recorded so a built program carries a record of how it was compiled.
    -- Empty when no build parameters were given.
  , miRunLog              :: !(Maybe RenderedRunLog)
  , miPackerInstances     :: ![Serial.PackerInstance]
    -- ^ Every @Packable@ instance in the program. A type whose wire form comes
    -- from an instance is opaque in a signature, so its glossary entry is taken
    -- from here rather than from the type itself.
  , miRecordTypes         :: !(Map.Map Text RecordTypeDoc)
    -- ^ Every record and object in the program, by name: its parameters and
    -- its fields as declared. The glossary states a record from here so one
    -- entry serves every instantiation a command uses.
  , miDataTypes           :: !(Map.Map Text DataTypeDoc)
    -- ^ Every `data` type in the program, by name: its constructors with
    -- their field types and the prose written above each. A `data` is a
    -- bare name in a signature, so its glossary entry comes from here.
  , miCapabilities        :: ![Text]
  , miTermDocs            :: !(Map.Map EVar [Text])
    -- ^ Term-level docstrings by term name. Used to look up the
    -- description shown against a `--' @with` flag in `--help`
    -- (the referenced term's own docstring becomes the flag's help
    -- text).
  , miReplayPlans         :: !(Map.Map EVar ReplayPlan)
  , miParseSlots          :: !(Map.Map EVar [Int])
    -- ^ Each terminal action's replay entry, by name: its kind, or why it
    -- has none.
  , miStreamElems         :: !(Map.Map EVar (Text, Text, Maybe Text))
  , miReturnWriters       :: !(Map.Map EVar Text)
    -- ^ Each command's return writer schema (WIRE-13), when an `@encoding`
    -- reaches its value; a stream's is the third member of its entry.
  , miStreamTypes         :: !(Map.Map EVar Type)
    -- ^ The batch a streaming command writes. Its help shows this in place of
    -- the @()@ the function returns, so the glossary is built from it too.
    -- ^ For each @collect command, keyed by term name: the batch type
    -- it writes to standard output, rendered as a caller reads it, and
    -- that type's general wire schema. A streaming command returns
    -- @()@, so this is the only record of what a caller receives.
  }

-- | The writer schema of a value a command writes (WIRE-13), when an
-- `@encoding` reaches it; an `@encoding` on what is not a byte list is
-- refused here.
-- | The writer schema of a value at index i. A misplaced `@encoding` on what
-- a command writes is reported at the index and as the text `site` gives.
writerSchemaFor :: Int -> (Int, MDoc) -> Serial.WriterMark -> SerialAST -> MorlocMonad (Maybe Text)
writerSchemaFor i (si, site) mark ast = do
  fields <- fmap Map.fromList . CM.forM (Serial.recordNames ast) $ \v ->
    (,) v . Set.fromList . map fst <$> Docstrings.fieldEncodings i v
  case Serial.writerSchemaText mark fields ast of
    Right w -> return w
    Left (Serial.WriterNotBytes Nothing)
      | mark == Serial.MarkElements -> MM.throwSourcedError si $
          "`@encoding base64` is on" <+> site <> ", a stream whose elements are not byte lists;"
            <+> "a stream is written in batches, so only its elements can be base64"
      | otherwise -> MM.throwSourcedError si $
          "`@encoding base64` is on" <+> site <> ", whose value is not a byte list;"
            <+> "it applies to `[U8]` and `Vector n U8`, or to an optional of one"
    Left (Serial.WriterNotBytes (Just (v, Key k))) -> MM.throwSourcedError i $
      "`@encoding base64` is on field" <+> squotes (pretty k) <+> "of record"
        <+> squotes (pretty v) <> ", which is not a byte list;"
        <+> "it applies to `[U8]` and `Vector n U8`, or to an optional of one"
    Left (Serial.WriterFault (WireTooDeep d)) -> MM.throwSourcedError i $
      "With the hints `@encoding` adds, this type's schema nests" <+> pretty d
        <+> "levels deep; the runtime reads at most" <+> pretty maxSchemaDepth
    Left (Serial.WriterFault (WireBug why)) -> MM.throwCompilerBugAt i (pretty why)

-- | The packages a build read from their working trees (PKG-19).
usedWorkingTrees :: MorlocMonad [(Text, WorkingTree)]
usedWorkingTrees = do
  ws <- MM.gets stateWorkingSet
  used <- MM.gets (Set.fromList . Map.elems . stateModulePackages)
  return [(k, t) | (k, t) <- Map.toList ws, Set.member k used]

buildManifest :: ManifestInputs -> Text
buildManifest ManifestInputs{..} =
  jsonObj
    [ ("name", jsonStr (MT.pack miProgramName))
    , ("build", buildJson)
    , ("pools", jsonArr (map poolJson miDaemonSets))
    , ("commands", jsonArr (map remoteCmdJson miFData ++ map pureCmdJson miGasts))
    , ("groups", jsonArr (map groupJson (Map.toList miGroupDescs)))
    , ("desc", jsonStrArr miModuleDoc)
    , ("epilogues", jsonArr (map jsonStrArr miModuleEpilogues))
    , ("unsafe_skip_null_check", jsonBool miUnsafeSkipNullCheck)
    , ("unsafe_skip_utf8_check", jsonBool miUnsafeSkipUtf8Check)
    , ("inline_size", maybe jsonNull jsonInt64 miInlineSize)
    , ("no_shm", jsonBool miNoShm)
    , ("tmpdir", maybe jsonNull (jsonStr . MT.pack) miTmpdir)
    , ("run_log", runLogJson miRunLog)
    , ("capabilities", jsonStrArr miCapabilities)
    , ("metadata", metadataEmpty)
    ]
  where
    -- Compiler-sourced build metadata. Distinct from the top-level
    -- user-sourced @metadata@ slot. Future additions (hash, host, user,
    -- system, source_hash, ...) go directly in this object.
    buildJson :: Text
    buildJson =
      jsonObj
        [ ("path", jsonStr ".")
        , ("time", jsonInt miBuildTime)
        , ("morloc_version", jsonStr (MT.pack Morloc.Version.versionStr))
        , ("build_params", jsonStr miBuildParams)
        , ("rebuild", maybe "null" rebuildJson miRebuild)
        , ("env_prefix", maybe jsonNull (jsonStr . MT.pack) miEnvPrefix)
        , ("workspace", maybe jsonNull (jsonStr . MT.pack) miWorkspace)
        , ("trees", jsonArr [jsonObj [("package", jsonStr k), ("path", jsonStr (MT.pack p))] | (k, p) <- miTrees])
        ]

    rebuildJson :: RebuildRecipe -> Text
    rebuildJson r =
      jsonObj
        [ ("cwd", jsonStr (MT.pack (rebuildCwd r)))
        , ("args", jsonStrArr (map MT.pack (rebuildArgs r)))
        , ("lang_params_env", maybe "null" (jsonStr . MT.pack) (rebuildLangParamsEnv r))
        ]

    poolJson :: (Lang, LR.LangRegistryEntry) -> Text
    poolJson (lang, entry) =
      jsonObj
        [ ("lang", jsonStr (ML.showLangName lang))
        , ("exec", jsonStrArr (map MT.pack (makeExecArgs lang entry)))
        , ("socket", jsonStr (ML.poolSocketName lang))
        -- Per-pool source fingerprint. The compiler emits a placeholder
        -- token here and overwrites it after the pool sources are
        -- rendered ('Morloc.patchManifestPoolHashes'). The runtime nexus
        -- exports the resolved hex via @_MORLOC_POOL_HASH@ to each pool
        -- on spawn; the pool's cache wrap mixes it into every cache key
        -- so a source edit invalidates stale entries.
        , ("pool_hash", jsonStr ("<_MORLOC_POOL_HASH:" <> ML.showLangName lang <> ">"))
        -- Files the pool loads at run time, with their content hashes; the
        -- nexus refuses to start the pool if any has changed (SRC-8).
        , ("sources", jsonArr
            [ jsonObj [("path", jsonStr (MT.pack path)), ("hash", jsonStr (PoolHash.poolHashHex h))]
            | (path, h) <- Map.findWithDefault [] lang miSourceHashes
            ])
        , ("allow_string_null",
            jsonBool (LR.lreAllowStringNull entry))
        , ("metadata", metadataEmpty)
        ]

    makeExecArgs :: Lang -> LR.LangRegistryEntry -> [String]
    makeExecArgs lang entry =
      let name = ML.langName lang
          isCompiled = LR.lreIsCompiled entry
          -- An override names the interpreter; the language's own
          -- arguments to it are kept.
          base = LR.lreRunCommand entry
          runCmd = map MT.unpack $ case Map.lookup name (MC.configLangOverrides miConfig) of
            Just cmd -> cmd <> drop 1 base
            Nothing -> base
          -- Relative to the manifest's own directory (the build dir). The
          -- runtime nexus resolves this against dirname(manifest.json), so
          -- the build directory is position-independent and relocatable.
          poolExe = "pools" </> ML.poolDirKey lang </> ML.makeExecutablePoolName lang
       in if isCompiled
            then [poolExe]
            else
              if null runCmd
                then [MT.unpack name, poolExe]
                else runCmd ++ [poolExe]

    groupJson :: (Text, [Text]) -> Text
    groupJson (gname, desc) =
      jsonObj
        [ ("name", jsonStr gname)
        , ("desc", jsonStrArr desc)
        , ("metadata", metadataEmpty)
        ]

    -- Pre-rendered run-scope templates. The nexus does the final
    -- runtime placeholder substitution at start/end of the run; the
    -- string here already has {module}/{version}/{morloc_version}/color
    -- placeholders resolved.
    runLogJson :: Maybe RenderedRunLog -> Text
    runLogJson Nothing = jsonNull
    runLogJson (Just rl) =
      jsonObj
        [ ("prologue",     maybe jsonNull jsonStr (renderedPrologue rl))
        , ("epilogue_ok",   maybe jsonNull jsonStr (renderedEpilogueOk rl))
        , ("epilogue_fail", maybe jsonNull jsonStr (renderedEpilogueFail rl))
        , ("benchmark_summary", maybe jsonNull jsonStr (renderedBenchSummary rl))
        ]

    -- Emit a real JSON null when the command has no group, not the
    -- literal string "null". Consumers (notably Rust serde) treat the
    -- two differently: a real null deserializes to None, while a
    -- string "null" used to require a custom deserializer that has
    -- since been dropped.
    -- Look up by manifold ID rather than subcommand name, since the
    -- subcommand may be renamed via --' @name docstrings.
    cmdGroupField :: Int -> (Text, Text)
    cmdGroupField mid = case Map.lookup mid miIndexToGroup of
      Just gname -> ("group", jsonStr gname)
      Nothing -> ("group", jsonNull)

    -- A `@collect` command's stdout carries a stream of batches, not its
    -- `()` return value. Emit what it writes so a consumer is not left
    -- reading `Unit` and concluding the command produces nothing. Absent
    -- when the producer has no reachable signature -- saying nothing is
    -- correct there, claiming `()` is not.
    streamField :: Text -> [(Text, Text)]
    streamField termName = case Map.lookup (EV termName) miStreamElems of
      Nothing -> []
      Just (tstr, schema, writer) ->
        [ ("stream", jsonObj $
            [ ("type", jsonStr tstr)
            , ("schema", jsonStr schema)
            ]
            <> [("writer_schema", jsonStr w) | Just w <- [writer]])
        ]

    -- The entry the nexus dispatches to when an argument is read by one of
    -- its `@parse` formats (see 'Desugar.synthParseEntry'). A `@with`
    -- command inherits its parent's arguments, formats included, and has
    -- its own entry.
    parseEntryField :: Text -> [CmdArg] -> [(Text, Text)]
    parseEntryField termName cmdArgs
      | any hasParse cmdArgs =
          ("parse_entry", jsonStr (unEVar (parseEntryName (EV termName))))
            : [ ("parse_save_slots", jsonArr (map jsonInt slots))
              | Just slots <- [Map.lookup (EV termName) miParseSlots] ]
      | otherwise = []
      where
        hasParse (CmdArgPos r) = not (null (argPosDocParse r))
        hasParse (CmdArgOpt r) = not (null (argOptDocParse r))
        hasParse _ = False

    remoteCmdJson :: FData -> Text
    remoteCmdJson fd =
      jsonObj $
        [ ("name", jsonStr (fdataSubcommand fd))
        , ("type", jsonStr "remote")
        , ("mid", jsonInt (fdataMid fd))
        , ("pool", jsonInt (miLangToPool (socketLang (fdataSocket fd))))
        , ("needed_pools", jsonArr (map (jsonInt . miLangToPool . socketLang) (fdataSubSockets fd)))
        , ("desc", jsonStrArr (cmdDocDesc (fdataCmdDocSet fd)))
        , ("epilogues", jsonArr (map jsonStrArr (cmdDocEpilogues (fdataCmdDocSet fd))))
        , ("args", argsJson (cmdDocArgs (fdataCmdDocSet fd)) (fdataArgSchemas fd) (armsOf (fdataTermName fd)) (fdataArgAsts fd))
        , ("return", returnJson (fdataReturnSchema fd) (fdataReturnGeneralSchema fd) (fst (cmdDocRet (fdataCmdDocSet fd))) (snd (cmdDocRet (fdataCmdDocSet fd))) (cmdDocRetMime (fdataCmdDocSet fd)) (Map.lookup (EV (fdataTermName fd)) miReturnWriters))
        , ("constraints", jsonArr (fdataDims fd))
        , ("internal", jsonBool (isInternalTerminalName (fdataTermName fd)))
        -- Terminals array must use the ORIGINAL term name so the
        -- emitted `entry` field points at the actual synthesized
        -- `mlcp_<termname>_<long>` command (`Frontend/Desugar`
        -- mangles pre-rename). Using the display name would emit
        -- dead pointers whenever the parent has a `--' @name`.
        , ("terminals", terminalsJson (fdataTermName fd) (cmdDocTerminals (fdataCmdDocSet fd)))
        , ("named_types", namedTypesJson
            (packedConstructors (fdataReturnAst fd : fdataArgAsts fd))
            miPackerInstances
            miRecordTypes
            miDataTypes
            (cmdSignatureTypes (Map.lookup (EV (fdataTermName fd)) miStreamTypes) (fdataCmdDocSet fd)))
        , ("metadata", metadataEmpty)
        , cmdGroupField (fdataMid fd)
        ]
        <> streamField (fdataTermName fd)
        <> parseEntryField (fdataTermName fd) (cmdDocArgs (fdataCmdDocSet fd))

    pureCmdJson :: GastData -> Text
    pureCmdJson g =
      jsonObj $
        [ ("name", jsonStr (commandName g))
        , ("type", jsonStr "pure")
        , ("desc", jsonStrArr (cmdDocDesc (commandDocs g)))
        , ("epilogues", jsonArr (map jsonStrArr (cmdDocEpilogues (commandDocs g))))
        , ("args", argsJson (cmdDocArgs (commandDocs g)) (commandArgSchemas g) (armsOf (commandTermName g)) (commandArgAsts g))
        , ("return", returnJson (commandReturnSchema g) (commandReturnGeneralSchema g) (fst (cmdDocRet (commandDocs g))) (snd (cmdDocRet (commandDocs g))) (cmdDocRetMime (commandDocs g)) (Map.lookup (EV (commandTermName g)) miReturnWriters))
        , ("expr", exprToJson (commandExpr g))
        , ("constraints", jsonArr (commandDims g))
        , ("internal", jsonBool (isInternalTerminalName (commandTermName g)))
        -- Same term-name-for-mangling rationale as `remoteCmdJson`.
        , ("terminals", terminalsJson (commandTermName g) (cmdDocTerminals (commandDocs g)))
        , ("named_types", namedTypesJson
            (packedConstructors (commandReturnAst g : commandArgAsts g))
            miPackerInstances
            miRecordTypes
            miDataTypes
            (cmdSignatureTypes (Map.lookup (EV (commandTermName g)) miStreamTypes) (commandDocs g)))
        , ("metadata", metadataEmpty)
        , cmdGroupField (commandMid g)
        ]
        <> streamField (commandTermName g)
        <> parseEntryField (commandTermName g) (cmdDocArgs (commandDocs g))

    -- Emit the `terminals` array for one command. The description
    -- comes from the referenced term's own top-level docstring; the
    -- entry name is the compiler-mangled name that the nexus resolves
    -- to a cmd_index at manifest-load time.
    terminalsJson :: Text -> [WithSpec] -> Text
    terminalsJson parentName specs =
      jsonArr (map (oneTerminal parentName) specs)

    oneTerminal :: Text -> WithSpec -> Text
    oneTerminal parentName
      WithSpec { wsShort = mShort
               , wsLong = long
               , wsTerm = EV tName
               , wsRender = isRender
               , wsDefault = isDefault
               , wsArgs = argSrcs
               } =
      let EV mangled = mangleTerminalName (EV parentName) long
          EV replay = mangleReplayName (EV parentName) long
          desc = case Map.lookup (EV tName) miTermDocs of
            Just (firstLine : _) -> firstLine
            _ -> ""
          plan = Map.lookup (EV replay) miReplayPlans
          kind = case fmap replayPlanKind plan of
            Just KindGather -> "gather"
            Just KindStream -> "stream"
            Just KindFold -> "fold"
            _ -> "value" :: Text
          -- Why the action cannot run on its command's saved output.
          noReplay = case plan of
            Just (NotReplayed _ why) -> Just why
            _ -> Nothing
       in jsonObj
            [ ("short", case mShort of
                Just c -> jsonStr (MT.singleton c)
                Nothing -> jsonNull)
            , ("long", jsonStr long)
            -- The command that runs the action on a fresh run of its parent;
            -- null when the action runs only on the parent's saved output
            -- (see `replay`).
            , ("entry", if Set.member mangled emittedNames then jsonStr mangled else jsonNull)
            , ("description", jsonStr desc)
            -- `render` terminals emit their handler's bytes verbatim, so the
            -- nexus defaults their output format to `raw` (see phase2.rs).
            , ("render", jsonBool isRender)
            -- a `@default` terminal fires when no formatter flag and no `-f`
            -- is given (see phase2.rs finish_parse).
            , ("default", jsonBool isDefault)
            -- The entry that applies the handler to the parent's staged
            -- output, reading the referenced parent arguments (`args`,
            -- 1-based) and then the staged value or stream.
            , ("replay", if Set.member replay emittedNames then jsonStr replay else jsonNull)
            , ("no_replay", maybe jsonNull jsonStr noReplay)
            , ("args", jsonArr [jsonInt n | n <- Set.toList (Set.fromList [n | ArgPos n <- argSrcs])])
            , ("kind", jsonStr kind)
            ]

    emittedNames :: Set.Set Text
    emittedNames = Set.fromList (map fdataTermName miFData ++ map commandTermName miGasts)

    -- Render the @args@ JSON array. 'makeSerialASTs' produces one
    -- SerialAST per arg position in the original function signature,
    -- INCLUDING flags; the rendered schemas in 'fdataArgSchemas' are
    -- index-aligned 1:1 with 'docArgs'.
    -- For each arg we attach the corresponding schema; flags drop
    -- their schema in the JSON output (it's never used at dispatch
    -- time for boolean flags) but we still consume the schema slot to
    -- keep the index alignment intact for subsequent args.
    -- @n@ counts the positionals seen so far, so a positional's published
    -- key is its 1-based place among them rather than its place among all
    -- arguments; options and flags do not occupy a numbered slot.
    armsOf name = Map.findWithDefault [] name miArgArms

    argsJson :: [CmdArg] -> [WireSchema] -> [[(Text, [Text])]] -> [SerialAST] -> Text
    argsJson docArgs schemas arms asts =
      jsonArr (walk 1 docArgs (zipSame schemas arms) asts)
      where
        nextPos n (CmdArgPos _) = n + 1
        nextPos n _ = n

        walk :: Int -> [CmdArg] -> [(WireSchema, [(Text, [Text])])] -> [SerialAST] -> [Text]
        walk _ [] _ _ = []
        -- Flags consume a schema slot but emit no `schema` field.
        walk n (a@(CmdArgFlag _) : rest) (_ : ss) (_ : as) =
          argToJson (Docstrings.argKey n a) Nothing Nothing Nothing [] [] a : walk (nextPos n a) rest ss as
        walk n (a : rest) ((w, argArms) : ss) (ast : as) =
          let s = wsConcrete w
              armSchemas = case a of
                CmdArgAlt _ ->
                  [ (Key (arm <> "/" <> MT.pack (show i)), fs)
                  | (arm, fss) <- argArms
                  , (i, fs) <- indexed fss ]
                _ -> []
              entryShapes = case a of
                CmdArgGrp _ -> groupEntryShapes ast
                _ -> []
              gen = wsGeneral w
          in argToJson (Docstrings.argKey n a) (Just s) (Just gen) (Just (wireShape ast)) armSchemas entryShapes a
               : walk (nextPos n a) rest ss as
        walk _ (_ : _) _ _ =
          error "argsJson: arguments, schemas and wire forms differ in length, which generate checks before rendering"

    -- Nested @return@ object replacing v1's flat @return_schema@ /
    -- @return_type@ / @return_desc@. Also carries @constraints@ and
    -- @metadata@ for symmetry with args.
    --
    -- @t@ comes from 'cmdDocRet', which has already walked any
    -- transparent alias chain, so the reported type is the one the
    -- caller receives rather than the name the signature used. The
    -- 'returnTypeOnly' peel below is still needed for the doc-set
    -- branches that carry a whole function type.
    returnJson :: Text -> Text -> Type -> [Text] -> Maybe Text -> Maybe Text -> Text
    returnJson schema generalSchema t desc mmime mwriter =
      let retT = stripThunks (returnTypeOnly t)
      in jsonObj $
        [ ("schema", jsonStr schema)
        , ("general_schema", jsonStr generalSchema)
        , ("type", jsonStr (renderCliType retT))
        , ("desc", jsonStrArr desc)
        , ("constraints", constraintsJsonFor retT)
        , ("metadata", metadataEmpty)
        ]
        <> maybe [] (\m -> [("mime", jsonStr m)]) mmime
        <> maybe [] (\w -> [("writer_schema", jsonStr w)]) mwriter

    -- Extract the return type from a function type; pass other types
    -- through unchanged.
    returnTypeOnly :: Type -> Type
    returnTypeOnly (FunT _ t) = t
    returnTypeOnly t          = t

    stripThunks :: Type -> Type
    stripThunks (EffectT _ t') = stripThunks t'
    stripThunks t' = t'

-- ======================================================================
-- Main entry point
-- ======================================================================

generate ::
  [(AnnoS (Indexed Type) One (), CmdDocSet)] ->
  [(AnnoS (Indexed Type) One (Indexed Lang), CmdDocSet)] ->
  [AnnoS (Indexed Type) One (Indexed Lang)] ->
  MorlocMonad (Script, Script, [WrapperFile])
generate cs rASTs helperRASTs = do
  config <- MM.ask
  st <- CMS.get

  -- 'findAllLangsSAnno' does not follow @CallS@ edges into other pool trees
  -- (hoisted helpers, shared specializations, recursive exports), so each
  -- command adds the sockets of every tree holding a manifold its calls
  -- reach, transitively. A call resolves as pool codegen resolves it
  -- ('recursiveTargetOf'); one that resolves to no tree counts every
  -- tree's sockets.
  let allTrees = map fst rASTs <> helperRASTs
  nameMap <- MM.gets stateName
  recTargets <- MM.gets stateRecursionTargets
  -- the map lowerPools later records as 'stateManifoldLang'
  let langMap = Map.fromList [(i, lang) | AnnoS (Idx i _) (Idx _ lang) _ <- allTrees]
  treeInfo <- fmap Map.fromList . CM.forM allTrees $ \t@(AnnoS (Idx i _) _ _) ->
    (,) i . (,) (calledNames t) <$> findSockets t
  let treesOfNode = Map.fromListWith (<>)
        [(n, [i]) | t@(AnnoS (Idx i _) _ _) <- allTrees, AnnoS (Idx n _) _ _ <- annoNodes t]
      targetOf = recursiveTargetOf nameMap langMap recTargets
      treesOfCall v = targetOf v >>= (`Map.lookup` treesOfNode)
      everySocket = concatMap snd (Map.elems treeInfo)
      reachTrees seen unresolved [] = (seen, unresolved)
      reachTrees seen unresolved (v : vs) = case treesOfCall v of
        Nothing -> reachTrees seen True vs
        Just is -> case filter (`Set.notMember` seen) is of
          [] -> reachTrees seen unresolved vs
          new -> reachTrees (foldr Set.insert seen new) unresolved
                   (concat [maybe [] fst (Map.lookup i treeInfo) | i <- new] <> vs)
      callSocketsOf r = case reachTrees Set.empty False (calledNames r) of
        (_, True) -> everySocket
        (reached, False) -> concat [ss | i <- Set.toList reached, Just (_, ss) <- [Map.lookup i treeInfo]]

  xs <- mapM makeFData rASTs
  fdataRaw <- CM.mapM getFData xs
      |>> zipSame (map fst rASTs)
      |>> map (\(r, fd) -> fd { fdataSubSockets = mergeSockets (fdataSubSockets fd) (callSocketsOf r) })

  -- Extract data for pure commands. The copies of shared specializations a
  -- pure command calls are not commands: each command carries the ones it
  -- reaches, callees first.
  namedMap <- MM.gets stateNamedGasts
  let rootOf (AnnoS (Idx i _) _ _, _) = i
      (namedCs0, exportCs) = List.partition ((`Map.member` namedMap) . rootOf) cs
  replayPlans <- MM.gets stateReplayPlans
  let named = [(n, c) | c <- namedCs0, Just n <- [Map.lookup (rootOf c) namedMap]]
      callsOf t = [v | v <- calledNames t, Map.member v callees]
      -- the named functions each named function calls, each found once
      callees = Map.fromList [(n, callsOf (fst c)) | (n, c) <- named]
      reach seen [] = seen
      reach seen (v : vs)
        | Set.member v seen = reach seen vs
        | otherwise = reach (Set.insert v seen) (Map.findWithDefault [] v callees <> vs)
  namedOrder <- mapM (\(n, c) -> (\g -> (n, commandExpr g)) <$> annotateGasts c) named
  let withNamed t g = case reach Set.empty (callsOf t) of
        used
          | Set.null used -> g
          | otherwise -> g {commandExpr = NamedX [(unEVar n, e) | (n, e) <- namedOrder, Set.member n used] (commandExpr g)}
  gastsRaw <- mapM (\c -> withNamed (fst c) <$> annotateGasts c) exportCs

  -- Give each `mlcp_<parent>_<long>` internal command the parent's
  -- per-arg shape docs. Without this the dispatch loader sees the
  -- internal's default @cmdDocArgs@ and loads positional files in
  -- the wrong wire format.
  let parentArgMap = buildTerminalParentArgMap fdataRaw gastsRaw
      replayEntries = Map.keysSet replayPlans
      fdata0 = map (stageReplayArgs replayEntries . inheritParentArgDocs parentArgMap) fdataRaw
      gasts0 = map (stageReplayArgs replayEntries . inheritParentArgDocs parentArgMap) gastsRaw
  fdata <- inheritOutputOrigins fdataRaw gastsRaw fdata0
  gasts <- inheritOutputOrigins fdataRaw gastsRaw gasts0

  -- An inherited argument list must still align with the command's own
  -- wire forms, which the manifest pairs it with.
  let aligned :: Text -> [CmdArg] -> [WireSchema] -> [SerialAST] -> MorlocMonad ()
      aligned name args schemas asts =
        CM.unless (length args == length schemas && length schemas == length asts) $
          MM.throwCompilerBug $
            "command" <+> pretty name <+> "has" <+> pretty (length args)
              <+> "documented arguments," <+> pretty (length asts) <+> "wire forms and"
              <+> pretty (length schemas) <+> "schemas"
  CM.forM_ fdata $ \fd ->
    aligned (fdataTermName fd) (cmdDocArgs (fdataCmdDocSet fd)) (fdataArgSchemas fd) (fdataArgAsts fd)
  CM.forM_ gasts $ \g ->
    aligned (commandTermName g) (cmdDocArgs (commandDocs g)) (commandArgSchemas g) (commandArgAsts g)
  argArms <- fmap Map.fromList . sequence $
    [ (,) (fdataTermName fd) <$> argArmSchemas (cmdDocArgs (fdataCmdDocSet fd)) (fdataArgAsts fd) | fd <- fdata ]
      <> [ (,) (commandTermName g) <$> argArmSchemas (cmdDocArgs (commandDocs g)) (commandArgAsts g) | g <- gasts ]

  -- Every action has a replay plan, and every planned replay entry was
  -- emitted.
  let emittedEntries = Set.fromList (map (EV . fdataTermName) fdata ++ map (EV . commandTermName) gasts)
      actionsOf = [ (EV (fdataTermName fd), cmdDocTerminals (fdataCmdDocSet fd)) | fd <- fdata ]
               <> [ (EV (commandTermName g), cmdDocTerminals (commandDocs g)) | g <- gasts ]
  CM.forM_ actionsOf $ \(parent, ws) -> CM.forM_ ws $ \w -> do
    let replay = mangleReplayName parent (wsLong w)
        missing :: MDoc -> MorlocMonad ()
        missing why = MM.throwCompilerBug $
          "the action --" <> pretty (wsLong w) <+> "of" <+> pretty parent <+> why
    case Map.lookup replay replayPlans of
      Nothing -> missing "has no replay plan"
      Just (Replayed _)
        | not (Set.member replay emittedEntries) ->
            missing "has a replay plan, but its replay entry was not generated"
      _ -> return ()

  -- Get build time and the build directory (shared with the program builder
  -- and any pre-build pass, see 'Morloc.ProgramBuilder.Build.resolveBuildDirs')
  buildTime <- liftIO $ floor <$> Time.getPOSIXTime
  programName <- MM.getModuleName
  BuildDirs dirKey buildRoot buildDir <- resolveBuildDirs

  poolRegistry <- MM.gets stateLangRegistry
  let allSockets = concatMap (\x -> fdataSocket x : fdataSubSockets x) fdata
      daemonSets = uniqueFst [(socketLang s, s) | s <- allSockets]

      -- A guest member's manifolds live in its host's pool; map its lang to
      -- the host pool index (futhark -> cpp). Identity for non-members.
      langToPoolIndex :: Lang -> Int
      langToPoolIndex lang =
        case findIndex ((== LR.poolOf poolRegistry lang) . fst) daemonSets of
          Just idx -> idx
          Nothing -> error $ "Pool not found for language: " <> show lang

  -- Build manifest JSON with pool paths relative to the manifest's dir
  registry <- MM.gets stateLangRegistry

  -- Build group info for manifest
  exportGroups <- MM.gets stateExportGroups
  let indexToGroup =
        Map.fromList
          [ (idx, gname)
          | (gname, (_, indices)) <- Map.toList exportGroups
          , idx <- indices
          ]
      groupDescs =
        Map.fromList
          [ (gname, desc)
          | (gname, (desc, _)) <- Map.toList exportGroups
          ]

  -- CMD-4: no two commands share a name, and no ungrouped command takes a
  -- group's.
  let commandNames =
        [(fdataSubcommand fd, fdataTermName fd, fdataMid fd) | fd <- fdata]
          <> [(commandName g, commandTermName g, commandMid g) | g <- gasts]
  CM.foldM_
    ( \seen (n, term, i) -> case Map.lookup n seen of
        Just other
          | other == term -> MM.throwSourcedError i $
              squotes (pretty term) <+> "is exported twice; export each term once"
          | otherwise -> MM.throwSourcedError i $
              "Two commands are named" <+> squotes (pretty n) <> ":"
                <+> squotes (pretty other) <+> "and" <+> squotes (pretty term)
                <> "; rename one with @name"
        Nothing
          | Map.member n groupDescs, not (Map.member i indexToGroup) ->
              MM.throwSourcedError i $
                "The command" <+> squotes (pretty n) <+> "has the name of a command group"
          | otherwise -> return (Map.insert n term seen)
    )
    Map.empty
    commandNames

  moduleDoc <- MM.gets stateModuleDoc
  moduleEpilogues <- MM.gets stateModuleEpilogues
  unsafeSkipNullCheck <- MM.gets stateUnsafeSkipNullCheck
  unsafeSkipUtf8Check <- MM.gets stateUnsafeSkipUtf8Check
  inlineSize <- MM.gets stateInlineSize
  noShm <- MM.gets stateNoShm
  tmpdir <- MM.gets stateTmpdir
  buildParams <- MM.gets (BP.renderSalt . stateLangParams)
  allSources <- MM.gets (concat . GMap.elems . stateSources)
  -- An installed program runs the copies of its project's files mirrored into
  -- its install root, so those are the files it records.
  isInstall <- MM.gets stateInstall
  projectRoot <- MM.gets stateProjectRoot >>= liftIO . SD.makeAbsolute . fromMaybe "."
  let installedCopy path
        | isInstall
        , Just rel <- stripPrefix (addTrailingPathSeparator projectRoot) path =
            buildRoot </> rel
        | otherwise = path
  sourceHashes <- fmap Map.fromList . CM.forM daemonSets $ \(lang, _) ->
    MM.registeredLang LR.registryIsCompiled lang >>= \compiled -> if compiled
      then return (lang, [])
      else do
        let paths = Set.toAscList (Set.fromList [p | src <- allSources, srcLang src == lang, Just p <- [srcPath src]])
        mapM_ MM.requireSourceFile paths
        missing <- maybe Set.empty stubMissing <$> MM.gets stateStubs
        hs <- liftIO (PoolHash.computeSourceHashes (filter ((`Set.notMember` missing) . FP.normalise) paths))
        case hs of
          Left e -> MM.throwRejected ("Cannot record the" <+> pretty (ML.langName lang) <+> "sources:" <+> pretty e)
          Right hs' -> return (lang, map (first installedCopy) hs')
  rebuild <- MM.gets stateRebuild
  runLog <- renderRunLogTemplate
  debugTrace <- MM.gets stateDebugTrace
  -- Capability strings advertise optional codegen features baked into
  -- the binary. The nexus's mode-specific clap parser reveals flag
  -- groups keyed off these strings; a binary without a capability
  -- literally cannot accept (or display) the corresponding flags.
  -- @log@ is always present; @debug_trace@ is set when @morloc make
  -- --debug@ was used, and so is @code_checks@, which turns on the
  -- code-level dimension checks (DIM-3). Future strings (@slurm@,
  -- @sanitizer@, @profile@) accumulate the same way.
  let capabilities = "log" : concat [["debug_trace", "code_checks"] | debugTrace]
  termDocs <- MM.gets stateTermDocs
  streamElemTypes <- MM.gets stateStreamElems
  -- Resolve each streaming command's batch type to the pair the manifest
  -- publishes: the type as a caller reads it, and its general wire
  -- schema. Indexed by the command's own manifold so a conversion
  -- failure points at the command rather than at the manifest builder.
  let streamMids =
        Map.fromList $ [ (EV (fdataTermName fd), fdataMid fd) | fd <- fdata ]
                    <> [ (EV (commandTermName g), commandMid g) | g <- gasts ]
  let commandDocSets =
        Map.fromList $ [ (EV (fdataTermName fd), fdataCmdDocSet fd) | fd <- fdata ]
                    <> [ (EV (commandTermName g), commandDocs g) | g <- gasts ]
      encodes ev = maybe False (isJust . cmdDocRetEncoding) (Map.lookup ev commandDocSets)
  companions <- MM.gets stateCompanionOf
  actionSigs <- MM.gets stateActionSigs
  let returnSite ev i = case originOf companions ev of
        FromAction c long
          | Just (h, _) <- Map.lookup (c, long) actionSigs ->
              ( Map.findWithDefault i c streamMids
              , "the return of" <+> squotes (pretty h) <> ", the handler of"
                  <+> squotes ("--" <> pretty long) <+> "of" <+> squotes (pretty c)
              )
        _ -> (i, "a return")
  streamElems <- fmap Map.fromList . CM.forM (Map.toList streamElemTypes) $ \(ev, tu) -> do
    let i = Map.findWithDefault 0 ev streamMids
        t = typeOf tu
    ast <- generalTypeToSerialAST i t
    ws <- generalWireOf i ast
    writer <- writerSchemaFor i (returnSite ev i) (if encodes ev then Serial.MarkElements else Serial.MarkNone) ast
    return (ev, (renderCliType t, wsGeneral ws, writer))
  returnWriters <- fmap (Map.fromList . catMaybes) . CM.forM
    ( [ (EV (fdataTermName fd), fdataMid fd, fdataReturnAst fd, fdataArgAsts fd) | fd <- fdata ]
   <> [ (EV (commandTermName g), commandMid g, commandReturnAst g, commandArgAsts g) | g <- gasts ] )
    $ \(ev, i, retAst, argAsts) -> do
      mapM_ (writerSchemaFor i (i, "an argument") Serial.MarkNone) argAsts
      let mark
            | Map.member ev streamElemTypes || not (encodes ev) = Serial.MarkNone
            | otherwise = Serial.MarkValue
      fmap ((,) ev) <$> writerSchemaFor i (returnSite ev i) mark retAst

  -- The batch type is recorded from the command's signature before the
  -- resolution that argument and return types get, so its named types are
  -- still bare names. Resolve them here or the glossary has
  -- nothing to define.
  streamTypes <- fmap Map.fromList . CM.forM (Map.toList streamElemTypes) $ \(ev, tu) -> do
    t <- Docstrings.resolveNestedTypes (typeOf tu)
    return (ev, t)

  packerInstances <- Serial.findPackerInstances
  -- a standalone executable names nothing of the machine that built it (ALONE-12)
  standalone <- MM.gets (isJust . stateStandalone)
  envPrefix <- if standalone then return Nothing else MM.gets stateEnvPrefix
  workspace <- if standalone then return Nothing else MM.gets stateWorkspace
  trees <- if standalone then return [] else usedWorkingTrees
  recordTypes <- collectRecordTypes
  dataTypes <- collectDataTypes

  poolEntries <- CM.forM daemonSets $ \(lang, _) -> (,) lang <$> MM.registeredLang (flip LR.lookupLang) lang
  let manifestJson =
        buildManifest
          ManifestInputs
            { miConfig              = config
            , miProgramName         = programName
            , miBuildTime           = buildTime
            , miDaemonSets          = poolEntries
            , miFData               = fdata
            , miArgArms             = argArms
            , miGasts               = gasts
            , miLangToPool          = langToPoolIndex
            , miIndexToGroup        = indexToGroup
            , miGroupDescs          = groupDescs
            , miModuleDoc           = moduleDoc
            , miModuleEpilogues     = moduleEpilogues
            , miUnsafeSkipNullCheck = unsafeSkipNullCheck
            , miUnsafeSkipUtf8Check = unsafeSkipUtf8Check
            , miInlineSize          = inlineSize
            , miNoShm               = noShm
            , miTmpdir              = tmpdir
            , miEnvPrefix           = envPrefix
            , miSourceHashes        = sourceHashes
            , miRebuild             = rebuild
            , miWorkspace           = workspace
            , miTrees               = [(k, wtRoot t) | (k, t) <- trees]
            , miBuildParams         = buildParams
            , miRunLog              = runLog
            , miPackerInstances     = packerInstances
            , miRecordTypes         = recordTypes
            , miDataTypes           = dataTypes
            , miCapabilities        = capabilities
            , miTermDocs            = termDocs
            , miStreamElems         = streamElems
            , miReturnWriters       = returnWriters
            , miStreamTypes         = streamTypes
            , miReplayPlans         = stateReplayPlans st
            , miParseSlots          = stateParseSlots st
            }

  -- Launcher wrappers. Each is a pure-shell script that execs
  -- @morloc-nexus <mode> <abs-manifest-path>@. They land in CWD (plain
  -- make) or the install dir (install, whence they are copied to bin/).
  wrapperSpecs <- MM.gets stateWrapperSpecs
  let rawSpecs = fromMaybe [WrapperSpec WCli dirKey] wrapperSpecs
      -- On install the on-PATH command is the module name, so the CLI launcher
      -- must be named for the module: installProgram copies exe/<module>/<module>
      -- to bin/<module>. -o / the source basename name only the local `make`
      -- launcher. Non-CLI (daemon) wrappers keep their given name.
      renameCliForInstall s = case wsMode s of
        WCli -> s {wsName = dirKey}
        _ -> s
      specs
        | stateInstall st = map renameCliForInstall rawSpecs
        | otherwise = rawSpecs
      absManifest = buildDir </> "manifest.json"
      -- The make launcher is self-relative (it travels with the build tree, so
      -- the whole tree can be moved or bind-mounted at a different path); the
      -- install launcher keeps the absolute path (it lives at a fixed exe/<key>
      -- anchor and is copied to bin/, where a relative form would not resolve).
      relManifest = buildDirName dirKey </> "manifest.json"
      -- Launcher(s) land at the root (<root>/<key>), beside the nested
      -- <key>-build; for install this is exe/<key>, whence installProgram
      -- copies the CLI wrapper to bin/.
      wrapperDir = buildRoot
      wrappers =
        [ WrapperFile
            (wrapperDir </> wsName s)
            (makeWrapperScript (wsMode s) (not (stateInstall st))
               (if stateInstall st then absManifest else relManifest))
        | s <- specs
        ]

  -- Backend-agnostic environment requirements: a pure, offline function of the
  -- program's dependency closure (pool languages + DAG-wide package metadata).
  -- It lands beside manifest.json and is consumed by environment backends.
  envspec <-
    either (MM.throwRejected . pretty)
           return
           (ES.buildEnvSpec Morloc.Version.versionStr (map fst daemonSets) (statePackageMeta st))
  -- Record the pool languages so the build's provisioning hook fires for a
  -- program that merely USES a language (with no declared package deps).
  MM.modify' (\s -> s { stateEnvSpecLangs = map ES.lrLang (ES.esLanguages envspec) })
  let envspecScript =
        Script
          { scriptBase = "envspec"
          , scriptLang = cLang
          , scriptCode = "." :/ File "envspec.json" (Code (ES.renderEnvSpec envspec))
          , scriptMake = []
          }

  return
    ( Script
        { scriptBase = "manifest"
        , scriptLang = cLang
        , scriptCode = "." :/ File "manifest.json" (Code manifestJson)
        , scriptMake = []
        }
    , envspecScript
    , wrappers
    )

-- | A pure-shell launcher that execs the shared @morloc-nexus@ binary in
-- the requested mode against an absolute path to the program's
-- @manifest.json@. The manifest is a standalone file (no embedded
-- payload), so the wrapper carries no JSON and can be freely moved; only
-- the build directory it points at is fixed.
makeWrapperScript :: WrapperMode -> Bool -> FilePath -> Text
makeWrapperScript mode selfRel manifestPath
  -- _MORLOC_PROG_NAME carries the launcher's own invocation name ($0, e.g.
  -- ./main) so the nexus prints it in Usage/help instead of the module name.
  | selfRel =
      -- Resolve the launcher's own directory and find the manifest relative to
      -- it, so the build tree works wherever it is placed. $0 has a slash when
      -- invoked by a path (the normal case); a bare name is located via PATH,
      -- and one not on PATH (`sh name`) is in ".". A launcher reached through
      -- a link is the file the link names, so links are followed one at a
      -- time with plain readlink (POSIX, and macOS before 12.3 has no -f); a
      -- relative target is relative to the link's directory, which cd -P
      -- reads physically, as the kernel does. The directory is cut from
      -- $self in the shell itself, sparing a dirname process per run: one
      -- directly under / leaves "", which is "/".
      MT.unlines
        [ "#!/bin/sh"
        , manifestMarker manifestPath
        , "export " <> MT.pack (Env.varName Env.progName) <> "=\"$0\""
        , "self=\"$0\""
        , "case \"$self\" in */*) : ;; *) self=$(command -v -- \"$0\") || self=./$0 ;; esac"
        , "while [ -L \"$self\" ]; do l=$(readlink -- \"$self\"); case \"$l\" in /*) self=$l ;; *) self=${self%/*}/$l ;; esac; done"
        , "case \"$self\" in */*) d=${self%/*} ;; *) d=. ;; esac"
        , "d=$(CDPATH= cd -P -- \"${d:-/}\" && pwd)"
        , "exec morloc-nexus " <> modeToken mode
            <> " \"$d/" <> MT.pack (dquoteEsc manifestPath) <> "\" \"$@\""
        ]
  | otherwise =
      MT.unlines
        [ "#!/bin/sh"
        , manifestMarker manifestPath
        , "export " <> MT.pack (Env.varName Env.progName) <> "=\"$0\""
        , "exec morloc-nexus " <> modeToken mode
            <> " " <> MT.pack (shellQuote manifestPath) <> " \"$@\""
        ]
  where
    modeToken WCli = "run"
    modeToken WDaemon = "daemon"

{- | The prefix of the launcher line that declares which @manifest.json@ the
launcher points at.

A launcher is written by the compiler and read back by the nexus, which is
handed one by @morloc-nexus daemon ./mycli@. Recovering the path by parsing the
@exec@ line means reimplementing shell quoting and variable expansion in the
reader, and the two halves drift: the reader is a second, informal
implementation of a format only the writer defines. This line states the fact
directly instead, so the reader never interprets shell.

The path is relative to the launcher's own directory when the launcher travels
with its build tree, and absolute otherwise; a reader resolves a relative path
against the directory holding the launcher. Kept byte-identical to
@MANIFEST_MARKER@ in the nexus (@data\/rust\/morloc-nexus\/src\/cli.rs@).

A manifest path containing a newline cannot be represented here. Such a path
also cannot survive the @exec@ line, so nothing is lost.
-}
manifestMarkerPrefix :: Text
manifestMarkerPrefix = "# morloc-manifest: "

manifestMarker :: FilePath -> Text
manifestMarker p = manifestMarkerPrefix <> MT.pack p

-- | Escape a path for a double-quoted POSIX shell context (backslash, double
-- quote, dollar, backtick), so a self-relative manifest path with shell
-- metacharacters survives inside @"$d/...".
dquoteEsc :: FilePath -> String
dquoteEsc = concatMap esc
  where
    esc '\\' = "\\\\"
    esc '"' = "\\\""
    esc '$' = "\\$"
    esc '`' = "\\`"
    esc c = [c]

-- ======================================================================
-- Utilities
-- ======================================================================

uniqueFst :: (Eq a) => [(a, b)] -> [(a, b)]
uniqueFst = f []
  where
    f _ [] = []
    f seen (x@(a, _) : xs)
      | a `elem` seen = f seen xs
      | otherwise = x : f (a : seen) xs

-- | Concatenate two socket lists, keeping the first socket per language.
mergeSockets :: [Socket] -> [Socket] -> [Socket]
mergeSockets a b = map snd (uniqueFst [(socketLang s, s) | s <- a ++ b])
