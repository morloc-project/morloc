{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.Stubs
Description : Stub files for the source files a program lacks (SRC-10)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Under @morloc stubs@ a build records each source file it would require and
cannot find. Each pool then writes, for every such file of its language, a
file declaring each name the program sources from it, with a body that fails
when called. The declarations are spelled by the pool's own type speller,
passed in as a 'StubNative', so a stub names its types exactly as the pool does.
Comments carry what writing the body needs: the docstrings, the morloc
types, the generated types' paths and shapes, and the language's rules.
-}
module Morloc.CodeGenerator.Stubs
  ( SourceSig (..)
  , sourceSignatures
  , StubNative (..)
  , noNative
  , dynamicSpell
  , stubbing
  , writeStubs
  ) where

import Control.Monad.Except (catchError)
import Data.Char (isAlpha, isAlphaNum, toUpper)
import qualified Data.Set as Set
import Data.Word (Word8)
import Data.Text (Text)
import qualified Data.Text as T
import Morloc.CodeGenerator.Infer (inferConcreteType)
import Morloc.CodeGenerator.Namespace
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import qualified Morloc.Frontend.Instances as FI
import qualified Morloc.CodeGenerator.Pools.CAbi.Members.CppPrinter as CP
import qualified Morloc.Language as ML
import qualified Morloc.Monad as MM
import Morloc.Typecheck.Internal (typeUChildren, unqualify)
import System.FilePath (normalise, takeFileName)

-- | A sourced function with its declared signature: for a class method, the
-- signature in its class, with the class's variables among the quantified
-- ones (RUST-1).
data SourceSig = SourceSig
  { ssSource :: Source
  , ssIndex :: Int
  , ssVars :: [TVar]
  , ssType :: Type
  , ssWritten :: TypeU
  , ssDocs :: ArgDoc
  , ssConstraints :: [Constraint]
  , ssInstance :: Maybe (ClassName, EVar, [TypeU])
  -- ^ the class, the method, and this instance's head types
  , ssClassVars :: [TVar]
  , ssHeadVars :: [TVar]
  -- ^ the variables of this instance's head
  , ssSpecialized :: Bool
  -- ^ the class variables are replaced by the one instance's types
  }

-- | Every source of the program that has a signature, in every language.
sourceSignatures :: MorlocMonad [SourceSig]
sourceSignatures = do
  GMap _ sigmap <- MM.gets stateSignatures
  env <- MM.gets stateInstances
  return . concatMap (fromSig env) . Map.elems $ sigmap
  where
    fromSig _ (Monomorphic (TermTypes (Just et) srcs _)) =
      let (qs, t') = unqualify (etype et)
       in [mk qs [] [] t' et Nothing isrc | (_, isrc) <- srcs]
    fromSig _ (Monomorphic (TermTypes Nothing _ _)) = []
    fromSig env (Polymorphic cls methodEV classET) =
      let cvars = maybe [] snd (Map.lookup methodEV (ieMethods env))
          (fs, t') = unqualify (etype classET)
       in [ mk (fs <> cvars) cvars (fst (ikHead (FI.mtKey m))) t' classET (Just (cls, methodEV, snd (ikHead (FI.mtKey m)))) isrc
          | m <- FI.methodTerms env cls methodEV
          , (_, isrc) <- FI.mtSources m
          ]
    mk qs cvars hvars t' et inst (Idx i s) =
      SourceSig
        { ssSource = s
        , ssIndex = i
        , ssVars = nub qs
        , ssType = typeOf t'
        , ssWritten = t'
        , ssDocs = edocs et
        , ssConstraints = Set.toList (econs et)
        , ssInstance = inst
        , ssClassVars = cvars
        , ssHeadVars = hvars
        , ssSpecialized = False
        }

-- | The sources of the program with no signature, which no stub can declare.
unsignedSources :: MorlocMonad [Source]
unsignedSources = do
  GMap _ sigmap <- MM.gets stateSignatures
  return [val isrc | Monomorphic (TermTypes Nothing srcs _) <- Map.elems sigmap, (_, isrc) <- srcs]

-- | What a pool knows of its language's types, for spelling stubs.
data StubNative = StubNative
  { nvSpell :: TypeF -> Text
  -- ^ a type as the pool spells it
  , nvPublic :: TVar -> Maybe Text
  -- ^ a generated type's full public name (GEN-4)
  , nvPoolOnly :: TVar -> Bool
  -- ^ a generated type declared only inside the pool (GEN-10)
  , nvHandle :: TVar -> Bool
  -- ^ a generated record that refers to itself, held as a handle (GEN-1)
  , nvByValue :: TypeF -> Bool
  -- ^ a parameter of this type is taken by value (CPP-1, RUST-5)
  , nvGenericMask :: SrcName -> Maybe [(Bool, Bool)]
  -- ^ per parameter, whether it is a type variable's (RUST-1) and whether
  -- it is a function
  , nvPyKind :: TVar -> Maybe Text
  -- ^ a Python record's class kind, when it has one (GEN-11)
  , nvHeaders :: [Path]
  -- ^ C++ headers of installed modules, which may define the types a stub
  -- names
  }

-- | A 'StubNative' for a language whose stubs spell no types.
noNative :: StubNative
noNative =
  StubNative
    { nvSpell = const ""
    , nvPublic = const Nothing
    , nvPoolOnly = const False
    , nvHandle = const False
    , nvByValue = const False
    , nvGenericMask = const Nothing
    , nvPyKind = const Nothing
    , nvHeaders = []
    }

-- | A type's hint in a language that declares no types (Python, R), from
-- the names its concrete form gives it: a generated class by its name.
dynamicSpell :: Lang -> (TVar -> Maybe Text) -> TypeF -> Text
dynamicSpell lang public = go
  where
    py = ML.langName lang == "py"
    go t = case t of
      VarF (FV _ (CV c)) -> c
      UnkF (FV _ (CV c)) -> c
      -- NATIVE-9: an R alphabet and every list of one is raw, a list of
      -- another argument-free `data` type a factor
      AppF _ as | not py, [EnumF _ _ arms] <- tyArgs as -> rEnumList arms
      EnumF _ _ (EnumSymbols _) | not py -> "raw"
      AppF h as -> go h <> open <> T.intercalate ", " (map go (tyArgs as)) <> close
      OptionalF x -> if py then "Optional[" <> go x <> "]" else "NULL or " <> go x
      FunF ps r -> if py then "Callable[[" <> T.intercalate ", " (map go ps) <> "], " <> go r <> "]" else "function"
      NamF _ (FV gv (CV c)) _ _ -> maybe c short (public gv)
      RecF (FV gv (CV c)) _ -> maybe c short (public gv)
      VariantF (FV gv (CV c)) _ _ -> maybe c short (public gv)
      EnumF (FV gv (CV c)) _ _ -> maybe c short (public gv)
    rEnumList (EnumSymbols _) = "raw"
    rEnumList (EnumTags _) = "factor"
    open = if py then "[" else "<"
    close = if py then "]" else ">"
    short q = snd (T.breakOnEnd "." q)

-- | A source's path, spelled one way for each file.
pathOf :: Source -> Maybe Path
pathOf = fmap normalise . srcPath

-- | Whether this build is writing stubs.
stubbing :: MorlocMonad Bool
stubbing = isJust <$> MM.gets stateStubs

addStubFile :: Path -> StubFile -> MorlocMonad ()
addStubFile p f = MM.modify $ \st -> st {stateStubs = fmap (\s -> s {stubFiles = Map.insert p f (stubFiles s)}) (stateStubs st)}

addStubNote :: Text -> MorlocMonad ()
addStubNote n = MM.modify $ \st -> st {stateStubs = fmap (\s -> s {stubNotes = stubNotes s <> [n]}) (stateStubs st)}

-- | The stub languages and their comment and file conventions.
data StubLang = StubCpp | StubRust | StubPy | StubR
  deriving (Eq)

stubLangOf :: Lang -> Maybe StubLang
stubLangOf l = case ML.langName l of
  "cpp" -> Just StubCpp
  "rust" -> Just StubRust
  "py" -> Just StubPy
  "r" -> Just StubR
  _ -> Nothing

langLabel :: StubLang -> Text
langLabel StubCpp = "C++"
langLabel StubRust = "Rust"
langLabel StubPy = "Python"
langLabel StubR = "R"

commentPrefix :: StubLang -> Text
commentPrefix l = if l `elem` [StubCpp, StubRust] then "//" else "#"

-- | One declaration of a stub: a foreign name with the sources it serves.
data Decl = Decl
  { dName :: Text
  , dSigs :: [SourceSig]
  , dRep :: SourceSig
  , dVars :: [(TVar, Text)]
  , dParams :: [Param]
  , dResult :: TypeF
  }

data Param = Param
  { pName :: Text
  , pType :: TypeF
  , pWritten :: Maybe TypeU
  , pDoc :: ArgDocVars
  , pMask :: Maybe (Bool, Bool)
  }

-- | Write the stubs of one language's missing source files, when stubbing.
writeStubs :: Lang -> StubNative -> MorlocMonad ()
writeStubs lang native = do
  on <- stubbing
  case (on, stubLangOf lang) of
    (True, Just sl) -> writeStubs' lang sl native
    _ -> return ()

writeStubs' :: Lang -> StubLang -> StubNative -> MorlocMonad ()
writeStubs' lang sl native = do
  missing <- maybe Set.empty stubMissing <$> MM.gets stateStubs
  sigs0 <- sourceSignatures
  unsigned <- unsignedSources
  scope <- MM.getGeneralScope
  let inLang s = srcLang s == lang && maybe False (`Set.member` missing) (pathOf s)
      sigs = [s | s <- sigs0, inLang (ssSource s)]
      special s = srcOperator s || srcBacktick s
  mapM_
    (\s -> addStubNote (srcText s <> ": has no signature; no stub"))
    (nubBy sameSrc [s | s <- unsigned, inLang s])
  mapM_
    (\s -> addStubNote (srcText (ssSource s) <> ": an operator source; no stub"))
    (nubBy (\a b -> sameSrc (ssSource a) (ssSource b)) [s | s <- sigs, special (ssSource s)])
  let plain = [s | s <- sigs, not (special (ssSource s))]
      paths = Set.toAscList (Set.fromList (mapMaybe (pathOf . ssSource) plain))
  mapM_ (writeFileFor scope plain) paths
  where
    sameSrc a b = pathOf a == pathOf b && srcName a == srcName b
    srcText s = maybe "" T.pack (pathOf s) <> " " <> unSrcName (srcName s)

    writeFileFor scope plain p = do
      let here = [s | s <- plain, pathOf (ssSource s) == Just p]
          names = nub [srcName (ssSource s) | s <- here]
          fileName = T.pack (takeFileName p)
      declss <- mapM (\n -> declsFor scope fileName [s | s <- here, srcName (ssSource s) == n]) names
      let decls = concat declss
      if null decls
        then addStubNote (T.pack p <> ": no declaration could be written; no stub")
        else addStubFile p (StubFile lang (renderFile sl native scope fileName decls))

    declsFor scope fileName sameName = do
      let heads = nub [hs | s <- sameName, Just (_, _, hs) <- [ssInstance s]]
          reps = case heads of
            [hs] -> map (specialize hs) (nubBy sameDecl sameName)
            _ -> nubBy sameDecl sameName
      built <- mapM (buildDecl scope) reps
      let ok = [d | Right d <- built]
          errs = [e | Left e <- built]
          name = maybe "" (unSrcName . srcName . ssSource) (listToMaybe sameName)
          label = fileName <> " " <> name
      mapM_ (\e -> addStubNote (label <> ": " <> e <> "; no stub")) errs
      if not (null errs)
        then return []
        else case nubBy (\a b -> shapeOf a == shapeOf b) ok of
          [d] -> return [d {dSigs = sameName}]
          ds -> overloaded label sameName ds

    -- A declaration's code with its parameters named by position, so that
    -- two declarations that differ only in names are one.
    shapeOf d = declCode sl native "" d {dParams = [p {pName = "x" <> T.pack (show i)} | (i, p) <- zip [(0 :: Int) ..] (dParams d)]}

    -- Several declarations of one name: C++ overloads them when their
    -- parameters differ; Rust has no overloading; Python and R take one
    -- declaration when every one takes the same arguments.
    overloaded label sigs ds = case sl of
      StubCpp
        | length (nub (map paramKey ds)) == length ds -> return [d {dSigs = [s | s <- sigs, sameDecl s (dRep d)]} | d <- ds]
      StubPy | sameArity ds -> return (take 1 [d {dSigs = sigs} | d <- ds])
      StubR | sameArity ds -> return (take 1 [d {dSigs = sigs} | d <- ds])
      _ -> do
        addStubNote (label <> ": sourced at several types (" <> T.intercalate ", " [unEVar (srcAlias (ssSource (dRep d))) | d <- ds] <> ") that " <> langLabel sl <> " cannot declare under one name; no stub")
        return []
    paramKey d = map (nvSpell native . pType) (dParams d)
    sameArity ds = length (nub (map (length . dParams) ds)) == 1

    -- A source of one instance takes that instance's types; a class
    -- variable's parameter is still a reference in Rust (RUST-1).
    specialize hs s
      | isJust (ssInstance s) && length hs == length (ssClassVars s) =
          let w0 = foldr (\(v, h) t -> substituteTVar v h t) (ssWritten s) (zip (ssClassVars s) hs)
              -- A head variable beside concrete types gets a generated name
              -- (`#0`); it is renamed to one a type variable can have.
              generatedName v = maybe True (not . isAlpha . fst) (T.uncons (unTVar v))
              taken = Set.fromList (ssVars s <> ssHeadVars s)
              fresh = [v | i <- [0 :: Int ..], let v = TV ("t" <> T.pack (show i)), Set.notMember v taken]
              renames = zip (filter generatedName (ssHeadVars s)) fresh
              w = foldr (\(v, v') t -> substituteTVar v (VarU v') t) w0 renames
              rename v = fromMaybe v (lookup v renames)
           in s
                { ssWritten = w
                , ssType = typeOf w
                , ssVars = nub (map rename (filter (`notElem` ssClassVars s) (ssVars s) <> ssHeadVars s))
                , ssSpecialized = True
                }
      | otherwise = s

    -- Instances of one method share their class's signature.
    sameDecl a b = ssType a == ssType b && ssVars a == ssVars b && fmap fst3 (ssInstance a) == fmap fst3 (ssInstance b)
    fst3 (x, _, _) = x

    buildDecl scope s = do
      concrete <- concreteOf lang s (placeholderNames (ssVars s))
      -- Python and R declare no types: without a concrete form, the
      -- declaration takes the arguments of the morloc signature untyped.
      let untyped = case ssWritten s of
            FunU as _ -> FunF [VarF (FV (TV "?") (CV "?")) | _ <- as] (VarF (FV (TV "?") (CV "?")))
            _ -> VarF (FV (TV "?") (CV "?"))
      return $ case concrete of
        Left _ | sl `elem` [StubPy, StubR] -> built untyped
        Left e -> Left ("its type " <> render (pretty (ssWritten s)) <> " has no " <> langLabel sl <> " form (" <> e <> ")")
        Right tf -> built tf
      where
        vars = placeholderNames (ssVars s)
        built tf =
          let (pts, res) = case tf of
                FunF ps r | isFunction (ssType s) -> callGroups (srcRsize (ssSource s)) ps r
                r -> ([], r)
              written = case ssWritten s of
                FunU as _ -> map Just as
                _ -> []
              docs = case ssDocs s of
                ArgDocSig _ as _ -> as
                _ -> []
              masks = nvGenericMask native (srcName (ssSource s))
              rawNames =
                [ paramName scope (atMay docs i) (join' (atMay written i)) i
                | i <- [0 .. length pts - 1]
                ]
              pnames = uniqueNames (keywords sl) rawNames
              params =
                [ Param
                    { pName = n
                    , pType = t
                    , pWritten = join' (atMay written i)
                    , pDoc = fromMaybe defaultValue (atMay docs i)
                    , pMask = masks >>= (`atMay` i)
                    }
                | (i, n, t) <- zip3 [0 ..] pnames pts
                ]
              poolOnly = [n | n <- generatedIn tf, nvPoolOnly native n]
           in if not (null poolOnly) && sl `elem` [StubCpp, StubRust]
                then Left ("it names " <> T.intercalate ", " (map unTVar poolOnly) <> ", declared only inside the pool (GEN-10)")
                else
                  Right
                    Decl
                      { dName = unSrcName (srcName (ssSource s))
                      , dSigs = [s]
                      , dRep = s
                      , dVars = [(v, n) | (v, n) <- vars, any (mentions n) (res : pts)]
                      , dParams = params
                      , dResult = res
                      }
    join' = fromMaybe Nothing
    -- HOST-3: the first group is the call's arguments; each later group is
    -- a function the call returns.
    callGroups (g : gs) ps r | g < length ps = let (now, rest) = splitAt g ps in (now, laterGroups gs rest r)
    callGroups _ ps r = (ps, r)
    laterGroups (g : gs) ps r | g < length ps = let (now, rest) = splitAt g ps in FunF now (laterGroups gs rest r)
    laterGroups _ ps r = FunF ps r
    mentions n t = case t of
      VarF (FV _ (CV c)) -> c == n
      UnkF (FV _ (CV c)) -> c == n
      _ -> any (mentions n) (childrenOf t)
    isFunction t = case t of
      FunT _ _ -> True
      _ -> False

-- | The record and `data` types a type names that the language generates.
generatedIn :: TypeF -> [TVar]
generatedIn t = case t of
  NamF _ (FV gv _) _ _ -> gv : concatMap generatedIn (childrenOf t)
  VariantF (FV gv _) _ _ -> gv : concatMap generatedIn (childrenOf t)
  EnumF (FV gv _) _ _ -> [gv]
  _ -> concatMap generatedIn (childrenOf t)

-- | Each quantified variable's spelling in a stub: its name, capitalized.
placeholderNames :: [TVar] -> [(TVar, Text)]
placeholderNames = go Set.empty
  where
    go _ [] = []
    go used (v : vs) =
      let base = capital (unTVar v)
          n = fromMaybe base (find (`Set.notMember` used) (base : [base <> T.pack (show i) | i <- [(1 :: Int) ..]]))
       in (v, n) : go (Set.insert n used) vs
    capital x = case T.uncons (T.filter (\c -> isAlphaNum c || c == '_') x) of
      Just (c, r) | isAlpha c -> T.cons (toUpper c) r
      _ -> "T"

-- | A sourced function's concrete type, with each quantified variable
-- spelled by its placeholder: a variable nothing determines has no native
-- form (POLY-6), so each is given one only while the stub is spelled.
concreteOf :: Lang -> SourceSig -> [(TVar, Text)] -> MorlocMonad (Either Text TypeF)
concreteOf lang s vars = do
  saved <- MM.gets stateConcreteTypedefs
  savedGeneral <- MM.gets stateGeneralTypedefs
  let entry n = [([], VarU (TV n), ArgDocAlias defaultValue, True, TypedefAlias)]
      extra = Map.fromList [(v, entry n) | (v, n) <- vars]
      extraGeneral = Map.fromList [(v, entry (unTVar v)) | (v, _) <- vars]
  MM.modify $ \st ->
    st
      { stateConcreteTypedefs = Map.insertWith Map.union lang extra saved
      , stateGeneralTypedefs = Map.union extraGeneral savedGeneral
      }
  r <-
    (Right <$> inferConcreteType lang (Idx (ssIndex s) (callType (ssType s))))
      `catchError` (return . Left . T.unwords . T.words . render . errorText)
  MM.modify (\st -> st {stateConcreteTypedefs = saved, stateGeneralTypedefs = savedGeneral})
  return r
  where
    errorText e = case e of
      Rejected _ m -> m
      EnvFailed m -> m
      Fault _ m -> m
    -- HOST-5: calling a host function forces its result, so the effect on
    -- the result of the source and of every function it takes or returns
    -- is absorbed into the call.
    callType t = case noEffect t of
      FunT ps r -> FunT (map inner ps) (inner (noEffect r))
      t' -> t'
    inner t = case t of
      FunT ps r -> FunT (map inner ps) (inner (noEffect r))
      AppT h as -> AppT h (map innerArg as)
      _ -> t
    innerArg a = case a of
      TyA x -> TyA (inner x)
      _ -> a
    noEffect (EffectT _ t) = noEffect t
    noEffect t = t

-- | A parameter's name: its docstring's name, its long flag, the record or
-- alias it holds, or its position.
paramName :: Scope -> Maybe ArgDocVars -> Maybe TypeU -> Int -> Text
paramName scope doc written i =
  fromMaybe ("x" <> T.pack (show i)) $
    listToMaybe . catMaybes $
      [ doc >>= docName >>= ident
      , doc >>= docArg >>= longFlag >>= ident . T.replace "-" "_"
      , written >>= typeHead >>= declaredName >>= ident . lowerFirst
      ]
  where
    longFlag (CliOptLong t) = Just t
    longFlag (CliOptBoth _ t) = Just t
    longFlag (CliOptShort _) = Nothing
    declaredName v = case Map.lookup v scope of
      Just entries | any (\(_, _, _, _, k) -> k /= TypedefPrimitive) entries -> Just (unTVar v)
      _ -> Nothing
    lowerFirst t = case T.uncons t of
      Just (c, r) -> T.cons (toLower c) r
      Nothing -> t
    ident t =
      let t' = T.map (\c -> if isAlphaNum c || c == '_' then c else '_') t
       in case T.uncons t' of
            Just (c, _) | isAlpha c || c == '_' -> Just t'
            _ -> Nothing

typeHead :: TypeU -> Maybe TVar
typeHead t = case t of
  VarU v -> Just v
  AppU h _ -> typeHead h
  NamU _ v _ _ -> Just v
  _ -> Nothing

uniqueNames :: Set.Set Text -> [Text] -> [Text]
uniqueNames kws = go Set.empty
  where
    go _ [] = []
    go used (n : ns) =
      let base = if Set.member n kws then n <> "_" else n
          n' = fromMaybe base (find (`Set.notMember` used) (base : [base <> T.pack (show i) | i <- [(2 :: Int) ..]]))
       in n' : go (Set.insert n' used) ns

keywords :: StubLang -> Set.Set Text
keywords l = Set.fromList $ case l of
  StubCpp ->
    [ "auto", "bool", "break", "case", "catch", "char", "class", "const", "continue", "default", "delete", "do"
    , "double", "else", "enum", "explicit", "extern", "false", "float", "for", "friend", "goto", "if", "inline"
    , "int", "long", "namespace", "new", "operator", "private", "protected", "public", "register", "return"
    , "short", "signed", "sizeof", "static", "struct", "switch", "template", "this", "throw", "true", "try"
    , "typedef", "typename", "union", "unsigned", "using", "virtual", "void", "volatile", "while", "and", "or"
    , "not", "xor", "std"
    ]
  StubRust ->
    [ "as", "break", "const", "continue", "crate", "else", "enum", "extern", "false", "fn", "for", "if", "impl"
    , "in", "let", "loop", "match", "mod", "move", "mut", "pub", "ref", "return", "self", "Self", "static"
    , "struct", "super", "trait", "true", "type", "unsafe", "use", "where", "while", "async", "await", "dyn"
    , "box", "yield", "try"
    ]
  StubPy ->
    [ "False", "None", "True", "and", "as", "assert", "async", "await", "break", "class", "continue", "def"
    , "del", "elif", "else", "except", "finally", "for", "from", "global", "if", "import", "in", "is"
    , "lambda", "nonlocal", "not", "or", "pass", "raise", "return", "try", "while", "with", "yield"
    ]
  StubR ->
    [ "if", "else", "repeat", "while", "function", "for", "next", "break", "TRUE", "FALSE", "NULL", "Inf"
    , "NaN", "NA", "in", "c", "t", "T", "F"
    ]

-- | The whole text of one stub file.
renderFile :: StubLang -> StubNative -> Scope -> Text -> [Decl] -> Text
renderFile sl native scope fileName decls =
  T.unlines $
    header
      <> includes
      <> [""]
      <> typeSection
      <> concatMap (\d -> [""] <> declText d) decls
  where
    cm = commentPrefix sl
    comment ls = [if T.null l then cm else cm <> " " <> l | l <- ls]
    usesInt = any (any mentionsInt . sigTypes) decls
    sigTypes d = [ssWritten s | s <- dSigs d]
    mentionsInt t = case t of
      VarU (TV "Int") -> True
      _ -> any mentionsInt (typeUChildren t)

    header =
      comment
        ( [ "Stubs written by `morloc stubs` for the functions this program sources"
          , "from " <> fileName <> ". Replace each body with the function's code; the"
          , "comments give what it must compute and the types it is given."
          , ""
          , "Rules for this file (morloc specification items in brackets):"
          ]
            <> concat [("  - " <> l) : map ("    " <>) ls | (l : ls) <- rules sl usesInt]
        )
        <> (if sl == StubCpp then ["#pragma once"] else [])

    includes = case sl of
      StubCpp ->
        map (\h -> "#include <" <> h <> ">") ["cstdint", "functional", "memory", "optional", "stdexcept", "string", "tuple", "variant", "vector"]
          <> ["#include \"mlccpptypes/prelude.hpp\""]
          <> ["#include \"mlc_arrow.hpp\"" | any (T.isInfixOf "mlc::ArrowTable") allSpelled]
          <> nub ["#include \"" <> T.pack (takeFileName h) <> "\"" | h <- nvHeaders native]
          <> ["#include <" <> h <> ">" | h <- cppHeaders]
      StubPy -> ["from " <> m <> " import " <> T.intercalate ", " ns | (m, ns) <- pyImports]
      _ -> []

    nodes = typeNodes (concat [dResult d : map pType (dParams d) | d <- decls])
    named = namedTypes scope (concat [ssWritten s : constraintTypes s | d <- decls, s <- dSigs d])
    constraintTypes _ = []

    cppHeaders = nub [h | gv <- Map.keys nodes, Just q <- [nvPublic native gv], Just h <- [cppHeaderOf q]]
    allSpelled = concat [nvSpell native (dResult d) : map (nvSpell native . pType) (dParams d) | d <- decls]
    cppHeaderOf q = case filter (not . T.null) (T.splitOn "::" q) of
      ("mlc" : "types" : rest@(_ : _ : _)) -> Just ("mlc/types/" <> T.intercalate "/" (init rest) <> ".hpp")
      _ -> Nothing
    pyImports =
      let qs = [q | gv <- Map.keys nodes, Just q <- [nvPublic native gv]]
          splitQ q = let (m, n) = T.breakOnEnd "." q in (T.dropEnd 1 m, n)
          pairs = [splitQ q | q <- qs, T.isInfixOf "." q]
       in Map.toList (Map.fromListWith (\a b -> b <> a) [(m, [n]) | (m, n) <- pairs])

    typeSection
      | null named = []
      | otherwise =
          comment ["Types used below", "----------------"]
            <> concat [comment ([""] <> morlocDefLines scope v <> nativeTypeLines sl native scope v (Map.lookup v nodes)) | v <- named]

    declText d = comment (declComment sl native d) <> declCode sl native fileName d

-- | The language's contract for sourced code, one rule per item.
rules :: StubLang -> Bool -> [[Text]]
rules sl usesInt = case sl of
  StubCpp ->
    [ ["Never change an argument: take each as T or const T&, never T& [CPP-1]."]
    , ["Return a value that owns its data, never a reference, pointer or view", "into an argument [CPP-2]."]
    , ["An argument may be read by several threads at once [CPP-5]."]
    , ["A `data` value's arms are shared and never changed; to change one,", "build a new arm [CPP-6]."]
    , ["The generated types below are included by the pool before this file;", "name each by its full path [GEN-4, GEN-6]."]
    ]
      <> [["morloc Int is C++ int, 32 bits [NUM-1]."] | usesInt]
  StubRust ->
    [ ["Never take &mut and never change an argument; a parameter of a type", "variable is &A even for a Copy type [RUST-1]."]
    , ["Return an owned value that borrows from no argument [RUST-2]."]
    , ["A parameter is T or &T, &str for a Str, Vec<A> or &[A] for a list,", "never &Vec<A> [RUST-5]."]
    , ["A function argument is any F: Fn(&A..) -> B [HOST-8]."]
    , ["This file is pasted into the pool crate's root: write no `use` and no", "inner attribute, and name each generated type by its full path [GEN-6]."]
    ]
      <> [["morloc Int is Rust i64 [NUM-1]."] | usesInt]
  StubPy ->
    [ ["Never change an argument in place: copy it first [PY-1]."]
    , ["A result may share objects with the arguments [PY-2]."]
    ]
  StubR ->
    [ ["Never change an argument by reference (environments, R6, data.table", "`:=`) [RLANG-1]."]
    ]

-- | The comment above one declaration.
declComment :: StubLang -> StubNative -> Decl -> [Text]
declComment sl native d =
  description
    <> [""]
    <> morlocLines
    <> paramLines
    <> resultLines
    <> exampleLines
  where
    s = dRep d
    (fdoc, rdoc) = case ssDocs s of
      ArgDocSig f _ r -> (f, r)
      _ -> (defaultValue, defaultValue)
    description = case docLines fdoc of
      [] -> [dName d <> ": no description given"]
      (l : ls) -> l : (if null ls then [] else "" : ls)
    sigLine x =
      unEVar (srcAlias (ssSource x)) <> " :: "
        <> constraintText x
        <> render (pretty (ssWritten x))
    constraintText x = case ssConstraints x of
      [] -> ""
      [c] -> render (pretty c) <> " => "
      cs -> "(" <> T.intercalate ", " (map (render . pretty) cs) <> ") => "
    morlocLines = case ssInstance s of
      Just (cls, method, _) ->
        [ "morloc: the method " <> unEVar method <> " of class " <> unClassName cls
            <> (if ssSpecialized s then ", at this instance's types:" else ", whose signature is"
               )
        , "  " <> unEVar method <> " :: " <> constraintText s <> render (pretty (ssWritten s))
        , "This declaration serves the instances:"
        ]
          <> nub ["  " <> unClassName c <> " " <> T.unwords (map (parensIf . pretty) hs) <> "  (morloc name " <> unEVar (srcAlias (ssSource x)) <> ")" | x <- dSigs d, Just (c, _, hs) <- [ssInstance x]]
          <> ( if ssSpecialized s
                 then ["A parameter of a class variable is a reference even for a Copy type [RUST-1]." | sl == StubRust]
                 else ["Its class variables are type parameters here [RUST-1]." | sl == StubRust]
             )
      Nothing ->
        ["morloc: " <> l | l <- nub (map sigLine (dSigs d))]
          <> case srcRsize (ssSource s) of
            [] -> []
            gs -> ["It is called in argument groups of " <> T.intercalate ", " (map (T.pack . show) gs) <> ", then the rest: it returns a function of the next group [HOST-3]."]
    parensIf x = let t = render x in if T.any (== ' ') t then "(" <> t <> ")" else t
    paramLines = case dParams d of
      [] -> []
      ps -> "Arguments:" : concatMap paramLine ps
    paramLine p =
      let w = maybe "" (\t -> " :: " <> render (pretty t)) (pWritten p)
          native' = if sl == StubRust && isFun (pType p) then "" else nvSpell native (pType p)
          nat = if T.null native' || native' == "?" then "" else "  [" <> langLabel sl <> ": " <> native' <> "]"
          docs = docLines (pDoc p)
          checks = [checkText c | c <- docChecks (pDoc p)]
       in ("  " <> pName p <> w <> nat) : map ("      " <>) (docs <> checks)
    resultLines =
      let w = case ssWritten s of
            FunU as r
              | length as > length (dParams d) -> FunU (drop (length (dParams d)) as) r
              | otherwise -> r
            t -> t
          native' = if sl == StubRust && isFun (dResult d) then "" else nvSpell native (dResult d)
          nat = if T.null native' || native' == "?" then "" else "  [" <> langLabel sl <> ": " <> native' <> "]"
          docs = docLines rdoc <> maybe [] (: []) (docReturn rdoc)
       in ("Returns :: " <> render (pretty w) <> nat) : map ("      " <>) docs
    exampleLines = case docEpilogues fdoc of
      [] -> []
      eps -> "" : "Examples:" : concatMap (map ("  " <>)) eps

checkText :: Check -> Text
checkText (CheckPath (PathPerm p)) = case p of
  "r" -> "A path that exists and is readable (@check.path r)."
  "w" -> "A writable path: a writable file, or a new file in a writable directory (@check.path w)."
  "x" -> "A path that does not exist yet, in a writable directory (@check.path x)."
  "rw" -> "A path that exists and is readable and writable (@check.path rw)."
  _ -> "@check.path " <> p

isFun :: TypeF -> Bool
isFun t = case t of
  FunF _ _ -> True
  _ -> False

-- | One declaration's code.
declCode :: StubLang -> StubNative -> Text -> Decl -> [Text]
declCode sl native fileName d = case sl of
  StubCpp ->
    let fparams = [(p, "F" <> T.pack (show i)) | (i, p) <- zip [(0 :: Int) ..] (dParams d), isFun (pType p)]
        -- A variable a call can deduce is one a non-function argument
        -- holds; one that is only a function argument's result is that
        -- function's result type, given as a default.
        deduced = Set.fromList [v | p <- dParams d, not (isFun (pType p)), v <- varsOf (pType p)]
        solve known [] = (known, [])
        solve known (v : vs)
          | Set.member v known = solve known vs
          | Just dflt <- listToMaybe [resultOf f as | (p, f) <- fparams, FunF as r <- [pType p], isVar v r, all (`Set.member` known) (concatMap varsOf as)] =
              let (known', rest) = solve (Set.insert v known) vs in (known', ("typename " <> v <> " = " <> dflt) : rest)
          | otherwise = solve known vs
        resultOf f as = "std::decay_t<std::invoke_result_t<const " <> f <> "&" <> T.concat [", const " <> spell a <> "&" | a <- as] <> ">>"
        (solved, defaults) = solve deduced (map snd (dVars d))
        resultVars = Set.fromList (varsOf (dResult d))
        plain = [v | (_, v) <- dVars d, Set.member v deduced || (Set.notMember v solved && Set.member v resultVars)]
        tparams = ["typename " <> v | v <- plain] <> ["typename " <> f | (_, f) <- fparams] <> defaults
        templ = if null tparams then [] else ["template <" <> T.intercalate ", " tparams <> ">"]
        param p = case lookup (pName p) [(pName q, f) | (q, f) <- fparams] of
          Just f -> "const " <> f <> "& " <> pName p
          Nothing ->
            let t = spell (pType p)
             in if nvByValue native (pType p) then t <> " " <> pName p else "const " <> t <> "& " <> pName p
        undeduced = [v | v <- plain, Set.notMember v solved]
        warnings = ["// " <> v <> " cannot be deduced from the arguments of a call; the pool calls this without template arguments." | v <- undeduced]
        (spaces, bare) = case T.splitOn "::" (dName d) of
          parts@(_ : _ : _) -> (T.intercalate "::" (init parts), last parts)
          _ -> ("", dName d)
        inSpace ls
          | T.null spaces = ls
          | otherwise = ["namespace " <> spaces <> " {"] <> ls <> ["}"]
     in inSpace $
          warnings
            <> templ
            <> [ "inline " <> spell (dResult d) <> " " <> bare <> "(" <> T.intercalate ", " (map param (dParams d)) <> ") {"
               , "    throw std::runtime_error(\"" <> message <> "\");"
               , "}"
               ]
  StubRust ->
    let fparams = [(p, "F" <> T.pack (show i)) | (i, p) <- zip [(0 :: Int) ..] (dParams d), isFun (pType p) || maybe False snd (pMask p)]
        bound p = case pType p of
          FunF as r -> "Fn(" <> T.intercalate ", " ["&" <> spell a | a <- as] <> ") -> " <> spell r
          t -> "Fn() -> " <> spell t
        generics = map snd (dVars d) <> [f <> ": " <> bound p | (p, f) <- fparams]
        gtext = if null generics then "" else "<" <> T.intercalate ", " generics <> ">"
        param p = pName p <> ": " <> case lookup (pName p) [(pName q, f) | (q, f) <- fparams] of
          Just f -> f
          Nothing -> rustParamType p
        rustParamType p
          | maybe (mentionsVar (pType p)) fst (pMask p) = "&" <> spell (pType p)
          | nvByValue native (pType p) = spell (pType p)
          | otherwise = borrowed (spell (pType p))
        borrowed t
          | t == "String" = "&str"
          | Just inner <- T.stripPrefix "Vec<" t >>= T.stripSuffix ">" = "&[" <> inner <> "]"
          | otherwise = "&" <> t
        (result, body) = case dResult d of
          FunF as r ->
            ( "impl Fn(" <> T.intercalate ", " ["&" <> spell a | a <- as] <> ") -> " <> spell r <> " + Send + Sync + 'static"
            , "move |" <> T.intercalate ", " ["_: &" <> spell a | a <- as] <> "| todo!(\"" <> message <> "\")"
            )
          r -> (spell r, "todo!(\"" <> message <> "\")")
     in [ "#[allow(unused_variables)]"
        , "pub fn " <> dName d <> gtext <> "(" <> T.intercalate ", " (map param (dParams d)) <> ") -> " <> result <> " {"
        , "    " <> body
        , "}"
        ]
  StubPy ->
    [ "def " <> dName d <> "(" <> T.intercalate ", " (map pName (dParams d)) <> "):"
    , "    raise NotImplementedError(\"" <> message <> "\")"
    ]
  StubR ->
    [ "`" <> dName d <> "` <- function(" <> T.intercalate ", " (map pName (dParams d)) <> ") {"
    , "  stop(\"" <> message <> "\")"
    , "}"
    ]
  where
    spell = nvSpell native
    message = "stub: " <> dName d <> " in " <> fileName <> " is not implemented"
    vars = Set.fromList (map snd (dVars d))
    varsOf t = case t of
      VarF (FV _ (CV c)) | Set.member c vars -> [c]
      UnkF (FV _ (CV c)) | Set.member c vars -> [c]
      _ -> concatMap varsOf (childrenOf t)
    isVar v t = case t of
      VarF (FV _ (CV c)) -> c == v
      UnkF (FV _ (CV c)) -> c == v
      _ -> False
    mentionsVar t = case t of
      VarF (FV _ (CV c)) -> Set.member c vars
      UnkF (FV _ (CV c)) -> Set.member c vars
      _ -> any mentionsVar (childrenOf t)

-- | The record and `data` types among a set of concrete types, each at its
-- first occurrence, with those their fields name.
typeNodes :: [TypeF] -> Map.Map TVar TypeF
typeNodes = foldl go Map.empty
  where
    go acc t = case t of
      NamF _ (FV gv _) _ _ -> visit acc gv t
      VariantF (FV gv _) _ _ -> visit acc gv t
      EnumF (FV gv _) _ _ -> visit acc gv t
      _ -> foldl go acc (childrenOf t)
    visit acc gv t
      | Map.member gv acc = acc
      | otherwise = foldl go (Map.insert gv t acc) (childrenOf t)

-- | The declared types a set of written types names, in first-use order,
-- with every type their definitions name in turn.
namedTypes :: Scope -> [TypeU] -> [TVar]
namedTypes scope ts0 = go Set.empty (concatMap names ts0)
  where
    go _ [] = []
    go seen (v : vs)
      | Set.member v seen = go seen vs
      | Just entries <- Map.lookup v scope
      , any declared entries =
          v : go (Set.insert v seen) (vs <> concatMap bodyNames entries)
      | otherwise = go (Set.insert v seen) vs
    declared (_, _, _, _, k) = k /= TypedefPrimitive
    bodyNames (_, body, _, _, _) = case dataBodyCtors body of
      Just cs -> concatMap names (concatMap snd cs)
      Nothing -> names body
    names t = case t of
      VarU v -> [v]
      AppU h as -> names h <> concatMap names as
      NamU _ v ps fs -> v : concatMap names ps <> concatMap (names . snd) fs
      _ -> concatMap names (typeUChildren t)

-- | A declared type as morloc writes it, with its docstrings.
morlocDefLines :: Scope -> TVar -> [Text]
morlocDefLines scope v = case Map.lookup v scope >>= listToMaybe of
  Nothing -> [unTVar v]
  Just (ps, body, doc, _, kind) ->
    let params = T.unwords ([unTVar v] <> [unTVar p | Left (p, _) <- ps])
        typeDoc = case doc of
          ArgDocRec d _ -> docLines d
          ArgDocAlias d -> docLines d
          ArgDocData d _ -> docLines d
          ArgDocSig d _ _ -> docLines d
        heading = case typeDoc of
          [] -> [unTVar v]
          (l : ls) -> (unTVar v <> ": " <> l) : map ("  " <>) ls
        definition = case (kind, body, dataBodyCtors body) of
          (_, _, Just cs) ->
            let ctorDocs = case doc of
                  ArgDocData _ ds -> ds
                  _ -> []
                ctorText = case dataBody body of
                  Just (DataAlphabet ss) -> [c <> " " <> symbolText b | (c, b) <- ss]
                  _ -> [T.unwords (c : map (parensIf . pretty) fs) | (c, fs) <- cs]
             in ("  morloc: data " <> params <> " = " <> T.intercalate " | " ctorText)
                  : concat [ ("    " <> c <> ": " <> l) : map ("      " <>) ls | (c, d) <- ctorDocs, (l : ls) <- [docLines d]]
          (_, NamU _ _ _ fs, _) ->
            let fieldDocs = case doc of
                  ArgDocRec _ ds -> ds
                  _ -> []
             in ("  morloc: record " <> params <> " where")
                  : concat
                    [ ("    " <> unKey k <> " :: " <> render (pretty t) <> maybe "" ("  -- " <>) (listToMaybe ls)) : map ("        -- " <>) (drop 1 ls)
                    | (k, t) <- fs
                    , let ls = maybe [] docLines (lookup k fieldDocs)
                    ]
          (TypedefNewtype, _, _) -> ["  morloc: newtype " <> params <> " = " <> render (pretty body)]
          _ -> ["  morloc: type " <> params <> " = " <> render (pretty body)]
     in heading <> definition
  where
    parensIf x = let t = render x in if T.any (== ' ') t then "(" <> t <> ")" else t

-- | An alphabet symbol as a character literal (LIT-7).
symbolText :: Word8 -> Text
symbolText b
  | b >= 0x20 && b < 0x7F && b /= 0x27 && b /= 0x5C = "'" <> T.singleton (toEnum (fromIntegral b)) <> "'"
  | otherwise = "'\\x" <> T.pack [hexDigit (b `div` 16), hexDigit (b `mod` 16)] <> "'"
  where
    hexDigit d = if d < 10 then toEnum (fromIntegral d + 48) else toEnum (fromIntegral d + 55)

-- | A type's native form in the stub's language, and how to read and build
-- its values, as the language's specification items give them.
nativeTypeLines :: StubLang -> StubNative -> Scope -> TVar -> Maybe TypeF -> [Text]
nativeTypeLines sl native scope v node = case node of
  Nothing -> []
  Just t -> case sl of
    StubCpp -> cpp t
    StubRust -> rust t
    StubPy -> py t
    StubR -> r t
  where
    spell = nvSpell native
    public = nvPublic native v
    ctorNames = maybe [] (map fst . snd) (dataDeclOfName scope v)
    -- an alphabet's constructors with their symbols (SUM-8)
    symbols = dataSymbolsOfName scope v
    symText = symbolText
    onlySymbols = "    a value is one of these symbols; any other byte is refused where it leaves the pool [WIRE-15]"
    -- the namespace of a C++ alphabet's constants, beside its alias (GEN-15)
    cppConstNs q =
      let (pre, leaf) = T.breakOnEnd "::" q
       in pre <> CP.alphabetNamespace leaf
    mapped t = ["  " <> langLabel sl <> ": " <> spell t <> ", a type the program maps; its definition is yours"]

    cpp t = case (t, public) of
      (NamF _ _ _ fs, Just q)
        | nvHandle native v ->
            [ "  C++: " <> q <> ", a handle to shared fields that never change [CPP-6]:"
            , "    struct " <> q <> "_fields { " <> cppFields fs <> " };"
            , "    read x->field for a value x; build " <> q <> "(" <> q <> "_fields{...}) or " <> q <> "{{...}}"
            ]
        | otherwise ->
            [ "  C++: struct " <> q <> " { " <> cppFields fs <> " };"
            , "    build " <> q <> "{...}, fields in declaration order"
            ]
      (VariantF _ _ arms, Just q) ->
        [ "  C++: struct " <> q <> " { std::variant<" <> T.intercalate ", " ["std::shared_ptr<const " <> q <> "_" <> c <> ">" | (c, _) <- arms] <> "> v; };"
        ]
          <> ["    struct " <> q <> "_" <> c <> " { " <> T.unwords [spell ft <> " f" <> T.pack (show i) <> ";" | (i, ft) <- zip [(0 :: Int) ..] fts] <> " };" | (c, fts) <- arms]
          <> [ "    x.v.index() is the constructor's position in the declaration: " <> T.intercalate ", " [T.pack (show i) <> " " <> c | (i, (c, _)) <- zip [(0 :: Int) ..] arms]
             , "    read " <> T.intercalate "; " ["std::get<" <> T.pack (show i) <> ">(x.v)->f0" <> (if length fts > 1 then " .. f" <> T.pack (show (length fts - 1)) else "") <> " for " <> c | (i, (c, fts)) <- zip [(0 :: Int) ..] arms, not (null fts)]
             , "    build " <> q <> "{std::make_shared<" <> q <> "_C>(" <> q <> "_C{...})} for constructor C [CPP-6]"
             ]
      (EnumF {}, Just q) -> case symbols of
        Just ss ->
          [ "  C++: " <> q <> ", an alias of uint8_t; a value is its symbol's byte, a [" <> unTVar v <> "] a std::vector of them [GEN-15]"
          , "    constants in namespace " <> cppConstNs q <> ": " <> T.intercalate ", " [c <> " " <> symText b | (c, b) <- ss]
          , "    taken by value; test x == " <> cppConstNs q <> "::" <> maybe "C" fst (listToMaybe ss)
          , "    " <> cppConstNs q <> "::first_bad(p, n) is the position of the first of n bytes that is not a symbol, or n"
          , onlySymbols
          ]
        Nothing ->
          [ "  C++: enum class " <> q <> " : uint8_t { " <> T.intercalate ", " ctorNames <> " };"
          , "    taken by value; write " <> q <> "::" <> fromMaybe "C" (listToMaybe ctorNames)
          ]
      _ -> mapped t
    cppFields fs = T.unwords [spell ft <> " " <> unKey k <> ";" | (k, ft) <- fs]

    rust t = case (t, public) of
      (NamF _ _ _ fs, Just q)
        | nvHandle native v ->
            [ "  Rust: " <> q <> ", a shared handle that derefs to its fields [GEN-1]:"
            , "    pub struct " <> q <> "Fields { " <> rustFields fs <> " }"
            , "    read x.field for a value x; build " <> q <> "::new(" <> q <> "Fields { .. })"
            ]
        | otherwise ->
            [ "  Rust: pub struct " <> q <> " { " <> rustFields fs <> " }"
            , "    derives Clone, Debug, PartialEq, Default"
            ]
      (VariantF _ _ arms, Just q) ->
        [ "  Rust: pub enum " <> q <> " { " <> T.unwords [c <> (if null fts then "," else "(" <> armPath q c <> "),") | (c, fts) <- arms] <> " }"
        ]
          <> ["    " <> armPath q c <> " is crate::mlc::Node<(" <> T.intercalate ", " (map spell fts) <> ",)>" | (c, fts) <- arms, not (null fts)]
          <> [ "    an arm derefs to its tuple of fields: match x { " <> T.intercalate ", " [q <> "::" <> c <> (if null fts then "" else "(a)") <> " => .." | (c, fts) <- arms] <> " }, then a.0, a.1"
             , "    build " <> q <> "::C(" <> armPath q "C" <> "::new((..))) or (..).into() for constructor C [GEN-6]"
             ]
      (EnumF {}, Just q) -> case symbols of
        Just ss ->
          [ "  Rust: #[repr(u8)] pub enum " <> q <> " { " <> T.intercalate ", " [c <> " = b" <> symText b | (c, b) <- ss] <> " }, Copy"
          , "    " <> q <> "::as_bytes(&[" <> q <> "]) -> &[u8] and " <> q <> "::from_bytes(&[u8]) -> Result<&[" <> q <> "], usize>, neither copies [GEN-15]"
          , onlySymbols
          ]
        Nothing ->
          [ "  Rust: #[repr(u8)] pub enum " <> q <> " { " <> T.intercalate ", " ctorNames <> " }, Copy"
          ]
      _ -> mapped t
    armPath q c = q <> "_" <> c
    rustFields fs = T.intercalate ", " ["pub " <> unKey k <> ": " <> spell ft | (k, ft) <- fs]

    py t = case t of
      NamF _ _ _ fs -> case (nvPyKind native v, public) of
        (Just kind, Just q) ->
          [ "  Python: class " <> q <> " (" <> kind <> "), fields " <> T.intercalate ", " [unKey k | (k, _) <- fs]
          , "    read p.field or p[\"field\"]; build " <> pyName q <> "(field=..., ...) [GEN-11]"
          ]
        _ -> ["  Python: a dict with keys " <> T.intercalate ", " ["\"" <> unKey k <> "\"" | (k, _) <- fs]]
      VariantF _ _ arms -> case public of
        Just q ->
          [ "  Python: class " <> q <> "; constructor C is " <> pyName q <> ".C(f0, ...) [GEN-12]"
          , "    " <> T.intercalate ", " [pyName q <> "." <> c <> "(" <> T.intercalate ", " ["f" <> T.pack (show i) | i <- [0 .. length fts - 1]] <> ")" | (c, fts) <- arms]
          , "    a value is an instance of exactly its constructor's class: test isinstance(x, " <> pyName q <> ".C), read x.f0, x.f1"
          ]
        Nothing -> []
      EnumF {} -> case (public, symbols) of
        (Just q, Just ss) ->
          [ "  Python: enum.Enum " <> q <> ", members " <> T.intercalate ", " [pyName q <> "." <> c | (c, _) <- ss] <> ", each valued its symbol's byte [GEN-12]"
          , "    a [" <> unTVar v <> "] is a list of members; a bytes, bytearray or numpy uint8 array may be returned for one [GEN-15]"
          , onlySymbols
          ]
        (Just q, Nothing) -> ["  Python: enum.Enum " <> q <> ", members " <> T.intercalate ", " [pyName q <> "." <> c | c <- ctorNames] <> " [GEN-12]"]
        _ -> []
      _ -> []
    pyName q = snd (T.breakOnEnd "." q)

    r t = case t of
      NamF _ _ _ fs -> ["  R: a named list, list(" <> T.intercalate ", " [unKey k <> " = ..." | (k, _) <- fs] <> ")"]
      EnumF {} | Just _ <- symbols ->
        [ "  R: a raw of length one; a [" <> unTVar v <> "] is a raw vector of the symbols [GEN-15]"
        , onlySymbols
        ]
      _ -> []
