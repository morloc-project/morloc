{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.TypeNames
Description : Resolve every written type name to the declaration it denotes
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A type name is resolved where it is written: in the module's own
declarations and the type names it imports. Each declaration gets one
program-wide name, its bare name unless another module declares a type of
the same name, in which case each such declaration is qualified by its
module (@lib.P@). After this pass every type name in the program denotes
exactly one declaration, wherever the type is later used.

Names the compiler itself defines ('reservedTypeNames') are global and need
no declaration.
-}
module Morloc.Frontend.TypeNames
  ( resolveTypeNames
  , reservedTypeNames
  , isReservedTypeName
  , homePath
  , packageOf
  ) where

import qualified Data.Set as Set
import Morloc.Module (readPackageYamlIO)
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath (addTrailingPathSeparator, makeRelative, splitDirectories, takeDirectory)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Morloc.Data.DAG as DAG
import Morloc.Data.Doc
import Morloc.Data.Map (Map)
import qualified Morloc.Data.Map as Map
import Morloc.Frontend.Namespace
import qualified Morloc.Monad as MM
import Morloc.Typecheck.Internal (traverseTypeUChildren)

-- | Type names the compiler defines and refers to by name.
reservedTypeNames :: Set.Set Text
reservedTypeNames =
  Set.fromList
    [ "Unit", "Real", "F32", "F64", "Int", "I8", "I16", "I32", "I64"
    , "U8", "UInt", "U16", "U32", "U64", "Bool", "Str", "List", "Optional"
    , "Vector", "Matrix", "Table", "ArrowTable", "Record", "Rec"
    , "IFile", "IStream", "OStream", "Cell", "Collect", "Try", "Closure"
    , "PatternChain", "PatternAccessible"
    , "Keys", "ListToSet", "Size", "ProjectField", "Singleton", "Restrict"
    ]

isReservedTypeName :: Text -> Bool
isReservedTypeName t =
  Set.member t reservedTypeNames || isTupleName t || numbered "Tensor"
  where
    numbered p = case T.stripPrefix p t of
      Just n -> not (T.null n) && T.all (`elem` ['0' .. '9']) n
      Nothing -> False

-- | What a written name resolves to in one module.
data Binding
  = Bound TVar
  | Ambiguous [TVar]

-- | Rewrite every written type name to the name of the declaration it
-- denotes, and the type edges of the module graph with it.
resolveTypeNames ::
  DAG MVar [AliasedSymbol] ExprI ->
  MorlocMonad (DAG MVar [AliasedSymbol] ExprI)
resolveTypeNames d = do
  let declaring = Map.fromListWith Set.union
        [ (n, Set.singleton m) | (m, (e, _)) <- Map.toList d, TV n <- localTypes e ]
      canonical m (TV n)
        | isReservedTypeName n = TV n
        | maybe 0 Set.size (Map.lookup n declaring) <= 1 = TV n
        | otherwise = TV (qualifier m <> "." <> n)
      -- A local module's key carries the leading dot of its import; it is
      -- dropped unless another module's key differs from it only by that.
      bare m = T.dropWhile (== '.') (unMVar m)
      qualifier m
        | length [k | k <- Map.keys d, bare k == bare m] > 1 = unMVar m
        | otherwise = bare m
  srcMap <- MM.gets stateSourceMap
  library <- MM.asks configLibrary
  projectRoot <- MM.gets stateProjectRoot
  packages <-
    fmap Map.fromList $
      mapM
        (\(m, (ExprI i _, _)) -> MM.liftIO (packageOf library projectRoot (Map.lookup i srcMap >>= srcLocPath)) >>= either MM.throwRejected (return . (,) m))
        (Map.toList d)
  let homes =
        Map.fromList
          [ (canonical m v, TypeHome (homePath (Map.findWithDefault Nothing m packages) m) n)
          | (m, (e, _)) <- Map.toList d
          , v@(TV n) <- localTypes e
          , not (isReservedTypeName n)
          ]
  -- Two modules whose generated types share one module path (`geo-util`
  -- and `geo_util`) and declare a type of one name would generate one name
  -- for two types (GEN-5).
  let namesAt =
        Map.fromListWith Set.union
          [ ((homePath (Map.findWithDefault Nothing m packages) m, n), Set.singleton m)
          | (m, (e, _)) <- Map.toList d
          , TV n <- localTypes e
          , not (isReservedTypeName n)
          ]
  case [(path, n, Set.toList ms) | ((path, n), ms) <- Map.toList namesAt, Set.size ms > 1] of
    (path, n, ms) : _ ->
      let named m = pretty (T.dropWhile (== '.') (unMVar m)) <> "." <> pretty n
       in MM.throwRejected $
            "The public name" <+> pretty (T.intercalate "." (path <> [n]))
              <+> "would name both" <+> hsep (punctuate " and" (map named ms))
              <> ", whose modules hold their generated types under one path; rename one of them"
    [] -> return ()
  MM.modify' $ \s -> s {stateTypeHomes = homes, stateModulePackages = Map.mapMaybe id packages}
  result <- DAG.synthesize (resolveModule canonical) rewriteEdge d
  case result of
    Nothing -> MM.throwCompilerBug "the module graph has a cycle after loading"
    Just d' -> return (DAG.mapNode fst d')
  where
    rewriteEdge ::
      [AliasedSymbol] ->
      (ExprI, Map TVar Binding) ->
      (ExprI, Map TVar Binding) ->
      MorlocMonad [AliasedSymbol]
    rewriteEdge syms _ (_, childNames) = return (map f syms)
      where
        f (AliasedType src _) = case Map.lookup src childNames of
          Just (Bound c) -> AliasedType c c
          _ -> AliasedType src src
        f s = s

resolveModule ::
  (MVar -> TVar -> TVar) ->
  MVar ->
  ExprI ->
  [(MVar, [AliasedSymbol], (ExprI, Map TVar Binding))] ->
  MorlocMonad (ExprI, Map TVar Binding)
resolveModule canonical m e children = do
  let locals = localTypes e
      localMap = Map.fromList [(v, canonical m v) | v <- locals]
      imported =
        Map.fromListWith (<>)
          [ (alias, [c])
          | (_, syms, (_, childNames)) <- children
          , AliasedType src alias <- syms
          , c <- case Map.lookup src childNames of
              Just (Bound c) -> [c]
              Just (Ambiguous cs) -> cs
              Nothing -> [src | isReservedTypeName (unTVar src)]
          ]
  mapM_ (checkExplicitImport localMap) (explicitTypeImports e)
  let importedBindings = Map.map (binding . Set.toList . Set.fromList) imported
      names = Map.union (Map.map Bound localMap) importedBindings
      -- a class under a namespace, by its qualified name (MOD-20)
      classes =
        Map.fromList
          [ (alias, orig)
          | (_, syms, _) <- children
          , AliasedClass orig alias <- syms
          , orig /= alias
          ]
      bareClasses =
        Set.fromList ([orig | (_, syms, _) <- children, AliasedClass orig alias <- syms, orig == alias] <> localClasses e)
      qualifiedOnly =
        Map.fromList [(orig, alias) | (alias, orig) <- Map.toList classes, not (Set.member orig bareClasses)]
  e' <- rewriteExpr m (moduleNamespaces e) classes bareClasses qualifiedOnly names e
  return (e', names)
  where
    binding [c] = Bound c
    binding cs = Ambiguous cs

    checkExplicitImport :: Map TVar TVar -> (Int, TVar, MVar) -> MorlocMonad ()
    checkExplicitImport localMap (i, alias, from)
      | Just c <- Map.lookup alias localMap
      , not (isReservedTypeName (unTVar c)) =
          MM.throwSourcedError i $
            "Module" <+> squotes (pretty m) <+> "imports the type"
              <+> squotes (pretty alias) <+> "from" <+> squotes (pretty from)
              <+> "and also declares a type of that name; remove the import or rename one of them"
      | otherwise = return ()

-- | A module's path below the generated-type prefix (GEN-4), given the key
-- of the package its file belongs to. Components split at @.@ and @-@
-- becomes @_@; installed names hold no @_@, so the mapping is one to one for
-- them. A stdlib module's path starts with its name; a module of library @l@
-- is placed under @_lib@ and @l@. A package's local submodule (@.lib.x@) is
-- placed under the package, so its path is the same while the package is
-- developed and once it is installed. A module of no library (a script, a
-- program's package, their local imports) goes under @_local@. No name
-- produces a component starting with @_@.
homePath :: Maybe Text -> MVar -> [Text]
homePath package (MV name) = case package of
  Just p
    | T.isPrefixOf "." name -> keyParts p <> parts (T.dropWhile (== '.') name)
    -- the package's own module, built where it is developed, keyed by its
    -- header: placed as it is once installed
    | [l, pn] <- T.splitOn "/" p
    , not ("/" `T.isInfixOf` name)
    , T.takeWhile (/= '.') name == pn ->
        keyParts (l <> "/" <> name)
    | otherwise -> keyParts name
  Nothing -> "_local" : parts (T.dropWhile (== '.') name)
  where
    parts = map (T.replace "-" "_") . filter (not . T.null) . T.splitOn "."
    keyParts k = case T.splitOn "/" k of
      [l, rest] -> ["_lib", T.replace "-" "_" l] <> parts rest
      _ -> parts k

-- | The key of the package a module file belongs to (@name@ for stdlib,
-- else @library/name@): that of the nearest @package.yaml@ in its directory
-- or above it, searching no higher than the module plane (for an installed
-- module) or the project root (for any other). An installed package is
-- named by its place in the plane (PKG-3); any other by its @library@ and
-- @name@. Nothing when there is none, or it names no library and name. A
-- package.yaml that cannot be read is a refusal naming it.
packageOf :: Path -> Maybe Path -> Maybe Path -> IO (Either MDoc (Maybe Text))
packageOf _ _ Nothing = return (Right Nothing)
packageOf library projectRoot (Just file0) = do
  -- An implicit main module has no file of its own; it is the entry file,
  -- in the project root.
  file <- case (file0, projectRoot) of
    ("", Just root) -> makeAbsolute (root </> "main.loc")
    ("", Nothing) -> makeAbsolute "main.loc"
    _ -> makeAbsolute file0
  lib <- makeAbsolute library
  root <- traverse makeAbsolute projectRoot
  let limit
        | addTrailingPathSeparator lib `isPrefixOf` file = Just lib
        | otherwise = root
      within dir = maybe False (\l -> addTrailingPathSeparator l `isPrefixOf` addTrailingPathSeparator dir) limit
      go dir
        | not (within dir) = return (Right Nothing)
        | otherwise = do
            let f = dir </> "package.yaml"
            found <- doesFileExist f
            if found
              then do
                let installed = case splitDirectories (makeRelative lib dir) of
                      [l, n] | addTrailingPathSeparator lib `isPrefixOf` addTrailingPathSeparator dir -> Just (key (T.pack l) (T.pack n))
                      _ -> Nothing
                case installed of
                  Just k -> return (Right (Just k))
                  Nothing -> do
                    meta <- readPackageYamlIO f
                    return $ case meta of
                      Left e -> Left e
                      Right m
                        | not (T.null (packageName m)), Just l <- packageLibrary m -> Right (Just (key l (packageName m)))
                        | otherwise -> Right Nothing
              else if takeDirectory dir == dir then return (Right Nothing) else go (takeDirectory dir)
  go (takeDirectory file)
  where
    key l n
      | l == "std" = n
      | otherwise = l <> "/" <> n

-- | The general types a module declares.
localTypes :: ExprI -> [TVar]
localTypes (ExprI _ (ModE _ es)) = concatMap localTypes es
localTypes (ExprI _ (TypE (ExprTypeE Nothing v _ _ _ _))) = [v]
localTypes _ = []

-- | Type names a module imports through an include list, as the module
-- writes them.
explicitTypeImports :: ExprI -> [(Int, TVar, MVar)]
explicitTypeImports (ExprI _ (ModE _ es)) = concatMap explicitTypeImports es
explicitTypeImports (ExprI i (ImpE (Import from (Just items) _ ns))) =
  [(i, maybe alias (\(EV n) -> TV (n <> "." <> unTVar alias)) ns, from) | AliasedType _ alias <- items]
explicitTypeImports _ = []

-- | The classes a module declares.
localClasses :: ExprI -> [ClassName]
localClasses (ExprI _ (ModE _ es)) = concatMap localClasses es
localClasses (ExprI _ (ClsE (Typeclass _ cls _ _))) = [cls]
localClasses _ = []

-- | The namespaces a module's imports declare.
moduleNamespaces :: ExprI -> Set.Set Text
moduleNamespaces (ExprI _ (ModE _ es)) = Set.unions (map moduleNamespaces es)
moduleNamespaces (ExprI _ (ImpE (Import _ _ _ (Just (EV n))))) = Set.singleton n
moduleNamespaces _ = Set.empty

-- | The qualifier of a qualified name (`M` of `M.T`).
qualifierOf :: Text -> Maybe Text
qualifierOf n = case T.breakOn "." n of
  (q, rest) | not (T.null rest), not (T.null q) -> Just q
  _ -> Nothing

notAliasError :: Int -> Text -> Text -> MorlocMonad a
notAliasError i q n =
  MM.throwSourcedError i $
    squotes (pretty q) <+> "is not a namespace alias of any import in this module (in"
      <+> squotes (pretty n) <> ")"

isTypeName :: TVar -> Bool
isTypeName (TV t) = maybe False (isUpper . fst) (T.uncons t)

rewriteExpr ::
  MVar ->
  Set.Set Text ->
  Map ClassName ClassName ->
  Set.Set ClassName ->
  Map ClassName ClassName ->
  Map TVar Binding ->
  ExprI ->
  MorlocMonad ExprI
rewriteExpr m namespaces classes bareClasses qualifiedOnly names = go
  where
    -- A qualified class name is the class it names; a bare one must be
    -- declared in the module or imported plainly (CLS-24).
    resolveClass :: Int -> ClassName -> MorlocMonad ClassName
    resolveClass i cls@(ClassName n) = case qualifierOf n of
      Nothing
        | Set.member cls bareClasses -> return cls
        | Just alias <- Map.lookup cls qualifiedOnly ->
            MM.throwSourcedError i $
              "The class" <+> squotes (pretty n) <+> "is in scope in module" <+> squotes (pretty m)
                <+> "only as" <+> squotes (pretty alias)
        | otherwise ->
            MM.throwSourcedError i $
              "The class" <+> squotes (pretty n) <+> "is not declared or imported in module"
                <+> squotes (pretty m)
      Just q
        | not (Set.member q namespaces) -> notAliasError i q n
        | otherwise -> case Map.lookup cls classes of
            Just orig -> return orig
            Nothing ->
              MM.throwSourcedError i $
                "No class" <+> squotes (pretty n) <+> "is imported into module" <+> squotes (pretty m)

    resolveName :: Int -> TVar -> MorlocMonad TVar
    resolveName i v = case Map.lookup v names of
      Just (Bound c) -> return c
      Just (Ambiguous cs) ->
        MM.throwSourcedError i $
          "The type name" <+> squotes (pretty v) <+> "is ambiguous in module"
            <+> squotes (pretty m) <> "; it is imported as" <+> hsep (punctuate "," (map (squotes . pretty) cs))
      Nothing
        | isReservedTypeName (unTVar v) -> return v
        | Just q <- qualifierOf (unTVar v)
        , not (Set.member q namespaces) ->
            notAliasError i q (unTVar v)
        | otherwise ->
            MM.throwSourcedError i $
              "The type" <+> squotes (pretty v) <+> "is not declared or imported in module"
                <+> squotes (pretty m)

    -- a general type: every capitalized name is a type name
    typ :: Int -> TypeU -> MorlocMonad TypeU
    typ i t = case t of
      VarU v | isTypeName v -> VarU <$> resolveName i v
      AppU h ts -> AppU <$> typ i h <*> mapM (typ i) ts
      _ -> traverseTypeUChildren (typ i) t

    -- A record's body carries the record's name, or, in the constructor
    -- form (@record Foo = Bar {...}@), the constructor's.
    renameOwn :: TVar -> TVar -> TypeU -> TypeU
    renameOwn v v' (NamU o n ps rs) | n == v = NamU o v' ps rs
    renameOwn _ _ t = t

    -- the body of a language form whose head is the language's own name
    terminal :: Int -> TVar -> TVar -> TypeU -> MorlocMonad TypeU
    terminal i v v' t = case t of
      VarU _ -> return t
      AppU h ts -> AppU h <$> mapM (typ i) ts
      NamU o n ps rs -> do
        ps' <- mapM (typ i) ps
        rs' <- mapM (\(k, x) -> (,) k <$> typ i x) rs
        return (renameOwn v v' (NamU o n ps' rs'))
      _ -> typ i t

    param :: Int -> Either (TVar, Kind) TypeU -> MorlocMonad (Either (TVar, Kind) TypeU)
    param _ p@(Left _) = return p
    param i (Right t) = Right <$> typ i t

    constraint :: Int -> Constraint -> MorlocMonad Constraint
    constraint i (Constraint cls ts) = Constraint <$> resolveClass i cls <*> mapM (typ i) ts
    constraint i (CMember a s) = CMember <$> typ i a <*> typ i s
    constraint i (CSubset a b) = CSubset <$> typ i a <*> typ i b
    constraint i (CDisjoint a b) = CDisjoint <$> typ i a <*> typ i b

    resolveEType :: Int -> EType -> MorlocMonad EType
    resolveEType i et = do
      t' <- typ i (etype et)
      cs' <- mapM (constraint i) (Set.toList (econs et))
      return et {etype = t', econs = Set.fromList cs'}

    go :: ExprI -> MorlocMonad ExprI
    go (ExprI i x) = ExprI i <$> case x of
      ModE mv es -> ModE mv <$> mapM go es
      SigE (Signature v l et) -> SigE . Signature v l <$> resolveEType i et
      TypE (ExprTypeE Nothing v ps t doc k) -> do
        v' <- resolveName i v
        ps' <- mapM (param i) ps
        t' <- typ i t
        return (TypE (ExprTypeE Nothing v' ps' (renameOwn v v' t') doc k))
      TypE (ExprTypeE form@(Just (_, isTerminal)) v ps t doc k) -> do
        v' <- resolveName i v
        ps' <- mapM (param i) ps
        t' <- if isTerminal then terminal i v v' t else typ i t
        return (TypE (ExprTypeE form v' ps' t' doc k))
      AnnE e t -> AnnE <$> go e <*> typ i t
      -- An instance the compiler derives names its class itself, and Link
      -- reports a deriving clause whose class is not in scope.
      IstE Derived cls ctx ts es ->
        IstE Derived cls <$> mapM (constraint i) ctx <*> mapM (typ i) ts <*> mapM go es
      IstE o cls ctx ts es ->
        IstE o <$> resolveClass i cls <*> mapM (constraint i) ctx <*> mapM (typ i) ts <*> mapM go es
      ClsE (Typeclass cs cls vs sigs) ->
        ClsE <$> (Typeclass <$> mapM (constraint i) cs <*> pure cls <*> pure vs
                   <*> mapM (\(Signature v l et) -> Signature v l <$> resolveEType i et) sigs)
      ConE t n k es -> ConE <$> resolveName i t <*> pure n <*> pure k <*> mapM go es
      ExpE ex -> return (ExpE ex)
      AssE v e es -> AssE v <$> go e <*> mapM go es
      LamE vs e -> LamE vs <$> go e
      AppE e es -> AppE <$> go e <*> mapM go es
      LstE es -> LstE <$> mapM go es
      TupE es -> TupE <$> mapM go es
      NamE rs -> NamE <$> mapM (\(k, e) -> (,) k <$> go e) rs
      LetE bs e -> LetE <$> mapM (\(v, b) -> (,) v <$> go b) bs <*> go e
      IfE c t f -> IfE <$> go c <*> go t <*> go f
      DoBlockE e -> DoBlockE <$> go e
      EvalE e -> EvalE <$> go e
      IntrinsicE intr es -> IntrinsicE intr <$> mapM go es
      BopE a j op b -> BopE <$> go a <*> pure j <*> pure op <*> go b
      ParenE e -> ParenE <$> go e
      _ -> return x
