{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Listing
Description : The interface of a module, as `morloc list` prints it
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Parses a module with its imports resolved and collects what an importer of
it sees, one 'Entry' per row (model/language/listing.md), together with the
implementations its package gives.
-}
module Morloc.Listing
  ( Entry (..)
  , Interface (..)
  , moduleInterface
  , oneLine
  , sanitize
  , firstProse
  ) where

import Control.Monad.Except (catchError, throwError)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as JSON
import Data.Char (isAlpha)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Control.Exception (SomeException, try)
import qualified Morloc.Data.DAG as DAG
import Morloc.Data.Doc
import qualified Morloc.Frontend.API as F
import Morloc.Frontend.Namespace
import Morloc.Frontend.Restructure (resolveOperators)
import qualified Morloc.Monad as MM
import Morloc.Typecheck.Internal (isAtomicType, prettySignature, prettyTypeU)
import System.Directory (canonicalizePath, makeAbsolute)
import System.FilePath (makeRelative, splitDirectories, takeDirectory)

-- | One thing a module offers, or one implementation its package gives.
data Entry = Entry
  { entryKind :: T.Text
  , entryName :: T.Text
  , entryDecl :: T.Text
  , entryDoc :: [T.Text]
  -- ^ the whole docstring's prose
  , entryModule :: T.Text
  -- ^ the module that declares it
  , entryFile :: Maybe FilePath
  , entryLine :: Maybe Int
  , entryCode :: [T.Text]
  -- ^ the source text of the declaration
  , entryTarget :: Maybe (FilePath, T.Text)
  -- ^ the declaration a term or method is, or the one an implementation
  -- implements: the file holding its signature and its name there
  , entryLang :: Maybe T.Text
  , entryPath :: Maybe FilePath
  -- ^ the absolute path of a sourced file
  , entryForeign :: Maybe T.Text
  , entryRow :: Bool
  -- ^ False for an implementation written in morloc, which has no row
  , entryOrigin :: T.Text
  -- ^ "declared" in the module's own package, "implemented" by it without
  -- being declared there, or "imported" (LIST-26)
  , entryPage :: Maybe T.Text
  -- ^ the line a module page shows for it, if any (LIST-22)
  , entryParts :: [(T.Text, T.Text, T.Text)]
  -- ^ a record's fields or a data type's constructors: name, type or
  -- fields, and the first line of its docstring (LIST-15)
  }
  deriving (Show, Eq)

data Interface = Interface
  { ifaceDoc :: [T.Text]
  -- ^ the module's docstring
  , ifaceEntries :: [Entry]
  , ifaceFiles :: [FilePath]
  -- ^ every morloc file the interface was read from
  , ifaceRoot :: T.Text
  -- ^ the name the module has in its own entries
  }
  deriving (Show, Eq)

instance JSON.ToJSON Entry where
  toJSON e =
    JSON.object
      [ "kind" .= entryKind e
      , "name" .= entryName e
      , "decl" .= entryDecl e
      , "doc" .= entryDoc e
      , "module" .= entryModule e
      , "file" .= entryFile e
      , "line" .= entryLine e
      , "code" .= entryCode e
      , "target" .= fmap (\(f, n) -> JSON.object ["file" .= f, "name" .= n]) (entryTarget e)
      , "lang" .= entryLang e
      , "path" .= entryPath e
      , "foreign" .= entryForeign e
      , "row" .= entryRow e
      , "origin" .= entryOrigin e
      , "page" .= entryPage e
      , "parts" .= entryParts e
      ]

instance JSON.FromJSON Entry where
  parseJSON = JSON.withObject "Entry" $ \o ->
    Entry
      <$> o .: "kind"
      <*> o .: "name"
      <*> o .: "decl"
      <*> o .: "doc"
      <*> o .: "module"
      <*> o .:? "file"
      <*> o .:? "line"
      <*> o .: "code"
      <*> (o .:? "target" >>= traverse (JSON.withObject "target" (\t -> (,) <$> t .: "file" <*> t .: "name")))
      <*> o .:? "lang"
      <*> o .:? "path"
      <*> o .:? "foreign"
      <*> o .: "row"
      <*> o .: "origin"
      <*> o .:? "page"
      <*> o .:? "parts" JSON..!= []

instance JSON.ToJSON Interface where
  toJSON i = JSON.object ["doc" .= ifaceDoc i, "entries" .= ifaceEntries i, "files" .= ifaceFiles i, "root" .= ifaceRoot i]

instance JSON.FromJSON Interface where
  parseJSON = JSON.withObject "Interface" $ \o ->
    Interface <$> o .: "doc" <*> o .: "entries" <*> o .: "files" <*> o .: "root"

-- | A document on one line: no width limit, and no tab, newline or
-- carriage return (LIST-1).
oneLine :: MDoc -> T.Text
oneLine = sanitize . renderStrict . layoutPretty (LayoutOptions Unbounded)

sanitize :: T.Text -> T.Text
sanitize = T.map (\c -> if c == '\t' || c == '\n' || c == '\r' then ' ' else c)

-- | The first line of prose of a docstring, or empty (LIST-12).
firstProse :: [T.Text] -> T.Text
firstProse ls = maybe "" (sanitize . T.strip) (listToMaybe (filter (not . T.null . T.strip) ls))

-- | The interface of the module in a file: what a module importing it sees
-- (LIST-2), with its package's implementations. Parses the module and the
-- modules it imports and nothing more; never installs a missing import, and
-- reads no working tree. The state is left as it was.
moduleInterface :: Path -> MorlocMonad Interface
moduleInterface path0 = do
  path <- liftIO (makeAbsolute path0)
  code <- liftIO (TIO.readFile path)
  saved <- MM.get
  MM.modify' (\s -> s {stateAutoInstall = False, stateWorkspaceChoice = Just WorkspaceOff})
  r <- (Right <$> (F.parse (Just path) (Code code) >>= resolveOperators)) `catchError` (return . Left)
  st <- MM.get
  MM.put saved
  case r of
    Left e@(Rejected _ _)
      | not (MM.isDefect st e) -> MM.throwRejected (MM.makeMorlocError st e)
    Left e@(EnvFailed _) -> throwError e
    Left e -> throwError (Fault Nothing (MM.makeMorlocError st e))
    Right dag | length (DAG.roots dag) /= 1 ->
      MM.throwRejected $
        "the module graph of" <+> pretty path <+> "has" <+> pretty (length (DAG.roots dag))
          <+> "root modules, not one:" <+> hsep (map (pretty . unMVar) (DAG.roots dag))
    Right dag -> do
      let files = nub [p | loc <- Map.elems (stateSourceMap st), Just p <- [srcLocPath loc]]
      texts <- liftIO $ Map.fromList . catMaybes <$> mapM readLines files
      canon <- liftIO $ Map.fromList <$> mapM (\f -> (,) f <$> canonical f) (path : files)
      return (interfaceOf st texts canon path dag)
  where
    canonical f = either (const f) id <$> (try (canonicalizePath f) :: IO (Either SomeException FilePath))

    readLines f = do
      x <- try (TIO.readFile f) :: IO (Either SomeException T.Text)
      return $ either (const Nothing) (\t -> Just (f, T.lines t)) x

type Graph = DAG MVar [AliasedSymbol] ExprI

-- | The interface of the root of a module graph, given the text of each file
-- and its canonical path.
interfaceOf :: MorlocState -> Map.Map FilePath [T.Text] -> Map.Map FilePath FilePath -> FilePath -> Graph -> Interface
interfaceOf st texts canon mainPath dag = case DAG.roots dag of
  (root : _) ->
    Interface
      { ifaceDoc = stateModuleDoc st
      , ifaceEntries = withOrigins (dedupe (concatMap (moduleEntries root) (ownFirst (order root))))
      , ifaceFiles = Set.toList (Set.fromList [p | loc <- Map.elems (stateSourceMap st), Just p <- [srcLocPath loc]])
      , ifaceRoot = unMVar root
      }
  [] -> Interface (stateModuleDoc st) [] [] ""
  where
    canonOf f = Map.findWithDefault f f canon

    pkgRoot = splitDirectories (takeDirectory (canonOf mainPath))

    -- the modules in import order, each once, the root first
    order root = reverse (go [] [root])
      where
        go seen [] = seen
        go seen (m : ms)
          | m `elem` seen = go seen ms
          | otherwise = go (m : seen) (map fst (edgesOf m) <> ms)

    -- a package's own modules come before the modules it imports
    ownFirst ms = filter inPackage ms <> filter (not . inPackage) ms

    edgesOf m = maybe [] snd (Map.lookup m dag)

    declsOf m = case Map.lookup m dag of
      Just (ExprI _ (ModE _ es), _) -> es
      _ -> []

    modIndex m = case Map.lookup m dag of
      Just (ExprI i _, _) -> Just i
      _ -> Nothing

    locOf i = Map.lookup i (stateSourceMap st)

    isDocLine l = "--'" `T.isPrefixOf` T.stripStart l

    -- the prose of the docstring written above a declaration
    docAbove i = fromMaybe [] $ do
      loc <- locOf i
      p <- srcLocPath loc
      ls <- Map.lookup p texts
      let above = reverse (takeWhile isDocLine (reverse (take (srcLocLine loc - 1) ls)))
          prose = [T.strip (T.drop 3 (T.stripStart l)) | l <- above]
      return [l | l <- prose, not (T.null l), not ("@" `T.isPrefixOf` l)]

    -- a term's docstring: on its definition if it has one there, which is
    -- what the program's help prints, else on its signature
    termDocs m n sigDocs =
      case [d | ExprI i (AssE (EV n') _ _) <- declsOf m, n' == n, let d = docAbove i, not (null d)] of
        (d : _) -> d
        [] -> sigDocs

    -- the line of a method's signature, as the parser recorded it, with the
    -- text of the signature and the docstring above it
    methodSite i n = do
      k <- lookup (EV n) (Map.findWithDefault [] i (stateMethodLines st))
      p <- fileOfIndex i
      ls <- Map.lookup p texts
      l <- listToMaybe (drop (k - 1) ls)
      let leading = T.length . T.takeWhile (== ' ')
          rest = takeWhile (\t -> not (T.null (T.strip t)) && leading t > leading l) (drop k ls)
          docs = reverse (takeWhile isDocLine (reverse (take (k - 1) ls)))
      return (k, map (T.drop (leading l)) (docs <> [l] <> rest))

    fileOfIndex i = locOf i >>= srcLocPath

    -- a module's file is where its declarations are; its own node may be
    -- located at the import that loaded it
    fileOf m = listToMaybe (mapMaybe fileOfIndex ([i | ExprI i _ <- declsOf m] <> maybe [] pure (modIndex m)))

    inPackage m = maybe False (\f -> take (length pkgRoot) (splitDirectories (canonOf f)) == pkgRoot) (fileOf m)

    codeOf i = fromMaybe [] $ do
      loc <- locOf i
      p <- srcLocPath loc
      ls <- Map.lookup p texts
      let above = reverse (takeWhile isDocLine (reverse (take (srcLocLine loc - 1) ls)))
      return (above <> take (srcLocEndLine loc - srcLocLine loc + 1) (drop (srcLocLine loc - 1) ls))

    -- the source text of a class or instance: its head, and the lines below
    -- it indented further, which hold its methods
    blockCode i = fromMaybe [] $ do
      loc <- locOf i
      p <- srcLocPath loc
      ls <- Map.lookup p texts
      l <- listToMaybe (drop (srcLocLine loc - 1) ls)
      let leading = T.length . T.takeWhile (== ' ')
          body = takeWhile (\t -> T.null (T.strip t) || leading t > leading l) (drop (srcLocEndLine loc) ls)
      return (codeOf i <> reverse (dropWhile (T.null . T.strip) (reverse body)))

    exported :: Set.Set Symbol
    exported = case DAG.roots dag of
      (root : _) -> case [x | ExprI _ (ExpE x) <- declsOf root] of
        (ExportMany ss gs : _) -> Set.map snd (Set.unions (ss : map exportGroupMembers gs))
        _ -> Set.empty
      [] -> Set.empty

    exportedTerms = [v | TermSymbol (EV v) <- Set.toList exported, not (isCtorTermName (EV v)), visible v]
    exportedLoneCtors = [EV v | TermSymbol (EV v) <- Set.toList exported, isCtorTermName (EV v)]
    exportedTypes = [t | TypeSymbol (TV t) <- Set.toList exported]
    exportedClasses = [c | ClassSymbol (ClassName c) <- Set.toList exported]
    exportedCtors = Set.fromList [(t, unEVar (ctorUserName c)) | CtorSymbol (TV t) c <- Set.toList exported]

    -- the (module, name) pairs a name of a module reaches through the
    -- import edges, breadth first, the module itself first
    reach :: (AliasedSymbol -> Maybe (T.Text, T.Text)) -> MVar -> T.Text -> [(MVar, T.Text)]
    reach alias m0 n0 = go [] [(m0, n0)]
      where
        go seen [] = reverse seen
        go seen (x@(m, n) : rest)
          | x `elem` seen = go seen rest
          | otherwise =
              go (x : seen) $
                rest <> [(c, o) | (c, as) <- edgesOf m, Just (o, a) <- map alias as, a == n]

    termAlias (AliasedTerm (EV o) (EV a)) = Just (o, a)
    termAlias _ = Nothing
    typeAlias (AliasedType (TV o) (TV a)) = Just (o, a)
    typeAlias _ = Nothing
    classAlias (AliasedClass (ClassName o) (ClassName a)) = Just (o, a)
    classAlias _ = Nothing

    -- where each exported name is declared, as (module, index of the
    -- declaration) -> the names the root gives it
    termSites :: Map.Map (MVar, Int) [T.Text]
    termSites = Map.fromListWith (flip (<>)) $ do
      v <- exportedTerms
      let sites = reach termAlias rootName v
          sigs = [(m, i) | (m, n) <- sites, ExprI i (SigE (Signature (EV n') _ _)) <- declsOf m, n' == n]
          defs = [(m, i) | (m, n) <- sites, ExprI i e <- declsOf m, definesTerm n e]
      case sigs <> defs of
        (site : _) -> [(site, [v])]
        [] -> []

    typeSites :: Map.Map (MVar, Int) [T.Text]
    typeSites = Map.fromListWith (flip (<>)) $ do
      t <- exportedTypes
      let sites = reach typeAlias rootName t
      case [(m, i) | (m, n) <- sites, ExprI i (TypE (ExprTypeE Nothing (TV n') _ _ _ _)) <- declsOf m, n' == n] of
        (site : _) -> [(site, [t])]
        [] -> []

    classSites :: Map.Map (MVar, Int) [T.Text]
    classSites = Map.fromListWith (flip (<>)) $ do
      c <- exportedClasses
      let sites = reach classAlias rootName c
      case [(m, i) | (m, n) <- sites, ExprI i (ClsE (Typeclass _ (ClassName n') _ _)) <- declsOf m, n' == n] of
        (site : _) -> [(site, [c])]
        [] -> []

    -- a constructor exported without its type: a term along the import
    -- edges, named `C%T` in the module that declares T
    loneCtorSites :: Map.Map (MVar, Int) [(T.Text, T.Text)]
    loneCtorSites = Map.fromListWith (flip (<>)) $ do
      c <- exportedLoneCtors
      let cname = unEVar (ctorUserName c)
      case [ ((m, i), ctor)
           | (m, n) <- reach termAlias rootName (unEVar c)
           , let tyName = T.drop 1 (snd (T.breakOn "%" n))
                 ctor = unEVar (ctorUserName (EV n))
           , ExprI i (TypE (ExprTypeE Nothing (TV t) _ body _ TypedefEnum)) <- declsOf m
           , t == tyName
           , ctor `elem` map fst (ctorParts body)
           ] of
        (site, ctor) : _ -> [(site, [(ctor, cname)])]
        [] -> []

    rootName = case DAG.roots dag of
      (r : _) -> r
      [] -> MV ""

    -- where a name of module m is declared: the first module along its
    -- import edges that declares it, with the name it has there
    declSite :: (T.Text -> ExprI -> Bool) -> (AliasedSymbol -> Maybe (T.Text, T.Text)) -> MVar -> T.Text -> Maybe (MVar, T.Text)
    declSite declares alias m n = listToMaybe [x | x@(m', n') <- reach alias m n, any (declares n') (declsOf m')]

    declaresClass n (ExprI _ (ClsE (Typeclass _ (ClassName x) _ _))) = x == n
    declaresClass _ _ = False
    declaresType n (ExprI _ (TypE (ExprTypeE Nothing (TV x) _ _ _ _))) = x == n
    declaresType _ _ = False
    signsTerm n (ExprI _ (SigE (Signature (EV x) _ _))) = x == n
    signsTerm _ _ = False
    -- a term is declared by its signature, or by its definition if it has none
    termSite m v = declSite signsTerm termAlias m v <|> declSite (\n (ExprI _ e) -> definesTerm n e) termAlias m v

    -- the name the root exports each declaration under, by declaration site
    rootNames declares alias names = Map.fromList [(site, x) | x <- names, Just site <- [declSite declares alias rootName x]]
    classView = rootNames declaresClass classAlias exportedClasses
    typeView = rootNames declaresType typeAlias exportedTypes
    termView = Map.fromList [(site, x) | x <- exportedTerms, Just site <- [termSite rootName x]]

    -- the root's name for a class, type or term of module m
    rootClass m c = declSite declaresClass classAlias m c >>= (`Map.lookup` classView)
    rootType m t = declSite declaresType typeAlias m t >>= (`Map.lookup` typeView)
    rootTerm m v = termSite m v >>= (`Map.lookup` termView)

    methodNames =
      Set.fromList
        [ unEVar mv
        | Just (ExprI _ (ClsE (Typeclass _ _ _ sigs))) <- map siteDecl (Map.keys classSites)
        , Signature mv _ _ <- sigs
        ]

    siteDecl (m, i) = listToMaybe [x | x@(ExprI j _) <- declsOf m, j == i]

    -- the file of the class a name of module m reaches
    classFile :: MVar -> T.Text -> Maybe FilePath
    classFile m0 c =
      listToMaybe
        [ f
        | (m, n) <- reach classAlias m0 c
        , ExprI i (ClsE (Typeclass _ (ClassName n') _ _)) <- declsOf m
        , n' == n
        , Just f <- [fileOfIndex i]
        ]

    -- the declaration a name of module m implements: the file of the
    -- signature it reaches, and the name there
    targetOf :: MVar -> T.Text -> (FilePath, T.Text)
    targetOf m n =
      case [ (f, n')
           | (m', n') <- reach termAlias m n
           , ExprI i (SigE (Signature (EV n'') _ _)) <- declsOf m'
           , n'' == n'
           , Just f <- [fileOfIndex i]
           ] of
        (t : _) -> t
        [] -> (fromMaybe "" (fileOf m), n)

    moduleEntries :: MVar -> MVar -> [Entry]
    moduleEntries _ m = concatMap (declEntries m) (declsOf m)

    base m i kind name decl =
      Entry
        { entryKind = kind
        , entryName = name
        , entryDecl = decl
        , entryDoc = []
        , entryModule = unMVar m
        , entryFile = fileOfIndex i
        , entryLine = srcLocLine <$> locOf i
        , entryCode = codeOf i
        , entryTarget = Nothing
        , entryLang = Nothing
        , entryPath = Nothing
        , entryForeign = Nothing
        , entryRow = True
        , entryOrigin = if inPackage m then "declared" else "imported"
        , entryPage = if kind `elem` ["term", "type"] then Just decl else Nothing
        , entryParts = []
        }

    declEntries :: MVar -> ExprI -> [Entry]
    declEntries m x@(ExprI i e) =
      concat
        [ [termEntry m x v | v <- Map.findWithDefault [] (m, i) termSites]
        , concat [typeEntries m i t d | TypE d <- [e], t <- Map.findWithDefault [] (m, i) typeSites]
        , concat [loneCtors m i d cs | TypE d <- [e], Just cs <- [Map.lookup (m, i) loneCtorSites]]
        , concat [classEntries m i c tc | ClsE tc <- [e], c <- Map.findWithDefault [] (m, i) classSites]
        , instanceEntries m x
        , fixityEntries m x
        , [packageEntry | inPackage m, packageEntry <- packageEntries m x]
        ]

    termEntry m (ExprI i e) v = case e of
      SigE (Signature (EV n) _ et) ->
        (base m i "term" v (oneLine (opName v <+> "::" <+> signatureDoc et)))
          { entryDoc = termDocs m n (argDocLines (edocs et))
          , entryTarget = (\f -> (f, n)) <$> fileOfIndex i
          }
      _ ->
        (base m i "term" v (oneLine (opName v)))
          { entryDoc = maybe [] (\d -> termDocs m (unEVar d) []) (definedName e)
          , entryTarget = (targetOf m . unEVar) <$> definedName e
          }

    typeEntries m i t d@(ExprTypeE _ _ ps body doc kind) =
      (base m i "type" t (typeDecl t d))
        { entryDoc = argDocLines doc
        , entryCode = blockCode i
        , entryPage = Just (typePage t d)
        , entryParts = typeParts d
        }
        : [ (base m i "constructor" c (ctorDecl t ps (c, part))) {entryDoc = ctorDocLines doc c}
          | kind == TypedefEnum
          , (c, part) <- ctorParts body
          , Set.member (t, c) exportedCtors
          ]

    loneCtors m i (ExprTypeE _ (TV t) ps body doc _) cs =
      [ (base m i "constructor" shown (ctorDecl t ps (shown, part))) {entryDoc = ctorDocLines doc c}
      | (c, part) <- ctorParts body
      , Just shown <- [lookup c cs]
      ]

    declDocs i = Map.findWithDefault [] i (stateDeclDocs st)

    classEntries m i c (Typeclass cs _ vs sigs) =
      (base m i "class" c (oneLine (classHead cs c vs))) {entryDoc = declDocs i, entryCode = blockCode i}
        : [ (base m i "method" n (oneLine (classHead cs c vs <> ":" <+> opName n <+> "::" <+> signatureDoc et)))
              { entryDoc = argDocLines (edocs et)
              , entryLine = maybe (srcLocLine <$> locOf i) (Just . fst) (methodSite i n)
              , entryCode = maybe [] snd (methodSite i n)
              , entryTarget = (\f -> (f, n)) <$> fileOfIndex i
              , entryPage = Just (oneLine (opName n <+> "::" <+> methodSignature c vs et))
              }
          | Signature (EV n) _ et <- sigs
          , visible n
          ]

    instanceEntries m x@(ExprI i (IstE _ (ClassName c0) cs ts0 body))
      | inPackage m || isJust (rootClass m c0) || not (null renamed) =
          (base m i "instance" c (instanceHead c cs ts)) {entryDoc = declDocs i, entryCode = blockCode i}
            : (if inPackage m then concatMap (instanceImpl m x) body else [])
      | otherwise = []
      where
        c = fromMaybe c0 (rootClass m c0)
        renamed = [(TV h, TV h') | h <- nub (concatMap typeHeads ts0), Just h' <- [rootType m h]]
        ts = map (renameVarsU (Map.fromList renamed)) ts0
    instanceEntries _ _ = []

    instanceImpl m (ExprI _ (IstE _ (ClassName c) cs ts _)) (ExprI j e) = case e of
      SrcE src ->
        [ (sourceEntry m j src (instanceHead c cs ts <> ": "))
            {entryTarget = (\f -> (f, unEVar (srcAlias src))) <$> classFile m c}
        ]
      AssE (EV n) _ _ ->
        [ (base m j "definition" n (instanceHead c cs ts <> ": " <> oneLine (opName n)))
            { entryTarget = (\f -> (f, n)) <$> classFile m c
            , entryLang = Just "morloc"
            , entryRow = False
            }
        ]
      _ -> []
    instanceImpl _ _ _ = []

    fixityEntries m (ExprI i (FixE (Fixity assoc prec ops))) =
      [ base m i "fixity" op (assocWord <> " " <> T.pack (show prec) <> " (" <> op <> ")")
      | EV op0 <- ops
      , Just op <- [maybe (if Set.member op0 methodNames then Just op0 else Nothing) Just (rootTerm m op0)]
      ]
      where
        assocWord = case assoc of
          InfixL -> "infixl"
          InfixR -> "infixr"
          InfixN -> "infix"
    fixityEntries _ _ = []

    packageEntries m (ExprI i e) = case e of
      SrcE src -> [(sourceEntry m i src "") {entryTarget = Just (targetOf m (unEVar (srcAlias src)))}]
      TypE d@(ExprTypeE (Just _) (TV t) _ _ _ _) -> [base m i "native" t (typeDecl t d)]
      EffE lbl esc -> [(base m i "effect" lbl ((if esc then "escapable effect " else "effect ") <> lbl)) {entryDoc = declDocs i}]
      AssE (EV n) _ _ ->
        [ (base m i "definition" n (oneLine (opName n)))
            {entryTarget = Just (targetOf m n), entryLang = Just "morloc", entryRow = False}
        ]
      _ -> []

    sourceEntry m i src prefix =
      (base m i "source" alias (prefix <> sourceDecl))
        { entryLang = Just (oneLine (pretty (srcLang src)))
        , entryPath = srcPath src
        , entryForeign = Just (unSrcName (srcName src))
        }
      where
        alias = unEVar (srcAlias src)
        foreign' = unSrcName (srcName src)
        sourceDecl =
          oneLine $
            "source" <+> pretty (srcLang src)
              <> maybe "" (\p -> " from" <+> dquotes (pretty (relPath m p))) (srcPath src)
              <+> parens (dquotes (pretty foreign') <> (if foreign' == alias then "" else " as" <+> opName alias))

    relPath m p = case fileOf m of
      Just f -> T.pack (makeRelative (takeDirectory f) p)
      Nothing -> T.pack p

-- | A term or method the package implements but another package declares
-- is the package's own as "implemented" (LIST-26).
withOrigins :: [Entry] -> [Entry]
withOrigins es = map mark es
  where
    implemented =
      Set.fromList
        [ t
        | e <- es
        , entryOrigin e == "declared"
        , entryKind e `elem` ["source", "definition"]
        , Just t <- [entryTarget e]
        ]
    mark e
      | entryOrigin e == "imported"
      , entryKind e `elem` ["term", "method"]
      , maybe False (`Set.member` implemented) (entryTarget e) =
          e {entryOrigin = "implemented"}
      | otherwise = e

-- | A method as a term's signature: its class over the class variables is
-- its first constraint (LIST-25).
methodSignature :: T.Text -> [TVar] -> EType -> MDoc
methodSignature c vs et =
  prettySignature (Constraint (ClassName c) (map VarU vs) : Set.toList (econs et)) (enatLabels et) (etype et)

definedName :: Expr -> Maybe EVar
definedName (AssE v _ _) = Just v
definedName (SrcE src) = Just (srcAlias src)
definedName _ = Nothing

definesTerm :: T.Text -> Expr -> Bool
definesTerm n (AssE (EV n') _ _) = n == n'
definesTerm n (SrcE src) = n == unEVar (srcAlias src)
definesTerm _ _ = False

-- | Names the compiler gives meaning to (`__to_index__`) are not part of
-- anyone's interface.
visible :: T.Text -> Bool
visible n = not ("__" `T.isPrefixOf` n)

opName :: T.Text -> MDoc
opName n = case T.uncons n of
  Just (c, _) | not (isAlpha c || c == '_') -> parens (pretty n)
  _ -> pretty n

signatureDoc :: EType -> MDoc
signatureDoc et = prettySignature (Set.toList (econs et)) (enatLabels et) (etype et)

-- | A type as an argument: parenthesized unless it is one word or already
-- bracketed.
atom :: TypeU -> MDoc
atom t0 = if isAtomicType t || delimited t then prettyTypeU t else parens (prettyTypeU t)
  where
    t = unforall t0
    unforall (ForallU _ x) = unforall x
    unforall x = x
    delimited (AppU (VarU (TV "List")) [_]) = True
    delimited (AppU (VarU (TV n)) _) = "Tuple" `T.isPrefixOf` n
    delimited (OptionalU x) = isAtomicType x || delimited x
    delimited _ = False

-- | Each declaration once: a module reached along two import paths gives
-- its declarations twice.
dedupe :: [Entry] -> [Entry]
dedupe = go Set.empty
  where
    go _ [] = []
    go seen (e : es)
      | entryRow e, Set.member (key e) seen = go seen es
      | otherwise = e : go (Set.insert (key e) seen) es
    key e = (entryKind e, entryName e, entryDecl e, entryFile e, entryLine e)

classHead :: [Constraint] -> T.Text -> [TVar] -> MDoc
classHead cs c vs = "class" <+> constraintsDoc cs <> pretty c <> mconcat [" " <> pretty v | v <- vs]

instanceHead :: T.Text -> [Constraint] -> [TypeU] -> T.Text
instanceHead c cs ts = oneLine ("instance" <+> constraintsDoc cs <> pretty c <> mconcat [" " <> atom t | t <- ts])

constraintsDoc :: [Constraint] -> MDoc
constraintsDoc [] = ""
constraintsDoc [c] = constraintDoc c <+> "=> "
constraintsDoc cs = tupled (map constraintDoc cs) <+> "=> "

constraintDoc :: Constraint -> MDoc
constraintDoc (Constraint cls ts) = pretty cls <> mconcat [" " <> atom t | t <- ts]
constraintDoc (CMember a b) = "Member" <+> atom a <+> atom b
constraintDoc (CSubset a b) = "Subset" <+> atom a <+> atom b
constraintDoc (CDisjoint a b) = "Disjoint" <+> atom a <+> atom b

-- | The names of the types an instance head is about.
typeHeads :: TypeU -> [T.Text]
typeHeads t = case t of
  ForallU _ x -> typeHeads x
  VarU (TV n) -> [n]
  AppU f xs -> typeHeads f <> concatMap typeHeads xs
  NamU _ (TV n) _ _ -> [n]
  _ -> []

argDocLines :: ArgDoc -> [T.Text]
argDocLines d = case d of
  ArgDocRec v _ -> docLines v
  ArgDocSig v _ _ -> docLines v
  ArgDocAlias v -> docLines v
  ArgDocData v _ -> docLines v

ctorDocLines :: ArgDoc -> T.Text -> [T.Text]
ctorDocLines (ArgDocData _ cs) c = maybe [] docLines (lookup c cs)
ctorDocLines _ _ = []

-- | A type as a page writes it: a record, object or table by its head
-- alone, any other type in full (LIST-27).
typePage :: T.Text -> ExprTypeE -> T.Text
typePage name d@(ExprTypeE _ _ ps t _ _) = case t of
  NamU nk _ _ _ -> oneLine (hsep (namKeyword nk : pretty name : map param ps))
  _ -> typeDecl name d
  where
    namKeyword nk = case nk of
      NamRecord -> "record"
      NamObject -> "object"
      NamTable -> "table"

-- | A record's fields, or a data type's constructors, with the first line
-- of each one's docstring (LIST-15).
typeParts :: ExprTypeE -> [(T.Text, T.Text, T.Text)]
typeParts (ExprTypeE _ _ _ t doc kind) = case (t, kind) of
  (NamU _ _ _ fields, _) -> map field fields
  (_, TypedefEnum) -> [(n, partFields p, firstProse (ctorDocLines doc n)) | (n, p) <- ctorParts t]
  _ -> []
  where
    fieldDocs = case doc of
      ArgDocRec _ ds -> ds
      _ -> []
    field (k, ft)
      | unKey k == "..", Just (inc, hidden) <- decodeFieldInclusion ft = (oneLine (".." <> atom inc <> hidingDoc hidden), "", "")
      | otherwise = (unKey k, oneLine (prettyTypeU ft), maybe "" (firstProse . docLines) (lookup k fieldDocs))
    partFields p = case p of
      PartCtor _ args -> oneLine (hsep (map atom args))
      PartSymbol _ b -> T.pack (show (toEnum (fromIntegral b) :: Char))
      PartInclude {} -> ""

-- | A type declaration on one line (LIST-8, LIST-9).
typeDecl :: T.Text -> ExprTypeE -> T.Text
typeDecl name (ExprTypeE conc _ ps t _ kind) = oneLine (keyword <+> langPart <> hsep (pretty name : map param ps) <> rhs)
  where
    keyword = case (t, kind) of
      (NamU NamRecord _ _ _, _) -> "record"
      (NamU NamObject _ _ _, _) -> "object"
      (NamU NamTable _ _ _, _) -> "table"
      (_, TypedefNewtype) -> "newtype"
      (_, TypedefEnum) -> "data"
      _ -> "type"
    langPart = maybe "" (\(l, _) -> pretty l <+> "=> ") conc
    rhs = case (t, kind) of
      (_, TypedefPrimitive) -> ""
      (NamU _ _ _ fields, _) ->
        " {" <> hcat (punctuate ", " (map field fields)) <> "}"
      (_, TypedefEnum) -> " =" <+> hsep (punctuate " |" (map partDoc (dataParts t)))
      _
        | Just _ <- conc -> " =" <+> concreteBody t
        | otherwise -> " =" <+> prettyTypeU t
    field (k, ft)
      | unKey k == ".." , Just (inc, hidden) <- decodeFieldInclusion ft = ".." <> atom inc <> hidingDoc hidden
      | otherwise = pretty k <+> "::" <+> prettyTypeU ft
    concreteBody b = case b of
      VarU (TV s) -> dquotes (pretty s)
      AppU (VarU (TV s)) xs -> dquotes (pretty s) <> mconcat [" " <> atom x | x <- xs]
      _ -> prettyTypeU b

param :: Either (TVar, Kind) TypeU -> MDoc
param (Left (v, KindType)) = pretty v
param (Left (v, k)) = parens (pretty v <+> "::" <+> pretty k)
param (Right t) = atom t

hidingDoc :: [T.Text] -> MDoc
hidingDoc [] = ""
hidingDoc hs = " hiding" <+> tupled (map pretty hs)

-- | The parts of a `data` body as written: constructors, alphabet symbols
-- and inclusions.
dataParts :: TypeU -> [DataPart]
dataParts body = case decodeParts body of
  Just ps -> ps
  Nothing -> case dataBody body of
    Just (DataCtors cs) -> [PartCtor n args | (n, args) <- cs]
    Just (DataAlphabet ss) -> [PartSymbol n b | (n, b) <- ss]
    Nothing -> []

partDoc :: DataPart -> MDoc
partDoc p = case p of
  PartCtor n args -> hsep (pretty n : map atom args)
  PartSymbol n b -> pretty n <+> pretty (show (toEnum (fromIntegral b) :: Char))
  PartInclude t hidden _ -> ".." <> atom t <> hidingDoc hidden

ctorParts :: TypeU -> [(T.Text, DataPart)]
ctorParts body = [(n, p) | p <- dataParts body, Just n <- [partName p]]
  where
    partName (PartCtor n _) = Just n
    partName (PartSymbol n _) = Just n
    partName _ = Nothing

-- | A constructor as a method row writes a method: under its type's head.
ctorDecl :: T.Text -> [Either (TVar, Kind) TypeU] -> (T.Text, DataPart) -> T.Text
ctorDecl t ps (c, part) = oneLine ("data" <+> hsep (pretty t : map param ps) <> ":" <+> body)
  where
    result = case ps of
      [] -> pretty t
      _ -> hsep (pretty t : map resultParam ps)
    resultParam (Left (v, _)) = pretty v
    resultParam (Right x) = atom x
    body = case part of
      PartCtor _ [] -> pretty c <+> "::" <+> result
      PartCtor _ args -> pretty c <+> "::" <+> hsep (punctuate " ->" (map arrowArg args <> [result]))
      _ -> partDoc part
    arrowArg a = case a of
      FunU _ _ -> parens (prettyTypeU a)
      _ -> prettyTypeU a
