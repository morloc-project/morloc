{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Composition
Description : Expand the inclusions of a `data` declaration
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A `data` declaration may include the constructors of another `data` type
(`..T args`) and hide some of them (COMP-1, COMP-2). The included type may
be declared in any module, so the inclusion is expanded once every type
name denotes its declaration. The expanded declaration is an ordinary one:
its body, its constructors' docs and its constructor terms are made here.
-}
module Morloc.Frontend.Composition
  ( expandInclusions
  , includedHead
  ) where

import qualified Control.Monad.State.Strict as State
import qualified Data.List as DL
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)
import Morloc.Data.Doc
import Morloc.Data.Zip (indexed, zipPrefix)
import qualified Morloc.Data.Map as Map
import qualified Morloc.Frontend.Desugar as Desugar
import Morloc.Frontend.Namespace
import Morloc.Frontend.TerminalActions (runAfterLoad)
import qualified Morloc.Monad as MM
import Morloc.Typecheck.Internal (traverseTypeUChildren, typeUChildren)

-- | The type an inclusion names.
includedHead :: TypeU -> Maybe TVar
includedHead (VarU v) = Just v
includedHead (AppU (VarU v) _) = Just v
includedHead _ = Nothing

includedArgs :: TypeU -> [TypeU]
includedArgs (AppU _ xs) = xs
includedArgs _ = []

-- | A general type declaration: its module's index of the declaration, its
-- parameters, body, docs and kind.
data Decl = Decl
  { declIdx :: Int
  , declParams :: [TypeU]
  , declBody :: TypeU
  , declDoc :: ArgDoc
  , declKind :: TypedefKind
  }

-- | A member of an expanded declaration: its name, its symbol or argument
-- types, the type it was declared in, and its docs.
data Member = Member
  { memName :: Text
  , memShape :: Either Word8 [TypeU]
  , memOrigin :: TVar
  , memDoc :: ArgDocVars
  }

expandInclusions :: DAG MVar [AliasedSymbol] ExprI -> MorlocMonad (DAG MVar [AliasedSymbol] ExprI)
expandInclusions d = do
  let decls =
        Map.fromList
          [ (v, Decl i (map (either (VarU . fst) id) ps) body doc kind)
          | (e, _) <- Map.elems d
          , ExprI i (TypE (ExprTypeE Nothing v ps body doc kind)) <- moduleBody e
          ]
      composites = [v | (v, Decl _ _ body _ TypedefEnum) <- Map.toList decls, Just _ <- [decodeParts body]]
      recordComposites = [v | (v, Decl _ _ body _ _) <- Map.toList decls, hasFieldInclusion body]
  if null composites && null recordComposites
    then return d
    else do
      expanded <- State.execStateT (mapM_ (expandOne decls []) composites) Map.empty
      records <- State.execStateT (mapM_ (expandRecord decls []) recordComposites) Map.empty
      Map.traverseWithKey (\_ (e, edges) -> (\e' -> (e', edges)) <$> (rewriteModule expanded e >>= rewriteRecords records)) d

hasFieldInclusion :: TypeU -> Bool
hasFieldInclusion (NamU _ _ _ rs) = any ((== Key "..") . fst) rs
hasFieldInclusion _ = False

-- | A field of an expanded record: its key, type, the record it was
-- declared in, and its docs.
data Field = Field
  { fieldKey :: Key
  , fieldType :: TypeU
  , fieldOrigin :: TVar
  , fieldDoc :: ArgDocVars
  }

type RecordsExpanded = Map.Map TVar [Field]

-- | The fields of a record, expanding its inclusions (COMP-1).
expandRecord :: Map.Map TVar Decl -> [TVar] -> TVar -> State.StateT RecordsExpanded MorlocM [Field]
expandRecord decls stack v = do
  done <- State.gets (Map.lookup v)
  case (done, Map.lookup v decls) of
    (Just fs, _) -> return fs
    (_, Nothing) -> State.lift (MM.throwCompilerBug ("no declaration of" <+> squotes (pretty v)))
    (Nothing, Just decl@(Decl i _ (NamU nt _ _ rs) _ _))
      | v `elem` stack ->
          State.lift . MM.throwSourcedError i $
            "The records" <+> names (reverse (v : takeWhile (/= v) stack) <> [v])
              <+> "include one another; an inclusion may not lead back to the record that makes it"
      | hasFieldInclusion (declBody decl) -> do
          let docs = recordDocs decl
          fs <- replaceLater fieldKey ((== v) . fieldOrigin) . concat <$> mapM (entry decl nt docs) rs
          State.lift (checkFields decl v fs)
          State.modify (Map.insert v fs)
          return fs
      | otherwise -> return [Field k t v (docOf' k (recordDocs decl)) | (k, t) <- rs]
    (Nothing, Just decl) -> State.lift (MM.throwSourcedError (declIdx decl) (squotes (pretty v) <+> "is not a record"))
  where
    recordDocs decl = case declDoc decl of
      ArgDocRec _ fs -> fs
      _ -> []

    entry decl nt docs (k, t)
      | k /= Key ".." = return [Field k t v (docOf' k docs)]
      | otherwise = do
          let i = declIdx decl
              bad :: MDoc -> State.StateT RecordsExpanded MorlocM a
              bad msg = State.lift (MM.throwSourcedError i msg)
          (incl, hidden) <- maybe (State.lift (MM.throwCompilerBugAt i "a malformed field inclusion")) return (decodeFieldInclusion t)
          h <- maybe (bad ("Only a record can be included; this inclusion names" <+> squotes (pretty incl))) return (includedHead incl)
          hdecl <- case Map.lookup h decls of
            Just hd | NamU nt' _ _ _ <- declBody hd, declKind hd == TypedefNewtype ->
              if nt' == nt
                then return hd
                else bad (squotes (pretty h) <+> "is not of the kind of" <+> squotes (pretty v) <> "; a record includes only records")
            Just hd | declKind hd == TypedefEnum ->
              bad (squotes (pretty h) <+> "is a data type; a record can include only records")
            _ -> bad (squotes (pretty h) <+> "is not a record; a record can include only records")
          included <- expandRecord decls (v : stack) h
          let args = includedArgs incl
              hps = declParams hdecl
              own = Set.fromList [p | VarU p <- declParams decl]
          when (length args /= length hps) . bad $
            squotes (pretty h) <+> "takes" <+> pretty (length hps) <+> "type arguments; this inclusion gives"
              <+> pretty (length args)
          case [x | x <- concatMap freeVars args, not (Set.member x own)] of
            x : _ ->
              bad $
                "The type variable" <+> squotes (pretty x) <+> "in the inclusion of" <+> squotes (pretty h)
                  <+> "is not a parameter of" <+> squotes (pretty v)
            [] -> return ()
          case [n | n <- hidden, Key n `notElem` map fieldKey included] of
            n : _ -> bad (squotes (pretty n) <+> "is not a field of" <+> squotes (pretty h) <> ", so it cannot be hidden")
            [] -> return ()
          State.lift (checkNoCycleThrough decls i h)
          let pairs = [(p, a) | (VarU p, a) <- zipPrefix hps args]
              selfT = case declParams decl of
                [] -> VarU v
                ps -> AppU (VarU v) ps
              isVar (VarU (TV x)) = maybe False (isLower . fst) (T.uncons x)
              isVar _ = False
              distinctVars = all isVar args && length (DL.nub args) == length args
          forM [f | f <- included, fieldKey f `notElem` map Key hidden] $ \f -> do
            t' <- State.lift (replaceSelf (unfoldAlias decls h) i h args distinctVars selfT (instantiateParams pairs (fieldType f)))
            return f {fieldType = t'}

docOf' :: Key -> [(Key, ArgDocVars)] -> ArgDocVars
docOf' k = maybe defaultValue id . lookup k

-- | The rules a record's fields follow, on its expanded list (COMP-5).
checkFields :: Decl -> TVar -> [Field] -> MorlocMonad ()
checkFields decl v fs = do
  let bad = MM.throwSourcedError (declIdx decl)
  when (null fs) . bad $
    squotes (pretty v) <+> "has no fields: every field it includes is hidden"
  case firstDupOn fieldKey fs of
    Just (a, b) ->
      bad $
        "The field" <+> squotes (pretty (unKey (fieldKey a))) <+> "is declared by both"
          <+> squotes (pretty (fieldOrigin a)) <+> "and" <+> squotes (pretty (fieldOrigin b))
          <+> "in" <+> squotes (pretty v) <> "; hide it from one inclusion, e.g."
          <+> squotes (".." <> pretty (if fieldOrigin b /= v then fieldOrigin b else fieldOrigin a) <+> "hiding (" <> pretty (unKey (fieldKey a)) <> ")")
    Nothing -> return ()
  let flags f = [(fl, f) | o <- catMaybes [docArg (fieldDoc f), docTrue (fieldDoc f), docFalse (fieldDoc f)], fl <- optNames o]
  case firstDupOn fst (concatMap flags fs) of
    Just ((fl, a), (_, b)) ->
      bad $
        "The fields" <+> squotes (pretty (unKey (fieldKey a))) <+> "(of" <+> squotes (pretty (fieldOrigin a)) <> ") and"
          <+> squotes (pretty (unKey (fieldKey b))) <+> "(of" <+> squotes (pretty (fieldOrigin b)) <> ") of"
          <+> squotes (pretty v) <+> "both give the flag" <+> squotes (pretty fl)
    Nothing -> return ()
  where
    optNames (CliOptShort c) = ["-" <> T.singleton c]
    optNames (CliOptLong l) = ["--" <> l]
    optNames (CliOptBoth c l) = ["-" <> T.singleton c, "--" <> l]

-- | COMP-5: a later member replaces an earlier one of the same name when
-- either comes from an inclusion, keeping its own place. Two written in the
-- declaration itself are both kept, for the duplicate check to refuse.
replaceLater :: Eq k => (a -> k) -> (a -> Bool) -> [a] -> [a]
replaceLater key own = foldl step []
  where
    step acc x = filter (\y -> key y /= key x || (own x && own y)) acc <> [x]

firstDupOn :: Ord k => (a -> k) -> [a] -> Maybe (a, a)
firstDupOn key = go Map.empty
  where
    go _ [] = Nothing
    go seen (x : rest) = case Map.lookup (key x) seen of
      Just prev -> Just (prev, x)
      Nothing -> go (Map.insert (key x) x seen) rest

-- | A module with each record that includes others replaced by its
-- expansion.
rewriteRecords :: RecordsExpanded -> ExprI -> MorlocMonad ExprI
rewriteRecords records (ExprI mi (ModE mv es)) = return (ExprI mi (ModE mv (map one es)))
  where
    one (ExprI i (TypE (ExprTypeE Nothing v ps (NamU nt n bps _) doc k)))
      | Just fs <- Map.lookup v records =
          let recDoc = case doc of
                ArgDocRec r _ -> r
                _ -> defaultValue
           in ExprI i (TypE (ExprTypeE Nothing v ps (NamU nt n bps [(fieldKey f, fieldType f) | f <- fs])
                (ArgDocRec recDoc [(fieldKey f, fieldDoc f) | f <- fs]) k))
    one x = x
rewriteRecords _ e = return e

moduleBody :: ExprI -> [ExprI]
moduleBody (ExprI _ (ModE _ es)) = es
moduleBody _ = []

type Expanded = Map.Map TVar [Member]

-- | The members of a `data` type, expanding its inclusions.
expandOne :: Map.Map TVar Decl -> [TVar] -> TVar -> State.StateT Expanded MorlocM [Member]
expandOne decls stack v = do
  done <- State.gets (Map.lookup v)
  case (done, Map.lookup v decls) of
    (Just ms, _) -> return ms
    (_, Nothing) -> State.lift (MM.throwCompilerBug ("no declaration of" <+> squotes (pretty v)))
    (Nothing, Just decl)
      | v `elem` stack ->
          State.lift . MM.throwSourcedError (declIdx decl) $
            "The data types" <+> names (reverse (v : takeWhile (/= v) stack) <> [v])
              <+> "include one another; an inclusion may not lead back to the type that makes it"
      | Just parts <- decodeParts (declBody decl) -> do
          ms <- replaceLater memName ((== v) . memOrigin) . concat <$> mapM (part decl) parts
          State.lift (checkMembers decl v ms)
          State.modify (Map.insert v ms)
          return ms
      | otherwise -> return (plainMembers v decl)
  where
    ownDocs decl = case declDoc decl of
      ArgDocData _ cs -> cs
      _ -> []

    part decl (PartCtor n args) = return [Member n (Right args) v (docOf n (ownDocs decl))]
    part decl (PartSymbol n b) = return [Member n (Left b) v (docOf n (ownDocs decl))]
    part decl (PartInclude t hidden _) = do
      let i = declIdx decl
          bad :: MDoc -> State.StateT Expanded MorlocM a
          bad msg = State.lift (MM.throwSourcedError i msg)
      h <- maybe (bad ("Only a data type can be included; this inclusion names" <+> squotes (pretty t))) return (includedHead t)
      hdecl <- case Map.lookup h decls of
        Just hd | declKind hd == TypedefEnum -> return hd
        Just hd | NamU {} <- declBody hd ->
          bad (squotes (pretty h) <+> "is a record; a data type can include only data types")
        _ -> bad (squotes (pretty h) <+> "is not a data type; a data type can include only data types")
      included <- expandOne decls (v : stack) h
      let args = includedArgs t
          hps = declParams hdecl
          own = Set.fromList [p | VarU p <- declParams decl]
      when (length args /= length hps) . bad $
        squotes (pretty h) <+> "takes" <+> pretty (length hps) <+> "type arguments; this inclusion gives"
          <+> pretty (length args)
      case [x | x <- concatMap freeVars args, not (Set.member x own)] of
        x : _ ->
          bad $
            "The type variable" <+> squotes (pretty x) <+> "in the inclusion of" <+> squotes (pretty h)
              <+> "is not a parameter of" <+> squotes (pretty v)
        [] -> return ()
      case [n | n <- hidden, n `notElem` map memName included] of
        n : _ -> bad (squotes (pretty n) <+> "is not a constructor of" <+> squotes (pretty h) <> ", so it cannot be hidden")
        [] -> return ()
      State.lift (checkNoCycleThrough decls i h)
      let pairs = [(p, a) | (VarU p, a) <- zipPrefix hps args]
          selfT = case declParams decl of
            [] -> VarU v
            ps -> AppU (VarU v) ps
          distinctVars = all isVar args && length (DL.nub args) == length args
          subst ty = instantiateParams pairs ty
      kept <- forM [m | m <- included, memName m `notElem` hidden] $ \m -> case memShape m of
        Left b -> return m {memShape = Left b}
        Right fs -> do
          fs' <- mapM (State.lift . replaceSelf (unfoldAlias decls h) i h args distinctVars selfT . subst) fs
          return m {memShape = Right fs'}
      return kept

    plainMembers origin decl =
      let docs = case declDoc decl of
            ArgDocData _ cs -> cs
            _ -> []
       in case dataBody (declBody decl) of
            Just (DataCtors cs) -> [Member n (Right args) origin (docOf n docs) | (n, args) <- cs]
            Just (DataAlphabet ss) -> [Member n (Left b) origin (docOf n docs) | (n, b) <- ss]
            Nothing -> []

    isVar (VarU (TV x)) = maybe False (isLower . fst) (T.uncons x)
    isVar _ = False

docOf :: Text -> [(Text, ArgDocVars)] -> ArgDocVars
docOf n = maybe defaultValue id . lookup n

names :: [TVar] -> MDoc
names = hsep . punctuate "," . map (squotes . pretty)

freeVars :: TypeU -> [TVar]
freeVars (VarU v@(TV x)) | maybe False (isLower . fst) (T.uncons x) = [v]
freeVars t = concatMap freeVars (typeUChildren t)

-- | An included type's references to itself become references to the type
-- that includes it (COMP-8). That needs the inclusion's arguments to be
-- distinct type variables, and every reference to apply the type to them.
replaceSelf :: (TVar -> [TypeU] -> Maybe TypeU) -> Int -> TVar -> [TypeU] -> Bool -> TypeU -> TypeU -> MorlocMonad TypeU
replaceSelf unfold i h args distinctVars selfT = go Set.empty
  where
    go seen t = case t of
      VarU x | x == h -> if null args then return selfT else irregular
      AppU (VarU x) xs | x == h ->
        if distinctVars && xs == args then return selfT else irregular
      VarU x | Just t' <- unfold x [] -> through seen x t'
      AppU (VarU x) xs | Just t' <- unfold x xs -> through seen x t'
      _ -> traverseTypeUChildren (go seen) t
    through seen x t'
      | Set.member x seen =
          MM.throwSourcedError i $
            "The alias" <+> squotes (pretty x) <+> "refers to itself, so" <+> squotes (pretty h)
              <+> "cannot be included"
      | otherwise = go (Set.insert x seen) t'
    irregular =
      MM.throwSourcedError i $
        squotes (pretty h) <+> "refers to itself, so an inclusion of it is given distinct type variables"
          <+> "and its references to itself apply it to its own parameters"

-- | The expansion of an alias applied to its arguments, if it leads to the
-- type 'h', so that a reference to 'h' through it is seen (COMP-8).
unfoldAlias :: Map.Map TVar Decl -> TVar -> TVar -> [TypeU] -> Maybe TypeU
unfoldAlias decls h x xs = case Map.lookup x decls of
  Just decl
    | declKind decl == TypedefAlias
    , length xs == length (declParams decl)
    , Set.member h (reachFrom decls x) ->
        Just (instantiateParams [(p, a) | (VarU p, a) <- zipPrefix (declParams decl) xs] (declBody decl))
  _ -> Nothing

-- | An included type that is recursive through another declared type
-- cannot have its references to itself replaced, since they sit in that
-- other type (COMP-8). An alias is not such a type: it is expanded.
checkNoCycleThrough :: Map.Map TVar Decl -> Int -> TVar -> MorlocMonad ()
checkNoCycleThrough decls i h =
  case [t | t <- Set.toList (reachFrom decls h), t /= h, not (isAlias t), Set.member h (reachFrom decls t)] of
    t : _ ->
      MM.throwSourcedError i $
        squotes (pretty h) <+> "refers to itself through" <+> squotes (pretty t)
          <> ", so it cannot be included: its references to itself could not be replaced"
    [] -> return ()
  where
    isAlias t = maybe False ((== TypedefAlias) . declKind) (Map.lookup t decls)

-- | The declared types a type's declaration refers to, at any depth.
reachFrom :: Map.Map TVar Decl -> TVar -> Set.Set TVar
reachFrom decls v0 = go Set.empty (Set.toList (direct v0))
  where
    direct v = case Map.lookup v decls of
      Just decl -> Set.fromList [x | x <- heads (declBody decl), Map.member x decls]
      Nothing -> Set.empty
    heads t = case t of
      VarU x -> [x]
      _ -> concatMap heads (typeUChildren t)
    go seen [] = seen
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = go (Set.insert x seen) (Set.toList (direct x) <> xs)

-- | The rules a `data` declaration's constructors follow, on its expanded
-- list (SUM-1, SUM-3, SUM-8, COMP-5).
checkMembers :: Decl -> TVar -> [Member] -> MorlocMonad ()
checkMembers decl v ms = do
  let i = declIdx decl
      bad = MM.throwSourcedError i
  when (null ms) . bad $
    squotes (pretty v) <+> "has no constructors: every constructor it includes is hidden"
  case firstDup [(memName m, m) | m <- ms] of
    Just (a, b) ->
      bad $
        "The constructor" <+> squotes (pretty (memName a)) <+> "is declared by both"
          <+> squotes (pretty (memOrigin a)) <+> "and" <+> squotes (pretty (memOrigin b))
          <+> "in" <+> squotes (pretty v) <> "; hide it from one inclusion, e.g."
          <+> squotes (".." <> pretty (if memOrigin b /= v then memOrigin b else memOrigin a) <+> "hiding (" <> pretty (memName a) <> ")")
    Nothing -> return ()
  case firstDup [(T.toLower (memName m), m) | m <- ms] of
    Just (a, b) ->
      bad $
        "The constructors" <+> squotes (pretty (memName a)) <+> "and" <+> squotes (pretty (memName b))
          <+> "of" <+> squotes (pretty v) <+> "differ only in case; a constructor is matched without regard"
          <+> "to case on the command line, so they could not be told apart"
    Nothing -> return ()
  case ([m | m@(Member _ (Left _) _ _) <- ms], [m | m@(Member _ (Right _) _ _) <- ms]) of
    (s : _, c : _) ->
      bad $
        squotes (pretty v) <+> "mixes the alphabet constructor" <+> squotes (pretty (memName s))
          <+> "(from" <+> squotes (pretty (memOrigin s)) <> ") with the constructor" <+> squotes (pretty (memName c))
          <> ", which has no symbol; an alphabet's constructors each have one"
    _ -> return ()
  case firstDup [(b, m) | m@(Member _ (Left b) _ _) <- ms] of
    Just (a, b) ->
      bad $
        "The constructors" <+> squotes (pretty (memName a)) <+> "and" <+> squotes (pretty (memName b))
          <+> "of" <+> squotes (pretty v) <+> "have the same symbol"
    Nothing -> return ()
  when (any isSymbol ms && not (null (declParams decl))) . bad $
    squotes (pretty v) <+> "is an alphabet, and an alphabet takes no type parameters"
  when (length ms > 256) . bad $
    squotes (pretty v) <+> "has" <+> pretty (length ms)
      <+> "constructors; the limit is 256, so that a tag fits in one byte"
  where
    isSymbol m = either (const True) (const False) (memShape m)
    firstDup :: Ord k => [(k, Member)] -> Maybe (Member, Member)
    firstDup = go Map.empty
      where
        go _ [] = Nothing
        go seen ((k, m) : rest) = case Map.lookup k seen of
          Just prev -> Just (prev, m)
          Nothing -> go (Map.insert k m seen) rest

-- | A module with each of its declarations that includes others replaced by
-- its expansion, and the constructor terms the expansion declares.
rewriteModule :: Expanded -> ExprI -> MorlocMonad ExprI
rewriteModule expanded (ExprI mi (ModE mv es))
  | null [() | ExprI _ (TypE (ExprTypeE Nothing v _ _ _ TypedefEnum)) <- es, Map.member v expanded] =
      return (ExprI mi (ModE mv es))
  | otherwise = do
      mapM_ checkTotalInto es
      es' <- concat <$> mapM one es
      return (ExprI mi (ModE mv es'))
  where
    one x@(ExprI i (TypE (ExprTypeE Nothing v ps _ doc TypedefEnum)))
      | Just ms <- Map.lookup v expanded = do
          let alphabet = [(n, b) | Member n (Left b) _ _ <- ms]
              body
                | not (null alphabet) =
                    LitU (LSet [LitU (LList [LitU (LNat (fromIntegral b)), LitU (LStr n)]) | (n, b) <- DL.sortOn snd alphabet])
                | otherwise =
                    LitU (LList [LitU (LList (LitU (LStr n) : fs)) | Member n (Right fs) _ _ <- ms])
              ordered
                | not (null alphabet) = DL.sortOn memShape ms
                | otherwise = ms
              typeVars = case doc of
                ArgDocData tv _ -> tv
                _ -> defaultValue
              doc' = ArgDocData typeVars [(memName m, memDoc m) | m <- ordered]
              resultT = case ps of
                [] -> VarU v
                _ -> AppU (VarU v) (map (either (VarU . fst) id) ps)
              written = TV (snd (T.breakOnEnd "." (unTVar v)))
              ctorsAt = [(memName m, either (const []) id (memShape m)) | m <- ordered]
          terms <- runAfterLoad $ do
            sp <- Desugar.posOfExprI x
            concat <$> mapM (Desugar.ctorTerms sp written v resultT) (indexed ctorsAt)
          return (ExprI i (TypE (ExprTypeE Nothing v ps body doc' TypedefEnum)) : terms)
    one x = return [x]

    -- a declaration that includes others may derive `TotalInto U8` only
    -- if its expansion takes no arguments (DERIV)
    checkTotalInto :: ExprI -> MorlocMonad ()
    checkTotalInto (ExprI i (IstE Derived (ClassName cls) _ (t : _) _))
      | snd (T.breakOnEnd "." cls) == "TotalInto"
      , Just v <- includedHead (unforall t)
      , Just ms <- Map.lookup v expanded
      , any (\m -> either (const False) (not . null) (memShape m)) ms =
          MM.throwSourcedError i $
            squotes (pretty v) <+> "cannot derive 'TotalInto U8': only a data type whose constructors take no arguments can"
    checkTotalInto _ = return ()
    unforall (ForallU _ t) = unforall t
    unforall t = t
rewriteModule _ e = return e
