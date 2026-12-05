{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.Generalize
Description : Give unsigned top-level definitions their most general types
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

POLY-8: an unsigned top-level definition is inferred once and given the
most general type its body has, which then stands as its signature: it is
checked against it, and each use instantiates it.
-}
module Morloc.Frontend.Generalize (generalize) where

import Control.Monad.Except (catchError, throwError)
import qualified Data.Set as Set
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import Control.Monad.Writer (censor)
import qualified Morloc.Frontend.AST as AST
import Morloc.Frontend.Namespace
import Morloc.Frontend.Treeify (Validation (..), definitionTree, firstPerTerm, unsignedDefs)
import Morloc.Frontend.Rename (displayName)
import Morloc.Frontend.PatternCheck (checkPatterns)
import Morloc.Frontend.Typecheck (checkSigned, checkedTree, inferScheme, typecheckRoot)
import qualified Morloc.Monad as MM

-- | Give each unsigned top-level definition its type.
-- A definition is inferred after the unsigned definitions it refers to, so
-- that it refers to them by their types; definitions that refer to each
-- other are expanded into one another and inferred together. A definition
-- whose type no signature could state keeps no signature, and is expanded
-- into each of its uses.
-- Also returns the typed tree of each definition given a type.
generalize :: Validation -> MorlocMonad (Validation, [AnnoS (Indexed TypeU) ManyPoly Int])
generalize checks = do
  sigs <- MM.gets stateSignatures
  root <- MM.gets stateModuleName
  MM.modify' $ \st ->
    st
      { stateRootUnsigned =
          Set.fromList
            [ v
            | m@(ExprI _ (ModE mv _)) <- validationModules checks
            , Just mv == root
            , (_, v, _) <- unsignedDefs sigs m
            ]
      }
  let byTerm =
        Map.fromList
          [ (k, d)
          | d@(k, _, _) <- firstPerTerm (concatMap (unsignedDefs sigs) (validationModules checks))
          ]
  exports <- MM.gets stateExports
  let GMap idmap _ = sigs
      alone = unreached idmap exports (validationModules checks) (Map.keysSet byTerm)
  (_, typed, trees) <- foldM (visit alone byTerm) (Set.empty, Map.empty, []) (Map.keys byTerm)
  return
    ( checks
        { validationDefs = Map.union (validationDefs checks) typed
        , validationInferred = Set.union (validationInferred checks) (Map.keysSet typed)
        }
    , trees
    )

visit ::
  Map.Map Int Bool ->
  Map.Map Int (Int, EVar, Int) ->
  (Set.Set Int, Map.Map Int (Int, EVar), [AnnoS (Indexed TypeU) ManyPoly Int]) ->
  Int ->
  MorlocMonad (Set.Set Int, Map.Map Int (Int, EVar), [AnnoS (Indexed TypeU) ManyPoly Int])
visit alone byTerm (seen, typed, trees) k
  | Set.member k seen = return (seen, typed, trees)
  | otherwise = case Map.lookup k byTerm of
      Nothing -> return (seen, typed, trees)
      Just d@(_, v, i) -> do
        let seen1 = Set.insert k seen
            attempt tree = case valueCycle [] tree of
              Just ring -> Refused <$> cycleError i ring
              Nothing -> do
                before <- MM.get
                r <- (Right <$> inferScheme tree) `catchError` (return . Left)
                case r of
                  -- A definition left to its uses is checked there. One with
                  -- none has only its patterns judged here: the root's own
                  -- type errors may be settled by the types a use gives it.
                  Right (Left why) | Just warns <- Map.lookup k alone -> do
                    MM.put before
                    root <- program (typecheckRoot tree)
                    either (const (return (Done (Left why)))) (patterns warns why) root
                  Right x -> return (Done x)
                  Left e@(Fault _ _) -> throwError e
                  -- SIG-10: a definition inference refuses is an error
                  -- unless it checks as an export would.
                  Left e -> do
                    MM.put before
                    root <- program (typecheckRoot tree)
                    st <- MM.get
                    let why = "inference failed:" <+> message st e
                    case (root, Map.lookup k alone) of
                      (Left e', _) -> return (Refused e')
                      (Right t, Just warns) -> patterns warns why t
                      (Right _, Nothing) -> return (Done (Left why))
            patterns warns why t =
              either Refused (const (Done (Left why)))
                <$> program ((if warns then id else censor (const [])) (checkPatterns [t] []))
        firstPass <- scratchBy (either (const Nothing) refusedAttempt) $ do
          tree <- definitionTree d
          deps <- referenced byTerm tree
          case filter (`Set.notMember` seen1) deps of
            [] -> Right <$> attempt tree
            pending -> return (Left pending)
        (seen', typed', trees', inferred) <- case firstPass of
          Right (Left pending) -> do
            (s', t', ts') <- foldM (visit alone byTerm) (seen1, typed, trees) pending
            r <- scratchBy refusedAttempt (definitionTree d >>= attempt)
            return (s', t', ts', r)
          Right (Right r) -> return (seen1, typed, trees, Right r)
          Left e -> return (seen1, typed, trees, Left e)
        case inferred of
          Right (Refused e) -> throwError e
          Right (Done (Right et)) -> do
            install k (Just et)
            ok <- scratch (definitionTree d >>= checkSigned)
            case ok of
              Right c -> do
                MM.sayV $ "generalized" <+> pretty v <+> "::" <+> tupled (map pretty (Set.toList (econs et))) <+> "=>" <+> pretty (etype et)
                return (seen', Map.insert k (i, v) typed', checkedTree c : trees')
              Left e -> do
                st <- MM.get
                throwError . Fault (Just (AtNode i)) $
                  "The type inferred for" <+> squotes (pretty (displayName v)) <> "," <+> pretty (etype et)
                    <> ", does not check against its definition; a signature avoids this:" <+> message st e
          Right (Done (Left why)) -> do
            MM.sayV $ "not generalized" <+> pretty v <> ":" <+> why
            return (seen', typed', trees')
          Left e -> do
            st <- MM.get
            MM.sayV $ "not generalized" <+> pretty v <> ": its tree could not be collected:" <+> MM.makeMorlocError st e
            return (seen', typed', trees')

-- | The unsigned definitions no export, signed definition, instance or
-- other definition refers to, so that no later check reaches their bodies.
-- Each is paired with whether its pattern warnings are reported: the trees
-- of definitions that refer to each other expand one another, so only the
-- first of such a group reports them.
unreached :: Map.Map Int Int -> [Int] -> [ExprI] -> Set.Set Int -> Map.Map Int Bool
unreached idmap exports modules unsigned =
  Map.fromList [(k, k == minimum (Set.toList (group k))) | k <- Set.toList unsigned, not (used k)]
  where
    tops = [x | ExprI _ (ModE _ es) <- modules, x <- es]
    owner (ExprI i (AssE _ _ _)) = Map.lookup i idmap >>= \o -> if Set.member o unsigned then Just o else Nothing
    owner _ = Nothing
    edges = Map.fromListWith Set.union [(o, Set.intersection unsigned (Set.fromList (refs x))) | x <- tops, Just o <- [owner x]]
    roots = Set.fromList (mapMaybe (`Map.lookup` idmap) exports <> concat [refs x | x <- tops, isNothing (owner x)])
    next o = Map.findWithDefault Set.empty o edges
    reach = go Set.empty . Set.toList
      where
        go seen [] = seen
        go seen (o : os)
          | Set.member o seen = go seen os
          | otherwise = go (Set.insert o seen) (Set.toList (next o) <> os)
    fromRoots = reach roots
    reachFrom k = reach (next k)
    used k =
      Set.member k fromRoots
        || or [Set.notMember o (reachFrom k) | (o, ts) <- Map.toList edges, o /= k, Set.member k ts]
    group k = Set.insert k (Set.filter (Set.member k . reachFrom) (reachFrom k))
    refs (ExprI gi e) =
      [j | VarE _ _ <- [e], Just j <- [Map.lookup gi idmap]] <> case e of
        AssE _ b ws -> concatMap refs (b : ws)
        IstE _ _ _ _ body -> concatMap refs body
        _ -> concatMap refs (AST.exprIChildren e)

-- | An action's result, or the program error it raised; a compiler fault
-- is raised.
program :: MorlocMonad a -> MorlocMonad (Either MorlocError a)
program act = (Right <$> act) `catchError` \e -> case e of
  Fault _ _ -> throwError e
  _ -> return (Left e)

-- | The outcome of inferring a definition: its scheme, or the reason it has
-- none; or the error that refuses it.
data Attempt = Done (Either MDoc EType) | Refused MorlocError

-- | A back-edge reached outside every lambda: a value that needs itself
-- (BIND-7), with the definitions around it from the one it names, each
-- with its term index.
valueCycle :: [(EVar, Int)] -> AnnoS Int ManyPoly Int -> Maybe [(EVar, Int)]
valueCycle path (AnnoS _ c e) = case e of
  CallS w -> Just (dropWhile ((/= w) . fst) (reverse path))
  LamS _ _ -> Nothing
  VarS w _ -> found ((w, c) : path)
  _ -> found path
  where
    found p = case [r | Just r <- foldExprS (\x -> [valueCycle p x]) e] of
      (r : _) -> Just r
      [] -> Nothing

-- | The BIND-7 error for a ring of bindings, at the definition of its first.
cycleError :: Int -> [(EVar, Int)] -> MorlocMonad MorlocError
cycleError i ring = case ring of
  ((w, c) : _) -> do
    GMap idmap _ <- MM.gets stateSignatures
    sites <- MM.gets stateDefinitionSite
    let at = fromMaybe i (Map.lookup c idmap >>= (`Map.lookup` sites))
        names = map (name . fst) ring
    return . Rejected (AtNode at) $
      "The bindings" <+> hsep (punctuate " ->" (names <> take 1 names))
        <+> "form a cycle, and computing" <+> name w <+> "needs the value of" <+> name w <+> "itself"
  [] -> return (Fault (Just (AtNode i)) "a value cycle with no bindings")
  where
    name x = squotes (pretty (displayName x))

-- | The unsigned top-level terms a definition's tree expands.
referenced :: Map.Map Int (Int, EVar, Int) -> AnnoS Int ManyPoly Int -> MorlocMonad [Int]
referenced byTerm tree = do
  GMap idmap _ <- MM.gets stateSignatures
  return
    [ j
    | AnnoS gi _ (VarS _ (MonomorphicExpr Nothing (_ : _))) <- annoNodes tree
    , Just j <- [Map.lookup gi idmap]
    , Map.member j byTerm
    ]

-- | An error's text, without the location a message it is quoted in has.
message :: MorlocState -> MorlocError -> MDoc
message st e = case e of
  Rejected _ m -> m
  Fault _ m -> m
  _ -> MM.makeMorlocError st e

install :: Int -> Maybe EType -> MorlocMonad ()
install k et = do
  GMap idmap sigmap <- MM.gets stateSignatures
  case Map.lookup k sigmap of
    Just (Monomorphic t) ->
      MM.modify' $ \s -> s {stateSignatures = GMap idmap (Map.insert k (Monomorphic t {termGeneral = et}) sigmap)}
    _ -> MM.throwCompilerBug $ "term" <+> pretty k <+> "is generalized, but it is not a monomorphic term"

-- | Run an action on a copy of the state, which is then restored: collecting
-- and checking copy index-keyed state. A program's error is returned; a
-- compiler fault is raised.
scratch :: MorlocMonad a -> MorlocMonad (Either MorlocError a)
scratch = scratchBy (const Nothing)

-- | 'scratch' that raises the refusal a result carries, in the state the
-- action left, whose indices its location names.
scratchBy :: (a -> Maybe MorlocError) -> MorlocMonad a -> MorlocMonad (Either MorlocError a)
scratchBy refusal act = do
  before <- MM.get
  r <- (Right <$> act) `catchError` (return . Left)
  case r of
    Left e@(Fault _ _) -> throwError e
    Right x | Just e <- refusal x -> throwError e
    _ -> MM.put before >> return r

refusedAttempt :: Attempt -> Maybe MorlocError
refusedAttempt (Refused e) = Just e
refusedAttempt _ = Nothing
