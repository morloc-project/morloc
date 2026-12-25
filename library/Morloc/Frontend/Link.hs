{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Morloc.Frontend.Link
Description : Link terms, sources, and typeclasses into 'MorlocState'
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

Walks the module DAG bottom-up and populates 'MorlocState' with signatures
('stateSignatures'), typeclass instances ('stateInstances'), and name
mappings ('stateName'). This is the bridge between the parsed AST and the
state-based representation consumed by 'Treeify'.
-}
module Morloc.Frontend.Link (link, checkRsize) where

import Data.Char (isAlphaNum, isUpper)
import Data.List (partition)
import qualified Data.List as List
import Morloc.Data.Zip (indexed, zipSame)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Morloc.BaseTypes as BT
import qualified Morloc.Data.DAG as DAG
import Morloc.Data.Doc
import Morloc.Data.Map (Map)
import qualified Morloc.Data.Map as Map
import qualified Morloc.Data.Text as DT
import qualified Morloc.Frontend.AST as AST
import Morloc.Frontend.Instances
  ( MethodTerm (..)
  , ResolveError (..)
  , allMethodTerms
  , defaultPolicy
  , explainResolveError
  , insertClassInfo
  , insertInstanceDecl
  , keyConstraint
  , keyNames
  , mkInstanceDecl
  , packableWireFundep
  , renameConstraint
  , resolve
  , superclassObligations
  )
import Morloc.Frontend.Namespace
import Morloc.Frontend.Rename (displayName)
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE
import Morloc.Typecheck.Internal (prettyConstraint, qualify, collectEffVarNames, unqualify)

-- The following terms are modified in morloc state
--  * stateSignatures :: GMap Int Int SignatureSet -- links terms to types
--    - update SignatureSet when ClsE is encountered
--    - add term entry when any term is encountered
--  * stateInstances :: InstanceEnv -- the classes and instances of the program
--    - update when ClsE or IstE is encountered
--  * stateName :: Map Int EVar
--    - update when term is encountered (same places as stateSignature term updates)

-- when each new module is entered, the keys for linkTerms and linkClasses is
-- rewritten based on the AliasedSymbol edge aliases
data LinkState = LinkState
  { linkTerms :: Map EVar Int
  -- ^ stateSignatures index 2
  , linkClasses :: Map ClassName (Int, Typeclass Signature, Map EVar Int)
  -- ^ maps class methods into stateSignatures index 2
  }

{- | Synthesize the module DAG bottom-up, linking all terms, sources,
typeclass instances, and declarations into 'MorlocState'.
-}
link :: DAG MVar [AliasedSymbol] ExprI -> MorlocMonad ()
link d0 = do
  mayResult <- DAG.synthesizeNodes synth d0
  case mayResult of
    Nothing -> MM.throwCompilerBug "the module graph has a cycle after loading"
    (Just _) -> do
      -- CLS-20: Packable's wire argument is the only dependent one.
      MM.modify' (\ms -> let env = stateInstances ms in ms {stateInstances = env {ieFundeps = packableWireFundep (ieClasses env)}})
      checkSuperclasses
      checkConstrainedVars d0

-- | A constrained type variable occurs in its signature's type, or a dependency
-- determines it from variables that do (CLS-18, CLS-20). Only a Type-kinded
-- variable can be undetermined: a Nat or row variable has its own carrier.
checkConstrainedVars :: DAG MVar [AliasedSymbol] ExprI -> MorlocMonad ()
checkConstrainedVars d0 = do
  fundeps <- MM.gets (ieFundeps . stateInstances)
  let check (ExprI i (SigE s)) = checkSignature fundeps i s
      check (ExprI i (ClsE (Typeclass _ _ _ ms))) = mapM_ (checkSignature fundeps i) ms
      check _ = return ()
  mapM_ (AST.checkExprI check) (DAG.nodes d0)
  where
    checkSignature :: Map ClassName [Int] -> Int -> Signature -> MorlocMonad ()
    checkSignature fundeps i (Signature v _ et) =
      let cs = Set.toList (econs et)
          body = snd (unqualify (etype et))
          known = closure fundeps cs (Set.fromList (map fst (varForms body) <> collectEffVarNames body))
       in case [(cls, u) | Constraint cls ts <- cs, u <- plainVars ts, Set.notMember u known] of
            [] -> return ()
            ((cls, u) : _) ->
              MM.throwSourcedError i $
                "The constraint" <+> squotes (pretty cls) <+> "in the signature of" <+> squotes (pretty (displayName v))
                  <+> "names the type variable" <+> squotes (pretty u)
                  <> ", which the signature's type does not mention, so no use of the term could determine it (CLS-18)."

    closure fundeps cs known =
      let known' = Set.union known (Set.fromList (concatMap (determined fundeps known) cs))
       in if known' == known then known else closure fundeps cs known'

    determined fundeps known (Constraint cls ts) =
      let deps = Map.findWithDefault [] cls fundeps
          (dependent, selecting) = partition ((`elem` deps) . fst) (indexed ts)
       in if all (`Set.member` known) (plainVars (map snd selecting)) then plainVars (map snd dependent) else []
    determined _ _ _ = []

    plainVars ts = [u | (u@(TV n), VarPlain) <- concatMap varForms ts, isTypeVariableName n]

synth ::
  MVar ->
  ExprI ->
  [(MVar, [AliasedSymbol], LinkState)] ->
  MorlocMonad LinkState
synth k0 e0 edges = do
  let methods = localClassMethods e0
  inheritedState <- mapM (realiasLinkState k0) edges >>= mergeLinkStates k0 (localSignatureNames e0 <> methods)
  -- SUM-2: a type declared here and an imported type of the same name may
  -- not share a constructor name
  case [v | v <- Set.toList (localSignatureNames e0), isCtorTermName v, Map.member v (linkTerms inheritedState)] of
    v : _ ->
      throwInheritanceError k0 $
        "The constructor" <+> squotes (pretty (ctorUserName v))
          <+> "is declared here by a type of the same name as an imported type that also has it"
          <> "; types of one name whose constructors share a name cannot both be in scope"
    [] -> return ()
  checkOneSignature inheritedState e0
  finalState <- addLocalState k0 methods e0 inheritedState
  _ <- linkLocalTerms k0 finalState e0
  return finalState

-- | A module gives a term at most one signature (SIG-6), counting class
-- method signatures. A signature for a term the module imports by name
-- contradicts the import (SIG-8); one for a term that came in with a whole
-- module declares a new term in its place (SIG-7), since the link of the
-- module's own terms starts from its own signatures. A class method named
-- like a term imported with a whole module is refused (CLS-3).
checkOneSignature :: LinkState -> ExprI -> MorlocMonad ()
checkOneSignature imported (ExprI _ (ModE _ es)) = go Set.empty sigs
  where
    sigs =
      [ (i, v, isMethod)
      | ExprI i e <- es
      , (v, isMethod) <- case e of
          SigE (Signature v' _ _) -> [(v', False)]
          ClsE (Typeclass _ _ _ ms) -> [(v', True) | Signature v' _ _ <- ms]
          _ -> []
      ]
    -- names an un-namespaced import list brings into scope, with the name
    -- each is exported as; a class brings its methods
    named = Map.fromList $
      [ (alias, orig)
      | ExprI _ (ImpE (Import _ (Just syms) _ Nothing)) <- es
      , AliasedTerm orig alias <- syms
      ]
        <> [ (m, m)
           | ExprI _ (ImpE (Import _ (Just syms) _ Nothing)) <- es
           , cls <- concatMap className syms
           , Just (_, _, methods) <- [Map.lookup cls (linkClasses imported)]
           , m <- Map.keys methods
           ]
    -- an upper-case name in an import list is a type or a class
    className (AliasedClass c _) = [c]
    className (AliasedType (TV t) _) = [ClassName t]
    className _ = []
    go :: Set.Set EVar -> [(Int, EVar, Bool)] -> MorlocMonad ()
    go _ [] = return ()
    go seen ((i, v, isMethod) : rest)
      | Just orig <- Map.lookup v named =
          MM.throwSourcedError i $
            "A signature for" <+> squotes (pretty v)
              <> ", which this module imports by name: a term has one signature."
              <+> "Import it under another name (`" <> pretty orig <+> "as other`),"
              <+> "or leave it out of the import list to declare a new" <+> squotes (pretty v) <> "."
      | Set.member v seen =
          MM.throwSourcedError i $
            "A second signature for" <+> squotes (pretty v)
              <> ": a term has one signature, though it may have many implementations."
      | isMethod && Map.member v (linkTerms imported) =
          MM.throwSourcedError i $
            "The class method" <+> squotes (pretty v)
              <+> "has the name of a term this module imports with its whole module."
              <+> "Import that module with a list that leaves out" <+> squotes (pretty v)
              <> ", or rename the method."
      | otherwise = go (Set.insert v seen) rest
checkOneSignature _ _ = return ()

-- | The names a module gives its own top-level signatures (SIG-7).
localSignatureNames :: ExprI -> Set.Set EVar
localSignatureNames (ExprI _ (ModE _ es)) = Set.fromList [v | ExprI _ (SigE (Signature v _ _)) <- es]
localSignatureNames _ = Set.empty

-- | The methods of the classes a module declares.
localClassMethods :: ExprI -> Set.Set EVar
localClassMethods (ExprI _ (ModE _ es)) =
  Set.fromList [v | ExprI _ (ClsE (Typeclass _ _ _ sigs)) <- es, Signature v _ _ <- sigs]
localClassMethods _ = Set.empty

-- Will raise error if any import term is absent in the linkstate list
realiasLinkState ::
  MVar -> (MVar, [AliasedSymbol], LinkState) -> MorlocMonad (MVar, MVar, LinkState)
realiasLinkState m1 (m2, ss, s) = do
  termmap <-
    mergeValues "terms" $
      map (\(n, a) -> (a, Map.lookup n (linkTerms s))) [(n, a) | AliasedTerm n a <- ss]
  classmap <-
    mergeValues "classes" $
      [ (orig, qualifyMethods orig alias <$> Map.lookup orig (linkClasses s))
      | AliasedClass orig alias <- ss
      ]
  return (m1, m2, LinkState termmap classmap)
  where
    -- A class keeps its own name; under a namespace its methods are in
    -- scope qualified, as the class is (MOD-20).
    qualifyMethods (ClassName orig) (ClassName alias) (i, tcls, methods)
      | orig == alias = (i, tcls, methods)
      | otherwise =
          let ns = DT.take (DT.length alias - DT.length orig) alias
           in (i, tcls, Map.mapKeys (\(EV v) -> EV (ns <> v)) methods)

    mergeValues :: (Ord k, Show k) => String -> [(k, Maybe v)] -> MorlocMonad (Map k v)
    mergeValues msg xs = case [v | (v, Nothing) <- xs] of
      [] -> return $ Map.fromList [(v, i) | (v, Just i) <- xs]
      missing -> MM.throwCompilerBug $ "undefined" <+> pretty msg <+> "imports:" <+> viaShow missing

throwInheritanceError :: MVar -> MDoc -> MorlocMonad a
throwInheritanceError m msg = MM.throwRejected $ "In module" <+> squotes (pretty m) <> ":" <+> msg

-- All LinkState objects whould have already been renamed by realiasLinkState.
--
-- will raise error if
--   1. if multiple separate typeclasses are imported under the same name
--   2. if any imported term overlaps with a typeclass method
--   3. if multiple separate terms are imported under the same name
--
-- This function needs to iterate through the imports such that the modules
-- involved with conflicts can be identified for better error messages. So all
-- imported terms are first pooled, then iterated through one-by-one checking
-- for conflicts. Term identity is based on index, which maps one-to-one to type
-- or class signature.
mergeLinkStates :: MVar -> Set.Set EVar -> [(MVar, MVar, LinkState)] -> MorlocMonad LinkState
mergeLinkStates m0 shadowed imps = do
  -- Set EVar
  let terms = Set.unions $ [Map.keysSet s | (_, _, LinkState s _) <- imps]
      -- Set ClassName
      classes = Set.unions $ [Map.keysSet s | (_, _, LinkState _ s) <- imps]
      -- Map EVar [(MVar, Int)]
      termGroups =
        Map.fromSet
          (\k -> catMaybes [(,,) m1 m2 <$> Map.lookup k (linkTerms s) | (m1, m2, s) <- imps])
          terms
      -- Map ClassName [(MVar, (Int, Map EVar Int))]
      classGroups =
        Map.fromSet
          (\k -> catMaybes [(,,) m1 m2 <$> Map.lookup k (linkClasses s) | (m1, m2, s) <- imps])
          classes

  termmap <- Map.mapWithKeyM mergeTerms termGroups
  classmap <- Map.mapWithKeyM mergeClasses classGroups
  _ <- checkTermClassConflicts termmap classmap
  return $ LinkState termmap classmap
  where
    mergeTerms :: EVar -> [(MVar, MVar, Int)] -> MorlocMonad Int
    mergeTerms v [] = MM.throwCompilerBug $ "no import of term" <+> squotes (pretty v)
    mergeTerms _ [(_, _, i)] = return i
    mergeTerms v ((m1, importMod1, i) : (_, importMod2, j) : xs)
      | i == j = mergeTerms v ((m1, importMod1, j) : xs)
      -- same-named types whose constructors share a name (SUM-2)
      | isCtorTermName v =
          throwInheritanceError m0 $
            "The constructor" <+> squotes (pretty (ctorUserName v))
              <+> "of two different types named" <+> squotes (pretty (DT.drop 1 (DT.dropWhile (/= '%') (unEVar v))))
              <+> "is in scope, from modules" <+> squotes (pretty importMod1) <+> "and" <+> squotes (pretty importMod2)
              <> "; types of one name whose constructors share a name cannot both be in scope"
      -- the module declares its own term of this name (SIG-7)
      | Set.member v shadowed = return i
      | otherwise =
          throwInheritanceError m0 $
            "Illegal masking of type signatures for" <+> squotes (pretty v)
              <> "\n It is imported from modules"
                <+> squotes (pretty importMod1)
                <+> "and"
                <+> squotes (pretty importMod2)
              <> "\n Terms may have multiple implementations but not multiple type signatures"

    mergeClasses ::
      ClassName -> [(MVar, MVar, (Int, a, Map EVar Int))] -> MorlocMonad (Int, a, Map EVar Int)
    mergeClasses v [] = MM.throwCompilerBug $ "no import of class" <+> squotes (pretty v)
    mergeClasses _ [(_, _, x)] = return x
    mergeClasses v ((_, m1b, (i, _, ms1)) : (m2a, m2b, (j, tcls, ms2)) : xs)
      | i == j = mergeClasses v ((m2a, m2b, (j, tcls, Map.union ms1 ms2)) : xs)
      | otherwise =
          throwInheritanceError m0 $
            "\n  Cannot merge non-eqivalent definitions of typeclass"
              <+> squotes (pretty v)
              <+> "\n  Definitions are imported from modules"
              <+> squotes (pretty m1b)
              <+> "and"
              <+> squotes (pretty m2b)

    checkTermClassConflicts :: Map EVar Int -> Map ClassName (Int, a, Map EVar Int) -> MorlocMonad ()
    checkTermClassConflicts me mc = case catMaybes . map (checkTermClassConflict me) $ Map.toList mc of
      [] -> return ()
      ((cls, vs) : _) ->
        throwInheritanceError m0 $
          "\n  The following terms are defined both as polymorphic terms in typeclass"
            <+> squotes (pretty cls)
            <+> "and as independent monomorphic terms:"
            <+> list (map pretty vs)

    checkTermClassConflict ::
      Map EVar Int -> (ClassName, (Int, a, Map EVar Int)) -> Maybe (ClassName, [EVar])
    checkTermClassConflict me (cls, (_, _, mc)) = case Set.toList (Set.intersection (Map.keysSet me) (Map.keysSet mc)) of
      [] -> Nothing
      conflicts -> Just (cls, conflicts)

-- updates stateSignature index 2
-- | `localMethods` are the methods of the classes the module declares.
addLocalState :: MVar -> Set.Set EVar -> ExprI -> LinkState -> MorlocMonad LinkState
addLocalState m0 localMethods e0 s0 = do
  s1 <- findDefs e0 s0
  (_, s2) <- findFreeDefs e0 (Set.empty, s1)
  return s2
  where

    -- Iterate through the expression and add signatures and typeclasses. This
    -- needs to be done before the sources, declarations, and instances are
    -- added, since these all need to augment code that has already be indexed.
    findDefs (ExprI sigIndex (SigE (Signature v _ e))) lstate = do
      -- get the (GMap Int Int SigantureSet) map from state
      (GMap idmap sigmap) <- MM.gets stateSignatures
      -- define a new monomorphic term with no implementations
      let sigset = Monomorphic (TermTypes (Just e) [] [])
          sigmap' = Map.insert sigIndex sigset sigmap
      -- update state with the signature, the signature index will be linked to by
      -- all future terms of this type (even after they have been aliased)
      MM.modify' (\s -> s {stateSignatures = GMap idmap sigmap'})
      -- update the map between term names and signature indices
      return $ lstate {linkTerms = Map.insert v sigIndex (linkTerms lstate)}
    -- create new entries for class definitions and type signatures
    findDefs (ExprI clsIndex (ClsE tcls@(Typeclass constraints cls vs sigs))) lstate = do
      -- get sigmap
      (GMap idmap sigmap) <- MM.gets stateSignatures
      -- generate an index for each signature in this typeclass
      sigsIdx <- mapM (\sig -> (,) <$> MM.getCounter <*> pure sig) sigs
      -- add these new typeclass methods to stateSignatures as polymorphic entries
      let sigmap' = foldr (\(i, Signature v _ t) m -> Map.insert i (Polymorphic cls v t) m) sigmap sigsIdx

      case [c | c <- constraints, not (isClassConstraint c)] of
        c : _ ->
          MM.throwSourcedError clsIndex $
            "The context of the class" <+> squotes (pretty cls) <+> "holds" <+> prettyConstraint c
              <> ", but a class context may hold only class constraints"
        [] -> return ()

      methods <- MM.gets (ieMethods . stateInstances)
      sequence_
        [ throwInheritanceError m0 $
            "The typeclasses"
              <+> squotes (pretty cls2)
              <+> "and"
              <+> squotes (pretty cls)
              <+> "have conflicting definitions of the term"
              <+> squotes (pretty v)
        | Signature v _ _ <- sigs
        , Just (cls2, _) <- [Map.lookup v methods]
        ]

      -- update morloc state
      MM.modify'
        ( \s ->
            s
              { stateSignatures = GMap idmap sigmap'
              , stateInstances =
                  insertClassInfo cls
                    (ClassInfo vs constraints (Map.fromList [(v, et) | Signature v _ et <- sigs]) m0)
                    (stateInstances s)
              }
        )

      let vmap = Map.fromList [(v, i) | (i, Signature v _ _) <- sigsIdx]
          classes = Map.insert cls (clsIndex, tcls, vmap) (linkClasses lstate)
      return $ lstate {linkClasses = classes}
    -- Register a declared effect into the global effect registry. The
    -- compiler hardcodes no effect names or escapability; this is the
    -- only place effects enter 'stateEffects'. A label re-declared with
    -- a different escapability is a hard error.
    findDefs (ExprI _ (EffE lbl esc)) lstate = do
      effs <- MM.gets stateEffects
      case Map.lookup lbl effs of
        Just esc'
          | esc' /= esc ->
              MM.throwRejected $
                "Conflicting effect declarations for" <+> squotes (pretty lbl)
                  <> ": declared both as escapable and inescapable"
        _ -> MM.modify' (\s -> s {stateEffects = Map.insert lbl esc (stateEffects s)})
      return lstate
    -- We only search for definitions at the top level. This may be the top-level
    -- inside of a where statement.
    findDefs (ExprI _ (ModE _ es)) lstate = foldrM findDefs lstate es
    -- All other types return the map unchanged
    findDefs _ lstate = return lstate

    -- Handle assignments that do not have signatures. One named like a
    -- method of a class this module declares gets no term of its own: it is
    -- linked to the method, where it is refused (CLS-3).
    findFreeDefs (ExprI _ (AssE v _ _)) (terms, lstate)
      | Set.member v terms || Map.member v (linkTerms lstate) || Set.member v localMethods = return (terms, lstate)
      | otherwise = do
          -- make new index to use for all definitions of this term
          idx <- MM.getCounter
          (GMap idmap sigmap) <- MM.gets stateSignatures
          -- define a new monomorphic term with no implementation and no type
          let sigset = Monomorphic (TermTypes Nothing [] [])
              sigmap' = Map.insert idx sigset sigmap
              terms' = Set.insert v terms
          MM.modify' (\s -> s {stateSignatures = GMap idmap sigmap'})
          let lstate' = lstate {linkTerms = Map.insert v idx (linkTerms lstate)}
          return (terms', lstate')
    findFreeDefs (ExprI _ (LetE bindings body)) s = do
      s' <- foldrM (\(_, e) s0' -> findFreeDefs e s0') s bindings
      findFreeDefs body s'
    findFreeDefs (ExprI _ (ModE _ es)) s = foldrM findFreeDefs s es
    findFreeDefs (ExprI _ (IfE c t e)) s = findFreeDefs c s >>= findFreeDefs t >>= findFreeDefs e
    findFreeDefs (ExprI _ (DoBlockE e)) s = findFreeDefs e s
    findFreeDefs (ExprI _ (EvalE e)) s = findFreeDefs e s
    findFreeDefs (ExprI _ (IntrinsicE _ es)) s = foldrM findFreeDefs s es
    findFreeDefs _ s = return s

toCondensedState :: LinkState -> Map EVar (Int, Maybe (Typeclass Signature))
toCondensedState s = Map.union terms classes
  where
    terms = Map.map (\i -> (i, Nothing)) (linkTerms s)
    classes =
      Map.fromList . concat $
        [ [(v, (i, Just tcls)) | (v, i) <- Map.toList emap]
        | (_, tcls, emap) <- Map.elems (linkClasses s)
        ]

-- link source, declaration, and instance to stateSignature index 2
-- link terms to stateSignature index 1 and stateName
linkLocalTerms :: MVar -> LinkState -> ExprI -> MorlocMonad ()
linkLocalTerms m0 s0 e0 = linkLocal Set.empty s0 (toCondensedState s0) e0
  where
    -- The constructor terms in scope by the name they are written as
    -- (SUM-2). A local name never starts upper-case, so no scope inside the
    -- module shadows one.
    ctorsByName :: Map EVar [Int]
    ctorsByName =
      Map.map List.nub $
        Map.fromListWith (flip (<>)) [(ctorUserName v, [k]) | (v, k) <- Map.toList (linkTerms s0), isCtorTermName v]

    -- link a definition's body @e@ and its where block @es@ in the scope the
    -- where block opens, recording @ownerIdx@ as the owner of each where-bound
    -- term
    linkScoped bnds c ownerIdx e es = do
      let (bnds', c') = case e of
            (ExprI _ (LamE vs _)) ->
              ( foldr Set.insert bnds vs
              , c {linkTerms = foldr Map.delete (linkTerms c) vs}
              )
            _ -> (bnds, c)
      c'' <- foldrM (addLocalState m0 Set.empty) c' (e : es)
      let owned = [ w | ExprI _ (AssE w _ _) <- es ]
      MM.modify' $ \ms -> ms
        { stateWhereOwner = foldr
            (\w m -> maybe m (\wi -> Map.insert wi ownerIdx m) (Map.lookup w (linkTerms c'')))
            (stateWhereOwner ms)
            owned
        }
      mapM_ (linkLocal bnds' c'' (toCondensedState c'')) (e : es)

    -- link a new source statement to its type in morloc state
    linkLocal ::
      Set EVar -> LinkState -> Map EVar (Int, Maybe (Typeclass Signature)) -> ExprI -> MorlocMonad ()
    linkLocal _ _ cs (ExprI i (SrcE src)) = do
      let byCtor = case Map.lookup (srcAlias src) ctorsByName of
            Just [k] -> Just (k, Nothing)
            _ -> Nothing
      case Map.findWithDefault [] (srcAlias src) ctorsByName of
        (_ : _ : _) | Map.notMember (srcAlias src) cs ->
          MM.throwSourcedError i $
            "Source term" <+> squotes (pretty (srcAlias src))
              <+> "names a constructor of more than one type, so it is not known which one it implements"
        _ -> return ()
      case maybe byCtor Just (Map.lookup (srcAlias src) cs) of
        -- A source with no associated type signature may be a constructor.
        -- If it is a term, then it must have a signature if it is to be used, but
        -- its use will raise a dedicated error later. So we let it pass for now.
        Nothing -> return ()
        (Just (_, Just (Typeclass _ cls _ _))) ->
          MM.throwSourcedError i $
            "Source term"
              <+> squotes (pretty (srcAlias src))
              <+> "conflicts with the same term in typeclass"
              <+> squotes (pretty cls)
        (Just (termIdx, Nothing)) -> do
          (GMap idmap sigmap) <- MM.gets stateSignatures
          case Map.lookup termIdx sigmap of
            Nothing ->
              MM.throwCompilerBugAt i $ "the term of source" <+> squotes (pretty (srcAlias src)) <+> "has no signature set"
            (Just (Monomorphic tt)) -> do
              let srcTerm = (m0, Idx i src)
                  tt' = tt {termConcrete = srcTerm : termConcrete tt}
                  sigmap' = Map.insert termIdx (Monomorphic tt') sigmap
                  idmap' = Map.insert i termIdx idmap
              MM.modify' (\s -> s
                { stateSignatures = GMap idmap' sigmap'
                , stateDefinitionSite = Map.insertWith (\_ old -> old) termIdx i (stateDefinitionSite s)
                })
            (Just (Polymorphic cls _ _)) ->
              MM.throwCompilerBugAt i $
                "the term of source" <+> squotes (pretty (srcAlias src)) <+> "is a method of" <+> squotes (pretty cls)

    -- link a new declaration to its type in morloc state and recurse into its
    -- local where block as needed
    linkLocal bnds c cs (ExprI i (AssE v e@(ExprI ei _) es)) = do
      updateName i v
      case Map.lookup v cs of
        Nothing -> MM.throwCompilerBugAt i $ "the declaration of" <+> squotes (pretty v) <+> "has no term"
        (Just (_, Just (Typeclass _ cls _ _))) ->
          MM.throwSourcedError i $
            "Declared term" <+> squotes (pretty v) <+> "overlaps a term in typeclass" <+> squotes (pretty cls)
              <> "; define it in an instance of" <+> squotes (pretty cls)
        (Just (termIdx, Nothing)) -> do
          (GMap idmap sigmap) <- MM.gets stateSignatures
          case Map.lookup termIdx sigmap of
            Nothing ->
              MM.throwCompilerBugAt i $ "the term of" <+> squotes (pretty v) <+> "has no signature set"
            (Just (Monomorphic tt)) -> do
              let tt' = tt {termDecl = e : termDecl tt}
                  sigmap' = Map.insert termIdx (Monomorphic tt') sigmap
                  idmap' = Map.insert i termIdx idmap
              MM.modify' (\ms -> ms
                { stateSignatures = GMap idmap' sigmap'
                , stateDefinitionSite = Map.insert termIdx i (stateDefinitionSite ms)
                , stateDeclOf = Map.insert ei i (stateDeclOf ms)
                })
              linkScoped bnds c termIdx e es
            (Just (Polymorphic cls _ _)) ->
              MM.throwCompilerBugAt i $
                "the term of" <+> squotes (pretty v) <+> "is a method of" <+> squotes (pretty cls)
    linkLocal bnds c _ (ExprI i (IstE origin cls ctx ts es)) = do
      case Map.lookup cls (linkClasses c) of
        -- The runtime handles' representation is an address, not a value
        -- of their own (NEWT-7).
        _ | origin == Derived
          , m0 == MV "internal"
          , [_, h] <- ts
          , extractKey h `elem` [BT.ifileVar, BT.istreamVar, BT.ostreamVar, BT.cellVar, BT.patternChainVar, BT.collectVar] ->
              return ()
        -- A derived instance is of the compiler's class: one that merely
        -- shares its name is not given it. A newtype's own conversions are
        -- skipped without that class; a `deriving` clause cannot be.
        found
          | origin == Derived
          , not (isCompilerClass found) ->
              if unTVar' cls /= "Packable" || any isPackDef es
                then
                  MM.throwSourcedError i $
                    "deriving" <+> parens (pretty cls) <+> "needs the class" <+> pretty cls
                      <+> "in the scope of module" <+> squotes (pretty m0)
                      <> "; import root"
                else return ()
          where
            unTVar' (ClassName c) = c
            expectedMethods = case unTVar' cls of
              "Packable" -> [EV "pack", EV "unpack"]
              c' | Just ms <- derivedComparisons c' -> map (EV . fst) ms
              "Show" -> [EV "show"]
              "Hashable" -> [EV "hash"]
              "TotalInto" -> [EV "into"]
              _ -> []
            isCompilerClass (Just (_, Typeclass _ _ vs sigs, _)) =
              length vs == length ts
                && Set.fromList [v | Signature v _ _ <- sigs] == Set.fromList expectedMethods
            isCompilerClass Nothing = False
            isPackDef (ExprI _ (AssE (EV "pack") _ _)) = True
            isPackDef _ = False
        Nothing ->
          MM.throwSourcedError i $
            "There is no typeclass declaration for instance"
              <+> squotes (pretty cls)
              <+> "in the scope of module"
              <+> squotes (pretty m0)
        (Just (_, Typeclass _ _ vs sigs, emap)) ->
          if length vs /= length ts
            then
              MM.throwSourcedError i $
                "In module" <+> squotes (pretty m0)
                  <> ": the instance and typeclass definitions for"
                    <+> squotes (pretty cls)
                    <+> "differ in number of terms"
            else do
              let impls = instanceImpls m0 origin es
                  params = zipSame vs ts
              mapM_ (linkInstance origin (linkScoped bnds c) cls (bareMethods sigs emap)) es
              -- A source-less instance declares every method, so that it typechecks.
              methods <-
                Map.fromList
                  <$> sequence
                    [ (\t -> let et' = et {etype = t} in (v, (et', map ($ et') (Map.findWithDefault [] v impls))))
                        <$> substituteInstanceTypes params (etype et)
                    | Signature v _ et <- sigs
                    , null es || Map.member v impls
                    ]
              let decl = mkInstanceDecl origin cls ctx ts methods i
              MM.modify' (\ms -> ms {stateInstances = insertInstanceDecl decl (stateInstances ms)})
    linkLocal bnds _ cs (ExprI termIdx (VarE _ v))
      | Set.member v bnds = return ()
      | otherwise = case Map.lookup v cs of
          -- handle both monomorphic terms and polymorphic typeclass terms
          (Just (sigIdx, _)) -> updateSigLinks v termIdx sigIdx
          Nothing
            | Just [sigIdx] <- Map.lookup v ctorsByName -> updateSigLinks v termIdx sigIdx
            | Just ks@(_ : _ : _) <- Map.lookup v ctorsByName ->
                -- several types have a constructor of this name: the
                -- typechecker chooses one by the type the use needs (SUM-2)
                MM.modify' (\ms -> ms
                  { stateCtorChoices = Map.insert termIdx (termIdx, ks) (stateCtorChoices ms)
                  , stateName = Map.insert termIdx v (stateName ms)
                  })
          Nothing -> do
            evalMode <- MM.gets stateEvalMode
            let hint =
                  if evalMode
                    then line <> "hint: an eval expression has no implicit prelude;"
                              <+> "prefix the expression with"
                              <+> squotes "import root-py;"
                              <+> "(or the module that defines" <+> pretty v <> ")"
                              <+> "to bring it into scope"
                    else mempty
            case DT.breakOn "." (unEVar v) of
              (q, rest)
                | not (DT.null rest)
                , Just (c, _) <- DT.uncons q
                , isUpper c
                , not (Set.member q (moduleNamespaces e0)) ->
                    MM.throwSourcedError termIdx $
                      squotes (pretty q) <+> "is not a namespace alias of any import in this module (in"
                        <+> squotes (pretty v) <> ")"
              _ -> MM.throwSourcedError termIdx $ "Undefined term: " <> pretty v <> hint
    linkLocal _ _ cs (ExprI i (ExpE (ExportMany (Set.toList -> ss) gs))) =
      let allSs = ss ++ concatMap (Set.toList . exportGroupMembers) gs
       in mapM_ linkExp [(v, termIdx, Map.lookup v cs) | (termIdx, TermSymbol v) <- allSs]
      where
        linkExp :: (EVar, Int, Maybe (Int, a)) -> MorlocMonad ()
        linkExp (v, termIdx, Just (sigIdx, _)) = updateSigLinks (ctorUserName v) termIdx sigIdx
        -- TODO: give this a good error message - it is a user facing issue
        -- Is raised when an exported term, such as a sourced function, is
        -- exported with no signature in scope.
        linkExp (v, _, Nothing) =
          MM.throwSourcedError i $ "Undefined export" <+> squotes (pretty v)
    linkLocal _ _ _ (ExprI i (ExpE ExportAll)) = MM.throwCompilerBugAt i "an export of everything is still present at link"
    -- Shadowing is allowed, so here all terms in `s` that are bound by the lambda
    -- need to be removed
    linkLocal bnds c cs (ExprI i (LamE vs e)) = do
      (c', cs') <- foldlM shadow (c, cs) vs
      let bnds' = Set.union bnds (Set.fromList vs)
      linkLocal bnds' c' cs' e
      where
        shadow ::
          (LinkState, Map EVar (Int, Maybe (Typeclass Signature))) ->
          EVar ->
          MorlocMonad (LinkState, Map EVar (Int, Maybe (Typeclass Signature)))
        shadow (ls, cs') v = case Map.lookup v cs' of
          Nothing -> return (ls, cs')
          (Just (_, Nothing)) -> return (ls {linkTerms = Map.delete v (linkTerms ls)}, Map.delete v cs')
          (Just (_, Just _)) ->
            MM.throwSourcedError i $ "Illegal shadowing of typeclass term:" <+> pretty v

    -- The `m` should always be the same as `m0`, since modules don't next.
    -- Even if there are two modules defined in one file, they will still be
    -- unnested, same as if they were in different files.
    linkLocal bnds c cs (ExprI i (ModE m es))
      | m /= m0 = MM.throwSourcedError i $ "Nested modules are not currently supported"
      | otherwise = mapM_ (linkLocal bnds c cs) es
    -- let-bound variables are local, like lambda-bound
    linkLocal bnds c cs (ExprI _ (LetE bindings body)) = do
      bnds' <-
        foldlM
          ( \b (v, e) -> do
              linkLocal b c cs e
              return (Set.insert v b)
          )
          bnds
          bindings
      linkLocal bnds' c cs body
    -- simple recursive cases
    linkLocal bnds c cs (ExprI _ (LstE es)) = mapM_ (linkLocal bnds c cs) es
    linkLocal bnds c cs (ExprI _ (TupE es)) = mapM_ (linkLocal bnds c cs) es
    linkLocal bnds c cs (ExprI _ (NamE (map snd -> es))) = mapM_ (linkLocal bnds c cs) es
    linkLocal bnds c cs (ExprI _ (AppE e es)) = mapM_ (linkLocal bnds c cs) (e : es)
    linkLocal bnds c cs (ExprI _ (AnnE e _)) = linkLocal bnds c cs e
    linkLocal bnds c cs (ExprI _ (IfE cond thenE elseE)) = mapM_ (linkLocal bnds c cs) [cond, thenE, elseE]
    linkLocal bnds c cs (ExprI _ (DoBlockE e)) = linkLocal bnds c cs e
    linkLocal bnds c cs (ExprI _ (EvalE e)) = linkLocal bnds c cs e
    linkLocal bnds c cs (ExprI _ (IntrinsicE _ es)) = mapM_ (linkLocal bnds c cs) es
    -- terminal cases
    linkLocal _ _ _ _ = return ()

    updateSigLinks :: EVar -> Int -> Int -> MorlocMonad ()
    updateSigLinks v termIdx sigIdx = do
      (GMap idmap sigmap) <- MM.gets stateSignatures
      let idmap' = Map.insert termIdx sigIdx idmap
      MM.modify'
        ( \ms ->
            ms
              { stateSignatures = GMap idmap' sigmap
              , stateName = Map.insert termIdx v (stateName ms)
              }
        )

    updateName :: Int -> EVar -> MorlocMonad ()
    updateName i v = MM.modify' (\s -> s {stateName = Map.insert i v (stateName s)})

-- | The namespaces a module's imports declare.
moduleNamespaces :: ExprI -> Set.Set DT.Text
moduleNamespaces (ExprI _ (ModE _ es)) = Set.unions (map moduleNamespaces es)
moduleNamespaces (ExprI _ (ImpE (Import _ _ _ (Just (EV n))))) = Set.singleton n
moduleNamespaces _ = Set.empty

-- | A class's methods by their own names, which an instance's bindings use
-- whatever namespace the class is in scope under (MOD-20).
bareMethods :: [Signature] -> Map EVar Int -> Map EVar Int
bareMethods sigs emap =
  Map.fromList
    [ (v, i)
    | Signature v _ _ <- sigs
    , i <- take 1 [i | (k, i) <- Map.toList emap, names v k]
    ]
  where
    names (EV v) (EV k) = case DT.stripSuffix v k of
      Just "" -> True
      Just q -> DT.takeEnd 1 q == "." && isNamespace (DT.dropEnd 1 q)
      Nothing -> False
    isNamespace q = case DT.uncons q of
      Just (c, rest) -> isUpper c && DT.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest
      Nothing -> False

-- | The implementations an instance declaration gives, by method.
instanceImpls :: MVar -> InstanceOrigin -> [ExprI] -> Map EVar [EType -> Impl]
instanceImpls m0 origin es = Map.fromListWith (flip (<>)) (concatMap one es)
  where
    one (ExprI i (SrcE src)) = [(srcAlias src, [const (ImplSource m0 (Idx i src))])]
    one (ExprI _ (AssE v e _))
      | origin == Derived, isCast e = [(v, [\t -> ImplCast t e])]
      | otherwise = [(v, [\t -> ImplBody t e])]
    one _ = []
    isCast (ExprI _ (LamE [x] (ExprI _ (IntrinsicE intr [ExprI _ (VarE _ x')])))) =
      x == x' && intr `elem` [IntrNewtypeUnwrap, IntrNewtypeWrap]
    isCast _ = False

-- | Check one implementation an instance gives, and link a body.
linkInstance ::
  InstanceOrigin ->
  (Int -> ExprI -> [ExprI] -> MorlocMonad ()) ->
  ClassName ->
  Map EVar Int ->
  ExprI ->
  MorlocMonad ()
linkInstance origin linker cls0 emap0 e0 = linkExpr e0
  where
    linkExpr (ExprI i (SrcE src)) = () <$ lookupIdx i (srcAlias src)
    linkExpr (ExprI ai (AssE v e es)) = do
      stateIdx <- lookupIdx ai v
      -- a derived body is not a definition anyone wrote
      when (origin == Declared) $
        MM.modify' (\ms -> ms {stateDefinitionSite = Map.insert stateIdx ai (stateDefinitionSite ms)})
      linker stateIdx e es
    linkExpr (ExprI i (SigE (Signature v _ _))) =
      MM.throwSourcedError i $
        "A signature for" <+> squotes (pretty v) <+> "inside an instance of" <+> squotes (pretty cls0)
          <> ": an instance gives only implementations; the method's type comes from the class"
    linkExpr (ExprI i _) =
      MM.throwSourcedError i $
        "An instance of" <+> squotes (pretty cls0) <+> "holds a declaration that is not an implementation of a method"

    lookupIdx :: Int -> EVar -> MorlocMonad Int
    lookupIdx at v = case Map.lookup v emap0 of
      Just i -> return i
      Nothing ->
        MM.throwSourcedError at $
          "The instance of" <+> squotes (pretty cls0) <+> "defines" <+> squotes (pretty v)
            <> ", which is not a method of" <+> squotes (pretty cls0)

{- Substitute the instance types into the class function definition

Suppose we have the following class and instances:

class Reversible a b where
  forward :: a -> b
  backward :: b -> a

instance Reversible ([a],[b]) [(a,b)] where
  ...

If we are handling the single instance above for the `forward` function:

  classVars: [a, b]
  classType: forall a b . a -> b
  instanceParameters: forall a b . ([a], [b])
                      forall a b . [(a, b)]

and the return type should be

  forall a b . ([a],[b]) -> [(a,b)]

A problem here is that the instance parameters *share* qualifiers. The `a` and `b`
in the first instance parameter are the same as those in the second. But not the
same as the `a` and `b` in the class.

-}
substituteInstanceTypes :: [(TVar, TypeU)] -> TypeU -> MorlocMonad TypeU
substituteInstanceTypes (unzip -> (clsVars, instanceParameters)) clsType = do
  -- find all qualifiers in the instance parameter list
  let instanceQualifiers = unique $ concatMap (fst . unqualify) instanceParameters

      -- rewrite the class type such that the class qualifiers appear first and
      -- do not conflict with parameter qualifiers
      cleanClassType = replaceQualifiers instanceQualifiers (putClassVarsFirst clsType)

      -- substitute in the parameter types; a function type substituted for
      -- a variable that ends a function type extends it (APP-1)
      finalType =
        normalizeType . qualify instanceQualifiers $
          substituteQualifiers cleanClassType (map (snd . unqualify) instanceParameters)

  MM.sayVVV $
    "substituteInstanceTypes"
      <> "\n  classVars:" <+> pretty clsVars
      <> "\n  classType:" <+> pretty clsType
      <> "\n  instanceParameters:" <+> pretty instanceParameters
      <> "\n  -------------------"
      <> "\n  instanceQualifiers:" <+> pretty instanceQualifiers
      <> "\n  cleanClassType:" <+> pretty cleanClassType
      <> "\n  finalType:" <+> pretty finalType

  return finalType
  where
    putClassVarsFirst :: TypeU -> TypeU
    putClassVarsFirst t =
      let (vs, t') = unqualify t
       in qualify (clsVars <> filter (`notElem` clsVars) vs) t'

    replaceQualifiers :: [TVar] -> TypeU -> TypeU
    replaceQualifiers vs0 t0 = f vs0 [r | r <- freshVariables, r `notElem` doNotUse] t0
      where
        -- qualifiers to avoid when replacing
        doNotUse = vs0 <> (fst . unqualify) t0

        f (v : vs) (r : rs) (ForallU v' t)
          | v == v' = ForallU r . f vs rs $ substituteTVar v' (VarU r) t
          | otherwise = ForallU v' (f (v : vs) (r : rs) t)
        f vs rs (EffectU effs t) = EffectU effs (f vs rs t)
        f vs rs (OptionalU t) = OptionalU (f vs rs t)
        f _ _ t = t

        freshVariables = [1 ..] >>= flip replicateM ['a' .. 'z'] |>> TV . DT.pack

    substituteQualifiers :: TypeU -> [TypeU] -> TypeU
    substituteQualifiers (ForallU v t) (r : rs) = substituteQualifiers (substituteTVar v r t) rs
    substituteQualifiers t _ = t

isClassConstraint :: Constraint -> Bool
isClassConstraint Constraint {} = True
isClassConstraint _ = False

-- | CLS-5: each instance has, at its own types and given its own context,
-- an instance of every superclass of its class. Checked on the whole
-- program, so neither declaration order nor module matters.
checkSuperclasses :: MorlocMonad ()
checkSuperclasses = do
  env <- MM.gets stateInstances
  scope <- MM.getGeneralScope
  sequence_
    [ checkOne scope env d c
    | ds <- Map.elems (ieByClass env)
    , d <- ds
    , c <- superclassObligations env d
    ]
  where
    checkOne scope env d c@(Constraint sc _)
      | Map.notMember sc (ieClasses env) = at d $ "Superclass" <+> squotes (pretty sc) <+> "is not defined"
      | otherwise = case resolve defaultPolicy scope env (idContext d) c of
          Right _ -> return ()
          Left (NoInstance _ _) -> at d $ needs d c <> ", and there is none."
          Left e -> at d $ needs d c <> ":" <+> explainResolveError (shown d) e <> "."
    checkOne _ _ _ c = MM.throwCompilerBug $ "checkSuperclasses: a class context holds a non-class constraint:" <+> prettyConstraint c

    needs d c =
      "The instance" <+> prettyConstraint (keyConstraint (idKey d))
        <+> "needs an instance" <+> shown d c <+> "of its superclass"

    shown d = prettyConstraint . renameConstraint (keyNames (idKey d))

    at :: InstanceDecl -> MDoc -> MorlocMonad ()
    at d msg = case idSites d of
      (i : _) -> MM.throwSourcedError i msg
      [] -> MM.throwCompilerBug msg

-- | HOST-3: the call groups an @rsize@ declares leave at least one argument
-- for the last group, counting the arguments of the signature, aliases
-- expanded, up to its first effect.
checkRsize :: MorlocMonad ()
checkRsize = do
  GMap _ sigmap <- MM.gets stateSignatures
  env <- MM.gets stateInstances
  scope <- MM.getGeneralScope
  sequence_
    [ case TE.evaluateType scope (etype et) of
        -- a signature that does not evaluate is reported where it is used
        Left _ -> return ()
        Right t
          | sum ns < arity t -> return ()
          | otherwise ->
              MM.throwSourcedError i $
                "The rsize declaration on" <+> squotes (pretty (srcAlias src))
                  <+> "declares groups of" <+> hsep (punctuate comma (map pretty ns))
                  <+> "arguments, but its signature takes" <+> pretty (arity t)
                  <+> "before its first effect; the declared groups must leave at least one"
                  <+> "argument for the last group"
    | (et, sources) <-
        [(et, termConcrete tt) | Monomorphic tt <- Map.elems sigmap, Just et <- [termGeneral tt]]
          <> [(mtType t, mtSources t) | t <- allMethodTerms env]
    , (_, Idx i src@Source {srcRsize = ns@(_ : _)}) <- sources
    ]
  where
    arity (ForallU _ t) = arity t
    arity (FunU ts r) = length ts + arity r
    arity _ = 0
