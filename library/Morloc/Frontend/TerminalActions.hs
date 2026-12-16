{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.Frontend.TerminalActions
Description : Synthesize terminal-action commands and expand @collect
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A command's terminal actions (@--' with:@, @\@with@, @\@render@) become
synthesized commands, and every @\@collect@ is expanded into its streaming
form. Both read the types of the command, its producer and its handler, which
may be declared in other modules and spelled through aliases, so this runs
after imports are resolved and types are collected, on signatures whose
aliases are expanded in the scope of the module that declared them.
-}
module Morloc.Frontend.TerminalActions
  ( synthesizeTerminalActions
  , runAfterLoad
  ) where

import qualified Control.Monad.State.Strict as State
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Morloc.Data.DAG as DAG
import Morloc.Data.Doc
import qualified Morloc.Data.Map as Map
import qualified Morloc.Frontend.AST as AST
import qualified Morloc.Frontend.Desugar as Desugar
import Morloc.Frontend.Token (Pos (..), posSrcLoc)
import Morloc.Frontend.Namespace
import qualified Morloc.Monad as MM
import Morloc.Typecheck.Internal (expandTransparentAliases)

-- | Synthesize every module's terminal-action commands and expand its
-- @collect nodes. A single 'Desugar.DState' is threaded across modules so
-- synthesized nodes get globally unique indices, seeded from and returned to
-- the compiler's counter.
synthesizeTerminalActions ::
  DAG MVar [AliasedSymbol] ExprI -> MorlocMonad (DAG MVar [AliasedSymbol] ExprI)
synthesizeTerminalActions dag = do
  visible <- visibleSigs dag
  scope <- MM.getGeneralScope
  srcMap0 <- MM.gets stateSourceMap
  idx0 <- MM.gets stateCounter
  let ds0 = mkDState idx0 srcMap0
      -- What a module synthesizes is kept under its own definitions'
      -- names, which other modules may reuse.
      finalizeModule (m, (node, edges)) = do
        State.modify (\st -> st
          { Desugar.dsStreamElems = Map.empty
          , Desugar.dsReplayPlans = Map.empty
          , Desugar.dsCompanions = Map.empty
          , Desugar.dsParseSlots = Map.empty
          })
        let raw = Map.findWithDefault Map.empty m visible
            sigs = Map.map (expandTransparentAliases scope . etype) raw
        node' <- Desugar.injectTerminalActionsWithSigs scope sigs node
                   >>= Desugar.expandCollectE
        made <- State.gets (\st -> ModuleCommands
          { mcCompanions = Desugar.dsCompanions st
          , mcReplayPlans = Desugar.dsReplayPlans st
          , mcStreamElems = Desugar.dsStreamElems st
          , mcParseSlots = Desugar.dsParseSlots st
          , mcActionSigs = actionSigs raw
          })
        return ((m, (node', edges)), (m, made))
  case State.runStateT (mapM finalizeModule (Map.toList dag)) ds0 of
    Left err -> do
      let file = posFile (Desugar.pePos err)
      srcText <- MM.gets stateSourceText
      let err' = case Map.lookup file srcText of
            Just txt | null (Desugar.peSourceLines err) -> err {Desugar.peSourceLines = T.lines txt}
            _ -> err
          label = if null file then "<terminal-action synthesis>" else file
      MM.throwRejectedSource (posSrcLoc (Desugar.pePos err')) . pretty $ Desugar.showParseError label err'
    Right (results, dsFinal) -> do
      MM.setCounter (Desugar.dsExpIndex dsFinal)
      MM.modify' (\st -> st
        { stateSourceMap = Desugar.dsSourceMap dsFinal
        , stateModuleCommands = Map.fromList (map snd results)
        , stateErrorNotes = Map.map pretty (Desugar.dsErrorNotes dsFinal) <> stateErrorNotes st
        })
      case Desugar.dsWarnings dsFinal of
        [] -> return ()
        ws -> MM.tell ws
      return (Map.fromList (map fst results))

-- | Run desugaring code once the program is loaded, drawing indices from
-- the compiler's counter.
runAfterLoad :: Desugar.D a -> MorlocMonad a
runAfterLoad act = do
  srcMap0 <- MM.gets stateSourceMap
  idx0 <- MM.gets stateCounter
  case State.runStateT act (mkDState idx0 srcMap0) of
    Left err -> do
      srcText <- MM.gets stateSourceText
      let file = posFile (Desugar.pePos err)
          err' = case Map.lookup file srcText of
            Just txt | null (Desugar.peSourceLines err) -> err {Desugar.peSourceLines = T.lines txt}
            _ -> err
      MM.throwRejectedSource (posSrcLoc (Desugar.pePos err')) . pretty $ Desugar.showParseError file err'
    Right (x, dsFinal) -> do
      MM.setCounter (Desugar.dsExpIndex dsFinal)
      MM.modify' (\st -> st {stateSourceMap = Desugar.dsSourceMap dsFinal})
      return x

-- | Each action's handler and its signature as written, by the command
-- and the action's long flag.
actionSigs :: Map.Map EVar EType -> Map.Map (EVar, T.Text) (EVar, EType)
actionSigs sigs = Map.fromList
  [ ((parent, wsLong w), h)
  | (parent, et) <- Map.toList sigs
  , ArgDocSig cmdDoc _ _ <- [edocs et]
  , w <- docWith cmdDoc
  , Just h <- [(,) (wsTerm w) <$> Map.lookup (wsTerm w) sigs]
  ]

-- | For each module, the term signatures visible to it, as written: its
-- own, shadowing those its imports export, under the names it imports them
-- by.
visibleSigs :: DAG MVar [AliasedSymbol] ExprI -> MorlocMonad (Map.Map MVar (Map.Map EVar EType))
visibleSigs dag = do
  let resolve _ node children =
        let local = Map.fromList
              [ (v, et)
              | (v, _, et) <- AST.findSignatures node ]
            imported = Map.fromList
              [ (alias, t)
              | (_, syms, (_, childExported)) <- children
              , AliasedTerm orig alias <- syms
              , Just t <- [Map.lookup orig childExported]
              ]
            visible = Map.union local imported
            exports = AST.findExportSet node
            exported = Map.filterWithKey (\k _ -> Set.member (TermSymbol k) exports) visible
         in return (visible, exported)
  result <- DAG.synthesizeNodes resolve dag
  case result of
    Just resolved -> return (Map.map (fst . fst) resolved)
    Nothing -> MM.throwCompilerBug "the module graph has a cycle after loading"

-- | A 'Desugar.DState' for this pass. Only the index counter, source map,
-- warnings and stream element types carry live data.
mkDState :: Int -> Map.Map Int SrcLoc -> Desugar.DState
mkDState idx srcMap = Desugar.DState
  { Desugar.dsExpIndex = idx
  , Desugar.dsSourceMap = srcMap
  , Desugar.dsDocMap = Map.empty
  , Desugar.dsDocsRead = Set.empty
  , Desugar.dsModulePath = Nothing
  , Desugar.dsModuleConfig = defaultValue
  , Desugar.dsSourceLines = []
  , Desugar.dsLangMap = Map.empty
  , Desugar.dsTypeKinds = Map.empty
  , Desugar.dsProjectRoot = Nothing
  , Desugar.dsOwnModule = True
  , Desugar.dsTermDocs = Map.empty
  , Desugar.dsDeclDocs = Map.empty
  , Desugar.dsMethodLines = Map.empty
  , Desugar.dsWarnings = []
  , Desugar.dsModuleDoc = []
  , Desugar.dsModuleEpilogues = []
  , Desugar.dsNamespaces = Set.empty
  , Desugar.dsStreamElems = Map.empty
  , Desugar.dsMatchSites = Map.empty
  , Desugar.dsReplayPlans = Map.empty
  , Desugar.dsCompanions = Map.empty
  , Desugar.dsParseSlots = Map.empty
  , Desugar.dsErrorNotes = Map.empty
  }
