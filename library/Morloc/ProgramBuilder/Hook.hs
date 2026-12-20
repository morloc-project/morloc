{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Morloc.ProgramBuilder.Hook
Description : Calls to a managed environment's build hook
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

The build hook (@_MORLOC_BUILD_HOOK@) is how the compiler reads and changes
the world of the managed environment it runs in (IFC-12). A build that
installs or registers, a program's or a library's, holds the environment's
lock for as long as it may change the world, and is undone by the hook if
it fails (DEP-17).
-}
module Morloc.ProgramBuilder.Hook
  ( Hook (..)
  , hookProtocol
  , isManaged
  , findHook
  , hookVerb
  , hookLocked
  , runLocked
  , heldEnvLock
  , withEnvLock
  , runHookProcess
  , lastLine
  , decodePath
  , writeLangSupport
  , removeFromEnvironment
  , registeredPrograms
  ) where

import Control.Exception (IOException, SomeException, bracket, throwIO, try)
import Control.Monad.Except (throwError)
import Control.Monad.Reader (ask)
import Control.Monad.State (get, put)
import Control.Monad.Writer (tell)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.Text.Encoding as TE
import qualified GHC.Foreign as GF
import GHC.IO.Encoding (getFileSystemEncoding)
import qualified Morloc.Env as Env
import Morloc.Data.Doc (pretty, vsep, (<+>))
import Morloc.LangSupport (embeddedLangSupport, renderLangSupport)
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim
import Morloc.Namespace.State
import Morloc.ProgramBuilder.Atomic (holdCurrentLock, releaseLock)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Posix.IO (closeFd, dup)
import System.Posix.Types (Fd (..))
import System.Process
  ( CreateProcess (env, std_out)
  , StdStream (CreatePipe, Inherit)
  , createProcess
  , proc
  , readCreateProcessWithExitCode
  , waitForProcess
  )

-- | The build hook and this compiler's path, which the hook's reverse
-- @morloc lang-support@ call runs (as @_MORLOC_BIN@).
data Hook = Hook FilePath FilePath

hookProtocol :: String
hookProtocol = "2"

-- | Whether this process runs in a managed environment.
isManaged :: IO Bool
isManaged = maybe False (not . null) <$> Env.lookupText Env.managedEnv

-- | The build hook. A managed environment without one cannot check or
-- change a build's dependencies, so the build stops.
findHook :: MorlocMonad Hook
findHook = do
  mhook <- liftIO $ Env.lookupPath Env.buildHook
  self <- liftIO getExecutablePath
  case mhook of
    Just hook -> return (Hook hook self)
    Nothing ->
      MM.throwFailed . vsep $
        [ envName Env.managedEnv <+> "is set, but" <+> envName Env.buildHook <+> "names no build hook, so this"
        , "program's dependencies cannot be checked against the environment. Re-provision the"
        , "environment (e.g. 'mim update --env <env>')."
        ]
  where
    envName = pretty . Env.varName

-- | Whether the hook predates the protocol: it has no @hook@ subcommand.
isLegacyHook :: Hook -> IO Bool
isLegacyHook (Hook hook self) = do
  baseEnv <- getEnvironment
  r <- try (readCreateProcessWithExitCode ((proc hook ["hook", "--protocol", hookProtocol]) {env = Just (withBin self baseEnv)}) "")
  return $ case r :: Either IOException (ExitCode, String, String) of
    Right (ExitFailure 2, _, err) -> "unrecognized subcommand 'hook'" `isInfixOf` err
    _ -> False

upgradeMim :: String
upgradeMim = "This environment's build hook predates protocol " <> hookProtocol <> ". Upgrade mim."

-- | Run one verb of the hook protocol; its output (one line, or nothing)
-- is returned, and a failure stops the build after the hook said why.
hookVerb :: Hook -> String -> [String] -> MorlocMonad BS.ByteString
hookVerb hook verb args = liftIO (runHookProcess hook (["hook", verb, "--protocol", hookProtocol] ++ args) True) >>= judge hook

judge :: Hook -> Either IOException (ExitCode, BS.ByteString) -> MorlocMonad BS.ByteString
judge hook result = case result of
  Left e -> MM.throwFailed $ "could not run the build hook: " <> pretty (show e)
  Right (ExitSuccess, out) -> return out
  Right (ExitFailure _, _) -> do
    legacy <- liftIO (isLegacyHook hook)
    MM.throwFailed $
      if legacy
        then pretty (upgradeMim :: String)
        else "the environment refused this build (see the output above)."

-- | The descriptor of the environment lock this build holds.
heldEnvLock :: MorlocMonad Int
heldEnvLock =
  MM.gets stateEnvLock
    >>= maybe (MM.throwCompilerBug "a change to the environment's world was asked for without its lock held") return

-- | Run a verb that changes the world under the lock this build holds
-- (IFC-12).
hookLocked :: Hook -> String -> [String] -> MorlocMonad BS.ByteString
hookLocked hook verb args = do
  fd <- heldEnvLock
  liftIO (runLocked hook fd verb args True) >>= judge hook

-- | Run a verb with @--lock-fd@ naming a copy of the held lock's
-- descriptor. The lock is held close-on-exec, so the programs a build
-- runs do not inherit it; the copy, which the hook inherits, is closed
-- once the hook exits.
runLocked :: Hook -> Int -> String -> [String] -> Bool -> IO (Either IOException (ExitCode, BS.ByteString))
runLocked hook fd verb args capture =
  bracket (dup (Fd (fromIntegral fd))) closeFd $ \(Fd copy) ->
    runHookProcess hook (["hook", verb, "--protocol", hookProtocol, "--lock-fd", show copy] ++ args) capture

-- | Run an action that may change a managed environment's world holding
-- the environment's lock, taken first if this build does not hold it yet.
-- An action that fails, by an error or an exception, has the hook undo
-- what it prepared and did not publish (DEP-17).
withEnvLock :: MorlocMonad a -> MorlocMonad a
withEnvLock action = do
  held <- MM.gets stateEnvLock
  managed <- liftIO isManaged
  if isJust held || not managed
    then action
    else do
      hook <- findHook
      path <- hookVerb hook "lock-file" [] >>= liftIO . decodePath . lastLine
      fd <- liftIO (holdCurrentLock path)
      cfg <- ask
      st <- get
      r <- liftIO $ try (MM.runMorlocStack cfg st {stateEnvLock = Just fd} action)
      let undo = do
            u <- runLocked hook fd "abort" [] False
            releaseLock fd
            case u of
              Right (ExitSuccess, _) -> return ()
              _ -> hPutStrLn stderr "The environment could not undo this build's change to it; the next change to the environment will."
      case r of
        Left (e :: SomeException) -> liftIO (undo >> throwIO e)
        Right ((result, logs), st') -> do
          put st' {stateEnvLock = Nothing}
          tell logs
          liftIO $ either (const undo) (const (releaseLock fd)) result
          either throwError return result

-- | Run the hook with the terminal as its stderr, so it and the pixi it
-- spawns stream progress live; stdout is captured when asked.
runHookProcess :: Hook -> [String] -> Bool -> IO (Either IOException (ExitCode, BS.ByteString))
runHookProcess (Hook hook self) args capture = try $ do
  baseEnv <- getEnvironment
  let spec = (proc hook args) {env = Just (withBin self baseEnv), std_out = if capture then CreatePipe else Inherit}
  (_, mout, _, ph) <- createProcess spec
  out <- maybe (return BS.empty) BS.hGetContents mout
  code <- waitForProcess ph
  return (code, out)

-- | The hook's answer is its last line; programs it runs may print first.
lastLine :: BS.ByteString -> BS.ByteString
lastLine out = case filter (not . BC.all (`elem` (" \r" :: String))) (BC.lines out) of
  [] -> BS.empty
  ls -> BC.dropWhileEnd (`elem` (" \r" :: String)) (last ls)

-- | A path the hook printed, read as the filesystem names it.
decodePath :: BS.ByteString -> IO FilePath
decodePath bytes = do
  enc <- getFileSystemEncoding
  BS.useAsCStringLen bytes (GF.peekCStringLen enc)

withBin :: FilePath -> [(String, String)] -> [(String, String)]
withBin self baseEnv = (Env.varName Env.bin, self) : filter ((/= Env.varName Env.bin) . fst) baseEnv

-- | IFC-7: write the language-support table handed to the hook to @path@.
writeLangSupport :: FilePath -> MorlocMonad ()
writeLangSupport path = do
  table <- either (\e -> MM.throwFailed ("cannot build the language-support table:" <+> pretty e)) return embeddedLangSupport
  liftIO $ BS.writeFile path (TE.encodeUtf8 (renderLangSupport table))

-- | A build hook that speaks the protocol, or why there is none.
protocolHook :: IO (Either String Hook)
protocolHook = do
  managed <- isManaged
  mhook <- Env.lookupPath Env.buildHook
  self <- getExecutablePath
  case mhook of
    _ | not managed -> return (Left (Env.varName Env.managedEnv <> " is not set: this is not a morloc environment."))
    Nothing -> return (Left (Env.varName Env.buildHook <> " names no build hook, so the environment cannot be read or changed."))
    Just path -> do
      let hook = Hook path self
      legacy <- isLegacyHook hook
      return $
        if legacy
          then Left upgradeMim
          else Right hook

-- | DEP-18: take programs or libraries out of the managed environment's
-- world through the build hook's remove verb, given its flags and names.
-- The hook says why when it refuses, and so does this when there is no
-- hook to ask; False means nothing was removed.
removeFromEnvironment :: [String] -> [String] -> IO Bool
removeFromEnvironment flags names = do
  found <- protocolHook
  case found of
    Left why -> hPutStrLn stderr why >> return False
    Right hook -> do
      r <- runHookProcess hook (["hook", "remove", "--protocol", hookProtocol] ++ flags ++ names) False
      return (either (const False) ((== ExitSuccess) . fst) r)

-- | The records of the programs registered in the managed environment
-- (IFC-12), as the hook writes them.
registeredPrograms :: IO (Either String [JSON.Value])
registeredPrograms = do
  found <- protocolHook
  case found of
    Left why -> return (Left why)
    Right hook -> do
      r <- runHookProcess hook ["hook", "registered", "--protocol", hookProtocol] True
      return $ case r of
        Right (ExitSuccess, out) ->
          maybe (Left "the build hook's list of registered programs is not JSON") Right (JSON.decodeStrict out)
        Right (ExitFailure _, _) -> Left "the environment could not list its registered programs (see the output above)."
        Left e -> Left ("could not run the build hook: " <> show e)
