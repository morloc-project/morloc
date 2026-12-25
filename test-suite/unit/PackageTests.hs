{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : PackageTests
-- Description : Spec tests of package identity, origins and the plane
--               layout (model/language/packages.md, planes.md). Installs
--               run against a temporary state; remote repositories are
--               local bare repositories that git reaches in place of
--               github.com through its url.insteadOf setting.
module PackageTests
  ( packageTests
  ) where

import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Morloc.Data.Doc (pretty)
import qualified Morloc.Data.Text as MT
import qualified Morloc
import qualified Morloc.Module as Mod
import Morloc.Frontend.API (librarySpec)
import Morloc.Frontend.TypeNames (homePath)
import qualified Morloc.ProgramBuilder.Install as Install
import qualified Morloc.Data.PoolHash as PoolHash
import Morloc.Namespace.Prim (MVar (..))
import qualified Morloc.Monad as MM
import Morloc.Namespace.Prim (Defaultable (..), MDoc)
import Morloc.Namespace.State (Config (..), MorlocError (..), MorlocMonad, MorlocState (..), PackageMeta)
import qualified System.Directory as SD
import System.Environment (setEnv)
import System.FilePath ((</>))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (callProcess, readProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

-- | The fixture repositories, each reached by git in place of its github.com
-- URL. Only these URLs are redirected, so no other fetch is affected; every
-- test sets the same values, so tests may run in parallel.
fixtureRepos :: [(String, String)]
fixtureRepos = [("1org", "x"), ("local", "x"), ("Casey", "high"), ("casey", "low"), ("debris", "m"), ("forker", "piece"), ("loner", "lone"), ("mallory", "convert"), ("morloc-bio", "oldbio"), ("morloclib", "newstd"), ("nosrc", "lib1"), ("owner", "thing"), ("pin-a", "dep"), ("pin-b", "dep"), ("pin-c", "dep"), ("pin-d", "dep"), ("pin-e", "dep"), ("pin-f", "dep"), ("pin-g", "dep"), ("partial", "dep"), ("partial", "top"), ("realone", "piece"), ("renamer", "repo-name"), ("sameowner", "dep"), ("sameowner", "top"), ("snapped", "x"), ("user", "app"), ("user2", "app2"), ("user3", "app3"), ("weena", "bits"), ("weena", "bobs")]

fixtureRoot :: IO FilePath
fixtureRoot = do
  tmp <- SD.getTemporaryDirectory
  let root = tmp </> "morloc-package-tests-remotes"
      entries =
        ("protocol.file.allow", "always")
          : [ ("url.file://" <> root </> o </> r <> ".insteadOf", "https://github.com/" <> o <> "/" <> r)
            | (o, r) <- fixtureRepos
            ]
  SD.createDirectoryIfMissing True root
  setEnv "GIT_CONFIG_COUNT" (show (length entries))
  forM_ (zip [0 :: Int ..] entries) $ \(i, (k, v)) -> do
    setEnv ("GIT_CONFIG_KEY_" <> show i) k
    setEnv ("GIT_CONFIG_VALUE_" <> show i) v
  return root

-- | A fresh state, with its plane.
withState :: (Config -> IO a) -> IO a
withState k = do
  tmp <- SD.getTemporaryDirectory
  dir <- createTempDirectory tmp "morloc-package-state"
  let cfg =
        Config
          { configHome = dir
          , configState = dir
          , configLibrary = dir </> "src/morloc/plane"
          , configTmpDir = dir </> "tmp"
          , configBuildConfig = dir </> "build-config.yaml"
          , configLangOverrides = mempty
          }
  r <- k cfg
  SD.removeDirectoryRecursive dir
  return r

run :: Config -> MorlocMonad a -> IO (Either MorlocError a)
run cfg action = do
  ((r, _), _) <- MM.runMorlocMonad Nothing 0 cfg defaultValue action
  return r

-- | Install, as `morloc install` would, swallowing IO exceptions as failures.
install :: Config -> T.Text -> IO (Either String ())
install cfg modstr = do
  r <- try (run cfg (Mod.installModule Mod.DoNotOverwrite Mod.HttpsProtocol Nothing Nothing Map.empty modstr))
  return $ case r of
    Left (e :: SomeException) -> Left (show e)
    Right (Left e) -> Left (show e)
    Right (Right ()) -> Right ()

-- | Install with the typecheck `morloc install` runs. Only a rejection is a
-- failure; an IO exception propagates and fails the test.
installChecked :: Config -> T.Text -> IO (Either String ())
installChecked cfg modstr = do
  r <- run cfg (Mod.installModule Mod.DoNotOverwrite Mod.HttpsProtocol (Just Morloc.typecheckModule) Nothing Map.empty modstr)
  case r of
    Left e@(Rejected _ _) -> return (Left (show e))
    Left e -> assertFailure ("expected a rejection, got: " <> show e)
    Right () -> return (Right ())

-- | A package directory: package.yaml lines and main.loc text.
writePackage :: FilePath -> [String] -> String -> IO ()
writePackage dir yaml loc = do
  SD.createDirectoryIfMissing True dir
  writeFile (dir </> "package.yaml") (unlines yaml)
  writeFile (dir </> "main.loc") loc

-- | A bare repository at @<root>/<owner>/<repo>@ holding one commit of a
-- package.
remoteRepo :: String -> String -> [String] -> String -> IO ()
remoteRepo owner repo yaml loc = do
  root <- fixtureRoot
  tmp <- SD.getTemporaryDirectory
  work <- createTempDirectory tmp "morloc-package-work"
  writePackage work yaml loc
  let bare = root </> owner </> repo
  SD.removePathForcibly bare
  SD.createDirectoryIfMissing True (root </> owner)
  let git args = callProcess "git" (["-C", work, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "init.defaultBranch=main"] <> args)
  git ["init", "-q"]
  git ["add", "."]
  git ["commit", "-q", "-m", "fixture"]
  callProcess "git" ["clone", "-q", "--bare", work, bare]
  SD.removeDirectoryRecursive work

modLoc :: String -> String
modLoc name = "module " <> name <> " (x)\n\nx :: Int\nx = 1\n"

accepted :: Either String () -> Assertion
accepted = either (\e -> assertFailure ("expected acceptance, got: " <> e)) return

rejected :: String -> Either String () -> Assertion
rejected needle r = case r of
  Right () -> assertFailure "expected rejection"
  Left e -> assertBool ("diagnostic lacks " <> needle <> ": " <> e) (needle `isInfix` e)
  where
    isInfix a b = T.pack a `T.isInfixOf` T.pack b

installedAt :: Config -> FilePath -> Assertion
installedAt cfg rel = do
  ok <- SD.doesFileExist (configLibrary cfg </> rel </> "main.loc")
  assertBool ("not installed at " <> rel) ok

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

-- | A new, empty directory under @parent@.
createTempDirectory :: FilePath -> String -> IO FilePath
createTempDirectory parent prefix = do
  n <- atomicModifyIORef' counter (\i -> (i + 1, i))
  t <- getPOSIXTime
  let dir = parent </> (prefix <> "-" <> show (floor (t * 1000000) :: Integer) <> "-" <> show n)
  SD.createDirectory dir
  return dir

-- | The commit a fixture repository holds.
headHash :: String -> String -> IO String
headHash owner repo = do
  root <- fixtureRoot
  takeWhile (/= '\n') <$> readProcess "git" ["-C", root </> owner </> repo, "rev-parse", "HEAD"] ""

-- | The packages of a pin that meets a local install (PKG-24).
data PinFixture = PinFixture
  { pfTree :: FilePath -- ^ a working tree of @<library>/dep@, where @x = 2@
  , pfTop :: FilePath -- ^ a package that pins @<library>/dep@ to a commit where @x = 1@
  , pfSnapshot :: Map.Map T.Text (T.Text, Maybe T.Text) -- ^ a snapshot with the same pin
  , pfHash :: T.Text
  }

withPin :: String -> (Config -> PinFixture -> IO ()) -> IO ()
withPin lib k = withState $ \cfg -> do
  let yaml = ["name: dep", "library: " <> lib]
      source = "github:" <> lib <> "/dep"
  remoteRepo lib "dep" yaml (modLoc "dep")
  hash <- headHash lib "dep"
  tmp <- SD.getTemporaryDirectory
  root <- createTempDirectory tmp "morloc-pin"
  flip finally (SD.removeDirectoryRecursive root) $ do
    writePackage (root </> "dep") yaml "module dep (x)\n\nx :: Int\nx = 2\n"
    writePackage
      (root </> "top")
      ["name: top", "library: " <> lib, "morloc-deps:", "  - name: dep", "    library: " <> lib, "    source: " <> source, "    git-hash: \"" <> hash <> "\""]
      ("module top (y)\n\nimport " <> lib <> "/dep (x)\n\ny :: Int\ny = x\n")
    k cfg PinFixture
      { pfTree = root </> "dep"
      , pfTop = root </> "top"
      , pfSnapshot = Map.singleton (T.pack lib <> "/dep") (T.pack hash, Just (T.pack source))
      , pfHash = T.pack hash
      }

-- | One @morloc install@ of several modules, under a snapshot.
installTogether :: Config -> Mod.OverwriteProtocol -> Map.Map T.Text (T.Text, Maybe T.Text) -> [FilePath] -> IO (Either String ())
installTogether cfg overwrite snap paths = do
  let texts = map MT.pack paths
  r <- try . run cfg $ do
    MM.modify (\st -> st {stateSnapshot = snap})
    reqs <- mapM (\t -> do
      mid <- Mod.installStringModule t
      req <- either (MM.throwFailed . pretty) return (Mod.parseInstallString t)
      return (Mod.moduleKey mid, req)) texts
    mapM_ (Mod.installModule overwrite Mod.HttpsProtocol Nothing Nothing (Map.fromList reqs)) texts
  return $ case r of
    Left (e :: SomeException) -> Left (show e)
    Right (Left e) -> Left (show e)
    Right (Right ()) -> Right ()

-- | The installed @<library>/dep@: the value of @x@ and the recorded hash.
installedDep :: Config -> String -> IO (Char, Maybe T.Text)
installedDep cfg lib = do
  loc <- readFile (configLibrary cfg </> lib </> "dep" </> "main.loc")
  record <- Aeson.decodeFileStrict (configState cfg </> "fdb" </> (lib <> ".dep.module"))
  hash <- case record of
    Just (Aeson.Object o) -> case KM.lookup "installed_hash" o of
      Just (Aeson.String h) -> return (Just h)
      Just Aeson.Null -> return Nothing
      other -> assertFailure ("installed_hash is " <> show other)
    _ -> assertFailure "the record does not parse"
  return (last (filter (`elem` ("12" :: String)) loc), hash)

packageTests :: TestTree
packageTests =
  testGroup
    "PKG"
    [ testCase "spec-pkg-1-1" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: nolib"] (modLoc "nolib")
        install cfg (MT.pack dir) >>= accepted
        installedAt cfg "local/nolib"
    , testCase "spec-pkg-1-5" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: explicit", "library: local"] (modLoc "explicit")
        install cfg (MT.pack dir) >>= accepted
        installedAt cfg "local/explicit"
    , testCase "spec-pkg-1-2" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: withlib", "library: weena"] (modLoc "withlib")
        install cfg (MT.pack dir) >>= accepted
        installedAt cfg "weena/withlib"
    , testCase "spec-pkg-1-3" . withState $ \cfg -> do
        remoteRepo "morloclib" "newstd" ["name: newstd", "library: std"] (modLoc "newstd")
        install cfg "github:morloclib/newstd" >>= accepted
        installedAt cfg "std/newstd"
    , testCase "spec-pkg-2-1" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: badlib", "library: Wee_na"] (modLoc "badlib")
        install cfg (MT.pack dir) >>= rejected "[a-z][a-z0-9-]*"
    , testCase "spec-pkg-2-2" $
        Mod.parseInstallString "std/root" `seq`
          assertBool "std/x is refused" (either (const True) (const False) (Mod.parseInstallString "std/root"))
    , testCase "spec-pkg-3-1" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg-differently-named"
        writePackage dir ["name: named", "library: weena"] (modLoc "named")
        install cfg (MT.pack dir) >>= accepted
        installedAt cfg "weena/named"
    , testCase "spec-pkg-3-2" . withState $ \cfg -> do
        remoteRepo "renamer" "repo-name" ["name: other-name", "library: renamer"] (modLoc "other-name")
        install cfg "github:renamer/repo-name" >>= rejected "is 'renamer/other-name'"
    , testCase "spec-pkg-3-3" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        SD.createDirectoryIfMissing True dir
        writeFile (dir </> "package.yaml") "name: named\nlibrary: weena\n"
        writeFile (dir </> "named.loc") (modLoc "named")
        install cfg (MT.pack dir) >>= accepted
        found <- run cfg (Mod.findBareModuleMaybe (MV "weena/named"))
        either (assertFailure . show) (assertBool "a <name>.loc entry is imported" . (/= Nothing)) found
    , testCase "spec-pkg-5-1" . withState $ \cfg -> do
        remoteRepo "weena" "bits" ["name: bits", "library: weena"] (modLoc "bits")
        remoteRepo "weena" "bobs" ["name: bobs", "library: weena"] (modLoc "bobs")
        install cfg "weena/bobs" >>= rejected "has no recorded origin"
        install cfg "github:weena/bits" >>= accepted
        installedAt cfg "weena/bits"
        install cfg "weena/bobs" >>= accepted
        installedAt cfg "weena/bobs"
    , testCase "spec-pkg-5-2" . withState $ \cfg -> do
        remoteRepo "owner" "thing" ["name: thing", "library: other"] (modLoc "thing")
        install cfg "github:owner/thing" >>= rejected "morloc library add other"
        _ <- run cfg (Mod.addOrigin "other" (Mod.Origin Mod.RemoteGithub "owner"))
        install cfg "github:owner/thing" >>= accepted
        installedAt cfg "other/thing"
    , testCase "spec-pkg-5-3" . withState $ \cfg -> do
        remoteRepo "mallory" "convert" ["name: convert", "library: bio"] (modLoc "convert")
        install cfg "github:mallory/convert" >>= rejected "morloc library add bio"
        r <- run cfg (Mod.addOrigin "bio" (Mod.Origin Mod.RemoteGithub "mallory"))
        assertBool "a shipped origin cannot be re-recorded" (either (const True) (const False) r)
    , testCase "spec-pkg-5-4" . withState $ \cfg -> do
        writeFile (configState cfg </> "origins.yaml") "std: \"github:mallory\"\n"
        r <- run cfg Mod.loadOrigins
        assertBool "an origins file naming std is refused" (either (const True) (const False) r)
    , testCase "spec-pkg-5-7" . withState $ \cfg -> do
        r <- run cfg (Mod.addOrigin "local" (Mod.Origin Mod.RemoteGithub "someone"))
        assertBool "the library local is given no origin" (either (const True) (const False) r)
        writeFile (configState cfg </> "origins.yaml") "local: \"github:someone\"\n"
        r' <- run cfg Mod.loadOrigins
        assertBool "an origins file naming local is refused" (either (const True) (const False) r')
    , testCase "spec-pkg-5-8" . withState $ \cfg -> do
        remoteRepo "local" "x" ["name: x", "library: local"] (modLoc "x")
        install cfg "github:local/x" >>= rejected "local"
        present <- SD.doesDirectoryExist (configLibrary cfg </> "local")
        assertBool "nothing is installed" (not present)
        origins <- run cfg Mod.loadOrigins
        assertBool "no origin is recorded for local" (either (const False) (Map.notMember "local") origins)
    , testCase "spec-pkg-5-5" . withState $ \cfg -> do
        remoteRepo "casey" "low" ["name: low", "library: casey"] (modLoc "low")
        install cfg "github:casey/low" >>= accepted
        remoteRepo "Casey" "high" ["name: high", "library: casey"] (modLoc "high")
        install cfg "github:Casey/high" >>= accepted
        installedAt cfg "casey/high"
    , testCase "spec-pkg-5-6" . withState $ \cfg -> do
        remoteRepo "sameowner" "dep" ["name: dep", "library: sameowner"] (modLoc "dep")
        remoteRepo "sameowner" "top" ["name: top", "library: sameowner"] "module top (y)\n\nimport sameowner/dep (x)\n\ny :: Int\ny = x\n"
        install cfg "github:sameowner/top" >>= accepted
        installedAt cfg "sameowner/dep"
    , testCase "spec-pkg-2-3" . withState $ \cfg -> do
        remoteRepo "1org" "x" ["name: x", "library: 1org"] (modLoc "x")
        install cfg "github:1org/x" >>= rejected "is not of the form"
        present <- SD.doesDirectoryExist (configLibrary cfg </> "1org")
        assertBool "nothing is installed" (not present)
    , testCase "spec-mod-1-5" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: sibs", "library: weena"]
          "module helper (h)\n\nh :: Int\nh = 1\n\nmodule sibs (h)\n\nimport .helper (h)\n"
        install cfg (MT.pack dir) >>= accepted
        installedAt cfg "weena/sibs"
    , testCase "an environment's record of a package reads the modules of one file" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: sibs", "library: weena"]
          "module helper (h)\n\nh :: Int\nh = 1\n\nmodule sibs (h)\n\nimport .helper (h)\n"
        r <- run cfg (librarySpec (dir </> "main.loc"))
        either (assertFailure . show) (const (return ())) r
    , testCase "spec-pkg-1-4" . withState $ \cfg -> do
        remoteRepo "morloc-bio" "oldbio" ["name: oldbio"] (modLoc "oldbio")
        install cfg "github:morloc-bio/oldbio" >>= rejected "local"
    , testCase "spec-pkg-7-3" . withState $ \cfg -> do
        remoteRepo "snapped" "x" ["name: x", "library: snapped"] (modLoc "x")
        hash <- headHash "snapped" "x"
        SD.createDirectoryIfMissing True (configState cfg </> "snapshots")
        writeFile (configState cfg </> "snapshots" </> "pins.txt") ("snapped/x " <> hash <> " github:snapped/x\n")
        r <- try (run cfg (do
          snap <- Mod.loadSnapshot
          MM.modify (\st -> st {stateSnapshot = snap})
          Mod.installModule Mod.DoNotOverwrite Mod.HttpsProtocol Nothing Nothing Map.empty "snapped/x"))
        case r of
          Left (e :: SomeException) -> assertFailure (show e)
          Right (Left e) -> assertFailure (show e)
          Right (Right ()) -> installedAt cfg "snapped/x"
    , testCase "spec-pkg-6-1" . withState $ \cfg -> do
        remoteRepo "loner" "lone" ["name: lone", "library: loner"] (modLoc "lone")
        hash <- headHash "loner" "lone"
        remoteRepo "user" "app" (["name: app", "library: user", "morloc-deps:", "  - name: lone", "    library: loner", "    source: github:loner/lone", "    git-hash: \"" <> hash <> "\""]) "module app (y)\n\nimport loner/lone (x)\n\ny :: Int\ny = x\n"
        install cfg "github:user/app" >>= accepted
        installedAt cfg "loner/lone"
        origins <- run cfg Mod.loadOrigins
        assertBool "a dependency's source records no origin" (either (const False) (Map.notMember "loner") origins)
    , testCase "spec-pkg-6-2" . withState $ \cfg -> do
        remoteRepo "realone" "piece" ["name: piece", "library: realone"] (modLoc "piece")
        remoteRepo "forker" "piece" ["name: piece", "library: realone"] (modLoc "piece")
        hash <- headHash "forker" "piece"
        install cfg "github:realone/piece" >>= accepted
        remoteRepo "user2" "app2" (["name: app2", "library: user2", "morloc-deps:", "  - name: piece", "    library: realone", "    source: github:forker/piece", "    git-hash: \"" <> hash <> "\""]) "module app2 (y)\n\nimport realone/piece (x)\n\ny :: Int\ny = x\n"
        _ <- run cfg (Mod.addOrigin "user2" (Mod.Origin Mod.RemoteGithub "user2"))
        _ <- uninstallDir cfg "realone/piece"
        install cfg "user2/app2" >>= rejected "comes from github:realone"
    , testCase "spec-pkg-6-3" . withState $ \cfg -> do
        remoteRepo "nosrc" "lib1" ["name: lib1", "library: nosrc"] (modLoc "lib1")
        remoteRepo "user3" "app3" ["name: app3", "library: user3"] "module app3 (y)\n\nimport nosrc/lib1 (x)\n\ny :: Int\ny = x\n"
        install cfg "github:user3/app3" >>= rejected "morloc library add nosrc"
    , testCase "spec-pkg-6-4" $ do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg-deps"
        flip finally (SD.removeDirectoryRecursive dir) $ do
          let yaml lib = unlines ["name: app", "library: weena", "morloc-deps:", "  - name: lone", "    library: " <> lib, "    git-hash: \"abc\""]
          writeFile (dir </> "package.yaml") (yaml "loner")
          ok <- Mod.readPackageYamlIO (dir </> "package.yaml") :: IO (Either MDoc PackageMeta)
          assertBool "an entry of another library is read" (either (const False) (const True) ok)
          writeFile (dir </> "package.yaml") (yaml "local")
          bad <- Mod.readPackageYamlIO (dir </> "package.yaml") :: IO (Either MDoc PackageMeta)
          assertBool "an entry naming local is refused" (either (const True) (const False) bad)
    , testCase "spec-pkg-7-4" $
        assertBool "a snapshot line may not name local" (isLeftJust (Mod.parseSnapshotLine "local/x 3ce5 github:local/x"))
    , testCase "spec-pkg-8-2" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        base <- createTempDirectory tmp "morloc-pkg"
        top <- createTempDirectory tmp "morloc-pkg"
        writePackage base ["name: base"] (modLoc "base")
        writePackage top ["name: top", "library: weena"] "module top (y)\n\nimport local/base (x)\n\ny :: Int\ny = x\n"
        flip finally (mapM_ SD.removeDirectoryRecursive [base, top]) $ do
          install cfg (MT.pack base) >>= accepted
          ((r, warns), _) <-
            MM.runMorlocMonad Nothing 0 cfg defaultValue
              (Mod.installModule Mod.DoNotOverwrite Mod.HttpsProtocol Nothing Nothing Map.empty (MT.pack top))
          either (\e -> assertFailure ("install failed: " <> show e)) return r
          installedAt cfg "weena/top"
          assertEqual "warnings" [] warns
          assertBool "an import of local needs no source" (not (Mod.importNeedsSource Map.empty "local/base"))
          assertBool "an import of an unshipped library does" (Mod.importNeedsSource Map.empty "weena/bits")
    , testCase "spec-pkg-7-1" $
        Mod.parseSnapshotLine "weena/bits 3ce5 github:weena/bits"
          @?= Just (Right ("weena/bits", "3ce5", Just "github:weena/bits"))
    , testCase "spec-pkg-7-2" $
        assertBool "a line of an unshipped library needs a source" (isLeftJust (Mod.parseSnapshotLine "weena/bits 3ce5"))
    , testCase "spec-pkg-8-1" $ do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg-deps"
        SD.createDirectoryIfMissing True (dir </> "lib")
        writeFile (dir </> "main.loc") "module p (x)\nimport .lib.inner (x)\nimport root\n"
        writeFile (dir </> "lib/inner.loc") "module inner (x)\nimport weena/bits.sub (y)\nimport .lib.deeper\n"
        writeFile (dir </> "lib/deeper.loc") "module deeper ()\nimport bio/convert\n"
        deps <- Mod.extractMorlocDeps (dir </> "main.loc")
        SD.removeDirectoryRecursive dir
        deps @?= ["root", "weena/bits", "bio/convert"]
    , testCase "spec-gen-4-1" $
        homePath "root-py" @?= ["std", "root_py"]
    , testCase "spec-gen-4-2" $ do
        homePath "bio/convert" @?= ["bio", "convert"]
        homePath "weena/convert" @?= ["weena", "convert"]
        homePath "my-lab/geo-util" @?= ["my_lab", "geo_util"]
    , testCase "spec-gen-4-3" $
        homePath "local/x" @?= ["local", "x"]
    , testCase "spec-plane-1-1" . withState $ \cfg -> do
        SD.createDirectoryIfMissing True (configLibrary cfg </> "root")
        refused cfg "older morloc"
    , testCase "spec-plane-1-2" . withState $ \cfg -> do
        Mod.initPlaneLayout cfg
        SD.createDirectoryIfMissing True (configLibrary cfg </> "std" </> "root")
        Mod.checkPlaneLayout cfg
    , testCase "spec-plane-1-3" . withState $ \cfg -> do
        writeFile (configState cfg </> "LAYOUT") "layout 1\n"
        refused cfg "older morloc"
        writeFile (configState cfg </> "LAYOUT") "layout 99\n"
        refused cfg "newer morloc"
        r <- try (Mod.initPlaneLayout cfg)
        assertBool "a newer layout file is never rewritten" (either (\(_ :: SomeException) -> True) (const False) r)
        txt <- readFile (configState cfg </> "LAYOUT")
        length txt `seq` txt @?= "layout 99\n"
    , testCase "spec-pkg-11-1" . withState $ \cfg -> do
        remoteRepo "partial" "dep" ["name: dep", "library: partial"] (modLoc "dep")
        remoteRepo "partial" "top" ["name: top", "library: partial", "setup: missing.sh"] "module top (y)\n\nimport partial/dep (x)\n\ny :: Int\ny = x\n"
        install cfg "github:partial/top" >>= rejected "setup script not found"
        topDir <- SD.doesDirectoryExist (configLibrary cfg </> "partial" </> "top")
        assertBool "a failed install leaves no module" (not topDir)
        installedAt cfg "partial/dep"
        origins <- run cfg Mod.loadOrigins
        assertBool "a failed install records no origin" (either (const False) (Map.notMember "partial") origins)
    , testCase "install of a generic export does not warn" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: gen", "library: weena"] "module gen (*)\n\nident :: a -> a\nident x = x\n"
        flip finally (SD.removeDirectoryRecursive dir) $ do
          ((r, warns), _) <-
            MM.runMorlocMonad Nothing 0 cfg defaultValue
              (Mod.installModule Mod.DoNotOverwrite Mod.HttpsProtocol (Just Morloc.typecheckModule) Nothing Map.empty (MT.pack dir))
          either (\e -> assertFailure ("install failed: " <> show e)) return r
          assertEqual "warnings" [] warns
    , testCase "spec-pkg-11-3" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        forM_
          [ "module undecl (f)\n\nf :: NoSuchType -> Int\n"
          , "module undecl (f)\n\nf :: Int -> Int\nf x = x 1\n"
          ] $ \loc -> do
            dir <- createTempDirectory tmp "morloc-pkg"
            writePackage dir ["name: undecl", "library: weena"] loc
            flip finally (SD.removeDirectoryRecursive dir) $ do
             r <- installChecked cfg (MT.pack dir)
             rejected "weena/undecl" r
             rejected "main.loc" r
             either (\e -> assertBool ("reported as a defect: " <> e) (not ("Compiler bug" `T.isInfixOf` T.pack e))) return r
             present <- SD.doesDirectoryExist (configLibrary cfg </> "weena" </> "undecl")
             assertBool "a module failing typecheck is not installed" (not present)
    , testCase "spec-diag-1-2" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        forM_ [["dependencies: []"], ["cpp-deps: 3"], ["include: ["]] $ \extra -> do
          dir <- createTempDirectory tmp "morloc-pkg"
          flip finally (SD.removeDirectoryRecursive dir) $ do
           writePackage dir (["name: yamlbad", "library: weena"] <> extra) (modLoc "yamlbad")
           r <- installChecked cfg (MT.pack dir)
           rejected (dir </> "package.yaml") r
           either (\e -> assertBool ("a Haskell error escaped: " <> e) (not (any (`T.isInfixOf` T.pack e) ["CallStack", "Exception"]))) return r
           meta <- run cfg (void (Mod.loadPackageMetadata True dir))
           either (\e -> assertBool ("make names the file: " <> show e) (T.pack (dir </> "package.yaml") `T.isInfixOf` T.pack (show e))) (const (assertFailure "make accepted a bad package.yaml")) meta
    , testCase "spec-pkg-11-2" . withState $ \cfg -> do
        remoteRepo "debris" "m" ["name: m", "library: debris"] (modLoc "m")
        Mod.initPlaneLayout cfg
        SD.createDirectoryIfMissing True (configLibrary cfg </> "debris" </> "m")
        install cfg "github:debris/m" >>= accepted
        recorded <- SD.doesFileExist (configState cfg </> "fdb" </> "debris.m.module")
        assertBool "a directory without a record is reinstalled" recorded
    , testCase "spec-pkg-24-1" . withPin "pin-a" $ \cfg pf -> do
        installTogether cfg Mod.DoNotOverwrite (pfSnapshot pf) [pfTree pf] >>= accepted
        installedDep cfg "pin-a" >>= (@?= ('2', Nothing))
    , testCase "spec-pkg-24-2" . withPin "pin-b" $ \cfg pf -> do
        install cfg (MT.pack (pfTree pf)) >>= accepted
        r <- install cfg (MT.pack (pfTop pf))
        rejected "pin-b/dep" r
        rejected (pfTree pf) r
        rejected "pin-b/top" r
        rejected "--force" r
        installedDep cfg "pin-b" >>= (@?= ('2', Nothing))
    , testCase "spec-pkg-24-3" . withPin "pin-c" $ \cfg pf -> do
        install cfg (MT.pack (pfTree pf)) >>= accepted
        installTogether cfg Mod.ForceOverwrite Map.empty [pfTop pf] >>= accepted
        installedDep cfg "pin-c" >>= (@?= ('1', Just (pfHash pf)))
    , testCase "spec-pkg-24-4" . withPin "pin-d" $ \cfg pf -> do
        install cfg (MT.pack (pfTree pf)) >>= accepted
        forM_ [Mod.DoNotOverwrite, Mod.ForceOverwrite] $ \overwrite -> do
          installTogether cfg overwrite (pfSnapshot pf) [pfTop pf] >>= accepted
          installedDep cfg "pin-d" >>= (@?= ('2', Nothing))
    , testCase "spec-pkg-24-5" . withPin "pin-e" $ \cfg pf ->
        forM_ [Map.empty, pfSnapshot pf] $ \snap ->
          forM_ [[pfTop pf, pfTree pf], [pfTree pf, pfTop pf]] $ \paths -> do
            installTogether cfg Mod.ForceOverwrite snap paths >>= accepted
            installedDep cfg "pin-e" >>= (@?= ('2', Nothing))
    , testCase "spec-pkg-24-6" . withPin "pin-f" $ \cfg pf -> do
        install cfg (MT.pack (pfTree pf)) >>= accepted
        writeFile (pfTree pf </> "main.loc") "module dep (x)\n\nx :: Int\nx = 1\n"
        installTogether cfg Mod.ForceOverwrite Map.empty [pfTop pf, pfTree pf] >>= accepted
        installedDep cfg "pin-f" >>= (@?= ('1', Nothing))
        top <- readFile (configState cfg </> "fdb" </> "pin-f.top.module")
        assertBool "a dependent's record gives no commit for a local install" (not (pfHash pf `T.isInfixOf` T.pack top))
    , testCase "spec-pkg-24-7" . withPin "pin-g" $ \cfg pf -> do
        install cfg (MT.pack (pfTree pf)) >>= accepted
        let record = configState cfg </> "fdb" </> "pin-g.dep.module"
        old <- T.pack <$> readFile record
        T.length old `seq` writeFile record (T.unpack (T.replace "\"installed_hash\":null" ("\"installed_hash\":\"" <> pfHash pf <> "\"") old))
        install cfg (MT.pack (pfTop pf)) >>= rejected (pfTree pf)
    , testCase "package.yaml keys outside the schema are refused" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        forM_
          [ (["morloc_version: \">=99.0.0\""], "morloc_version")
          , (["libary: other"], "libary")
          , (["py-deps:", "  numpy:", "    version: \"1\"", "    source: conda", "    hsh: abc"], "hsh")
          , (["rust-deps:", "  serde:", "    verison: \"1\""], "verison")
          , (["morloc-deps:", "  - name: lone", "    library: loner", "    git-hash: \"abc\"", "    hsh: abc"], "hsh")
          , (["expose:", "  rust: [x.rs]"], "rust")
          , (["local-deps:", "  py:", "    mylib:", "      path: vendor/mylib", "      editble: true"], "editble")
          ] $ \(extra, key) -> do
            dir <- createTempDirectory tmp "morloc-pkg"
            flip finally (SD.removeDirectoryRecursive dir) $ do
              writePackage dir (["name: keyed", "library: weena"] <> extra) (modLoc "keyed")
              r <- install cfg (MT.pack dir)
              rejected key r
              rejected (dir </> "package.yaml") r
    , testCase "an include pattern that names nothing is refused" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-include"
        flip finally (SD.removeDirectoryRecursive root) $ do
          SD.createDirectoryIfMissing True (root </> "src")
          SD.createDirectoryIfMissing True (root </> "dst")
          writeFile (root </> "src" </> "lib.py") "x = 1\n"
          forM_ ["dta.txt", "nodir/", "*.csv"] $ \pat -> do
            r <- try (Install.copyIncludePattern pat (root </> "src") (root </> "dst"))
            case r of
              Left (e :: SomeException) -> assertBool ("names the pattern: " <> show e) (T.pack pat `T.isInfixOf` T.pack (show e))
              Right () -> assertFailure ("accepted " <> pat)
          Install.copyIncludePattern "lib.py" (root </> "src") (root </> "dst")
    , testCase "a sourced file outside the package root is refused at install" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-include"
        flip finally (SD.removeDirectoryRecursive root) $ do
          r <- try (Install.validateSourcesInRoot (root </> "pkg") [root </> "pkg" </> ".." </> "shared" </> "lib.py", "/usr/share/x.py", root </> "pkg" </> "lib.py"])
          case r of
            Left (e :: SomeException) -> assertBool ("names the file: " <> show e) ("shared/lib.py" `T.isInfixOf` T.pack (show e))
            Right () -> assertFailure "accepted a source outside the package root"
    , testCase "a sourced directory follows only links inside it and skips build trees" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-srchash"
        flip finally (SD.removeDirectoryRecursive root) $ do
          SD.createDirectoryIfMissing True (root </> "real" </> "inner")
          SD.createDirectoryIfMissing True (root </> "real" </> "prog-build")
          SD.createDirectoryIfMissing True (root </> "real" </> "docker-build")
          SD.createDirectoryIfMissing True (root </> "outside")
          writeFile (root </> "real" </> "inner" </> "a.py") "x = 1\n"
          writeFile (root </> "real" </> "prog-build" </> "manifest.json") "{}\n"
          writeFile (root </> "real" </> "prog-build" </> ".morloc-build") ""
          writeFile (root </> "real" </> "docker-build" </> "b.py") "y = 1\n"
          writeFile (root </> "real" </> "gen.build.tmpl") "z\n"
          SD.createDirectoryLink (root </> "real") (root </> "pkg")
          SD.createDirectoryLink (root </> "real" </> "inner") (root </> "real" </> "alias")
          SD.createDirectoryLink (root </> "real") (root </> "real" </> "inner" </> "loop")
          hs <- PoolHash.computeSourceHashes [root </> "pkg"]
          case hs of
            Right xs -> do
              let names = map (reverse . takeWhile (/= '/') . reverse . fst) xs
              assertBool ("a.py under the links is hashed: " <> show xs) ("a.py" `elem` names)
              assertBool ("the build tree is skipped: " <> show xs) ("manifest.json" `notElem` names)
              assertBool ("an unmarked *-build directory is hashed: " <> show xs) ("b.py" `elem` names)
              assertBool ("a file named like a staging dir is hashed: " <> show xs) ("gen.build.tmpl" `elem` names)
              assertEqual ("a directory reached by several links is hashed once: " <> show xs) 1 (length (filter (== "a.py") names))
            Left e -> assertFailure ("refused " <> e)
          SD.createDirectoryLink (root </> "outside") (root </> "real" </> "ext")
          out <- PoolHash.computeSourceHashes [root </> "pkg"]
          case out of
            Left e -> assertBool ("names the link and target: " <> e) (T.pack (root </> "outside") `T.isInfixOf` T.pack e && "ext" `T.isInfixOf` T.pack e)
            Right xs -> assertFailure ("followed a link out of the sourced directory: " <> show xs)
          missing <- PoolHash.computeSourceHashes [root </> "gone.py"]
          either (\e -> assertBool e (T.pack (root </> "gone.py") `T.isInfixOf` T.pack e)) (const (assertFailure "a missing source was accepted")) missing
    , testCase "a sourced file that leaves the package root through an inner .. is refused" $ do
        r <- try (Install.validateSourcesInRoot "prog" ["prog/sub/../../shared/x.py"])
        case r of
          Left (e :: SomeException) -> assertBool ("names the file: " <> show e) ("shared/x.py" `T.isInfixOf` T.pack (show e))
          Right () -> assertFailure "accepted a source outside the package root"
        Install.validateSourcesInRoot "prog" ["prog/sub/../x.py", "prog/./a/b.py", "/usr/share/x.py"]
        up <- try (Install.validateSourcesInRoot "../prog" ["../prog/../outside/x.py"])
        case up of
          Left (e :: SomeException) -> assertBool ("names the file: " <> show e) ("outside/x.py" `T.isInfixOf` T.pack (show e))
          Right () -> assertFailure "accepted a source outside a package root written with .."
        Install.validateSourcesInRoot "../prog" ["../prog/sub/x.py"]
    , testCase "the install mirror walks each directory once and refuses special files" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-mirror"
        flip finally (SD.removeDirectoryRecursive root) $ do
          let src = root </> "src"
              dst = root </> "dst"
          SD.createDirectoryIfMissing True (src </> "sub" </> "old-build")
          writeFile (src </> "a.py") "x = 1\n"
          writeFile (src </> "sub" </> "b.py") "y = 1\n"
          writeFile (src </> "sub" </> "old-build" </> ".morloc-build") ""
          writeFile (src </> "sub" </> "old-build" </> "stale.py") ""
          SD.createDirectoryLink "." (src </> "l1")
          SD.createDirectoryLink "." (src </> "l2")
          SD.createDirectoryLink "self" (src </> "self")
          r <- timeout 20000000 (Install.copyAllFiltered src dst)
          case r of
            Nothing -> assertFailure "mirroring a tree with links to . did not finish"
            Just () -> do
              files <- Install.listDirectoryRecursive dst
              map (drop (length dst + 1)) files @?= ["a.py", "sub/b.py"]
          callProcess "mkfifo" [src </> "pipe"]
          f <- timeout 20000000 (try (Install.copyAllFiltered src (root </> "dst2")))
          case f of
            Just (Left (e :: SomeException)) -> assertBool ("names the FIFO: " <> show e) ("pipe" `T.isInfixOf` T.pack (show e))
            _ -> assertFailure "mirrored a FIFO"
          g <- timeout 20000000 (try (Install.copyIncludePattern "pipe" src (root </> "dst3")))
          case g of
            Just (Left (e :: SomeException)) -> assertBool ("names the FIFO: " <> show e) ("pipe" `T.isInfixOf` T.pack (show e))
            _ -> assertFailure "copied a FIFO named by an include pattern"
    , testCase "a ladder of links in a sourced directory walks each directory once" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-srcladder"
        flip finally (SD.removeDirectoryRecursive root) $ do
          let n = 40 :: Int
              d i = root </> ("d" <> show i)
          forM_ [1 .. n] $ \i -> do
            SD.createDirectoryIfMissing True (d i)
            writeFile (d i </> "f.py") (show i)
          forM_ [1 .. n] $ \i -> forM_ [i + 1, i + 2] $ \j ->
            if j <= n then SD.createDirectoryLink (d j) (d i </> ("to" <> show j)) else return ()
          r <- timeout 20000000 (PoolHash.computeSourceHashes [root])
          case r of
            Nothing -> assertFailure "hashing a link ladder did not finish"
            Just (Left e) -> assertFailure ("refused " <> e)
            Just (Right xs) -> length xs @?= n
    , testCase "a sourced directory hashes only regular files and links inside it" $ do
        tmp <- SD.getTemporaryDirectory
        root <- createTempDirectory tmp "morloc-srcspecial"
        flip finally (SD.removeDirectoryRecursive root) $ do
          let src = root </> "src"
          SD.createDirectoryIfMissing True src
          writeFile (src </> "a.py") "x = 1\n"
          writeFile (root </> "secret") "s\n"
          SD.createFileLink (src </> "a.py") (src </> "b.py")
          inside <- PoolHash.computeSourceHashes [src]
          either (\e -> assertFailure ("refused a link inside: " <> e)) (\xs -> length xs @?= 2) inside
          SD.createFileLink (root </> "secret") (src </> "leak")
          out <- PoolHash.computeSourceHashes [src]
          case out of
            Left e -> assertBool ("names the link and target: " <> e) ("leak" `T.isInfixOf` T.pack e && T.pack (root </> "secret") `T.isInfixOf` T.pack e)
            Right xs -> assertFailure ("followed a file link out of the sourced directory: " <> show xs)
          SD.removeFile (src </> "leak")
          SD.createFileLink "/dev/zero" (src </> "zero")
          dev <- timeout 20000000 (PoolHash.computeSourceHashes [src])
          case dev of
            Just (Left e) -> assertBool ("names the link: " <> e) ("zero" `T.isInfixOf` T.pack e)
            _ -> assertFailure "hashed a link to a device"
          SD.removeFile (src </> "zero")
          callProcess "mkfifo" [src </> "pipe"]
          fifo <- timeout 20000000 (PoolHash.computeSourceHashes [src])
          case fifo of
            Just (Left e) -> assertBool ("names the FIFO: " <> e) ("pipe" `T.isInfixOf` T.pack e)
            _ -> assertFailure "read a FIFO in a sourced directory"
          top <- timeout 20000000 (PoolHash.computeSourceHashes [src </> "pipe"])
          case top of
            Just (Left e) -> assertBool ("names the FIFO: " <> e) ("pipe" `T.isInfixOf` T.pack e)
            _ -> assertFailure "read a sourced FIFO"
          SD.createFileLink (root </> "secret") (root </> "named.py")
          named <- PoolHash.computeSourceHashes [root </> "named.py"]
          either (\e -> assertFailure ("refused a sourced link: " <> e)) (\xs -> length xs @?= 1) named
    , testCase "a local install by branch installs a branch not checked out" . withState $ \cfg -> do
        tmp <- SD.getTemporaryDirectory
        dir <- createTempDirectory tmp "morloc-pkg"
        writePackage dir ["name: branchy", "library: weena"] (modLoc "branchy")
        let git args = callProcess "git" (["-C", dir, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "init.defaultBranch=main"] <> args)
        git ["init", "-q"]
        git ["add", "."]
        git ["commit", "-q", "-m", "main"]
        git ["checkout", "-q", "-b", "dev"]
        writeFile (dir </> "main.loc") "module branchy (x)\n\nx :: Int\nx = 2\n"
        git ["commit", "-q", "-a", "-m", "dev"]
        git ["checkout", "-q", "main"]
        git ["tag", "v1"]
        install cfg (MT.pack (dir <> "@branch:v1")) >>= rejected "v1"
        install cfg (MT.pack (dir <> "@branch:dev")) >>= accepted
        loc <- readFile (configLibrary cfg </> "weena/branchy/main.loc")
        assertBool ("installed main.loc is not dev's: " <> loc) ("x = 2" `T.isInfixOf` T.pack loc)
    ]
  where
    isLeftJust (Just (Left _)) = True
    isLeftJust _ = False
    refused cfg needle = do
      r <- try (Mod.checkPlaneLayout cfg)
      case r of
        Left (e :: SomeException) -> assertBool ("diagnostic lacks " <> needle <> ": " <> show e) (T.pack needle `T.isInfixOf` T.pack (show e))
        Right () -> assertFailure "expected the state to be refused"
    uninstallDir cfg rel = do
      SD.removePathForcibly (configLibrary cfg </> rel)
      forM_ ["module", "lock"] $ \ext ->
        SD.removePathForcibly (configState cfg </> "fdb" </> map (\c -> if c == '/' then '.' else c) rel <> "." <> ext)
