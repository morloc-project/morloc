{- |
Module      : InstalledProgramTests
Description : Which directory `morloc uninstall NAME` removes
-}
module InstalledProgramTests (installedProgramTests) where

import Morloc.ProgramBuilder.Paths (installedProgramDir)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

withExeDir :: String -> [FilePath] -> (FilePath -> IO a) -> IO a
withExeDir tag progs act = do
  tmp <- getTemporaryDirectory
  let root = tmp </> ("morloc-installed-" <> tag)
      exe = root </> "exe"
  mapM_ (createDirectoryIfMissing True . (exe </>)) progs
  r <- act exe
  removeDirectoryRecursive root
  return r

installedProgramTests :: TestTree
installedProgramTests =
  testGroup
    "installedProgramDir"
    [ testCase "names only the program's own directory" $
        withExeDir "own" ["foo", "foo-tools"] $ \exe ->
          installedProgramDir exe "foo" >>= (@?= Just (exe </> "foo"))
    , testCase "a program whose name extends another's is not a match" $
        withExeDir "prefix" ["foo-tools"] $ \exe ->
          installedProgramDir exe "foo" >>= (@?= Nothing)
    , testCase "a name that is not one path component names nothing" $
        withExeDir "escape" ["foo", "x"] $ \exe -> do
          installedProgramDir exe "../exe" >>= (@?= Nothing)
          installedProgramDir exe "foo/../x" >>= (@?= Nothing)
          installedProgramDir exe "." >>= (@?= Nothing)
          installedProgramDir exe "" >>= (@?= Nothing)
    ]
