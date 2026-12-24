module IntrinsicDeclTests
  ( intrinsicDeclTests
  ) where

import Morloc.Intrinsics
import Morloc.Namespace.Expr
import Test.Tasty
import Test.Tasty.HUnit

-- The sets are written out, not computed, so that a changed declaration has to
-- be changed here too.
intrinsicDeclTests :: TestTree
intrinsicDeclTests =
  testGroup
    "Intrinsic declarations"
    [ testCase "the intrinsics that perform IO" $ filter intrinsicIsIO every @?= filter (`elem` performIO) every
    , testCase "the intrinsics whose call can fail" $ filter intrinsicIsFallible every @?= filter (`elem` canFail) every
    ]
  where
    every = [minBound .. maxBound] :: [Intrinsic]

canFail :: [Intrinsic]
canFail =
  [ IntrSave
  , IntrSaveJ
  , IntrLoad
  , IntrRead
  , IntrNarrow
  , IntrOpen
  , IntrFSchema
  , IntrFLength
  , IntrStreamLayout
  , IntrNext
  , IntrWrite
  , IntrSinkWrite
  , IntrAppend
  , IntrConcat
  , IntrFlush
  , IntrStdin
  , IntrTmpfile
  ]

performIO :: [Intrinsic]
performIO =
  [ IntrSave
  , IntrSaveJ
  , IntrLoad
  , IntrUnpack
  , IntrOpen
  , IntrClose
  , IntrFSchema
  , IntrFLength
  , IntrStreamLayout
  , IntrNext
  , IntrStream
  , IntrWrite
  , IntrSinkWrite
  , IntrAppend
  , IntrConcat
  , IntrFlush
  , IntrStdin
  , IntrStdout
  , IntrStdoutBracket
  , IntrCloseCollect
  , IntrStderr
  , IntrTell
  , IntrCollect
  , IntrTmpfile
  , IntrReplay
  , IntrChannel
  , IntrSpawn
  , IntrSettle
  , IntrGather
  , IntrGatherPut
  , IntrGatherNative
  , IntrGatherPutNative
  , IntrFold
  , IntrFoldFile
  , IntrFoldPut
  ]
