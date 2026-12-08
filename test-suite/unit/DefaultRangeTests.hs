{- |
Module      : DefaultRangeTests
Description : Checks of `@default` values against their wire types
-}
module DefaultRangeTests (defaultRangeTests) where

import qualified Data.Scientific as DS
import qualified Data.Text as T
import Morloc.CodeGenerator.Nexus (base64Length, integerInRange)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit

i64 :: (Maybe Integer, Maybe Integer)
i64 = (Just (-(2 ^ (63 :: Int))), Just (2 ^ (63 :: Int) - 1))

defaultRangeTests :: TestTree
defaultRangeTests =
  localOption (mkTimeout 2000000) $
    testGroup
      "Integral default range"
      [ testCase "a value within the bounds is in range" $
          integerInRange i64 (read "1e18") @?= True
      , testCase "a value just past a bound is out of range" $
          integerInRange i64 (read "9223372036854775808") @?= False
      , testCase "a huge exponent is out of range without being built" $
          integerInRange i64 (read "1e1000000000") @?= False
      , testCase "a huge negative exponent is out of range" $
          integerInRange i64 (read "-1e1000000000") @?= False
      , testCase "zero below a positive lower bound is out of range" $
          integerInRange (Just 1, Just 5) 0 @?= False
      , testCase "a large value is in range of a type bounded only below" $
          integerInRange (Just 0, Nothing) (read "1e30") @?= True
      , testCase "a large negative value is out of range of an unsigned type" $
          integerInRange (Just 0, Nothing) (read "-1e1000000000") @?= False
      , testCase "zero with a huge exponent is zero" $
          integerInRange i64 (read "0e1000000000") @?= True
      , testCase "a huge value is in range of a type bounded only below" $
          integerInRange (Just 0, Nothing) (read "1e1000000000") @?= True
      , testCase "a value is compared with a negative lower bound" $
          integerInRange i64 (read "-9223372036854775809") @?= False
      , testCase "an integer written with a negative exponent is read exactly" $
          integerInRange (Just 0, Just 255) (read "25500e-2") @?= True
      , testCase "the largest exponent is out of range without being built" $
          integerInRange i64 (DS.scientific 1 maxBound) @?= False
      , testCase "the largest exponent is in range of a type bounded only below" $
          integerInRange (Just 0, Nothing) (DS.scientific 1 maxBound) @?= True
      , testCase "an unbounded type takes any integer" $
          integerInRange (Nothing, Nothing) (read "1e1000000000") @?= True
      , testCase "a base64 default gives its decoded length (WIRE-12)" $
          map (base64Length . T.pack) ["aGk=", "aGk", "+/8=", "-_8", "", "AQIDBA=="]
            @?= map Right [2, 2, 2, 2, 0, 4]
      , testCase "malformed base64 defaults are refused (WIRE-12)" $
          [t | t <- ["aG k=", "QR==", "+_8=", "a===", "aGk==", "a", "aG="], Right _ <- [base64Length (T.pack t)]]
            @?= []
      ]
