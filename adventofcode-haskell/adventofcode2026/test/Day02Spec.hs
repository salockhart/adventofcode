module Day02Spec (spec) where

import qualified Data.Text as T
import Day02 (part1, part2)
import Test.Hspec

input0 :: T.Text
input0 = "obbvb"

input1 :: T.Text
input1 = "roygbv"

input2 :: T.Text
input2 = "vbgyor"

input3 :: T.Text
input3 = "vvvvvv"

input4 :: T.Text
input4 = "rybryb"

input5 :: T.Text
input5 = "vrvbvg"

input6 :: T.Text
input6 = "groovyyoyo"

input7 :: T.Text
input7 = "roygbvroygbvroygbv"

spec :: Spec
spec = do
  describe "Part1" $ do
    it ("\n" ++ T.unpack input0) $ do
      part1 input0 `shouldSatisfy` (== 16)

    it ("\n" ++ T.unpack input1) $ do
      part1 input1 `shouldSatisfy` (== 11)

    it ("\n" ++ T.unpack input2) $ do
      part1 input2 `shouldSatisfy` (== 30)

    it ("\n" ++ T.unpack input3) $ do
      part1 input3 `shouldSatisfy` (== 35)

  describe "Part2" $ do
    it ("\n" ++ T.unpack input4) $ do
      part2 input4 `shouldSatisfy` (== 32)

    it ("\n" ++ T.unpack input5) $ do
      part2 input5 `shouldSatisfy` (== 33)

    it ("\n" ++ T.unpack input6) $ do
      part2 input6 `shouldSatisfy` (== 55)

    it ("\n" ++ T.unpack input7) $ do
      part2 input7 `shouldSatisfy` (== 103)
