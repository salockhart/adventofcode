module Day09Spec (spec) where

import qualified Data.Text as T
import Day09 (part1, part2)
import Test.Hspec

input :: T.Text
input =
  "7,1\n\
  \11,1\n\
  \11,7\n\
  \9,7\n\
  \9,5\n\
  \2,5\n\
  \2,3\n\
  \7,3"

spec :: Spec
spec = do
  describe "Part1" $ do
    it ("\n" ++ T.unpack input) $ do
      part1 input `shouldSatisfy` (== 50)

  describe "Part2" $ do
    it ("\n" ++ T.unpack input) $ do
      part2 input `shouldSatisfy` (== 24)
