module Day01Spec (spec) where

import qualified Data.Text as T
import Day01 (part1, part2)
import Test.Hspec

input :: T.Text
input =
  "57\n\
  \57\n\
  \55\n\
  \57\n\
  \76\n\
  \78\n\
  \57\n\
  \45\n\
  \43\n\
  \78\n\
  \43\n\
  \76\n\
  \43\n\
  \78\n\
  \57\n\
  \45\n\
  \57\n\
  \76\n\
  \43\n\
  \43\n\
  \76"

spec :: Spec
spec = do
  describe "Part1" $ do
    it ("\n" ++ T.unpack input) $ do
      part1 input `shouldSatisfy` (== 186276)

  describe "Part2" $ do
    it ("\n" ++ T.unpack input) $ do
      part2 input `shouldSatisfy` (== 193050)
