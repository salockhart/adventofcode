module Day01 (main, part1, part2) where

import AOC (mkAoCMain)
import Data.List (group, sort, sortOn)
import qualified Data.Ord
import qualified Data.Text as T

main :: IO ()
main = mkAoCMain 2026 01 part1 part2

solve :: (Num c, Show c, Ord b, Ord c, Read c) => ([c] -> b) -> T.Text -> c
solve fn =
  product
    . map head
    . take 3
    . sortOn fn
    . group
    . sort
    . map (read . T.unpack)
    . T.lines

part1 :: T.Text -> Int
part1 = solve (Data.Ord.Down . length)

part2 :: T.Text -> Int
part2 = solve length
