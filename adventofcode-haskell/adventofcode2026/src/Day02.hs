module Day02 (main, part1, part2) where

import AOC (mkAoCMain)
import Data.Bifunctor (Bifunctor (first))
import Data.List (elemIndex, sortOn)
import qualified Data.Text as T

main :: IO ()
main = mkAoCMain 2026 02 part1 part2

dropUntil' :: Char -> String -> (Int, String)
dropUntil' _ [] = (0, [])
dropUntil' x (x' : xs)
  | x == x' = (1, xs)
  | otherwise = first (+ 1) $ dropUntil' x xs

part1 :: T.Text -> Int
part1 =
  fst
    . foldl
      (\(d, ps) i -> first (+ d) $ dropUntil' i ps)
      (0, drop 1 $ cycle "roygbv")
    . T.unpack
    . T.stripEnd

part2 :: T.Text -> Int
part2 =
  part1
    . T.pack
    . sortOn (`elemIndex` "rvbgyo")
    . T.unpack
    . T.stripEnd
