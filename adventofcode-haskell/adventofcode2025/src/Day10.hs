module Day10 (main, part1, part2) where

import AOC (dbg, mkAoCMain)
import AOC.Data.String (splitOn)
import AOC.Pathing.AStar (aStar)
import AOC.Pathing.Dijkstra (dijkstra)
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Debug.Trace (trace)

main :: IO ()
main = mkAoCMain 2025 10 part1 part2

parse :: T.Text -> [([Char], [[Int]], [Int])]
parse = map parse' . lines . T.unpack
  where
    parse' l = do
      let parts = splitOn " " l
      let indicators = head parts
      let joltages = last parts
      let buttons = tail $ init parts
      ( tail $ init indicators,
        map (map (read :: String -> Int) . splitOn "," . tail . init) buttons,
        map (read :: String -> Int) $ splitOn "," $ tail $ init joltages
        )

solveIndicators :: ([Char], [[Int]], [Int]) -> Maybe (Int, [[[Char]]])
solveIndicators (indicators, buttons, _) =
  dijkstra
    (\is -> map (\bs -> (applyButtons is bs, 1)) buttons)
    (map (const '.') indicators)
    (== indicators)
  where
    applyButtons = foldl toggleButton
    toggleButton is i =
      let splits = splitAt i is
       in case splits of
            (ys, z : zs) -> ys ++ [if z == '.' then '#' else '.'] ++ zs
            _ -> error "couldn't split the buttons"

solveJoltages :: ([Char], [[Int]], [Int]) -> Maybe (Int, [[[Int]]])
solveJoltages (_, buttons, joltages) =
  aStar
    (\(is, _) -> -(sum (zipWith (-) joltages is)))
    ( \is ->
        trace ("is=" ++ show is) $
          filter (all (uncurry (>=)) . zip joltages . fst) $
            map (\bs -> (applyJoltage is bs, 1)) buttons
    )
    (map (const 0) joltages)
    (== joltages)
  where
    applyJoltage = foldl incJoltage
    incJoltage is i =
      let splits = splitAt i is
       in case splits of
            (ys, z : zs) -> ys ++ [z + 1] ++ zs
            _ -> error "couldn't split the buttons"

part1 :: T.Text -> Int
part1 =
  sum
    . map (fst . fromJust . solveIndicators)
    . parse

part2 :: T.Text -> Int
part2 =
  sum
    . map (fst . fromJust . solveJoltages)
    . parse
