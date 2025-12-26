module Day09 (main, part1, part2) where

import AOC (mkAoCMain)
import AOC.Data.String (splitOn)
import AOC.Data.Tuple (fromList2)
import qualified Data.Text as T

type Coord = (Int, Int)

type Line = (Coord, Coord)

main :: IO ()
main = mkAoCMain 2025 09 part1 part2

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = map (x,) xs ++ pairs xs

edges :: [Coord] -> [Line]
edges xs = edges' $ take (length xs + 1) $ cycle xs
  where
    edges' [] = []
    edges' [_] = []
    edges' (a : b : xs') = (a, b) : edges' (b : xs')

area :: Coord -> Coord -> Int
area (ax, ay) (bx, by) = abs (ax - bx + 1) * abs (ay - by + 1)

sides :: (Coord, Coord) -> [(Coord, Coord)]
sides ((ax, ay), (bx, by)) =
  [ ((ax, ay), (ax, by)),
    ((ax, by), (bx, by)),
    ((bx, by), (bx, ay)),
    ((bx, ay), (ax, ay))
  ]

isHorizontal :: Line -> Bool
isHorizontal ((_, ay), (_, by)) = ay == by

isVertical :: Line -> Bool
isVertical = not . isHorizontal

intersects :: Line -> Line -> Bool
intersects l@((ax, ay), (bx, by)) r@((cx, cy), (dx, dy))
  | isHorizontal l && isHorizontal r = ay == cy && (ax `between` (cx, dx) || bx `between` (cx, dx) || cx `between` (ax, bx) || dx `between` (ax, bx))
  | isVertical l && isVertical r = ax == cx && (ay `between` (cy, dy) || by `between` (cy, dy) || cy `between` (ay, by) || dy `between` (ay, by))
  | isHorizontal l && isVertical r = cx `between` (ax, bx) && ay `between` (cy, dy)
  | isVertical l && isHorizontal r = cy `between` (ay, by) && ax `between` (cx, dx)
  | otherwise = error "shouldn't have this case"

between :: (Ord a) => a -> (a, a) -> Bool
between v (a, b) = (a < v && v < b) || (b < v && v < a)

parse :: T.Text -> [Coord]
parse =
  map (fromList2 . map (read :: String -> Int) . splitOn ",")
    . lines
    . T.unpack

part1 :: T.Text -> Int
part1 =
  maximum
    . map (uncurry area)
    . pairs
    . parse

part2 :: T.Text -> Int
part2 =
  maximum
    . map (uncurry area)
    . ( \(es, ps) ->
          filter
            (not . any (\s -> any (s `intersects`) es) . sides)
            ps
      )
    . (\xs -> (edges xs, pairs xs))
    . parse
