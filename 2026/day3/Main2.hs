import Data.Bits (Bits(shiftL, (.&.), shiftR))
import Data.Tree (flatten)
import Data.Set as Set
-- https://adventofcode.com/2026/day/3

main :: IO()
main = do
  content <- readFile "input.txt"
  
  let points = parseForest content
  let sets = Set.fromList points
  
  print $ sum [ 1 |
      (x1, y1) <- points,
      (x2, y2) <- points,
      let dx = x2 - x1,
      let dy = y2 - y1,
      dx > 0,
      dy >= 0,
      Set.member (x1-dy, y1+dx) sets,
      Set.member (x2-dy, y2+dx) sets
    ]

type Coor = (Int, Int)

parseForest :: String -> [Coor]
parseForest x = [(a, b) | (a, l) <- zip [1..] $ lines x, (b, c) <- zip [1..] l, c == '#']
