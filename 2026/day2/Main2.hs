-- https://adventofcode.com/2026/day/2
import Data.List (groupBy, sort, group, sortBy)
main :: IO()

main = do
  content <- readFile "input.txt"
  let program = map transformColor content

  print $ solve content

solve :: [Char] -> Int
solve x = let
  program = map transformColor x
  arragned_program = sortBy (\a b -> (compare (rem (b+4) 6) (rem (a+4) 6))) program
  in go arragned_program 1 0

type Program = [Int]
type Cur = Int
type Acc = Int

go :: Program -> Cur -> Acc -> Acc
go [] _ acc = acc
go (x:xs) cur acc = go xs x acc+(rem (x-cur+5) 6)+1

transformColor :: Char -> Int
transformColor x = case x of
  'r' -> 1
  'o' -> 2
  'y' -> 3
  'g' -> 4
  'b' -> 5
  'v' -> 6
  _ -> 0
