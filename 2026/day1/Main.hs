-- https://adventofcode.com/2026/day/1
import Data.List (sort, group, sortBy)

main :: IO()
main = do
  content <- readFile "input.txt"
  let numbers :: [Int] = map read $ lines content
  let numbers_with_count = map (\(x:xs) -> (x, length xs+1)) $ group . sort $ numbers
  let ((a,_):(b,_):(c,_):_) = sortBy (\(_, a) (_, b) -> compare b a) numbers_with_count
  
  print (a*b*c)