import Data.Bits (Bits(shiftL, (.&.), shiftR))
import Data.Tree (flatten)
-- https://adventofcode.com/2026/day/3

main :: IO()
main = do
  content <- readFile "input.txt"
  
  let forest = parseForest content
  
  print $ findSquares forest

type Forest = [Integer]

parseForest :: String -> Forest
parseForest = map (parseLine 0) . lines 

-- transform a line into a bitmask integer
parseLine :: Integer -> String -> Integer
parseLine acc "" = acc
parseLine acc (x:xs) = parseLine ((shiftL acc 1) + if x == '#' then 1 else 0) xs

findSquares :: Forest -> Integer
findSquares x = sum $ map (\(a, b, d) -> bitSum ((shiftLAnd a b d) .&. (shiftLAnd b a d))) (pair_with_distance x)

shiftLAnd :: Integer -> Integer -> Int -> Integer
shiftLAnd a b d = (shiftL a d) .&. b

bitSum :: Integer -> Integer
bitSum 0 = 0
bitSum x = 1 + bitSum (x .&. (x-1))

pair_with_distance :: [a] -> [(a, a, Int)]
pair_with_distance (x:xs) = [(x, y, d) | (y, d) <- zip xs [1..]] ++ pair_with_distance xs
pair_with_distance _ = []

--- I thought it was a rectangle problem, not a square one
combination2 :: Integer -> Integer
combination2 x = x * (x-1) `div` 2

findRectangles :: Forest -> Integer
findRectangles x = sum $ map (combination2 . (\(a, b, _) -> bitSum (a .&. b))) (pair_with_distance x)