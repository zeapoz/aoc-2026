module Main where

import Text.Printf (printf)
import Distribution.Utils.String (trim)
import Data.List (sortBy)
import Data.Ord (comparing)

colorToIdx :: Char -> Int
colorToIdx 'r' = 0
colorToIdx 'o' = 1
colorToIdx 'y' = 2
colorToIdx 'g' = 3
colorToIdx 'b' = 4
colorToIdx 'v' = 5

step :: Int -> Char -> Int
step pos target
  | dist == 0 = pos + 6
  | otherwise = pos + dist
  where
    localPos = pos `mod` 6
    dist = (colorToIdx target - localPos) `mod` 6

solve :: String -> Int
solve = foldl' step 0

part1 :: String -> Int
part1 = solve

part2 :: String -> Int
part2 = solve . optimize

optimize :: String -> String
optimize = sortBy (flip (comparing sortKey))
  where
    sortKey 'r' = 6
    sortKey c = colorToIdx c

main ::  IO ()
main = do
  input <- trim <$> readFile "input/02.txt"
  printf "Part 1: %d\n" $ part1 input
  printf "Part 2: %d\n" $ part2 input
