module Main where

import Data.List (group, sort, sortBy)
import Data.Ord (comparing)
import Text.Printf (printf)

threeCommon :: ([Int] -> [Int] -> Ordering) -> [Int] -> [Int]
threeCommon cmp = map head . take 3 . sortBy cmp . group . sort

threeMostCommon :: [Int] -> [Int]
threeMostCommon = threeCommon (flip (comparing length))

threeLeastCommon :: [Int] -> [Int]
threeLeastCommon = threeCommon (comparing length)

solve :: ([Int] -> [Int]) -> [Int] -> Int
solve f = product . f

part1 :: [Int] -> Int
part1 = solve threeMostCommon

part2 :: [Int] -> Int
part2 = solve threeLeastCommon

main :: IO ()
main = do
  input <- map read . lines <$> readFile "input/01.txt"
  printf "Part 1: %d\n" $ part1 input
  printf "Part 2: %d\n" $ part2 input
