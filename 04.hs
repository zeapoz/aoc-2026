module Main where

import Data.List (transpose)
import Text.Printf (printf)

groups :: Int -> String -> [String]
groups n xs
  | null xs = []
  | otherwise = take n xs : groups n (drop n xs)

allGroupsEqual :: Int -> String -> Bool
allGroupsEqual n xs = all matches $ transpose (groups n xs)
  where
    matches column = case filter (/= '?') column of
      [] -> True
      (x : xs) -> all (== x) xs

solve :: String -> Int
solve xs = until (\n -> allGroupsEqual n xs) (+ 1) 1

part1 :: String -> Int
part1 = sum . map solve . lines

part2 :: String -> Int
part2 = solve . filter (/= '\n')

main :: IO ()
main = do
  input <- readFile "input/04.txt"
  printf "Part 1: %d\n" (part1 input)
  printf "Part 2: %d\n" (part2 input)
