module Main where

import Data.List (nub)
import Data.Set qualified as Set
import Numeric (showOct)
import Text.Printf (printf)

data Instruction
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Char Char
  | Octal
  | Backspace
  deriving (Show)

handleInstruction :: Int -> Instruction -> Int
handleInstruction n (Append x)
  | n == 0 = x
  | otherwise = n * 10 + x
handleInstruction n (Multiply x) = n * x
handleInstruction n (Divide x) = n `div` x
handleInstruction n (Replace x y) = read $ map replace (show n)
  where
    replace c = if c == x then y else c
handleInstruction n Octal = read $ showOct n ""
handleInstruction n (Backspace)
  | length (show n) == 1 = 0
  | otherwise = n `div` 10

solve :: [Instruction] -> Int
solve = foldl' handleInstruction 0

permutations3 :: [Instruction] -> [[Instruction]]
permutations3 xs = [[x, y, z] | x <- xs, y <- xs, z <- xs]

handleInstructionSafe :: Int -> Instruction -> Int
handleInstructionSafe n instruction =
  let result = handleInstruction n instruction
   in if length (show result) > 4 then n else result

nextStates :: Int -> [Instruction] -> [Int]
nextStates n = map (handleInstructionSafe n)

reachable :: [Instruction] -> Set.Set Int
reachable instructions = go (Set.singleton 0) [0]
  where
    go visited [] = visited
    go visited (n : queue) =
      let candidates = nextStates n instructions
          newStates = filter (`Set.notMember` visited) candidates
          visited' = foldr Set.insert visited newStates
       in go visited' (queue ++ newStates)

parseInstruction :: String -> Instruction
parseInstruction s = case extractLabel s of
  "oct" -> Octal
  "bksp" -> Backspace
  ['*', xs] -> Multiply (read [xs])
  ['/', xs] -> Divide (read [xs])
  [x, '-', '>', y] -> Replace x y
  x -> Append (read x)
  where
    extractLabel ('[' : xs) = takeWhile (/= ']') xs

parseInstructions :: String -> [Instruction]
parseInstructions s = map parseInstruction (words s)

part1 :: [Instruction] -> Int
part1 = sum . Set.fromList . map solve . permutations3

part2 :: [Instruction] -> Int
part2 = sum . reachable

main :: IO ()
main = do
  input <- parseInstructions <$> readFile "input/05.txt"
  printf "Part 1: %d\n" (part1 input)
  printf "Part 2: %d\n" (part2 input)
