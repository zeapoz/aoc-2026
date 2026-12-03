module Main where

import Data.List (sort)
import Data.Set qualified as Set
import Text.Printf (printf)

type Grid = [[Bool]]
type Point = (Int, Int)

part1 :: Grid -> Int
part1 grid =
  length
    [ ()
    | (x, y) <- points grid,
      size <- [1 .. min (height - 1 - y) (width - 1 - x)],
      all
        (isFilled grid)
        [ (x, y),
          (x + size, y),
          (x, y + size),
          (x + size, y + size)
        ]
    ]
  where
    height = length grid
    width = length (head grid)

part2 :: Grid -> Int
part2 grid =
  Set.size . Set.fromList $
    [ sort (squareCorners a b)
    | a <- points grid,
      b <- points grid,
      a < b,
      all (isFilled grid) (squareCorners a b)
    ]

squareCorners :: Point -> Point -> [Point]
squareCorners a b =
  [a, b, addPoints b rotated, addPoints a rotated]
  where
    rotated = rotate (subtractPoints b a)

subtractPoints :: Point -> Point -> Point
subtractPoints (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

addPoints :: Point -> Point -> Point
addPoints (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

rotate :: Point -> Point
rotate (x, y) = (-y, x)

points :: Grid -> [Point]
points grid =
  [ (x, y)
  | (y, row) <- zip [0 ..] grid,
    (x, True) <- zip [0 ..] row
  ]

isFilled :: Grid -> Point -> Bool
isFilled grid (x, y) =
  y >= 0
    && y < length grid
    && x >= 0
    && x < length (head grid)
    && grid !! y !! x

parseGrid :: String -> Grid
parseGrid = map (map charToBool) . lines

charToBool :: Char -> Bool
charToBool '#' = True
charToBool '.' = False

main :: IO ()
main = do
  grid <- parseGrid <$> readFile "input/03.txt"
  printf "Part 1: %d\n" (part1 grid)
  printf "Part 2: %d\n" (part2 grid)
