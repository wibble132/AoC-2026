{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}

module Day03 (Day03) where

import Base (Day (..), TestCase (..), testCaseP1, testCaseP2)
import Data.Array (Array)
import qualified Data.Array.IArray as A
import Data.Maybe (listToMaybe)

data Day03

instance Day Day03 where
  type ParsedData Day03 = Data

  dayNumber :: Int
  dayNumber = 3
  parseInput :: String -> Data
  parseInput = parse
  part1 :: Data -> Integer
  part1 = countSquares
  part2 :: Data -> Integer
  part2 = countOffSquares

  testCases :: [TestCase]
  testCases = tests

-- ### Parsing ###

newtype Data = Data (Array (Int, Int) Tile)

data Tile = Full | Empty deriving (Eq)

charToTile :: Char -> Tile
charToTile '.' = Empty
charToTile '#' = Full
charToTile c = error $ "Unknown tile " ++ [c]

parse :: String -> Data
parse xs = Data . A.listArray ((0, 0), (width - 1, height - 1)) . concat $ grid
  where
    grid = map (map charToTile) . lines $ xs
    width =
      length
        . (\case Just x -> x; Nothing -> error "empty grid!")
        . listToMaybe
        $ grid
    height = length grid

-- ### Part 1 ###

countSquares :: Data -> Integer
countSquares d@(Data arr) =
  toInteger . length . filter id $
    [isSquare d s p | s <- [1 .. maxSize], p <- A.indices arr]
  where
    maxSize = (+ 1) . uncurry max . snd . A.bounds $ arr

isSquare :: Data -> Int -> (Int, Int) -> Bool
isSquare (Data arr) size (x, y) = hasTopLeft && hasTopRight && hasBottomLeft && hasBottomRight
  where
    isPresent (a, b) = arr A.!? (a, b) == Just Full

    hasTopLeft = isPresent (x, y)
    hasTopRight = isPresent (x + size, y)
    hasBottomLeft = isPresent (x, y + size)
    hasBottomRight = isPresent (x + size, y + size)

-- ### Part 2 ###

countOffSquares :: Data -> Integer
countOffSquares d@(Data arr) =
  toInteger . length . filter id $
    [ isOffSquare d (sx, sy) p
    | p@(x, y) <- A.indices arr,
      arr A.! p == Full,
      sx <- [0 .. maxSize - x],
      sy <- [1 .. maxSize - y]
    ]
  where
    maxSize = (+ 1) . uncurry max . snd . A.bounds $ arr

isOffSquare :: Data -> (Int, Int) -> (Int, Int) -> Bool
isOffSquare (Data arr) (sx, sy) (x, y) = hasTopLeft && hasTopRight && hasBottomLeft && hasBottomRight
  where
    isPresent (a, b) = arr A.!? (a, b) == Just Full

    hasTopLeft = isPresent (x, y)
    hasTopRight = isPresent (x + sx, y + sy)
    hasBottomLeft = isPresent (x + sy, y - sx)
    hasBottomRight = isPresent (x + sx + sy, y - sx + sy)

-- ### Tests ###

tests :: [TestCase]
tests =
  [ testCaseP1
      """
      #...#
      .....
      .....
      .....
      #...#
      """
      1,
    testCaseP1
      """
      .#..#
      .....
      .....
      .#..#
      .....
      """
      1,
    testCaseP1
      """
      .....
      .....
      .##..
      .##..
      .....
      """
      1,
    testCaseP1
      """
      #.###
      .##.#
      ##.##
      .#.#.
      .##.#
      """
      1,
    testCaseP1
      """
      #..#
      .##.
      .##.
      #..#
      """
      2,
    testCaseP1
      """
      #...#
      .....
      ..#.#
      .....
      #.#.#
      """
      2,
    testCaseP1
      """
      #...#..
      .......
      ..#...#
      .......
      #...#..
      .......
      ..#...#
      """
      2,
    testCaseP1
      """
      .##..
      .##.#
      .....
      #.##.
      ..##.
      """
      2,
    testCaseP1
      """
      #.#.#
      .....
      #.#.#
      .....
      #.#.#
      """
      5,
    testCaseP1
      """
      #####
      #####
      #####
      #####
      #####
      """
      30,
    testCaseP2
      """
      #...#
      .....
      .....
      .....
      #...#
      """
      1,
    testCaseP2
      """
      .#...
      ....#
      .....
      #....
      ...#.
      """
      1,
    testCaseP2
      """
      ..#..
      .....
      #...#
      .....
      ..#..
      """
      1,
    testCaseP2
      """
      ....#..
      .......
      #......
      .......
      ......#
      .......
      ..#....
      """
      1,
    testCaseP2
      """
      #..#..#
      .......
      .......
      #..#..#
      .......
      .......
      #..#..#
      """
      6,
    testCaseP2
      """
      ..#....
      ....#..
      .#....#
      ...#...
      #....#.
      ..#....
      ....#..
      """
      6,
    testCaseP2
      """
      #.###
      .##.#
      ##.##
      .#.#.
      .##.#
      """
      5,
    testCaseP2
      """
      #######
      #######
      #######
      #######
      #######
      #######
      #######
      """
      196
  ]