{-# LANGUAGE MultilineStrings #-}

module Day02 (Day02) where

import Base (Day (..), TestCase, testCaseP1, testCaseP2)
import Data.List (sortOn)

data Day02

instance Day Day02 where
  type ParsedData Day02 = Data

  dayNumber :: Int
  dayNumber = 2
  parseInput :: String -> Data
  parseInput = parseData
  part1 :: Data -> Integer
  part1 (Data xs) = toInteger $ totalColourDistance xs
  part2 :: Data -> Integer
  part2 (Data xs) = toInteger . totalColourDistance . sortOn maxSortOrder $ xs
  testCases :: [TestCase]
  testCases = tests

-- ### Parsing ###

newtype Data = Data [Colour]

data Colour = Red | Orange | Yellow | Green | Blue | Violet

charToColour :: Char -> Colour
charToColour 'r' = Red
charToColour 'o' = Orange
charToColour 'y' = Yellow
charToColour 'g' = Green
charToColour 'b' = Blue
charToColour 'v' = Violet
charToColour c = error $ "Invalid colour " ++ [c]

parseData :: String -> Data
parseData = Data . map charToColour

-- ### Part 1 ###

colourToOffset :: Colour -> Int
colourToOffset Red = 0
colourToOffset Orange = 1
colourToOffset Yellow = 2
colourToOffset Green = 3
colourToOffset Blue = 4
colourToOffset Violet = 5

colourCount :: Int
colourCount = 6

colourDistance :: Colour -> Colour -> Int
colourDistance x y
  | o1 < o2 = o2 - o1
  | otherwise = o2 - o1 + colourCount
  where
    o1 = colourToOffset x
    o2 = colourToOffset y

totalColourDistance :: [Colour] -> Int
totalColourDistance =
  snd
    . foldl'
      (\(lst, acc) next -> (next, acc + colourDistance lst next))
      (Red, 0)

-- ### Part 2 ###

-- want r first, then the others in reverse order
-- want r -> 0, v -> 1, b -> 2, ..., o -> 5

maxSortOrder :: Colour -> Int
maxSortOrder = (6 -) . (`mod` 6) . (+ 5) . colourToOffset

-- ### Tests ###

tests :: [TestCase]
tests =
  [
    testCaseP1 "obbvb" 16,
    testCaseP1 "roygbv" 11,
    testCaseP1 "vbgyor" 30,
    testCaseP1 "vvvvvv" 35,

    testCaseP2 "rybryb" 32,
    testCaseP2 "vrvbvg" 33,
    testCaseP2 "groovyyoyo" 55,
    testCaseP2 "roygbvroygbvroygbv" 103
  ]