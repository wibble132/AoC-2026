{-# LANGUAGE MultilineStrings #-}

module Day01 (Day01) where

import Base (Day (..), TestCase, testCase)
import Data.List (sortOn)
import Data.Map (Map)
import qualified Data.Map as Map

data Day01

instance Day Day01 where
  type ParsedData Day01 = Data

  dayNumber :: Int
  dayNumber = 1
  parseInput :: String -> Data
  parseInput = parse
  part1 :: Data -> Integer
  part1 (Data xs) = product . map fst . take 3 . sortedCounts . getCounts $ xs
  part2 :: Data -> Integer
  part2 (Data xs) = product . map fst . take 3 . sortedCountsRev . getCounts $ xs
  testCases :: [TestCase]
  testCases = tests

-- ### Parsing ###

newtype Data = Data [Integer]

parse :: String -> Data
parse = Data . map read . lines

-- ### Part 1 ###

type Count = Integer

getCounts :: (Ord a) => [a] -> Map a Count
getCounts = Map.fromListWith (+) . map (,1)

sortedCounts :: Map a Count -> [(a, Count)]
sortedCounts = sortOn (negate . snd) . Map.toList

-- ### Part 2 ###

sortedCountsRev :: Map a Count -> [(a, Count)]
sortedCountsRev = sortOn snd . Map.toList

-- ### Tests ###

tests :: [TestCase]
tests =
  [ testCase
      """
      57
      57
      55
      57
      76
      78
      57
      45
      43
      78
      43
      76
      43
      78
      57
      45
      57
      76
      43
      43
      76
      """
      186276
      193050
  ]