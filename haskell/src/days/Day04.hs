module Day04 (Day04) where

import Base (Day (..), TestCase)

data Day04

instance Day Day04 where
  type ParsedData Day04 = Data  

  dayNumber :: Int
  dayNumber = 4
  parseInput :: String -> Data
  parseInput = const $ Data []
  part1 :: Data -> Integer
  part1 = const 0
  part2 :: Data -> Integer
  part2 = const 0
  testCases :: [TestCase]
  testCases = tests


-- ### Parsing ###

newtype Data = Data [Integer]

-- ### Part 1 ###

-- ### Part 2 ###

-- ### Tests ###

tests :: [TestCase]

tests =
  []