module Day09 (Day09) where

import Base (Day (..), TestCase)

data Day09

instance Day Day09 where
  type ParsedData Day09 = Data  

  dayNumber :: Int
  dayNumber = 9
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