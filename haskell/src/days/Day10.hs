module Day10 (Day10) where

import Base (Day (..), TestCase)

data Day10

instance Day Day10 where
  type ParsedData Day10 = Data  

  dayNumber :: Int
  dayNumber = 10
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