module Day06 (Day06) where

import Base (Day (..), TestCase)

data Day06

instance Day Day06 where
  type ParsedData Day06 = Data  

  dayNumber :: Int
  dayNumber = 6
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