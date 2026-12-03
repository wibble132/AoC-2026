module Day08 (Day08) where

import Base (Day (..), TestCase)

data Day08

instance Day Day08 where
  type ParsedData Day08 = Data  

  dayNumber :: Int
  dayNumber = 8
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