module Day05 (Day05) where

import Base (Day (..))

data Day05

instance Day Day05 where
  type ParsedData Day05 = Data  

  dayNumber :: Int
  dayNumber = 5
  parseInput :: String -> Data
  parseInput = const $ Data []
  part1 :: Data -> Integer
  part1 = const 0
  part2 :: Data -> Integer
  part2 = const 0

-- ### Parsing ###

newtype Data = Data [Integer]

-- ### Part 1 ###

-- ### Part 2 ###
