module Day12 (Day12) where

import Base (Day (..))

data Day12

instance Day Day12 where
  type ParsedData Day12 = Data  

  dayNumber :: Int
  dayNumber = 12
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
