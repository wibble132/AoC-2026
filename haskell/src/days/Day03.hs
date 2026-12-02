module Day03 (Day03) where

import Base (Day (..))

data Day03

instance Day Day03 where
  type ParsedData Day03 = Data  

  dayNumber :: Int
  dayNumber = 3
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
