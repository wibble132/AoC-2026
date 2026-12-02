module Day02 (Day02) where

import Base (Day (..))

data Day02

instance Day Day02 where
  type ParsedData Day02 = Data  

  dayNumber :: Int
  dayNumber = 2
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
