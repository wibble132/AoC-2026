{-# LANGUAGE InstanceSigs #-}

module Day01 (Day01) where

import Base (Day (..))

data Day01

instance Day Day01 where
  type ParsedData Day01 = Data

  dayNumber :: Int
  dayNumber = 1
  parseInput :: String -> Data
  parseInput = const (Data [])
  part1 :: Data -> Integer
  part1 = const 0
  part2 :: Data -> Integer
  part2 = const 0

-- ### Parsing ###

newtype Data = Data [Int]

-- ### Part 1 ###

-- ### Part 2 ###
