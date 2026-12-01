{-# LANGUAGE InstanceSigs #-}

module Day01 (Day01) where

import Base (Day (..))
import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (sortOn)

data Day01

instance Day Day01 where
  type ParsedData Day01 = Data

  dayNumber :: Int
  dayNumber = 1
  parseInput :: String -> Data
  parseInput = parse
  part1 :: Data -> Integer
  part1 (Data xs) = product . map fst . take 3 . sortedCounts . getCounts $ xs
  part2 :: Data -> Integer
  part2 (Data xs) = product . map fst . take 3 . sortedCountsRev . getCounts $ xs

-- ### Parsing ###

newtype Data = Data [Integer]

parse :: String -> Data
parse = Data . map read . lines

-- ### Part 1 ###

getCounts :: Ord a => [a] -> Map a Integer
getCounts = Map.fromListWith (+) . map (,1)

sortedCounts :: Map a Integer -> [(a, Integer)]
sortedCounts = sortOn (negate . snd) . Map.toList

-- ### Part 2 ###

sortedCountsRev :: Map a Integer -> [(a, Integer)]
sortedCountsRev = sortOn snd . Map.toList