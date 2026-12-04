{-# LANGUAGE MultilineStrings #-}

module Day04 (Day04) where

import Base (Day (..), TestCase, testCaseP1, testCaseP2)
import Control.Monad (foldM_)
import Data.Array (Array, Ix)
import qualified Data.Array.IArray as A
import Data.Foldable (find)
import Data.Maybe (fromMaybe, isJust)
import Debug.Trace (trace)

data Day04

instance Day Day04 where
  type ParsedData Day04 = Data

  dayNumber :: Int
  dayNumber = 4
  parseInput :: String -> Data
  parseInput = Data . map (map charToColour) . lines
  part1 :: Data -> Integer
  part1 (Data x) = sum . map (toInteger . findMinLength) $ x
  part2 :: Data -> Integer
  part2 (Data x) = toInteger . findMinLength . concat $ x
  testCases :: [TestCase]
  testCases = tests

-- ### Parsing ###

newtype Data = Data [[Maybe Colour]]

data Colour = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq, Enum, Ord, Ix, Show)

charToColour :: Char -> Maybe Colour
charToColour 'r' = Just Red
charToColour 'o' = Just Orange
charToColour 'y' = Just Yellow
charToColour 'g' = Just Green
charToColour 'b' = Just Blue
charToColour 'v' = Just Violet
charToColour _ = Nothing

-- ### Part 1 ###

findMinLength :: [Maybe Colour] -> Int
findMinLength inputLine =
  fromMaybe (trace "Day04: Failed to find solution" len)
    . find (checkSolution inputArray)
    $ [1 .. len]
  where
    len = length inputLine
    inputArray = A.listArray (0, len - 1) inputLine

checkSolution :: Array Int (Maybe Colour) -> Int -> Bool
checkSolution inputLine n = all isSames mustBeSames
  where
    inputLength :: Int
    inputLength = snd . A.bounds $ inputLine

    mustBeSames :: [[Int]]
    mustBeSames = map (\i -> [i, i + n .. inputLength]) [0 .. n - 1]

    isSames :: [Int] -> Bool
    isSames = isJust . foldM_ isSamesStep Nothing

    isSamesStep :: Maybe Colour -> Int -> Maybe (Maybe Colour)
    isSamesStep Nothing i = Just $ inputLine A.! i
    isSamesStep (Just c) i = case inputLine A.! i of
      Just c' | c == c' -> Just (Just c)
      Nothing -> Just (Just c)
      _ -> Nothing

-- ### Part 2 ###

-- ### Tests ###

tests :: [TestCase]
tests =
  [ testCaseP1
      """
      rgbrgbrgbr
      ?rv
      o??v???y
      ??bg?v??
      ??b?????
      ???
      """
      16,
    testCaseP1 "rgbrgbrgbr" 3,
    testCaseP1 "?rv" 2,
    testCaseP1 "o??v???y" 5,
    testCaseP1 "??bg?v??" 4,
    testCaseP1 "??b?????" 1,
    testCaseP1 "???" 1,
    -- Part2 example, in both forms
    testCaseP1 "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" 16,
    testCaseP2
      """
      rro??
      ?g
      ?g???
      ??r?????
      ??g?
      ??
      yy?v?o
      ???v
      b?g??
      ?y??v?or
      ????r?o
      ??
      ?????
      ?r??v?r
      """
      16,
    testCaseP1 "ro???????r" 3,
    testCaseP2 "ro???????r" 3
  ]