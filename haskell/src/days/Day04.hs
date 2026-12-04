{-# LANGUAGE MultilineStrings #-}

module Day04 (Day04) where

import Base (Day (..), TestCase, testCaseP1, testCaseP2)
import Data.Array (Array)
import qualified Data.Array as A
import Data.Foldable (find)
import Data.Maybe (fromMaybe, isJust, isNothing)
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

data Colour = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq)

charToColour :: Char -> Maybe Colour
charToColour 'r' = Just Red
charToColour 'o' = Just Orange
charToColour 'y' = Just Yellow
charToColour 'g' = Just Green
charToColour 'b' = Just Blue
charToColour 'v' = Just Violet
charToColour _ = Nothing

-- ### Part 1 ###

-- If `N` is a solution to a line
--  then for the `n`th colour of the input needs to match `n mod N`th in the solution

findMinLength :: [Maybe Colour] -> Int
findMinLength inputLine =
  fromMaybe (trace "Day04: Failed to find solution" $ length inputLine)
    . find (checkSolution inputLine)
    $ [1 .. length inputLine]

checkSolution :: [Maybe Colour] -> Int -> Bool
checkSolution inputLine n =
  isJust
    . snd
    . foldl' (\(cIdx, arr) c -> (cIdx + 1, ensureChar cIdx c arr)) (0, Just emptyArray)
    $ inputLine
  where
    emptyArray = A.listArray (0, n - 1) (repeat Nothing)

    ensureChar :: Int -> Maybe Colour -> Maybe (Array Int (Maybe Colour)) -> Maybe (Array Int (Maybe Colour))
    ensureChar _ Nothing x = x
    ensureChar _ _ Nothing = Nothing
    ensureChar cIdx (Just c) (Just arr)
      -- No bound in this position, set it to this colour
      | isNothing currentBound = Just $ arr A.// [(arrIndex, Just c)]
      | currentBound == Just c = Just arr
      | otherwise = Nothing
      where
        arrIndex = cIdx `mod` n
        currentBound = arr A.! arrIndex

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
      16
  ]