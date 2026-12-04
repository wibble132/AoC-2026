{-# LANGUAGE MultilineStrings #-}

module Day04 (Day04) where

import Base (Day (..), TestCase, testCaseP1, testCaseP2)
import Control.Monad (foldM)
import Data.Array (Array, Ix)
import Data.Array.CArray (CArray)
import qualified Data.Array.IArray as A
import Data.Array.Unboxed (UArray)
import Data.Complex (Complex, conjugate, mkPolar, realPart)
import Data.Foldable (find)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Debug.Trace (trace)
import Math.FFT (dft, idft)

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
  part2 (Data x) = toInteger . findMinLength3 . concat $ x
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

-- If `N` is a solution to a line
--  then for the `n`th colour of the input needs to match `n mod N`th in the solution

findMinLength :: [Maybe Colour] -> Int
findMinLength inputLine =
  fromMaybe (trace "Day04: Failed to find solution" $ length inputLine)
    . find (checkSolution inputLine)
    $ [1 .. length inputLine]

-- Notes:
--   `foldM` will early-out on the first Nothing
--   Initialise the inital test to the first `n` of the array, that is always valid
checkSolution :: [Maybe Colour] -> Int -> Bool
checkSolution inputLine n =
  isJust
    . foldM step (0, emptyArray)
    . drop n
    $ inputLine
  where
    step (cIdx, arr) Nothing = Just (cIdx + 1, arr)
    step (cIdx, arr) (Just c)
      | isNothing currentBound = Just (cIdx + 1, arr A.// [(arrIndex, Just c)])
      | currentBound == Just c = Just (cIdx + 1, arr)
      | otherwise = Nothing
      where
        arrIndex = cIdx `mod` n
        currentBound = arr A.! arrIndex

    emptyArray :: Array Int (Maybe Colour)
    emptyArray = A.listArray (0, n - 1) inputLine

-- ### Part 2 ###

type ColourValue = Complex Double

findMinLength2 :: [Maybe Colour] -> Int
findMinLength2 inputLine = x
  where
    n = length inputLine

    inputArray = (A.listArray @Array) (0, n - 1) inputLine

    a :: UArray (Colour, Int) Int
    -- a[c,i] is true iff `i`th colour is c
    a = A.genArray ((Red, 0), (Violet, n - 1)) (\(c, i) -> fromEnum $ inputArray A.! i == Just c)

    b :: UArray (Colour, Int) Int
    -- b[c,i] is true iff `i`th colour is a colour other than c
    b = A.genArray ((Red, 0), (Violet, n - 1)) (\(c, i) -> let bi = inputArray A.! i in fromEnum $ isJust bi && bi /= Just c)

    conflicts :: Array Int Int
    -- conflicts[d] = sum_{c,i}  a[c,i] b[c,i+d]
    -- we want a d with conflicts[d] = 0
    conflicts =
      A.genArray
        (1, n - 1)
        ( \d ->
            sum . map fromEnum $
              [ a A.! (c, i) * b A.! (c, i + d)
              | c <- [Red .. Violet],
                i <- [0 .. n - 1 - d]
              ]
        )

    x = fst . fromMaybe (-1, 0) . find ((== 0) . snd) . A.assocs $ conflicts

{-
so a period k fails when two known, different colours sit a multiple of k apart
call d bad if some pair b[i], b[i+d] are known to be different

specifically, for each c, let A[c][i] = (b[i] == c) and B[c][i] = ('?' != b[i] != c). Then the conflicts d apart are C[d] = sum over c sum over i A[c][i] * B[c][i + d], which is each a bunch of FFTs so we get all bad distances in O(FFT complexity)

then we just have to check none of k, 2k, ... is in the list of bad distances, which is n/1 + n/2 + ... = n H_n = O(n log n) checks

    -}

findMinLength3 :: [Maybe Colour] -> Int
findMinLength3 inputLine = fromMaybe (-1) . find goodNum $ [1 .. n]
  where
    n = length inputLine

    inputArray = (A.listArray @Array) (0, n - 1) inputLine

    a :: Array Colour (CArray Int (Complex Double))
    a =
      let getElem c i
            | i < n = fromIntegral . fromEnum $ inputArray A.! i == Just c
            | otherwise = 0
       in A.genArray (Red, Violet) (A.genArray (0, 2 * n - 1) . getElem)

    b :: Array Colour (CArray Int (Complex Double))
    b =
      let getElem c i
            | i < n =
                let bi = inputArray A.! i
                 in fromIntegral . fromEnum $ isJust bi && bi /= Just c
            | otherwise = 0
       in A.genArray (Red, Violet) (A.genArray (0, 2 * n - 1) . getElem)

    af = A.amap dft a
    bf = A.amap dft b

    corrs :: Array Colour (CArray Int (Complex Double))
    corrs =
      let getElem c i = conjugate (af A.! c A.! i) * (bf A.! c A.! i)
       in A.genArray (Red, Violet) (idft . A.genArray (0, 2 * n - 1) . getElem)

    isBad :: Array Int Bool
    isBad =
      let getElem i =
            sum [ abs (realPart (corrs A.! c A.! i)) | c <- [Red .. Violet] ] > 0.5
       in A.genArray (1, n - 1) getElem

    goodNum :: Int -> Bool
    goodNum i = all (\ix -> not (isBad A.! ix)) [i, 2 * i .. n - 1]

colourToValue :: Maybe Colour -> ColourValue
colourToValue Nothing = 0
colourToValue (Just Red) = mkPolar 1 (pi / 3)
colourToValue (Just Orange) = mkPolar 1 (pi * 2 / 3)
colourToValue (Just Yellow) = mkPolar 1 (pi * 3 / 3)
colourToValue (Just Green) = mkPolar 1 (pi * 4 / 3)
colourToValue (Just Blue) = mkPolar 1 (pi * 5 / 3)
colourToValue (Just Violet) = mkPolar 1 0.0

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