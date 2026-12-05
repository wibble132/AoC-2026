module Day05 (Day05) where

import Base (Day (..), TestCase, fromRight', simpleTest, testCase)
import Control.Applicative ((<|>))
import Data.Char (digitToInt)
import Data.Functor ((<&>))
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Text.Parsec (Parsec, char, digit, eof, newline, optional, runParser, sepBy, string)

data Day05

instance Day Day05 where
  type ParsedData Day05 = Data

  dayNumber :: Int
  dayNumber = 5
  parseInput :: String -> Data
  parseInput = fromRight' <$> runParser parse () "input"
  part1 :: Data -> Integer
  -- 1. too low due to not applying [0->7] on 0
  -- 2. correct
  part1 (Data bs) = toInteger . sum . IS.toList . applyButtons3Times $ bs
  part2 :: Data -> Integer
  part2 (Data bs) = toInteger . sum . IS.toList . applyButtonsAll $ bs
  testCases :: [TestCase]
  testCases = tests

-- ### Parsing ###

newtype Data = Data [Button] deriving (Show)

data Button
  = Append Char
  | Multiply Char
  | Divide Char
  | Convert Char Char
  | Octal
  | Backspace
  deriving (Show)

parse :: Parsec String () Data
parse = do
  d <- Data <$> parseButton `sepBy` char ' '
  _ <- optional newline
  _ <- eof
  return d

parseButton :: Parsec String () Button
parseButton = do
  _ <- char '['

  button <-
    (string "oct" >> pure Octal)
      <|> (string "bksp" >> pure Backspace)
      <|> (char '*' >> digit <&> Multiply)
      <|> (char '/' >> digit <&> Divide)
      <|> do
        d <- digit
        ((string "->" >> digit) <&> Convert d)
          <|> pure (Append d)

  _ <- char ']'
  return button

-- ### Part 1 ###

applyButton :: Button -> Int -> Int
applyButton (Append d) = (+ digitToInt d) . (* 10)
applyButton (Multiply d) = (* digitToInt d)
applyButton (Divide d) = (`div` digitToInt d)
applyButton (Convert d d') = convertDigit (digitToInt d) (digitToInt d')
applyButton Octal = convertOctal
applyButton Backspace = (`div` 10)

convertDigit :: Int -> Int -> (Int -> Int)
convertDigit 0 d' 0 = d'
convertDigit d d' n = (digitDiff * digitMask n) + n
  where
    digitDiff :: Int
    digitDiff = d' - d

    -- Given e.g. d=2 and  25332252, returns 10001101
    digitMask :: (Int -> Int)
    digitMask = go 1
      where
        go _ 0 = 0
        go mult n'
          | (n' `mod` 10) == d = mult + rest
          | otherwise = rest
          where
            rest = go (mult * 10) (n' `div` 10)

convertOctal :: Int -> Int
convertOctal 0 = 0
convertOctal n = m + 10 * convertOctal d
  where
    (d, m) = n `divMod` 8

applyButtons :: [Button] -> IntSet -> IntSet
applyButtons bs s = IS.unions $ map (\b -> IS.map (applyButton b) s) bs

applyButtons3Times :: [Button] -> IntSet
applyButtons3Times bs = a3
  where
    ap = applyButtons bs
    a1 = ap $ IS.singleton 0
    a2 = ap a1 `IS.union` a1
    a3 = ap a2 `IS.union` a2

-- ### Part 2 ###

applyButtonClamped :: Button -> Int -> Int
applyButtonClamped b n = case applyButton b n of
  n' | n' < 10000 -> n'
  _ -> n

applyButtonsClamped :: [Button] -> IntSet -> IntSet
applyButtonsClamped bs s =
  IS.unions $
    map
      (\b -> IS.map (applyButtonClamped b) s)
      bs

applyButtonsAll :: [Button] -> IntSet
applyButtonsAll bs = doStep IS.empty (IS.singleton 0)
  where
    doStep s sNew
      | sNew `IS.isSubsetOf` s = s
      | otherwise = doStep (s `IS.union` sNew) sNext
      where
        sNext = applyButtonsClamped bs sNew

-- ### Tests ###

tests :: [TestCase]
tests =
  [ testCase
      "[9] [*9] [/2] [1->9] [oct] [bksp]"
      4268
      35332647,
    simpleTest (convertDigit 2 7 25332252) 75337757,
    simpleTest (convertDigit 7 2 75337757) 25332252,
    simpleTest (convertDigit 1 2 0) 0,
    simpleTest (convertDigit 1 2 999) 999,
    simpleTest (convertDigit 0 1 0) 1
  ]
