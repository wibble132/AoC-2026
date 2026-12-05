{-# LANGUAGE BangPatterns #-}

module Day05 (Day05) where

import Base (Day (..), TestCase, fromRight', simpleTest, testCase)
import Control.Applicative ((<|>))
import Data.Char (digitToInt)
import Data.Functor ((<&>))
import Data.Set (Set)
import qualified Data.Set as S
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
  part1 (Data bs) = sum . applyButtons3Times $ bs
  part2 :: Data -> Integer
  part2 (Data bs) = sum . applyButtonsAll $ bs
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

digitToInteger :: Char -> Integer
digitToInteger = toInteger . digitToInt

applyButton :: Button -> Integer -> Integer
applyButton (Append d) = (+ digitToInteger d) . (* 10)
applyButton (Multiply d) = (* digitToInteger d)
applyButton (Divide d) = (`div` digitToInteger d)
applyButton (Convert d d') = convertDigit (digitToInteger d) (digitToInteger d')
applyButton Octal = convertOctal
applyButton Backspace = (`div` 10)

convertDigit :: Integer -> Integer -> (Integer -> Integer)
convertDigit 0 d' 0 = d'
convertDigit d d' n = (digitDiff * digitMask n) + n
  where
    digitDiff :: Integer
    digitDiff = d' - d

    -- Given e.g. d=2 and  25332252, returns 10001101
    digitMask :: (Integer -> Integer)
    digitMask = go 1
      where
        go _ 0 = 0
        go mult n'
          | (n' `mod` 10) == d = mult + rest
          | otherwise = rest
          where
            rest = go (mult * 10) (n' `div` 10)

convertOctal :: Integer -> Integer
convertOctal 0 = 0
convertOctal n = m + 10 * convertOctal d
  where
    (d, m) = n `divMod` 8

applyButtons :: [Button] -> Set Integer -> Set Integer
applyButtons bs s = S.fromList . concatMap (\b -> map (applyButton b) (S.elems s)) $ bs

applyButtons3Times :: [Button] -> Set Integer
applyButtons3Times bs = a3
  where
    ap = applyButtons bs
    a1 = ap $ S.singleton 0
    a2 = ap a1 `S.union` a1
    a3 = ap a2 `S.union` a2

-- ### Part 2 ###

applyButtonClamped :: Button -> Integer -> Integer
applyButtonClamped b n = case applyButton b n of
  n' | n' < 10000 -> n'
  _ -> n

applyButtonsClamped :: [Button] -> Set Integer -> Set Integer
applyButtonsClamped bs s =
  S.fromList
    . concatMap
      ( \b ->
          map (applyButtonClamped b) (S.elems s)
      )
    $ bs

applyButtonsAll :: [Button] -> Set Integer
applyButtonsAll bs = doStep $ S.singleton 0
  where
    doStep s
      | ls == S.size s' = s'
      | otherwise = doStep s'
      where
        !ls = S.size s
        s' = applyButtonsClamped bs s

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
