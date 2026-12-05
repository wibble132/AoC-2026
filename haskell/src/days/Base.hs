module Base
  ( Day (..),
    TestCase (..),
    testCase,
    testCaseP1,
    testCaseP2,
    simpleTest,
    readInputFile,
    fromRight',
    number,
  )
where

import Data.Char (digitToInt)
import Text.Parsec (Parsec, digit, many)

data TestCase
  = TestCase
      { input :: String,
        part1Result :: Maybe Integer,
        part2Result :: Maybe Integer
      }
  | SimpleTest
      { result :: Integer,
        expected :: Integer
      }

testCase :: String -> Integer -> Integer -> TestCase
testCase i p1 p2 =
  TestCase
    { input = i,
      part1Result = Just p1,
      part2Result = Just p2
    }

testCaseP1 :: String -> Integer -> TestCase
testCaseP1 i p1 = TestCase {input = i, part1Result = Just p1, part2Result = Nothing}

testCaseP2 :: String -> Integer -> TestCase
testCaseP2 i p2 = TestCase {input = i, part1Result = Nothing, part2Result = Just p2}

simpleTest :: Integral t => t -> t -> TestCase
simpleTest r e =
  SimpleTest
    { result = toInteger r,
      expected = toInteger e
    }

class Day a where
  type ParsedData a

  dayNumber :: Int
  parseInput :: String -> ParsedData a
  part1 :: ParsedData a -> Integer
  part2 :: ParsedData a -> Integer

  testCases :: [TestCase]
  testCases = []

readInputFile :: forall a. (Day a) => IO String
readInputFile = readFile fileName
  where
    n = dayNumber @a
    nStr = show n

    pad :: String -> String
    pad [c] = ['0', c]
    pad cs = cs

    fileName :: FilePath
    fileName = "../inputs/day" ++ pad nStr ++ ".txt"

fromRight' :: (Show a) => Either a b -> b
fromRight' (Right x) = x
fromRight' (Left x) = error $ "Failed on fromRight' with " ++ show x

number :: Parsec String () Int
number = foldl' (\acc c -> acc * 10 + digitToInt c) 0 <$> many digit