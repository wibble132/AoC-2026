module Main where

import Base (Day (..), TestCase ())
import qualified Base as TC
import Control.Monad (foldM_)
import Data.Maybe (listToMaybe)
import Day01 (Day01)
import Day02 (Day02)
import Day03 (Day03)
import Day04 (Day04)
import Day05 (Day05)
import Day06 (Day06)
import Day07 (Day07)
import Day08 (Day08)
import Day09 (Day09)
import Day10 (Day10)
import Day11 (Day11)
import Day12 (Day12)
import System.Environment (getArgs)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  let selectedDay :: Maybe Int = readMaybe =<< listToMaybe args

  maybe allDays testDayN selectedDay

allDays :: IO ()
allDays = mapM_ testDayN [1 .. 12]

testDayN :: Int -> IO ()
testDayN 1 = testDay @Day01
testDayN 2 = testDay @Day02
testDayN 3 = testDay @Day03
testDayN 4 = testDay @Day04
testDayN 5 = testDay @Day05
testDayN 6 = testDay @Day06
testDayN 7 = testDay @Day07
testDayN 8 = testDay @Day08
testDayN 9 = testDay @Day09
testDayN 10 = testDay @Day10
testDayN 11 = testDay @Day11
testDayN 12 = testDay @Day12
testDayN n = error $ "Unknown day: " ++ show n

testDay :: forall a. (Day a) => IO ()
testDay = do
  putStrLn $ "Testing day " ++ show (dayNumber @a)
  foldM_ (\n tc -> do runTestCase @a tc n; return (n + 1)) 0 (testCases @a)
  putStrLn ""

runTestCase :: forall a. (Day a) => TestCase -> Integer -> IO ()
runTestCase tc@(TC.TestCase {}) n = do
  putStrLn $ "Running case " ++ show n
  let input = TC.input tc
  let parsed = (parseInput @a) input

  case TC.part1Result tc of
    Nothing -> return ()
    Just expected -> do
      let res = part1 @a parsed
      case res == expected of
        True -> putStrLn $ "Correct part 1: " ++ show res
        False -> putStrLn $ "ERROR: wrong part 1. Expected " ++ show expected ++ " but got " ++ show res ++ "."

  case TC.part2Result tc of
    Nothing -> return ()
    Just expected -> do
      let res = part2 @a parsed
      case res == expected of
        True -> putStrLn $ "Correct part 2: " ++ show res
        False -> putStrLn $ "ERROR: wrong part 2. Expected " ++ show expected ++ " but got " ++ show res ++ "."

  putStrLn ""
runTestCase tc@(TC.SimpleTest {}) n = do
  putStrLn $ "Running case " ++ show n

  let res = TC.result tc
  let expt = TC.expected tc
  case res == expt of
    True -> putStrLn $ "Correct simple test: " ++ show res ++ "."
    False -> putStrLn $ "Error simple test. Expected " ++ show expt ++ " but got " ++ show res ++ "."

  putStrLn ""
