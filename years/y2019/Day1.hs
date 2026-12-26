{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day1 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import           ParserJourney.Combinators (int, lines1)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

parse :: Parser String ParseError [Int]
parse = lines1 int

calculateFuel :: Int -> Int
calculateFuel x = x `div` 3 - 2

calculateTotalFuel :: [Int] -> Int
calculateTotalFuel = sum
  . map calculateFuel

calculateFuelRec :: Int -> [Int]
calculateFuelRec = takeWhile (> 0)
    . tail
    . iterate calculateFuel

calculateTotalFuelRec :: [Int] -> Int
calculateTotalFuelRec = sum
  . concatMap calculateFuelRec

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . calculateTotalFuel
        . runIdentity
        . parseOrError parse
    , part2 = pure
        . show
        . calculateTotalFuelRec
        . runIdentity
        . parseOrError parse
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "2" =<< solution.part1 "12"
        assertEqual "Example 2" "2" =<< solution.part1 "14"
        assertEqual "Example 3" "654" =<< solution.part1 "1969"
        assertEqual "Example 4" "33583" =<< solution.part1 "100756"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "2" =<< solution.part2 "12"
        assertEqual "Example 2" "966" =<< solution.part2 "1969"
        assertEqual "Example 3" "50346" =<< solution.part2 "100756"
    }
