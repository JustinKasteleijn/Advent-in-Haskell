{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Y2015.Day1 (solution, tests) where

import           AOC.Types
import           Data.List  (elemIndex, foldl')
import           Data.Maybe (fromJust)
import           Test.Test  (assertEqual)

calcFloor :: String -> Int
calcFloor = foldl' changeFloor 0

changeFloor :: Int -> Char -> Int
changeFloor current = \case
  '(' -> current + 1
  ')' -> current - 1
  _   -> error "unreachable"

entersBasement :: String -> Int
entersBasement = fromJust .
  elemIndex (-1) .
  scanl changeFloor 0

solution :: Solution
solution = Solution
    { part1 = pure . show . calcFloor
    , part2 = pure . show . entersBasement
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "0" =<< solution.part1 "(())"
        assertEqual "Example 2" "0" =<< solution.part1 "()()"
        assertEqual "Example 3" "3" =<< solution.part1 "((("
        assertEqual "Example 4" "3" =<< solution.part1 "(()(()("
        assertEqual "Example 5" "-1" =<< solution.part1 "())"
        assertEqual "Example 6" "-1" =<< solution.part1 "))("
        assertEqual "Example 7" "-3" =<< solution.part1 ")))"
        assertEqual "Example 8" "-3" =<< solution.part1 ")())())"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "1" =<< solution.part2 ")"
        assertEqual "Example 2" "5" =<< solution.part2 "()())"
    }
