{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day4 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import           Data.List                 (group)
import           Lib.Combinatorics         (windows2)
import           ParserJourney.Combinators (char, int)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

parseRange :: Parser String ParseError (Int, Int)
parseRange = (,)
  <$> int
  <*  char '-'
  <*> int

validPasswords :: (Int -> Bool) -> (Int, Int) -> Int
validPasswords comp (start, end) = length $ filter isValid [start..end]
  where
    isValid n =
      let s = show n
        in any (comp . length) (group s)
           && all (uncurry (<=)) (windows2 s)


solution :: Solution
solution = Solution
    { part1 = pure
       . show
       . validPasswords (>= 2)
       . runIdentity
       . parseOrError parseRange
    , part2 = pure
       . show
       . validPasswords (== 2)
       . runIdentity
       . parseOrError parseRange
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "1" =<< solution.part1 "111111-111111"
        assertEqual "Example 2" "0" =<< solution.part1 "223450-223450"
        assertEqual "Example 3" "0" =<< solution.part1 "123789-123789"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "1" =<< solution.part2 "112233-112233"
        assertEqual "Example 2" "0" =<< solution.part2 "123444-123444"
        assertEqual "Example 3" "1" =<< solution.part2 "111122-111122"
    }
