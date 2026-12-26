{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day2 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import qualified Data.IntMap.Strict        as IMap
import           Data.List                 (find)
import           ParserJourney.Combinators (char, int, sepBy1)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

parse :: Parser String ParseError [Int]
parse = int `sepBy1` char ','

type Memory = IMap.IntMap Int

load :: [Int] -> Memory
load = IMap.fromList . zip [0..]

run :: Memory -> Memory
run = go 0
  where
    go :: Int -> Memory -> Memory
    go i mem = case mem IMap.! i of
                   1  -> go (i + 4) (runBinaryOperation (+) i mem)
                   2  -> go (i + 4) (runBinaryOperation (*) i mem)
                   99 -> mem
                   op -> error $ "invalid opcode: " ++ show op

runBinaryOperation :: (Int -> Int -> Int) -> Int -> Memory -> Memory
runBinaryOperation f i mem =
  let res = f (mem IMap.! arg 1) (mem IMap.! arg 2)
    in IMap.insert (arg 3) res mem
  where
    arg n = mem IMap.! (n + i)

patch :: Int -> Int -> Memory -> Memory
patch noun verb = IMap.insert 1 noun . IMap.insert 2 verb

findInputs :: Int -> Memory -> Maybe (Int, Int)
findInputs target mem =
  find (\(n, v) -> run (patch n v mem) IMap.! 0 == target)
       [ (n, v) | n <- [0 .. 99], v <- [0 .. 99] ]

answer :: (Int, Int) -> Int
answer (noun, verb) = 100 * noun + verb

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . (IMap.! 0)
        . run
        . IMap.insert 1 12
        . IMap.insert 2 2
        . load
        . runIdentity
        . parseOrError parse
    , part2 = pure
        . maybe "no solution" (show . answer)
        . findInputs 19690720
        . load
        . runIdentity
        . parseOrError parse
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "3500" =<< solveT "1,9,10,3,2,3,11,0,99,30,40,50"
        assertEqual "Example 2" "2" =<< solveT "1,0,0,0,99"
        assertEqual "Example 3" "30" =<< solveT "1,1,1,4,99,5,6,0,99"
    , testPart2 = do
        putStrLn "Part 2: no examples provided by Advent of Code"
    }
  where
    solveT :: String -> IO String
    solveT = pure . show . (IMap.! 0) . run . load . runIdentity . parseOrError parse
