
{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day7 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import qualified Data.IntMap.Strict        as IMap
import           Data.List                 (foldl', permutations)
import           ParserJourney.Combinators (char, choice, int, sepBy1)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

type Memory = IMap.IntMap Int

load :: [Int] -> Memory
load = IMap.fromList . zip [0 ..]

signedInt :: Parser String ParseError Int
signedInt = choice [negate <$ char '-' <*> int, int]

parseProgram :: String -> Memory
parseProgram = load . runIdentity . parseOrError (signedInt `sepBy1` char ',')

run :: [Int] -> Memory -> (Memory, [Int])
run = go 0
  where
    go :: Int -> [Int] -> Memory -> (Memory, [Int])
    go ip inputs mem =
      case instruction `mod` 100 of
        1 -> binary (+)
        2 -> binary (*)
        3 -> case inputs of
               (v : rest) -> go (ip + 2) rest (write 1 v)
               []         -> error "ran out of input"
        4 -> let (final, outputs) = go (ip + 2) inputs mem
              in (final, param 1 : outputs)
        5 -> jumpIf (/= 0)
        6 -> jumpIf (== 0)
        7 -> compareWith (<)
        8 -> compareWith (==)
        99 -> (mem, [])
        op -> error ("invalid opcode: " ++ show op)
      where
        instruction = mem IMap.! ip
        raw n = mem IMap.! (ip + n)

        param n =
          case instruction `div` (10 ^ (n + 1)) `mod` 10 of
            0 -> mem IMap.! raw n
            1 -> raw n
            m -> error ("invalid mode: " ++ show m)

        write n v = IMap.insert (raw n) v mem

        binary f = go (ip + 4) inputs (write 3 (f (param 1) (param 2)))

        compareWith p = binary (\a b -> if p a b then 1 else 0)

        jumpIf p
          | p (param 1) = go (param 2) inputs mem
          | otherwise   = go (ip + 3) inputs mem

amplify :: Memory -> Int -> Int -> Int
amplify program signal phase =
  case snd (run [phase, signal] program) of
    (out : _) -> out
    []        -> error "amplifier gave no output"

thrusterSignal :: Memory -> [Int] -> Int
thrusterSignal program = foldl' (amplify program) 0

feedbackSignal :: Memory -> [Int] -> Int
feedbackSignal program phases = last outputsE
  where
    outputsE = foldl amp (0 : outputsE) phases
    amp signals phase = snd (run (phase : signals) program)

maxSignal :: (Memory -> [Int] -> Int) -> [Int] -> Memory -> Int
maxSignal signal phases program =
  maximum (map (signal program) (permutations phases))

solution :: Solution
solution = Solution
    { part1 = pure . show . maxSignal thrusterSignal [0 .. 4] . parseProgram
    , part2 = pure . show . maxSignal feedbackSignal [5 .. 9] . parseProgram
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "43210" =<< solution.part1 "3,15,3,16,1002,16,10,16,1,16,15,15,4,15,99,0,0"
        assertEqual "Example 2" "54321" =<< solution.part1 "3,23,3,24,1002,24,10,24,1002,23,-1,23,101,5,23,23,1,24,23,23,4,23,99,0,0"
        assertEqual "Example 3" "65210" =<< solution.part1 "3,31,3,32,1002,32,10,32,1001,31,-2,31,1007,31,0,33,1002,33,7,33,1,33,31,31,1,32,31,31,4,31,99,0,0,0"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "139629729" =<< solution.part2 "3,26,1001,26,-4,26,3,27,1002,27,2,27,1,27,26,27,4,27,1001,28,-1,28,1005,28,6,99,0,0,5"
        assertEqual "Example 2" "18216" =<< solution.part2 "3,52,1001,52,-5,52,3,53,1,52,56,54,1007,54,5,55,1005,55,26,1001,54,-5,54,1105,1,12,1,53,54,53,1008,54,0,55,1001,55,1,55,2,53,55,53,4,53,1001,56,-1,56,1005,56,6,99,0,0,0,0,10"
    }
