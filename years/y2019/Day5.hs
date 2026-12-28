module Y2019.Day5 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import qualified Data.IntMap.Strict        as IMap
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

run' :: [Int] -> Memory -> (Memory, [Int])
run' = go 0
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

diagnosticCode :: [Int] -> String
diagnosticCode outputs =
  case reverse outputs of
    (code : checks)
      | all (== 0) checks -> show code
      | otherwise         -> "failed tests: " ++ show outputs
    [] -> "no output"

solution :: Solution
solution = Solution
    { part1 = pure . diagnosticCode . snd . run [1] . parseProgram
    , part2 = pure . diagnosticCode . snd . run' [5] . parseProgram
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Echoes input" [7] (snd (run [7] (parseProgram "3,0,4,0,99")))
        assertEqual "Parameter modes" 99 (valueAt4 "1002,4,3,4,33")
        assertEqual "Negative numbers" 99 (valueAt4 "1101,100,-1,4,0")
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Equals 8" [1] (outputsFor 8 "3,9,8,9,10,9,4,9,99,-1,8")
        assertEqual "Not equal to 8" [0] (outputsFor 7 "3,9,8,9,10,9,4,9,99,-1,8")
        assertEqual "Less than 8" [1] (outputsFor 7 "3,3,1107,-1,8,3,4,3,99")
        assertEqual "Jump on zero" [0] (outputsFor 0 "3,3,1105,-1,9,1101,0,0,12,4,12,99,1")
        assertEqual "Jump on non-zero" [1] (outputsFor 2 "3,3,1105,-1,9,1101,0,0,12,4,12,99,1")
    }
  where
    outputsFor input = snd . run [input] . parseProgram
    valueAt4 program = fst (run [] (parseProgram program)) IMap.! 4
