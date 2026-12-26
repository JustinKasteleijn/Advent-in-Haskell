{-# LANGUAGE InstanceSigs        #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day3 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import           Data.List                 (scanl')
import           Data.Maybe                (catMaybes)
import           Lib.Combinatorics         (unorderedPairs)
import           Lib.Geometry              (Line (..), V2 (..), lineLength,
                                            manhattanDistance, origin,
                                            overlap2D)
import           ParserJourney.Combinators (char, choice, int, lines1, sepBy1)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

data Instruction
  = Ri Int
  | Le Int
  | Up Int
  | Do Int

instructionToMove :: Instruction -> V2
instructionToMove (Ri n) = V2 n 0
instructionToMove (Le n) = V2 (-n) 0
instructionToMove (Do n) = V2 0 n
instructionToMove (Up n) = V2 0 (-n)

type Wire = [Line]

allOverlaps :: [Wire] -> [V2]
allOverlaps wires = catMaybes
  [ overlap2D l1 l2
    | (w1, w2)    <- unorderedPairs wires
    , l1          <- w1
    , l2          <- w2
  ]

withSteps :: Wire -> [(Int, Line)]
withSteps wire = zip (scanl' (+) 0 (map lineLength wire)) wire

combinedSteps :: [Wire] -> [Int]
combinedSteps wires =
  [ steps before1 l1 p + steps before2 l2 p
  | (w1, w2)      <- unorderedPairs wires
  , (before1, l1) <- withSteps w1
  , (before2, l2) <- withSteps w2
  , Just p        <- [overlap2D l1 l2]
  , p /= origin
  ]
  where
    steps before line p = before + manhattanDistance (from line) p

closestManhattanDistanceToOrigin :: [V2] -> Int
closestManhattanDistanceToOrigin = minimum
  . map manhattanDistance'
  . filter (/= origin)
  where
    manhattanDistance' = manhattanDistance mempty

instructionsToWire :: [Instruction] -> Wire
instructionsToWire ins = zipWith Line points (tail points)
  where
     points :: [V2]
     points = scanl' (\p ins' -> p <> instructionToMove ins') mempty ins

parseWiresInstructions :: Parser String ParseError [[Instruction]]
parseWiresInstructions = lines1 parseWireInstructions

parseWireInstructions :: Parser String ParseError [Instruction]
parseWireInstructions = parseWireInstruction `sepBy1` char ','

parseWireInstruction :: Parser String ParseError Instruction
parseWireInstruction = choice [
                        Ri <$ char 'R' <*> int
                        , Le <$ char 'L' <*> int
                        , Up <$ char 'U' <*> int
                        , Do <$ char 'D' <*> int]

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . closestManhattanDistanceToOrigin
        . allOverlaps
        . map instructionsToWire
        . runIdentity
        . parseOrError parseWiresInstructions
    , part2 = pure
        . show
        . minimum
        . combinedSteps
        . map instructionsToWire
        . runIdentity
        . parseOrError parseWiresInstructions
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "6" =<< solution.part1 "R8,U5,L5,D3\nU7,R6,D4,L4"
        assertEqual "Example 2" "159" =<< solution.part1 "R75,D30,R83,U83,L12,D49,R71,U7,L72\nU62,R66,U55,R34,D71,R55,D58,R83"
        assertEqual "Example 3" "135" =<< solution.part1 "R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51\nU98,R91,D20,R16,D67,R40,U7,R15,U6,R7"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "30" =<< solution.part2 "R8,U5,L5,D3\nU7,R6,D4,L4"
        assertEqual "Example 2" "610" =<< solution.part2 "R75,D30,R83,U83,L12,D49,R71,U7,L72\nU62,R66,U55,R34,D71,R55,D58,R83"
        assertEqual "Example 3" "410" =<< solution.part2 "R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51\nU98,R91,D20,R16,D67,R40,U7,R15,U6,R7"
    }
