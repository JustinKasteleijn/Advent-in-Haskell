{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Y2019.Day6 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import           Lib.Graph                 (Graph, bfsLevels, distance,
                                            fromEdges, neighbors, roots,
                                            undirected)
import           ParserJourney.Combinators (alphaNum1, char, lines1)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

parseOrbit :: Parser String ParseError (String, String)
parseOrbit = (,)
  <$> alphaNum1
  <*  char ')'
  <*> alphaNum1

parseGraph :: String -> Graph String
parseGraph = fromEdges
  . runIdentity
  . parseOrError (lines1 parseOrbit)

countOrbits :: Graph String -> Int
countOrbits g = sum [
                      depth * length level
                      | root <- roots g
                      , (depth, level) <- zip [0..] (bfsLevels (neighbors g) root)
                    ]

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . countOrbits
        . parseGraph
    , part2 = pure
        . maybe "no path" (show . subtract 2)
        . distance "YOU" "SAN"
        . undirected
        . parseGraph
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "42" =<< solution.part1 "COM)B\nB)C\nC)D\nD)E\nE)F\nB)G\nG)H\nD)I\nE)J\nJ)K\nK)L"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "4" =<< solution.part2 "COM)B\nB)C\nC)D\nD)E\nE)F\nB)G\nG)H\nD)I\nE)J\nJ)K\nK)L\nK)YOU\nI)SAN"
    }
