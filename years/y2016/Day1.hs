{-# LANGUAGE OverloadedRecordDot #-}

module Y2016.Day1 (solution, tests) where

import           AOC.Types
import           Data.Functor.Identity     (Identity (runIdentity))
import           Data.List                 (mapAccumL, scanl')
import           Data.Maybe                (fromJust)
import qualified Data.Set                  as Set
import           Lib.Geometry              (Direction (..), V2 (..),
                                            directionVector, manhattanDistance,
                                            origin)
import           ParserJourney.Combinators (char, choice, int, sepBy1, string)
import           ParserJourney.Parser      (Parser, parseOrError)
import           ParserJourney.ParserError (ParseError)
import           Test.Test

data Turn = TurnL | TurnR

turnRight :: Direction -> Direction
turnRight U = R
turnRight R = D
turnRight D = L
turnRight L = U

turnLeft :: Direction -> Direction
turnLeft U = L
turnLeft L = D
turnLeft D = R
turnLeft R = U

applyTurn :: Turn -> Direction -> Direction
applyTurn TurnL = turnLeft
applyTurn TurnR = turnRight

parseDistances :: String -> [(Turn, Int)]
parseDistances = runIdentity
  . parseOrError parseDistance

parseDistance :: Parser String ParseError [(Turn, Int)]
parseDistance = dir `sepBy1` string ", "
  where
    dir :: Parser String ParseError (Turn, Int)
    dir = choice [
        (TurnR,) <$ char 'R' <*> int,
        (TurnL,) <$ char 'L' <*> int
     ]

constructPath :: [(Turn, Int)] -> [V2]
constructPath = scanl' (<>) origin
  . concat
  . snd
  . mapAccumL step U
 where
   step heading (turn, n) =
     let heading' = applyTurn turn heading
     in (heading', replicate n (directionVector heading'))

firstDuplicate :: forall a. Ord a => [a] -> Maybe a
firstDuplicate = go Set.empty
  where
    go :: Set.Set a -> [a] -> Maybe a
    go _ []                 = Nothing
    go seen (n:next)
      | n `Set.member` seen = Just n
      | otherwise           = go (Set.insert n seen) next

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . manhattanDistance origin
        . last
        . constructPath
        . parseDistances
    , part2 = maybe (fail "No location visited twice")
                    (pure. show . manhattanDistance origin)
        . firstDuplicate
        . constructPath
        . parseDistances
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1:"
        assertEqual "Example 1" "5" =<< solution.part1 "R2, L3"
        assertEqual "Example 2" "2" =<< solution.part1 "R2, R2, R2"
        assertEqual "Example 3" "12" =<< solution.part1 "R5, L5, R5, R3"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "4" =<< solution.part2 "R8, R4, R4, R8"
    }
