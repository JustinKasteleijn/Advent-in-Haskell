{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Y2019.Day8 (solution, tests) where

import           AOC.Types
import           Data.Foldable   (foldl', minimumBy)
import           Data.List       (transpose)
import           Data.List.Split (chunksOf)
import           Data.Maybe      (fromMaybe)
import           Data.Ord        (comparing)
import           Test.Test

type Image = [String]

pixelWidth, pixelHeight, layerSize :: Int
pixelWidth  = 25
pixelHeight = 6
layerSize   = pixelWidth * pixelHeight

parseImage :: String -> Image
parseImage = chunksOf layerSize . filter (/= '\n')

solve1 :: [String] -> Int
solve1 = uncurry (*)
  . foldl' step (0,0)
  . minimumBy (comparing (length . filter (== '0')))
  where
    step :: (Int, Int) -> Char -> (Int, Int)
    step t@(n1, n2) = \case
       '1' -> (n1 + 1, n2)
       '2' -> (n1, n2 + 1)
       _   -> t

solve2 :: [String] -> String
solve2 = foldl' step transparentImage
  where
    step :: String -> String -> String
    step = zipWith (\c c' -> if c == '2' then c' else c)

    transparentImage = replicate layerSize '2'

decode :: String -> String
decode = map letter
  . transpose
  . map (chunksOf 5)
  . chunksOf pixelWidth
  where
    letter cell = fromMaybe '?' (lookup (concatMap (map dot) cell) font)
    dot c = if c == '1' then '#' else '.'

font :: [(String, Char)]
font = [ (concatMap pad (words rows), c) | (c, rows) <- glyphs ]
  where
    pad row = take 5 (row ++ "..")
    glyphs =
      [ ('A', ".##. #..# #..# #### #..# #..#")
      , ('B', "###. #..# ###. #..# #..# ###.")
      , ('C', ".##. #..# #... #... #..# .##.")
      , ('E', "#### #... ###. #... #... ####")
      , ('F', "#### #... ###. #... #... #...")
      , ('G', ".##. #..# #... #.## #..# .###")
      , ('H', "#..# #..# #### #..# #..# #..#")
      , ('I', ".### ..#. ..#. ..#. ..#. .###")
      , ('J', "..## ...# ...# ...# #..# .##.")
      , ('K', "#..# #.#. ##.. #.#. #.#. #..#")
      , ('L', "#... #... #... #... #... ####")
      , ('O', ".##. #..# #..# #..# #..# .##.")
      , ('P', "###. #..# #..# ###. #... #...")
      , ('R', "###. #..# #..# ###. #.#. #..#")
      , ('S', ".### #... #... .##. ...# ###.")
      , ('U', "#..# #..# #..# #..# #..# .##.")
      , ('Y', "#...# #...# .#.#. ..#.. ..#.. ..#..")
      , ('Z', "#### ...# ..#. .#.. #... ####")
      ]

solution :: Solution
solution = Solution
    { part1 = pure
        . show
        . solve1
        . parseImage
    , part2 = pure
        . ('\n' :)
        . decode
        . solve2
        . parseImage
    }

tests :: Tests
tests = Tests
    { testPart1 = do
        putStrLn "Part 1 has no examples"
    , testPart2 = do
        putStrLn "Part 2:"
        assertEqual "Example 1" "" =<< solution.part2 ""
    }
