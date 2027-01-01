module AOC.Registry (getSolution, getTests) where

import           AOC.Types

import qualified Y2015.Day1 as Y2015Day1

import qualified Y2016.Day1 as Y2016Day1

import qualified Y2019.Day1 as Y2019Day1
import qualified Y2019.Day2 as Y2019Day2
import qualified Y2019.Day3 as Y2019Day3
import qualified Y2019.Day4 as Y2019Day4
import qualified Y2019.Day5 as Y2019Day5
import qualified Y2019.Day6 as Y2019Day6
import qualified Y2019.Day7 as Y2019Day7
import qualified Y2019.Day8 as Y2019Day8

getSolution :: Int -> Int -> Maybe Solution
getSolution 2015 1 = Just Y2015Day1.solution

getSolution 2016 1 = Just Y2016Day1.solution

getSolution 2019 1 = Just Y2019Day1.solution
getSolution 2019 2 = Just Y2019Day2.solution
getSolution 2019 3 = Just Y2019Day3.solution
getSolution 2019 4 = Just Y2019Day4.solution
getSolution 2019 5 = Just Y2019Day5.solution
getSolution 2019 6 = Just Y2019Day6.solution
getSolution 2019 7 = Just Y2019Day7.solution
getSolution 2019 8 = Just Y2019Day8.solution
getSolution _    _ = Nothing

getTests :: Int -> Int -> Maybe Tests
getTests 2015 1 = Just Y2015Day1.tests

getTests 2016 1 = Just Y2016Day1.tests

getTests 2019 1 = Just Y2019Day1.tests
getTests 2019 2 = Just Y2019Day2.tests
getTests 2019 3 = Just Y2019Day3.tests
getTests 2019 4 = Just Y2019Day4.tests
getTests 2019 5 = Just Y2019Day5.tests
getTests 2019 6 = Just Y2019Day6.tests
getTests 2019 7 = Just Y2019Day7.tests
getTests 2019 8 = Just Y2019Day8.tests
getTests _    _ = Nothing
