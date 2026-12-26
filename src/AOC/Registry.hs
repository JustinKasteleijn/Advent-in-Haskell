module AOC.Registry (getSolution, getTests) where

import           AOC.Types
import qualified Y2015.Day1 as Y2015Day1

import qualified Y2019.Day1 as Y2019Day1
import qualified Y2019.Day2 as Y2019Day2
import qualified Y2019.Day3 as Y2019Day3

getSolution :: Int -> Int -> Maybe Solution
getSolution 2015 1 = Just Y2015Day1.solution
getSolution 2019 1 = Just Y2019Day1.solution
getSolution 2019 2 = Just Y2019Day2.solution
getSolution 2019 3 = Just Y2019Day3.solution
getSolution _    _ = Nothing

getTests :: Int -> Int -> Maybe Tests
getTests 2015 1 = Just Y2015Day1.tests
getTests 2019 1 = Just Y2019Day1.tests
getTests 2019 2 = Just Y2019Day2.tests
getTests 2019 3 = Just Y2019Day3.tests
getTests _    _ = Nothing
