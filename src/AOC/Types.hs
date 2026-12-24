module AOC.Types where

data Solution = Solution
    { part1 :: String -> IO String
    , part2 :: String -> IO String
    }

data Tests = Tests
    { testPart1 :: IO ()
    , testPart2 :: IO ()
    }
