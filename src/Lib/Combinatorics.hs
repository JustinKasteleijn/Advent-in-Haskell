module Lib.Combinatorics where

import           Data.List (tails)

unorderedPairs :: [a] -> [(a, a)]
unorderedPairs xs = [(x, y) | (x:rest) <- tails xs, y <- rest]

windows2 :: [a] -> [(a,a)]
windows2 xs = zip xs (tail xs)
