module Main where

import           AOC.CLI              (runCLI)
import           Configuration.Dotenv (defaultConfig, loadFile)

main :: IO ()
main = do
    loadFile defaultConfig
    runCLI
