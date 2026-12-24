module AOC.Input (loadInput) where

import           AOC.Client            (downloadInput)
import           Control.Monad         (unless)
import qualified Data.ByteString.Char8 as BS
import           System.Directory      (createDirectoryIfMissing, doesFileExist)
import           System.FilePath       ((</>))

inputPath :: Int -> Int -> FilePath
inputPath year day =
    "inputs" </> show year </> ("day" ++ show day ++ ".txt")

loadInput :: Int -> Int -> IO String
loadInput year day = do
    let path = inputPath year day
    exists <- doesFileExist path

    unless exists $ do
      putStrLn "Input not cached. Downloading..."
      input <- downloadInput year day
      createDirectoryIfMissing True ("inputs" </> show year)
      BS.writeFile path input

    BS.unpack <$> BS.readFile path
