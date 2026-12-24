{-# LANGUAGE InstanceSigs        #-}
{-# LANGUAGE OverloadedRecordDot #-}

module AOC.CLI (runCLI, Part(..)) where

import           AOC.Input           (loadInput)
import           AOC.Registry
import           AOC.Submit          (submitAnswer)
import           AOC.Types           (Solution (part1, part2),
                                      Tests (testPart1, testPart2))
import           Control.Monad       ((<=<))
import           Options.Applicative

data Part = Part1 | Part2
    deriving (Eq)

partToInt :: Part -> Int
partToInt Part1 = 1
partToInt Part2 = 2

instance Show Part where
  show :: Part -> String
  show Part1 = "part 1"
  show Part2 = "part 2"

instance Read Part where
  readsPrec :: Int -> String -> [(Part, String)]
  readsPrec _ "1" = [(Part1, "")]
  readsPrec _ "2" = [(Part2, "")]
  readsPrec _ _   = []

data Action
  = Submit
  | Test
  | Run
  deriving (Eq)

instance Read Action where
  readsPrec :: Int -> String -> [(Action, String)]
  readsPrec _ "submit" = [(Submit, "")]
  readsPrec _ "test"   = [(Test, "")]
  readsPrec _ "run"    = [(Run, "")]
  readsPrec _  _       = []

data Options = Options
    { year :: Int
    , day  :: Int
    , act  :: Action
    , part :: Maybe Part
    }

optionsParser :: Parser Options
optionsParser = Options
    <$> argument auto
        (metavar "YEAR" <> help "Advent of Code year")
    <*> argument auto
        (metavar "DAY" <> help "Puzzle day")
    <*> (flag' Test
        (long "test" <> help "Run tests")
        <|> flag' Submit
        (long "submit" <> help "Submit answers")
        <|> pure Run)
    <*> optional (option auto
        (long "part"
           <> short 'p'
           <> metavar "PART"
           <> help "Puzzle part (1 or 2)"
        ))

runCLI :: IO ()
runCLI = execParser parserInfo >>= run

parserInfo :: ParserInfo Options
parserInfo = info (optionsParser <**> helper)
    (fullDesc <> progDesc "Run an Advent of Code solution")

run :: Options -> IO ()
run opts = case opts.act of
              Test   -> runTests opts
              Run    -> runSolution opts
              Submit -> case opts.part of
                          Nothing -> fail "For submitting only one part can be specified"
                          Just p  -> do
                            answer <- getAnswer opts p
                            putStrLn $ "Submitting answer: " ++ answer
                            submitAnswer opts.year opts.day (partToInt p) answer

runSolution :: Options -> IO ()
runSolution opts = case getSolution year day of
  Nothing ->
    fail $ "No solution registered for year " ++ show year ++ " day " ++ show day ++ " " ++ showPart
  Just solution -> do
    input <- loadInput year day
    let solvers = case part of
                      Nothing    -> [part1 solution, part2 solution]
                      Just Part1 -> [part1 solution]
                      Just Part2 -> [part2 solution]
    putStrLn $ "Running Advent of Code " ++ show year
          ++ ", day " ++ show day ++ ", " ++ showPart
    mapM_ (putStrLn <=< ($ input)) solvers
  where
    year = opts.year
    day  = opts.day
    part = opts.part

    showPart = maybe "part 1 & 2" show part

getAnswer :: Options -> Part -> IO String
getAnswer opts p = do
    solution <- maybe
        (fail $ "No solution registered for year " ++ show opts.year ++ " day " ++ show opts.day)
        pure
        (getSolution opts.year opts.day)

    input <- loadInput opts.year opts.day

    case p of
        Part1 -> part1 solution input
        Part2 -> part2 solution input

runTests :: Options -> IO ()
runTests opts = case getTests year day of
             Nothing    -> fail $ "No test registered for year " ++ show year ++ ", day " ++ show day ++ " " ++ show part
             Just tests -> do
               let selected = case part of
                                Nothing    -> [testPart1 tests, testPart2 tests]
                                Just Part1 -> [testPart1 tests]
                                Just Part2 -> [testPart2 tests]
               putStrLn $ "Running Advent of Code Test Input" ++ show year
                        ++ ", day " ++ show day ++ ", " ++ showPart
               sequence_ selected
  where
   year = opts.year
   day  = opts.day
   part = opts.part

   showPart = maybe "part 1 & 2" show opts.part
