-- | This modul handles the framework for running the parsers and
-- solvers of my Advent of Code solutions. The main imported
-- Task type holds the configuration data, and the parser and
-- solver functions.
--
-- The Parser and Solver type synonyms holds the functions to
-- prepare the data and process them to get the solution.
--
-- This was recommended by ChatGPT
module AoC.Framework (
    -- * Type
    Task (..),
    -- * Type synonyms
    AoCParser,
    AoCSolver,
    -- * Usage
    runTask,
    runAoC
    )
where

type AoCParser c d = c -> IO d 
-- ^ 'Parser' config data is a function which prepares
-- data which will be the input of the solver. For preparing
-- it uses informations from config.
--
-- In the AoC it usually parses the test and the puzzle data.
--
-- Both the c and d types are defined in the main program,
-- and can be choosen by the caller.
--
-- ==== __Example__
--
-- Here config is simple the name of the file, the data type is
-- a list of tupple of two integers.
--
-- @
--      type TestFileName = FilePath
--      type Data = [(Int, Int)]
--
--      readFromTestFile :: Parser TestFileName Data
--      d :: Data <- readFromTestFile "test.txt" 
--  @
-- 
-- 

type AoCSolver c d = c -> d -> Int 
-- ^ 'Solver' config data is a function which solve
-- the problem using the informations in config and the data
-- (prepared by 'Parser'.)
--
-- The configuration type can hold additional constraints,
-- for example some limit value.
--
-- ==== __Example__
--
-- Here config is the name of the input file (it is required
-- to 'Parser' and an integer value, which tells the 'Solver'
-- how many data point should it take care from data.
--
-- @
--      type TestConfig = Config FilePath Int
--      type DataStructure = [(Int, Int)]
--
--      solve :: Solver TestFileName Data
--      d :: Data <- readFromTestFile (Config "test.txt" 100)
--      res = solve (Config "test.txt" 100) d
--  @
--

-- | The 'Task' type is the spirit of the framework with the
-- runTask function. In terminal mode runTask task
-- prepares the data with calling parser, solves the problem
-- with calling solver and print the message plus the result.
data Task c d = Task
    { config  :: c
    , message :: String
    , parser  :: AoCParser c d
    , solver  :: AoCSolver c d
    , check   :: Maybe Int
    }

-- Ez a futtató motor, amit a libAoC ad a programozónak. 
-- Bármilyen c és d típussal működik!
runAoC :: [Task c d] -> IO ()
runAoC = mapM_ runTask 

runTask :: Task c d -> IO ()
runTask task = do
  parsedData <- parser task (config task)
  let result = solver task (config task) parsedData
  case check task of
    Nothing ->
      putStrLn $ message task ++ show result
    Just value ->
      putStrLn $ message task ++  
        if result==value
          then "Test OK!"
          else "Test FAILED! Excepted: "
        ++ show value
        ++ "   got: " ++ show result
        
      

