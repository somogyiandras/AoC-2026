{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Main (main) where

import AoC.Framework
import AoC.Parse
import qualified Data.Map.Strict as M
import Data.List (sortOn)
import Data.Ord (Down(..))
import Data.Maybe (mapMaybe, fromMaybe)

-----------------------------------------------------------------
-- functions to run the solver
-----------------------------------------------------------------
programMatrix :: [Task Config Data]
programMatrix =
    [ Task testConfig1     "1st star - Test: "     listOfIDs getNByOrder (Just 186276)
    , Task puzzleConfig1   "1st star - Puzzle: "   listOfIDs getNByOrder Nothing
    , Task testConfig2     "2nd star - Test: "     listOfIDs getNByOrder (Just 193050)
    , Task puzzleConfig2   "2nd star - Puzzle: "   listOfIDs getNByOrder Nothing
    ]

------------------------------------------------------------------
-- Main data structures, functions
------------------------------------------------------------------

data Config = Config
  { fileName :: FilePath,
    takeN :: Int,
    order :: SearchFor
  }

type Data = [Int]

data SearchFor = Least | Most

listOfIDs :: Config -> IO Data
listOfIDs (Config fn _ _) =
  do
    s <- readFile fn
    pure $ fromMaybe [] (readInts s)

getNByOrder :: Config -> Data -> Int
getNByOrder (Config _ n Most) ids =
  product $ map fst $ take n ( sortOn (Down . snd) (histogram ids ))
getNByOrder (Config _ n Least) ids =
  product $ map fst $ take n ( sortOn (snd) (histogram ids ))


histogram :: [Int] -> [(Int, Int)]
histogram = M.toList . M.fromListWith (+) . map (\x -> (x, 1))

------------------------------------------------------------------
-- Main part: parameters for the problems
------------------------------------------------------------------

testFile :: FilePath
testFile = "Day1_test_data.txt"

testConfig1 :: Config
testConfig1 = Config testFile 3 Most

puzzleFile :: FilePath
puzzleFile = "Day1_puzzle_data.txt"

puzzleConfig1 :: Config
puzzleConfig1 = Config puzzleFile 3 Most 

testConfig2 :: Config
testConfig2 = Config testFile 3 Least

puzzleConfig2 :: Config
puzzleConfig2 = Config puzzleFile 3 Least

main :: IO ()
main = runAoC programMatrix
