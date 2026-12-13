{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# LANGUAGE MultilineStrings #-}
module Main (main) where

import AoC.Framework
import AoC.Grid
import AoC.Parse

import Data.Monoid (Sum (getSum))
import Data.Maybe (fromMaybe)

-----------------------------------------------------------------
-- functions to run the solver
-----------------------------------------------------------------
programMatrix :: [Task Config Data]
programMatrix =
    [ Task testConfig1     "1st star - Test 1: "    getMap squares (Just 1)
    , Task testConfig3     "1st star - Test 3: "    getMap squares (Just 1)
    , Task testConfig4     "1st star - Test 4: "    getMap squares (Just 1)
    , Task testConfig7     "1st star - Test 7: "    getMap squares (Just 2)
    , Task testConfig10    "1st star - Test 10: "   getMap squares (Just 30)
    , Task puzzleConfig    "1st star - Puzzle: "    getMap squares Nothing
    --, Task testConfig2_1   "2nd star - Test 1: "  getCode calcDistance (Just 32)
    --, Task puzzleConfig    "2nd star - Puzzle: "  getCode calcDistance Nothing
    ]

------------------------------------------------------------------
-- Main data structures
------------------------------------------------------------------

data Config = Config
  { source :: Either FilePath String
  }
  deriving (Show)

data Plant = Tree | Ground

type Data = Grid Bool

------------------------------------------------------------------
-- Main part: parameters, solvers for the problem
-- Firs star
------------------------------------------------------------------
testConfig1, testConfig2, testConfig3, puzzleConfig  :: Config

testConfig1 = Config $ Right
  """
#...#
.....
.....
.....
#...#
"""

testConfig2 = undefined

testConfig3 = Config $ Right
  """
.....
.....
.##..
.##..
....."""

testConfig4 = Config $ Right
  """
#.###
.##.#
##.##
.#.#.
.##.#"""

testConfig7 = Config $ Right
  """
#...#..
.......
..#...#
.......
#...#..
.......
..#...#"""

testConfig10 = Config $ Right
  """
#####
#####
#####
#####
#####"""

puzzleFile :: FilePath
puzzleFile = "Day3_puzzle_data.txt"

puzzleConfig = Config $ Left puzzleFile

getMap :: Config -> IO Data
getMap (Config (Left fn)) = do {s <- readFile fn; pure $ readGridBool '#' s}
getMap (Config (Right s)) = pure $ readGridBool '#' s

squares :: AoCSolver Config Data
squares _ grid =
  let
    treePositions = map fst $ filterGrid id grid
  in
    sum $ map (checkCornerNumber grid) treePositions

checkCornerNumber :: Grid Bool -> Pos -> Int
checkCornerNumber grid (i, j) =
  let
    (n, m) = sizeGrid grid
    lengthOfDiagonal = min (n-i) (m-j)
    size = [0..lengthOfDiagonal-1]
  in
    sum $ map (checkCorner grid (i,j)) size

checkCorner :: Grid Bool -> Pos -> Int -> Int
checkCorner _ _ 0 = 0
checkCorner grid pos@(i0,j0) n = if 
  and
    (fromMaybe [False] $ getGridPath grid
      [ pos
      , (i0 + n, j0)
      , (i0, j0 + n)
      , (i0 + n, j0 + n)
      ]
    )
    then 1
    else 0

------------------------------------------------------------------
-- Second star
------------------------------------------------------------------
{-
waypointDistancesOn :: Waypoint -> Waypoint -> [Waypoint] -> Int
waypointDistancesOn w1 w2 ws
  | w1 == w2  = length ws
  | otherwise = length $ takeWhile (/=w2) (dropWhile (/=w1) (cycle ws))
    
sortCommandFrequenciesOn :: [(Command, Int)] -> [Waypoint] -> Waypoint -> [(Command, Int)]
sortCommandFrequenciesOn codef ws start = sortOn (\(c,_) -> Down $ waypointDistancesOn start c ws) codef

-- In a general case Waypoint and Command are not comparable
selectNextCommandOn :: Waypoint -> [Waypoint] -> Data -> Command
selectNextCommandOn start ws =
  maximumBy
  (\ c1 c2 -> compare (waypointDistancesOn start c1 ws) (waypointDistancesOn start c2 ws) )

testConfig2_1, testConfig2_2, testConfig2_3, testConfig2_4 :: Config

testConfig2_1 = defconfig { source = Right "rybryb"}
testConfig2_2 = defconfig { source = Right "vrvbvg"}
testConfig2_3 = defconfig { source = Right "groovyyoyo"}
testConfig2_4 = defconfig { source = Right "roygbvroygbvroygbv"}


frequency :: Data -> [(Command, Int)]
frequency = M.toList . M.fromListWith (+) . map (, 1)

-- | Second star: Now it is easyer to calculate the distance
-- by multiplying the steps with the number of command.
-- But! 
calcDistance :: Config -> Data -> Int
calcDistance conf code =
  let
    cf = frequency code
    ws = waypts conf
  in
    go cf ws (head ws)

  where
    go []         _   _     = 0
    go [(c, n)]   ws  start = (n-1)*6 + waypointDistancesOn start c ws
    go codeFreqs  ws  start =
      let
        codeFSorted = sortCommandFrequenciesOn codeFreqs ws start
        (c, n) = head codeFSorted
      in
        (n-1)*6 + waypointDistancesOn start c ws + go (tail codeFSorted) ws c
-}

main :: IO ()
main =
  do
    putStrLn "Third day of Advent of Code 2026!"
    runAoC programMatrix
