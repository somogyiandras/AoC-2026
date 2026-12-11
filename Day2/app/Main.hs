{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# LANGUAGE TupleSections #-}
module Main (main) where

import AoC.Framework
import Data.Char (isAsciiLower)
import qualified Data.Map.Strict as M
import Data.List (maximumBy, sortOn)
import Data.Ord (Down(..))

-----------------------------------------------------------------
-- functions to run the solver
-----------------------------------------------------------------
programMatrix :: [Task Config Data]
programMatrix =
    [ Task testConfig1     "1st star - Test 1: "  getCode getDistance (Just 11)
    , Task testConfig2     "1st star - Test 2: "  getCode getDistance (Just 30)
    , Task testConfig3     "1st star - Test 3: "  getCode getDistance (Just 35)
    , Task puzzleConfig    "1st star - Puzzle: "  getCode getDistance Nothing
    , Task testConfig2_1   "2nd star - Test 1: "  getCode calcDistance (Just 32)
    , Task testConfig2_2   "2nd star - Test 2: "  getCode calcDistance (Just 33)
    , Task testConfig2_3   "2nd star - Test 3: "  getCode calcDistance (Just 55)
    , Task testConfig2_4   "2nd star - Test 4: "  getCode calcDistance (Just 103)
    , Task puzzleConfig    "2nd star - Puzzle: "  getCode calcDistance Nothing
    ]

------------------------------------------------------------------
-- Main data structures
------------------------------------------------------------------

data Config = Config
  { source :: Either FilePath Data
  , waypts :: [Waypoint]
  }
  deriving (Show)

type Command  = Char
type Waypoint = Char
type Data = [Command]

------------------------------------------------------------------
-- Main part: parameters, solvers for the problem
-- Firs star
------------------------------------------------------------------
mapW :: [Waypoint]
mapW = "roygbv"

defconfig, testConfig1, testConfig2, testConfig3, puzzleConfig  :: Config
defconfig = Config (Right "") mapW

testConfig1 = defconfig { source = Right "roygbv"}
testConfig2 = defconfig { source = Right "vbgyor"}
testConfig3 = defconfig { source = Right "vvvvvv"}

puzzleFile :: FilePath
puzzleFile = "Day2_puzzle_data.txt"

puzzleConfig = defconfig { source = Left puzzleFile}

-- filter out non lowercase letters
getCode :: Config -> IO Data
getCode (Config (Left fn) _) = do {s <- readFile fn; pure $ filter isAsciiLower s}
getCode (Config (Right s) _) = pure s

getDistance :: Config -> Data -> Int
getDistance (Config _ ws) = snd . foldl stepTo (cycle ws,0)
  where
    stepTo :: ([Waypoint], Int) -> Command -> ([Waypoint], Int)
    stepTo (waypoints, steps) c = (waypoints', steps + 1 + length stepped) where
      (stepped, waypoints') = break (== c) (tail waypoints)

------------------------------------------------------------------
-- Second star
------------------------------------------------------------------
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


main :: IO ()
main =
  do
    putStrLn "Second day of Advent of Code 2026!"
    runAoC programMatrix
