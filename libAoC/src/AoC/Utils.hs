-- | Various utility functions to help solve the AoC 2025 problems
module AoC.Utils where

readPairComma :: String -> (Int, Int)
readPairComma s = let (a,b) = break (==',') s 
                  in  (read a, read $ tail b)

between :: (Ord a)=> a -> (a, a) -> Bool
a `between` (l, r) = min l r <= a && a <= max l r

