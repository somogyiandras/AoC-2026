module AoC.Parse ( 
  readInt,
  readIntEof,
  readInts,
  readGridBool
)

where

import AoC.Grid

import Data.Functor.Identity (Identity)
import Text.Parsec
import qualified Data.Map as Map

parseInt :: Stream s m Char => ParsecT s u m Int
parseInt = read <$> many1 digit

parseIntEof :: Stream s m Char => ParsecT s u m Int
parseIntEof = read <$> many1 digit <* eof

parseIntLn :: Stream s m Char => ParsecT s u m Int
parseIntLn = read <$> many1 digit <* char '\n'

parseIntsLn :: Stream s m Char => ParsecT s u m [Int]
parseIntsLn = sepEndBy parseInt (char '\n')

pars :: Stream s Identity t => Parsec s () a -> s -> Either ParseError a
pars parser = runParser parser () ""

-- | Parse one unsigned Int from a String
readInt :: String -> Maybe Int
readInt s =
  case pars parseInt s of
    Left _ -> Nothing
    Right i -> Just i

-- | Parse one line of string for unsigned Int
readIntEof :: String -> Maybe Int
readIntEof s =
  case pars parseIntEof s of
    Left _ -> Nothing
    Right i -> Just i

-- | Parse Ints separated by newlines
readInts :: String -> Maybe [Int]
readInts s =
  case pars parseIntsLn s of
    Left _ -> Nothing
    Right is -> Just is

-- Grid parsing
-- | Read a grid in which there are only two values (True, False)
-- @'readGridBool' c s@ read the lines (separeted by newlines) from @s@
-- and set the value to True if the position holds the @c@ character.
readGridBool :: Char -> String -> Grid Bool
readGridBool c s = Map.fromList [((i, pindex), pvalue == c ) | (i,l) <- zip [0..] $ lines s, (pindex, pvalue) <- zip [0..] l ]
-- todo: not every time rectangle
