module Aoc.Parse ( 
  readInt
  )

where

import Data.Functor.Identity (Identity)
import Text.Parsec
import Text.Parsec.Error

parseInt :: Stream s m Char => ParsecT s u m Int
parseInt = read <$> many1 digit

pars :: Stream s Identity t => Parsec s () a -> s -> Either ParseError a
pars parser = runParser parser () ""

readInt :: String -> Maybe Int
readInt s =
  case pars parser s of
    Left _ -> Nothing
    Right i -> Just i
