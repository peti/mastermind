module Mastermind.Types.Alphabet
  ( Alphabet
  , makeAlphabet
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub)

type Alphabet = String

makeAlphabet :: String -> Either String Alphabet
makeAlphabet chars
  | null chars = Left "The alphabet must contain at least one peg."
  | not (all isAsciiAlphaNum chars) = Left "The alphabet may contain only ASCII letters and digits."
  | nub chars /= chars = Left "The alphabet may not contain duplicate pegs."
  | otherwise = Right chars
  where
    isAsciiAlphaNum c = isAsciiUpper c || isAsciiLower c || isDigit c
