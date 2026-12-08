module Mastermind.Types.Alphabet
  ( Alphabet
  , makeAlphabet
  , showAlphabet
  , alphabetSize
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (nub)

-- Distinct ASCII letters and digits. The constructor is not exported, so
-- every Alphabet went through makeAlphabet.
newtype Alphabet = Alphabet String
  deriving (Show)

makeAlphabet :: String -> Either String Alphabet
makeAlphabet chars
  | null chars = Left "The alphabet must contain at least one peg."
  | not (all isAsciiAlphaNum chars) = Left "The alphabet may contain only ASCII letters and digits."
  | nub chars /= chars = Left "The alphabet may not contain duplicate pegs."
  | otherwise = Right (Alphabet chars)
  where
    isAsciiAlphaNum c = isAsciiUpper c || isAsciiLower c || isDigit c

showAlphabet :: Alphabet -> String
showAlphabet (Alphabet chars) = chars

alphabetSize :: Alphabet -> Int
alphabetSize = length . showAlphabet
