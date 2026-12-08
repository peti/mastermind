module Mastermind.Types.Peg
  ( Peg
  , makePeg
  , alphabetPegs
  , showPeg
  , showPegs
  ) where

import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Maybe (mapMaybe)
import Data.Word (Word8)
import Mastermind.Types.Alphabet

-- The ASCII code of a letter or digit. Pegs compare like their characters.
newtype Peg = Peg Word8
  deriving (Eq, Ord)

-- Render pegs like the characters they stand for.
instance Show Peg where
  showsPrec d = showsPrec d . showPeg
  showList = showList . showPegs

makePeg :: Alphabet -> Char -> Either String Peg
makePeg chars c
  | c `elem` chars && (isAsciiUpper c || isAsciiLower c || isDigit c) = Right (Peg (fromIntegral (ord c)))
  | otherwise = Left "Use only pegs from the configured alphabet."

alphabetPegs :: Alphabet -> [Peg]
alphabetPegs chars = mapMaybe (either (const Nothing) Just . makePeg chars) chars

showPeg :: Peg -> Char
showPeg (Peg code) = chr (fromIntegral code)

showPegs :: [Peg] -> String
showPegs = map showPeg
