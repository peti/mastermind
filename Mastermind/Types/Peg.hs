module Mastermind.Types.Peg
  ( Peg
  , makePeg
  , unsafeToPeg
  , fromPeg
  , alphabetPegs
  , showPeg
  , showPegs
  ) where

import Data.Char (chr, ord)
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
  | c `elem` showAlphabet chars = Right (Peg (fromIntegral (ord c)))
  | otherwise = Left "Use only pegs from the configured alphabet."

-- Trust the caller that the byte is the ASCII code of a letter or digit
-- from the alphabet in use. Meant for compact containers of pegs.
unsafeToPeg :: Word8 -> Peg
unsafeToPeg = Peg

-- The ASCII code of the peg's character.
fromPeg :: Peg -> Word8
fromPeg (Peg code) = code

alphabetPegs :: Alphabet -> [Peg]
alphabetPegs = map (unsafeToPeg . fromIntegral . ord) . showAlphabet

showPeg :: Peg -> Char
showPeg (Peg code) = chr (fromIntegral code)

showPegs :: [Peg] -> String
showPegs = map showPeg
