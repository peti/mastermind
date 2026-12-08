-- Import qualified: fromList and toList are generic names.
module Mastermind.Types.PegSet
  ( PegSet
  , fromList
  , toList
  ) where

import qualified Data.ByteString.Short as Short
import Mastermind.Types.Peg

-- The ASCII codes of the pegs, one byte each. fromList keeps the order and
-- any duplicates, so toList . fromList is the identity and callers can use
-- the list functions from Data.List as set operations.
newtype PegSet = PegSet Short.ShortByteString
  deriving (Eq, Ord)

-- Render sets like the strings of their pegs.
instance Show PegSet where
  showsPrec d = showsPrec d . toList

fromList :: [Peg] -> PegSet
fromList = PegSet . Short.pack . map fromPeg

toList :: PegSet -> [Peg]
toList (PegSet bytes) = map unsafeToPeg (Short.unpack bytes)
