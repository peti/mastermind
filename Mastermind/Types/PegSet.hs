-- Import qualified: fromList and toList are generic names.
module Mastermind.Types.PegSet
  ( PegSet
  , fromList
  , toList
  ) where

import Mastermind.Types.Peg

-- The pegs as a plain list. fromList keeps the order and any duplicates, so
-- toList . fromList is the identity and callers can use the list functions
-- from Data.List as set operations.
newtype PegSet = PegSet [Peg]
  deriving (Eq, Ord)

-- Render sets like the strings of their pegs.
instance Show PegSet where
  showsPrec d = showsPrec d . toList

fromList :: [Peg] -> PegSet
fromList = PegSet

toList :: PegSet -> [Peg]
toList (PegSet pegs) = pegs
