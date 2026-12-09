module Mastermind.Types.Score ( Score(..) ) where

data Score = Score { nPos :: !Int   -- | correctly positioned pegs
                   , nPegs :: !Int  -- | correctly colored pegs
                   }
  deriving (Eq, Ord, Show)
