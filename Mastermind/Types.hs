module Mastermind.Types
  ( module Mastermind.Types.Alphabet
  , module Mastermind.Types.Arity
  , module Mastermind.Types.Config
  , ConfigSet
  , configSpace
  , module Mastermind.Types.History
  , module Mastermind.Types.Peg
  , PegSet
  , module Mastermind.Types.Rules
  , module Mastermind.Types.Score
  , Placement
  , PositionGrid
  , unambiguous
  , compatible
  ) where

import Mastermind.Types.Alphabet
import Mastermind.Types.Arity
import Mastermind.Types.Config
import Mastermind.Types.ConfigSet (ConfigSet, configSpace)
import Mastermind.Types.History
import Mastermind.Types.Peg
import Mastermind.Types.PegSet (PegSet)
import qualified Mastermind.Types.PegSet as PegSet
import Mastermind.Types.Rules
import Mastermind.Types.Score

type Placement = (Int, Peg)
type PositionGrid = [PegSet]

unambiguous :: Rules -> PositionGrid -> Maybe Config
unambiguous rules grid = do
  pegs <- traverse (onlyPeg . PegSet.toList) grid
  either (const Nothing) Just (toConfig' rules pegs)
  where
    onlyPeg [peg] = Just peg
    onlyPeg _     = Nothing

compatible :: Placement -> Placement -> Bool
compatible left@(leftPos, leftPeg) right@(rightPos, rightPeg) =
  left == right || (leftPos /= rightPos && leftPeg /= rightPeg)
