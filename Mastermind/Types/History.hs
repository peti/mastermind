module Mastermind.Types.History ( Round, History ) where

import Mastermind.Types.Config
import Mastermind.Types.Score

type Round = (Guess, Score)

-- Rounds in reverse chronological order, latest first.
type History = [Round]
