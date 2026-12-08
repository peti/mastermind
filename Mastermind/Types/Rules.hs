module Mastermind.Types.Rules
  ( Rules
  , makeRules
  , arity
  , alphabet
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub)
import Mastermind.Types.Alphabet
import Mastermind.Types.Arity

-- The constructor is not exported, so every Rules value went through
-- makeRules. Plain accessors instead of record fields rule out record
-- updates, which would bypass validation.
data Rules = Rules Arity Alphabet
  deriving (Show)

arity :: Rules -> Arity
arity (Rules n _) = n

alphabet :: Rules -> Alphabet
alphabet (Rules _ pegs) = pegs

makeRules :: Arity -> Alphabet -> Either String Rules
makeRules n pegs
  | null pegs = Left "The alphabet must contain at least one peg."
  | not (all isAlphaNum pegs) = Left "The alphabet may contain only alphanumeric characters."
  | nub pegs /= pegs = Left "The alphabet may not contain duplicate pegs."
  | n < 1 = Left "The number of positions must be positive."
  | n > length pegs = Left "The number of positions cannot exceed the number of pegs in the alphabet."
  | otherwise = Right (Rules n pegs)
