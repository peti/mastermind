module Mastermind.Types where

import Data.Char (isAlphaNum)
import Data.List (delete, intersect, nub)
import System.Random (randomRIO)

type Peg = Char
type PegSet = [Peg]

data Rules = Rules
  { alphabet :: PegSet
  , arity :: Int
  }
  deriving (Show)

validateRules :: Rules -> Either String Rules
validateRules rules
  | null pegs = Left "The alphabet must contain at least one peg."
  | not (all isAlphaNum pegs) = Left "The alphabet may contain only alphanumeric characters."
  | nub pegs /= pegs = Left "The alphabet may not contain duplicate pegs."
  | arity rules < 1 = Left "The number of positions must be positive."
  | arity rules > length pegs = Left "The number of positions cannot exceed the number of pegs in the alphabet."
  | otherwise = Right rules
  where
    pegs = alphabet rules

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Read, Show)

toConfig' :: Rules -> [Peg] -> Either String Config
toConfig' rules pegs
  | length pegs /= arity rules = Left ("Expected " ++ show (arity rules) ++ " pegs.")
  | nub pegs /= pegs = Left "Use each peg only once."
  | any (`notElem` alphabet rules) pegs = Left "Use only pegs from the configured alphabet."
  | otherwise = Right (Config pegs)

genConfig :: Rules -> IO Config
genConfig rules = Config <$> genConfig' (arity rules) (alphabet rules)

genConfig' :: Int -> PegSet -> IO PegSet
genConfig' 0 _ = pure []
genConfig' n pegs = do
  index <- randomRIO (0, length pegs - 1)
  let peg = pegs !! index
  (peg :) <$> genConfig' (n - 1) (delete peg pegs)

type Guess = Config

type Round = (Guess, Score)

-- Rounds in reverse chronological order, latest first.
type History = [Round]

data Score = Score { nPos :: !Int   -- | correctly positioned pegs
                   , nPegs :: !Int  -- | correctly colored pegs
                   }
  deriving (Eq, Ord, Show)

match :: Config -> Guess -> Score
match cfg x = Score hits colors
  where
    hits   = length (filter id (zipWith (==) (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)

type Matcher = Guess -> Score
type Placement = (Int, Peg)
type PositionGrid = [PegSet]

unambiguous :: Rules -> PositionGrid -> Maybe Config
unambiguous rules grid = do
  pegs <- traverse onlyPeg grid
  either (const Nothing) Just (toConfig' rules pegs)
  where
    onlyPeg [peg] = Just peg
    onlyPeg _     = Nothing

compatible :: Placement -> Placement -> Bool
compatible left@(leftPos, leftPeg) right@(rightPos, rightPeg) =
  left == right || (leftPos /= rightPos && leftPeg /= rightPeg)
