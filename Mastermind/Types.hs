module Mastermind.Types where

import Data.List (intersect, nub)
import Data.String (IsString(..))
import System.Random (randomRIO)

type Peg = Char
type PegSet = [Peg]

alphabet :: PegSet
alphabet = "0123456789"

arity :: Int
arity = 5

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Read, Show)

toConfig :: [Peg] -> Config
toConfig = either error id . toConfig'

toConfig' :: [Peg] -> Either String Config
toConfig' xs
  | length xs /= arity             = Left "toConfig: incorrect number of digits"
  | nub xs /= xs                   = Left "toConfig: duplicate digits"
  | not (all (`elem` alphabet) xs) = Left "toConfig: invalid digits"
  | otherwise                      = Right (Config xs)

instance IsString Config where
  fromString = toConfig

genConfig :: IO Config
genConfig = genConfig' arity []

genConfig' :: Int -> [Int] -> IO Config
genConfig' 0 is = return (toConfig (map (alphabet !!) (reverse is)))
genConfig' n is = do i <- randomRIO (0, length alphabet - 1)
                     if i `elem` is
                       then genConfig' n is
                       else genConfig' (n-1) (i:is)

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

unambiguous :: PositionGrid -> Maybe Config
unambiguous grid = do
  pegs <- traverse onlyPeg grid
  either (const Nothing) Just (toConfig' pegs)
  where
    onlyPeg [peg] = Just peg
    onlyPeg _     = Nothing

compatible :: Placement -> Placement -> Bool
compatible left@(leftPos, leftPeg) right@(rightPos, rightPeg) =
  left == right || (leftPos /= rightPos && leftPeg /= rightPeg)
