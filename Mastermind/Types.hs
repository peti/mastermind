module Mastermind.Types where

import Combinatorics
import Control.Monad.IO.Class (MonadIO, liftIO)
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

genConfig :: MonadIO m => m Config
genConfig = genConfig' arity []

genConfig' :: MonadIO m => Int -> [Int] -> m Config
genConfig' 0 is = return (toConfig (map (alphabet !!) (reverse is)))
genConfig' n is = do i <- liftIO (randomRIO (0, length alphabet - 1))
                     if (i `elem` is)
                       then genConfig' n is
                       else genConfig' (n-1) (i:is)

configSpace :: [Config]
configSpace = toConfig <$> variate arity alphabet

validConfigs :: History -> [Config]
validConfigs hst = [ cfg | cfg <- configSpace, isValid cfg ]
  where
    isValid :: Config -> Bool
    isValid cfg = and [ match cfg guess == m | (guess, m) <- hst ]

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
