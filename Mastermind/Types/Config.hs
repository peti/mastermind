module Mastermind.Types.Config
  ( Config(..)
  , Guess
  , toConfig'
  , genConfig
  , configSpace
  , match
  ) where

import Combinatorics (variate)
import Data.List (delete, intersect, nub)
import Mastermind.Types.Peg
import Mastermind.Types.PegSet
import Mastermind.Types.Rules
import Mastermind.Types.Score
import System.Random (randomRIO)

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Read, Show)

type Guess = Config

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

configSpace :: Rules -> [Config]
configSpace rules = Config <$> variate (arity rules) (alphabet rules)

match :: Config -> Guess -> Score
match cfg x = Score hits colors
  where
    hits   = length (filter id (zipWith (==) (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)
