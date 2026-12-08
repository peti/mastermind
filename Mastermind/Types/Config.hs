module Mastermind.Types.Config
  ( Config(..)
  , Guess
  , toConfig'
  , parseConfig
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
  deriving (Eq, Ord, Show)

type Guess = Config

toConfig' :: Rules -> [Peg] -> Either String Config
toConfig' rules pegs = do
  checkShape rules pegs
  if any (`notElem` alphabetPegs (alphabet rules)) pegs
    then Left "Use only pegs from the configured alphabet."
    else Right (Config pegs)

-- Check the shape first so that errors match toConfig'.
parseConfig :: Rules -> String -> Either String Config
parseConfig rules chars = do
  checkShape rules chars
  Config <$> traverse (makePeg (alphabet rules)) chars

checkShape :: Eq a => Rules -> [a] -> Either String ()
checkShape rules xs
  | length xs /= arity rules = Left ("Expected " ++ show (arity rules) ++ " pegs.")
  | nub xs /= xs = Left "Use each peg only once."
  | otherwise = Right ()

genConfig :: Rules -> IO Config
genConfig rules = Config <$> genConfig' (arity rules) (alphabetPegs (alphabet rules))

genConfig' :: Int -> PegSet -> IO PegSet
genConfig' 0 _ = pure []
genConfig' n pegs = do
  index <- randomRIO (0, length pegs - 1)
  let peg = pegs !! index
  (peg :) <$> genConfig' (n - 1) (delete peg pegs)

configSpace :: Rules -> [Config]
configSpace rules = Config <$> variate (arity rules) (alphabetPegs (alphabet rules))

match :: Config -> Guess -> Score
match cfg x = Score hits colors
  where
    hits   = length (filter id (zipWith (==) (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)
