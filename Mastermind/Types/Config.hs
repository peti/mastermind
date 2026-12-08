module Mastermind.Types.Config
  ( Config
  , Guess
  , fromConfig
  , unsafeToConfig
  , toConfig'
  , parseConfig
  , genConfig
  , configSpace
  , match
  ) where

import Combinatorics (variate)
import Data.ByteString.Short (ShortByteString, index, pack, unpack)
import qualified Data.ByteString.Short as Short
import Data.List (delete, nub)
import Mastermind.Types.Peg
import Mastermind.Types.Rules
import Mastermind.Types.Score
import System.Random (randomRIO)

-- The ASCII codes of the pegs, one byte per position. The constructor is
-- not exported, so every Config went through one of the functions below.
newtype Config = Config ShortByteString
  deriving (Eq, Ord)

-- Render configurations like the strings of their pegs.
instance Show Config where
  showsPrec d = showsPrec d . fromConfig

fromConfig :: Config -> [Peg]
fromConfig (Config bytes) = map unsafeToPeg (unpack bytes)

-- Trust the caller that the pegs are distinct, come from the alphabet in
-- use, and fill every position. Meant for guesses that are valid by
-- construction, such as permutations of an earlier guess.
unsafeToConfig :: [Peg] -> Config
unsafeToConfig = Config . pack . map fromPeg

type Guess = Config

toConfig' :: Rules -> [Peg] -> Either String Config
toConfig' rules pegs = do
  checkShape rules pegs
  if any (`notElem` alphabetPegs (alphabet rules)) pegs
    then Left "Use only pegs from the configured alphabet."
    else Right (unsafeToConfig pegs)

-- Check the shape first so that errors match toConfig'.
parseConfig :: Rules -> String -> Either String Config
parseConfig rules chars = do
  checkShape rules chars
  unsafeToConfig <$> traverse (makePeg (alphabet rules)) chars

checkShape :: Eq a => Rules -> [a] -> Either String ()
checkShape rules xs
  | length xs /= arity rules = Left ("Expected " ++ show (arity rules) ++ " pegs.")
  | nub xs /= xs = Left "Use each peg only once."
  | otherwise = Right ()

genConfig :: Rules -> IO Config
genConfig rules = unsafeToConfig <$> genConfig' (arity rules) (alphabetPegs (alphabet rules))

genConfig' :: Int -> [Peg] -> IO [Peg]
genConfig' 0 _ = pure []
genConfig' n pegs = do
  choice <- randomRIO (0, length pegs - 1)
  let peg = pegs !! choice
  (peg :) <$> genConfig' (n - 1) (delete peg pegs)

configSpace :: Rules -> [Config]
configSpace rules = unsafeToConfig <$> variate (arity rules) (alphabetPegs (alphabet rules))

-- Work on the bytes directly: the exhaustive engine scores every candidate.
match :: Config -> Guess -> Score
match (Config cfg) (Config x) = Score hits colors
  where
    positions = [0 .. Short.length cfg - 1]
    hits   = length [ () | i <- positions, index cfg i == index x i ]
    colors = length [ () | i <- positions, index cfg i `Short.elem` x ]
