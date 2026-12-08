module Mastermind.Inference.Computer
  ( Knowledge
  , InferenceEngine
  , initialKnowledge
  , history
  , solutions
  , confirmedColors
  , candidateCount
  , previewPositions
  , unambiguous
  , newRound
  , makeGuess
  , randomGuess
  , configSpace
  , validConfigs
  ) where

import Combinatorics (variate)
import Control.Monad.State.Strict (State, get, gets, put)
import Data.List (intersect, sort, union)
import Mastermind.Types
import System.Random (randomRIO)

configSpace :: [Config]
configSpace = toConfig <$> variate arity alphabet

validConfigs :: History -> [Config]
validConfigs hst = filter (\cfg -> all (matchesRound cfg) hst) configSpace

matchesRound :: Config -> Round -> Bool
matchesRound cfg (guess, score) = match cfg guess == score

data Knowledge = Knowledge
  { history :: History
  , candidates :: [Config]
  }
  deriving (Show)

type InferenceEngine = State Knowledge

initialKnowledge :: Knowledge
initialKnowledge = Knowledge [] configSpace

solutions :: Knowledge -> PositionGrid
solutions = candidateGrid . candidates

candidateGrid :: [Config] -> PositionGrid
candidateGrid = map sort . foldl' addCandidate (replicate arity [])
  where
    addCandidate grid cfg = zipWith union grid (map pure (fromConfig cfg))

candidateCount :: Knowledge -> Int
candidateCount = length . candidates

confirmedColors :: Knowledge -> PegSet
confirmedColors knowledge = case candidates knowledge of
  [] -> []
  cfg:rest -> sort (foldl' intersect (fromConfig cfg) (map fromConfig rest))

-- Tentative placements restrict the surviving codes without updating the game.
previewPositions :: Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions knowledge grid = case filter fits (candidates knowledge) of
  [] -> Nothing
  survivors -> Just (candidateGrid survivors)
  where
    fits cfg = length grid == arity && and (zipWith elem (fromConfig cfg) grid)

-- Every candidate already matches all earlier rounds. Apply only the new clue.
newRound :: Round -> InferenceEngine PositionGrid
newRound entry = do
  knowledge <- get
  let survivors = filter (`matchesRound` entry) (candidates knowledge)
      updated = Knowledge (entry : history knowledge) survivors
  put updated
  pure (solutions updated)

-- Each surviving guess is consistent with the entire history. In an unsolved
-- game, scoring one either solves the game or rules out at least that guess.
makeGuess :: InferenceEngine Guess
makeGuess = do
  remaining <- gets candidates
  case remaining of
    cfg:_ -> pure cfg
    []    -> error "makeGuess: no configuration matches the scored history"

randomGuess :: Knowledge -> IO Guess
randomGuess knowledge = case candidateCount knowledge of
  0 -> error "randomGuess: no configuration matches the scored history"
  n -> (candidates knowledge !!) <$> randomRIO (0, n - 1)
