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
  , completeGuess
  , configSpace
  , validConfigs
  ) where

import Control.Monad.State.Strict (State, get, put)
import Data.List (intersect, sort, union)
import Data.Maybe (fromMaybe)
import Mastermind.Types
import qualified Mastermind.Types.PegSet as PegSet
import System.Random (randomRIO)

validConfigs :: Rules -> History -> [Config]
validConfigs rules hst = filter (\cfg -> all (matchesRound cfg) hst) (configSpace rules)

matchesRound :: Config -> Round -> Bool
matchesRound cfg (guess, score) = match cfg guess == score

data Knowledge = Knowledge
  { gameRules :: Rules
  , history :: History
  , candidates :: [Config]
  }
  deriving (Show)

type InferenceEngine = State Knowledge

initialKnowledge :: Rules -> Knowledge
initialKnowledge rules = Knowledge rules [] (configSpace rules)

solutions :: Knowledge -> PositionGrid
solutions knowledge
  | null (history knowledge) = replicate (arity rules) (PegSet.fromList (sort (alphabetPegs (alphabet rules))))
  | otherwise = candidateGrid (arity rules) (candidates knowledge)
  where
    rules = gameRules knowledge

candidateGrid :: Int -> [Config] -> PositionGrid
candidateGrid positions = map (PegSet.fromList . sort) . foldl' addCandidate (replicate positions [])
  where
    addCandidate grid cfg = zipWith union grid (map pure (fromConfig cfg))

candidateCount :: Knowledge -> Int
candidateCount = length . candidates

confirmedColors :: Knowledge -> PegSet
confirmedColors knowledge = case candidates knowledge of
  [] -> PegSet.fromList []
  cfg:rest
    | arity rules == alphabetSize (alphabet rules) -> PegSet.fromList (sort (fromConfig cfg))
    | otherwise -> PegSet.fromList (sort (foldl' intersect (fromConfig cfg) (map fromConfig rest)))
  where
    rules = gameRules knowledge

-- Tentative placements restrict the surviving codes without updating the game.
previewPositions :: Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions knowledge grid = case matchingCandidates knowledge grid of
  [] -> Nothing
  survivors -> Just (candidateGrid (arity (gameRules knowledge)) survivors)

matchingCandidates :: Knowledge -> PositionGrid -> [Config]
matchingCandidates knowledge grid = filter fits (candidates knowledge)
  where
    cells = map PegSet.toList grid
    fits cfg = length cells == arity (gameRules knowledge) && and (zipWith elem (fromConfig cfg) cells)

-- Every candidate already matches all earlier rounds. Apply only the new clue.
newRound :: Round -> InferenceEngine PositionGrid
newRound entry = do
  knowledge <- get
  let survivors = filter (`matchesRound` entry) (candidates knowledge)
      updated = knowledge { history = entry : history knowledge, candidates = survivors }
  put updated
  pure (solutions updated)

-- Each surviving guess is consistent with the entire history. In an unsolved
-- game, scoring one either solves the game or rules out at least that guess.
makeGuess :: Knowledge -> IO Guess
makeGuess knowledge =
  fromMaybe (error "makeGuess: no configuration matches the scored history")
    <$> pickCandidate (candidates knowledge)

completeGuess :: Knowledge -> PositionGrid -> IO (Maybe Guess)
completeGuess knowledge = pickCandidate . matchingCandidates knowledge

pickCandidate :: [Config] -> IO (Maybe Guess)
pickCandidate [] = pure Nothing
pickCandidate remaining = do
  index <- randomRIO (0, length remaining - 1)
  pure (Just (remaining !! index))
