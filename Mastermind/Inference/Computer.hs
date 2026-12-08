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
import qualified Mastermind.Types.ConfigSet as ConfigSet
import qualified Mastermind.Types.PegSet as PegSet
import System.Random (randomRIO)

validConfigs :: Rules -> History -> ConfigSet
validConfigs rules = foldr ConfigSet.filterMatching (configSpace rules)

data Knowledge = Knowledge
  { gameRules :: Rules
  , history :: History
  , candidates :: !ConfigSet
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

candidateGrid :: Int -> ConfigSet -> PositionGrid
candidateGrid positions = map (PegSet.fromList . sort) . foldl' addCandidate (replicate positions []) . ConfigSet.toList
  where
    addCandidate grid cfg = zipWith union grid (map pure (fromConfig cfg))

candidateCount :: Knowledge -> Int
candidateCount = ConfigSet.size . candidates

confirmedColors :: Knowledge -> PegSet
confirmedColors knowledge = case ConfigSet.toList (candidates knowledge) of
  [] -> PegSet.fromList []
  cfg:rest
    | arity rules == alphabetSize (alphabet rules) -> PegSet.fromList (sort (fromConfig cfg))
    | otherwise -> PegSet.fromList (sort (foldl' intersect (fromConfig cfg) (map fromConfig rest)))
  where
    rules = gameRules knowledge

-- Tentative placements restrict the surviving codes without updating the game.
previewPositions :: Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions knowledge grid
  | ConfigSet.size survivors == 0 = Nothing
  | otherwise = Just (candidateGrid (arity (gameRules knowledge)) survivors)
  where
    survivors = matchingCandidates knowledge grid

matchingCandidates :: Knowledge -> PositionGrid -> ConfigSet
matchingCandidates knowledge grid = ConfigSet.filter fits (candidates knowledge)
  where
    cells = map PegSet.toList grid
    fits cfg = length cells == arity (gameRules knowledge) && and (zipWith elem (fromConfig cfg) cells)

-- Every candidate already matches all earlier rounds. Apply only the new clue.
newRound :: Round -> InferenceEngine PositionGrid
newRound entry = do
  knowledge <- get
  let survivors = ConfigSet.filterMatching entry (candidates knowledge)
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

pickCandidate :: ConfigSet -> IO (Maybe Guess)
pickCandidate remaining
  | ConfigSet.size remaining == 0 = pure Nothing
  | otherwise = Just . ConfigSet.index remaining <$> randomRIO (0, ConfigSet.size remaining - 1)
