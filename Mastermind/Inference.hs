module Mastermind.Inference
  ( Knowledge
  , Engine(..)
  , EngineViews
  , forEngine
  , initialKnowledge
  , history
  , solutions
  , confirmedColors
  , candidateCount
  , previewPositions
  , newRound
  , makeGuess
  , randomGuess
  ) where

import Control.Monad.State.Strict (State, runState, state)
import qualified Mastermind.Inference.Computer as Computer
import qualified Mastermind.Inference.Human as Human
import Mastermind.Types

data Engine = Human | Exhaustive

data EngineViews a = EngineViews a a

forEngine :: Engine -> EngineViews a -> a
forEngine Human      (EngineViews human _) = human
forEngine Exhaustive (EngineViews _ exact) = exact

data Knowledge = Knowledge Human.Knowledge Computer.Knowledge

initialKnowledge :: Knowledge
initialKnowledge = Knowledge Human.initialKnowledge Computer.initialKnowledge

history :: Knowledge -> History
history (Knowledge human _) = Human.history human

solutions :: Knowledge -> EngineViews PositionGrid
solutions (Knowledge human exact) = EngineViews (Human.solutions human) (Computer.solutions exact)

confirmedColors :: Knowledge -> PegSet
confirmedColors (Knowledge human _) = Human.confirmedColors human

candidateCount :: Knowledge -> Int
candidateCount (Knowledge _ exact) = Computer.candidateCount exact

previewPositions :: Engine -> Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions Human      (Knowledge human _) = Human.previewPositions human
previewPositions Exhaustive (Knowledge _ exact) = Computer.previewPositions exact

-- Both engines see every scored round. The human engine drives play.
newRound :: Round -> State Knowledge (EngineViews PositionGrid)
newRound entry = state $ \(Knowledge human exact) ->
  let (humanGrid, humanNext) = runState (Human.newRound entry) human
      (exactGrid, exactNext) = runState (Computer.newRound entry) exact
  in (EngineViews humanGrid exactGrid, Knowledge humanNext exactNext)

makeGuess :: State Knowledge Guess
makeGuess = state $ \(Knowledge human exact) ->
  let (guess, updated) = runState Human.makeGuess human
  in (guess, Knowledge updated exact)

randomGuess :: Knowledge -> IO Guess
randomGuess (Knowledge _ exact) = Computer.randomGuess exact
