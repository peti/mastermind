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
  , completeGuess
  ) where

import Control.Monad.State.Strict (State, evalState, runState, state)
import qualified Mastermind.Inference.Computer as Computer
import qualified Mastermind.Inference.Human as Human
import Mastermind.Types

data Engine = Human | Exhaustive

data EngineViews a = EngineViews a a

forEngine :: Engine -> EngineViews a -> a
forEngine Human      (EngineViews human _) = human
forEngine Exhaustive (EngineViews _ exact) = exact

data Knowledge = Knowledge Human.Knowledge Computer.Knowledge

initialKnowledge :: Rules -> Knowledge
initialKnowledge rules = Knowledge (Human.initialKnowledge rules) (Computer.initialKnowledge rules)

history :: Knowledge -> History
history (Knowledge human _) = Human.history human

solutions :: Knowledge -> EngineViews PositionGrid
solutions (Knowledge human exact) = EngineViews (Human.solutions human) (Computer.solutions exact)

confirmedColors :: Engine -> Knowledge -> PegSet
confirmedColors Human      (Knowledge human _) = Human.confirmedColors human
confirmedColors Exhaustive (Knowledge _ exact) = Computer.confirmedColors exact

candidateCount :: Knowledge -> Int
candidateCount (Knowledge _ exact) = Computer.candidateCount exact

previewPositions :: Engine -> Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions Human      (Knowledge human _) = Human.previewPositions human
previewPositions Exhaustive (Knowledge _ exact) = Computer.previewPositions exact

-- Both engines see every scored round.
newRound :: Round -> State Knowledge (EngineViews PositionGrid)
newRound entry = state $ \(Knowledge human exact) ->
  let (humanGrid, humanNext) = runState (Human.newRound entry) human
      (exactGrid, exactNext) = runState (Computer.newRound entry) exact
  in (EngineViews humanGrid exactGrid, Knowledge humanNext exactNext)

makeGuess :: Engine -> Knowledge -> IO Guess
makeGuess Human      (Knowledge human _) = pure (evalState Human.makeGuess human)
makeGuess Exhaustive (Knowledge _ exact) = Computer.makeGuess exact

completeGuess :: Engine -> Knowledge -> PositionGrid -> IO (Maybe Guess)
completeGuess Human      (Knowledge human _) = Human.completeGuess human
completeGuess Exhaustive (Knowledge _ exact) = Computer.completeGuess exact
