module Main ( main ) where

import Control.Monad
import Control.Monad.State.Strict (evalState, runState)
import Data.Maybe (isNothing)
import Mastermind.Inference
import Mastermind.Terminal
import Mastermind.Types
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
import Text.Printf

data AutoMode = AutoNone | AutoColors | AutoAll
  deriving (Eq)

data Options = Options { autoMode :: AutoMode, showHints :: Bool }

parseOptions :: [String] -> Either String Options
parseOptions = foldM parse (Options AutoColors False)
  where
    parse options arg = case arg of
      "--auto"        -> Right options { autoMode = AutoAll }
      "--auto=all"    -> Right options { autoMode = AutoAll }
      "--auto=colors" -> Right options { autoMode = AutoColors }
      "--auto=none"   -> Right options { autoMode = AutoNone }
      "--manual"      -> Right options { autoMode = AutoNone }
      "--hints"       -> Right options { showHints = True }
      "--hints=yes"   -> Right options { showHints = True }
      "--hints=no"    -> Right options { showHints = False }
      _ -> Left ("Invalid option " ++ show arg ++ "\nUsage: master-mind [--auto[=none|colors|all] | --manual] [--hints[=yes|no]]")

main :: IO ()
main = do
  options <- getArgs >>= either die pure . parseOptions
  cfg <- genConfig
  let session prompt = playRounds cfg (autoMode options) prompt (\_ _ -> pure ()) [] initialKnowledge
  terminalResult <- if autoMode options == AutoAll
    then Just <$> session (\_ _ _ _ -> pure Nothing)
    else withTerminal $ \terminal -> session (readGuess terminal (showHints options))
  case terminalResult of
    Just (scored, final) ->
      forM_ (reverse scored) (putStrLn . formatHistoryRound (concat (solutions final)))
    Nothing -> do
      printf "I picked %d digits out of %s without repetition.\n" arity alphabet
      void (playRounds cfg (autoMode options) (\_ _ _ _ -> readLineGuess) printRound [] initialKnowledge)

playRounds :: Config -> AutoMode -> (Guess -> PegSet -> [ScoredRound] -> PositionGrid -> IO (Maybe Guess))
           -> (ScoredRound -> Maybe (PegSet, History) -> IO ()) -> [ScoredRound]
           -> Knowledge -> IO ([ScoredRound], Knowledge)
playRounds cfg mode prompt report scored knowledge =
  case unambiguous (solutions knowledge) of
    Just _ -> pure (scored, knowledge)
    Nothing -> do
      let colors = knownColors (phase knowledge)
          automated = mode == AutoAll || (mode == AutoColors && isNothing colors)
          requiredColors = case phase knowledge of
            DiscoverColors partial -> present partial
            ResolvePositions pegs -> pegs
          suggestion = evalState makeGuess knowledge
      guess <- if automated then pure (Just suggestion)
                            else prompt suggestion requiredColors scored (solutions knowledge)
      case guess of
        Nothing -> pure (scored, knowledge)
        Just submitted -> do
          let entry = (submitted, match cfg submitted)
              (grid, updated) = runState (newRound entry) knowledge
              snapshot = (entry, grid)
              discovered = if isNothing colors
                           then fmap (\pegs -> (pegs, history updated)) (knownColors (phase updated))
                           else Nothing
          report snapshot discovered
          playRounds cfg mode prompt report (snapshot : scored) updated
  where
    knownColors (DiscoverColors _) = Nothing
    knownColors (ResolvePositions pegs) = Just pegs

readLineGuess :: IO (Maybe Guess)
readLineGuess = do
  putStr "guess> " >> hFlush stdout
  done <- isEOF
  if done then pure Nothing else do
    line <- getLine
    case words line of
      []    -> readLineGuess
      (w:_) -> case toConfig' w of
        Left err -> printf "*** %s\n" err >> readLineGuess
        Right guess -> pure (Just guess)

printRound :: ScoredRound -> Maybe (PegSet, History) -> IO ()
printRound snapshot discovered = do
  putStrLn (formatRound snapshot)
  forM_ discovered (uncurry printHistory)

printHistory :: PegSet -> History -> IO ()
printHistory pegs hst =
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (maskWrongPegs pegs guess) (nPos feedback) (nPegs feedback)
