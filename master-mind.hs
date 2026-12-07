module Main ( main ) where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.State.Strict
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
  let session = runStateT (playRounds cfg (autoMode options) (readGuess (showHints options))
                                      (\_ _ -> pure ()) []) initialKnowledge
  terminalResult <- if autoMode options == AutoAll then Just <$> session else withCurses session
  case terminalResult of
    Just (scored, final) ->
      forM_ (reverse scored) (putStrLn . formatHistoryRound (concat (solutions final)))
    Nothing -> do
      printf "I picked %d digits out of %s without repetition.\n" arity alphabet
      void (evalStateT (playRounds cfg (autoMode options) (\_ _ _ -> readLineGuess) printRound [])
                       initialKnowledge)

playRounds :: Config -> AutoMode -> (Maybe PegSet -> [ScoredRound] -> PositionGrid -> IO (Maybe Guess))
           -> (ScoredRound -> Maybe (PegSet, History) -> IO ()) -> [ScoredRound]
           -> InferenceEngine IO [ScoredRound]
playRounds cfg mode prompt report scored = do
  gridBefore <- gets solutions
  case unambiguous gridBefore of
    Just _ -> pure scored
    Nothing -> do
      colors <- gets (knownColors . phase)
      let automated = mode == AutoAll || (mode == AutoColors && isNothing colors)
      guess <- if automated then Just <$> makeGuess else liftIO (prompt colors scored gridBefore)
      case guess of
        Nothing -> pure scored
        Just submitted -> do
          let entry = (submitted, match cfg submitted)
          grid <- newRound entry
          updated <- get
          let snapshot = (entry, grid)
              discovered = if isNothing colors
                           then fmap (\pegs -> (pegs, history updated)) (knownColors (phase updated))
                           else Nothing
          liftIO (report snapshot discovered)
          playRounds cfg mode prompt report (snapshot : scored)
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

printHistory :: MonadIO m => PegSet -> History -> m ()
printHistory pegs hst = liftIO $
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (maskWrongPegs pegs guess) (nPos feedback) (nPegs feedback)
