module Main ( main ) where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.State.Strict
import Mastermind.Inference
import Mastermind.Terminal
import Mastermind.Types
import System.IO
import System.Random
import Text.Printf

genConfig :: MonadIO m => m Config
genConfig = genConfig' arity []

genConfig' :: MonadIO m => Int -> [Int] -> m Config
genConfig' 0 is = return (toConfig (map (alphabet !!) (reverse is)))
genConfig' n is = do i <- liftIO (randomRIO (0, length alphabet - 1))
                     if (i `elem` is)
                       then genConfig' n is
                       else genConfig' (n-1) (i:is)

main :: IO ()
main = do
  cfg <- genConfig
  let silent = const (pure ())
  terminalResult <- withCurses $ flip runStateT initialKnowledge $ do
    scored <- discover cfg silent []
    manualRounds cfg readGuess silent scored
  case terminalResult of
    Just (scored, final) ->
      forM_ (reverse scored) (putStrLn . formatHistoryRound (concat (solutions final)))
    Nothing -> do
      printf "I picked %d digits out of %s without repetition.\n" arity alphabet
      flip evalStateT initialKnowledge $ do
        scored <- discover cfg printRound []
        knowledge <- get
        case phase knowledge of
          ResolvePositions pegs -> printHistory pegs (history knowledge)
          DiscoverColors _ -> pure ()
        void (manualRounds cfg (\_ _ -> readLineGuess) printRound scored)

discover :: Config -> (ScoredRound -> IO ()) -> [ScoredRound] -> InferenceEngine IO [ScoredRound]
discover cfg report scored = do
  guess <- makeGuess
  let entry = (guess, match cfg guess)
  grid <- newRound entry
  let snapshot = (entry, grid)
  liftIO (report snapshot)
  currentPhase <- gets phase
  case currentPhase of
    DiscoverColors _ -> discover cfg report (snapshot : scored)
    ResolvePositions _ -> pure (snapshot : scored)

manualRounds :: Config -> ([ScoredRound] -> PositionGrid -> IO (Maybe Guess))
             -> (ScoredRound -> IO ()) -> [ScoredRound] -> InferenceEngine IO [ScoredRound]
manualRounds cfg prompt report scored = do
  gridBefore <- gets solutions
  case unambiguous gridBefore of
    Just _ -> pure scored
    Nothing -> do
      guess <- liftIO (prompt scored gridBefore)
      case guess of
        Nothing -> pure scored
        Just submitted -> do
          let entry = (submitted, match cfg submitted)
          grid <- newRound entry
          let snapshot = (entry, grid)
          liftIO (report snapshot)
          manualRounds cfg prompt report (snapshot : scored)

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

printRound :: ScoredRound -> IO ()
printRound = putStrLn . formatRound

printHistory :: MonadIO m => PegSet -> History -> m ()
printHistory pegs hst = liftIO $
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (maskWrongPegs pegs guess) (nPos feedback) (nPegs feedback)
