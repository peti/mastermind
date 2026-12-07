{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
module Main ( main ) where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.RWS
import Control.Monad.State.Strict
import Data.List
import Data.Maybe
import Mastermind.Inference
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
  printf "I picked %d digits out of %s without repetition.\n" arity alphabet
  cfg <- genConfig
  void (runStateT (main' cfg) initialKnowledge)

main' :: MonadIO m =>  Config -> InferenceEngine m ()
main' cfg = do
  seekColors1 <- discoveringColors
  guess <- if seekColors1 then makeGuess else readGuess
  let m = match cfg guess
  s <- newRound (guess, m)
  seekColors2 <- discoveringColors
  liftIO (printf "%s    %d / %d    %s\n" (fromConfig guess) (nPos m) (nPegs m) (prettyGrid s))
  when (seekColors1 && not seekColors2) $
    gets history >>= printHistory (foldr union [] s)
  when (isNothing (unambiguous s)) (main' cfg)

discoveringColors :: Monad m => InferenceEngine m Bool
discoveringColors = do st <- gets phase
                       case st of
                         DiscoverColors _ -> pure True
                         _                -> pure False

readGuess :: MonadIO m => m Guess
readGuess = do
  l <- liftIO (putStr "guess> " >> hFlush stdout >> getLine)
  case words l of
    []    -> readGuess
    (w:_) -> case toConfig' w of
      Left err -> liftIO (printf "*** %s\n" err) >> readGuess
      Right guess -> pure guess

printHistory :: MonadIO m => PegSet -> History -> m ()
printHistory pegs hst = do
  let maskWrongPegs peg = if peg `elem` pegs then peg else '_'
  liftIO $
    forM_ (reverse hst) $ \(guess, feedback) -> do
      printf "%s    [%d/%d]\n" (map maskWrongPegs (fromConfig guess)) (nPos feedback) (nPegs feedback)

prettyGrid :: PositionGrid -> String
prettyGrid = intercalate "  "
