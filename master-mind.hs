module Main ( main ) where

import Combinatorics
import Control.Exception
import Control.Monad
import Control.Monad.RWS
import Control.Monad.State.Strict
import Data.List
import Data.Maybe
import Data.Ord (comparing)
import Mastermind.Inference
import Mastermind.Types
import System.IO
import System.Random
import Text.Printf

genConfig :: IO Config
genConfig = genConfig' arity []

genConfig' :: Int -> [Int] -> IO Config
genConfig' 0 is = return (toConfig (map (alphabet !!) (reverse is)))
genConfig' n is = do i <- randomRIO (0, length alphabet - 1)
                     if (i `elem` is)
                       then genConfig' n is
                       else genConfig' (n-1) (i:is)

configSpace :: [Config]
configSpace = toConfig <$> variate arity alphabet

validConfigs :: History -> [Config]
validConfigs history = [ cfg | cfg <- configSpace, isValid cfg ]
  where
    isValid :: Config -> Bool
    isValid cfg = and [ match cfg guess == m | (guess, m) <- history ]

main :: IO ()
main = do
  printf "I picked %d digits out of %s without repetition.\n" arity alphabet
  cfg <- genConfig
  main' cfg initialKnowledge

main' :: Config -> Knowledge -> IO ()
main' cfg st = do
  let guess    = evalState makeGuess st
      m        = match cfg guess
      r        = (guess, m)
      (s, st') = runState (newRound r) st
  printf "%s    %d / %d    %s\n" (fromConfig guess) (nPos m) (nPegs m) (show s)
  case (phase st, phase st') of
    (DiscoverColors _, DiscoverColors _) -> pure ()
    (DiscoverColors _, _)                -> printHistory (foldr union [] s) s (history st')
    _                                    -> pure ()
  when (isNothing (unambiguous s)) (main' cfg st')


printHistory :: PegSet -> PositionGrid -> History -> IO ()
printHistory pegs grid history = do
  let maskWrongPegs peg = if peg `elem` pegs then peg else '_'
  forM_ (reverse history) $ \roundEntry@(guess, feedback) -> do
    let remaining = remainingHits grid roundEntry
        note = if remaining < nPos feedback
               then printf "    (%d still to place)" remaining
               else ""
    printf "%s    [%d/%d]%s\n" (map maskWrongPegs (fromConfig guess)) (nPos feedback) (nPegs feedback) (note :: String)

printPossibleSolutions :: PositionGrid -> IO ()
printPossibleSolutions grid = printf "\t\t%s\n" (intercalate "    " grid)
