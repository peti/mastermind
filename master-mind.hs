{-# LANGUAGE TypeOperators #-}

module Main ( main ) where

import Combinatorics
import Control.Monad
import Control.Monad.Except
import Control.Monad.RWS
import Data.List
import Data.String
import System.IO
import System.Random
import Text.Printf

type Peg = Char

alphabet :: [Peg]
alphabet = "0123456789"

arity :: Int
arity = 5

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Read, Show)

toConfig :: [Peg] -> Config
toConfig = either error id . toConfig'

toConfig' :: (MonadError e m, e ~ String) => [Peg] -> m Config
toConfig' xs
  | length xs /= arity             = throwError "toConfig: incorrect number of digits"
  | nub xs /= xs                   = throwError "toConfig: duplicate digits"
  | not (all (`elem` alphabet) xs) = throwError "toConfig: invalid digits"
  | otherwise                      = pure (Config xs)

genConfig :: IO Config
genConfig = genConfig' arity []

genConfig' :: Int -> [Int] -> IO Config
genConfig' 0 is = return (toConfig (map (alphabet !!) (reverse is)))
genConfig' n is = do i <- randomRIO (0, length alphabet - 1)
                     if (i `elem` is)
                       then genConfig' n is
                       else genConfig' (n-1) (i:is)

instance IsString Config where
  fromString = toConfig

type Guess = Config

type Round = (Guess, Match)

type History = [Round]

data Match = Match { nPos :: !Int   -- | correctly positioned pegs
                   , nPegs :: !Int  -- | correctly colored pegs
                   }
  deriving (Eq, Ord, Show)

match :: Config -> Guess -> Match
match cfg x = Match hits colors
  where
    hits   = length (filter id (zipWith (==) (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)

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
  genConfig >>= main' []

main' :: History -> Config -> IO ()
main' history' cfg = do
  putStr "guess> " >> hFlush stdout
  l <- getLine
  case words l of
    []    -> main' history' cfg
    (w:_) -> case toConfig' w of
               Left err -> printf "*** %s\n" err >> main' history' cfg
               Right x -> do
                 let m       = match cfg x
                     history = (x, m) : history'
                     space   = validConfigs history
                 printf "%s    %d / %d    (%d possible solutions)\n" (fromConfig x) (nPos m) (nPegs m) (length space)
                 printHistory history
                 when (nPos m < arity) (main' history cfg)

firstTimeAllColors :: History -> Bool
firstTimeAllColors h
  | ((_,m):hs) <- h, nPegs m == arity
  , all (< arity) [ nPegs m' | (_,m') <- hs ]
              = True
  | otherwise = False

printHistory :: History -> IO ()
printHistory history
  | (cfg:_) <- [ guess | (guess, m) <- history, nPegs m == arity ]
    = let pegs = sort (fromConfig cfg)
          maskWrongPegs p = if p `elem` pegs then p else '_'
          initial = replicate arity pegs
          possible = foldr (zipWith delete) initial [ fromConfig c | (c,m) <- history, nPos m == 0 ]
          hits = [ fromConfig guess | (guess, m) <- history, nPegs m > 0, nPos m == nPegs m ]
          committedPegs = foldr union [] hits `intersect` pegs
          commit p
            | p `elem` pegs = const [p]
            | otherwise     = flip (\\) committedPegs
          committed = foldr (zipWith commit) initial hits
      in
        do when (firstTimeAllColors history) $
             forM_ (sortOn snd history) $ \(guess,m) ->
               printf "%s    [%d/%d]\n" (map maskWrongPegs (fromConfig guess)) (nPos m) (nPegs m)
           printf "\t\t%s\n" (intercalate "    " (zipWith intersect possible committed))
  | otherwise = return ()



-- -- Config {fromConfig = "51823"}
-- sampleHistory :: [(Config, Match)]
-- sampleHistory = [ (Config {fromConfig = "51238"}, Match {nPos = 2, nPegs = 5})
--                 , (Config {fromConfig = "45128"}, Match {nPos = 1, nPegs = 4})
--                 , (Config {fromConfig = "34517"}, Match {nPos = 0, nPegs = 3})
--                 , (Config {fromConfig = "23456"}, Match {nPos = 0, nPegs = 3})
--                 , (Config {fromConfig = "12345"}, Match {nPos = 0, nPegs = 4})
--                 , (Config {fromConfig = "01423"}, Match {nPos = 3, nPegs = 3})
--                 ]

--------------------------------------------------------------------------------

type PegSet = [Peg]
type KnownPegs = PegSet
type UnknownPegs = PegSet

data State = State { known :: PegSet
                   , lastGuess :: Config
                   , lastMatch :: Match
                   , lastStep :: Strategy
                   }
  deriving (Eq, Show)

type Player a = RWS Config History State a

runPlayer :: Player a -> (a, State, History)
runPlayer f = runRWS f cfg st
  where
    cfg = toConfig "90635"
    st  = State [] guess (match cfg guess) Initial
    guess = toConfig (take arity alphabet)

data Strategy = Initial
              | Swap PegSet Peg Peg
  deriving (Show, Eq)

-- play :: UnknownPegs -> KnownPegs -> History -> Strategy -> Strategy
-- play _ _ [] _ = Initial
--
-- play unknown known history@((g,m):_) Initial
--   | nPegs m < arity
--   , (u:_) <- fromConfig g `intersect` unknown
--   , (c:_) <- unknown \\ fromConfig g
--     = Swap g u c
--   | otherwise = error $ show (unknown,known,history)
--
-- play unknown known history strategy = error $ show (unknown,known,history,strategy)
--
-- foo = let cfg =
--           s1         = play alphabet [] [] undefined
--           r1@(g1,m1) = eval cfg s1
--           s2         = play alphabet [] [r1] s1
--           r2@(g2,m2) = eval cfg s2
--           s3         = play alphabet [] [r2,r1] s2
--           r3@(g3,m3) = eval cfg s3
--       in
--         s3
--
-- eval :: Config -> Strategy -> Round
-- eval cfg Initial = (guess, match cfg guess) where guess = toConfig (take arity alphabet)
--
-- eval cfg (Swap g u c) = (guess, match cfg guess)
--   where
--     guess = toConfig (map f (fromConfig g))
--     f x = if x == u then c else x
