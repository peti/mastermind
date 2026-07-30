module Main ( main ) where

import Combinatorics
import Control.Monad
import Data.List
import Data.String
import System.IO
import System.Random
import Text.Printf

type Peg = Char

arity :: Int
arity = 5

alphabet :: [Peg]
alphabet = "0123456789"

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Show)

toConfig :: [Peg] -> Config
toConfig = either error id . toConfig'

toConfig' :: [Peg] -> Either String Config
toConfig' xs
  | length xs /= arity             = Left "toConfig: incorrect number of digits"
  | nub xs /= xs                   = Left "toConfig: duplicate digits"
  | not (all (`elem` alphabet) xs) = Left "toConfig: invalid digits"
  | otherwise                      = Right (Config xs)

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

data Match = Match { hit :: !Int, color :: !Int }   -- perfect hits first, then color hits that miss position
  deriving (Eq, Show)

match :: Config -> Guess -> Match
match cfg x = Match hits (colors - hits)
  where
    hits   = length (filter (uncurry (==)) (zip (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)

configSpace :: [Config]
configSpace = toConfig <$> variate arity alphabet

validConfigs :: [(Guess, Match)] -> [Config]
validConfigs history = [ cfg | cfg <- configSpace, isValid cfg ]
  where
    isValid :: Config -> Bool
    isValid cfg = and [ match cfg guess == m | (guess, m) <- history ]

main :: IO ()
main = do
  printf "I picked %d digits out of %s without repetition.\n" arity alphabet
  genConfig >>= main' []

main' :: [(Config, Match)] -> Config -> IO ()
main' history' cfg = do
  putStr "guess> " >> hFlush stdout
  x' <- getLine
  case toConfig' (take arity x') of
    Left err -> printf "*** %s\n" err >> main' history' cfg
    Right x -> do
      let m       = match cfg x
          history = (x, m) : history'
          space   = validConfigs history
      printf "%s    %d / %d    (%d possible solutions)\n" (fromConfig x) (hit m) (color m) (length space)
      when (hit m < arity) (main' history cfg)
