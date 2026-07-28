{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}

import Control.Exception ( assert )
import Control.Monad
import Data.List
import Data.String
import System.Random

type Peg = Char

arity :: Int
arity = 5

alphabet :: [Peg]
alphabet = "123456789"

newtype Config = Config { fromConfig :: [Peg] }
  deriving (Eq, Ord, Show)

toConfig :: [Peg] -> Config
toConfig xs = assert (length xs == arity) $
              assert (nub xs == xs) $
              assert (all (`elem` alphabet) xs) $
                Config xs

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

data Match = Match { hit :: Int, color :: Int }   -- perfect hits first, then color hits that miss position
  deriving (Eq, Show)

match :: Config -> Guess -> Match
match cfg x = Match hits (colors - hits)
  where
    hits   = length (filter (uncurry (==)) (zip (fromConfig cfg) (fromConfig x)))
    colors = length (fromConfig cfg `intersect` fromConfig x)

main :: IO ()
main = genConfig >>= main'
  where
    main' cfg = do x <- fmap toConfig getLine
                   let m = match cfg x
                   print m
                   when (hit m < arity) (main' cfg)
