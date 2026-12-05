{-# LANGUAGE TypeOperators #-}

module Main ( main ) where

import Combinatorics
import Control.Monad
import Control.Monad.Except
import Control.Monad.RWS
import Data.List
import Data.Ord (comparing)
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
                 when (nPos m < arity) $ do
                   when (firstTimeAllColors history) (printHistory history)
                   printPossibleSolutions history
                   main' history cfg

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
        do forM_ (sortOn snd history) $ \(guess,m) ->
             printf "%s    [%d/%d]\n" (map maskWrongPegs (fromConfig guess)) (nPos m) (nPegs m)
  | otherwise = return ()

printPossibleSolutions :: History -> IO ()
printPossibleSolutions history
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
        do printf "\t\t%s\n" (intercalate "    " (zipWith intersect possible committed))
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
type Matcher = Guess -> Match

data State = State { known :: KnownPegs
                   , unknown :: UnknownPegs
                   , lastGuess :: Config
                   , lastMatch :: Match
                   , triedPositions :: [PegSet]
                   }
  deriving (Eq, Show)

type Player a = RWS Matcher History State a

play :: IO ()
play = do cfg <- genConfig
          let (_,_,h) = runPlayer (match cfg) $ findColors >>= matchM . toConfig
          printHistory h
          printPossibleSolutions h
          main' h cfg

runPlayer :: Matcher -> Player a -> (a, State, History)
runPlayer matcher player = runPlayerFrom opening matcher player
  where opening = toConfig (take arity alphabet)

runPlayerFrom :: Guess -> Matcher -> Player a -> (a, State, History)
runPlayerFrom opening matcher player = runRWS play matcher initial
  where
    feedback = matcher opening
    initial = State [] alphabet opening feedback (map pure (fromConfig opening))
    play = tell [(opening, feedback)] >> player

matchM :: Guess -> Player Match
matchM guess = do
  feedback <- reader ($ guess)
  modify $ \st -> st
    { lastGuess = guess
    , lastMatch = feedback
    , triedPositions = zipWith union (triedPositions st) (map pure (fromConfig guess))
    }
  tell [(guess, feedback)]
  pure feedback

arrangeGuess :: PegSet -> Player Guess
arrangeGuess pegs = do
  st <- get
  let previous = fromConfig (lastGuess st)
      rotated = drop 1 previous ++ take 1 previous
      replacements = zip (rotated \\ pegs) (pegs \\ rotated)
      preferred = [ maybe peg id (lookup peg replacements) | peg <- rotated ]
      repeats = length . filter id . zipWith (flip elem) (triedPositions st)
      preferredRepeats = repeats preferred
      best = minimumBy (comparing repeats) (permutations pegs)
  -- Keep the left rotation whenever it is as good as the best permutation.
  pure . toConfig $ if preferredRepeats == 0 || preferredRepeats <= repeats best
                    then preferred
                    else best

findColors :: Player KnownPegs
findColors = do
  opening <- gets (fromConfig . lastGuess)
  count <- gets (nPegs . lastMatch)
  let swapChange removed inserted = do
        guess <- arrangeGuess [ if peg == removed then inserted else peg | peg <- opening ]
        feedback <- matchM guess
        pure (nPegs feedback - count)
      outside = alphabet \\ opening
  case (opening, outside) of
    (insideReference:_, outsideReference:_) -> do
      let solve = do
            learnFromCount opening count
            learnFromCount outside (arity - count)
            st <- get
            let insideUnknown = opening `intersect` unknown st
                outsideUnknown = outside `intersect` unknown st
                knownScore peg = fromEnum (peg `elem` known st)
            case (insideUnknown, outsideUnknown) of
              ([], []) -> pure (known st)
              (pegs@(_:_), replacement:_) -> do
                resolveReplacement swapChange replacement pegs
                solve
              -- The change is the inserted peg's score minus the removed peg's.
              (peg:_, []) -> do
                change <- swapChange peg outsideReference
                learnPeg peg (knownScore outsideReference - change == 1)
                solve
              ([], peg:_) -> do
                change <- swapChange insideReference peg
                learnPeg peg (knownScore insideReference + change == 1)
                solve
      solve
    _ -> error "findColors: expected digits both inside and outside the opening guess"

learn :: PegSet -> PegSet -> Player ()
learn correct wrong = modify $ \st -> st
  { known = sort (correct ++ known st)
  , unknown = unknown st \\ (correct ++ wrong)
  }

learnPeg :: Peg -> Bool -> Player ()
learnPeg peg correct
  | correct   = learn [peg] []
  | otherwise = learn [] [peg]

-- When a side's remaining digits must all have the same score, no swap is needed.
learnFromCount :: PegSet -> Int -> Player ()
learnFromCount pegs count = do
  st <- get
  let remaining = pegs `intersect` unknown st
      needed = count - length (pegs `intersect` known st)
  when (not (null remaining)) $
    if needed == 0 then learn [] remaining
    else when (needed == length remaining) (learn remaining [])

-- A zero change ties the removed peg to the replacement. Keep comparing
-- against the opening guess until a swap determines their common score.
resolveReplacement :: (Peg -> Peg -> Player Int) -> Peg -> PegSet -> Player ()
resolveReplacement swapChange replacement = go [replacement]
  where
    go equivalent (peg:rest) = do
      change <- swapChange peg replacement
      case change of
        0  -> go (peg:equivalent) rest
        1  -> learn equivalent [peg]
        -1 -> learn [peg] equivalent
        _  -> error "findColors: a single swap changed the color count by more than one"
    go _ [] = error "findColors: all remaining opening digits matched the replacement despite a mixed color count"
