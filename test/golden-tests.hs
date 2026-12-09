-- Golden tests for automatic play with the human inference engine.
--
-- Each rule set plays a list of secret codes the way @mastermind --auto
-- --inference human CODE@ does and records every guess, its score, the
-- resulting position grid and the confirmed colors. The transcripts are
-- compared with the files in test/golden. Run the suite with --accept to
-- rewrite those files after an intended change, then review the result with
-- git diff.
module Main ( main ) where

import Control.Exception (ErrorCall(..), evaluate, try)
import Control.Monad (when)
import Control.Monad.State.Strict (runState)
import Data.List (delete)
import Mastermind.Inference
import Mastermind.Types
import qualified Mastermind.Types.PegSet as PegSet
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO.Error (catchIOError)

-- Play every n-th code of the full code space under the given rules.
data Suite = Suite Rules Int

suites :: [Suite]
suites =
  [ suite 1 "0123" 1
  , suite 2 "0123" 1
  , suite 3 "0123" 1
  , suite 4 "0123" 1
  , suite 5 "01234" 1
  , suite 3 "012345" 1
  , suite 4 "012345" 1
  , suite 3 "ZYX12" 1
  , suite 4 "abcdefgh" 1
  , suite 5 "0123456789" 31  -- 976 of 30240 codes
  ]

suite :: Arity -> String -> Int -> Suite
suite n pegs = Suite (either error id (makeAlphabet pegs >>= makeRules n))

-- Give up on games that run this long instead of looping forever.
maxRounds :: Int
maxRounds = 30

main :: IO ()
main = do
  args <- getArgs
  let accept = "--accept" `elem` args
  failures <- mapM (runSuite accept) suites
  let failed = length (filter not failures)
  when (failed > 0) $ do
    putStrLn (show failed ++ " golden file(s) differ. Rerun with --accept to update them.")
    exitFailure

goldenFile :: Rules -> FilePath
goldenFile rules = "test/golden/" ++ showAlphabet (alphabet rules) ++ "-" ++ show (arity rules) ++ ".txt"

runSuite :: Bool -> Suite -> IO Bool
runSuite accept (Suite rules step) = do
  let path = goldenFile rules
      secrets = every step (allCodes (arity rules) (alphabetPegs (alphabet rules)))
  actual <- unlines . concat <$> mapM (playGame rules) secrets
  if accept
    then writeFile path actual >> putStrLn ("wrote " ++ path) >> pure True
    else do
      expected <- readFile path `catchIOError` const (pure "")
      let ok = expected == actual
      if ok then putStrLn ("ok     " ++ path)
            else putStrLn ("FAILED " ++ path) >> reportDifference expected actual
      pure ok

reportDifference :: String -> String -> IO ()
reportDifference expected actual =
  case [ (n, e, a) | (n, e, a) <- zip3 [1 :: Int ..] (pad expectedLines) (pad actualLines), e /= a ] of
    (n, e, a) : _ -> do
      putStrLn ("  first difference in line " ++ show n ++ ":")
      putStrLn ("  expected: " ++ e)
      putStrLn ("  actual:   " ++ a)
    [] -> pure ()
  where
    expectedLines = lines expected
    actualLines = lines actual
    total = max (length expectedLines) (length actualLines)
    pad ls = take total (ls ++ repeat "<end of file>")

every :: Int -> [a] -> [a]
every n xs = case xs of
  [] -> []
  x : rest -> x : every n (drop (n - 1) rest)

-- All codes in the order of the alphabet.
allCodes :: Int -> [Peg] -> [[Peg]]
allCodes 0 _ = [[]]
allCodes n pegs = [ peg : rest | peg <- pegs, rest <- allCodes (n - 1) (delete peg pegs) ]

-- Mirror Main.playRounds: stop as soon as the grid determines the code,
-- otherwise play the engine's guess and record the scored round.
playGame :: Rules -> [Peg] -> IO [String]
playGame rules secretPegs = (("secret " ++ showPegs secretPegs) :) <$> go (1 :: Int) (initialKnowledge rules)
  where
    secret = either error id (toConfig' rules secretPegs)
    go n knowledge = case unambiguous rules (forEngine Human (solutions knowledge)) of
      Just solved
        | solved == secret -> pure ["  solved in " ++ show (n - 1) ++ " rounds"]
        | otherwise -> pure ["  WRONG SOLUTION " ++ showPegs (fromConfig solved)]
      Nothing
        | n > maxRounds -> pure ["  gave up after " ++ show maxRounds ++ " rounds"]
        | otherwise -> do
            result <- try (makeGuess Human knowledge >>= evaluate . forceConfig)
            case result of
              Left (ErrorCall message) -> pure ["  error: " ++ message]
              Right guess -> do
                let score = match secret guess
                    (grids, next) = runState (newRound (guess, score)) knowledge
                    line = "  " ++ showPegs (fromConfig guess) ++ "  " ++ show (nPos score) ++ "/" ++ show (nPegs score)
                           ++ "  " ++ showGrid (forEngine Human grids)
                           ++ "  colors " ++ showChoices (confirmedColors Human next)
                rest <- line `seq` go (n + 1) next
                pure (line : rest)

forceConfig :: Config -> Config
forceConfig cfg = length (fromConfig cfg) `seq` cfg

showGrid :: PositionGrid -> String
showGrid = unwords . map showChoices

showChoices :: PegSet -> String
showChoices cell = case PegSet.toList cell of
  []   -> "-"
  pegs -> showPegs pegs

