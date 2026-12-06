module Main ( main ) where

import Combinatorics
import Control.Monad
import Control.Monad.RWS
import Data.List
import Data.Maybe (isNothing)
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

type Round = (Guess, Match)

-- Rounds in chronological order, oldest first.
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
main' history cfg = do
  putStr "guess> " >> hFlush stdout
  l <- getLine
  case words l of
    []    -> main' history cfg
    (w:_) -> case toConfig' w of
      Left err -> printf "*** %s\n" err >> main' history cfg
      Right guess -> do
        let feedback = match cfg guess
            updatedHistory = history ++ [(guess, feedback)]
            solutionCount = length (validConfigs updatedHistory)
        printf "%s    %d / %d    (%d possible solutions)\n" (fromConfig guess) (nPos feedback) (nPegs feedback) solutionCount
        when (nPos feedback < arity) $
          continueWithHints (isNothing (historyColors history)) updatedHistory cfg

continueWithHints :: Bool -> History -> Config -> IO ()
continueWithHints showHistory history cfg = case analyzeHistory history of
  Nothing -> main' history cfg
  Just (pegs, grid) -> do
    when showHistory (printHistory pegs grid history)
    printPossibleSolutions grid
    unless (all ((== 1) . length) grid) (main' history cfg)

analyzeHistory :: History -> Maybe (PegSet, PositionGrid)
analyzeHistory history = do
  pegs <- historyColors history
  pure (pegs, inferPositions pegs history)

printHistory :: PegSet -> PositionGrid -> History -> IO ()
printHistory pegs grid history = do
  let maskWrongPegs peg = if peg `elem` pegs then peg else '_'
  forM_ history $ \roundEntry@(guess, feedback) -> do
    let remaining = remainingHits grid roundEntry
        note = if remaining < nPos feedback
               then printf "    (%d still to place)" remaining
               else ""
    printf "%s    [%d/%d]%s\n" (map maskWrongPegs (fromConfig guess)) (nPos feedback) (nPegs feedback) (note :: String)

printPossibleSolutions :: PositionGrid -> IO ()
printPossibleSolutions grid = printf "\t\t%s\n" (intercalate "    " grid)

historyColors :: History -> Maybe PegSet
historyColors history = sort . fromConfig . fst <$> find ((== arity) . nPegs . snd) history

type Placement = (Int, Peg)
type PositionGrid = [PegSet]

data HitClue = HitClue { hitsNeeded :: Int
                       , cluePlacements :: [Placement]
                       }
  deriving (Eq)

remainingHits :: PositionGrid -> Round -> Int
remainingHits grid = hitsNeeded . reduceClue grid . guessClue

guessClue :: Round -> HitClue
guessClue (guess, feedback) = HitClue (nPos feedback) (zip [0..] (fromConfig guess))

-- Write each guess as an exact count of the placements that still need to
-- match. A crossed-out placement contributes zero. A confirmed placement
-- contributes one only when the guess puts that peg in its confirmed slot.
-- In the example below, underscores mark digits outside the known colors.
--
--   4____ [1/1]
--   __34_ [1/2]
--
-- The first row fixes 4 in slot 1. Cross out 4 in slot 4 in the second row.
-- That row still needs one hit, so its only remaining candidate, 3 in slot 3,
-- must be correct.
reduceClue :: PositionGrid -> HitClue -> HitClue
reduceClue grid = reduce
  where
    slots = zip [0..] grid
    available = [ (pos, peg) | (pos, choices) <- slots, peg <- choices ]
    fixed = [ (pos, peg) | (pos, [peg]) <- slots ]
    reduce (HitClue hits cells) = HitClue (hits - length confirmed) (possible \\ confirmed)
      where
        possible = cells `intersect` available
        confirmed = possible `intersect` fixed

-- Start with every known color penciled into every slot. Revisit the guesses
-- whenever a deduction changes the grid. A newly fixed peg can cross out
-- candidates in several earlier guesses and make their hit counts decisive.
inferPositions :: PegSet -> History -> PositionGrid
inferPositions pegs history = refine (replicate arity pegs) (map guessClue history)
  where
    refine grid previousClues
      | nextGrid == grid = grid
      | otherwise        = refine nextGrid clues
      where
        clues = expandClues (map (reduceClue grid) previousClues)
        deductions = collectDeductions pegs grid clues
        nextGrid = applyDeductions grid clues deductions

collectDeductions :: PegSet -> PositionGrid -> [HitClue] -> ([Placement], [Placement])
collectDeductions pegs grid clues = (singles ++ concat locks, pairs ++ concat exclusions)
  where
    byPosition = zip [0..] grid
    byPeg = [ (peg, [ pos | (pos, choices) <- byPosition, peg `elem` choices ]) | peg <- pegs ]
    -- If slot 2 has only 7 left, fix 7 there. The same follows if slot 2
    -- is the only place where 7 remains, even if it has other candidates.
    singles = [ (pos, peg) | (pos, [peg]) <- byPosition ]
           ++ [ (pos, peg) | (peg, [pos]) <- byPeg ]
    pairs = pairEliminations byPosition ++ map (\(peg, pos) -> (pos, peg)) (pairEliminations byPeg)
    (locks, exclusions) = unzip (map clueDeductions clues)

applyDeductions :: PositionGrid -> [HitClue] -> ([Placement], [Placement]) -> PositionGrid
applyDeductions grid clues (fixed, ruledOut) =
  [ [ peg | peg <- choices
          , let placement = (pos, peg)
          , placement `notElem` ruledOut
          , all (compatible placement) fixed
          , all (leavesEnoughHits placement) clues ]
  | (pos, choices) <- zip [0..] grid ]

compatible :: Placement -> Placement -> Bool
compatible left@(leftPos, leftPeg) right@(rightPos, rightPeg) =
  left == right || (leftPos /= rightPos && leftPeg /= rightPeg)

-- If exactly one of 2 in slot 1 and 7 in slot 3 must hit, 7 cannot go in
-- slot 1. It would take the slot needed by 2 and the color needed by slot 3,
-- leaving zero possible hits in the clue.
leavesEnoughHits :: Placement -> HitClue -> Bool
leavesEnoughHits placement (HitClue hits cells) =
  length (filter (compatible placement) cells) >= hits

-- If slots 2 and 5 both have just {2,7} left, those two slots use up both
-- colors. Cross 2 and 7 out of every other slot. Reading the grid the other
-- way, if 2 and 7 occur only in slots 2 and 5, cross out every other color
-- from those two slots.
pairEliminations :: (Eq a, Eq b) => [(a, [b])] -> [(a, b)]
pairEliminations rows =
  [ (other, choice)
  | ((first, [a,b]):rest) <- tails rows
  , (second, choices) <- rest, choices == [a,b]
  , (other, candidates) <- rows, other /= first, other /= second
  , choice <- candidates, choice == a || choice == b
  ]

-- If a guess already has all its hits, cross out its remaining placements.
-- If it still needs two hits and only two placements remain, confirm both.
-- These rules also handle a fresh zero-hit guess or a guess with every
-- matching color in its correct slot.
clueDeductions :: HitClue -> ([Placement], [Placement])
clueDeductions (HitClue hits cells)
  | hits == 0            = ([], cells)
  | hits == length cells = (cells, [])
  | otherwise           = ([], [])

-- Keep exact counts we infer so they can be compared with later clues.
-- For example, two hits among A, B, C, D and one among A, B give a new
-- one-hit clue over C and D. Each new clue uses a subset of an earlier one.
expandClues :: [HitClue] -> [HitClue]
expandClues = extend [] . nub . filter (not . null . cluePlacements)
  where
    extend checked [] = checked
    extend checked (clue:pending) = extend (clue:checked) (newClues ++ pending)
      where
        newClues = nub [ derived
                       | other <- checked, derived <- compareClues clue other
                       , not (null (cluePlacements derived))
                       , derived `notElem` (clue:checked), derived `notElem` pending ]

-- The shared placements supply at most the smaller hit count and at least
-- the hits that cannot fit in either guess's unshared placements. When both
-- bounds agree, subtract the shared hits to get an exact count on each side.
compareClues :: HitClue -> HitClue -> [HitClue]
compareClues (HitClue leftHits left) (HitClue rightHits right)
  | null shared || lowerBound /= upperBound = []
  | otherwise = [ HitClue lowerBound shared
                , HitClue (leftHits - lowerBound) leftOnly
                , HitClue (rightHits - lowerBound) rightOnly ]
  where
    shared = left `intersect` right
    leftOnly = left \\ shared
    rightOnly = right \\ shared
    upperBound = minimum [leftHits, rightHits, length shared]
    lowerBound = maximum [leftHits - length leftOnly, rightHits - length rightOnly, conflictBound]
    -- If two one-hit clues differ only by 7 in slot 1 versus 7 in slot 2,
    -- the two placements must have equal truth values. They cannot both hit,
    -- so the shared placements supply the entire hit count.
    conflictBound = case (leftOnly, rightOnly) of
      ([a], [b]) | leftHits == rightHits, not (compatible a b) -> leftHits
      _ -> 0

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
                   , lastRound :: Round
                   , triedPositions :: [PegSet]
                   }
  deriving (Eq, Show)

type Player a = RWS Matcher History State a

play :: IO ()
play = do
  cfg <- genConfig
  let (_, _, history) = runPlayer (match cfg) (gets lastRound >>= findColors >>= matchM . toConfig)
  continueWithHints True history cfg

runPlayer :: Matcher -> Player a -> (a, State, History)
runPlayer matcher player = runPlayerFrom opening matcher player
  where opening = toConfig (take arity alphabet)

runPlayerFrom :: Guess -> Matcher -> Player a -> (a, State, History)
runPlayerFrom opening matcher player = runRWS start matcher initial
  where
    openingRound = (opening, matcher opening)
    initial = State [] alphabet openingRound (map pure (fromConfig opening))
    start = tell [openingRound] >> player

matchM :: Guess -> Player Match
matchM guess = do
  feedback <- reader ($ guess)
  let roundEntry = (guess, feedback)
  modify $ \st -> st
    { lastRound = roundEntry
    , triedPositions = zipWith union (triedPositions st) (map pure (fromConfig guess))
    }
  tell [roundEntry]
  pure feedback

-- Keep the left rotation whenever it is as good as the best permutation.
arrangeGuess :: Guess -> [PegSet] -> PegSet -> Guess
arrangeGuess previousGuess tried pegs
  | preferredRepeats == 0 || preferredRepeats <= repeats best = toConfig preferred
  | otherwise = toConfig best
  where
    previous = fromConfig previousGuess
    rotated = drop 1 previous ++ take 1 previous
    replacements = zip (rotated \\ pegs) (pegs \\ rotated)
    preferred = [ maybe peg id (lookup peg replacements) | peg <- rotated ]
    repeats = length . filter id . zipWith (flip elem) tried
    preferredRepeats = repeats preferred
    best = minimumBy (comparing repeats) (permutations pegs)

findColors :: Round -> Player KnownPegs
findColors (openingGuess, openingFeedback) = do
  let opening = fromConfig openingGuess
      count = nPegs openingFeedback
      -- Compare color counts with the opening round and rotate the latest guess.
      swapChange removed inserted = do
        st <- get
        let pegs = [ if peg == removed then inserted else peg | peg <- opening ]
            guess = arrangeGuess (fst (lastRound st)) (triedPositions st) pegs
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
