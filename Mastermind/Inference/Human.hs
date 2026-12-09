module Mastermind.Inference.Human (module Mastermind.Inference.Human, unambiguous, compatible) where

import Control.Monad.State.Strict (State, get, put)
import Data.List
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import Mastermind.Types
import qualified Mastermind.Types.PegSet as PegSet
import System.Random (randomRIO)

data Knowledge = Knowledge
  { gameRules :: Rules
  , history :: History
  , solutionGrid :: Grid
  , phase :: Phase
  }
  deriving (Show)

data Phase = DiscoverColors ColorKnowledge | ResolvePositions [Peg]
  deriving (Show)

data ColorKnowledge = ColorKnowledge
  { present :: [Peg]
  , absent :: [Peg]
  , equivalent :: [(Peg, Peg)]
  }
  deriving (Eq, Show)

type InferenceEngine = State Knowledge

-- The engine works on plain lists and converts only at its interface.
type Grid = [[Peg]]

toGrid :: PositionGrid -> Grid
toGrid = map PegSet.toList

fromGrid :: Grid -> PositionGrid
fromGrid = map PegSet.fromList

solutions :: Knowledge -> PositionGrid
solutions = fromGrid . solutionGrid

initialKnowledge :: Rules -> Knowledge
initialKnowledge rules = Knowledge rules [] (replicate (arity rules) pegs) initialPhase
  where
    pegs = alphabetPegs (alphabet rules)
    initialPhase
      | arity rules == length pegs = ResolvePositions (sort pegs)
      | otherwise = DiscoverColors (ColorKnowledge [] [] [])

confirmedColors :: Knowledge -> PegSet
confirmedColors = PegSet.fromList . knownColors

knownColors :: Knowledge -> [Peg]
knownColors knowledge = case phase knowledge of
  DiscoverColors partial -> present partial
  ResolvePositions pegs -> pegs

previewPositions :: Knowledge -> PositionGrid -> Maybe PositionGrid
previewPositions knowledge = fmap fromGrid . refinePositions (knownColors knowledge) (history knowledge) . toGrid

-- Consume the guess that was actually played and update both the color
-- knowledge and the positions allowed by all scored rounds.
newRound :: Round -> InferenceEngine PositionGrid
newRound entry = do
  knowledge <- get
  let rules = gameRules knowledge
      earlier = history knowledge
      rounds = entry : earlier
      (grid, nextPhase) = settle rules rounds (solutionGrid knowledge) $ case phase knowledge of
        DiscoverColors colors -> DiscoverColors (learnColors entry earlier colors)
        resolved -> resolved
  put (Knowledge rules rounds grid nextPhase)
  pure (fromGrid grid)

-- Infer the positions that the colors allow. While colors are still being
-- discovered, the grid can teach more about them: feed that back into the
-- color knowledge and infer again, until neither changes. Once all colors
-- are present, resolve the positions among them alone.
--
-- Start from the previous grid: a new round only adds clues, so it can only
-- rule out more. Clues reduced by that grid shrink before they are
-- compared, which keeps their comparison from deriving thousands of clues.
settle :: Rules -> History -> Grid -> Phase -> (Grid, Phase)
settle rules rounds previous = go
  where
    go current = case current of
      ResolvePositions pegs -> (inferPositionsWith pegs (narrow pegs) rounds, current)
      DiscoverColors colors
        | length (present colors) == arity rules -> go (ResolvePositions (sort (present colors)))
        | improved == colors -> (grid, current)
        | otherwise -> go (DiscoverColors improved)
        where
          grid = inferPositionsWith (present colors) (narrow (alphabetPegs (alphabet rules) \\ absent colors)) rounds
          improved = refineColors rounds (learnFromGrid (alphabetPegs (alphabet rules)) grid colors)
    narrow candidates = map (candidates `intersect`) previous

-- A peg that no position allows is absent. A peg that every way of giving
-- each position a different peg from its cell must use is present. A grid
-- with an empty cell contradicts the clues, so it teaches nothing.
learnFromGrid :: [Peg] -> Grid -> ColorKnowledge -> ColorKnowledge
learnFromGrid pegs grid colors
  | any null grid = colors
  | otherwise = markColors required ruledOut colors
  where
    allowed = nub (concat grid)
    unresolved = pegs \\ (present colors ++ absent colors)
    ruledOut = filter (`notElem` allowed) unresolved
    required = [ peg | peg <- unresolved, peg `elem` allowed, not (fillable (map (delete peg) grid)) ]

-- Whether every position can get a different peg from its cell.
fillable :: Grid -> Bool
fillable = isJust . matching

-- Give every position a different peg from its cell, if possible.
matching :: Grid -> Maybe [Peg]
matching grid = traverse (`lookup` assignment) [0 .. length grid - 1]
  where assignment = [ (pos, peg) | (peg, pos) <- maximumMatching grid ]

-- Give as many positions as possible a different peg from their cell, as
-- pairs of peg and position. Match the positions one at a time, moving
-- earlier positions to other pegs along an augmenting path when needed, and
-- skip a position that no such path reaches. Within a cell, prefer the pegs
-- listed first.
maximumMatching :: Grid -> [(Peg, Int)]
maximumMatching grid = foldl' place [] (zip [0 :: Int ..] grid)
  where
    place owners (pos, choices) = fromMaybe owners (fst (assign owners [] pos choices))
    -- owners maps every taken peg to its position. Return the new owners if
    -- pos gets a peg, and the pegs visited on the way.
    assign owners visited pos = tryPegs visited
      where
        tryPegs seen [] = (Nothing, seen)
        tryPegs seen (peg : rest)
          | peg `elem` seen = tryPegs seen rest
          | otherwise = case lookup peg owners of
              Nothing -> (Just ((peg, pos) : owners), peg : seen)
              Just other -> case assign owners (peg : seen) other (grid !! other) of
                (Just moved, seen') -> (Just ((peg, pos) : filter (/= (peg, other)) moved), seen')
                (Nothing, seen') -> tryPegs seen' rest

-- Choosing a guess leaves Knowledge unchanged, so a manual player can
-- ignore a suggestion. The first guess starts the color search. Never
-- suggest a guess that was played before: if the color search would repeat
-- one, rearrange its pegs, and failing that, or once the colors are known,
-- take the first code that fits the grid and was not played. The secret
-- fits the grid and was not played, or the game would be over, so such a
-- code always exists.
makeGuess :: InferenceEngine Guess
makeGuess = do
  knowledge <- get
  let rules = gameRules knowledge
      played = map fst (history knowledge)
      strategy = case (phase knowledge, history knowledge) of
        (DiscoverColors _, []) -> [unsafeToConfig (take (arity rules) (alphabetPegs (alphabet rules)))]
        (DiscoverColors colors, latest:earlier) ->
          let guess = colorGuess rules colors latest earlier
          in guess : map unsafeToConfig (permutations (fromConfig guess))
        (ResolvePositions _, _) -> []
      fitting = map unsafeToConfig (arrangements (solutionGrid knowledge))
  pure $ case unambiguous rules (solutions knowledge) of
    Just config -> config
    Nothing -> fromMaybe (error "makeGuess: every code that fits the grid was played")
                         (find (`notElem` played) (strategy ++ fitting))

oldestRound :: Round -> History -> Round
oldestRound latest earlier = last (latest : earlier)

-- Compare each new round with all earlier rounds that changed just one
-- color, regardless of how the pegs were arranged.
learnColors :: Round -> History -> ColorKnowledge -> ColorKnowledge
learnColors (guess, score) earlier initial = refineColors ((guess, score) : earlier) (foldl' observeSwap initial earlier)
  where
    current = fromConfig guess
    observeSwap colors (previousGuess, previousScore) =
      let previous = fromConfig previousGuess
      in case (previous \\ current, current \\ previous) of
        ([removed], [inserted]) -> case nPegs score - nPegs previousScore of
          1  -> markColors [inserted] [removed] colors
          -1 -> markColors [removed] [inserted] colors
          0  -> colors { equivalent = equivalent colors `union` [colorPair removed inserted] }
          _  -> colors
        _ -> colors

-- Apply the color counts of all rounds and the ties until they teach
-- nothing new.
refineColors :: History -> ColorKnowledge -> ColorKnowledge
refineColors rounds colors
  | updated == colors = colors
  | otherwise         = refineColors rounds updated
  where
    counts = [ (fromConfig played, nPegs feedback) | (played, feedback) <- rounds ]
    counted = foldl' learnFromCount colors counts
    updated = foldl' propagateTie counted (equivalent colors)

markColors :: [Peg] -> [Peg] -> ColorKnowledge -> ColorKnowledge
markColors correct wrong colors = colors
  { present = present colors `union` correct
  , absent = absent colors `union` wrong
  }

-- If a guess still needs no colors, its unresolved digits are absent.
-- If it needs every unresolved digit, they are all present.
learnFromCount :: ColorKnowledge -> ([Peg], Int) -> ColorKnowledge
learnFromCount colors (pegs, count)
  | needed == 0                = markColors [] unresolved colors
  | needed == length unresolved = markColors unresolved [] colors
  | otherwise                  = colors
  where
    unresolved = pegs \\ (present colors ++ absent colors)
    needed = count - length (pegs `intersect` present colors)

-- Ties are symmetric, even if a later guess swaps a peg back in.
colorPair :: Peg -> Peg -> (Peg, Peg)
colorPair a b
  | a <= b    = (a, b)
  | otherwise = (b, a)

-- An unchanged count under a one-color swap means both colors share the
-- same status. Learning either end of a tie also classifies the other.
propagateTie :: ColorKnowledge -> (Peg, Peg) -> ColorKnowledge
propagateTie colors (removed, inserted)
  | any (`elem` present colors) pegs = markColors pegs [] colors
  | any (`elem` absent colors) pegs  = markColors [] pegs colors
  | otherwise                        = colors
  where pegs = [removed, inserted]

colorGuess :: Rules -> ColorKnowledge -> Round -> History -> Guess
colorGuess rules colors latest earlier = case chooseSwap of
  Just (removed, inserted) ->
    let pegs = [ if peg == removed then inserted else peg | peg <- inside ]
    in arrangeGuess (fst latest) tried pegs
  Nothing -> error "makeGuess: inconsistent color clues"
  where
    inside = fromConfig (fst (oldestRound latest earlier))
    outside = alphabetPegs (alphabet rules) \\ inside
    unknown = alphabetPegs (alphabet rules) \\ (present colors ++ absent colors)
    tried = foldl' (\slots (guess, _) -> zipWith union slots (map pure (fromConfig guess)))
                   (replicate (arity rules) []) (latest : earlier)
    -- Keep testing the same replacement after a tie, using a fresh peg
    -- from the opening each time. Once one side is known, use it as a reference.
    chooseSwap = case (inside `intersect` unknown, outside `intersect` unknown) of
      ([], peg:_) -> fmap (\reference -> (reference, peg)) (listToMaybe inside)
      (peg:_, []) -> fmap (\reference -> (peg, reference)) (listToMaybe outside)
      (pegs, replacement:_) ->
        listToMaybe [ (peg, replacement) | peg <- pegs, colorPair peg replacement `notElem` equivalent colors ]
      ([], []) -> Nothing

-- Prefer rotating the latest guess left, unless another arrangement tries
-- more previously unseen peg-position pairs. The arrangement with the most
-- unseen pairs is a maximum matching between the positions and the pegs not
-- yet tried there; the unmatched positions take the remaining pegs.
arrangeGuess :: Guess -> [[Peg]] -> [Peg] -> Guess
arrangeGuess previous tried pegs
  | preferredRepeats == 0 || preferredRepeats <= repeats best = unsafeToConfig preferred
  | otherwise = unsafeToConfig best
  where
    rotated = drop 1 (fromConfig previous) ++ take 1 (fromConfig previous)
    replacements = zip (rotated \\ pegs) (pegs \\ rotated)
    preferred = [ fromMaybe peg (lookup peg replacements) | peg <- rotated ]
    repeats = length . filter id . zipWith (flip elem) tried
    preferredRepeats = repeats preferred
    owners = maximumMatching [ (peg : delete peg pegs) \\ slot | (peg, slot) <- zip preferred tried ]
    fill (spare, chosen) pos = case [ peg | (peg, owner) <- owners, owner == pos ] of
      peg : _ -> (spare, peg : chosen)
      []      -> (drop 1 spare, take 1 spare ++ chosen)
    best = reverse (snd (foldl' fill (pegs \\ map fst owners, []) [0 .. length tried - 1]))

-- The codes that fit the grid, using each color at most once, in order.
-- Skip a peg if the remaining pegs cannot fill the remaining slots, so
-- every branch leads to a code. Resolving positions takes the first one
-- not played, so repeated suggestions make progress even when feedback
-- leaves the grid unchanged.
arrangements :: Grid -> [[Peg]]
arrangements [] = [[]]
arrangements (choices:rest) =
  [ peg : suffix | peg <- choices, let rest' = map (delete peg) rest, fillable rest', suffix <- arrangements rest' ]

-- Fill the live grid with a code that uses a different peg in every
-- position and was not played before, trying the pegs of every cell in a
-- random order. The code need not fit the scored rounds. Nothing if no
-- such code exists. Every branch of arrangements leads to a code, so the
-- search visits at most one code per played guess before it succeeds.
completeGuess :: Knowledge -> PositionGrid -> IO (Maybe Guess)
completeGuess knowledge grid = do
  shuffled <- traverse shuffle (toGrid grid)
  pure (find (`notElem` played) (map unsafeToConfig (arrangements shuffled)))
  where
    played = map fst (history knowledge)
    shuffle [] = pure []
    shuffle choices = do
      index <- randomRIO (0, length choices - 1)
      let peg = choices !! index
      (peg :) <$> shuffle (delete peg choices)

data HitClue = HitClue { hitsNeeded :: Int
                       , cluePlacements :: [Placement]
                       }
  deriving (Eq, Ord)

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
reduceClue :: Grid -> HitClue -> HitClue
reduceClue grid = reduce
  where
    slots = zip [0..] grid
    available = [ (pos, peg) | (pos, choices) <- slots, peg <- choices ]
    fixed = [ (pos, peg) | (pos, [peg]) <- slots ]
    reduce (HitClue hits cells) = HitClue (hits - length confirmed) (possible \\ confirmed)
      where
        possible = cells `intersect` available
        confirmed = possible `intersect` fixed

-- Before all colors are known, a slot may include optional colors. Only
-- confirmed colors are required to appear somewhere in the grid.
inferPositionsWith :: [Peg] -> Grid -> History -> Grid
inferPositionsWith required start hst =
  fromMaybe (map (const []) start) (refinePositions required hst start)

-- Start from an existing grid to test tentative placements against the
-- same clues. A tentative grid can contradict the feedback.
refinePositions :: [Peg] -> History -> Grid -> Maybe Grid
refinePositions required hst initialGrid = refine restrictedGrid (map guessClue hst)
  where
    -- If every correct color was a positional hit, each guessed peg is
    -- either absent or in the slot shown. Two such rounds can rule it out
    -- entirely if they put it in different slots.
    colorPositions :: [Placement]
    colorPositions = [ (pos, peg) | (guess, score) <- hst, nPos score == nPegs score
                                  , (pos, peg) <- zip [0..] (fromConfig guess) ]
    restrictedGrid = [ [ peg | peg <- choices, all (allows pos peg) colorPositions ]
                     | (pos, choices) <- zip [0..] initialGrid ]
    allows pos peg (guessPos, guessPeg) = peg /= guessPeg || pos == guessPos

    -- On a wide grid, comparing the clues can derive thousands of new ones,
    -- most of which collapse once the grid narrows. So stop the expansion
    -- early, narrow the grid with what it found, and finish the expansion
    -- only when the partial one teaches nothing.
    refine grid previousClues
      | any null grid || any (`notElem` concat grid) required = Nothing
      | any impossible reduced = Nothing
      | partialGrid /= grid    = refine partialGrid partialClues
      | Just clues <- remaining, let nextGrid = step clues, nextGrid /= grid = refine nextGrid clues
      | otherwise              = Just grid
      where
        reduced = map (reduceClue grid) previousClues
        (partialClues, remaining) = expandCluesUpTo partialLimit reduced
        partialGrid = step partialClues
        step given = applyDeductions grid given (collectDeductions required grid given)
    impossible (HitClue hits cells) = hits < 0 || hits > length cells
    partialLimit = 200

collectDeductions :: [Peg] -> Grid -> [HitClue] -> ([Placement], [Placement])
collectDeductions pegs grid clues = (singles, pairs ++ concatMap spentPlacements clues)
  where
    byPosition = zip [0..] grid
    slotsOf peg = (peg, [ pos | (pos, choices) <- byPosition, peg `elem` choices ])
    byPeg = map slotsOf pegs
    -- If slot 2 has only 7 left, fix 7 there. The same follows if slot 2
    -- is the only place where 7 remains, even if it has other candidates.
    singles = [ (pos, peg) | (pos, [peg]) <- byPosition ]
           ++ [ (pos, peg) | (peg, [pos]) <- byPeg ]
    -- Only pegs known to be present form a hidden pair, but the pair fills
    -- its two slots, so every other peg leaves them.
    pairs = pairEliminations byPosition byPosition
         ++ map (\(peg, pos) -> (pos, peg)) (pairEliminations byPeg (map slotsOf (nub (concat grid))))

applyDeductions :: Grid -> [HitClue] -> ([Placement], [Placement]) -> Grid
applyDeductions grid clues (fixed, ruledOut) =
  [ [ peg | peg <- choices
          , let placement = (pos, peg)
          , placement `notElem` ruledOut
          , all (compatible placement) fixed
          , all (leavesEnoughHits placement) clues ]
  | (pos, choices) <- zip [0..] grid ]

-- If exactly one of 2 in slot 1 and 7 in slot 3 must hit, 7 cannot go in
-- slot 1. It would take the slot needed by 2 and the color needed by slot 3,
-- leaving zero possible hits in the clue. A clue that needs every placement
-- it has left keeps only the pegs compatible with all of them, which
-- confirms those placements.
leavesEnoughHits :: Placement -> HitClue -> Bool
leavesEnoughHits placement (HitClue hits cells) =
  length (filter (compatible placement) cells) >= hits

-- If slots 2 and 5 both have just {2,7} left, those two slots use up both
-- colors. Cross 2 and 7 out of every other slot. Reading the grid the other
-- way, if 2 and 7 occur only in slots 2 and 5, cross out every other color
-- from those two slots. Look for pairs among the first rows and cross out
-- in the second ones.
pairEliminations :: (Eq a, Eq b) => [(a, [b])] -> [(a, [b])] -> [(a, b)]
pairEliminations pairRows rows =
  [ (other, choice)
  | ((first, [a,b]):rest) <- tails pairRows
  , (second, choices) <- rest, choices == [a,b]
  , (other, candidates) <- rows, other /= first, other /= second
  , choice <- candidates, choice == a || choice == b
  ]

-- If a guess already has all its hits, cross out its remaining placements.
-- This also handles a fresh zero-hit guess.
spentPlacements :: HitClue -> [Placement]
spentPlacements (HitClue hits cells)
  | hits == 0 = cells
  | otherwise = []

-- Keep exact counts we infer so they can be compared with later clues.
-- For example, two hits among A, B, C, D and one among A, B give a new
-- one-hit clue over C and D. Each new clue uses a subset of an earlier one.
expandClues :: [HitClue] -> [HitClue]
expandClues = fst . expandCluesUpTo maxBound

-- Expand the clues until there are more than limit of them. Return the
-- clues and, if the expansion stopped early, the full expansion resumed
-- from where it stopped. Unfinished clues stay in the result, so it holds
-- every clue known so far.
expandCluesUpTo :: Int -> [HitClue] -> ([HitClue], Maybe [HitClue])
expandCluesUpTo limit = start . filter (not . null . cluePlacements)
  where
    start clues = let (seen, queued) = mapAccumL queue Set.empty clues
                  in extend limit [] (catMaybes queued) seen
    -- seen holds every clue in checked or pending, so that a derived clue
    -- is queued only once.
    extend _ checked [] _ = (checked, Nothing)
    extend bound checked pending seen
      | Set.size seen > bound = (checked ++ pending, Just (fst (extend maxBound checked pending seen)))
    extend bound checked (clue:pending) seen = extend bound (clue:checked) (newClues ++ pending) seen'
      where
        newClues = catMaybes queued
        (seen', queued) = mapAccumL queue seen
          [ derived | other <- checked, derived <- compareClues clue other
                    , not (null (cluePlacements derived)) ]
    queue seen derived
      | derived `Set.member` seen = (seen, Nothing)
      | otherwise                 = (Set.insert derived seen, Just derived)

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
    (shared, leftOnly, rightOnly) = split left right
    -- The placements of a clue are in slot order, one per slot, so a single
    -- merge finds the shared ones and keeps the order that intersect and
    -- (\\) would. Clue expansion calls this for every pair of clues.
    split (a : as) (b : bs) = case compare a b of
      EQ -> let (s, l, r) = split as bs in (a : s, l, r)
      LT -> let (s, l, r) = split as (b : bs) in (s, a : l, r)
      GT -> let (s, l, r) = split (a : as) bs in (s, l, b : r)
    split as bs = ([], as, bs)
    upperBound = minimum [leftHits, rightHits, length shared]
    lowerBound = maximum [leftHits - length leftOnly, rightHits - length rightOnly, conflictBound]
    -- If two one-hit clues differ only by 7 in slot 1 versus 7 in slot 2,
    -- the two placements must have equal truth values. They cannot both hit,
    -- so the shared placements supply the entire hit count.
    conflictBound = case (leftOnly, rightOnly) of
      ([a], [b]) | leftHits == rightHits, not (compatible a b) -> leftHits
      _ -> 0
