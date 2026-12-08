{-# LANGUAGE ForeignFunctionInterface #-}

module Mastermind.Terminal (ScoredRound, formatRound, formatHistoryRound, maskWrongPegs, withCurses, readGuess) where

import Control.Exception (bracket)
import Data.Char (chr)
import Data.List (elemIndex, intercalate, nub)
import Data.Maybe (fromMaybe, isNothing)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr, nullPtr)
import Mastermind.Inference (compatible, refinePositions)
import Mastermind.Types
import System.IO (hIsTerminalDevice, stdin, stdout)
import Text.Printf (printf)

type ScoredRound = (Round, PositionGrid)

formatRound :: ScoredRound -> String
formatRound = formatRoundWith fromConfig

formatHistoryRound :: PegSet -> ScoredRound -> String
formatHistoryRound = formatRoundWith . maskWrongPegs

formatRoundWith :: (Guess -> String) -> ScoredRound -> String
formatRoundWith showGuess ((guess, score), grid) =
  formatGridRow (printf "%s    %d / %d" (showGuess guess) (nPos score) (nPegs score)) grid

maskWrongPegs :: PegSet -> Guess -> String
maskWrongPegs pegs = map (\peg -> if peg `elem` pegs then peg else '_') . fromConfig

formatGridRow :: String -> PositionGrid -> String
formatGridRow label grid = printf "%-18s%s" label (intercalate "  " grid)

foreign import ccall unsafe "mastermind_start" start :: IO (Ptr ())
foreign import ccall unsafe "mastermind_stop" stop :: Ptr () -> IO ()
foreign import ccall unsafe "mastermind_draw" draw :: CString -> CInt -> CInt -> IO ()
foreign import ccall unsafe "mastermind_height" screenHeight :: IO CInt
foreign import ccall safe "mastermind_key" readKey :: IO CInt

withCurses :: IO a -> IO (Maybe a)
withCurses action = do
  inputIsTerminal <- hIsTerminalDevice stdin
  outputIsTerminal <- hIsTerminalDevice stdout
  if inputIsTerminal && outputIsTerminal
    then bracket start stop $ \screen ->
      if screen == nullPtr then pure Nothing else Just <$> action
    else pure Nothing

-- Snapshots are supplied newest first and displayed oldest first.
readGuess :: Bool -> Guess -> PegSet -> [ScoredRound] -> PositionGrid -> IO (Maybe Guess)
readGuess showHints suggestion requiredColors scored grid = edit initialDigits initialCursor "" 0
  where
    knownColors = nub (concat grid)
    rounds = map fst scored
    initialDigits = map initialDigit grid
    initialCursor = fromMaybe 0 (elemIndex '_' initialDigits)
    initialDigit [peg] = peg
    initialDigit _     = '_'

    edit digits cursor message offset = do
      height <- fromIntegral <$> screenHeight
      let assumed = assumePlacements digits grid
          inferred = refinePositions requiredColors rounds assumed
          preview = fromMaybe assumed inferred
          capacity = max 0 (height - 3)
          maxOffset = max 0 (length scored - capacity)
          page = min maxOffset offset
          visible = reverse (take capacity (drop page scored))
          historyRows = map (formatHistoryRound knownColors) visible
                        ++ ["" | not (null visible)]
          status
            | not (null message) = message
            | showHints && isNothing inferred = "These tentative placements conflict with the scored history."
            | otherwise          = ""
          rows = historyRows ++
                 [ formatGridRow ("guess> " ++ digits) (map showSlot preview)
                 , status
                 ]
          clearToward move =
            let target = if digits !! cursor == '_' then move cursor else cursor
            in edit (replace target '_' digits) target "" page
      withCString (unlines rows) $ \frame ->
        draw frame (fromIntegral (length historyRows)) (fromIntegral (7 + cursor))
      key <- readKey
      case key of
        -2 -> edit initialDigits initialCursor "" page  -- Shift-Delete
        -1 -> pure Nothing
        27 -> pure Nothing
        9  -> edit (fromConfig suggestion) cursor "" page
        10 -> case toConfig' digits of
          Left _ | '_' `elem` digits -> edit digits cursor "Fill all five slots before submitting." page
          Left _ -> edit digits cursor "Use each digit only once." page
          Right guess -> pure (Just guess)
        2 -> edit digits (previous cursor) "" page
        6 -> edit digits (next cursor) "" page
        16 -> edit digits cursor message (min maxOffset (page + capacity))
        14 -> edit digits cursor message (max 0 (page - capacity))
        8  -> clearToward previous
        32 -> clearToward next
        _ | key >= 48 && key <= 57 -> edit (replace cursor (chr (fromIntegral key)) digits) (next cursor) "" page
          | otherwise -> edit digits cursor message page

    previous cursor = max 0 (cursor - 1)
    next cursor = min (arity - 1) (cursor + 1)
    replace cursor digit digits = take cursor digits ++ [digit] ++ drop (cursor + 1) digits
    showSlot [] = "-"
    showSlot pegs = pegs

-- Apply the entered placements to a fresh copy of the scored grid.
-- A tentative peg occupies its slot and is unavailable in every other slot.
assumePlacements :: String -> PositionGrid -> PositionGrid
assumePlacements digits grid =
  [ [ peg | peg <- choices, all (compatible (pos, peg)) assumptions ]
  | (pos, choices) <- zip [0..] grid ]
  where
    assumptions = [ (pos, peg) | (pos, peg) <- zip [0..] digits, peg /= '_' ]
