module Mastermind.Terminal (Terminal, ScoredRound, formatRound, withTerminal, readGuess) where

import Control.Exception (AsyncException(UserInterrupt), bracket, throwIO, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (elemIndex, intercalate, nub, sort)
import Data.Either (isRight, rights)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Graphics.Vty as Vty
import Graphics.Vty (Event(..), Key(..), Modifier(..))
import Graphics.Vty.Platform.Unix (mkVty)
import Mastermind.Inference (Engine(..), EngineViews, Knowledge, candidateCount, completeGuess, confirmedColors, forEngine, makeGuess, previewPositions, solutions)
import Mastermind.Types
import qualified Mastermind.Types.PegSet as PegSet
import qualified System.Console.Terminfo as Terminfo
import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stdin, stdout)
import Text.Printf (printf)

type ScoredRound = (Round, EngineViews PositionGrid)

data GridView = Positions | Colors

data ViewSettings = ViewSettings
  { selectedEngine :: Engine
  , gridView :: GridView
  , hideWrongPegs :: Bool
  }

data Terminal = Terminal Vty.Vty (IORef ViewSettings)

-- A row of the screen, in pieces of plain or bold text.
data Span = Plain String | Bold String

type Row = [Span]

rowText :: Row -> String
rowText = concatMap spanText
  where
    spanText (Plain text) = text
    spanText (Bold text) = text

formatRound :: Rules -> Engine -> ScoredRound -> String
formatRound rules engine = rowText . formatRoundWith (gridColumn rules) engine Positions (styleGuess False [] [])

formatRoundWith :: Int -> Engine -> GridView -> (Guess -> Row) -> ScoredRound -> Row
formatRoundWith column engine view showGuess ((guess, score), grids) =
  formatGridRow column view (showGuess guess ++ [Plain (printf "    %d / %d" (nPos score) (nPegs score))]) (forEngine engine grids)

-- With hiding on, show the pegs known to be in the code in bold and mask
-- the pegs ruled out, that is, the pegs missing from every position.
styleGuess :: Bool -> [Peg] -> [Peg] -> Guess -> Row
styleGuess False _ _ guess = [Plain (showPegs (fromConfig guess))]
styleGuess True possible confirmed guess = map style (fromConfig guess)
  where
    style peg
      | peg `elem` confirmed = Bold [showPeg peg]
      | peg `elem` possible = Plain [showPeg peg]
      | otherwise = Plain "_"

gridColumn :: Rules -> Int
gridColumn rules = max 18 (guessWidth + scoreWidth + 2)
  where
    positions = arity rules
    guessWidth = positions * maximum (1 : map (displayWidth . pure) (showAlphabet (alphabet rules)))
    scoreWidth = displayWidth (printf "    %d / %d" positions positions)

displayWidth :: String -> Int
displayWidth = Vty.imageWidth . Vty.string Vty.defAttr

formatGridRow :: Int -> GridView -> Row -> PositionGrid -> Row
formatGridRow column view label grid = label ++ [Plain (replicate (column - displayWidth (rowText label)) ' ' ++ shown)]
  where
    shown = case view of
      Positions -> intercalate "  " (map (showChoices . PegSet.toList) grid)
      Colors    -> showChoices (sort (nub (concatMap PegSet.toList grid)))
    showChoices [] = "-"
    showChoices pegs = showPegs pegs

withTerminal :: Engine -> Bool -> (Terminal -> IO a) -> IO (Maybe a)
withTerminal initialEngine initiallyHide action = do
  inputIsTerminal <- hIsTerminalDevice stdin
  outputIsTerminal <- hIsTerminalDevice stdout
  if inputIsTerminal && outputIsTerminal
    then do
      supported <- supportsVty
      if supported then Just <$> bracket (mkVty terminalConfig) Vty.shutdown start
                   else pure Nothing
    else pure Nothing
  where
    start vty = newIORef (ViewSettings initialEngine Positions initiallyHide) >>= action . Terminal vty

-- Check the drawing capabilities before Vty switches the terminal to raw input.
supportsVty :: IO Bool
supportsVty = do
  name <- lookupEnv "TERM"
  case name of
    Nothing -> pure False
    Just term -> do
      result <- try (Terminfo.setupTerm term) :: IO (Either Terminfo.SetupTermError Terminfo.Terminal)
      pure $ case result of
        Left _ -> False
        Right caps -> all (isJust . Terminfo.getCapability caps . Terminfo.tiGetOutput) ["cup", "sgr0", "clear", "el"]

terminalConfig :: Vty.VtyUserConfig
terminalConfig = Vty.defaultConfig
  { Vty.configInputMap =
      -- Decode unsupported Shift-Backspace sequences as single events so
      -- their digits don't end up in the draft.
      [ (Nothing, bytes, EvKey KBS [MShift])
      | bytes <- ["\ESC[8;2u", "\ESC[127;2u", "\ESC[27;2;8~", "\ESC[27;2;127~"] ]
  }

-- Snapshots are supplied newest first and displayed oldest first.
readGuess :: Rules -> Terminal -> Bool -> [ScoredRound] -> Knowledge -> IO (Maybe Guess)
readGuess rules (Terminal terminal selectedView) showHints scored knowledge = edit initialDigits initialCursor "" 0
  where
    column = gridColumn rules
    grids = solutions knowledge
    exactCount = candidateCount knowledge
    -- Outside the redraw loop, so that every engine computes them once.
    confirmedHuman = PegSet.toList (confirmedColors Human knowledge)
    confirmedExact = PegSet.toList (confirmedColors Exhaustive knowledge)
    confirmedFor Human = confirmedHuman
    confirmedFor Exhaustive = confirmedExact
    initialDigits = map (fillDigit '_') (forEngine Human grids)
    initialCursor = fromMaybe 0 (elemIndex '_' initialDigits)
    fillDigit digit cell = case (digit, PegSet.toList cell) of
      ('_', [peg]) -> showPeg peg
      _            -> digit

    edit = editDraft False

    editDraft afterTab digits cursor message offset = do
      settings <- readIORef selectedView
      (width, height) <- Vty.displayBounds (Vty.outputIface terminal)
      let engine = selectedEngine settings
          view = gridView settings
          grid = forEngine engine grids
          knownColors = nub (concatMap PegSet.toList grid)
          assumed = assumePlacements (alphabet rules) digits grid
          inferred = previewPositions engine knowledge assumed
          preview = fromMaybe assumed inferred
          -- The human view completes the grid on display, even where it
          -- contradicts the history. The exhaustive view completes only
          -- with codes that fit every scored round.
          completionGrid = case engine of
            Human      -> Just preview
            Exhaustive -> inferred
          margin = 1
          title = "Mastermind"
          titleIndent = max 0 ((width - length title) `div` 2 - margin)
          engineLabel = replicate column ' ' ++ case engine of
            Human      -> "Human Inference"
            Exhaustive -> printf "Exhaustive Search (%s remaining)" (groupDigits exactCount)
          titleRows
            | height >= margin + 5 = [replicate titleIndent ' ' ++ title, engineLabel, ""]
            | otherwise            = [engineLabel | height >= margin + 3]
          -- Below the history: a blank row, the draft, and for feedback a
          -- blank row and the message. Reserve them all, so that the
          -- history stays put when feedback appears.
          capacity = max 0 (height - margin - length titleRows - 4)
          maxOffset = max 0 (length scored - capacity)
          page = min maxOffset offset
          visible = reverse (take capacity (drop page scored))
          showGuess = styleGuess (hideWrongPegs settings) knownColors (confirmedFor engine)
          historyRows = map (formatRoundWith column engine view showGuess) visible
                        ++ [[] | not (null visible)]
          status
            | not (null message) = message
            | showHints && isNothing inferred = "These tentative placements conflict with the scored history."
            | otherwise          = ""
          beforeDraft = map (pure . Plain) titleRows ++ historyRows
          rows = beforeDraft ++
                 [formatGridRow column view [Plain digits] preview] ++
                 (if null status then [] else [[], [Plain status]])
          moveCursor target = edit digits target "" page
          clearToward move =
            let target = if digits !! cursor == '_' then move cursor else cursor
            in edit (replace target '_' digits) target "" page
          cursorRow = margin + length beforeDraft
          cursorColumn = margin + displayWidth (take cursor digits)
          picture = Vty.picForImage (Vty.translate margin margin (Vty.vertCat (map renderRow rows)))
          visibleCursor
            | cursorColumn < width && cursorRow < height = Vty.AbsoluteCursor cursorColumn cursorRow
            | otherwise = Vty.NoCursor
      Vty.update terminal (picture { Vty.picCursor = visibleCursor })
      event <- Vty.nextEvent terminal
      case event of
        EvKey KEsc [] -> pure Nothing
        EvKey (KChar 'v') [MCtrl] -> do
          let nextView = case view of
                Positions -> Colors
                Colors    -> Positions
          writeIORef selectedView settings { gridView = nextView }
          edit digits cursor message page
        EvKey (KChar 't') [MCtrl] -> do
          let nextEngine = case engine of
                Human      -> Exhaustive
                Exhaustive -> Human
          writeIORef selectedView settings { selectedEngine = nextEngine }
          edit digits cursor message page
        EvKey (KChar 'o') [MCtrl] -> do
          writeIORef selectedView settings { hideWrongPegs = not (hideWrongPegs settings) }
          edit digits cursor message page
        EvKey (KChar 'c') [MCtrl] -> throwIO UserInterrupt
        EvKey (KChar 'u') [MCtrl] -> edit initialDigits initialCursor "" page
        EvKey (KChar 'g') [MCtrl] -> do
          guess <- makeGuess engine knowledge
          edit (showPegs (fromConfig guess)) cursor "" page
        EvKey (KChar 'a') [MCtrl] -> moveCursor 0
        EvKey (KChar 'e') [MCtrl] -> moveCursor lastSlot
        -- Complete the draft within the grid: the first Tab fills the
        -- slots with a single peg, the second fills them all. Do nothing
        -- if no code fits.
        EvKey (KChar '\t') [] -> case completionGrid of
          Nothing -> edit digits cursor message page
          Just choices -> do
            completion <- completeGuess engine knowledge choices
            case completion of
              Nothing -> edit digits cursor message page
              Just code
                | afterTab -> edit (showPegs (fromConfig code)) cursor "" page
                | otherwise -> editDraft True (zipWith fillDigit digits choices) cursor "" page
        EvKey KEnter [] -> case parseConfig rules digits of
          Left _ | '_' `elem` digits -> edit digits cursor "Fill every slot before submitting." page
          Left reason -> edit digits cursor reason page
          Right guess -> pure (Just guess)
        EvKey KLeft [] -> moveCursor (previous cursor)
        EvKey KRight [] -> moveCursor (next cursor)
        EvKey KHome [] -> moveCursor 0
        EvKey KEnd [] -> moveCursor lastSlot
        EvKey KPageUp [] -> edit digits cursor message (min maxOffset (page + capacity))
        EvKey KPageDown [] -> edit digits cursor message (max 0 (page - capacity))
        EvKey KBS [] -> clearToward previous
        EvKey key [] | key == KDel || key == KChar ' ' -> clearToward next
        EvKey (KChar digit) [] | isRight (makePeg (alphabet rules) digit) -> edit (replace cursor digit digits) (next cursor) "" page
        EvResize _ _ -> editDraft afterTab digits cursor message page
        _ -> edit digits cursor message page

    renderRow row
      | null (rowText row) = Vty.char Vty.defAttr ' '
      | otherwise = Vty.horizCat (map renderSpan row)
    renderSpan (Plain text) = Vty.string Vty.defAttr text
    renderSpan (Bold text) = Vty.string (Vty.defAttr `Vty.withStyle` Vty.bold) text
    previous cursor = max 0 (cursor - 1)
    next cursor = min lastSlot (cursor + 1)
    lastSlot = arity rules - 1
    replace cursor digit digits = take cursor digits ++ [digit] ++ drop (cursor + 1) digits

-- Separate the digits of a non-negative count into groups of three, as in
-- 17,297,280.
groupDigits :: Int -> String
groupDigits n = reverse (intercalate "," (chunks (reverse (show n))))
  where
    chunks [] = []
    chunks digits = take 3 digits : chunks (drop 3 digits)

-- Apply the entered placements to a fresh copy of the scored grid.
-- A tentative peg occupies its slot and is unavailable in every other slot.
assumePlacements :: Alphabet -> String -> PositionGrid -> PositionGrid
assumePlacements pegs digits grid =
  [ PegSet.fromList [ peg | peg <- PegSet.toList choices, all (compatible (pos, peg)) assumptions ]
  | (pos, choices) <- zip [0..] grid ]
  where
    assumptions = [ (pos, peg) | (pos, digit) <- zip [0..] digits, peg <- rights [makePeg pegs digit] ]
