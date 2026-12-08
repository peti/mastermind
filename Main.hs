module Main ( main ) where

import Control.Monad
import Control.Monad.State.Strict (runState)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Mastermind.Inference
import Mastermind.Terminal
import Mastermind.Types
import System.Console.GetOpt (ArgDescr(..), ArgOrder(Permute), OptDescr(..), getOpt, usageInfo)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
import Text.Printf

data AutoMode = AutoNone | AutoColors | AutoAll
  deriving (Eq)

data Options = Options
  { autoMode :: AutoMode
  , inferenceView :: Engine
  , hideHistoryPegs :: Bool
  , showHints :: Bool
  , showHelp :: Bool
  , secretCode :: Maybe Config
  }

parseOptions :: [String] -> Either String Options
parseOptions args = first (++ helpText) $
  case getOpt Permute optionDescriptors args of
    (updates, operands, []) -> do
      options <- foldl (flip ($)) defaults <$> sequence updates
      secret <- parseSecret operands
      pure options { secretCode = secret }
    (_, _, errors) -> Left (concat errors)
  where
    defaults = Options
      { autoMode = AutoNone
      , inferenceView = Human
      , hideHistoryPegs = True
      , showHints = False
      , showHelp = False
      , secretCode = Nothing
      }
    parseSecret [] = Right Nothing
    parseSecret [code] = Just <$> first (\reason -> "Invalid secret code " ++ show code ++ ": " ++ reason ++ "\n")
                                      (toConfig' code)
    parseSecret _ = Left "Expected at most one secret code.\n"

helpText :: String
helpText = usageInfo "Usage: master-mind [OPTIONS] [CODE]\nOmit CODE to generate a random secret." optionDescriptors

optionDescriptors :: [OptDescr (Either String (Options -> Options))]
optionDescriptors =
  [ Option [] ["auto", "automatic"] (OptArg parseAuto "none|colors|all") "Set automation (bare option means all)"
  , Option [] ["manual"] (NoArg (Right (setAuto AutoNone))) "Enter every guess manually (default)"
  , Option [] ["inference"] (ReqArg parseInference "human|computer") "Choose the starting inference view and automatic solver (default: human)"
  , Option [] ["hide"] (ReqArg parseHide "yes|no") "Hide excluded pegs in terminal history (default: yes)"
  , Option [] ["hints"] (OptArg parseHints "yes|no") "Show advisory hints (default: no)"
  , Option [] ["help"] (NoArg (Right (\options -> options { showHelp = True }))) "Show this help"
  ]
  where
    setAuto mode options = options { autoMode = mode }
    setInference engine options = options { inferenceView = engine }
    setHide enabled options = options { hideHistoryPegs = enabled }
    setHints enabled options = options { showHints = enabled }
    parseAuto value = case fromMaybe "all" value of
      "none"   -> Right (setAuto AutoNone)
      "colors" -> Right (setAuto AutoColors)
      "all"    -> Right (setAuto AutoAll)
      invalid  -> Left ("Invalid value for --auto/--automatic: " ++ show invalid ++ "\n")
    parseInference value = case value of
      "human"    -> Right (setInference Human)
      "computer" -> Right (setInference Exhaustive)
      invalid    -> Left ("Invalid value for --inference: " ++ show invalid ++ "\n")
    parseHide value = case value of
      "yes"   -> Right (setHide True)
      "no"    -> Right (setHide False)
      invalid -> Left ("Invalid value for --hide: " ++ show invalid ++ "\n")
    parseHints value = case fromMaybe "yes" value of
      "yes"   -> Right (setHints True)
      "no"    -> Right (setHints False)
      invalid -> Left ("Invalid value for --hints: " ++ show invalid ++ "\n")

main :: IO ()
main = do
  options <- getArgs >>= either die pure . parseOptions
  if showHelp options then putStr helpText else runGame options

runGame :: Options -> IO ()
runGame options = do
  cfg <- maybe genConfig pure (secretCode options)
  let mode = autoMode options
      engine = if mode == AutoNone then Human else inferenceView options
      play prompt report = playRounds cfg engine mode prompt report [] initialKnowledge
  terminalResult <- if mode == AutoAll
    then Just <$> play (\_ _ -> pure Nothing) (\_ _ -> pure ())
    else withTerminal (inferenceView options) (hideHistoryPegs options) $ \terminal ->
      play (readGuess terminal (showHints options)) (\_ _ -> pure ())
  case terminalResult of
    Just scored -> forM_ (reverse scored) (putStrLn . formatRound engine)
    Nothing -> do
      printf "I picked %d digits out of %s without repetition.\n" arity alphabet
      void (play (\_ _ -> readLineGuess) (printRound engine))

playRounds :: Config -> Engine -> AutoMode
           -> ([ScoredRound] -> Knowledge -> IO (Maybe Guess))
           -> (ScoredRound -> Maybe History -> IO ()) -> [ScoredRound]
           -> Knowledge -> IO [ScoredRound]
playRounds cfg engine mode prompt report = go mode
  where
    go currentMode scored knowledge =
      case unambiguous (forEngine solvingEngine (solutions knowledge)) of
        Just _ -> pure scored
        Nothing -> do
          guess <- if automated then Just <$> makeGuess engine knowledge
                                else prompt scored knowledge
          case guess of
            Nothing -> pure scored
            Just submitted -> do
              let entry = (submitted, match cfg submitted)
                  (grids, updated) = runState (newRound entry) knowledge
                  snapshot = (entry, grids)
                  discovered = if not colorsKnown && length (confirmedColors engine updated) == arity
                               then Just (history updated)
                               else Nothing
              report snapshot discovered
              go nextMode (snapshot : scored) updated
      where
        solvingEngine = if currentMode == AutoNone then Human else engine
        colorsKnown = length (confirmedColors engine knowledge) == arity
        automated = currentMode == AutoAll || (currentMode == AutoColors && not colorsKnown)
        nextMode = if automated then currentMode else AutoNone

readLineGuess :: IO (Maybe Guess)
readLineGuess = do
  putStr "guess> " >> hFlush stdout
  done <- isEOF
  if done then pure Nothing else do
    line <- getLine
    case words line of
      []    -> readLineGuess
      (w:_) -> case toConfig' w of
        Left err -> printf "*** %s\n" err >> readLineGuess
        Right guess -> pure (Just guess)

printRound :: Engine -> ScoredRound -> Maybe History -> IO ()
printRound engine snapshot discovered = do
  putStrLn (formatRound engine snapshot)
  forM_ discovered printHistory

printHistory :: History -> IO ()
printHistory hst =
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (fromConfig guess) (nPos feedback) (nPegs feedback)
