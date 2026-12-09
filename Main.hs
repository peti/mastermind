module Main ( main ) where

import Control.Monad
import Control.Monad.State.Strict (runState)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Mastermind.Inference
import Mastermind.Terminal
import Mastermind.Types
import qualified Mastermind.Types.PegSet as PegSet
import System.Console.GetOpt (ArgDescr(..), ArgOrder(Permute), OptDescr(..), getOpt, usageInfo)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
import Text.Printf
import Text.Read (readMaybe)

data AutoMode = AutoNone | AutoColors | AutoAll
  deriving (Eq)

data Options = Options
  { alphabetOption :: String
  , arityOption :: Arity
  , autoMode :: AutoMode
  , inferenceView :: Engine
  , hideHistoryPegs :: Bool
  , showHints :: Bool
  , showHelp :: Bool
  , secretCode :: Maybe Config
  }

-- | 'Nothing' means the user asked for help; the remaining arguments then go
-- unchecked.
parseOptions :: [String] -> Either String (Maybe (Rules, Options))
parseOptions args = first (++ helpText) $
  case getOpt Permute optionDescriptors args of
    (updates, operands, []) -> do
      options <- foldl (flip ($)) defaults <$> sequence updates
      if showHelp options then pure Nothing else do
        rules <- first (++ "\n") (makeAlphabet (alphabetOption options) >>= makeRules (arityOption options))
        secret <- parseSecret rules operands
        pure (Just (rules, options { secretCode = secret }))
    (_, _, errors) -> Left (concat errors)
  where
    defaults = Options
      { alphabetOption = defaultAlphabet
      , arityOption = defaultArity
      , autoMode = AutoNone
      , inferenceView = Human
      , hideHistoryPegs = True
      , showHints = False
      , showHelp = False
      , secretCode = Nothing
      }
    parseSecret _ [] = Right Nothing
    parseSecret rules [code] = Just <$> first (\reason -> "Invalid secret code " ++ show code ++ ": " ++ reason ++ "\n")
                                      (parseConfig rules code)
    parseSecret _ _ = Left "Expected at most one secret code.\n"

defaultAlphabet :: String
defaultAlphabet = "0123456789"

defaultArity :: Arity
defaultArity = 5

helpText :: String
helpText = usageInfo "Usage: mastermind [OPTIONS] [CODE]\nOmit CODE to generate a random secret." optionDescriptors

optionDescriptors :: [OptDescr (Either String (Options -> Options))]
optionDescriptors =
  [ Option [] ["alphabet"] (ReqArg (Right . setAlphabet) "PEGS")
      ("Choose distinct ASCII letters or digits as pegs (default: " ++ defaultAlphabet ++ ")")
  , Option [] ["positions"] (ReqArg parsePositions "N")
      ("Set the number of slots (default: " ++ show defaultArity ++ ")")
  , Option [] ["auto", "automatic"] (OptArg parseAuto "none|colors|all") "Set automation (bare option means all)"
  , Option [] ["manual"] (NoArg (Right (setAuto AutoNone))) "Enter every guess manually (default)"
  , Option [] ["inference"] (ReqArg parseInference "human|computer") "Choose the starting inference view and automatic solver (default: human)"
  , Option [] ["hide"] (ReqArg parseHide "yes|no") "Hide excluded pegs in terminal history (default: yes)"
  , Option [] ["hints"] (OptArg parseHints "yes|no") "Show advisory hints (default: no)"
  , Option [] ["help"] (NoArg (Right (\options -> options { showHelp = True }))) "Show this help"
  ]
  where
    setAlphabet pegs options = options { alphabetOption = pegs }
    setPositions count options = options { arityOption = count }
    parsePositions value = case readMaybe value of
      Just n | n > 0 && n <= toInteger (maxBound :: Int) -> Right (setPositions (fromInteger n))
      _ -> Left ("Invalid value for --positions (expected a positive integer): " ++ show value ++ "\n")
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
  parsed <- getArgs >>= either die pure . parseOptions
  maybe (putStr helpText) (uncurry runGame) parsed

runGame :: Rules -> Options -> IO ()
runGame rules options = do
  cfg <- maybe (genConfig rules) pure (secretCode options)
  let mode = autoMode options
      engine = if mode == AutoNone then Human else inferenceView options
      play prompt report = playRounds rules cfg engine mode prompt report [] (initialKnowledge rules)
  terminalResult <- if mode == AutoAll
    then Just <$> play (\_ _ -> pure Nothing) (\_ _ -> pure ())
    else withTerminal (inferenceView options) (hideHistoryPegs options) $ \terminal ->
      play (readGuess rules terminal (showHints options)) (\_ _ -> pure ())
  case terminalResult of
    Just scored -> forM_ (reverse scored) (putStrLn . formatRound rules engine)
    Nothing -> do
      printf "I picked %d pegs from %s without repetition.\n" (arity rules) (showAlphabet (alphabet rules))
      void (play (\_ _ -> readLineGuess rules) (printRound rules engine))

playRounds :: Rules -> Config -> Engine -> AutoMode
           -> ([ScoredRound] -> Knowledge -> IO (Maybe Guess))
           -> (ScoredRound -> Maybe History -> IO ()) -> [ScoredRound]
           -> Knowledge -> IO [ScoredRound]
playRounds rules cfg engine mode prompt report = go mode
  where
    go currentMode scored knowledge =
      case unambiguous rules (forEngine solvingEngine (solutions knowledge)) of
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
                  discovered = if not colorsKnown && length (PegSet.toList (confirmedColors engine updated)) == arity rules
                               then Just (history updated)
                               else Nothing
              report snapshot discovered
              go nextMode (snapshot : scored) updated
      where
        solvingEngine = if currentMode == AutoNone then Human else engine
        colorsKnown = length (PegSet.toList (confirmedColors engine knowledge)) == arity rules
        automated = currentMode == AutoAll || (currentMode == AutoColors && not colorsKnown)
        nextMode = if automated then currentMode else AutoNone

readLineGuess :: Rules -> IO (Maybe Guess)
readLineGuess rules = do
  putStr "guess> " >> hFlush stdout
  done <- isEOF
  if done then pure Nothing else do
    line <- getLine
    case words line of
      []    -> readLineGuess rules
      (w:_) -> case parseConfig rules w of
        Left err -> printf "*** %s\n" err >> readLineGuess rules
        Right guess -> pure (Just guess)

printRound :: Rules -> Engine -> ScoredRound -> Maybe History -> IO ()
printRound rules engine snapshot discovered = do
  putStrLn (formatRound rules engine snapshot)
  forM_ discovered printHistory

printHistory :: History -> IO ()
printHistory hst =
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (showPegs (fromConfig guess)) (nPos feedback) (nPegs feedback)
