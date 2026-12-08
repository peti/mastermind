module Main ( main ) where

import Control.Monad
import Control.Monad.State.Strict (evalState, runState)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isNothing)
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
  , showHints :: Bool
  , showHelp :: Bool
  , secretCode :: Maybe Config
  }

parseOptions :: [String] -> Either String Options
parseOptions args = first (++ helpText) $
  case getOpt Permute optionDescriptors args of
    (updates, operands, []) -> do
      options <- foldl (flip ($)) (Options AutoNone False False Nothing) <$> sequence updates
      secret <- parseSecret operands
      pure options { secretCode = secret }
    (_, _, errors) -> Left (concat errors)
  where
    parseSecret [] = Right Nothing
    parseSecret [code] = Just <$> first (\reason -> "Invalid secret code " ++ show code ++ ": " ++ reason ++ "\n")
                                      (toConfig' code)
    parseSecret _ = Left "Expected at most one secret code.\n"

helpText :: String
helpText = usageInfo "Usage: master-mind [OPTIONS] [CODE]\nOmit CODE to generate a random secret." optionDescriptors

optionDescriptors :: [OptDescr (Either String (Options -> Options))]
optionDescriptors =
  [ Option [] ["auto"] (OptArg parseAuto "none|colors|all") "Set automation (bare --auto means all)"
  , Option [] ["manual"] (NoArg (Right (setAuto AutoNone))) "Enter every guess manually (default)"
  , Option [] ["hints"] (OptArg parseHints "yes|no") "Show advisory hints (default: no)"
  , Option [] ["help"] (NoArg (Right (\options -> options { showHelp = True }))) "Show this help"
  ]
  where
    setAuto mode options = options { autoMode = mode }
    setHints enabled options = options { showHints = enabled }
    parseAuto value = case fromMaybe "all" value of
      "none"   -> Right (setAuto AutoNone)
      "colors" -> Right (setAuto AutoColors)
      "all"    -> Right (setAuto AutoAll)
      invalid  -> Left ("Invalid value for --auto: " ++ show invalid ++ "\n")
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
  let session prompt = playRounds cfg (autoMode options) prompt (\_ _ -> pure ()) [] initialKnowledge
  terminalResult <- if autoMode options == AutoAll
    then Just <$> session (\_ _ _ _ -> pure Nothing)
    else withTerminal $ \terminal -> session (readGuess terminal (showHints options))
  case terminalResult of
    Just (scored, final) ->
      forM_ (reverse scored) (putStrLn . formatHistoryRound (concat (solutions final)))
    Nothing -> do
      printf "I picked %d digits out of %s without repetition.\n" arity alphabet
      void (playRounds cfg (autoMode options) (\_ _ _ _ -> readLineGuess) printRound [] initialKnowledge)

playRounds :: Config -> AutoMode -> (Guess -> PegSet -> [ScoredRound] -> PositionGrid -> IO (Maybe Guess))
           -> (ScoredRound -> Maybe (PegSet, History) -> IO ()) -> [ScoredRound]
           -> Knowledge -> IO ([ScoredRound], Knowledge)
playRounds cfg mode prompt report scored knowledge =
  case unambiguous (solutions knowledge) of
    Just _ -> pure (scored, knowledge)
    Nothing -> do
      let colors = knownColors (phase knowledge)
          automated = mode == AutoAll || (mode == AutoColors && isNothing colors)
          requiredColors = case phase knowledge of
            DiscoverColors partial -> present partial
            ResolvePositions pegs -> pegs
          suggestion = evalState makeGuess knowledge
      guess <- if automated then pure (Just suggestion)
                            else prompt suggestion requiredColors scored (solutions knowledge)
      case guess of
        Nothing -> pure (scored, knowledge)
        Just submitted -> do
          let entry = (submitted, match cfg submitted)
              (grid, updated) = runState (newRound entry) knowledge
              snapshot = (entry, grid)
              discovered = if isNothing colors
                           then fmap (\pegs -> (pegs, history updated)) (knownColors (phase updated))
                           else Nothing
          report snapshot discovered
          playRounds cfg mode prompt report (snapshot : scored) updated
  where
    knownColors (DiscoverColors _) = Nothing
    knownColors (ResolvePositions pegs) = Just pegs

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

printRound :: ScoredRound -> Maybe (PegSet, History) -> IO ()
printRound snapshot discovered = do
  putStrLn (formatRound snapshot)
  forM_ discovered (uncurry printHistory)

printHistory :: PegSet -> History -> IO ()
printHistory pegs hst =
  forM_ (reverse hst) $ \(guess, feedback) ->
    printf "%s    [%d/%d]\n" (maskWrongPegs pegs guess) (nPos feedback) (nPegs feedback)
