{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}

import Control.Exception
import Control.Arrow
import Control.Monad
import Control.Applicative
import Data.Char
import Data.List
import Data.Choose
import System.Random
import Test.SmallCheck
import Test.SmallCheck.Series

data Color = Black
           | Brown
           | Blue
           | Green
           | Red
           | Orange
           | Yellow
           | White
  deriving (Show, Read, Eq, Ord, Bounded, Enum)

instance Monad m => Serial m Color where
  series = generate $ const [minBound..maxBound]

instance Monad m => CoSerial m Color where
  coseries = alts1

instance Random Color where
  random = randomR (minBound::Color, maxBound::Color)
  randomR (a,b) g = first toEnum (randomR (fromEnum a, fromEnum b) g)

data Config = Cfg !Color !Color !Color !Color
  deriving (Show, Read, Eq, Ord, Bounded)

instance Enum Config where
  toEnum i = Cfg (toEnum c1) (toEnum c2) (toEnum c3) (toEnum c4)
    where (c1,r1) = i  `divMod` (nColors^3)
          (c2,r2) = r1 `divMod` (nColors^2)
          (c3,r3) = r2 `divMod` (nColors^1)
          c4      = r3
  fromEnum (Cfg c1 c2 c3 c4) = fromEnum c1 * nColors^3 + fromEnum c2 * nColors^2 + fromEnum c3 * nColors^1 + fromEnum c4

instance Monad m => Serial m Config where
  series = generate $ const [minBound..maxBound]

instance Monad m => CoSerial m Config where
  coseries = alts1

instance Random Config where
  random = randomR (minBound::Config, maxBound::Config)
  randomR (a,b) g = first toEnum (randomR (fromEnum a, fromEnum b) g)

generateValidConfig :: IO Config
generateValidConfig = fmap (validConfigs !!) (randomRIO (0, length validConfigs - 1))

generateGame :: Int -> IO (Config,[Round])
generateGame i = do
  cfg <- generateValidConfig
  rs <- replicateM i generateValidConfig
  return (cfg, [ Round r (match cfg r) | r <- nub rs ])

nColors, nPositions :: Int
nColors = fromEnum (maxBound :: Color) + 1
nPositions = 3

data Match = Match !Int !Int    -- perfect hits first, then color hits that miss position
  deriving (Show, Read, Eq, Ord, Bounded)

type Guess = Config

match :: Config -> Guess -> Match
match c@(Cfg c1 c2 c3 c4) g@(Cfg g1 g2 g3 g4) =
  let
    colors  = [c1,c2,c3,c4]
    guesses = [g1,g2,g3,g4]

    isHit, isColorHit :: Color -> Color -> Int -- these return 1 on success, 0 on miss
    isHit x y      = if x == y then 1 else 0
    isColorHit x y = if x /= y && x `elem` guesses then 1 else 0

    perfectHits = sum (zipWith isHit colors guesses)
    colorHits   = sum (zipWith isColorHit colors guesses)
  in
    assert (isValid c) $
      assert (isValid g) $
        Match perfectHits colorHits

validConfigs :: [Config]
validConfigs = filter isValid [minBound..maxBound]

data Round = Round !Guess !Match
  deriving (Show, Read, Eq)

possibleConfig :: [Round] -> Config -> Bool
possibleConfig rs cfg = all (\(Round g m) -> match cfg g == m) rs

possibleConfigs :: [Round] -> [Config]
possibleConfigs rs = filter (possibleConfig rs) validConfigs

isEnumerable :: (Enum a, Eq a) => a -> Bool
isEnumerable cfg = toEnum (fromEnum cfg) == cfg

isValid :: Config -> Bool
isValid (Cfg c1 c2 c3 c4) = length (nub [c1,c2,c3,c4]) == 4

prop_colorIsEnumerable :: Color -> Bool
prop_colorIsEnumerable = isEnumerable

prop_configIsEnumerable :: Config -> Bool
prop_configIsEnumerable = isEnumerable

prop_validConfigExists :: Monad m => Property m
prop_validConfigExists = exists $ \cfg -> isValid cfg

prop_numberOfMatchesIsInRange :: Monad m => Property m
prop_numberOfMatchesIsInRange =
  over (generate $ \i -> take (2^i) validConfigs) $ \c ->
   over (generate $ const validConfigs) $ \g ->
     let Match x y = match c g in x + y <= nColors

check :: IO ()
check = do
  smallCheck 0 prop_colorIsEnumerable
  smallCheck 0 prop_configIsEnumerable
  smallCheck 0 prop_validConfigExists
  smallCheck 5 prop_numberOfMatchesIsInRange

play :: Config -> [Round] -> IO ()
play cfg rs =
  case possibleConfigs rs of
    []   -> fail "*** something really strange has happened"
    x:[] -> putStrLn ("deduced " ++ show x ++ " after " ++ show (length rs) ++ " rounds")
    x:_  -> play cfg (Round x (match cfg x) : rs)

main :: IO ()
main = do
  check
  cfg <- generateValidConfig
  putStrLn ("picking " ++ show cfg)
  play cfg []

genAll :: [[[Color]]]
genAll = map permutations $ genOne (Just (8 `choose` 4))
  where
    genOne choice = case choice of
      Just choice' -> map toEnum (Data.Choose.elems choice') : genOne (Data.Choose.next choice')
      Nothing      -> []

genTex :: String
genTex = fmtLine $ map (fmtGroup . map (concatMap toTex)) genAll
  where
    toTex :: Color -> String
    toTex c = "\\fcolorbox{black}{" ++ map toLower (show c) ++ "}{~}"

    fmtGroup :: [String] -> String
    fmtGroup ls = "\\begin{minipage}[t]{.072\\columnwidth}" ++ intercalate "\\\\\n  " ls ++ "\n\\end{minipage}\n"

    fmtLine :: [String] -> String
    fmtLine [] = []
    fmtLine ls = intercalate "\\hfill\n" l ++ "\n\\medskip\n\n" ++ fmtLine ls'
      where i = min (length ls) itemsPerLine
            (l,ls') = splitAt i ls
            itemsPerLine = 12
