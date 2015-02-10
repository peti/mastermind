{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}

import Control.Exception ( assert )
import Control.Arrow
import Data.String
import Data.Foldable ( Foldable )
import qualified Data.Foldable as Fold
import Data.List
import System.Random
import Test.SmallCheck
import Test.SmallCheck.Series

data Peg = Zero | One | Two | Three | Four | Five
  deriving (Eq, Ord, Bounded, Enum)

instance Show Peg where
  show = show . fromEnum

instance Monad m => Serial m Peg where
  series = generate $ const [minBound..maxBound]

instance Monad m => CoSerial m Peg where
  coseries = alts1

instance Random Peg where
  random = randomR (minBound::Peg, maxBound::Peg)
  randomR (a,b) g = first toEnum (randomR (fromEnum a, fromEnum b) g)

data Configuration a = Configuration a a a a
  deriving (Eq, Ord, Bounded)

instance Show a => Show (Configuration a) where
  show = concatMap show . Fold.toList

instance Foldable Configuration where
  foldr :: (a -> b -> b) -> b -> Configuration a -> b
  foldr f initial (Configuration p1 p2 p3 p4) = foldr f initial [p1,p2,p3,p4]

type Config = Configuration Peg

instance IsString Peg where
  fromString "0" = Zero
  fromString "1" = One
  fromString "2" = Two
  fromString "3" = Three
  fromString "4" = Four
  fromString "5" = Five

instance IsString a => IsString (Configuration a) where
  fromString [p1,p2,p3,p4] = Configuration (fromString [p1]) (fromString [p2]) (fromString [p3]) (fromString [p4])
  fromString str = error $ "Invalid Configuration: " ++ show str

instance Enum Config where
  toEnum i = Configuration (toEnum c1) (toEnum c2) (toEnum c3) (toEnum c4)
    where (c1,r1) = i  `divMod` (nPegs^(3::Int))
          (c2,r2) = r1 `divMod` (nPegs^(2::Int))
          (c3,r3) = r2 `divMod` (nPegs^(1::Int))
          c4      = r3
  fromEnum = snd . Fold.foldr (\p (i,n) -> (succ i, n + fromEnum p * nPegs^i)) (0::Int,0::Int)

toEnum' :: Enum a => Int -> Configuration a
toEnum' n = case unfoldr f n of
              []            -> Configuration z z z z
              [p1]          -> Configuration p1 z z z
              [p1,p2]       -> Configuration p1 p2 z z
              [p1,p2,p3]    -> Configuration p1 p2 p3 z
              [p1,p2,p3,p4] -> Configuration p1 p2 p3 p4
  where
    z = toEnum 0
    f 0 = Nothing
    f i = let (r, d) = i `divMod` nPegs in Just (toEnum d, r)

instance Monad m => Serial m Config where
  series = generate $ const [minBound..maxBound]

instance Monad m => CoSerial m Config where
  coseries = alts1

instance Random Config where
  random = randomR (minBound::Config, maxBound::Config)
  randomR (a,b) g = first toEnum (randomR (fromEnum a, fromEnum b) g)

generateValidConfig :: IO Config
generateValidConfig = fmap (validConfigs !!) (randomRIO (0, length validConfigs - 1))

configArity, nPegs :: Int
nPegs = fromEnum (maxBound :: Peg) + 1
configArity = length (Fold.toList (minBound::Config))

data Match = Match { hit :: Int, color :: Int }   -- perfect hits first, then color hits that miss position
  deriving (Eq, Ord, Bounded)

instance Show Match where
  show m = concat ["[", show (hit m), "/", show (color m), "]"]

type Guess = Config

match :: Config -> Guess -> Match
match c@(Configuration c1 c2 c3 c4) g@(Configuration g1 g2 g3 g4) =
  let
    colors  = [c1,c2,c3,c4]
    guesses = [g1,g2,g3,g4]

    isHit, isPegHit :: Peg -> Peg -> Int -- these return 1 on success, 0 on miss
    isHit x y      = if x == y then 1 else 0
    isPegHit x y = if x /= y && x `elem` guesses then 1 else 0

    perfectHits = sum (zipWith isHit colors guesses)
    colorHits   = sum (zipWith isPegHit colors guesses)
  in
    assert (isValid c) $
      assert (isValid g) $
        Match perfectHits colorHits

validConfigs :: [Config]
validConfigs = filter isValid [minBound..maxBound]

data Round = Round Guess Match
  deriving (Eq)

instance Show Round where
  show (Round guess result) = unwords [ show guess, show result ]
  showList = showString . intercalate ", " . map show

isPossibleConfig :: [Round] -> Config -> Bool
isPossibleConfig rs cfg = all (\(Round g m) -> match cfg g == m) rs

possibleConfigs :: [Round] -> [Config]
possibleConfigs rs = filter (isPossibleConfig rs) validConfigs

isEnumerable :: (Enum a, Eq a) => a -> Bool
isEnumerable cfg = toEnum (fromEnum cfg) == cfg

isValid :: Config -> Bool
isValid (Configuration c1 c2 c3 c4) = length (nub [c1,c2,c3,c4]) == 4

prop_colorIsEnumerable :: Peg -> Bool
prop_colorIsEnumerable = isEnumerable

prop_configIsEnumerable :: Config -> Bool
prop_configIsEnumerable = isEnumerable

prop_validConfigExists :: Monad m => Property m
prop_validConfigExists = exists $ \cfg -> isValid cfg

prop_numberOfMatchesIsInRange :: Monad m => Property m
prop_numberOfMatchesIsInRange =
  over (generate $ \i -> take (2^i) validConfigs) $ \c ->
   over (generate $ const validConfigs) $ \g ->
     let Match x y = match c g in x + y <= nPegs

check :: IO ()
check = do
  smallCheck 0 prop_colorIsEnumerable
  smallCheck 0 prop_configIsEnumerable
  smallCheck 0 prop_validConfigExists
  smallCheck 5 prop_numberOfMatchesIsInRange

play :: Config -> [Round] -> IO ()
play cfg rs =
  case possibleConfigs rs of
    []  -> fail "*** something really strange has happened"
    [x] -> putStrLn ("deduced " ++ show x ++ " after guesses: " ++ show (reverse rs))
    x:_ -> play cfg (Round x (match cfg x) : rs)

main :: IO ()
main = do
  check
  cfg <- generateValidConfig
  putStrLn ("picking " ++ show cfg)
  play cfg []

evaluate :: Config -> [Guess] -> (Match, [(Config, Int)])
evaluate cfg guesses =
  let rounds = [ Round guess (match cfg guess) | guess <- guesses ]
      options = possibleConfigs rounds
      score c o = length (possibleConfigs (Round o (match c o) : rounds))
  in
    (match cfg (last guesses), [ (guess, maximum (map (score guess) options)) | guess <- options ])
