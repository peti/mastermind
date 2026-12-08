-- Import qualified: filter and toList are generic names.
module Mastermind.Types.ConfigSet
  ( ConfigSet
  , configSpace
  , size
  , index
  , toList
  , filter
  , filterMatching
  , pegsByPosition
  , commonPegs
  ) where

import Prelude hiding (filter)

import Combinatorics (variate)
import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, newArray_, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Array.Unsafe (unsafeFreeze)
import Data.Word (Word8)
import Mastermind.Types.Config
import Mastermind.Types.History
import Mastermind.Types.Peg
import Mastermind.Types.Rules
import Mastermind.Types.Score

-- The ASCII codes of all configurations in one unboxed array: width bytes
-- per configuration, configuration i at offset i * width. The fields are
-- strict and every operation builds its whole result, so a set never holds
-- unevaluated configurations.
data ConfigSet = ConfigSet !Int !Int !(UArray Int Word8)  -- width, size, bytes

-- Render sets like lists of their configurations.
instance Show ConfigSet where
  showsPrec d = showsPrec d . toList

configSpace :: Rules -> ConfigSet
configSpace rules = ConfigSet width count (listArray (0, width * count - 1) bytes)
  where
    width = arity rules
    pegs = alphabetPegs (alphabet rules)
    count = product [length pegs - width + 1 .. length pegs]
    bytes = [ fromPeg peg | cfg <- variate width pegs, peg <- cfg ]

size :: ConfigSet -> Int
size (ConfigSet _ count _) = count

index :: ConfigSet -> Int -> Config
index (ConfigSet width count bytes) i
  | i < 0 || i >= count = error ("ConfigSet.index: " ++ show i ++ " is out of range")
  | otherwise = unsafeToConfig [ unsafeToPeg (bytes ! (i * width + j)) | j <- [0 .. width - 1] ]

toList :: ConfigSet -> [Config]
toList set = map (index set) [0 .. size set - 1]

filter :: (Config -> Bool) -> ConfigSet -> ConfigSet
filter keep set = select (keep . index set) set

-- Same as filter (\cfg -> match cfg guess == score), but compares the bytes
-- directly instead of building a Config for every candidate.
filterMatching :: Round -> ConfigSet -> ConfigSet
filterMatching (guess, score) set@(ConfigSet width _ bytes) = select matches set
  where
    guessed = map fromPeg (fromConfig guess)
    matches i = Score hits colors == score
      where
        byte j = bytes ! (i * width + j)
        hits = length [ () | (j, peg) <- zip [0 ..] guessed, byte j == peg ]
        colors = length [ () | j <- [0 .. width - 1], byte j `elem` guessed ]

-- For every position, the pegs that occur there in some configuration, in
-- ascending order. Pegs are ASCII codes, so 128 marks per position suffice.
pegsByPosition :: ConfigSet -> [[Peg]]
pegsByPosition (ConfigSet width count bytes) =
  [ [ unsafeToPeg (fromIntegral code) | code <- [0 .. 127], seen ! (j * 128 + code) ]
  | j <- [0 .. width - 1] ]
  where
    seen :: UArray Int Bool
    seen = runSTUArray $ do
      marks <- newArray (0, width * 128 - 1) False
      forM_ [0 .. count - 1] $ \i ->
        forM_ [0 .. width - 1] $ \j ->
          writeArray marks (j * 128 + fromIntegral (bytes ! (i * width + j))) True
      pure marks

-- The pegs that occur in every configuration, in ascending order. A
-- configuration uses each peg at most once, so counting all bytes counts
-- the configurations that contain each peg.
commonPegs :: ConfigSet -> [Peg]
commonPegs (ConfigSet width count bytes)
  | count == 0 = []
  | otherwise = [ unsafeToPeg (fromIntegral code) | code <- [0 .. 127], occurrences ! code == count ]
  where
    occurrences :: UArray Int Int
    occurrences = runSTUArray $ do
      counts <- newArray (0, 127) 0
      forM_ [0 .. width * count - 1] $ \k -> do
        let code = fromIntegral (bytes ! k)
        readArray counts code >>= writeArray counts code . (+ 1)
      pure counts

-- Keep the configurations whose position satisfies the predicate. Mark them
-- first so that the result array gets exactly the right size.
select :: (Int -> Bool) -> ConfigSet -> ConfigSet
select keep (ConfigSet width count bytes) = runST $ do
  out <- newBytes (width * survivors)
  forM_ (zip [0 ..] kept) $ \(n, i) ->
    forM_ [0 .. width - 1] $ \j ->
      writeArray out (n * width + j) (bytes ! (i * width + j))
  ConfigSet width survivors <$> unsafeFreeze out
  where
    marks = listArray (0, count - 1) (map keep [0 .. count - 1]) :: UArray Int Bool
    kept = [ i | i <- [0 .. count - 1], marks ! i ]
    survivors = length kept

newBytes :: Int -> ST s (STUArray s Int Word8)
newBytes n = newArray_ (0, n - 1)
