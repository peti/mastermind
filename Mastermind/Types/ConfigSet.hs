-- Import qualified: toList is a generic name.
module Mastermind.Types.ConfigSet
  ( ConfigSet
  , configSpace
  , size
  , index
  , toList
  , filterPositions
  , filterMatching
  , pegsByPosition
  , commonPegs
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.Array.ST (STUArray, newArray, newArray_, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Array.Unsafe (unsafeFreeze)
import Data.Bits (setBit, testBit)
import Data.Word (Word64, Word8)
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

-- All arrangements of width distinct pegs, in lexicographic order of the
-- pegs' positions in the alphabet. Fill the array depth first: the prefix
-- buffer holds the pegs chosen so far, and every complete prefix is copied
-- out as the next configuration.
configSpace :: Rules -> ConfigSet
configSpace rules = runST $ do
  out <- newBytes (width * count)
  prefix <- newBytes width
  let place j used next
        | j == width = do
            forM_ [0 .. width - 1] $ \k -> unsafeRead prefix k >>= unsafeWrite out (next * width + k)
            pure (next + 1)
        | otherwise = go 0 next
        where
          go p n
            | p == pegCount = pure n
            | testBit used p = go (p + 1) n
            | otherwise = do
                unsafeWrite prefix j (unsafeAt codes p)
                place (j + 1) (setBit used p) n >>= go (p + 1)
  _ <- place 0 (0 :: Word64) 0
  ConfigSet width count <$> unsafeFreeze out
  where
    width = arity rules
    pegs = map fromPeg (alphabetPegs (alphabet rules))
    pegCount = length pegs
    codes = listArray (0, pegCount - 1) pegs :: UArray Int Word8
    count = product [pegCount - width + 1 .. pegCount]

size :: ConfigSet -> Int
size (ConfigSet _ count _) = count

index :: ConfigSet -> Int -> Config
index (ConfigSet width count bytes) i
  | i < 0 || i >= count = error ("ConfigSet.index: " ++ show i ++ " is out of range")
  | otherwise = unsafeToConfig [ unsafeToPeg (bytes ! (i * width + j)) | j <- [0 .. width - 1] ]

toList :: ConfigSet -> [Config]
toList set = map (index set) [0 .. size set - 1]

-- Keep the configurations whose peg in every position is one of the pegs
-- listed for that position. A list of the wrong length matches nothing. A
-- table marks the allowed bytes of every position, so the test costs one
-- lookup per byte.
filterPositions :: [[Peg]] -> ConfigSet -> ConfigSet
filterPositions cells set@(ConfigSet width _ bytes)
  | length cells /= width = select (const False) set
  | otherwise = select allowed set
  where
    table :: UArray Int Bool
    table = runSTUArray $ do
      marks <- newArray (0, width * 256 - 1) False
      forM_ (zip [0 ..] cells) $ \(j, pegs) ->
        forM_ pegs $ \peg -> writeArray marks (j * 256 + fromIntegral (fromPeg peg)) True
      pure marks
    allowed i = go 0
      where
        base = i * width
        go j = j == width
          || (unsafeAt table (j * 256 + fromIntegral (unsafeAt bytes (base + j))) && go (j + 1))

-- Keep the configurations c with match c guess == score, comparing the
-- bytes directly instead of building a Config for every candidate. A table maps
-- every byte to its position in the guess, or to -1 if the guess lacks it,
-- so one lookup per byte decides both the hit and the color.
filterMatching :: Round -> ConfigSet -> ConfigSet
filterMatching (guess, Score wantHits wantColors) set@(ConfigSet width _ bytes) = select matches set
  where
    slots :: UArray Int Int
    slots = runSTUArray $ do
      table <- newArray (0, 255) (-1)
      forM_ (zip [0 ..] (fromConfig guess)) $ \(j, peg) -> writeArray table (fromIntegral (fromPeg peg)) j
      pure table
    matches i = count 0 0 0
      where
        base = i * width
        count :: Int -> Int -> Int -> Bool
        count j hits colors
          | j == width = hits == wantHits && colors == wantColors
          | otherwise =
              let slot = unsafeAt slots (fromIntegral (unsafeAt bytes (base + j)))
              in if slot < 0 then count (j + 1) hits colors
                 else count (j + 1) (if slot == j then hits + 1 else hits) (colors + 1)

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
select keep (ConfigSet width count bytes) = runST build
  where
    -- Bind s so that the local loops can name the state thread.
    build :: forall s. ST s ConfigSet
    build = do
      marks <- newArray (0, max 0 (count - 1)) False :: ST s (STUArray s Int Bool)
      let mark :: Int -> Int -> ST s Int
          mark i survivors
            | i == count = pure survivors
            | keep i = unsafeWrite marks i True >> mark (i + 1) (survivors + 1)
            | otherwise = mark (i + 1) survivors
      survivors <- mark 0 0
      out <- newBytes (width * survivors)
      let copy :: Int -> Int -> ST s ()
          copy i n = when (n < survivors) $ do
            kept <- unsafeRead marks i
            if not kept then copy (i + 1) n else do
              forM_ [0 .. width - 1] $ \j -> unsafeWrite out (n * width + j) (unsafeAt bytes (i * width + j))
              copy (i + 1) (n + 1)
      copy 0 0
      ConfigSet width survivors <$> unsafeFreeze out

newBytes :: Int -> ST s (STUArray s Int Word8)
newBytes n = newArray_ (0, n - 1)
