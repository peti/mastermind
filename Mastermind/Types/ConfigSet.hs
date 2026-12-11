{-# LANGUAGE BangPatterns #-}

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

import Control.Concurrent (forkFinally, getNumCapabilities)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (evaluate, throwIO)
import Control.Monad (forM_, replicateM, void)
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.Array.IO (IOUArray)
import Data.Array.ST (newArray, newArray_, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unsafe (unsafeFreeze)
import Data.Bits (setBit, testBit)
import Data.Word (Word64, Word8)
import Mastermind.Types.Config
import Mastermind.Types.History
import Mastermind.Types.Peg
import Mastermind.Types.Rules
import Mastermind.Types.Score
import System.IO.Unsafe (unsafePerformIO)

-- The ASCII codes of all configurations in one unboxed array: width bytes
-- per configuration, configuration i at offset i * width. The fields are
-- strict and every operation builds its whole result, so a set never holds
-- unevaluated configurations.
data ConfigSet = ConfigSet !Int !Int !(UArray Int Word8)  -- width, size, bytes

-- Render sets like lists of their configurations.
instance Show ConfigSet where
  showsPrec d = showsPrec d . toList

-- All arrangements of width distinct pegs, in lexicographic order of the
-- pegs' positions in the alphabet. The arrangements that share their first
-- pegs form one block of known size and offset, so the blocks fill the
-- array in parallel. Within a block, fill depth first: the prefix buffer
-- holds the pegs chosen so far, and every complete prefix is copied out as
-- the next configuration.
--
-- unsafePerformIO is safe here: the array escapes only once frozen, and
-- every block writes only its own bytes. Count in Integer first: the bytes
-- of a large space overflow Int, and the unchecked writes would then run
-- past the end of an undersized array.
configSpace :: Rules -> ConfigSet
configSpace rules
  | toInteger width * exactCount > toInteger (maxBound :: Int) =
      error ("ConfigSet.configSpace: " ++ show exactCount ++ " configurations are too many for an exhaustive search")
  | otherwise = unsafePerformIO $ do
      out <- newBytes (width * count)
      runParallel [ fillBlock out fixed (n * blockSize) | (n, fixed) <- zip [0 ..] (arrangementsOf depth) ]
      ConfigSet width count <$> unsafeFreeze out
  where
    width = arity rules
    pegs = map fromPeg (alphabetPegs (alphabet rules))
    pegCount = length pegs
    codes = listArray (0, pegCount - 1) pegs :: UArray Int Word8
    exactCount = arrangementCount pegCount width
    count = fromInteger exactCount
    -- Fix the first two pegs of every block, unless the space is too small
    -- to be worth splitting.
    depth
      | count < chunkSize = 0
      | otherwise = min 2 width
    blockSize = fromInteger (arrangementCount (pegCount - depth) (width - depth))
    -- The alphabet indices of all arrangements of k pegs, in lexicographic order.
    arrangementsOf :: Int -> [[Int]]
    arrangementsOf k = go k []
      where
        go 0 chosen = [reverse chosen]
        go n chosen = concat [ go (n - 1) (p : chosen) | p <- [0 .. pegCount - 1], p `notElem` chosen ]
    fillBlock :: IOUArray Int Word8 -> [Int] -> Int -> IO ()
    fillBlock out fixed base = do
      prefix <- newBytes width
      forM_ (zip [0 ..] fixed) $ \(j, p) -> unsafeWrite prefix j (unsafeAt codes p)
      let place :: Int -> Word64 -> Int -> IO Int
          place j used next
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
      void (place (length fixed) (foldl' setBit 0 fixed) base)

-- The number of arrangements of k out of n distinct pegs.
arrangementCount :: Int -> Int -> Integer
arrangementCount n k = product [toInteger (n - k + 1) .. toInteger n]

size :: ConfigSet -> Int
size (ConfigSet _ count _) = count

index :: ConfigSet -> Int -> Config
index (ConfigSet width count bytes) i
  | i < 0 || i >= count = error ("ConfigSet.index: " ++ show i ++ " is out of range")
  | otherwise = unsafeToConfig [ unsafeToPeg (unsafeAt bytes (i * width + j)) | j <- [0 .. width - 1] ]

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
-- ascending order. Mark the chunks in parallel; a peg occurs at a position
-- if some chunk marked it there.
pegsByPosition :: ConfigSet -> [[Peg]]
pegsByPosition (ConfigSet width count bytes) =
  [ [ unsafeToPeg (fromIntegral code) | code <- [0 .. 127], any (\seen -> unsafeAt seen (j * 128 + code) /= 0) parts ]
  | j <- [0 .. width - 1] ]
  where
    parts = parallelMap (uncurry (markPositions width bytes)) (chunkRanges count)

-- The pegs that occur in every configuration, in ascending order. A
-- configuration uses each peg at most once, so counting all bytes counts
-- the configurations that contain each peg. Count the chunks in parallel
-- and add up their counts.
commonPegs :: ConfigSet -> [Peg]
commonPegs (ConfigSet width count bytes)
  | count == 0 = []
  | otherwise = [ unsafeToPeg (fromIntegral code) | code <- [0 .. 127], sum [ unsafeAt part code | part <- parts ] == count ]
  where
    parts = parallelMap (\(lo, hi) -> countPegs bytes (lo * width) (hi * width)) (chunkRanges count)

-- Mark the pegs at every position of the configurations lo .. hi - 1: the
-- mark of peg code c at position j is at j * 128 + c. Pegs are ASCII codes,
-- so 128 marks per position suffice. The marks are bytes: Bools would be
-- packed into bits, and setting one would read and write a whole word.
markPositions :: Int -> UArray Int Word8 -> Int -> Int -> UArray Int Word8
markPositions width bytes lo hi = runSTUArray $ do
  marks <- newArray (0, width * 128 - 1) 0
  forM_ [lo .. hi - 1] $ \i ->
    forM_ [0 .. width - 1] $ \j ->
      unsafeWrite marks (j * 128 + fromIntegral (unsafeAt bytes (i * width + j))) 1
  pure marks

-- Count the peg codes in the bytes lo .. hi - 1.
countPegs :: UArray Int Word8 -> Int -> Int -> UArray Int Int
countPegs bytes lo hi = runSTUArray $ do
  counts <- newArray (0, 127) 0
  forM_ [lo .. hi - 1] $ \k -> do
    let code = fromIntegral (unsafeAt bytes k)
    unsafeRead counts code >>= unsafeWrite counts code . (+ 1)
  pure counts

-- Keep the configurations whose position satisfies the predicate. Split
-- the set into chunks and process them in parallel, in two passes: mark and
-- count the survivors of every chunk, then copy them out at the offset that
-- the counts of the earlier chunks determine. The result array gets exactly
-- the right size.
--
-- unsafePerformIO is safe here: the arrays escape only once frozen, and
-- every chunk writes only its own marks, count, and output bytes. The marks
-- are bytes, not Bools: an unboxed Bool array packs them into bits, and two
-- chunks that write bits of the same word would race.
select :: (Int -> Bool) -> ConfigSet -> ConfigSet
select keep (ConfigSet width count bytes) = unsafePerformIO $ do
  marks <- newBytes count
  tallies <- newArray_ (0, length chunks - 1) :: IO (IOUArray Int Int)
  runParallel [ mark marks lo hi >>= unsafeWrite tallies c | (c, (lo, hi)) <- zip [0 ..] chunks ]
  counts <- mapM (unsafeRead tallies) [0 .. length chunks - 1]
  let offsets = scanl (+) 0 counts
      survivors = last offsets
  out <- newBytes (width * survivors)
  runParallel [ copy marks out lo hi offset | ((lo, hi), offset) <- zip chunks offsets ]
  ConfigSet width survivors <$> unsafeFreeze out
  where
    chunks = chunkRanges count
    mark :: IOUArray Int Word8 -> Int -> Int -> IO Int
    mark marks lo hi = go lo 0
      where
        go :: Int -> Int -> IO Int
        go i !survivors
          | i == hi = pure survivors
          | keep i = unsafeWrite marks i 1 >> go (i + 1) (survivors + 1)
          | otherwise = unsafeWrite marks i 0 >> go (i + 1) survivors
    copy :: IOUArray Int Word8 -> IOUArray Int Word8 -> Int -> Int -> Int -> IO ()
    copy marks out lo hi = go lo
      where
        go :: Int -> Int -> IO ()
        go i n
          | i == hi = pure ()
          | otherwise = do
              kept <- unsafeRead marks i
              if kept == 0 then go (i + 1) n else do
                forM_ [0 .. width - 1] $ \j -> unsafeWrite out (n * width + j) (unsafeAt bytes (i * width + j))
                go (i + 1) (n + 1)

-- The number of configurations in one unit of parallel work. Smaller sets
-- stay on the calling thread.
chunkSize :: Int
chunkSize = 65536

-- Split the configurations 0 .. count - 1 into ranges lo .. hi - 1 of at
-- most chunkSize configurations each.
chunkRanges :: Int -> [(Int, Int)]
chunkRanges count = [ (lo, min count (lo + chunkSize)) | lo <- [0, chunkSize .. count - 1] ]

-- Map the function over the list in parallel, evaluating every result to
-- weak head normal form. Meant for results such as unboxed arrays, which
-- that evaluates completely.
--
-- unsafePerformIO is safe here: every job writes only its own result, and
-- the results escape only once all jobs are done.
parallelMap :: (a -> b) -> [a] -> [b]
parallelMap f xs = unsafePerformIO $ do
  results <- mapM (const newEmptyMVar) xs
  runParallel [ evaluate (f x) >>= putMVar result | (x, result) <- zip xs results ]
  mapM takeMVar results

-- Run the jobs on all capabilities. The workers take jobs from a shared
-- queue, so a slow job does not hold up the others. Wait for all workers,
-- then rethrow the first exception that a worker died of.
runParallel :: [IO ()] -> IO ()
runParallel [] = pure ()
runParallel [job] = job
runParallel jobs = do
  capabilities <- getNumCapabilities
  queue <- newMVar jobs
  let worker = do
        next <- modifyMVar queue $ \pending -> pure $ case pending of
          [] -> ([], Nothing)
          job : rest -> (rest, Just job)
        mapM_ (>> worker) next
  results <- replicateM (min capabilities (length jobs)) $ do
    done <- newEmptyMVar
    _ <- forkFinally worker (putMVar done)
    pure done
  outcomes <- mapM takeMVar results
  mapM_ (either throwIO pure) outcomes

newBytes :: Int -> IO (IOUArray Int Word8)
newBytes n = newArray_ (0, n - 1)
