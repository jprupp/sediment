{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- |
-- Module      : Sediment.Parallel
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The reads of a question, several at once, so that the drive has many
-- of them in its queue: a drive of flash answers 32 reads at once in
-- little more time than one.
--
-- == The design
--
-- A question about several items, such as the records of several keys,
-- runs its items so many at a time ('inParallel'), and each item may run
-- its own reads so many at a time too. The reads whose bytes are in
-- memory wait for nothing: each part first runs in the thread of the
-- question, with its bytes in memory only ("Sediment.CacheFirst"), and
-- only the parts that would wait for the drive get threads of their own.
--
-- No gate bounds the reads of all questions together. In haskoin-indexer
-- a gate was measured on mainnet with 100 questions of 135 reads at once
-- (its @docs\/design\/cost-of-questions.md@, "The cost of each
-- question"): every kind of gate made them slower, from 3 times (a
-- counter with a queue of waiters) to 100 times (a semaphore of STM,
-- whose release wakes every waiter, on reads that wait for the drive).
-- Without a gate, the 13,500 reads took 40 ms from the drive and 20 ms
-- from memory, with 171 threads of the system.
--
-- == Failures
--
-- A part is an action of @IO (Either e a)@: its failure is a value. The
-- functions here give the failure of the first part that has one, in
-- the order of the parts. A part should catch the exceptions of its own
-- reads and give them as failures: an exception of a part that runs in
-- a thread of its own ends the whole question with that exception.
module Sediment.Parallel
  ( -- * Items several at once
    pooled,
    inParallel,
    fromMemoryFirst,
    inThread,

    -- * Two parts at once
    together,
    atOnce,

    -- * A counter for threads
    Counter,
    newCounter,
    takeNext,
  )
where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (concurrently, replicateConcurrently_, wait, withAsync)
import Control.Monad (unless, void, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (isNothing)
import Data.Vector qualified as V
import Data.Vector.Mutable qualified as MV
import GHC.Exts (Int (..), MutableByteArray#, RealWorld, fetchAddIntArray#, newByteArray#, writeIntArray#)
import GHC.IO (IO (..))
import Sediment.CacheFirst (fromDrive, fromMemory)

-- | Runs an action on each item, at most so many at once, and gives the
-- results in the order of the items.
--
-- So many workers each take the next item until none is left. One thread
-- for each item, all waiting for their turn, would take 32 kB of stack
-- each: 190 MB for 5,700 items.
--
-- A worker takes the rank of its next item from a counter that it adds 1
-- to with one instruction of the processor, and writes its result at
-- that rank in an array. The workers took the items from a list in a
-- mutable reference before, and a map put their results in order:
-- 200,000 items that cost nothing took 373 ms on 4 cores that way, and
-- 26 ms this way. A change of such a reference is tried again when
-- another thread changed it meanwhile, and 32 workers on a few cores try
-- again and again.
--
-- One worker is the thread of the caller: a thread started for it would
-- cost and gain nothing.
pooled :: Int -> [a] -> (a -> IO b) -> IO [b]
pooled atOnce' items action
  | workers == 1 = mapM action items
  | otherwise = do
      next <- newCounter
      results <- MV.new count
      let worker = do
            rank <- takeNext next
            when (rank < count) $ do
              MV.write results rank =<< action (work V.! rank)
              worker
      replicateConcurrently_ workers worker
      V.toList <$> V.unsafeFreeze results
  where
    work = V.fromList items
    count = V.length work
    workers = max 1 (min atOnce' count)

-- | A count that threads take numbers from: each number once, with no
-- lock and no retry.
data Counter = Counter (MutableByteArray# RealWorld)

-- | A count that starts at 0.
newCounter :: IO Counter
newCounter = IO $ \s -> case newByteArray# 8# s of
  (# s1, bytes #) -> case writeIntArray# bytes 0# 0# s1 of
    s2 -> (# s2, Counter bytes #)

-- | The number of the count, which the count then passes.
takeNext :: Counter -> IO Int
takeNext (Counter bytes) = IO $ \s -> case fetchAddIntArray# bytes 0# 1# s of
  (# s1, taken #) -> (# s1, I# taken #)

-- | A part for each item, in the order of the items, or the failure of
-- the first item that has one. The part of an item may run its own
-- reads several at once too.
--
-- The items first run with their bytes in memory only
-- ('Sediment.CacheFirst.fromMemory'): in the thread of the caller, or,
-- for more than 'inThread' items, on as many threads as the runtime has
-- cores ('fromMemoryFirst'). The items whose reads would wait for the
-- drive then run again, so many at a time (the first argument). In an
-- attempt of the caller, such an item ends that attempt instead, so that
-- the caller runs its own parts at once.
--
-- Once an item would wait, the items not tried yet skip their attempt
-- and run with the others that wait: when one read is cold, the next
-- ones mostly are too, and each attempt that ends costs a call of the
-- system and runs its item twice. A single item runs once, in the
-- thread of the caller: it has no other to wait with.
inParallel :: Int -> (a -> IO (Either e b)) -> [a] -> IO (Either e [b])
inParallel _ action [one] = fmap (: []) <$> action one
inParallel readsAtOnce action items = do
  cores <- getNumCapabilities
  let work = V.fromList items
      count = V.length work
  -- Each item writes its result at its rank, in the first pass or in the
  -- second: no pass over the results joins the two
  results <- MV.new count
  let item rank = MV.write results rank =<< action (work V.! rank)
  waiting <- fromMemoryFirst (if count > inThread then cores else 1) count item
  unless (null waiting) $ void (fromDrive (pooled (min readsAtOnce (length waiting)) waiting item))
  sequence . V.toList <$> V.unsafeFreeze results

-- | The first pass of 'inParallel': the items of ranks 0 to the count,
-- less 1, with their bytes in memory only, on a count of threads; it
-- gives the ranks of the items that did not run, in order. One thread
-- is the thread of the caller.
--
-- Each thread runs all its items in one attempt ('fromMemory'): an
-- attempt costs a few hundred nanoseconds, as much as an item that reads
-- a few records, and a page of 200,000 transactions in haskoin-indexer
-- has tens of thousands of such items. Once an item would wait for the
-- drive, its thread stops, and the others stop before their next item.
--
-- The ranks left are those of the items that stopped their thread and
-- those that no thread took: no mark for each item, and no pass over
-- them. With such marks, a result of @Maybe@ for each item and a pass
-- that joined the two passes, the fan-out of 200,000 items that do
-- almost nothing took 36 to 38 ms on 4 cores, against 29 to 30 ms
-- without them, and 34 ms on 32 threads with no attempt, as before
-- the attempts (2026-12-05).
fromMemoryFirst :: Int -> Int -> (Int -> IO ()) -> IO [Int]
fromMemoryFirst threads count item = do
  next <- newCounter
  cold <- newIORef False
  stopped <- newIORef []
  let walk current = do
        stop <- readIORef cold
        unless stop $ do
          rank <- takeNext next
          when (rank < count) $ writeIORef current rank >> item rank >> walk current
      worker = do
        current <- newIORef 0
        done <- fromMemory (walk current)
        when (isNothing done) $ do
          writeIORef cold True
          rank <- readIORef current
          atomicModifyIORef' stopped (\ranks -> (rank : ranks, ()))
  if workers <= 1 then worker else replicateConcurrently_ workers worker
  -- The first rank that no thread took
  untaken <- takeNext next
  ranks <- readIORef stopped
  pure (sort ranks ++ [untaken .. count - 1])
  where
    workers = min threads count

-- | The most items of 'inParallel' that run their attempts in the
-- thread of the caller. A thread costs a few microseconds, and an item
-- some tens: in haskoin-indexer, the spenders of a transaction run in
-- its thread, and the 100 transactions of a question share the cores.
inThread :: Int
inThread = 8

-- | Two parts at once, or the failure of the first that has one.
--
-- The first runs with its bytes in memory only, in the thread of the
-- caller, as in 'inParallel'. When it would wait for the drive, the two
-- run at once, the second in a thread of its own, with no attempt: when
-- one read is cold, the other mostly is too. Else the second runs in an
-- attempt too, and again alone when it would wait.
--
-- Two parts whose bytes are in memory run one after the other, in the
-- thread of the caller: for parts of tens of microseconds, a thread
-- costs more than it gains. Parts of milliseconds each are better run
-- with 'atOnce'.
together :: IO (Either e a) -> IO (Either e b) -> IO (Either e (a, b))
together one other = do
  first' <- fromMemory one
  both <$> case first' of
    Nothing -> withAsync other (\later -> (,) <$> one <*> wait later)
    Just a -> (a,) <$> (maybe other pure =<< fromMemory other)
  where
    both (a, b) = (,) <$> a <*> b

-- | Two parts at once, each on a thread of its own, or the failure of
-- the first that has one: for parts that each take milliseconds.
atOnce :: IO (Either e a) -> IO (Either e b) -> IO (Either e (a, b))
atOnce one other = both <$> concurrently one other
  where
    both (a, b) = (,) <$> a <*> b
