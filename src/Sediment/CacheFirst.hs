-- |
-- Module      : Sediment.CacheFirst
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- Reads of files from the page cache first, and the attempts of a
-- question to run with its bytes in memory only: in its own thread, with
-- no thread started for its reads.
--
-- == The problem
--
-- A question runs its reads on threads of its own
-- ("Sediment.Parallel", @inParallel@ and @together@): on a
-- drive, many reads that wait at once take little more time than one.
-- When the bytes are in memory, nothing waits, and the threads only cost.
-- On testnet4, warm, one transaction in full took 84 µs of processor time
-- with its threads and 43.5 µs without; 100 transactions, 7.8 ms against
-- 4.65 ms on 4 threads of 25 each, for the same JSON (2026-12-05). A
-- thread of the runtime is cheap, but a question about one transaction
-- started a dozen of them, and each read was a @safe@ call, which hands
-- the core of the runtime over to another system thread.
--
-- == The design
--
-- A read asks the system for its bytes from the page cache only
-- ('readAt', @cbits\/sediment_cached.h@): this never waits, so it
-- is an @unsafe@ call, which keeps its core. When the bytes are not all
-- in memory, the read waits for the drive with @pread@, a @safe@ call
-- that lets the runtime go on meanwhile; but in an attempt ('fromMemory')
-- it waits for nothing and ends the attempt instead ('fromDrive').
--
-- The callers that fan reads out first try their parts in attempts, in
-- their own thread, and start threads only for the part that ended and
-- those after it, which skip their attempt: when one read is cold, the
-- next ones mostly are too ("Sediment.Parallel"). Warm, a
-- question of a few small parts starts no thread; one of many items
-- shares them among the cores, and two halves of milliseconds each still
-- run at once. Cold, the reads run at once as before, with the cost of
-- one first read twice. A part whose bytes are in memory only in part
-- runs again from its start.
--
-- Rejected:
--
-- * A fan-out by the count of items alone: it cannot tell a cold drive,
--   where one question with its reads in a row waits for each in turn.
-- * An attempt of the whole question, with its threads only when it
--   fails: a question of 100 transactions with one of them cold would run
--   the 99 others twice.
-- * Files mapped in memory, which @mincore@ could ask about: see the head
--   of "Sediment.Parallel".
--
-- GHC keeps no value of its own for each thread, so the threads in an
-- attempt are noted in sets by the number of the thread: a few hundred
-- nanoseconds for an attempt, and nothing for a read whose bytes are in
-- memory.
module Sediment.CacheFirst
  ( -- * Reads from the cache first
    readAt,

    -- * Attempts in memory only
    fromMemory,
    inMemoryOnly,
    fromDrive,
  )
where

import Control.Exception (Exception, mask, onException, throwIO, try)
import Data.Bits ((.&.))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Vector qualified as V
import Data.Word (Word64, Word8)
import Foreign.C.Error (throwErrnoIfMinus1Retry)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Ptr (Ptr)
import GHC.Conc.Sync (fromThreadId, myThreadId)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Types (COff (..), CSsize (..), Fd (..))

-- | Reads at most a count of bytes at an offset of a file into memory,
-- and gives the count read, 0 past its end. The bytes come from the page
-- cache when the first page asked is there; else the read waits for the
-- drive, or, in an attempt ('fromMemory'), ends the attempt. A read
-- gives fewer bytes than asked when the file ends first, but also when
-- only its first pages are in memory: the caller reads again from where
-- it stopped, and only 0 says that the file ends. A read that the system
-- refuses throws an 'IOError' that names the file.
readAt ::
  -- | the name of the file, for the errors
  String ->
  Fd ->
  Ptr Word8 ->
  -- | the count of bytes
  Int ->
  -- | the offset
  Int ->
  IO Int
readAt name (Fd descriptor) buffer count offset = do
  -- A copy of more than 64 kB from the cache holds the core long enough
  -- to delay the collector of every core: hand the core over for it
  let cached = if count <= 65536 then c_cachedRead else c_cachedReadSafe
  got <- cached descriptor buffer (fromIntegral count) (fromIntegral offset)
  if got >= 0
    then pure (fromIntegral got)
    else fromDrive (fromIntegral <$> throwErrnoIfMinus1Retry ("pread of " <> name) (c_pread descriptor buffer (fromIntegral count) (fromIntegral offset)))

-- | @sediment_cached_read@ of @cbits\/sediment_cached.h@:
-- it never waits for a drive.
foreign import ccall unsafe "sediment_cached_read"
  c_cachedRead :: CInt -> Ptr Word8 -> CSize -> Word64 -> IO Int64

-- | The same, for a large copy.
foreign import ccall safe "sediment_cached_read"
  c_cachedReadSafe :: CInt -> Ptr Word8 -> CSize -> Word64 -> IO Int64

-- | The call of the C library that reads at a place of a file. @safe@:
-- it waits for the drive, and the runtime goes on meanwhile.
foreign import ccall safe "pread"
  c_pread :: CInt -> Ptr Word8 -> CSize -> COff -> IO CSsize

-- | What ends an attempt: a read whose bytes are not in memory.
data NotInMemory = NotInMemory
  deriving (Show)

instance Exception NotInMemory

-- | Runs an action in an attempt: each read that would wait for the
-- drive ends it, and it then gives 'Nothing'. In an attempt already, the
-- action runs as a part of it: a read that would wait ends the attempt
-- around it.
--
-- An attempt holds for the thread that runs it, not for the threads that
-- its action starts: their reads wait for the drive, unless they run
-- attempts of their own.
fromMemory :: IO a -> IO (Maybe a)
fromMemory action = do
  thread <- threadNumber
  let threads = attempts V.! (thread .&. (stripes - 1))
  inside <- IntSet.member thread <$> readIORef threads
  if inside
    then Just <$> action
    else mask $ \restore -> do
      atomicModifyIORef' threads (\set -> (IntSet.insert thread set, ()))
      let leave = atomicModifyIORef' threads (\set -> (IntSet.delete thread set, ()))
      result <- try (restore action) `onException` leave
      leave
      pure (either (\NotInMemory -> Nothing) Just result)

-- | Whether the thread runs in an attempt ('fromMemory').
inMemoryOnly :: IO Bool
inMemoryOnly = do
  thread <- threadNumber
  IntSet.member thread <$> readIORef (attempts V.! (thread .&. (stripes - 1)))

-- | Runs a read that waits for the drive; in an attempt, ends it
-- instead. 'readAt' calls it for the bytes that are not in memory; a
-- test calls it for a read that it makes cold.
fromDrive :: IO a -> IO a
fromDrive wait = do
  inside <- inMemoryOnly
  if inside then throwIO NotInMemory else wait

-- | The number of the thread, which no other thread of the program has.
threadNumber :: IO Int
threadNumber = fromIntegral . fromThreadId <$> myThreadId

-- | The threads in an attempt, by their numbers, in sets that the
-- number picks, so that threads that enter and leave attempts at once
-- seldom change the same set.
attempts :: V.Vector (IORef IntSet)
attempts = unsafePerformIO (V.replicateM stripes (newIORef IntSet.empty))
{-# NOINLINE attempts #-}

-- | The count of sets of 'attempts': a power of 2, above the count of
-- cores of most machines.
stripes :: Int
stripes = 64
