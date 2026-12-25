{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.RunParts
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The two files of a sorted run, written by several tasks at once, each a
-- part of the records, with their checksums made meanwhile.
--
-- == A part
--
-- The parts are in the order of their keys, such as the buckets of a
-- build. A task makes the records of its part, cuts them in blocks and
-- compresses them, all beside the other tasks ("Sediment.Blocks"). Two
-- things go from each part to the next, in the order of the file:
--
-- 1. The place: where the next part starts in the two files, and the last
--    key so far. A task passes it on as soon as it has compressed its part
--    and knows its size, and then writes at its own place, beside the
--    others.
-- 2. The checksums of the two files up to there. XXH64 takes the bytes in
--    their order and cannot be put together from parts. So each task waits
--    for the checksums up to its part, adds its own bytes, which it still
--    has in memory, and passes them on. Nothing is read back.
--
-- A block starts at each part, so the last block of a part may be short.
-- The records and the reads are those of a file written in one go.
--
-- == Why no task waits for ever
--
-- The tasks take the parts in their order ("Sediment.Tasks"), and get the
-- memory of a part in that order too. So a part only waits for parts that
-- have a task and their memory, and the first of those waits for none.
-- When a task fails, the others are stopped, and the call throws its error
-- once all of them have ended.
--
-- == The memory
--
-- At most, the bytes that the caller lets the parts share, and for each
-- task the 1,024 blocks that it compresses at the moment: 4 MB, or more where
-- a record is longer than a block. The garbage of the heap adds to it, as
-- the options of the program let it. The caller says
-- what each part takes. The table of the whole run is never in memory.
--
-- == The writes to the drive
--
-- A write gives its bytes to the system, which would keep them until the
-- sync of the commit. The system is asked to start on the bytes of each part
-- at once, so that little is left for the sync.
module Sediment.RunParts
  ( RunPart (..),
    writeRunParts,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (foldM, foldM_, forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Foreign.Ptr (castPtr)
import Sediment.Blocks (lastKeyOf, noBlocks, packRising, packed)
import Sediment.Checksum (Checksum, Summing, addBytes, checksumSoFar, noBytes)
import Sediment.Drive (withFd, writeAt)
import Sediment.Run (keysBlockCount, keysEnd, movedKeys, storedKeys)
import Sediment.Tasks (giveRoom, inThreads, newRoom, takeRoom)
import System.Posix.Fcntl (Advice (AdviceDontNeed), fileAdvise)
import System.Posix.IO (OpenMode (WriteOnly))
import System.Posix.Types (Fd)

-- | A part of the records of a run.
data RunPart = RunPart
  { -- | the bytes of memory that the part takes until it is written: those
    -- that the caller needs to make it, and those of its records again, for
    -- the blocks that wait for their turn to be written: compressed, they
    -- are seldom more than the records
    memory :: !Int,
    -- | Makes the records and gives them to an action, in the order of their
    -- keys: whole records ("Sediment.RunRecord") one after the other, in one
    -- string or in several large ones, from one thread. The memory of a
    -- string is free for another use when the action returns. A part may
    -- give none.
    records :: (ByteString -> IO ()) -> IO ()
  }

-- | What the tasks pass from each part to the next.
data Turn = Turn
  { place :: !(MVar Place),
    sums :: !(MVar (Summing, Summing))
  }

-- | Where a part starts in the two files, and the last key before it.
data Place = Place
  { at :: !Int,
    keysAt :: !Int,
    lastKey :: !(Maybe ByteString)
  }

-- | Writes a run at the first path and its table of first keys at the
-- second, and gives the size of the run and the checksums of the two files.
-- The files are not synced.
--
-- Throws what a part throws, and a 'Control.Exception.IOException' for a
-- write that failed and for records that are not whole, have an empty value,
-- or have a key not above the one before, in one part or between two.
writeRunParts ::
  FilePath ->
  FilePath ->
  -- | the size of a key
  Int ->
  -- | the parts at once, at most
  Int ->
  -- | the bytes of memory that the parts share. A part that wants more
  -- than that runs alone.
  Int ->
  [RunPart] ->
  IO (Int, (Checksum, Checksum))
writeRunParts path keysPath keySize tasks memory parts = do
  forM_ [path, keysPath] (`BS.writeFile` BS.empty)
  room <- newRoom shared
  first <- newTurn
  putMVar first.place Place {at = 0, keysAt = 0, lastKey = Nothing}
  putMVar first.sums (noBytes, noBytes)
  nexts <- mapM (const newTurn) parts
  let turns = first : nexts
      end = last turns
      admit (part, _, _) = takeRoom room (share part)
  inThreads tasks (zip3 parts turns nexts) admit withFiles $ \files (part, turn, next) -> do
    writePart files part turn next
    giveRoom room (share part)
  place <- takeMVar end.place
  (records, keys) <- takeMVar end.sums
  (,) place.at <$> ((,) <$> checksumSoFar records <*> checksumSoFar keys)
  where
    shared = max 1 memory
    share part = max 0 (min shared part.memory)
    newTurn = Turn <$> newEmptyMVar <*> newEmptyMVar
    withFiles thread =
      withFd path WriteOnly $ \file ->
        withFd keysPath WriteOnly $ \keysFile -> thread (file, keysFile)
    writePart :: (Fd, Fd) -> RunPart -> Turn -> Turn -> IO ()
    writePart (file, keysFile) part turn next = do
      -- The part compressed, the last piece first
      made <- newIORef []
      let keep piece = modifyIORef' made (piece :)
      packing <- newIORef (noBlocks keySize)
      part.records $ \bytes -> readIORef packing >>= \before -> packRising keep before bytes >>= writeIORef packing
      done <- readIORef packing
      table <- packed keep done
      pieces <- reverse <$> readIORef made
      before <- takeMVar turn.place
      -- The first key of the part must be above the last key before it
      when (keysBlockCount table > 0 && maybe False (>= BS.take keySize (storedKeys table)) before.lastKey) $
        broken "the first key of a part is not above the last key of the parts before it"
      putMVar
        next.place
        Place
          { at = before.at + keysEnd table,
            keysAt = before.keysAt + BS.length (storedKeys table),
            lastKey = lastKeyOf done <|> before.lastKey
          }
      keys <- either broken pure (movedKeys before.at table)
      writePieces path file before.at pieces
      writePieces keysPath keysFile before.keysAt [keys]
      (records, tables) <- takeMVar turn.sums
      both <- (,) <$> foldM addBytes records pieces <*> addBytes tables keys
      putMVar next.sums both
    broken why = ioError (userError ("Sediment: a run: " <> why))

-- | Writes strings one after the other from a place of a file, through a
-- descriptor that no other thread uses, and has the system start to write
-- them to the drive.
writePieces :: FilePath -> Fd -> Int -> [ByteString] -> IO ()
writePieces path file start pieces = do
  foldM_ one start pieces
  -- Linux starts to write on this advice, and drops from its cache only what
  -- is on the drive. A count of 0 would stand for the rest of the file.
  when (size > 0) $ fileAdvise file (fromIntegral start) (fromIntegral size) AdviceDontNeed
  where
    size = sum (map BS.length pieces)
    one at piece = do
      unsafeUseAsCStringLen piece $ \(from, count) -> writeAt path file at (castPtr from) count
      pure (at + BS.length piece)
