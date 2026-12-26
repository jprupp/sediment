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
-- The two files of a sorted run, made by several tasks at once, each a
-- part of the records, and written by one thread, with their checksums
-- made meanwhile.
--
-- == The tasks and the writer
--
-- The parts are in the order of their keys, such as the buckets of a
-- build. A task makes the records of its part, cuts them in blocks and
-- compresses them, all beside the other tasks ("Sediment.Blocks"), and
-- then goes on to the next part that no task has. One thread more, the
-- writer, takes the parts that are made in the order of the file: it
-- writes the bytes of each, and adds them to the checksums of the two
-- files, which take the bytes in their order. Nothing is read back.
--
-- So a task never waits for the drive, nor for the part before its own:
-- what is made waits in memory for the writer.
--
-- A block starts at each part, so the last block of a part may be short.
-- The records and the reads are those of a file written in one go.
--
-- Rejected: a writer in each task, which passed the place and the
-- checksums from each part to the next. One write that the drive held up
-- stopped all the tasks after it: a third of their time in the first
-- build of a store of Bitcoin.
--
-- == Why no task waits for ever
--
-- The tasks take the parts in their order ("Sediment.Tasks"), and get the
-- memory of a part in that order too. So the part that the writer waits
-- for has its memory before every part after it, and ends. When a task or
-- the writer fails, the others are stopped, and the call throws its error
-- once all of them have ended.
--
-- == The memory
--
-- At most, the bytes that the caller lets the parts share, and for each
-- task the 1,024 blocks that it compresses at the moment: 4 MB, or more where
-- a record is longer than a block. The garbage of the heap adds to it, as
-- the options of the program let it. The caller says
-- what each part takes to be made; a part that is made keeps only the
-- bytes that it has for the writer, and gives the others back. The table
-- of the whole run is never in memory.
--
-- The bytes that wait for the writer are in memory of the C heap, which the
-- writer frees as soon as it has written them. Rejected: to leave them to
-- the garbage collector, which lets the heap grow to twice what it held.
-- With a drive slower than the tasks, gigabytes wait, and twice as many
-- were taken.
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
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate)
import Control.Monad (foldM, foldM_, forM, forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Foreign.ForeignPtr (finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (finalizerFree, mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Sediment.Blocks (lastKeyOf, noBlocks, packRising, packed)
import Sediment.Checksum (Checksum, Summing, addBytes, checksumSoFar, noBytes)
import Sediment.Drive (startToDrive, withFd, writeAt)
import Sediment.Run (FirstKeys, keysBlockCount, keysEnd, movedKeys, storedKeys)
import Sediment.Tasks (giveRoom, inThreads, newRoom, takeRoom)
import System.Posix.IO (OpenMode (WriteOnly))
import System.Posix.Types (Fd)

-- | A part of the records of a run.
data RunPart = RunPart
  { -- | the bytes of memory that the part takes until it is written: those
    -- that the caller needs to make it, and those of its records again, for
    -- the blocks that wait for the writer: compressed, they are seldom more
    -- than the records
    memory :: !Int,
    -- | Makes the records and gives them to an action, in the order of their
    -- keys: whole records ("Sediment.RunRecord") one after the other, in one
    -- string or in several large ones, from one thread. The memory of a
    -- string is free for another use when the action returns. A part may
    -- give none.
    records :: (ByteString -> IO ()) -> IO ()
  }

-- | A part that a task has made, for the writer.
data Made = Made
  { -- | the blocks, one after the other, in memory of the C heap
    -- ('outsideHeap')
    blocks :: !ByteString,
    -- | the first keys of the blocks, with their places in the part
    table :: !FirstKeys,
    lastKey :: !(Maybe ByteString),
    -- | the bytes of the memory of the parts that it still takes
    held :: !Int
  }

-- | What the writer has written: the bytes of the two files, their
-- checksums, and the last key.
data Written = Written
  { size :: !Int,
    keysSize :: !Int,
    sums :: !Summing,
    keysSums :: !Summing,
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
  jobs <- forM parts $ \part -> (part,) <$> newEmptyMVar
  ((), written) <-
    concurrently
      ( inThreads tasks jobs (takeRoom room . share . fst) ($ ()) $ \() (part, made) -> do
          new <- make part
          giveRoom room (share part - new.held)
          putMVar made new
      )
      ( withFd path WriteOnly $ \file ->
          withFd keysPath WriteOnly $ \keysFile ->
            foldM (\before (_, made) -> takeMVar made >>= \new -> write file keysFile before new <* giveRoom room new.held) nothing jobs
      )
  (,) written.size <$> ((,) <$> checksumSoFar written.sums <*> checksumSoFar written.keysSums)
  where
    shared = max 1 memory
    share part = max 0 (min shared part.memory)
    nothing = Written {size = 0, keysSize = 0, sums = noBytes, keysSums = noBytes, lastKey = Nothing}

    make :: RunPart -> IO Made
    make part = do
      -- The part compressed, the last piece first
      compressed <- newIORef []
      let keep piece = modifyIORef' compressed (piece :)
      packing <- newIORef (noBlocks keySize)
      part.records $ \bytes -> readIORef packing >>= \before -> packRising keep before bytes >>= writeIORef packing
      done <- readIORef packing
      table <- packed keep done
      blocks <- outsideHeap . reverse =<< readIORef compressed
      -- Evaluated now: the last block would be kept in memory for it
      lastKey <- traverse evaluate (lastKeyOf done)
      let bytes = keysEnd table + BS.length (storedKeys table)
      pure $! Made {blocks, table, lastKey, held = min (share part) bytes}

    write :: Fd -> Fd -> Written -> Made -> IO Written
    write file keysFile before made = do
      -- The first key of the part must be above the last key before it
      when (keysBlockCount made.table > 0 && maybe False (>= BS.take keySize (storedKeys made.table)) before.lastKey) $
        broken "the first key of a part is not above the last key of the parts before it"
      keys <- either broken pure (movedKeys before.size made.table)
      writeBytes path file before.size made.blocks
      writeBytes keysPath keysFile before.keysSize keys
      sums <- addBytes before.sums made.blocks
      freeNow made.blocks
      keysSums <- addBytes before.keysSums keys
      pure $!
        Written
          { size = before.size + keysEnd made.table,
            keysSize = before.keysSize + BS.length keys,
            sums,
            keysSums,
            lastKey = made.lastKey <|> before.lastKey
          }

    broken why = ioError (userError ("Sediment: a run: " <> why))

-- | These strings one after the other, in memory of the C heap: 'freeNow'
-- frees it, or the garbage collector when that is never called.
outsideHeap :: [ByteString] -> IO ByteString
outsideHeap pieces = do
  memory <- mallocBytes (max 1 size) >>= newForeignPtr finalizerFree
  withForeignPtr memory $ \to -> foldM_ (one to) 0 pieces
  pure (BI.BS memory size)
  where
    size = sum (map BS.length pieces)
    one to at piece = do
      unsafeUseAsCStringLen piece $ \(from, count) -> copyBytes (to `plusPtr` at) (castPtr from) count
      pure (at + BS.length piece)

-- | Frees the memory of a string of 'outsideHeap', which nothing may read
-- any more.
freeNow :: ByteString -> IO ()
freeNow (BI.BS memory _) = finalizeForeignPtr memory

-- | Writes a string at a place of a file, and has the system start to write
-- it to the drive.
writeBytes :: FilePath -> Fd -> Int -> ByteString -> IO ()
writeBytes path file at bytes = do
  unsafeUseAsCStringLen bytes $ \(from, count) -> writeAt path file at (castPtr from) count
  startToDrive file at (BS.length bytes)
