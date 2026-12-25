{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.IndexParts
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The file of a hash index, written by several tasks at once from files of
-- its keys and payloads, with its checksum made meanwhile. The index may be
-- larger than the memory.
--
-- == The two steps
--
-- A part of the index is a range of its buckets: the buckets with the same
-- first bits. There are as many parts as make each small enough to sort in
-- memory.
--
-- 1. The files are read in chunks. A task cuts the records of its chunk
--    ('Sediment.HashIndex.cutRecords'), groups them by part, and writes each
--    group to the file of its part. The files of the parts are temporary.
-- 2. A task reads the file of a part, removes it, builds the part where it
--    is in memory ('Sediment.HashIndex.buildPartInPlace'), and writes it at
--    its place in the index. The records of the parts before it give that
--    place.
--
-- No step makes an object of the heap for a record.
--
-- == What goes from one job to the next
--
-- As in "Sediment.RunParts", each job waits for something of the job before
-- it, and does the rest beside the others:
--
-- 1. From chunk to chunk: how many bytes each part has so far. So a task
--    knows where its groups go, and the file of a part has its records in the
--    order of the input.
-- 2. From part to part: the checksum of the index so far. A task adds its
--    part, which it still has in memory. Nothing is read back.
--
-- The tasks take the jobs in their order, and the parts get their memory in
-- that order too ("Sediment.Tasks"). So the first job that has not ended
-- waits for no other, and no task waits for ever. When a task fails, the
-- others are stopped, and the call throws its error once all have ended.
--
-- == The same bytes for any count of tasks
--
-- The sort leaves keys with the same first 8 bytes in an order that depends
-- on the order in which it gets them and on the part they are in. The first
-- is the order of the input, and the second is set by the size of a part.
-- Neither depends on the tasks or on the memory.
--
-- == The memory
--
-- At most, the bytes that the caller lets the tasks share: in the first step
-- for the chunks, 16 MiB for each task at most, and in the second for the
-- parts, whose records are sorted and stored in the same memory. Only a part
-- larger than that takes more: it runs alone. Beside it are the counts of the
-- buckets and the directory, some 24 bytes for each bucket.
module Sediment.IndexParts
  ( writeIndexParts,
  )
where

import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM_, when)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafePackCStringLen)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Sediment.Checksum (Checksum, addBytes, checksumSoFar, noBytes)
import Sediment.Drive (readAt, removeIfThere, startToDrive, withFd, withMemory, writeAt)
import Sediment.HashIndex (Directory, HashLayout (..), buildPartInPlace, cutRecords, directoryOf)
import Sediment.Key.Unchecked (peekWord64)
import Sediment.Tasks (giveRoom, inThreads, newRoom, takeRoom)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly))
import System.Posix.Types (Fd)

-- | Writes an index at a path, and gives its directory and the checksum of
-- the file. The file is not synced. The files of the parts are beside it, and
-- none is left when the call ends, however it ends.
--
-- Throws an 'Control.Exception.IOException' for a file that cannot be read,
-- or is shorter than the size given, and for a write that failed.
writeIndexParts ::
  FilePath ->
  HashLayout ->
  -- | the size of a key
  Int ->
  -- | the bytes of the cut records of a part, at most, when the keys are
  -- spread evenly
  Int ->
  -- | the tasks at once, at most
  Int ->
  -- | the bytes of memory that the tasks share
  Int ->
  -- | the files of the keys, each followed by its payload, with the size of
  -- each file: whole records
  [(FilePath, Int)] ->
  IO (Directory, Checksum)
writeIndexParts indexPath layout keySize partBytes tasks memory inputs =
  flip finally (mapM_ removeIfThere partPaths) $ do
    forM_ (indexPath : partPaths) (`BS.writeFile` BS.empty)
    sizes <- withFiles partPaths spread
    withFd indexPath WriteOnly (`joined` VU.toList sizes)
  where
    shared = max 1 memory
    inSize = keySize + layout.payloadSize
    cutSize = 8 + layout.payloadSize
    count = sum (map snd inputs) `div` inSize
    -- The fewest first bits of the buckets that cut the records in parts of
    -- partBytes at most, and no more bits than the buckets have
    partBits = length (takeWhile (\bits -> count * cutSize > max 1 partBytes * 2 ^ bits) [0 .. layout.bucketBits - 1])
    parts = 2 ^ partBits :: Int
    partPaths = [indexPath <> "." <> show part <> ".new" | part <- [0 .. parts - 1]]

    -- The records of a chunk. A task has room for them as they are read,
    -- cut, and grouped by part
    chunkRecords = max 1 (min (16 * 1024 * 1024) (shared `div` max 1 tasks) `div` (inSize + 2 * cutSize))
    chunks = [(path, at, min (chunkRecords * inSize) (size - at)) | (path, size) <- inputs, at <- [0, chunkRecords * inSize .. size - 1]]

    -- Step 1: writes the cut records to the files of the parts, and gives
    -- the size of each
    spread :: V.Vector (FilePath, Fd) -> IO (VU.Vector Int)
    spread files = do
      first <- newMVar (VU.replicate parts 0)
      nexts <- mapM (const newEmptyMVar) chunks
      inThreads tasks (zip3 chunks (first : nexts) nexts) (const (pure ())) (withMemory (chunkRecords * (inSize + 2 * cutSize))) $
        \input ((path, at, size), turn, next) -> do
          let records = size `div` inSize
              cut = input `plusPtr` size
              grouped = cut `plusPtr` (records * cutSize)
          withFd path ReadOnly $ \file -> readAt path file at input size
          bytes <- viewed input size
          cutRecords layout keySize bytes cut >>= either broken pure
          sizes <- grouping cut records grouped
          before <- takeMVar turn
          putMVar next $! VU.zipWith (+) before sizes
          let starts = VU.prescanl' (+) 0 sizes
          V.iforM_ files $ \part (partPath, file) ->
            writeAt partPath file (before VU.! part) (grouped `plusPtr` (starts VU.! part)) (sizes VU.! part)
      takeMVar (last (first : nexts))

    -- Copies so many cut records to other memory, grouped by part and in
    -- their order in each, and gives the bytes of each group
    grouping :: Ptr Word8 -> Int -> Ptr Word8 -> IO (VU.Vector Int)
    grouping cut records grouped = do
      counted <- VUM.replicate parts 0
      eachRecord $ \_ part -> VUM.unsafeModify counted (+ cutSize) part
      sizes <- VU.unsafeFreeze counted
      ends <- VU.unsafeThaw (VU.prescanl' (+) 0 sizes)
      eachRecord $ \record part -> do
        to <- VUM.unsafeRead ends part
        copyBytes (grouped `plusPtr` to) record cutSize
        VUM.unsafeWrite ends part (to + cutSize)
      pure sizes
      where
        eachRecord :: (Ptr Word8 -> Int -> IO ()) -> IO ()
        eachRecord one = go 0
          where
            go i = when (i < records) $ do
              let record = cut `plusPtr` (i * cutSize)
              prefix <- peekWord64 record
              one record (fromIntegral (prefix `shiftR` (64 - partBits)))
              go (i + 1)
        {-# INLINE eachRecord #-}

    -- Step 2: writes the index from the files of the parts, of these sizes
    joined :: Fd -> [Int] -> IO (Directory, Checksum)
    joined index sizes = do
      room <- newRoom shared
      first <- newMVar noBytes
      nexts <- mapM (const newEmptyMVar) sizes
      let places = scanl (\at size -> at + size `div` cutSize * (layout.fingerprintSize + layout.payloadSize)) 0 sizes
          jobs = zip3 (zip3 [0 ..] partPaths sizes) places (zip (first : nexts) nexts)
          share size = min shared size
          admit ((_, _, size), _, _) = takeRoom room (share size)
      counts <- inThreads tasks jobs admit ($ ()) $ \() ((part, partPath, size), at, (turn, next)) -> do
        counts <- withMemory size $ \records -> do
          withFd partPath ReadOnly $ \file -> readAt partPath file 0 records size
          removeIfThere partPath
          (stored, counts) <- buildPartInPlace layout (part * bucketsOfPart) ((part + 1) * bucketsOfPart) records size >>= either broken pure
          writeAt indexPath index at records stored
          startToDrive index at stored
          before <- takeMVar turn
          after <- viewed records stored >>= addBytes before
          putMVar next after
          pure counts
        giveRoom room (share size)
        pure (Map.singleton part counts :: Map Int (VU.Vector Int))
      directory <- either broken pure (directoryOf layout (VU.concat (Map.elems counts)))
      indexSum <- takeMVar (last (first : nexts)) >>= checksumSoFar
      pure (directory, indexSum)
    bucketsOfPart = 2 ^ (layout.bucketBits - partBits)
    broken :: String -> IO a
    broken why = ioError (userError (indexPath <> ": " <> why))

-- | Memory seen as a string, with no copy: only while the memory is there.
viewed :: Ptr Word8 -> Int -> IO ByteString
viewed bytes size = unsafePackCStringLen (castPtr bytes, size)

-- | Runs an action with a descriptor of each of these files, to write.
withFiles :: [FilePath] -> (V.Vector (FilePath, Fd) -> IO a) -> IO a
withFiles paths use = go [] paths
  where
    go opened [] = use (V.fromList (reverse opened))
    go opened (path : rest) = withFd path WriteOnly $ \file -> go ((path, file) : opened) rest
