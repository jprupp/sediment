{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Packed
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- Records of one size, sorted by their bytes, one after the other in one
-- string in memory. It is the indexes of the tip layer of haskoin-indexer,
-- not the recent layer of the handle (module Sediment).
--
-- == The problem
--
-- The tip layer answers, for up to 250 blocks, which transactions have an
-- id that starts with 8 given bytes, which transaction spends an output,
-- and what an address gains and loses: about 7 million facts on mainnet.
-- A map of values would take about 100 bytes for each, and a list for
-- each block would cost one search for each of 250 blocks.
--
-- == The design
--
-- Each kind of fact is a record of a few bytes, whose first bytes are the
-- key, with numbers most significant byte first, as in the records of
-- the first build. The records of the whole tip layer are in one string,
-- sorted by the kernel ("Sediment.Sort"), and a search is a
-- binary search for the first record of a key. A new block sorts the
-- records of the layer again with its own: 30 MB at most for one kind,
-- once for each block, in about the time that one block takes to read.
-- A string has no pointer for the garbage collector to follow, so a
-- collection costs nothing for it.
module Sediment.Packed
  ( Packed,
    recordSize,
    noRecords,
    records,
    recordCount,
    packedBytes,
    joinRecords,
    keepRecords,
    recordsFrom,
    startingWith,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Sediment.Run (recordsBelow)
import Sediment.Sort (Layout (Layout), maxKeySize, sortRecords)

-- | Records of one size, sorted by their bytes.
data Packed = Packed
  { size :: !Int,
    bytes :: !ByteString
  }

-- | The size of each record, in bytes.
recordSize :: Packed -> Int
recordSize packed = packed.size

-- | No record, of this size.
noRecords :: Int -> Packed
noRecords size = Packed {size, bytes = BS.empty}

-- | Records of this size, one after the other, sorted by all their bytes.
-- The size is at most 'maxKeySize', and bytes after the last whole record
-- are not a record. A record of 0 bytes, or longer, is refused with an
-- 'error': the callers of this module use sizes of 12 to 32 bytes.
packRecords :: Int -> ByteString -> Packed
packRecords size unsorted = case sortRecords (Layout size 0 size) whole of
  Right sorted -> Packed {size, bytes = sorted}
  Left refused -> error ("the records of the tip layer were not sorted: " <> show refused <> " for records of " <> show size <> " bytes, at most " <> show maxKeySize)
  where
    whole = BS.take (BS.length unsorted - BS.length unsorted `mod` size) unsorted

-- | The records, in their order.
records :: Packed -> [ByteString]
records packed = map (recordAt packed) [0 .. recordCount packed - 1]

-- | How many records there are.
recordCount :: Packed -> Int
recordCount packed = BS.length packed.bytes `div` packed.size

-- | The bytes of all the records, in their order.
packedBytes :: Packed -> ByteString
packedBytes packed = packed.bytes

-- | The records of both, sorted. Both have records of the same size.
joinRecords :: Packed -> ByteString -> Packed
joinRecords packed more
  | BS.null more = packed
  | otherwise = packRecords packed.size (packed.bytes <> more)

-- | The records that pass a test, in their order.
keepRecords :: (ByteString -> Bool) -> Packed -> Packed
keepRecords keep packed = packed {bytes = BS.concat (filter keep (records packed))}

-- | The records from the first one whose start is not below these
-- bytes, in their order.
recordsFrom :: ByteString -> Packed -> [ByteString]
recordsFrom key packed = map (recordAt packed) [recordsBelow packed.size key packed.bytes .. recordCount packed - 1]

-- | The records that start with these bytes, in their order.
startingWith :: ByteString -> Packed -> [ByteString]
startingWith key = takeWhile ((== key) . BS.take (BS.length key)) . recordsFrom key

-- | The record at a rank, from 0.
recordAt :: Packed -> Int -> ByteString
recordAt packed rank = BS.take packed.size (BS.drop (rank * packed.size) packed.bytes)
