{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.HashIndex
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- An index from a key to a few candidates: records that may belong to
-- the key, which the caller checks against what they point to.
--
-- == The problem
--
-- A key that is a hash already, such as the id of a transaction, has 32
-- bytes, and a sorted file of the keys keeps them all. What a lookup
-- needs is only where to look: the caller reads the record that a
-- candidate points to and checks its key there anyway.
--
-- == The design
--
-- The first bits of a key are cut in two parts:
--
-- @
--    key :  [ b bits: bucket ][ 2 bytes: fingerprint ][ the rest: not stored ]
--    index :  records of 2 + p bytes (fingerprint, payload), grouped by bucket,
--             sorted in each bucket
--    directory :  2^b + 1 offsets of 5 bytes: where each bucket starts in the
--                 index, then its end. Held in memory.
-- @
--
-- The bucket of a key is found by arithmetic, its start by one look in
-- the directory, and one read brings the whole bucket. The records whose
-- 2 bytes match are the candidates. With @b@ chosen so that a bucket
-- holds 128 to 256 records ('bucketBitsFor'), a wrong candidate appears
-- in about 0.3% of lookups (178 ÷ 65,536 for 178 records a bucket), and
-- the check of the caller rejects it. The place in the file stands for
-- the @b@ bits of the bucket: that is why 2 stored bytes do the work of
-- 5 for 23 bits.
--
-- The key is taken as it is ('AsIs'): keys that are hashes already. A
-- caller whose keys are not spread evenly, or can be chosen by others,
-- has the index hash each key under a secret seed first ('Seeded', with
-- "Sediment.Seeded"): then nobody can tell which keys share a bucket,
-- and a key of any length is taken. The seed belongs to the index: the
-- same seed at the build of a record ('recordOf') and at the lookup
-- ('candidates').
--
-- An index is built whole from its records, in any order ('buildIndex'),
-- or part by part, a range of buckets at a time, when its records do not
-- fit in memory ('buildPart', 'directoryOf').
-- The records of an index can be taken back out ('indexRecords'), so a
-- fold makes the recent index of a kind again from the one before it and
-- its new records, and a join makes a new base from both tiers.
module Sediment.HashIndex
  ( -- * The layout
    HashLayout (..),
    KeyCut (..),
    bucketBitsFor,
    recordOf,

    -- * Building
    buildIndex,
    buildPart,
    directoryOf,
    indexRecords,
    bucketRecords,

    -- * Lookups
    Directory (..),
    loadDirectory,
    directoryBytes,
    indexSize,
    HashIndex (..),
    candidates,
    candidatesIn,
  )
where

import Control.Monad (forM_, unless, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (unsafeCreate)
import Data.ByteString.Unsafe (unsafeIndex, unsafeUseAsCString)
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Word (Word16, Word64, Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (pokeByteOff)
import Sediment.File (File (..))
import Sediment.Seeded (Seed, keyed)
import Sediment.Sort (Layout (Layout), sortRecords)
import System.IO.Unsafe (unsafePerformIO)

-- | How the keys of an index are cut, and what each record holds.
data HashLayout = HashLayout
  { -- | the bits of a key that choose its bucket: 0 to 32
    bucketBits :: !Int,
    -- | the bytes of the payload of each record
    payloadSize :: !Int,
    -- | what is done to a key before it is cut
    cut :: !KeyCut
  }
  deriving (Eq, Show)

-- | What is done to a key before its first 8 bytes are cut into a bucket
-- and a fingerprint.
data KeyCut
  = -- | nothing: the key is a hash already, of 8 bytes or more
    AsIs
  | -- | the key is hashed under the seed ('Sediment.Seeded.keyed') first,
    -- and may have any length
    Seeded !Seed
  deriving (Eq, Show)

-- | The bucket bits for an index of so many records: the fewest for which
-- a bucket holds 256 records or fewer on average, and so more than 128
-- for an index of more than 256 records.
bucketBitsFor :: Int -> Int
bucketBitsFor count = length (takeWhile (\bits -> count > 256 * 2 ^ bits) [0 .. 31 :: Int])

-- | The bytes of a stored record: the fingerprint and the payload.
storedSize :: HashLayout -> Int
storedSize layout = 2 + layout.payloadSize

-- | The bytes of a record that 'buildIndex' takes: the first 8 bytes of
-- the key, then the payload.
recordSize :: HashLayout -> Int
recordSize layout = 8 + layout.payloadSize

-- | The record of a key and its payload, as 'buildIndex' takes it: the
-- first 8 bytes of the key, or of its hash for a seeded layout, which
-- hold its bucket and its fingerprint, then the payload. With 'AsIs', a
-- key of fewer than 8 bytes is refused. A payload of another size than
-- the layout's is refused.
recordOf :: HashLayout -> ByteString -> ByteString -> Either String ByteString
recordOf layout key payload = do
  prefix <- cutKey layout key
  when (BS.length payload /= layout.payloadSize) (Left "a payload of a hash index is not of the size of its layout")
  pure (prefix <> payload)

-- | The 8 bytes of a key that choose its bucket and its fingerprint.
cutKey :: HashLayout -> ByteString -> Either String ByteString
cutKey layout key = case layout.cut of
  AsIs
    | BS.length key < 8 -> Left "a key of a hash index has fewer than 8 bytes"
    | otherwise -> Right (BS.take 8 key)
  Seeded seed -> Right (keyed seed key)

-- | The first 8 bytes of a key, most significant first.
prefixOf :: ByteString -> Word64
prefixOf bytes = foldl (\n i -> n `shiftL` 8 .|. fromIntegral (unsafeIndex bytes i)) 0 [0 .. 7]

-- | The bucket of a prefix.
bucketOf :: HashLayout -> Word64 -> Int
bucketOf layout prefix
  | layout.bucketBits == 0 = 0
  | otherwise = fromIntegral (prefix `shiftR` (64 - layout.bucketBits))

-- | The fingerprint of a prefix: the 16 bits after its bucket.
fingerprintOf :: HashLayout -> Word64 -> Word16
fingerprintOf layout prefix = fromIntegral ((prefix `shiftR` (48 - layout.bucketBits)) .&. 0xffff)

-- | The count of buckets.
bucketCount :: HashLayout -> Int
bucketCount layout = 2 ^ layout.bucketBits

-- | Checks a layout.
checkLayout :: HashLayout -> Either String ()
checkLayout layout = do
  unless (layout.bucketBits >= 0 && layout.bucketBits <= 32) (Left "the bucket bits of a hash index are not 0 to 32")
  unless (layout.payloadSize >= 0) (Left "the payload of a hash index has a negative size")

-- | The index and its directory, from records of 'recordOf' one after
-- the other, in any order. The records are sorted by the sort kernel
-- ("Sediment.Sort"), by their first 8 bytes, so a bucket holds its
-- records in the order of their fingerprints. The order of records of
-- the same first 8 bytes is not specified.
buildIndex :: HashLayout -> ByteString -> Either String (ByteString, Directory)
buildIndex layout records = do
  (index, counts) <- buildPart layout 0 (bucketCount layout) records
  directory <- directoryOf layout counts
  pure (index, directory)

-- | A part of an index: the records of the buckets from a first one to
-- before a last one, from records of 'recordOf' in any order, as
-- 'buildIndex' makes them, and the count of records of each of these
-- buckets. The parts of the buckets in their order, one after the other,
-- are the index, and their counts give its directory ('directoryOf'):
-- so an index that does not fit in memory is built part by part. A
-- record of another bucket is refused.
buildPart ::
  HashLayout ->
  -- | the first bucket of the part
  Int ->
  -- | the bucket after the last one of the part
  Int ->
  ByteString ->
  Either String (ByteString, VU.Vector Int)
buildPart layout from to records = do
  checkLayout layout
  unless (0 <= from && from <= to && to <= bucketCount layout) (Left "the buckets of a part of a hash index are not inside its layout")
  when (BS.length records `mod` recordSize layout /= 0) (Left "the records of a hash index are not whole")
  sorted <- either (Left . ("the records of a hash index do not sort: " <>) . show) Right (sortRecords (Layout (recordSize layout) 0 8) records)
  let count = BS.length sorted `div` recordSize layout
      record i = BS.take (recordSize layout) (BS.drop (i * recordSize layout) sorted)
      prefixes = VU.generate count (prefixOf . record)
      outside prefix = let bucket = bucketOf layout prefix in bucket < from || bucket >= to
  when (VU.any outside prefixes) (Left "a record of a part of a hash index is of a bucket outside the part")
  let index = unsafeCreate (count * storedSize layout) $ \out ->
        unsafeUseAsCString sorted $ \input ->
          forM_ [0 .. count - 1] $ \i -> do
            let fingerprint = fingerprintOf layout (prefixes VU.! i)
                at = i * storedSize layout
            pokeByteOff out at (fromIntegral (fingerprint `shiftR` 8) :: Word8)
            pokeByteOff out (at + 1) (fromIntegral fingerprint :: Word8)
            copyBytes (out `plusPtr` (at + 2)) (castPtr input `plusPtr` (i * recordSize layout + 8) :: Ptr Word8) layout.payloadSize
      counts = unsafePerformIO $ do
        counted <- VUM.replicate (to - from) (0 :: Int)
        VU.forM_ prefixes $ \prefix -> VUM.modify counted (+ 1) (bucketOf layout prefix - from)
        VU.unsafeFreeze counted
  pure (index, counts)

-- | The directory of an index from the count of records of each of its
-- buckets, in their order. Refused: another count of buckets than the
-- layout's, a count below 0, and a layout that cannot be.
directoryOf :: HashLayout -> VU.Vector Int -> Either String Directory
directoryOf layout counts = do
  checkLayout layout
  unless (VU.length counts == bucketCount layout) (Left "the counts of a hash index are not one for each bucket of its layout")
  when (VU.any (< 0) counts) (Left "a bucket of a hash index has a count below 0")
  pure Directory {layout, starts = VU.scanl' (+) 0 (VU.map (* storedSize layout) counts)}

-- | The records of an index, as 'buildIndex' takes them, with the bits of
-- each key past its fingerprint as zeros: an index built again from them
-- is the same index.
indexRecords :: Directory -> ByteString -> Either String ByteString
indexRecords directory = bucketRecords directory 0 (bucketCount directory.layout)

-- | The records of the buckets of an index from a first one to before a
-- last one, as 'indexRecords' gives them, from the bytes of these buckets
-- alone: so an index that does not fit in memory is read part by part.
-- Refused: buckets outside the layout, and bytes that are not those that
-- the directory gives the buckets.
bucketRecords :: Directory -> Int -> Int -> ByteString -> Either String ByteString
bucketRecords directory from to bytes = do
  let layout = directory.layout
  unless (0 <= from && from <= to && to <= bucketCount layout) (Left "the buckets of a part of a hash index are not inside its layout")
  let base = directory.starts VU.! from
  unless (BS.length bytes == directory.starts VU.! to - base) (Left "the hash index does not end where its directory says")
  let count = BS.length bytes `div` storedSize layout
      spanOf bucket = (directory.starts VU.! (bucket + 1) - directory.starts VU.! bucket) `div` storedSize layout
      bucketsOf = VU.concatMap (\bucket -> VU.replicate (spanOf bucket) bucket) (VU.enumFromN from (to - from))
  pure . unsafeCreate (count * recordSize layout) $ \out ->
    unsafeUseAsCString bytes $ \input ->
      forM_ [0 .. count - 1] $ \i -> do
        let at = i * storedSize layout
            fingerprint = fromIntegral (unsafeIndex bytes at) `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (at + 1)) :: Word64
            bucket = fromIntegral (bucketsOf VU.! i) :: Word64
            prefix
              | layout.bucketBits == 0 = fingerprint `shiftL` 48
              | otherwise = bucket `shiftL` (64 - layout.bucketBits) .|. fingerprint `shiftL` (48 - layout.bucketBits)
        forM_ [0 .. 7] $ \b -> pokeByteOff out (i * recordSize layout + b) (fromIntegral (prefix `shiftR` (56 - 8 * b)) :: Word8)
        copyBytes (out `plusPtr` (i * recordSize layout + 8)) (castPtr input `plusPtr` (at + 2) :: Ptr Word8) layout.payloadSize

-- | Where each bucket of an index starts, in bytes, then where the last
-- ends: held in memory.
data Directory = Directory
  { layout :: !HashLayout,
    starts :: !(VU.Vector Int)
  }
  deriving (Eq, Show)

-- | The bytes of a directory on the drive: each offset in 5 bytes, most
-- significant first.
directoryBytes :: Directory -> ByteString
directoryBytes directory = unsafeCreate (5 * VU.length directory.starts) $ \out ->
  VU.iforM_ directory.starts $ \i start ->
    forM_ [0 .. 4] $ \b -> pokeByteOff out (5 * i + b) (fromIntegral (start `shiftR` (32 - 8 * b)) :: Word8)

-- | A directory from its bytes on the drive, with its layout. Refused: a
-- directory of another count of buckets, offsets that go back, and
-- buckets that do not hold whole records.
loadDirectory :: HashLayout -> ByteString -> Either String Directory
loadDirectory layout bytes = do
  checkLayout layout
  unless (BS.length bytes == 5 * (bucketCount layout + 1)) (Left "the directory of a hash index is not of the size of its layout")
  let starts = VU.generate (bucketCount layout + 1) (\i -> foldl (\n b -> n `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (5 * i + b))) 0 [0 .. 4])
  unless (VU.head starts == 0) (Left "the first bucket of a hash index does not start at 0")
  unless (VU.and (VU.zipWith (\a b -> b >= a && (b - a) `mod` storedSize layout == 0) starts (VU.tail starts))) $
    Left "the directory of a hash index has a bucket that is not whole records"
  pure Directory {layout, starts}

-- | The bytes of the index that a directory describes.
indexSize :: Directory -> Int
indexSize directory = VU.last directory.starts

-- | An index to look keys up in: its directory, in memory, and its
-- records, on disk.
data HashIndex = HashIndex
  { directory :: !Directory,
    file :: !(File IO)
  }

-- | The payloads of the candidates of a key, in the order of the index:
-- one read of its bucket. With 'AsIs', a key of fewer than 8 bytes is
-- refused. A file that ends before the bucket is refused.
candidates :: HashIndex -> ByteString -> IO (Either String [ByteString])
candidates index key = case cutKey index.directory.layout key of
  Left failure -> pure (Left failure)
  Right cutOff -> do
    let layout = index.directory.layout
        prefix = prefixOf cutOff
        bucket = bucketOf layout prefix
        start = index.directory.starts VU.! bucket
        size = index.directory.starts VU.! (bucket + 1) - start
    bytes <- if size == 0 then pure BS.empty else index.file.range start size
    pure $
      if BS.length bytes /= size
        then Left ("the hash index ends before byte " <> show (start + size))
        else Right (candidatesIn layout bytes (fingerprintOf layout prefix))

-- | The payloads of the records of a bucket whose fingerprint is the one
-- given. The records are in the order of their fingerprints, so the walk
-- stops past it.
candidatesIn :: HashLayout -> ByteString -> Word16 -> [ByteString]
candidatesIn layout bytes fingerprint = go 0
  where
    size = storedSize layout
    go at
      | at + size > BS.length bytes = []
      | otherwise = case compare (fingerprintAt at) fingerprint of
          LT -> go (at + size)
          EQ -> BS.take layout.payloadSize (BS.drop (at + 2) bytes) : go (at + size)
          GT -> []
    fingerprintAt at = fromIntegral (unsafeIndex bytes at) `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (at + 1))
