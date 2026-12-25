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
--    key :  [ b bits: bucket ][ f bytes: fingerprint ][ the rest: not stored ]
--    index :  records of f + p bytes (fingerprint, payload), grouped by bucket,
--             sorted in each bucket
--    directory :  2^b + 1 offsets of 5 bytes: where each bucket starts in the
--                 index, then its end. Held in memory.
-- @
--
-- The bucket of a key is found by arithmetic, its start by one look in
-- the directory, and one read brings the whole bucket. The records whose
-- fingerprints match are the candidates. With @b@ chosen so that a bucket
-- holds 128 to 256 records ('bucketBitsFor') and 2 bytes of fingerprint,
-- a wrong candidate appears in about 0.3% of lookups (178 ÷ 65,536 for
-- 178 records a bucket), and the check of the caller rejects it. The
-- place in the file stands for the @b@ bits of the bucket: that is why 2
-- stored bytes do the work of 5 for 23 bits.
--
-- == An index that grows
--
-- An index that grows is made again from its own records, with more
-- buckets. A record knows its bucket and its fingerprint and no more of
-- its key ('knownBits'), and the bits of the new bucket and of the new
-- fingerprint must be among them. So an index of few buckets has a wider
-- fingerprint: 'layoutFor' gives every index 39 known bits, enough for
-- 23 bits of bucket and 2 bytes of fingerprint.
--
-- @
--    records of the index :  256    2^15   2^16   2^23   2^24   2^31
--    b, bits of bucket    :  0      7      8      15     16     23
--    f, bytes             :  5      4      4      3      3      2
-- @
--
-- An index that grew past 2^31 records keeps its 23 bits, and its
-- buckets fill further; one built from the keys ("Sediment.Build") takes
-- the bits that it needs.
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
-- fit in memory ('buildPart', 'directoryOf'). The first build makes its
-- records and its parts in memory of its own, with no object of the heap
-- for a record ('cutRecords', 'buildPartInPlace').
-- The records of an index can be taken back out ('indexRecords'), so a
-- fold makes the recent index of a table again from the one before it and
-- its new records, and a join makes a new base from both tiers.
module Sediment.HashIndex
  ( -- * The layout
    HashLayout (..),
    KeyCut (..),
    bucketBitsFor,
    layoutFor,
    knownBits,
    recordOf,
    cutRecords,
    bucketOfRecord,

    -- * Building
    buildIndex,
    buildPart,
    buildPartInPlace,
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
    prefixOfKey,
    candidatesAt,
    candidatesIn,
  )
where

import Control.Monad (forM_, unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (ByteString (BS), mallocByteString, unsafeCreate)
import Data.ByteString.Unsafe (unsafeDrop, unsafeIndex, unsafeTake, unsafeUseAsCString)
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Marshal.Utils (copyBytes, moveBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (pokeByteOff)
import Sediment.File (File (..))
import Sediment.Key.Unchecked (peekWord64, pokeWord64, word64At)
import Sediment.Seeded (Seed, keyed, keyedWord)
import Sediment.Sort (Layout (Layout), sortBuffer)
import System.IO.Unsafe (unsafePerformIO)

-- | How the keys of an index are cut, and what each record holds.
data HashLayout = HashLayout
  { -- | the bits of a key that choose its bucket: 0 to 32
    bucketBits :: !Int,
    -- | the bytes of the fingerprint of each record: 2 or more, and with
    -- the bucket bits 64 bits or fewer
    fingerprintSize :: !Int,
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

-- | The layout for an index of so many records, of a payload size and a
-- cut, made from indexes of these layouts and from any new keys: the
-- bucket bits of 'bucketBitsFor', and a fingerprint wide enough for the
-- index to grow (the head of the module). The bucket bits are fewer when
-- the indexes do not know enough bits of their keys.
layoutFor :: [HashLayout] -> Int -> Int -> KeyCut -> HashLayout
layoutFor sources count payloadSize cut
  | known >= growthBits =
      let bucketBits = min (known - 16) (bucketBitsFor count)
       in HashLayout {bucketBits, fingerprintSize = max 2 ((growthBits - bucketBits + 7) `div` 8), payloadSize, cut}
  | otherwise = HashLayout {bucketBits = known - 16, fingerprintSize = 2, payloadSize, cut}
  where
    known = minimum (64 : map knownBits sources)

-- | The bits of each key that an index keeps so that it can grow: 23 of
-- bucket and 16 of fingerprint.
growthBits :: Int
growthBits = 39

-- | The first bits of its key that a record of a layout knows: those of
-- its bucket and of its fingerprint, but no more than 39, or 16 past the
-- bucket. The fingerprint holds zeros past them, since an index made from
-- another may not have them.
knownBits :: HashLayout -> Int
knownBits layout = min (layout.bucketBits + 8 * layout.fingerprintSize) (max growthBits (layout.bucketBits + 16))

-- | The bytes of a stored record: the fingerprint and the payload.
storedSize :: HashLayout -> Int
storedSize layout = layout.fingerprintSize + layout.payloadSize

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

-- | The records that 'recordOf' makes of keys of one size, each followed by
-- its payload, one after the other in memory with room for them: 8 bytes and
-- the payload for each. With 'AsIs', keys of fewer than 8 bytes are refused.
-- Bytes that are not whole keys and payloads are refused.
cutRecords ::
  HashLayout ->
  -- | the size of each key
  Int ->
  ByteString ->
  Ptr Word8 ->
  IO (Either String ())
cutRecords layout keySize input out
  | layout.cut == AsIs && keySize < 8 = pure (Left "a key of a hash index has fewer than 8 bytes")
  | BS.length input `mod` size /= 0 = pure (Left "the keys and payloads of a hash index are not whole")
  | otherwise = Right <$> unsafeUseAsCString input (\from -> go (castPtr from) 0)
  where
    size = keySize + layout.payloadSize
    count = BS.length input `div` size
    go :: Ptr Word8 -> Int -> IO ()
    go from i = when (i < count) $ do
      let at = i * size
          to = out `plusPtr` (i * recordSize layout)
      pokeWord64 to $ case layout.cut of
        AsIs -> word64At input at
        Seeded seed -> keyedWord seed (unsafeTake keySize (unsafeDrop at input))
      copyBytes (to `plusPtr` 8) (from `plusPtr` (at + keySize)) layout.payloadSize
      go from (i + 1)

-- | The 8 bytes of a key that choose its bucket and its fingerprint.
cutKey :: HashLayout -> ByteString -> Either String ByteString
cutKey layout key = case layout.cut of
  AsIs
    | BS.length key < 8 -> Left "a key of a hash index has fewer than 8 bytes"
    | otherwise -> Right (BS.take 8 key)
  Seeded seed -> Right (keyed seed key)

-- | The first 8 bytes of a key or a record, which has them, most
-- significant first.
prefixOf :: ByteString -> Word64
prefixOf bytes = word64At bytes 0

-- | The bucket of a record of 'recordOf' in a layout.
bucketOfRecord :: HashLayout -> ByteString -> Int
bucketOfRecord layout = bucketOf layout . prefixOf

-- | The bucket of a prefix.
bucketOf :: HashLayout -> Word64 -> Int
bucketOf layout prefix
  | layout.bucketBits == 0 = 0
  | otherwise = fromIntegral (prefix `shiftR` (64 - layout.bucketBits))

-- | The fingerprint of a prefix: the bytes after its bucket, with zeros
-- past the bits that the layout knows.
fingerprintOf :: HashLayout -> Word64 -> Word64
fingerprintOf layout prefix = (known `shiftL` layout.bucketBits) `shiftR` (64 - 8 * layout.fingerprintSize)
  where
    past = 64 - knownBits layout
    known = (prefix `shiftR` past) `shiftL` past

-- | The count of buckets.
bucketCount :: HashLayout -> Int
bucketCount layout = 2 ^ layout.bucketBits

-- | Checks a layout.
checkLayout :: HashLayout -> Either String ()
checkLayout layout = do
  unless (layout.bucketBits >= 0 && layout.bucketBits <= 32) (Left "the bucket bits of a hash index are not 0 to 32")
  unless (layout.fingerprintSize >= 2 && layout.bucketBits + 8 * layout.fingerprintSize <= 64) (Left "the fingerprint of a hash index is of fewer than 2 bytes, or ends past the first 64 bits of its key")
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
buildPart layout from to records = unsafePerformIO $
  unsafeUseAsCString records $ \bytes -> do
    -- A copy that belongs to this call alone
    memory <- mallocByteString (BS.length records)
    built <- withForeignPtr memory $ \copy -> do
      copyBytes copy (castPtr bytes) (BS.length records)
      buildPartInPlace layout from to copy (BS.length records)
    pure ((\(size, counts) -> (BS memory size, counts)) <$> built)

-- | 'buildPart' in the memory that holds the records, so many bytes, which
-- must be pinned: the part replaces them, from the start of the memory, and
-- takes the count of bytes given with the counts of the buckets. A stored
-- record is never larger than the record it is made of. After a refusal the
-- memory holds nothing of use.
buildPartInPlace ::
  HashLayout ->
  -- | the first bucket of the part
  Int ->
  -- | the bucket after the last one of the part
  Int ->
  Ptr Word8 ->
  Int ->
  IO (Either String (Int, VU.Vector Int))
buildPartInPlace layout from to memory bytes = case checked of
  Left why -> pure (Left why)
  Right () ->
    sortBuffer (Layout (recordSize layout) 0 8) memory bytes >>= \case
      Left why -> pure (Left ("the records of a hash index do not sort: " <> show why))
      Right () -> do
        counts <- VUM.replicate (to - from) (0 :: Int)
        inside <- store counts 0
        if inside
          then Right . (count * storedSize layout,) <$> VU.unsafeFreeze counts
          else pure (Left "a record of a part of a hash index is of a bucket outside the part")
  where
    checked = do
      checkLayout layout
      unless (0 <= from && from <= to && to <= bucketCount layout) (Left "the buckets of a part of a hash index are not inside its layout")
      when (bytes `mod` recordSize layout /= 0) (Left "the records of a hash index are not whole")
    count = bytes `div` recordSize layout
    -- Stores the records from the one of this rank on, and says whether all
    -- are of the buckets of the part. A stored record ends where the next
    -- record starts, or before, so none is written over before it is read
    store :: VUM.IOVector Int -> Int -> IO Bool
    store counts i
      | i == count = pure True
      | otherwise = do
          let record = memory `plusPtr` (i * recordSize layout)
              stored = memory `plusPtr` (i * storedSize layout)
          prefix <- peekWord64 record
          let bucket = bucketOf layout prefix
          if bucket < from || bucket >= to
            then pure False
            else do
              VUM.unsafeModify counts (+ 1) (bucket - from)
              pokeFingerprint stored (fingerprintOf layout prefix) (layout.fingerprintSize - 1)
              moveBytes (stored `plusPtr` layout.fingerprintSize) (record `plusPtr` 8) layout.payloadSize
              store counts (i + 1)
    -- The bytes of a fingerprint, from the last to the first
    pokeFingerprint :: Ptr Word8 -> Word64 -> Int -> IO ()
    pokeFingerprint stored rest b = when (b >= 0) $ do
      pokeByteOff stored b (fromIntegral rest :: Word8)
      pokeFingerprint stored (rest `shiftR` 8) (b - 1)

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
-- each key that the index does not know ('knownBits') as zeros, in the
-- order of the index: an index of its layout built from them is the same
-- index, and one of a layout of 'layoutFor' finds the same keys.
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
            fingerprint = fingerprintAt layout bytes at
            bucket = fromIntegral (bucketsOf VU.! i) :: Word64
            -- With no bucket bit, the bucket is 0 and its shift gives 0
            prefix = bucket `shiftL` (64 - layout.bucketBits) .|. fingerprint `shiftL` (64 - layout.bucketBits - 8 * layout.fingerprintSize)
        forM_ [0 .. 7] $ \b -> pokeByteOff out (i * recordSize layout + b) (fromIntegral (prefix `shiftR` (56 - 8 * b)) :: Word8)
        copyBytes (out `plusPtr` (i * recordSize layout + 8)) (castPtr input `plusPtr` (at + layout.fingerprintSize) :: Ptr Word8) layout.payloadSize

-- | The fingerprint of the record at a place in the bytes of an index.
fingerprintAt :: HashLayout -> ByteString -> Int -> Word64
fingerprintAt layout bytes at = go 0 0
  where
    go :: Int -> Word64 -> Word64
    go b n
      | b == layout.fingerprintSize = n
      | otherwise = go (b + 1) (n `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (at + b)))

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
candidates index key = either (pure . Left) (candidatesAt index) (prefixOfKey index.directory.layout key)

-- | What an index looks a key up by: the first 8 bytes of the key, or of
-- its hash for a seeded layout, most significant first. It is the same for
-- all indexes whose layouts have the same cut, so that a key that is
-- looked up in several of them ('candidatesAt') is hashed once. With
-- 'AsIs', a key of fewer than 8 bytes is refused.
prefixOfKey :: HashLayout -> ByteString -> Either String Word64
prefixOfKey layout key = prefixOf <$> cutKey layout key

-- | 'candidates' of the key that has this 'prefixOfKey'.
candidatesAt :: HashIndex -> Word64 -> IO (Either String [ByteString])
candidatesAt index prefix = do
  let layout = index.directory.layout
      bucket = bucketOf layout prefix
      start = index.directory.starts VU.! bucket
      size = index.directory.starts VU.! (bucket + 1) - start
  bytes <- if size == 0 then pure BS.empty else index.file.range start size
  pure $
    if BS.length bytes /= size
      then Left ("the hash index ends before byte " <> show (start + size))
      else Right (candidatesIn layout bytes (fingerprintOf layout prefix))

-- | The payloads of the records of a bucket whose fingerprint is the one
-- given. The records are of one size and in the order of their
-- fingerprints: a binary search finds the first. The bytes of a
-- fingerprint are its number, the most significant first.
candidatesIn :: HashLayout -> ByteString -> Word64 -> [ByteString]
candidatesIn layout bytes fingerprint = found (firstNotBelow 0 (BS.length bytes `quot` size))
  where
    size = storedSize layout
    -- the first record of a range whose fingerprint is not below the one
    -- given, or the end of the range
    firstNotBelow :: Int -> Int -> Int
    firstNotBelow !low !high
      | low >= high = low
      | numberAt (middle * size) < fingerprint = firstNotBelow (middle + 1) high
      | otherwise = firstNotBelow low middle
      where
        middle = (low + high) `quot` 2
    -- the fingerprint of the record at a place that is inside the bytes
    numberAt at = part 0 0
      where
        part :: Int -> Word64 -> Word64
        part b number
          | b >= layout.fingerprintSize = number
          | otherwise = part (b + 1) (number `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (at + b)))
    found record
      | at + size <= BS.length bytes && numberAt at == fingerprint =
          BS.take layout.payloadSize (BS.drop (at + layout.fingerprintSize) bytes) : found (record + 1)
      | otherwise = []
      where
        at = record * size
