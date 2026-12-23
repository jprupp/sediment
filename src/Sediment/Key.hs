{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Key
-- Description : A key compared with the keys inside a string of records
--
-- A search of a sorted run compares one key with the keys of many
-- records. As two slices of a @ByteString@, each compare makes a slice
-- and calls @memcmp@ of the C library, for 8 to 20 bytes: a balance of
-- 100 addresses of Bitcoin mainnet spent a fifth of its time so. Here
-- the first 8 bytes of the key are kept as one number, most significant
-- byte first, whose order is the order of the bytes, and a compare reads
-- one number from the record. Only when these are equal are the bytes
-- after them compared.
module Sediment.Key
  ( SoughtKey,
    soughtKey,
    compareAt,
    firstRecordWhere,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Sediment.Key.Unchecked (SoughtKey (..), compareLong, soughtKey)

-- | How the key of a record compares with a key: the bytes of this size
-- at this offset, from 0, in these bytes, or fewer where the bytes end.
-- The order is that of 'compare' on the two strings.
compareAt :: Int -> ByteString -> Int -> SoughtKey -> Ordering
compareAt size records at key
  | size >= 8 && at + size <= BS.length records && BS.length key.bytes >= 8 = compareLong size records at key
  | otherwise = compareAny size records at key.bytes
{-# INLINE compareAt #-}

-- | 'compareAt' for keys of any size. It stays a function of its own, so
-- that a loop holds only a call to it.
compareAny :: Int -> ByteString -> Int -> ByteString -> Ordering
compareAny size records !at !bytes = compare (BS.take size (BS.drop at records)) bytes
{-# NOINLINE compareAny #-}

-- | The first of the records from one rank up to before another whose key
-- compares with a key as the test wants, or the other rank when none
-- does. The records are in the order of their keys, so that the test fails
-- up to some record and holds from it.
--
-- The sizes are looked at once, before the search, and not at each step.
firstRecordWhere ::
  (Ordering -> Bool) ->
  -- | the size of a key
  Int ->
  ByteString ->
  -- | where the record of a rank starts in the bytes: later for a later one
  (Int -> Int) ->
  SoughtKey ->
  Int ->
  Int ->
  Int
firstRecordWhere holds size records startOf !sought from to
  | from >= to = from
  | size >= 8 && BS.length sought.bytes >= 8 && startOf (to - 1) + size <= BS.length records =
      firstWhere from to (\rank -> holds (compareLong size records (startOf rank) sought))
  | otherwise = firstWhere from to (\rank -> holds (compareAny size records (startOf rank) sought.bytes))
{-# INLINE firstRecordWhere #-}

-- | The first number from one up to before another for which a test
-- holds, or the other when there is none: a search by halves, for a test
-- that fails up to some number and holds from it.
firstWhere :: Int -> Int -> (Int -> Bool) -> Int
firstWhere from to holds = go from to
  where
    go !low !high
      | low >= high = low
      | holds middle = go low middle
      | otherwise = go (middle + 1) high
      where
        middle = (low + high) `div` 2
{-# INLINE firstWhere #-}
