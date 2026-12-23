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
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeDrop, unsafeTake)
import Sediment.Key.Unchecked (SoughtKey (..), soughtKey, word64At)

-- | How the key of a record compares with a key: the bytes of this size
-- at this offset, from 0, in these bytes, or fewer where the bytes end.
-- The order is that of 'compare' on the two strings.
compareAt :: Int -> ByteString -> Int -> SoughtKey -> Ordering
compareAt size records at key
  | size >= 8 && at + size <= BS.length records && BS.length key.bytes >= 8 =
      case compare (word64At records at) key.start of
        EQ
          | size == 8 && BS.length key.bytes == 8 -> EQ
          | otherwise -> compare (unsafeTake (size - 8) (unsafeDrop (at + 8) records)) (unsafeDrop 8 key.bytes)
        order -> order
  | otherwise = compare (BS.take size (BS.drop at records)) key.bytes
{-# INLINE compareAt #-}
