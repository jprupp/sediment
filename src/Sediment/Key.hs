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
  ( SoughtKey (..),
    soughtKey,
    compareAt,
    word64At,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (ByteString (BS), accursedUnutterablePerformIO)
import Data.ByteString.Unsafe (unsafeDrop, unsafeTake)
import Data.Word (Word64, byteSwap64)
import Foreign.ForeignPtr (touchForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Storable (peekByteOff)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)

-- | A key to look for.
data SoughtKey = SoughtKey
  { -- | its first 8 bytes, or 0 when it has fewer
    start :: !Word64,
    bytes :: !ByteString
  }

-- | A key of any size.
soughtKey :: ByteString -> SoughtKey
soughtKey bytes = SoughtKey {start = if BS.length bytes >= 8 then word64At bytes 0 else 0, bytes}
{-# INLINE soughtKey #-}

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

-- | The 8 bytes at an offset, which the bytes must have, as a number with
-- its most significant byte first.
word64At :: ByteString -> Int -> Word64
word64At (BS pointer _) at = accursedUnutterablePerformIO $ do
  word <- peekByteOff (unsafeForeignPtrToPtr pointer) at
  touchForeignPtr pointer
  pure $ case targetByteOrder of
    LittleEndian -> byteSwap64 word
    BigEndian -> word
{-# INLINE word64At #-}
