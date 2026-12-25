{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Key.Unchecked
-- Description : The inside of "Sediment.Key", which checks nothing
--
-- For the modules of this library only: the package does not expose it.
-- Whoever calls one of these functions has checked the offset.
module Sediment.Key.Unchecked
  ( SoughtKey (..),
    soughtKey,
    compareLong,
    word64At,
    peekWord64,
    pokeWord64,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (ByteString (BS), accursedUnutterablePerformIO)
import Data.ByteString.Unsafe (unsafeDrop, unsafeTake)
import Data.Word (Word64, Word8, byteSwap64)
import Foreign.ForeignPtr (touchForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, poke)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)

-- | A key to look for.
data SoughtKey = SoughtKey
  { -- | its first 8 bytes as a number, or 0 when it has fewer: a value
    -- made by hand with another number compares wrongly
    start :: !Word64,
    bytes :: !ByteString
  }

-- | A key of any size.
soughtKey :: ByteString -> SoughtKey
soughtKey bytes = SoughtKey {start = if BS.length bytes >= 8 then word64At bytes 0 else 0, bytes}
{-# INLINE soughtKey #-}

-- | How the key of a record compares with a key: the bytes of this size
-- at this offset. The size is 8 or more, the bytes have all of them, and
-- the key has 8 bytes or more.
compareLong :: Int -> ByteString -> Int -> SoughtKey -> Ordering
compareLong size records at key = case compare (word64At records at) key.start of
  EQ -> compareRest size records at key.bytes
  order -> order
{-# INLINE compareLong #-}

-- | 'compareLong' from the byte 8 of the keys. It stays a function of its
-- own: inside a loop, GHC would move its tests of the sizes in front of the
-- loop, as objects of the heap that most searches never look at.
compareRest :: Int -> ByteString -> Int -> ByteString -> Ordering
compareRest size records !at !key
  | size == 8 && BS.length key == 8 = EQ
  | otherwise = compare (unsafeTake (size - 8) (unsafeDrop (at + 8) records)) (unsafeDrop 8 key)
{-# NOINLINE compareRest #-}

-- | The 8 bytes at an offset, which the bytes must have, as a number with
-- its most significant byte first.
word64At :: ByteString -> Int -> Word64
word64At (BS pointer _) at = accursedUnutterablePerformIO $ do
  word <- peekWord64 (unsafeForeignPtrToPtr pointer `plusPtr` at)
  touchForeignPtr pointer
  pure word
{-# INLINE word64At #-}

-- | The 8 bytes at a place of memory, as a number with its most significant
-- byte first.
peekWord64 :: Ptr Word8 -> IO Word64
peekWord64 from = bigEndian <$> peek (castPtr from)
{-# INLINE peekWord64 #-}

-- | Writes the 8 bytes of a number at a place of memory, most significant
-- first.
pokeWord64 :: Ptr Word8 -> Word64 -> IO ()
pokeWord64 to = poke (castPtr to) . bigEndian
{-# INLINE pokeWord64 #-}

-- | A number that memory holds with its most significant byte first.
bigEndian :: Word64 -> Word64
bigEndian = case targetByteOrder of
  LittleEndian -> byteSwap64
  BigEndian -> id
{-# INLINE bigEndian #-}
