{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Key.Unchecked
-- Description : The inside of "Sediment.Key", which checks nothing
--
-- For the modules of this library only: the package does not expose it.
-- Whoever calls 'word64At' has checked the offset.
module Sediment.Key.Unchecked
  ( SoughtKey (..),
    soughtKey,
    word64At,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (ByteString (BS), accursedUnutterablePerformIO)
import Data.Word (Word64, byteSwap64)
import Foreign.ForeignPtr (touchForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Storable (peekByteOff)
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
