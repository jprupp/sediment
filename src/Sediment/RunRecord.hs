-- |
-- Module      : Sediment.RunRecord
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The record of a sorted run of a folder ("Sediment"): its key, the size
-- of its value as a number of varying length ("Sediment.Vlq"), then the
-- value. A record with an empty value is a deletion: the recent tier keeps
-- it, so that it hides the value of the base tier.
--
-- The handle reads these records, and the fold and the join write them:
-- the format belongs in one place.
--
-- @
-- record :  [ key: key size bytes ][ size of the value: 1 to 10 bytes ][ value ]
-- @
module Sediment.RunRecord
  ( runRecord,
    runRecordSize,
    runRecordAt,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (unsafeCreate)
import Data.ByteString.Unsafe (unsafeDrop, unsafeTake, unsafeUseAsCStringLen)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Sediment.Vlq (pokeVlq, vlqAt, vlqSize)

-- | The bytes of the record of a key and its value. The key must have
-- the key size of its run: this is not checked.
runRecord :: ByteString -> ByteString -> ByteString
runRecord key value = unsafeCreate (BS.length key + vlqSize size + BS.length value) $ \out -> do
  unsafeUseAsCStringLen key $ \(from, n) -> copyBytes out (castPtr from) n
  after <- pokeVlq (out `plusPtr` BS.length key) size
  unsafeUseAsCStringLen value $ \(from, n) -> copyBytes after (castPtr from) n
  where
    size = fromIntegral (BS.length value)

-- | The size of the record that starts at an offset of bytes, for keys
-- of a size, as "Sediment.Run" asks for it ('Sediment.Run.partKeys',
-- 'Sediment.Run.bytesBelow'): 0 when the bytes end inside its key or its
-- size, which those functions refuse as a record that is not whole.
runRecordSize :: Int -> ByteString -> Int -> Int
runRecordSize keySize bytes at = vlqAt bytes (at + keySize) (const 0) (\size next -> next - at + fromIntegral size)
{-# INLINE runRecordSize #-}

-- | Reads the record that starts at an offset of bytes, for keys of a
-- size, and gives its key, its value and its size to the last function,
-- or the reason why it is not whole there to the other.
--
-- Inlined with the two functions, as 'vlqAt' is, so that a walk through
-- records makes no value of the heap that it does not keep, such as a
-- triple for each.
runRecordAt :: Int -> ByteString -> Int -> (String -> r) -> (ByteString -> ByteString -> Int -> r) -> r
runRecordAt keySize bytes at refused found
  | at < 0 || at + keySize >= BS.length bytes = refused ("the bytes end inside the key or the size of the record at " <> show at)
  | otherwise = vlqAt bytes (at + keySize) refused $ \size next ->
      if size > fromIntegral (BS.length bytes - next)
        then refused ("the bytes end inside the value of the record at " <> show at)
        else
          let count = fromIntegral size
           in found (unsafeTake keySize (unsafeDrop at bytes)) (unsafeTake count (unsafeDrop next bytes)) (next + count - at)
{-# INLINE runRecordAt #-}
