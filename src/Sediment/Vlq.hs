-- |
-- Module      : Sediment.Vlq
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A number in as few bytes as it needs: the variable-length quantity of
-- the address file.
--
-- == The problem
--
-- The address file holds 6 billion transaction numbers and a few counts
-- and amounts for each of 1.57 billion addresses. Most of these numbers
-- are small: the count of the transactions of an address is 2 for most
-- addresses, and two transactions of one address are often a few days
-- apart. In 4 or 8 bytes each, they would make the file three times as
-- large.
--
-- == The format
--
-- A number is cut in groups of 7 bits, and each group is one byte, the
-- most significant group first. Every byte but the last has its high bit
-- set. So 127 is @7f@, 128 is @8100@ and 300 is @822c@. A number takes one
-- byte below 128, two below 16,384, three below 2,097,152, and ten at
-- most.
--
-- This is the variable-length quantity of the MIDI files. The most
-- significant group comes first so that every number of the sorted files
-- has one byte order, as their numbers of fixed width have. Bitcoin Core
-- has a format of its own for its undo files, which saves one value in
-- 128 by never writing a group of zeros first: it is not used here,
-- because it is harder to check by hand and the gain is under 1%.
--
-- A number has one form only: 'vlqAt' refuses a first group of zeros,
-- which a shorter form writes without, and a number above 64 bits.
--
-- == Speed
--
-- A history of an address record is up to millions of these numbers, and
-- the first build and the join of base and recent write and read billions
-- of them. So a number is written at a place of memory ('pokeVlq') and
-- read at an offset of bytes ('vlqAt'), in loops that make no value of
-- the heap for it. A builder of "Data.ByteString.Builder" and a parser
-- of @Data.Serialize.Get@ (cereal) made a few values for each number: an address
-- record of 1,186 bytes allocated 322 kB to be written and 266 kB to be
-- read, and now 7 kB and 10 kB, most of them the vectors of its values.
module Sediment.Vlq
  ( pokeVlq,
    vlqSize,
    vlqAt,
  )
where

import Data.Bits (countLeadingZeros, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BS (unsafeIndex)
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (poke)

-- | Writes the bytes of a number at a place of memory, which has room
-- for them, and gives the place after them.
pokeVlq :: Ptr Word8 -> Word64 -> IO (Ptr Word8)
pokeVlq at n
  | n < 0x80 = poke at (fromIntegral n) >> pure (at `plusPtr` 1)
  | otherwise = go (vlqSize n - 1) at
  where
    -- The group at this rank from the last one, and the groups after it
    go :: Int -> Ptr Word8 -> IO (Ptr Word8)
    go 0 place = poke place (group 0) >> pure (place `plusPtr` 1)
    go rank place = poke place (0x80 .|. group rank) >> go (rank - 1) (place `plusPtr` 1)
    group :: Int -> Word8
    group rank = fromIntegral ((n `shiftR` (7 * rank)) .&. 0x7f)

-- | How many bytes 'pokeVlq' writes for a number: 1 to 10. A group for
-- each 7 bits up to the highest bit that is set, and one group for 0.
vlqSize :: Word64 -> Int
vlqSize n = (70 - countLeadingZeros (n .|. 1)) `div` 7
{-# INLINE vlqSize #-}

-- | Reads the number at an offset of bytes, and gives it with the
-- offset after it to the last function, or the reason why it cannot to
-- the other: a first group of zeros, a number above 64 bits, and bytes
-- that end inside the number.
--
-- The function is inlined where it is called, and the two functions say
-- where the caller goes on: so a loop that reads numbers makes no value
-- of the heap for one. A result in a value of the heap, such as a pair,
-- would cost a few for each number.
vlqAt :: ByteString -> Int -> (String -> r) -> (Word64 -> Int -> r) -> r
vlqAt bytes at refused found
  | at < 0 || at >= BS.length bytes = refused ends
  | first == 0x80 = refused "a number of variable length starts with a group of zeros"
  | otherwise = go (bits first) first (at + 1)
  where
    first = BS.unsafeIndex bytes at
    -- The number so far, the byte that was read last, and the offset of
    -- the next byte
    go !n !byte !next
      | byte < 0x80 = found n next
      | n > maxBound `shiftR` 7 = refused "a number of variable length is above 64 bits"
      | next >= BS.length bytes = refused ends
      | otherwise = let more = BS.unsafeIndex bytes next in go (n `shiftL` 7 .|. bits more) more (next + 1)
    bits :: Word8 -> Word64
    bits byte = fromIntegral (byte .&. 0x7f)
    ends = "the bytes end inside a number of variable length"
{-# INLINE vlqAt #-}
