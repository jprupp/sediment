{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- |
-- Module      : Sediment.Checksum
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The checksum of a file that is never changed once written: XXH64 with
-- the seed 0, the one that @xxhsum -H64@ prints. The manifest holds one
-- for each such file ("Sediment.Manifest.Typed"). It finds bytes that
-- the drive changed, or a copy cut short. It is no defence against
-- somebody who changes a file on purpose.
--
-- A file is read from its start to its end in pieces of 1 MiB, so the
-- memory does not grow with the file.
--
-- A build does not read a file back: it adds the bytes as it writes them,
-- in the order of the file ('noBytes', 'addBytes', 'checksumSoFar').
module Sediment.Checksum
  ( Checksum (..),
    checksumHex,
    checksumFromHex,
    checksumBytes,
    checksumOf,
    checksumFd,
    checksumFile,
    sumsOf,

    -- * Bytes added as they are written
    Summing,
    noBytes,
    addBytes,
    checksumSoFar,
  )
where

import Data.Bits (rotateL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (digitToInt, intToDigit)
import Data.Word (Word32, Word64, Word8, byteSwap32, byteSwap64)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (Storable (peekByteOff))
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import Sediment.Drive (withFd, withMemory)
import Sediment.File (File (..), bytesFile)
import System.IO (SeekMode (AbsoluteSeek))
import System.IO.Unsafe (unsafeDupablePerformIO)
import System.Posix.IO (OpenMode (ReadOnly), fdReadBuf, fdSeek)
import System.Posix.Types (Fd)

-- | The XXH64 of the bytes of a file.
newtype Checksum = Checksum Word64
  deriving (Eq, Ord, Show)

-- | The 16 digits of lower-case hex of a checksum, as @xxhsum@ prints
-- them.
checksumHex :: Checksum -> ByteString
checksumHex (Checksum word) =
  BC.pack [intToDigit (fromIntegral ((word `shiftR` bits) .&. 15)) | bits <- [60, 56 .. 0]]

-- | A checksum from its 16 digits of lower-case hex, and from nothing
-- else.
checksumFromHex :: ByteString -> Maybe Checksum
checksumFromHex word
  | BC.length word == 16 && BC.all (`elem` "0123456789abcdef") word =
      Just (Checksum (BC.foldl' (\n c -> n * 16 + fromIntegral (digitToInt c)) 0 word))
  | otherwise = Nothing

-- | The checksum of bytes in memory.
checksumBytes :: ByteString -> Checksum
checksumBytes bytes = unsafeDupablePerformIO (checksumOf (bytesFile bytes))

-- | The checksum of a file that is open for reads at a place: of the
-- bytes that its readers get, whatever is at its path now.
checksumOf :: File IO -> IO Checksum
checksumOf file = go firstLanes 0
  where
    go !lanes !total = do
      bytes <- file.range total piece
      next <- unsafeUseAsCStringLen bytes $ \(start, size) -> do
        let whole = size - size `mod` stripe
        after <- stripes (castPtr start) whole lanes
        -- Only the last read gives less than a piece
        if size == piece
          then pure (Right after)
          else Left <$> finish after (total + size) (castPtr start `plusPtr` whole) (size - whole)
      either pure (\after -> go after (total + piece)) next

-- | The checksum of a file, from its path.
checksumFile :: FilePath -> IO Checksum
checksumFile path = withFd path ReadOnly checksumFd

-- | The checksums of the two files of a new run or index, its records and
-- its table, read back from their paths once they are closed.
sumsOf :: FilePath -> FilePath -> IO (Checksum, Checksum)
sumsOf records table = (,) <$> checksumFile records <*> checksumFile table

-- | The checksum of a whole file, through a descriptor that no other
-- thread uses.
checksumFd :: Fd -> IO Checksum
checksumFd descriptor = withMemory piece $ \memory -> do
  _ <- fdSeek descriptor AbsoluteSeek 0
  -- Fills the memory unless the file ends: a read may give fewer bytes
  -- than it was asked for, and only one that gives none says the end
  let fill got
        | got >= piece = pure got
        | otherwise =
            fdReadBuf descriptor (memory `plusPtr` got) (fromIntegral (piece - got)) >>= \case
              0 -> pure got
              more -> fill (got + fromIntegral more)
      go !lanes !total = do
        got <- fill 0
        let whole = got - got `mod` stripe
        after <- stripes memory whole lanes
        if got == piece
          then go after (total + got)
          else finish after (total + got) (memory `plusPtr` whole) (got - whole)
  go firstLanes 0

-- | The checksum of a file that is being written, as far as its bytes were
-- added.
data Summing = Summing
  { lanes :: !Lanes,
    -- | the bytes added
    added :: !Int,
    -- | the bytes after the last whole stripe, in memory of their own
    rest :: !ByteString
  }

-- | Before the first byte of a file.
noBytes :: Summing
noBytes = Summing {lanes = firstLanes, added = 0, rest = BS.empty}

-- | Adds the next bytes of the file, however it is cut. Nothing of their
-- memory is kept: the bytes left over are copied before this returns, so the
-- caller may free or change the memory at once.
addBytes :: Summing -> ByteString -> IO Summing
addBytes before bytes = do
  let size = before.added + BS.length bytes
      -- What makes the bytes left from before a whole stripe
      missing = if BS.null before.rest then 0 else stripe - BS.length before.rest
      (edge, inner) = BS.splitAt missing bytes
      whole = BS.length inner - BS.length inner `mod` stripe
  if BS.length edge < missing
    then pure $! Summing {lanes = before.lanes, added = size, rest = before.rest <> edge}
    else do
      joined <- into before.lanes (before.rest <> edge)
      lanes <- into joined (BS.take whole inner)
      pure $! Summing {lanes, added = size, rest = BS.copy (BS.drop whole inner)}
  where
    into lanes stripesOf = unsafeUseAsCStringLen stripesOf (\(start, size) -> stripes (castPtr start) size lanes)

-- | The checksum of the bytes added.
checksumSoFar :: Summing -> IO Checksum
checksumSoFar summing =
  unsafeUseAsCStringLen summing.rest (\(start, size) -> finish summing.lanes summing.added (castPtr start) size)

-- | The bytes read at once: a multiple of 'stripe'.
piece :: Int
piece = 1024 * 1024

-- | The bytes that the four lanes take together.
stripe :: Int
stripe = 32

-- | The state: four lanes of 8 bytes.
data Lanes = Lanes !Word64 !Word64 !Word64 !Word64

-- | The lanes before the first byte, for the seed 0.
firstLanes :: Lanes
firstLanes = Lanes (prime1 + prime2) prime2 0 (negate prime1)

prime1, prime2, prime3, prime4, prime5 :: Word64
prime1 = 0x9E3779B185EBCA87
prime2 = 0xC2B2AE3D27D4EB4F
prime3 = 0x165667B19E3779F9
prime4 = 0x85EBCA77C2B2AE63
prime5 = 0x27D4EB2F165667C5

-- | Takes whole stripes from memory into the lanes.
stripes :: Ptr Word8 -> Int -> Lanes -> IO Lanes
stripes start size = go 0
  where
    go !at lanes@(Lanes a b c d)
      | at >= size = pure lanes
      | otherwise = do
          w <- word64 start at
          x <- word64 start (at + 8)
          y <- word64 start (at + 16)
          z <- word64 start (at + 24)
          go (at + stripe) (Lanes (mix a w) (mix b x) (mix c y) (mix d z))

-- | One lane with its next 8 bytes.
mix :: Word64 -> Word64 -> Word64
mix lane word = rotateL (lane + word * prime2) 31 * prime1
{-# INLINE mix #-}

-- | The checksum from the lanes, the size of the whole and the bytes
-- after the last whole stripe.
finish :: Lanes -> Int -> Ptr Word8 -> Int -> IO Checksum
finish (Lanes a b c d) total rest size = eights (start + fromIntegral total) 0
  where
    start
      | total < stripe = prime5
      | otherwise = foldl merge (rotateL a 1 + rotateL b 7 + rotateL c 12 + rotateL d 18) [a, b, c, d]
    merge hash lane = (hash `xor` mix 0 lane) * prime1 + prime4
    eights !hash !at
      | at + 8 <= size = do
          word <- word64 rest at
          eights (rotateL (hash `xor` mix 0 word) 27 * prime1 + prime4) (at + 8)
      | at + 4 <= size = do
          word <- word32 rest at
          ones (rotateL (hash `xor` (fromIntegral word * prime1)) 23 * prime2 + prime3) (at + 4)
      | otherwise = ones hash at
    ones !hash !at
      | at < size = do
          byte <- peekByteOff rest at :: IO Word8
          ones (rotateL (hash `xor` (fromIntegral byte * prime5)) 11 * prime1) (at + 1)
      | otherwise = pure (Checksum (avalanche hash))
    avalanche h0 =
      let h1 = (h0 `xor` (h0 `shiftR` 33)) * prime2
          h2 = (h1 `xor` (h1 `shiftR` 29)) * prime3
       in h2 `xor` (h2 `shiftR` 32)

-- | The 8 bytes at a place, least significant first.
word64 :: Ptr Word8 -> Int -> IO Word64
word64 start at = little byteSwap64 <$> peekByteOff start at
{-# INLINE word64 #-}

-- | The 4 bytes at a place, least significant first.
word32 :: Ptr Word8 -> Int -> IO Word32
word32 start at = little byteSwap32 <$> peekByteOff start at
{-# INLINE word32 #-}

-- | A number that memory holds with its least significant byte first.
little :: (a -> a) -> a -> a
little swap = case targetByteOrder of
  LittleEndian -> id
  BigEndian -> swap
{-# INLINE little #-}
