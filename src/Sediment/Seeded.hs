{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Sediment.Seeded
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- Keys that others can choose. A hash index cuts the first bits of its
-- key into a bucket, so a key that an attacker can pick, such as the id
-- of a transaction that they made, lets them fill one bucket. A seeded
-- index first passes each key through 'keyed': SipHash-2-4 with a seed
-- that the store made at random and keeps in its manifest. Without the
-- seed nobody can tell which keys share a bucket. 'keyed128' is the
-- variant of SipHash-2-4 with 128 bits of output, for keys that need
-- more than 64.
--
-- The hash is written in Haskell, after the reference of the paper
-- (Aumasson and Bernstein, 2012), and checked against its published
-- outputs.
module Sediment.Seeded
  ( -- * The seed
    Seed,
    newSeed,
    seedFromBytes,
    seedBytes,
    seedHex,
    seedFromHex,

    -- * The hashes
    keyed,
    keyedWord,
    keyed128,
    pokeKeyed128,
  )
where

import Control.Monad (unless)
import Data.Bits (rotateL, shiftL, shiftR, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal (unsafeCreate)
import Data.ByteString.Unsafe (unsafeIndex)
import Data.Char (digitToInt, intToDigit)
import Data.Word (Word64, Word8, byteSwap64)
import Foreign.Ptr (Ptr, plusPtr)
import Sediment.Key.Unchecked (pokeWord64, word64At)
import System.IO (IOMode (ReadMode), withBinaryFile)

-- | The key of the hash: 16 bytes. Its 'Show' hides them, so that a log
-- of a layout does not give the seed away.
newtype Seed = Seed ByteString
  deriving (Eq, Ord)

instance Show Seed where
  show _ = "Seed _"

-- | A seed of 16 bytes from @\/dev\/urandom@.
newSeed :: IO Seed
newSeed = withBinaryFile "/dev/urandom" ReadMode $ \handle -> do
  bytes <- BS.hGet handle 16
  unless (BS.length bytes == 16) (ioError (userError "/dev/urandom gave fewer than 16 bytes"))
  pure (Seed bytes)

-- | A seed from its 16 bytes, and nothing else.
seedFromBytes :: ByteString -> Maybe Seed
seedFromBytes bytes
  | BS.length bytes == 16 = Just (Seed bytes)
  | otherwise = Nothing

-- | The 16 bytes of a seed.
seedBytes :: Seed -> ByteString
seedBytes (Seed bytes) = bytes

-- | A seed as 32 digits of hex, in lower case.
seedHex :: Seed -> ByteString
seedHex (Seed bytes) = BC.pack (concatMap digits (BS.unpack bytes))
  where
    digits :: Word8 -> String
    digits byte = [intToDigit (fromIntegral (byte `shiftR` 4)), intToDigit (fromIntegral (byte `mod` 16))]

-- | A seed from 32 digits of hex in lower case, as 'seedHex' gives them.
seedFromHex :: ByteString -> Either String Seed
seedFromHex text
  | BS.length text /= 32 || not (BC.all lowerHex text) = Left "a seed is 32 digits of hex in lower case"
  | otherwise = Right (Seed (BS.pack (pairs (map digitToInt (BC.unpack text)))))
  where
    lowerHex c = c `elem` ['0' .. '9'] || c `elem` ['a' .. 'f']
    pairs (high : low : rest) = fromIntegral (high * 16 + low) : pairs rest
    pairs _ = []

-- | The state of SipHash.
data State = State !Word64 !Word64 !Word64 !Word64

-- | One round of SipHash.
sipRound :: State -> State
sipRound (State v0 v1 v2 v3) =
  let a0 = v0 + v1
      a1 = v1 `rotateL` 13 `xor` a0
      a2 = a0 `rotateL` 32
      a3 = v2 + v3
      a4 = v3 `rotateL` 16 `xor` a3
      b0 = a2 + a4
      b1 = a4 `rotateL` 21 `xor` b0
      b2 = a3 + a1
      b3 = a1 `rotateL` 17 `xor` b2
      b4 = b2 `rotateL` 32
   in State b0 b3 b4 b1
{-# INLINE sipRound #-}

-- | The state after SipHash has taken in a message, last word included,
-- with @tweak@ xor-ed into @v1@ at the start: 0 for 64 bits of output,
-- 0xee for 128.
absorb :: Word64 -> Seed -> ByteString -> State
absorb tweak (Seed seed) message = compress absorbed (wordAt message (8 * whole) (BS.length message - 8 * whole) .|. (fromIntegral (BS.length message) `shiftL` 56))
  where
    k0 = wordAt seed 0 8
    k1 = wordAt seed 8 8
    start = State (k0 `xor` 0x736f6d6570736575) (k1 `xor` 0x646f72616e646f6d `xor` tweak) (k0 `xor` 0x6c7967656e657261) (k1 `xor` 0x7465646279746573)
    whole = BS.length message `div` 8
    -- the 8-byte words, then the last word: the rest and the length
    absorbed = go 0 start
    go :: Int -> State -> State
    go i !state
      | i >= whole = state
      | otherwise = go (i + 1) (compress state (wordAt message (8 * i) 8))
    compress (State v0 v1 v2 v3) word =
      let State w0 w1 w2 w3 = sipRound (sipRound (State v0 v1 v2 (v3 `xor` word)))
       in State (w0 `xor` word) w1 w2 w3
{-# INLINE absorb #-}

-- | Four rounds, and the xor of the four words of the state.
finish :: State -> Word64
finish state = f0 `xor` f1 `xor` f2 `xor` f3
  where
    State f0 f1 f2 f3 = sipRound (sipRound (sipRound (sipRound state)))
{-# INLINE finish #-}

-- | The 8 bytes of a key under a seed: SipHash-2-4, most significant
-- byte of the result first, as every number of sediment is written. (The
-- reference prints the result least significant byte first: reverse its
-- bytes to compare.) A key of any length is hashed.
keyed :: Seed -> ByteString -> ByteString
keyed seed message = unsafeCreate 8 (`pokeWord64` keyedWord seed message)

-- | 'keyed' as a number, with no string made for it: for the many keys of
-- a build.
keyedWord :: Seed -> ByteString -> Word64
keyedWord seed message = finish (xorV2 (absorb 0 seed message) 0xff)

-- | The 16 bytes of a key under a seed: SipHash-2-4 with 128 bits of
-- output, as the reference has it. The first 8 bytes are the first word
-- of the result and the last 8 the second, each most significant byte
-- first, as 'keyed' gives its word. (The reference prints each word
-- least significant byte first: reverse each half to compare.) A key of
-- any length is hashed.
keyed128 :: Seed -> ByteString -> ByteString
keyed128 seed message = unsafeCreate 16 (pokeKeyed128 seed message)

-- | Writes the 16 bytes of 'keyed128' to memory, with no string made for
-- them: for the many keys of a build.
pokeKeyed128 :: Seed -> ByteString -> Ptr Word8 -> IO ()
pokeKeyed128 seed message out = do
  pokeWord64 out first
  pokeWord64 (out `plusPtr` 8) (finish (xorV1 afterFirst 0xdd))
  where
    State a0 a1 a2 a3 = absorb 0xee seed message
    afterFirst = sipRound (sipRound (sipRound (sipRound (State a0 a1 (a2 `xor` 0xee) a3))))
    first = let State f0 f1 f2 f3 = afterFirst in f0 `xor` f1 `xor` f2 `xor` f3

xorV2 :: State -> Word64 -> State
xorV2 (State v0 v1 v2 v3) x = State v0 v1 (v2 `xor` x) v3
{-# INLINE xorV2 #-}

xorV1 :: State -> Word64 -> State
xorV1 (State v0 v1 v2 v3) x = State v0 (v1 `xor` x) v2 v3
{-# INLINE xorV1 #-}

-- | The number of the so many bytes at a place, 8 at most, least
-- significant first.
wordAt :: ByteString -> Int -> Int -> Word64
wordAt bytes at size
  | size == 8 = byteSwap64 (word64At bytes at)
  | otherwise = go (size - 1) 0
  where
    go :: Int -> Word64 -> Word64
    go i !n
      | i < 0 = n
      | otherwise = go (i - 1) (n `shiftL` 8 .|. fromIntegral (unsafeIndex bytes (at + i)))
{-# INLINE wordAt #-}
