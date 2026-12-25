-- |
-- Module      : Sediment.Zstd
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- Bytes compressed with zstd, and back: the blocks of a sorted run
-- ("Sediment.Blocks").
--
-- Each string is one frame of zstd, which holds the size of what it was
-- made from. Bytes that do not shrink make a frame a few bytes longer
-- than they are.
--
-- A context is the memory that zstd works in, about 100 kB. One is not
-- made for each call: a call takes one that no other call uses from a
-- list, and puts it back. The list grows to as many as were ever in use
-- at once, about one for each core. A context that an exception keeps from
-- the list is freed by the garbage collector.
module Sediment.Zstd
  ( compressedAll,
    decompressed,
    decompressInto,
    plainSize,
  )
where

import Codec.Compression.Zstd.FFI qualified as Zstd
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Word (Word8)
import Foreign.C.Types (CSize)
import Foreign.ForeignPtr (FinalizerPtr, ForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, plusPtr)
import System.IO.Unsafe (unsafePerformIO)

-- | The level of compression: 1. On 2 GiB of the addresses and of the
-- coins of mainnet, in blocks of 4 kB, level 3 gives files 3 % and 0 %
-- smaller, takes a third more time to compress, and as much to read.
level :: Int
level = 1

-- | The frames of these strings, one after the other, and the size of each.
-- They are made at their places in one memory, with one context: a string
-- of its own for each block would be 8 kB for the garbage collector, and
-- the cores would wait for each other at the list of contexts.
compressedAll :: [ByteString] -> IO (ByteString, [Int])
compressedAll strings =
  withContext compressors (Zstd.checkAlloc "ZSTD_createCCtx" Zstd.createCCtx) Zstd.p_freeCCtx $ \context -> do
    room <- fromIntegral . sum <$> mapM (Zstd.compressBound . fromIntegral . BS.length) strings
    BI.createAndTrim' room $ \to -> do
      let go !at sizes = \case
            [] -> pure (0, at, reverse sizes)
            bytes : rest -> do
              size <- unsafeUseAsCStringLen bytes $ \(from, count) -> do
                let left = fromIntegral (room - at)
                Zstd.compressCCtx context (to `plusPtr` at) left from (fromIntegral count) (fromIntegral level)
                  >>= checked
              go (at + size) (size : sizes) rest
      go 0 [] strings

-- | The bytes that a frame was made from, or that several frames one
-- after the other were, given the size of each frame.
decompressed :: [Int] -> ByteString -> IO ByteString
decompressed sizes frames = do
  size <- sum <$> mapM plainSize (split sizes frames)
  BI.create size $ \to -> do
    got <- decompressInto to size frames
    when (got /= size) $ failed ("frames of " <> show size <> " bytes gave " <> show got)
  where
    split [] _ = []
    split (size : rest) bytes = BS.take size bytes : split rest (BS.drop size bytes)

-- | Writes the bytes that frames were made from at a place with room for
-- so many, and gives their count. Frames of more bytes are refused.
decompressInto :: Ptr Word8 -> Int -> ByteString -> IO Int
decompressInto to room frames =
  withContext decompressors (Zstd.checkAlloc "ZSTD_createDCtx" Zstd.createDCtx) Zstd.p_freeDCtx $ \context ->
    unsafeUseAsCStringLen frames $ \(from, size) ->
      Zstd.decompressDCtx context to (fromIntegral room) from (fromIntegral size) >>= checked

-- | The size of the bytes that a frame was made from, which it holds.
plainSize :: ByteString -> IO Int
plainSize frame = unsafeUseAsCStringLen frame $ \(from, size) ->
  fromIntegral <$> Zstd.getDecompressedSize from (fromIntegral size)

-- | The count that a call of zstd gives, or its error, thrown.
checked :: CSize -> IO Int
checked result
  | Zstd.isError result = failed (Zstd.getErrorName result)
  | otherwise = pure (fromIntegral result)

failed :: String -> IO a
failed why = ioError (userError ("Sediment: zstd: " <> why))

-- | Runs an action with a context of a list, or with a new one when all
-- are in use.
withContext :: IORef [ForeignPtr context] -> IO (Ptr context) -> FinalizerPtr context -> (Ptr context -> IO a) -> IO a
withContext free create release action = do
  taken <- atomicModifyIORef' free $ \case
    [] -> ([], Nothing)
    context : rest -> (rest, Just context)
  context <- maybe (create >>= newForeignPtr release) pure taken
  result <- withForeignPtr context action
  atomicModifyIORef' free (\rest -> (context : rest, ()))
  pure result

-- | The contexts that no call uses now.
compressors :: IORef [ForeignPtr Zstd.CCtx]
compressors = unsafePerformIO (newIORef [])
{-# NOINLINE compressors #-}

decompressors :: IORef [ForeignPtr Zstd.DCtx]
decompressors = unsafePerformIO (newIORef [])
{-# NOINLINE decompressors #-}
