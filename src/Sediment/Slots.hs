-- |
-- Module      : Sediment.Slots
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A file of slots: records of one size, each empty when it is added and
-- filled once, later, in place. In haskoin-indexer, the spender of each
-- output is such a slot: an output is added with no spender, and the
-- block that spends it fills its slot.
--
-- == The problem
--
-- A fill writes in the middle of a file that readers read, and a fold
-- that stops after some fills and before its manifest leaves them there,
-- for blocks that the manifest does not hold.
--
-- == The design
--
-- Before its fills, a fold writes its undo list ('encodeUndoList'): the
-- numbers of the slots that it fills. A fold that finds an undo list of
-- a fold that did not commit empties those slots again before it does
-- anything else. Readers keep the newer fills in memory, in the recent
-- layer, and look there first, so a fill that a fold has written but not
-- committed gives no answer that the recent layer does not give too.
module Sediment.Slots
  ( writeInPlace,

    -- * The undo list
    encodeUndoList,
    decodeUndoList,
  )
where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (forConcurrently_)
import Control.Monad (forM_, replicateM, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString, toLazyByteString, word64BE)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Bytewise (getBE, getBytes, remaining, runGet)
import Data.Word (Word64)
import Foreign.Ptr (castPtr)
import Sediment.Drive (readAhead, withFd, writeAt)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly))
import System.Posix.Unistd (fileSynchronise)

-- | Writes the bytes of each slot in place, several parts of the file at
-- once, and has the system write the file to the drive. The slots are
-- given by their numbers, in their order, so that each part writes near
-- places; the bytes of each are the size of a slot. The system is asked
-- first to read the pages of the writes ('readAhead'): in
-- haskoin-indexer most are pages of old blocks that are not in its
-- cache, and a fold of 144 blocks fills 330,000 to 437,000 slots.
--
-- The bytes of each slot are made in the thread that writes them, so a
-- list of bytes not yet evaluated is made on every core.
writeInPlace ::
  FilePath ->
  -- | the size of a slot
  Int ->
  -- | the slots to write, by number, in order
  [(Word64, ByteString)] ->
  IO ()
writeInPlace path size slots = do
  forM_ slots $ \(slot, bytes) ->
    when (BS.length bytes /= size) . ioError . userError $
      path <> ": slot " <> show slot <> " has " <> show (BS.length bytes) <> " bytes, not " <> show size
  withFd path ReadOnly $ \descriptor ->
    readAhead descriptor size [size * fromIntegral slot | (slot, _) <- slots]
  parts <- getNumCapabilities
  let chunk = max 1 ((length slots + parts - 1) `div` max 1 parts)
  forConcurrently_ (chunks chunk slots) $ \part ->
    withFd path WriteOnly $ \descriptor ->
      forM_ part $ \(slot, bytes) ->
        unsafeUseAsCStringLen bytes $ \(pointer, count) ->
          writeAt path descriptor (size * fromIntegral slot) (castPtr pointer) count
  withFd path WriteOnly fileSynchronise
  where
    chunks count items = case splitAt count items of
      ([], _) -> []
      (part, rest) -> part : chunks count rest

-- | The bytes of an undo list: its first line, which names its format
-- and version and ends with a line feed; then bytes of the caller's,
-- such as the block that the fold ends at; then the number of each slot
-- that the fold fills, as 8 bytes, most significant first.
encodeUndoList :: ByteString -> ByteString -> [Word64] -> ByteString
encodeUndoList line header slots =
  line <> BL.toStrict (toLazyByteString (byteString header <> foldMap word64BE slots))

-- | An undo list from its bytes, with its first line and the size of the
-- caller's bytes: those bytes, and the slots.
decodeUndoList :: ByteString -> Int -> ByteString -> Either String (ByteString, [Word64])
decodeUndoList line headerSize bytes
  | not (line `BS.isPrefixOf` bytes) = Left "the file is not an undo list of this format"
  | otherwise = runGet list (BS.drop (BS.length line) bytes)
  where
    list = do
      header <- getBytes headerSize
      left <- remaining
      when (left `mod` 8 /= 0) . fail $ "an undo list whose slots end in " <> show (left `mod` 8) <> " stray bytes"
      let count = left `div` 8
      slots <- replicateM count (getBE @Word64)
      pure (header, slots)
