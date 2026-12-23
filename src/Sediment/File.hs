{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.File
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A file that is read at a place: its size, and its bytes from an
-- offset. Every read of a store goes through one, so that a test can
-- give bytes in memory in place of a file on the drive.
--
-- A file on the drive is opened with 'openPart': it is read with
-- @pread@, from the page cache first ("Sediment.CacheFirst"), by any
-- count of threads at once. It is never mapped in memory: a page of a
-- mapped file that is not in memory stops the whole thread that reads
-- it, and the runtime of GHC with it, where a @pread@ is a call that the
-- runtime can run beside its other threads.
module Sediment.File
  ( -- * A file read at a place
    File (..),
    bytesFile,
    positionedFile,
    readInto,

    -- * Opening files of a store
    Expected (..),
    openPart,
    openParts,
  )
where

import Control.Exception (IOException, onException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (createAndTrim)
import Data.Word (Word8)
import Foreign.Ptr (Ptr, plusPtr)
import Sediment.CacheFirst (readAt)
import System.Posix.Files (fileSize, getFdStatus)
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd)

-- | A file, as a reader sees it, in any monad.
data File m = File
  { -- | the size of the file now, in bytes
    size :: m Int,
    -- | at most this count of bytes from this offset: fewer at the end of
    -- the file, and none past it
    range :: Int -> Int -> m ByteString
  }

-- | A file whose bytes are in memory, for a file that was read whole, and
-- for tests.
bytesFile :: (Applicative m) => ByteString -> File m
bytesFile bytes =
  File
    { size = pure (BS.length bytes),
      range = \offset count -> pure (BS.take count (BS.drop offset bytes))
    }

-- | A file that is read at a place, by any count of threads at once,
-- from the page cache first ('readAt').
--
-- The size of the file is the one that it had when it was opened. A read
-- gives no byte past it: a file of a store does not change while it is
-- open, but for the bytes that a fold adds past the counts of the
-- manifest. So a read that a damaged record makes too long takes no more
-- memory than the file has. A read that the system refuses throws an
-- 'IOError' that names the file.
positionedFile ::
  -- | the name of the file, for the errors
  FilePath ->
  -- | its size in bytes
  Int ->
  Fd ->
  File IO
positionedFile name size descriptor = File {size = pure size, range}
  where
    range offset count
      | offset < 0 || wanted <= 0 = pure BS.empty
      | otherwise = createAndTrim wanted (\buffer -> readInto name size descriptor buffer offset wanted)
      where
        wanted = min count (size - offset)

-- | The read of 'positionedFile' into memory of the caller, for one that
-- reads many times and keeps none of the bytes: at most a count of bytes
-- from an offset, none past the size of the file. It gives the count of
-- the bytes read.
readInto ::
  -- | the name of the file, for the errors
  FilePath ->
  -- | its size in bytes
  Int ->
  Fd ->
  -- | room for the count of bytes
  Ptr Word8 ->
  -- | the offset
  Int ->
  -- | the count of bytes
  Int ->
  IO Int
readInto name size descriptor buffer offset count
  | offset < 0 = pure 0
  | otherwise = fill 0
  where
    wanted = min count (size - offset)
    fill got
      | got >= wanted = pure got
      | otherwise = do
          more <- readAt name descriptor (buffer `plusPtr` got) (wanted - got) (offset + got)
          if more == 0 then pure got else fill (got + more)

-- | How large a file of a store must be, by its manifest.
data Expected
  = -- | A file of records that only grows: the counts of the manifest
    -- give its records, and a fold that did not complete can have added
    -- more.
    AtLeast !Int
  | -- | a file that is written whole, such as a sorted run
    Exactly !Int
  deriving (Eq, Show)

-- | Opens a file of a store for reads at a place, and checks its size:
-- the file with its descriptor, or the path and the reason.
openPart :: (FilePath, Expected) -> IO (Either (FilePath, String) (Fd, File IO))
openPart (name, expected) =
  try (openFd name ReadOnly defaultFileFlags) >>= \case
    Left problem -> pure (Left (name, show (problem :: IOException)))
    Right fd -> do
      size <- fromIntegral . fileSize <$> getFdStatus fd `onException` closeFd fd
      case sizeProblem size of
        Just why -> closeFd fd >> pure (Left (name, why))
        Nothing -> pure (Right (fd, positionedFile name size fd))
  where
    sizeProblem :: Int -> Maybe String
    sizeProblem size = case expected of
      AtLeast least | size < least -> Just ("it has " <> show size <> " bytes, fewer than the " <> show least <> " of the counts of the manifest")
      Exactly bytes | size /= bytes -> Just ("it has " <> show size <> " bytes, and the manifest says " <> show bytes)
      _ -> Nothing

-- | Opens files of a store, as 'openPart' does: each file with its
-- descriptor, or the first that fails. A failure closes the files that
-- are open.
openParts :: [(FilePath, Expected)] -> IO (Either (FilePath, String) [(Fd, File IO)])
openParts = go []
  where
    go opened [] = pure (Right (reverse opened))
    go opened (part : rest) =
      openPart part >>= \case
        Left failure -> mapM_ (closeFd . fst) opened >> pure (Left failure)
        Right file -> go (file : opened) rest
