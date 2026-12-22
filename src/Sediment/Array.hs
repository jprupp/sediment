-- |
-- Module      : Sediment.Array
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A file of records of one size: record @n@ is at byte @n × size@. The
-- manifest gives the count of its records. A fold adds records past that
-- count, then commits the new count with the manifest; a fold that
-- stopped before its manifest is undone by cutting the file back to the
-- count of the manifest ('replaceEnd' with no bytes). A reader never
-- reads past the count of its manifest, so what a fold adds stays out of
-- sight until it commits.
module Sediment.Array
  ( recordsAt,
    replaceEnd,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign.Ptr (castPtr)
import Sediment.Drive (withFd, writeAt)
import Sediment.File (File (..))
import System.Posix.Files (setFdSize)
import System.Posix.IO (OpenMode (WriteOnly))
import System.Posix.Unistd (fileSynchronise)

-- | The bytes of a count of records of a size, from the record of a
-- number: fewer at the end of the file.
recordsAt :: File m -> Int -> Int -> Int -> m ByteString
recordsAt file size first count = range file (size * first) (size * count)
  where
    range (File _ r) = r

-- | Writes bytes into a file at an offset, cuts the file where they end,
-- and has the system write it to the drive.
replaceEnd :: FilePath -> Int -> ByteString -> IO ()
replaceEnd path at bytes =
  withFd path WriteOnly $ \descriptor -> do
    unsafeUseAsCStringLen bytes $ \(pointer, size) -> writeAt path descriptor at (castPtr pointer) size
    setFdSize descriptor (fromIntegral (at + BS.length bytes))
    fileSynchronise descriptor
