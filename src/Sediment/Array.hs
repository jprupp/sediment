{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}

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
--
-- An array can also stay open, as t'Records', for a writer that adds records
-- at its end, one batch after another, while other threads read the
-- records written before. Its records are written once and never again,
-- so a reader that knows a count of records reads the same bytes as long
-- as it reads. The writer adds a batch past the end, has the system put
-- it on the drive ('syncRecords'), and only then commits the new end
-- wherever it keeps it, as in another database; a crash in between
-- leaves records past that end, which the next batch writes again.
module Sediment.Array
  ( -- * A file of records read whole
    recordsAt,
    replaceEnd,

    -- * A file of records kept open
    Records,
    openRecords,
    closeRecords,
    recordsSize,
    recordsEnd,
    setRecordsEnd,
    readRecords,
    writeRecords,
    syncRecords,
  )
where

import Control.Exception (onException)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.C.Error (throwErrnoIfMinus1Retry, throwErrnoIfMinus1Retry_)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Sediment.Drive (syncFolder, withFd, writeAt)
import Sediment.File (File (File), positionedFile)
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory)
import System.Posix.Files (fileSize, getFdStatus, setFdSize)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (COff (..), CSsize (..), Fd (..))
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

-- | A file of records of one size, open, and the count of its records
-- that its writer has written: the first free record.
data Records = Records
  { path :: !FilePath,
    descriptor :: !Fd,
    -- | the size of a record, in bytes
    size :: !Int,
    -- | the first record past those written
    end :: !(IORef Int)
  }

-- | Opens a file of records of a size, made empty if there is none. Its
-- end is its size in whole records: a record that a crash cut short is
-- past the end, and the next write writes it again. A file that it
-- creates has its folder synced before it returns, so that the name of
-- the file is on the drive when 'syncRecords' returns.
openRecords :: FilePath -> Int -> IO Records
openRecords path size = do
  when (size < 1) . ioError . userError $ path <> ": a record of " <> show size <> " bytes"
  there <- doesFileExist path
  descriptor <- openFd path ReadWrite defaultFileFlags {creat = Just 0o644}
  unless there $ syncFolder (takeDirectory path) `onException` closeFd descriptor
  bytes <- fromIntegral . fileSize <$> getFdStatus descriptor
  end <- newIORef (bytes `div` size)
  pure Records {path, descriptor, size, end}

-- | Closes the file.
closeRecords :: Records -> IO ()
closeRecords records = closeFd records.descriptor

-- | The size of a record, in bytes.
recordsSize :: Records -> Int
recordsSize records = records.size

-- | The first record past those written: where the next batch goes.
recordsEnd :: Records -> IO Int
recordsEnd records = readIORef records.end

-- | Notes that the records up to one are written: after the writer has
-- committed them.
setRecordsEnd :: Records -> Int -> IO ()
setRecordsEnd records = writeIORef records.end

-- | A count of records from the record of a number, from the page cache
-- first: fewer at the end of the file. Any number of threads read at
-- once, while the writer writes past the records that they read.
readRecords :: Records -> Int -> Int -> IO ByteString
readRecords records first count = range (records.size * first) (records.size * count)
  where
    -- The size of the file changes as the writer adds records: a read
    -- stops where the file ends, whatever its size when it was opened
    File _ range = positionedFile records.path maxBound records.descriptor

-- | Writes records from the record of a number, all of them, at their
-- places, by one call of the system or more. Records already written are
-- never written again, so the writer writes only past the end.
writeRecords :: Records -> Int -> ByteString -> IO ()
writeRecords records first bytes =
  unsafeUseAsCStringLen bytes $ \(pointer, count) -> go (castPtr pointer) count (records.size * first)
  where
    Fd descriptor = records.descriptor
    go :: Ptr Word8 -> Int -> Int -> IO ()
    go pointer count at = when (count > 0) $ do
      written <- fromIntegral <$> throwErrnoIfMinus1Retry ("pwrite of " <> records.path) (c_pwrite descriptor pointer (fromIntegral count) (fromIntegral at))
      when (written == 0) . ioError . userError $ records.path <> ": no byte could be written at byte " <> show at <> ". Is the drive full?"
      go (pointer `plusPtr` written) (count - written) (at + written)

-- | Has the system put the records written on the drive.
syncRecords :: Records -> IO ()
syncRecords records = throwErrnoIfMinus1Retry_ ("fdatasync of " <> records.path) (c_fdatasync descriptor)
  where
    Fd descriptor = records.descriptor

-- | The call of the C library that writes at a place of a file, without
-- moving the place that other reads and writes share. @safe@: it may wait
-- for the drive.
foreign import ccall safe "pwrite"
  c_pwrite :: CInt -> Ptr Word8 -> CSize -> COff -> IO CSsize

-- | The call of the C library that puts the bytes of a file on the drive,
-- without the times of the file that no read needs.
foreign import ccall safe "fdatasync"
  c_fdatasync :: CInt -> IO CInt
