{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Drive
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- What the steps of the first build ask of the drive, beside the bucket
-- files of "Sediment.Buckets".
--
-- == The problem
--
-- A step is done when its marker is there, and the marker must say the
-- truth after a loss of power. So every file of a step is written to
-- the drive, and not only given to the system, before the marker, and
-- the marker itself is there whole or not at all ('writeDurably',
-- 'syncFile', 'syncFolder'). A sync is a wait for the drive, and syncs
-- that run at the same time share one wait: a writer of several files
-- syncs them together ('syncTogether').
--
-- A flat file is written by several tasks, each at the place of its
-- records, and read back by parts. It gets its whole size when it is
-- created ('createFlat'). A task reads a part through a descriptor of its
-- own ('readAt'): the read moves the place of the descriptor. A write
-- names its place in the call of the system (@pwrite@), so tasks may share
-- a descriptor for 'writeAt'.
--
-- A write of a few bytes at a place whose page is not in the cache of
-- the system waits for the drive to read that page, and ext4 does one
-- write into a file at a time: many such writes far apart in a large
-- file read their pages one after the other, whatever the threads. A
-- fold that writes spenders in place asks the system to read the pages
-- ahead, all at once ('readAhead').
--
-- The reads and the writes go through descriptors, with calls that
-- leave the other threads of the program free: a read through a
-- 'System.IO.Handle' holds one of the few threads of the runtime for as
-- long as the drive takes.
--
-- Step 2 reads every file of the node once, whole, and never again. It
-- reads them past the cache of the system ('readFileStart'), so that the
-- system copies nothing: @cbits\/sediment_read.h@ says what this
-- saves. Steps 3, 4 and 5 read the large files that step 2 wrote the
-- same way, by parts, each with a t'PartReader'. Each part is read once
-- in a pass, and the one file that step 5 reads in several passes, 12
-- GB on mainnet, does not stay in the cache of a machine of 8 GB from
-- one pass to the next. The steps took 9% to 28% less time inside 4
-- cores, and as much or less on 24 (haskoin-indexer, @docs\/design\/first-build.md@, "Steps 3, 4 and
-- 5 past the cache"). The files of the index, such as @txs.dat@, are
-- read through the cache.
--
-- The join of the base and recent files, which writes a second copy of
-- them, asks the room on the drive first ('freeBytes').
module Sediment.Drive
  ( -- * Files that are whole after a loss of power
    writeDurably,
    writeDurablyWith,
    writePrivately,
    temporaryOf,
    syncFile,
    syncFolder,
    syncTogether,
    removeIfThere,
    removeDurably,
    ReadFailure (..),
    readDecoded,
    sizesDiffer,

    -- * Flat files
    createFlat,
    readAt,
    writeAt,
    startToDrive,
    withFd,
    readAhead,
    pageRanges,

    -- * Reads past the cache of the system
    readFileStart,
    mallocForReads,
    PartReader (..),
    withPartReader,
    readPart,
    partReaderMemory,

    -- * Room
    freeBytes,

    -- * Memory
    withMemory,

    -- * Time
    timed,
  )
where

import Control.Concurrent.Async (forConcurrently_)
import Control.Exception (IOException, bracket, onException, throwIO, try)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Word (Word64, Word8)
import Foreign.C.Error (Errno (..), errnoToIOError, throwErrnoPathIfMinus1, throwErrnoPathIfMinus1_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, free, mallocBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTime)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode (WriteMode), SeekMode (AbsoluteSeek), withBinaryFile)
import System.IO.Error (isDoesNotExistError, isFullError)
import System.Posix.Error (throwErrnoPathIfMinus1Retry)
import System.Posix.Fcntl (Advice (AdviceDontNeed, AdviceWillNeed), fileAdvise, fileAllocate)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, getFileStatus, removeLink, setFdSize, setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, fdReadBuf, fdSeek, openFd)
import System.Posix.IO qualified as Posix (OpenMode)
import System.Posix.Internals (withFilePath)
import System.Posix.Types (COff (..), CSsize (..), Fd (..))
import System.Posix.Unistd (fileSynchronise)
import Text.Printf (printf)

-- | Writes a file so that it is there whole, or not at all, also after a
-- loss of power: under another name, to the drive, then renamed.
writeDurably :: FilePath -> ByteString -> IO ()
writeDurably path bytes = writeDurablyWith path (`BS.hPut` bytes)

-- | Writes a file as 'writeDurably' does, with an action that writes
-- its bytes, and gives what the action gives: for a file that is not in
-- memory whole. When the action fails, the file under the other name is
-- removed, and the file that was there stays.
writeDurablyWith :: FilePath -> (Handle -> IO a) -> IO a
writeDurablyWith path write = do
  written <- (withBinaryFile temporary WriteMode write <* syncFile temporary) `onException` removeIfThere temporary
  renameFile temporary path
  syncFolder (takeDirectory path)
  pure written
  where
    temporary = temporaryOf path

-- | Writes a file as 'writeDurably' does, that only its owner may read:
-- the file under the other name has the mode 0600, whatever the mask of
-- the process, before it holds a byte, and keeps it under its name. No
-- step leaves the bytes readable by others, nor a file that a reader
-- which checks the mode refuses.
writePrivately :: FilePath -> ByteString -> IO ()
writePrivately path bytes = writeDurablyWith path (\handle -> setFileMode (temporaryOf path) 0o600 >> BS.hPut handle bytes)

-- | The name under which 'writeDurablyWith' writes a file.
temporaryOf :: FilePath -> FilePath
temporaryOf path = path <> ".new"

-- | Has the system write a file to the drive.
syncFile :: FilePath -> IO ()
syncFile path = bracket (openFd path WriteOnly defaultFileFlags) closeFd fileSynchronise

-- | Has the system write the names of the files of a folder to the
-- drive.
syncFolder :: FilePath -> IO ()
syncFolder path = bracket (openFd path ReadOnly defaultFileFlags {directory = True}) closeFd fileSynchronise

-- | Has the system write files of a folder, given by name, and the names
-- of the folder, to the drive, all at once: each sync in a thread of its
-- own, so that they share their waits for the drive, where syncs one
-- after the other wait in turn. A sync is a @safe@ call: without
-- @-threaded@ the syncs run one after the other, which is correct, only
-- slower. Each file must be closed before: a 'Handle' kept open may hold
-- bytes that a sync through another descriptor does not see.
--
-- The syncs run in groups of 16 at most (@syncGroup@), one group after
-- the other: each holds a descriptor while it waits, and a fold of very large
-- blocks may write a thousand runs of its seen set, past the limit of
-- descriptors of a process. Each group ends whole before the call goes
-- on, also when a sync fails or a stop comes ('forConcurrently_'): no
-- thread and no descriptor is left after the call. A sync that fails, or
-- a file that is not there, throws its error then.
syncTogether :: FilePath -> [FilePath] -> IO ()
syncTogether folder names = mapM_ (`forConcurrently_` id) (groupsOf (syncFolder folder : [syncFile (folder </> name) | name <- names]))
  where
    groupsOf actions = case splitAt syncGroup actions of
      ([], _) -> []
      (group, rest) -> group : groupsOf rest

-- | The most syncs of 'syncTogether' at once: 16, more than the files of
-- a fold of Bitcoin (about 12), far below the usual limit of 1,024
-- descriptors of a process.
syncGroup :: Int
syncGroup = 16

-- | Removes a file, if it is there.
removeIfThere :: FilePath -> IO ()
removeIfThere path = doesFileExist path >>= \there -> when there (removeFile path)

-- | Removes a file, if it is there, and has the system write the names
-- of its folder to the drive: for a marker, whose removal must be on
-- the drive before the files that it describes are touched.
removeDurably :: FilePath -> IO ()
removeDurably path = doesFileExist path >>= \there -> when there (removeFile path >> syncFolder (takeDirectory path))

-- | Why a file could not be read as a value.
data ReadFailure
  = -- | The file is not there.
    Missing
  | -- | The file is there, and the decoder refuses its bytes, with its
    -- reason: for a marker, one of another version of the program, or a
    -- damaged one.
    Undecodable String
  deriving (Eq, Show)

-- | What a decoder gives for the bytes of a file, such as the marker
-- of a step: 'Missing' when the file is not there, 'Undecodable' with
-- the decoder's reason when the decoder refuses the bytes. Any other
-- failure to read the file is thrown. The caller decides what each
-- failure means.
readDecoded :: (ByteString -> Either String a) -> FilePath -> IO (Either ReadFailure a)
readDecoded decoder path =
  try (BS.readFile path) >>= \case
    Left failure | isDoesNotExistError failure -> pure (Left Missing)
    Left failure -> throwIO (failure :: IOException)
    Right bytes -> pure (either (Left . Undecodable) Right (decoder bytes))

-- | The first file of a list that is not there with exactly its count
-- of bytes, with what is wrong, or 'Nothing' when each one is: for a
-- step that looks at the files that it reads before it deletes anything
-- of its own. A file of another size is not the one that a marker
-- describes, and a file that is not there was deleted since.
sizesDiffer :: [(FilePath, Int)] -> IO (Maybe String)
sizesDiffer = \case
  [] -> pure Nothing
  (path, size) : rest ->
    (try (getFileStatus path) :: IO (Either IOException FileStatus)) >>= \case
      Left _ -> pure (Just (path <> " is not there"))
      Right status
        | fromIntegral (fileSize status) /= size ->
            pure (Just (printf "%s has %d bytes, and the markers of the build say %d" path (fromIntegral (fileSize status) :: Int) size))
        | otherwise -> sizesDiffer rest

-- | Creates a flat file of this size in bytes. The file system is asked
-- for the whole room at once, so that it gives room in one piece when it
-- can, and so that a drive that is too small is seen now: that error is
-- thrown. A file system that cannot give room ahead sets the size only.
-- A file that exists stops it: a step starts in folders that it has
-- emptied.
createFlat :: FilePath -> Int -> IO ()
createFlat path size =
  bracket (openFd path WriteOnly defaultFileFlags {creat = Just 0o644, exclusive = True}) closeFd $ \descriptor ->
    onException (reserve descriptor) (removeLink path)
  where
    reserve descriptor = when (size > 0) $ do
      reserved <- try (fileAllocate descriptor 0 (fromIntegral size))
      case reserved of
        Left failure | isFullError failure -> throwIO failure
        Left _ -> setFdSize descriptor (fromIntegral size)
        Right () -> pure ()

-- | The most bytes that one call of the system is asked to read or to
-- write. Linux takes 2 GB less a page in one call, and gives fewer bytes
-- than asked above that.
largestCall :: Int
largestCall = 1024 * 1024 * 1024

-- | Reads this count of bytes at a place of a file into memory, through
-- a descriptor that no other thread uses. Throws an 'IOError' when the
-- file ends before: the path is for that message.
readAt :: FilePath -> Fd -> Int -> Ptr Word8 -> Int -> IO ()
readAt path descriptor at memory size = do
  _ <- fdSeek descriptor AbsoluteSeek (fromIntegral at)
  -- A read may give fewer bytes than it was asked for before the end of
  -- the file: only a read that gives none says that the file ends
  let fill got
        | got >= size = pure ()
        | otherwise =
            fdReadBuf descriptor (memory `plusPtr` got) (fromIntegral (min largestCall (size - got))) >>= \case
              0 -> endsBefore path descriptor at size
              more -> fill (got + fromIntegral more)
  fill 0

-- | Throws the error of a read of this count of bytes at a place of a
-- file that ends before, with where it ends, which the descriptor gives:
-- a place past the end gives no byte at all.
endsBefore :: FilePath -> Fd -> Int -> Int -> IO a
endsBefore path descriptor at size = do
  end <- fileSize <$> getFdStatus descriptor
  ioError . userError $ path <> ": the file ends at byte " <> show end <> ", before the " <> show size <> " bytes that were to be read at byte " <> show at

-- | Writes this count of bytes at a place of a flat file. Several threads
-- may write through one descriptor, each at places of its own. Throws an 'IOError' when the
-- system takes no byte, as on a drive that is full: the path is for
-- that message.
--
-- Unlike a write at the end of a bucket file
-- ('Sediment.Buckets.writeWhole'), a write at a place
-- that the system cut short is completed by a second call: nobody else
-- writes these bytes of the file.
writeAt :: FilePath -> Fd -> Int -> Ptr Word8 -> Int -> IO ()
writeAt path descriptor at bytes size = go 0
  where
    go written
      | written >= size = pure ()
      | otherwise =
          throwErrnoPathIfMinus1Retry "write" path (c_pwrite descriptor (bytes `plusPtr` written) (fromIntegral (min largestCall (size - written))) (fromIntegral (at + written))) >>= \case
            0 -> ioError . userError $ path <> ": only " <> show written <> " of " <> show size <> " bytes could be written at byte " <> show at <> ". Is the drive full?"
            more -> go (written + fromIntegral more)

-- | @pwrite@ of the C library.
foreign import ccall safe "pwrite"
  c_pwrite :: Fd -> Ptr Word8 -> CSize -> COff -> IO CSsize

-- | Asks the system to start to write these bytes of a file, a place and a
-- count, to the drive, and does not wait: so that little is left for the
-- sync that comes later. The system also drops from its cache those of them
-- that are on the drive already.
startToDrive :: Fd -> Int -> Int -> IO ()
startToDrive descriptor at size =
  -- A count of 0 would stand for the rest of the file
  when (size > 0) (fileAdvise descriptor (fromIntegral at) (fromIntegral size) AdviceDontNeed)

-- | Runs an action with a descriptor of a file that is there, for the
-- one thread that reads or writes at places of it.
withFd :: FilePath -> Posix.OpenMode -> (Fd -> IO a) -> IO a
withFd path mode = bracket (openFd path mode defaultFileFlags) closeFd

-- | Asks the system to read into its cache the pages of a file that hold
-- these places, each of so many bytes, and does not wait for the reads:
-- for the writes at these places that come next. The system reads the
-- pages all at once, as many as the drive takes, where each write would
-- read its own page in turn (see the head of the module). On mainnet, a
-- fold of 144 blocks wrote 498,521 spenders in place in 4.6 to 8.2 s
-- without this, and in 0.8 to 0.9 s with it (haskoin-indexer, @docs\/design\/following-the-chain.md@, the
-- measures of "Following the chain").
--
-- It is only a request: the system may refuse it, or drop the pages
-- before the writes, and a write then reads its page itself, as without
-- the request.
readAhead :: Fd -> Int -> [Int] -> IO ()
readAhead descriptor size places =
  forM_ (pageRanges size places) $ \(at, count) ->
    fileAdvise descriptor (fromIntegral at) (fromIntegral count) AdviceWillNeed

-- | The ranges of bytes, as a first byte and a count, that cover places
-- of so many bytes each, for 'readAhead'. A place less than 4 kB, the
-- smallest page of Linux, after the end of the range before it joins
-- that range: no whole page lies between them, so a range holds no page
-- that no place needs. Places in their order give the fewest ranges, and
-- one call of the system for each.
pageRanges :: Int -> [Int] -> [(Int, Int)]
pageRanges size = \case
  [] -> []
  at : rest -> extend at (at + size) rest
  where
    extend start end = \case
      at : rest | at >= start, at - end < smallestPage -> extend start (max end (at + size)) rest
      rest -> (start, end - start) : pageRanges size rest
    smallestPage = 4096

-- | The bytes that a program may still take on the drive of a file or
-- a folder: what @statvfs@ gives a program that has not the rights of
-- the administrator of the system. Throws an 'IOError' that names the
-- path when the system cannot say.
freeBytes :: FilePath -> IO Word64
freeBytes path = withCString path $ \name -> alloca $ \bytes -> do
  throwErrnoPathIfMinus1_ "statvfs" path (c_freeBytes name bytes)
  peek bytes

-- | @sediment_free_bytes@ of @cbits\/sediment_room.h@.
foreign import ccall safe "sediment_free_bytes"
  c_freeBytes :: CString -> Ptr Word64 -> IO CInt

-- | Reads at most this count of bytes from the start of a file into
-- memory of 'mallocForReads', past the cache of the system when the file
-- system allows it: the count of bytes read, which is less only when the
-- file is shorter. For a file that the program reads once whole, as step
-- 2 reads those of the node. The call is @safe@: the other threads of the
-- runtime go on while the drive reads.
readFileStart :: FilePath -> Ptr Word8 -> Int -> IO Int
readFileStart path memory size =
  withFilePath path $ \name ->
    fromIntegral <$> throwErrnoPathIfMinus1 "read" path (c_readStart name memory (fromIntegral size) 1)

-- | Memory of the C heap that 'readFileStart' reads this count of bytes
-- into: the count rounded up to 4,096 bytes, at a place that is a
-- multiple of 4,096. Free it with 'free'.
mallocForReads :: Int -> IO (Ptr Word8)
mallocForReads size = alloca $ \place -> do
  code <- c_posixMemalign place readAlignment (fromIntegral (max 1 rounded))
  if code == 0
    then peek place
    else throwIO (errnoToIOError "posix_memalign" (Errno code) Nothing Nothing)
  where
    rounded = roundedToReads size

-- | A file open to be read past the cache of the system, by parts, with
-- memory of the C heap for its largest part: for a file that a step
-- reads in large pieces that nothing reads again soon. A reader is for
-- one thread: a read that the file system refuses past the cache turns
-- its descriptor into one that reads through the cache.
data PartReader = PartReader
  { -- | the path of the file, for the messages of a failure
    path :: !FilePath,
    descriptor :: !Fd,
    -- | the memory of the parts, aligned to 4,096 bytes, of
    -- 'partReaderMemory' bytes for parts of @largest@ bytes at most
    memory :: !(Ptr Word8),
    largest :: !Int
  }

-- | Runs an action with a reader of a file for parts of this count of
-- bytes at most, and closes the file and frees the memory when the
-- action ends.
withPartReader :: FilePath -> Int -> (PartReader -> IO a) -> IO a
withPartReader path largest action =
  bracket open closeFd $ \descriptor ->
    bracket (mallocForReads (partReaderMemory largest)) free $ \memory ->
      action PartReader {path, descriptor, memory, largest}
  where
    open = withFilePath path $ \name -> Fd <$> throwErrnoPathIfMinus1 "open" path (c_readOpen name 1)

-- | Reads this count of bytes at this place of the file of a reader into
-- the memory of the reader, and gives where they start there. A read
-- past the cache starts at the place rounded down to a multiple of 4,096
-- bytes, so the bytes asked start that far into the memory. They stay
-- there until the next read of the reader. Throws an 'IOError' when the
-- file ends before.
readPart :: PartReader -> Int -> Int -> IO (Ptr Word8)
readPart reader at size = do
  when (size > reader.largest) . ioError . userError $
    reader.path <> ": a part of " <> show size <> " bytes is more than the " <> show reader.largest <> " that its reader has room for"
  got <- fromIntegral <$> throwErrnoPathIfMinus1 "read" reader.path (c_readAt reader.descriptor reader.memory (fromIntegral at) (fromIntegral size))
  when (got < size) (endsBefore reader.path reader.descriptor at size)
  pure (reader.memory `plusPtr` (at `mod` fromIntegral readAlignment))

-- | The bytes of memory of a reader for parts of this count of bytes at
-- most: room for the bytes before a part, down to a multiple of 4,096,
-- and for the part, rounded up to 4,096. So a part may be at any place.
partReaderMemory :: Int -> Int
partReaderMemory largest = roundedToReads (largest + fromIntegral readAlignment - 1)

-- | A count of bytes rounded up to 'readAlignment'.
roundedToReads :: Int -> Int
roundedToReads size = (size + alignment - 1) `div` alignment * alignment
  where
    alignment = fromIntegral readAlignment

-- | @SEDIMENT_READ_ALIGN@ of @cbits\/sediment_read.h@.
readAlignment :: CSize
readAlignment = 4096

-- | @sediment_read_start@ of @cbits\/sediment_read.h@.
foreign import ccall safe "sediment_read_start"
  c_readStart :: CString -> Ptr Word8 -> CSize -> CInt -> IO Int64

-- | @sediment_read_open@ of @cbits\/sediment_read.h@.
foreign import ccall safe "sediment_read_open"
  c_readOpen :: CString -> CInt -> IO CInt

-- | @sediment_read_at@ of @cbits\/sediment_read.h@.
foreign import ccall safe "sediment_read_at"
  c_readAt :: Fd -> Ptr Word8 -> Word64 -> CSize -> IO Int64

-- | @posix_memalign@ of the C library.
foreign import ccall unsafe "stdlib.h posix_memalign"
  c_posixMemalign :: Ptr (Ptr Word8) -> CSize -> CSize -> IO CInt

-- | Runs an action with this count of bytes of memory of the C heap,
-- which the collector does not manage and does not move, and frees
-- them.
withMemory :: Int -> (Ptr Word8 -> IO a) -> IO a
withMemory size = bracket (mallocBytes (max 1 size)) free

-- | The result of an action and the time it took, in seconds.
timed :: IO a -> IO (a, Double)
timed action = do
  start <- getMonotonicTime
  result <- action
  end <- getMonotonicTime
  pure (result, end - start)
