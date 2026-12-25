{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Blocks
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The sorted runs of a sediment folder on disk: files of blocks of
-- records ("Sediment.RunRecord"), each block compressed.
--
-- == The format
--
-- The records are cut into blocks as "Sediment.Run" says: a block has at
-- most 4,096 bytes of records, or one key with more. Each block is then
-- compressed alone, as one frame of zstd ("Sediment.Zstd"), and the
-- frames are written one after the other. The table of first keys has the
-- offset of each frame, so a lookup stays one search in memory and one
-- read. A block that does not shrink is a frame too, a few bytes longer
-- than the block: there is one way to read a block.
--
-- Folders of before have runs whose blocks are written as they are. The
-- manifest gives the 'Form' of each run. Every new run is compressed, so
-- a fold or a join of such a run gives a compressed one.
--
-- == Why blocks of 4 kB
--
-- On 2 GiB of the addresses of mainnet, whose blocks shrink to 59 % of
-- their size, blocks of 16 kB made a file 2 % smaller. A lookup whose
-- block is not in memory took 212 µs in place of 127 µs, and one whose
-- block is in memory took 21 µs in place of 9 µs.
--
-- == Writing
--
-- A t'Packing' is a run that is being written. It takes whole records in
-- strings of any size ('packRecords'), and writes each block once a
-- record comes that starts the next. The file is the same however the
-- records were cut into strings.
module Sediment.Blocks
  ( -- * Reading
    RunFile (..),
    readBlocks,
    recordsBetween,

    -- * Lookups one after the other
    Buffers,
    newBuffers,
    readThrough,

    -- * Writing
    Packing,
    noBlocks,
    packRecords,
    packRising,
    lastKeyOf,
    packed,

    -- * Writing record by record
    BlockWriter,
    openBlockWriter,
    writeBlockRecord,
    closeBlockWriter,
  )
where

import Control.Concurrent (getNumCapabilities)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Sediment.Checksum (Checksum, Summing, addBytes, checksumSoFar, noBytes)
import Sediment.File (File (..))
import Sediment.Key (compareAt, soughtKey)
import Sediment.Manifest.Typed (Form (..))
import Sediment.Parallel (pooled)
import Sediment.Run
import Sediment.RunRecord (runRecordSize)
import Sediment.Zstd (compressedAll, decompressInto, decompressed, plainSize)
import System.IO (BufferMode (NoBuffering), Handle, IOMode (WriteMode), hClose, hSetBuffering, openBinaryFile)

-- * Reading

-- | A tier of a run: its file, its table of first keys, and how its
-- blocks are written.
data RunFile = RunFile
  { file :: !(File IO),
    -- | the read of the file into memory of the caller: room for a count
    -- of bytes, the offset and the count ('Sediment.File.readInto')
    into :: !(Ptr Word8 -> Int -> Int -> IO Int),
    keys :: !FirstKeys,
    form :: !Form
  }

-- | The records of the blocks from one number to before another: one read
-- of the file, or none for no block. The run must have the blocks.
readBlocks :: RunFile -> Int -> Int -> IO ByteString
readBlocks run from to
  | from >= to = pure BS.empty
  | otherwise = do
      let place = spanOf run.keys from to
      bytes <- run.file.range place.offset place.size
      checkWhole place (BS.length bytes)
      case run.form of
        Plain -> pure bytes
        Zstd -> decompressed [(spanOf run.keys block (block + 1)).size | block <- [from .. to - 1]] bytes

-- | The records of a run from a key, or from the start, to before
-- another, or to the end.
recordsBetween :: RunFile -> Maybe ByteString -> Maybe ByteString -> IO ByteString
recordsBetween run from to = do
  bytes <- readBlocks run first past
  end <- maybe (pure (BS.length bytes)) (`below` bytes) to
  start <- maybe (pure 0) (`below` bytes) from
  pure (BS.drop start (BS.take end bytes))
  where
    first = fromMaybe 0 (from >>= blockNumber run.keys)
    past = maybe (keysBlockCount run.keys) (blocksBelow run.keys) to
    size = keySizeOf run.keys
    below key bytes = orBroken (bytesBelow size (runRecordSize size) key bytes)

-- | Refuses a read of blocks that gave another count of bytes.
checkWhole :: Span -> Int -> IO ()
checkWhole place got =
  when (got /= place.size) . orBroken $
    Left ("the file ends inside the " <> show place.size <> " bytes of blocks at " <> show place.offset)

-- | What was read or written of a run, or the error that it is not one.
orBroken :: Either String a -> IO a
orBroken = either (ioError . userError . ("Sediment: a run: " <>)) pure

-- | Memory for a block as it is in the file, and for its records.
data Buffers = Buffers
  { stored :: !(ForeignPtr Word8),
    plain :: !(ForeignPtr Word8)
  }

-- | Memory for blocks of 'blockSize'.
newBuffers :: IO Buffers
newBuffers = Buffers <$> BI.mallocByteString storedRoom <*> BI.mallocByteString blockSize

-- | Room for a full block in the file: one that does not shrink is a few
-- bytes longer there.
storedRoom :: Int
storedRoom = blockSize + 64

-- | The records of a block, read through the buffers: the next read may
-- write over them, so the caller copies what it keeps before. A block that
-- is too large for the buffers is read as in 'readBlocks'.
readThrough :: Buffers -> RunFile -> Int -> IO ByteString
readThrough buffers run block
  | place.size > (case run.form of Plain -> blockSize; Zstd -> storedRoom) = readBlocks run block (block + 1)
  | otherwise = case run.form of
      Plain -> through buffers.plain
      Zstd -> do
        frame <- through buffers.stored
        size <- plainSize frame
        if size > blockSize
          then decompressed [place.size] frame
          else BI.BS buffers.plain <$> withForeignPtr buffers.plain (\room -> decompressInto room blockSize frame)
  where
    place = spanOf run.keys block (block + 1)
    through buffer = do
      got <- withForeignPtr buffer $ \room -> run.into room place.offset place.size
      checkWhole place got
      pure (BI.BS buffer place.size)

-- * Writing

-- | A run that is being written.
data Packing = Packing
  { keySize :: !Int,
    -- | the first key and the place of each block written
    entries :: !Entries,
    -- | the bytes written
    written :: !Int,
    -- | the records of the last block, which is not written yet: the next
    -- records may belong to it
    open :: !ByteString
  }

-- | A run with no record yet, for keys of a size.
noBlocks :: Int -> Packing
noBlocks keySize = Packing {keySize, entries = noEntries, written = 0, open = BS.empty}

-- | Adds whole records to a run, on so many cores, with what writes the
-- next bytes of its file. The records are in key order, after those before
-- them: records that are not, or not whole, are thrown as an error.
packRecords :: Int -> (ByteString -> IO ()) -> Packing -> ByteString -> IO Packing
packRecords cores write packing = packCut startsOf cores write packing
  where
    startsOf bytes = do
      table <- addRecords packing.keySize bytes (noRecords packing.keySize) >>= firstKeys
      pure [(spanOf table block (block + 1)).offset | block <- [0 .. keysBlockCount table - 1]]

-- | 'packRecords' for a base tier, on one core: the keys must rise
-- strictly, and each value must have a byte. It walks the records with no
-- value of the heap for each. A string after the first is copied to follow
-- the block that is open, so large strings are best.
packRising :: (ByteString -> IO ()) -> Packing -> ByteString -> IO Packing
packRising write packing = packCut (risingStarts packing.keySize) 1 write packing

-- | Where the blocks of whole records start in these bytes, for keys that
-- rise strictly and values that are not empty, or why they are not that.
-- With such keys a block ends before the record that would take it past
-- 'blockSize', as in "Sediment.Run".
risingStarts :: Int -> ByteString -> Either String [Int]
risingStarts keySize bytes
  | BS.null bytes = Right []
  | otherwise = go (-1) 0 0 [0]
  where
    -- The record before, the next one, and the start of its block
    go :: Int -> Int -> Int -> [Int] -> Either String [Int]
    go !before !at !start starts
      | at >= BS.length bytes = Right (reverse starts)
      | size <= keySize || size > BS.length bytes - at =
          Left ("the record at " <> show at <> " of a string of records is not whole")
      | size == keySize + 1 =
          Left ("the key " <> show (keyAt at) <> " has an empty value: a base tier keeps no deletion")
      | before >= 0 && compareAt keySize bytes at (soughtKey (keyAt before)) /= GT =
          Left ("the key " <> show (keyAt at) <> " is not above the key before it")
      | at + size - start > blockSize && at > start = go at (at + size) at (at : starts)
      | otherwise = go at (at + size) start starts
      where
        size = runRecordSize keySize bytes at
    keyAt at = BS.take keySize (BS.drop at bytes)

-- | The key of the last record added, if there is one.
lastKeyOf :: Packing -> Maybe ByteString
lastKeyOf packing
  | BS.null packing.open = Nothing
  | otherwise = Just (go 0)
  where
    go at
      | next >= BS.length packing.open = BS.copy (BS.take packing.keySize (BS.drop at packing.open))
      | otherwise = go next
      where
        next = at + runRecordSize packing.keySize packing.open at

-- | Adds whole records to a run, with what gives the starts of the blocks
-- of a string of records, the first at 0.
packCut :: (ByteString -> Either String [Int]) -> Int -> (ByteString -> IO ()) -> Packing -> ByteString -> IO Packing
packCut startsOf cores write packing records
  | BS.null records = pure packing
  | otherwise = do
      -- The open block starts at 0, so the cuts are those of the whole file
      let bytes = if BS.null packing.open then records else packing.open <> records
      starts <- orBroken (startsOf bytes)
      let blocks = zipWith (\from to -> BS.take (to - from) (BS.drop from bytes)) starts (drop 1 starts)
      after <- writeBlocks cores write packing blocks
      -- A copy: it is a part of the string of all these records
      let !open = BS.copy (BS.drop (last starts) bytes)
      pure $! after {open}

-- | A table being built with the records of these bytes added, walked by
-- their sizes alone.
addRecords :: Int -> ByteString -> Filling -> Either String Filling
addRecords keySize bytes = go 0
  where
    go !at !filling
      | at >= BS.length bytes = Right filling
      | otherwise =
          let size = runRecordSize keySize bytes at
           in if size <= keySize || at + size > BS.length bytes
                then Left ("the record at " <> show at <> " of a run is not whole")
                else go (at + size) (addRecord (BS.take keySize (BS.drop at bytes)) size filling)

-- | Writes blocks, each compressed, and their entries.
writeBlocks :: Int -> (ByteString -> IO ()) -> Packing -> [ByteString] -> IO Packing
writeBlocks _ _ packing [] = pure packing
writeBlocks cores write packing blocks = do
  frames <- pooled cores (groupsOf blocks) compressedAll
  mapM_ (write . fst) frames
  -- Now, not later: the caller may write over the memory of the blocks
  pure $! foldl' add packing (zip blocks (concatMap snd frames))
  where
    add before (block, size) =
      before
        { entries = addEntry (BS.take before.keySize block) before.written before.entries,
          written = before.written + size
        }
    -- So many blocks are compressed and written as one string: 256 kB for
    -- the cores to share, or 4 MB on one core, as many threads that write
    -- small strings to one file wait for each other
    groupsOf [] = []
    groupsOf some = let (group, rest) = splitAt many some in group : groupsOf rest
    many = if cores > 1 then 64 else 1024

-- | Writes the last block of a run, and gives the table of the file.
packed :: (ByteString -> IO ()) -> Packing -> IO FirstKeys
packed write packing = do
  done <- if BS.null packing.open then pure packing else writeBlocks 1 write packing [packing.open]
  orBroken (entriesTable done.keySize done.entries done.written)

-- * Writing record by record

-- | A file of a run that is being written, record by record, from one
-- thread. Its blocks are compressed on every core of the program: it is
-- for a build, not for a server that answers requests.
data BlockWriter = BlockWriter
  { handle :: !Handle,
    cores :: !Int,
    batch :: !(IORef Batch),
    packing :: !(IORef Packing),
    -- | the checksum of the bytes written
    summing :: !(IORef Summing)
  }

-- | Records in memory: so many bytes of the memory are taken.
data Batch = Batch
  { memory :: !(ForeignPtr Word8),
    taken :: !Int
  }

-- | The bytes of the records that a writer gathers before it compresses
-- them: 4 MiB, 1,024 blocks.
batchSize :: Int
batchSize = 4 * 1024 * 1024

newBatch :: IO Batch
newBatch = (\memory -> Batch {memory, taken = 0}) <$> BI.mallocByteString batchSize

-- | Makes a file at a path, for keys of a size.
openBlockWriter :: FilePath -> Int -> IO BlockWriter
openBlockWriter path keySize = do
  handle <- openBinaryFile path WriteMode
  hSetBuffering handle NoBuffering
  cores <- getNumCapabilities
  batch <- newBatch >>= newIORef
  BlockWriter handle cores batch <$> newIORef (noBlocks keySize) <*> newIORef noBytes

-- | Writes the next record: its bytes, whole, its key above those before.
-- What is wrong with records is thrown here or by 'closeBlockWriter'.
writeBlockRecord :: BlockWriter -> ByteString -> IO ()
writeBlockRecord writer record = do
  before <- readIORef writer.batch
  if before.taken + BS.length record <= batchSize
    then add before
    else do
      flush writer
      if BS.length record > batchSize
        then pack writer record
        else readIORef writer.batch >>= add
  where
    add batch = do
      withForeignPtr batch.memory $ \to ->
        unsafeUseAsCStringLen record (\(from, size) -> copyBytes (to `plusPtr` batch.taken) (castPtr from) size)
      writeIORef writer.batch batch {taken = batch.taken + BS.length record}

-- | Compresses and writes the records gathered. The strings made of the
-- memory are gone after it, or copied, so the next records use it again.
flush :: BlockWriter -> IO ()
flush writer = do
  batch <- readIORef writer.batch
  pack writer (BI.BS batch.memory batch.taken)
  writeIORef writer.batch batch {taken = 0}

pack :: BlockWriter -> ByteString -> IO ()
pack writer records = do
  before <- readIORef writer.packing
  packRecords writer.cores (writeSummed writer) before records >>= writeIORef writer.packing

-- | Writes the next bytes of the file, and adds them to its checksum.
writeSummed :: BlockWriter -> ByteString -> IO ()
writeSummed writer bytes = do
  BS.hPut writer.handle bytes
  readIORef writer.summing >>= (`addBytes` bytes) >>= writeIORef writer.summing

-- | Writes what is left, closes the file, and gives its table and its
-- checksum.
closeBlockWriter :: BlockWriter -> IO (FirstKeys, Checksum)
closeBlockWriter writer = do
  flush writer
  table <- readIORef writer.packing >>= packed (writeSummed writer)
  hClose writer.handle
  (,) table <$> (readIORef writer.summing >>= checksumSoFar)
