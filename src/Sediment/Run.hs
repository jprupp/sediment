{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Run
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- What the files of a sorted run share: their records in blocks
-- of 4 kB, and the table of the first key of each block, which finds the
-- block of a key with no read of the disk.
--
-- == The problem
--
-- In haskoin-indexer, the file of transaction ids and the address file
-- are sorted runs, and hold 1.5 billion records each. A search by halves in such a file is
-- 30 reads of the disk. The wallet asks about thousands of addresses in
-- one sync, most of them never used, so a lookup must cost one read,
-- whether the key is in the file or not.
--
-- == The design
--
-- A sorted file is its records one after the other, with nothing between
-- them and nothing around them. Each record starts with its key, of a
-- fixed size for the file. The records are cut in /blocks/: a block is a
-- run of whole records of 4,096 bytes at most ('blockSize'). The table
-- has one entry for each block: the key of its first record, and the
-- offset of the block in the file. It is held in memory whole.
--
-- A lookup is a search by halves in the table for the last block whose
-- first key is not above the key ('blockOf'), then one read of that block.
-- A key below the first key of the file needs no read at all.
--
-- A range starts with a read of the block of its first key ('blockFrom')
-- and goes on with reads of several blocks each ('blocksAt'): a short
-- range costs one read of a block, as a lookup does.
--
-- Two cases bend the limit of 4,096 bytes:
--
-- * A record that is larger than a block is a block alone. The record of
--   a busy address is megabytes long. Its block starts with it, so one
--   read of 4,096 bytes at the offset of the block still gives its start.
-- * Records with the same key are never in two blocks: a block starts
--   with a record whose key differs from the one before. Two transactions
--   can share the first 8 bytes of their id, and one read must give both.
--   So the first keys of the blocks are all different, and rise. When a
--   record would take its block past the limit and has the key of the
--   record before it, the block ends before the first record of that
--   key. So a block has more than 4,096 bytes only when all its records
--   have one key.
--
-- == The rejected designs
--
-- * The first key of each 4,096 bytes of the file, at fixed offsets.
--   The entry needs no offset, and 2 bytes say where the first record of
--   the page starts: 14 bytes for an address entry and not 18. But a
--   record crosses a page boundary more often than not, a page inside a
--   long record has no first key, and the tables of two parts of a file
--   cannot be joined without the offset of the second part modulo 4,096.
--   The first build writes the parts of a file on several cores
--   ('concatKeys'): with blocks that start at a record, the table of a
--   part depends on nothing but the part.
-- * Records padded to the limits of the pages. The read of a block is
--   then one page of the system exactly, but the padding must be told
--   from a record, and a long record wastes half a page before and after
--   it.
-- * Only the first 8 bytes of an address key in the table. This saves
--   4 bytes for each entry, and a key that shares its first 8 bytes with
--   the first key of a block must then be searched in two blocks.
--
-- == Byte order and size
--
-- An entry is the key, then the offset in 6 bytes, most significant byte
-- first: a file can have 256 TB. The stored table ('storedKeys') is the
-- entries one after the other, and it is also the table in memory, so
-- loading it is one read with no decoding. The size of the file is not in
-- it: the manifest has it.
--
-- For mainnet at height 978,169 this is 18 bytes for each 4 kB of the
-- address file, 0.21 GB for its 48.8 GB, and 14 bytes for each 4,092
-- bytes of the file of transaction ids, 0.06 GB for its 17.9 GB.
module Sediment.Run
  ( -- * The table of first keys
    FirstKeys,
    keySizeOf,
    blockSize,
    keysBlockCount,
    keysEnd,

    -- * Building a table
    Filling,
    noRecords,
    addRecord,
    firstKeys,
    fixedKeys,
    concatKeys,
    movedKeys,

    -- * A table from its entries
    Entries,
    noEntries,
    addEntry,
    entriesTable,

    -- * A table built part by part
    Seam (..),
    fileStart,
    seamEnd,
    partKeys,

    -- * A file from its records
    Stream (..),
    sortedStream,
    collect,

    -- * Writing a file
    RunWriter,
    openRunWriter,
    writeRecord,
    closeRunWriter,
    writeStream,

    -- * Records put into a part of a file
    mergeFixed,
    Edit (..),
    editPart,
    cutFixed,
    cutKeyed,

    -- * The stored table
    storedKeys,
    loadKeys,

    -- * Finding the block of a key
    Span (..),
    blockOf,
    blockNumber,
    blockFrom,
    blocksBelow,
    spanOf,
    blocksAt,
    bytesBelow,
    recordsBelow,

    -- * A file read in parts
    cutsOf,
    pieceKeys,
  )
where

import Control.Exception (onException)
import Control.Monad (unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString, word16BE, word32BE)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeIndex)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Sediment.Key (compareAt, firstRecordWhere, soughtKey)
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (WriteMode), hClose, hSetBuffering, openBinaryFile)

-- | The most bytes of a block, unless one key alone has more: 4,096, the
-- size of a page of the system and of a block of most drives, so that the
-- read of a block is one read of the drive.
blockSize :: Int
blockSize = 4096

-- | Bytes of the offset of an entry.
offsetSize :: Int
offsetSize = 6

-- | The first offset that an entry cannot hold: 2^48.
offsetLimit :: Int
offsetLimit = 1 `shiftL` (8 * offsetSize)

-- | The table of the first keys of a sorted file: see the head of the
-- module.
data FirstKeys = FirstKeys
  { -- | the size of a key of the file, in bytes
    keySize :: !Int,
    -- | one entry for each block, in the order of the file: the first key
    -- of the block, then its offset
    entries :: !ByteString,
    -- | the size of the file in bytes: where its last block ends
    end :: !Int
  }
  deriving (Eq, Show)

-- | The size of a key of the file of a table, in bytes.
keySizeOf :: FirstKeys -> Int
keySizeOf keys = keys.keySize

-- | How many blocks a file has.
keysBlockCount :: FirstKeys -> Int
keysBlockCount keys = BS.length keys.entries `quot` entrySize keys.keySize

-- | The size in bytes of the file of a table.
keysEnd :: FirstKeys -> Int
keysEnd keys = keys.end

-- | Bytes of an entry of a table with keys of this size.
entrySize :: Int -> Int
entrySize keySize = keySize + offsetSize

-- | The first key of a block of a table, from 0.
entryKey :: FirstKeys -> Int -> ByteString
entryKey keys block = BS.take keys.keySize (BS.drop (block * entrySize keys.keySize) keys.entries)

-- | The offset in the file of a block of a table, from 0. The table must
-- have the block: this is not checked.
entryOffset :: FirstKeys -> Int -> Int
entryOffset keys block = byte 0 `shiftL` 40 .|. byte 1 `shiftL` 32 .|. byte 2 `shiftL` 24 .|. byte 3 `shiftL` 16 .|. byte 4 `shiftL` 8 .|. byte 5
  where
    start = block * entrySize keys.keySize + keys.keySize
    byte at = fromIntegral (unsafeIndex keys.entries (start + at)) :: Int
    {-# INLINE byte #-}
{-# INLINE entryOffset #-}

-- | One entry: a key, then the offset of its block.
entry :: ByteString -> Int -> Builder
entry key offset = byteString key <> word16BE (fromIntegral (offset `shiftR` 32)) <> word32BE (fromIntegral offset)

-- | The records of a file so far, as far as its table needs them. A
-- table is built by adding the records one by one, in the order of the
-- file: 'noRecords', 'addRecord' for each, then 'firstKeys'.
data Filling = Filling
  { keySize :: !Int,
    -- | the bytes of the records so far: where the next one starts
    written :: !Int,
    -- | where the last block starts
    blockStart :: !Int,
    -- | where the first record with the key of the last record starts
    keyStart :: !Int,
    -- | The key of the last record, in memory of its own. Empty before
    -- the first record.
    lastKey :: !ByteString,
    -- | the entries of the blocks so far
    entries :: !Entries,
    -- | the first record that was refused, if one was
    refused :: !(Maybe String)
  }

-- | No record yet, of a file with keys of this size.
noRecords :: Int -> Filling
noRecords keySize =
  Filling
    { keySize,
      written = 0,
      blockStart = 0,
      keyStart = 0,
      lastKey = BS.empty,
      entries = noEntries,
      refused = Nothing
    }

-- | One more record, from its key and its size in bytes.
--
-- A record whose block would pass 'blockSize' with it starts a block
-- when its key is not the key before it. When it has the key before it,
-- the block starts at the first record of that key, unless this is where
-- the block starts already. A key that is empty or not of the size of
-- the file, a record without a byte, and a key below the one before it
-- are refused: 'firstKeys' then gives the first of these errors, and no
-- table.
addRecord :: ByteString -> Int -> Filling -> Filling
addRecord key size filling
  | Just _ <- filling.refused = filling
  | BS.null key || BS.length key /= filling.keySize = refuse ("a key of " <> show (BS.length key) <> " bytes in a file with keys of " <> show filling.keySize)
  | size < 1 = refuse ("the record at offset " <> show filling.written <> " has no byte")
  | first = newKey (startBlock filling.written)
  | otherwise = case compare key filling.lastKey of
      LT -> refuse ("the record at offset " <> show filling.written <> " has a key below the key before it")
      EQ
        | passes && filling.keyStart > filling.blockStart -> (startBlock filling.keyStart) {written = end}
        | otherwise -> filling {written = end}
      GT
        | passes -> newKey (startBlock filling.written)
        | otherwise -> newKey filling
  where
    first = BS.null filling.lastKey
    end = filling.written + size
    passes = end - filling.blockStart > blockSize
    refuse why = filling {refused = Just why}
    -- The record is the first of its key
    newKey :: Filling -> Filling
    newKey f = f {written = end, keyStart = filling.written, lastKey = BS.copy key}
    -- A block starts at this offset, with a record of this key
    startBlock :: Int -> Filling
    startBlock at = filling {blockStart = at, entries = addEntry key at filling.entries}

-- | The entries of a table that is being built.
data Entries = Entries
  { -- | The entries so far, 1,024 in each string, last first. A list of
    -- the entries one by one would take 100 bytes for each of the 12
    -- million blocks of the address file.
    packs :: ![ByteString],
    -- | the entries since the last pack, and their count
    loose :: !Builder,
    looseCount :: !Int
  }

-- | No entry yet.
noEntries :: Entries
noEntries = Entries {packs = [], loose = mempty, looseCount = 0}

-- | One more entry: the first key of the next block of the file, and the
-- offset of the block. The key is copied: the builder would hold the
-- bytes that it is cut from, a whole part of a file.
--
-- A pack is made at once when there are enough entries: until then they
-- hold the copies of their keys, and each small copy keeps a whole 4 KiB
-- block of pinned memory, which is about a byte for each byte of the file.
addEntry :: ByteString -> Int -> Entries -> Entries
addEntry key offset entries
  | entries.looseCount + 1 < packed = entries {loose, looseCount = entries.looseCount + 1}
  | otherwise = let !done = run loose in Entries {packs = done : entries.packs, loose = mempty, looseCount = 0}
  where
    !own = BS.copy key
    loose = entries.loose <> entry own offset

-- | The table of these entries, for keys of a size and a file of so many
-- bytes. That the keys and the offsets rise is not checked.
entriesTable :: Int -> Entries -> Int -> Either String FirstKeys
entriesTable keySize entries end = do
  checkEnd end
  pure FirstKeys {keySize, entries = BS.concat (reverse (run entries.loose : entries.packs)), end}

-- | How many entries a pack has.
packed :: Int
packed = 1024

-- | The bytes of a builder, in one string.
run :: Builder -> ByteString
run = BL.toStrict . toLazyByteString

-- | The table of the records that were added, or why there is none: a
-- record that 'addRecord' refused, or a file of 256 TB or more.
firstKeys :: Filling -> Either String FirstKeys
firstKeys filling = case filling.refused of
  Just why -> Left why
  Nothing -> entriesTable filling.keySize filling.entries filling.written

-- | Refuses the size of a file whose offsets do not fit in an entry.
checkEnd :: Int -> Either String ()
checkEnd end = when (end >= offsetLimit) (Left ("a sorted file of " <> show end <> " bytes is too large for its table"))

-- | The table of records of one fixed size that are in one string, each
-- with its key at its start. The answer is the one of 'addRecord' for
-- each record, and it costs one look for each block and not one for each
-- record: the first build has 1.5 billion transaction ids.
--
-- The records must be sorted by their key: this is not checked. Bytes
-- after the last whole record are not a record.
fixedKeys ::
  -- | the size of a key
  Int ->
  -- | the size of a record
  Int ->
  ByteString ->
  Either String FirstKeys
fixedKeys keySize recordSize records = do
  unless (keySize > 0 && keySize <= recordSize) (Left "the key of a record is not inside the record")
  checkEnd end
  pure FirstKeys {keySize, entries = run (foldMap startOf (takeWhile (< count) (iterate next 0))), end}
  where
    count = BS.length records `div` recordSize
    end = count * recordSize
    keyAt record = BS.take keySize (BS.drop (record * recordSize) records)
    startOf record = entry (keyAt record) (record * recordSize)
    -- How many records fit in a block
    fit = max 1 (blockSize `div` recordSize)
    sameAsBefore r = keyAt r == keyAt (r - 1)
    -- The first record of the block after the block that starts here: the
    -- one past a full block, or the first record of its key. When the
    -- whole block has that key, the first record of the next key.
    next record
      | past >= count = count
      | firstOfKey > record = firstOfKey
      | otherwise = until (\r -> r >= count || not (sameAsBefore r)) (+ 1) past
      where
        past = record + fit
        firstOfKey = until (\r -> r == record || not (sameAsBefore r)) (subtract 1) past

-- | The table of a file that is these parts one after the other, from
-- the table of each part. The first build writes the parts of a file on
-- several cores, and each part gives its table without the others.
--
-- Every key of a part must be above every key of the part before it.
-- What the tables show of this is checked: a part whose first key is not
-- above the first key of the last block before it is refused.
concatKeys ::
  -- | the size of a key
  Int ->
  [FirstKeys] ->
  Either String FirstKeys
concatKeys keySize parts = do
  unless (all (\part -> part.keySize == keySize) parts) (Left "the parts of a sorted file have keys of several sizes")
  unless (and (zipWith (<) (map snd limits) (map fst (drop 1 limits)))) $
    Left "the parts of a sorted file are not in the order of their keys"
  entries <- BS.concat <$> sequence (zipWith movedKeys starts parts)
  pure FirstKeys {keySize, entries, end = last starts}
  where
    starts = scanl (+) 0 [part.end | part <- parts]
    -- The first keys of the first and of the last block of each part
    -- that has a block
    limits = [(entryKey part 0, entryKey part (keysBlockCount part - 1)) | part <- parts, keysBlockCount part > 0]

-- | The entries of a part that starts at this offset of its file: its piece
-- of the stored table of the file ('storedKeys'). Refused: a part that ends
-- at 256 TB or later.
movedKeys :: Int -> FirstKeys -> Either String ByteString
movedKeys start part = moved <$ checkEnd (start + part.end)
  where
    moved
      | start == 0 = part.entries
      | otherwise = run (foldMap movedEntry [0 .. keysBlockCount part - 1])
    movedEntry block = entry (entryKey part block) (start + entryOffset part block)

-- | Where the table of a file stands between two parts of its records:
-- how many bytes the records before take, and where the last block
-- starts.
--
-- The first build makes the address file in parts, on several cores, and
-- the count of the parts depends on the memory of the machine.
-- 'concatKeys' starts a block at each part, so its table would depend on
-- the machine too. A seam carries the block that is open from one part
-- to the next: the table is then the one of 'addRecord' for every record
-- of the file, however the file is cut. The price is that the parts are
-- walked one after the other, record by record.
data Seam = Seam
  { -- | the bytes of the records so far
    recordsEnd :: !Int,
    -- | where the last block starts
    lastBlock :: !Int
  }
  deriving (Eq, Show)

-- | The seam before the first record of a file.
fileStart :: Seam
fileStart = Seam {recordsEnd = 0, lastBlock = 0}

-- | The bytes of the records before a seam: where the next part starts
-- in the file.
seamEnd :: Seam -> Int
seamEnd seam = seam.recordsEnd

-- | The entries of the blocks that start in the next part of a file,
-- and the seam after it. The entries of all the parts, one after the
-- other, are the stored table of the file ('storedKeys').
--
-- The part is whole records, each with its key at its start. The
-- function gives the size of the record that starts at an offset of the
-- part: it is called once for each record, so it must make no value.
--
-- Every key of the file must be above the key before it: this is not
-- checked, and the one who makes the records knows it. With such keys
-- the answer is the one of 'addRecord' for each record.
--
-- Refused: a record of no byte, or shorter than its key, or one that
-- passes the end of the part, and a file of 256 TB or more.
partKeys ::
  -- | the size of a key
  Int ->
  -- | the size of the record at an offset of the part
  (ByteString -> Int -> Int) ->
  Seam ->
  ByteString ->
  Either String (ByteString, Seam)
partKeys keySize sizeAt seam part = checkEnd (seam.recordsEnd + BS.length part) >> go 0 seam.lastBlock mempty
  where
    go :: Int -> Int -> Builder -> Either String (ByteString, Seam)
    go !at !blockStart entries
      | at >= BS.length part = Right (run entries, Seam {recordsEnd = seam.recordsEnd + at, lastBlock = blockStart})
      | size < max 1 keySize || at + size > BS.length part = Left ("the record at offset " <> show offset <> " of a sorted file is not whole")
      -- The first record of the file, or a record that would take its
      -- block past the limit
      | offset == 0 || offset + size - blockStart > blockSize = go (at + size) offset (entries <> entry (BS.take keySize (BS.drop at part)) offset)
      | otherwise = go (at + size) blockStart entries
      where
        size = sizeAt part at
        offset = seam.recordsEnd + at
{-# INLINE partKeys #-}

-- | A sorted file as it is written: its records in their order, then its
-- table. Whoever writes the file takes the records one by one, and holds
-- none of them: a pair of all the bytes and of the table would keep every
-- record in memory until the table is read.
data Stream
  = -- | the bytes of the next record of the file
    Record !ByteString Stream
  | -- | The end of the file, with its table, or with the reason why the
    -- records do not make a sorted file ('firstKeys').
    End !(Either String FirstKeys)

-- | The file of these records, which start with their key and are sorted
-- by it.
sortedStream ::
  -- | the size of a key
  Int ->
  [ByteString] ->
  Stream
sortedStream keySize = go (noRecords keySize)
  where
    go !filling [] = End (firstKeys filling)
    go !filling (record : rest) = Record record (go (addRecord (BS.take keySize record) (BS.length record) filling) rest)

-- | Two runs of records of one size, each sorted by all its bytes, as one
-- sorted run: a part of the file of ids of the join of base and recent,
-- or of the recent file of ids that a fold writes again.
-- A record of the second run comes after an equal record of the first.
-- Bytes after the last whole record of a run are not a record.
--
-- The second run is the small one: the records of the first are copied
-- in runs, between the places of the records of the second, which a
-- search by halves finds. A merge record by record would make a value
-- for each of the 1.5 billion ids of mainnet.
mergeFixed ::
  -- | the size of a record
  Int ->
  ByteString ->
  ByteString ->
  ByteString
mergeFixed size first second = BS.concat (go 0 0)
  where
    count bytes = BS.length bytes `div` max 1 size
    firsts = count first
    recordOf bytes rank = BS.take size (BS.drop (rank * size) bytes)
    -- The pieces from this record of each run on
    go :: Int -> Int -> [ByteString]
    go !from !rank
      | rank >= count second = [BS.drop (from * size) (BS.take (firsts * size) first)]
      | otherwise =
          let record = recordOf second rank
              to = after record from firsts
           in BS.take ((to - from) * size) (BS.drop (from * size) first) : record : go to (rank + 1)
    -- The first record of the first run, from low to before high, that
    -- is above a record, or high when none is
    after record low high
      | low >= high = low
      | recordOf first middle <= record = after record (middle + 1) high
      | otherwise = after record low middle
      where
        middle = (low + high) `div` 2

-- | A record put into a part of a sorted file at its key, by 'editPart':
-- the record that it makes from the record of its key in the part, or
-- from none when the part has no record of that key, or the reason why
-- it cannot.
data Edit = Edit
  { key :: !ByteString,
    make :: Maybe ByteString -> Either String ByteString
  }

-- | A part of a sorted file with records put in at their keys: the bytes
-- of the new part. The record of a key that the part holds is replaced by
-- the record that the edit makes from it, and the record of another key
-- goes where its key falls.
--
-- The records between the places of two keys are copied as one run, and
-- none is decoded. The walk to the place of a key starts where the
-- function says, or after the record of the key before. The join of base
-- and recent puts the recent records into the base, a few in each block
-- of 4 kB: it starts at the block of the key, from the table of first
-- keys. A fold puts the changes of its blocks into the recent address
-- file, and walks from one change to the next.
--
-- The edits are values of the heap, a few for each record put in: 6.5 GB
-- of the 284 GB that a join of mainnet allocates, where a loop of the
-- join's own made none, in the same time. Edits that come from a step
-- function in place of a list saved 0.6 GB of these. Inlined, as
-- 'bytesBelow' is, so that the size of a record is the code of the caller
-- and not a call through a closure: the walk of a fold of 144 blocks
-- through the recent address file of 1 GB of mainnet allocated 3.2 GB
-- without it, and 1.5 GB with it.
--
-- Refused, with the reason: an edit whose key is not above the key of
-- the edit before it, a failure among the edits or of the records that
-- they make, and a record of the part that is not whole where it is
-- walked.
editPart ::
  -- | the size of a key
  Int ->
  -- | the size of the record at an offset of the part
  (ByteString -> Int -> Int) ->
  -- | for a key, an offset of the part at a record and not past the
  -- record of the key, or the place where it would be
  (ByteString -> Int) ->
  -- | the records of the part
  ByteString ->
  -- | the edits, in the order of their keys
  [Either String Edit] ->
  Either String ByteString
editPart keySize sizeAt near records = fmap (BS.concat . reverse) . go 0 BS.empty []
  where
    -- The records of the part from the offset from on are not in the
    -- pieces yet
    go :: Int -> ByteString -> [ByteString] -> [Either String Edit] -> Either String [ByteString]
    go !from before pieces = \case
      [] -> Right (BS.drop from records : pieces)
      Left why : _ -> Left why
      Right edit : rest
        | edit.key <= before -> Left "a record put into a part of a sorted file has a key that is not above the key before it"
        | otherwise -> do
            let start = max from (min (BS.length records) (near edit.key))
            place <- (start +) <$> bytesBelow keySize sizeAt edit.key (BS.drop start records)
            let copied = BS.take (place - from) (BS.drop from records)
                -- The walk goes on from an offset, with the record made
                next after made = go after edit.key (made : copied : pieces) rest
            -- One test, made at once: kept as values for two uses, the
            -- test and the size made the edits of a join allocate 18 %
            -- more
            if place < BS.length records && BS.take keySize (BS.drop place records) == edit.key
              then do
                let size = sizeAt records place
                next (place + size) =<< edit.make (Just (BS.take size (BS.drop place records)))
              else next place =<< edit.make Nothing
{-# INLINE editPart #-}

-- | A run of records of one size, sorted by their keys, cut before the
-- first record whose key is not below each of these keys, which rise:
-- one piece more than the keys. A fold cuts its new transaction ids at
-- the first keys of the parts of the recent file before it. Bytes after
-- the last whole record are not a record.
cutFixed ::
  -- | the size of a key
  Int ->
  -- | the size of a record
  Int ->
  [ByteString] ->
  ByteString ->
  [ByteString]
cutFixed keySize size keys records = go 0 keys
  where
    count = BS.length records `div` max 1 size
    piece from to = BS.take ((to - from) * size) (BS.drop (from * size) records)
    go from = \case
      [] -> [piece from count]
      key : rest -> let to = firstFrom key from count in piece from to : go to rest
    -- The first rank from low to before high whose key is not below a
    -- key, or high when none is
    firstFrom key low high
      | low >= high = low
      | BS.take keySize (BS.drop (middle * size) records) < key = firstFrom key (middle + 1) high
      | otherwise = firstFrom key low middle
      where
        middle = (low + high) `div` 2

-- | Values in the order of their keys, cut before the first value whose
-- key is not below each of these keys, which rise: one list more than
-- the keys. A fold cuts the changes of its addresses at the first keys of
-- the parts of the recent file before it.
cutKeyed :: (a -> ByteString) -> [ByteString] -> [a] -> [[a]]
cutKeyed keyOf keys values = case keys of
  [] -> [values]
  key : rest -> let (below, after) = span ((< key) . keyOf) values in below : cutKeyed keyOf rest after

-- | The bytes of a whole file and its table, in memory: for a part of a
-- file that the first build holds anyway, and for tests.
collect :: Stream -> Either String (ByteString, FirstKeys)
collect = go []
  where
    go records (Record record rest) = go (record : records) rest
    go records (End keys) = (,) (BS.concat (reverse records)) <$> keys

-- | The bytes of a table, as its file holds them: the entries, one after
-- the other.
storedKeys :: FirstKeys -> ByteString
storedKeys keys = keys.entries

-- | The table from the bytes of its file. The size of the sorted file
-- comes from the manifest.
--
-- A table that cannot be the one of the file is refused: bytes that are
-- not whole entries, a first block that is not at offset 0, and keys or
-- offsets that do not rise up to the end of the file.
loadKeys ::
  -- | the size of a key
  Int ->
  -- | the size of the sorted file, in bytes
  Int ->
  ByteString ->
  Either String FirstKeys
loadKeys keySize end entries = do
  unless (BS.length entries `mod` entrySize keySize == 0) (Left "a table of first keys does not end with an entry")
  checkEnd end
  let keys = FirstKeys {keySize, entries, end}
      count = keysBlockCount keys
      -- Where each block starts, and the end of the file after the last
      offsetAt block
        | block == count = end
        | otherwise = entryOffset keys block
      -- Each check walks the blocks by their number and keeps no list:
      -- a list of the 12 million blocks of mainnet, shared by two checks,
      -- held 0.5 GB while the index opened
      rising value = all (\block -> value block < value (block + 1))
  unless (count == 0 || entryOffset keys 0 == 0) (Left "the first block of a table of first keys is not at the start of the file")
  unless ((count == 0) == (end == 0)) (Left "a table of first keys and its file are not both empty")
  unless (rising offsetAt [0 .. count - 1]) (Left "the offsets of a table of first keys do not rise to the end of the file")
  unless (rising (entryKey keys) [0 .. count - 2]) (Left "the keys of a table of first keys do not rise")
  pure keys

-- | A range of the bytes of a file.
data Span = Span
  { offset :: !Int,
    size :: !Int
  }
  deriving (Eq, Show)

-- | The block that holds the records of a key, if the file has any: the
-- last block whose first key is not above the key. 'Nothing' when the key
-- is below the first key of the file, or the file is empty: the file then
-- has no record of the key, and nothing is read.
--
-- A block has 'blockSize' bytes at most, unless its first key alone has
-- more: see the head of the module.
blockOf :: FirstKeys -> ByteString -> Maybe Span
blockOf keys key = case blockNumber keys key of
  Nothing -> Nothing
  Just block -> Just $! spanOf keys block (block + 1)

-- | The number, from 0, of the block that 'blockOf' gives.
blockNumber :: FirstKeys -> ByteString -> Maybe Int
blockNumber keys key
  | block < 0 = Nothing
  | otherwise = Just block
  where
    block = lastNotAbove keys key
{-# INLINE blockNumber #-}

-- | The number of the block where the records from a key up start: the
-- block of the key ('blockOf'), or the first one for a key below the
-- first key of the file. The last keys of a block are not in the table:
-- when all of its records are below the key, the next block starts with
-- the first record that is not.
blockFrom :: FirstKeys -> ByteString -> Int
blockFrom keys key = max 0 (lastNotAbove keys key)

-- | How many blocks have a first key below a key: no block from this
-- number on has a record below the key.
blocksBelow :: FirstKeys -> ByteString -> Int
blocksBelow keys key =
  firstRecordWhere (/= LT) keys.keySize keys.entries (* entrySize keys.keySize) (soughtKey key) 0 (keysBlockCount keys)

-- | So many blocks one after the other, from the one of a number, for a
-- read of them all at once, with the number of the block after them:
-- fewer at the end of the file, and 'Nothing' past it. All together they
-- have at most 'blockSize' bytes for each block asked for: where records
-- larger than a block make them more, only the first half of them is
-- given, or the half of that, down to one block, whatever its size.
blocksAt :: FirstKeys -> Int -> Int -> Maybe (Span, Int)
blocksAt keys block many
  | block >= count = Nothing
  | otherwise = Just (fitting (max 1 (min many (count - block))))
  where
    count = keysBlockCount keys
    fitting some
      | some > 1 && whole.size > many * blockSize = fitting (some `div` 2)
      | otherwise = (whole, block + some)
      where
        whole = spanOf keys block (block + some)

-- | The number of the last block whose first key is not above a key, or
-- -1 when there is none.
lastNotAbove :: FirstKeys -> ByteString -> Int
lastNotAbove keys key =
  firstRecordWhere (== GT) keys.keySize keys.entries (* entrySize keys.keySize) (soughtKey key) 0 (keysBlockCount keys) - 1

-- | Where the blocks from one number to before another are in the file.
-- The file must have them: this is not checked.
spanOf :: FirstKeys -> Int -> Int -> Span
spanOf keys from to = Span {offset, size = next - offset}
  where
    offset = entryOffset keys from
    next = if to < keysBlockCount keys then entryOffset keys to else keys.end

-- | The bytes at the start of whole records, such as a block that
-- 'blockOf' gives, whose keys are below a key: where the records of the
-- key start, or would start. With the block of the key, the offset of
-- the block plus these bytes is that place in the file.
--
-- The function gives the size of the record that starts at an offset of
-- the bytes, as for 'partKeys', and is inlined with it, so that a size
-- is a number of the machine and not a value of the heap: the walks of a
-- join of base and recent on mainnet allocated 44 GB without it, and
-- 12 GB with it.
-- Refused: a record of no byte, or shorter than its key, or one that
-- passes the end of the bytes.
bytesBelow ::
  -- | the size of a key
  Int ->
  -- | the size of the record at an offset of the bytes
  (ByteString -> Int -> Int) ->
  -- | the key
  ByteString ->
  ByteString ->
  Either String Int
bytesBelow keySize sizeAt key records = go 0
  where
    sought = soughtKey key
    go !at
      | at >= BS.length records = Right at
      | size < max 1 keySize || at + size > BS.length records = Left ("the record at offset " <> show at <> " of a block of a sorted file is not whole")
      | compareAt keySize records at sought /= LT = Right at
      | otherwise = go (at + size)
      where
        size = sizeAt records at
{-# INLINE bytesBelow #-}

-- | How many records have a key below a key, in sorted records of one
-- size, such as a block that 'blockOf' gives of a file of fixed records:
-- the rank where the records of the key start, or would start. Bytes
-- after the last whole record are not a record.
--
-- A search by halves: it looks at the keys of about 9 of the 341 records
-- of 12 bytes of a block.
recordsBelow ::
  -- | the size of a record
  Int ->
  -- | the key
  ByteString ->
  ByteString ->
  Int
recordsBelow recordSize key records =
  firstRecordWhere (/= LT) (BS.length key) records (* recordSize) (soughtKey key) 0 (BS.length records `quot` recordSize)

-- | Where a file is cut into parts of so many bytes at least, the last
-- one shorter: the offset and the first key of the block that starts
-- each part after the first, in the order of the file. A part starts at
-- a block, so the records of a key are in one part, and the first key
-- of the part after it bounds the keys of a part.
cutsOf :: FirstKeys -> Int -> [(Int, ByteString)]
cutsOf keys size = go 0 1
  where
    count = keysBlockCount keys
    go from block
      | block >= count = []
      | entryOffset keys block - from >= max 1 size = (entryOffset keys block, entryKey keys block) : go (entryOffset keys block) (block + 1)
      | otherwise = go from (block + 1)

-- | The first key of each piece of a file but the first, where the file is
-- cut into pieces of whole blocks to be read one at a time. A piece ends
-- when it has so many bytes, or as many blocks as hold so many bytes when
-- they are full: the blocks of a compressed file have more bytes once
-- read ("Sediment.Blocks") than the file has for them.
pieceKeys :: FirstKeys -> Int -> [ByteString]
pieceKeys keys size = go 0 1
  where
    most = max 1 (size `div` blockSize)
    go from block
      | block >= keysBlockCount keys = []
      | block - from >= most || entryOffset keys block - entryOffset keys from >= size =
          entryKey keys block : go block (block + 1)
      | otherwise = go from (block + 1)

-- | A sorted file that is being written, record by record, with its
-- table built as the records come: for records that come from elsewhere
-- one by one, such as those that the first build of a folder is given
-- ("Sediment.Build"). It holds no record, only the table.
data RunWriter = RunWriter
  { handle :: !Handle,
    filling :: !(IORef Filling)
  }

-- | A new sorted file at a path, for keys of a size: empty, made if it
-- is not there, cut to nothing if it is.
openRunWriter :: FilePath -> Int -> IO RunWriter
openRunWriter path keySize = do
  handle <- openBinaryFile path WriteMode
  hSetBuffering handle (BlockBuffering (Just (256 * blockSize)))
  filling <- newIORef (noRecords keySize)
  pure RunWriter {handle, filling}

-- | Writes the next record of the file, which starts with its key. A
-- record that 'addRecord' refuses is not written, nor any after it:
-- 'closeRunWriter' gives the reason.
writeRecord :: RunWriter -> ByteString -> IO ()
writeRecord writer record = do
  filling <- readIORef writer.filling
  case filling.refused of
    Just _ -> pure ()
    Nothing -> do
      let added = addRecord (BS.take filling.keySize record) (BS.length record) filling
      writeIORef writer.filling added
      case added.refused of
        Just _ -> pure ()
        Nothing -> BS.hPut writer.handle record

-- | Closes the file, and gives its table, or why the records written do
-- not make a sorted file ('firstKeys'). The file is not synced.
closeRunWriter :: RunWriter -> IO (Either String FirstKeys)
closeRunWriter writer = do
  hClose writer.handle
  firstKeys <$> readIORef writer.filling

-- | Writes a stream to a file at a path, and gives its table, or why
-- the records do not make a sorted file. The file is not synced.
writeStream :: FilePath -> Int -> Stream -> IO (Either String FirstKeys)
writeStream path keySize stream = do
  writer <- openRunWriter path keySize
  let go (Record record rest) = writeRecord writer record >> go rest
      go (End _) = pure ()
  go stream `onException` hClose writer.handle
  closeRunWriter writer
