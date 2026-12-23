{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Slots
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A file of slots: records of one size, each empty when it is added and
-- filled once, later, in place. In haskoin-indexer and haskoin-store, the
-- spender of each output is such a slot: an output is added with no
-- spender, and the block that spends it fills its slot.
--
-- == The problem
--
-- A fill writes in the middle of a file that readers read, and a fold
-- that stops after some fills and before its manifest leaves them there,
-- for blocks that the manifest does not hold.
--
-- == Stamps and bounds
--
-- A slot record starts with a /stamp/: a number of @stampSize@ bytes,
-- most significant first, that the caller chooses so that it grows with
-- age. For the spenders it is the number of the spending transaction. All
-- bytes @ff@ is the empty stamp ('emptyStamp'): an empty slot is all
-- @ff@ ('emptyRecord'). The manifest holds a /bound/ for each file of
-- slots, and a view takes a slot as filled only if its stamp is below the
-- bound of that view ('visibleSlot', 'readSlots'). A fold fills slots
-- only with stamps at or above the bound of the manifest before it, and
-- commits a bound above them ('fillSteps' checks both). So a fill
-- that a fold has written but not committed reads as empty to every view
-- of the manifest before it, and the recent layer gives the true value.
--
-- == The fold and the crash
--
-- A fold grows each file by the slots of its new records ('growSlots'),
-- past the count of the manifest. Then it writes its undo list, a t'UndoList':
-- the generation that it will commit and the numbers of the slots that it
-- fills; then the fills; then it has the system write them to the drive
-- ('fillSteps', 'fillForFold'). The rename of the manifest commits.
--
-- At the next start after a crash, each file of slots is taken back to
-- its manifest ('takeBack'): cut to its count, and each slot that the
-- undo list names and whose stamp is at or above the bound of the
-- manifest set back to empty. A fill whose manifest was committed has a
-- stamp below the new bound, and stays. Then the caller deletes the
-- undo list. Why take the fills back, when the next fold would write
-- them again: after a restart the chain above the settled step may
-- differ, the next fold may hold other blocks, and a fill that it does
-- not write again would become a false spender once the bound passes its
-- stamp.
--
-- == A torn fill reads as empty
--
-- A crash in the middle of the write of a record can leave any mix of its
-- old and its new bytes. The old bytes of a filled slot are all @ff@, the
-- largest byte. Say the new stamp is @s@, of @k@ bytes @s_0 … s_(k-1)@,
-- the most significant first, and the torn stamp is @t@, of bytes @t_i@
-- each either @ff@ or @s_i@. Then
-- @t_i >= s_i@ for each @i@, so
--
-- > t = Σ t_i · 256^(k-1-i)  >=  Σ s_i · 256^(k-1-i) = s  >=  bound
--
-- where the last step holds because the fold fills only stamps at or
-- above the bound of the manifest before it. So a torn fill is never
-- visible to a view of that manifest, and 'takeBack' sets it back to
-- empty. The bytes of the record past its stamp may be torn too: they are
-- never read for a slot whose stamp hides it, and 'takeBack' writes the
-- whole record. The tests of the package tear fills at random.
--
-- == In haskoin-indexer
--
-- The indexer fills its spenders with 'writeInPlace' and keeps an undo
-- list of its own ('encodeUndoList'), from before the stamps.
module Sediment.Slots
  ( -- * The shape of a slot and its stamp
    SlotShape (recordSize, stampSize),
    slotShape,
    emptyStamp,
    emptyRecord,
    stampOf,
    encodeStamp,
    visibleSlot,

    -- * Reading slots for a view
    readSlots,

    -- * Growing a file of slots
    growSlots,

    -- * Filling slots for a fold
    TableFills (..),
    UndoList (..),
    encodeUndo,
    decodeUndo,
    readUndo,
    FillStep (..),
    fillSteps,
    runFillStep,
    fillForFold,

    -- * After a crash
    takeBack,

    -- * Filling in place, as in haskoin-indexer
    writeInPlace,
    encodeUndoList,
    decodeUndoList,
  )
where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (forConcurrently_)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, replicateM, unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString, word16BE, word32BE, word64BE)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Bytewise (getBE, getBytes, isEmpty, remaining, runGet)
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Maybe (isNothing)
import Data.Word (Word16, Word32, Word64)
import Foreign.Ptr (castPtr)
import Sediment.Array (recordsAt)
import Sediment.Drive (readAhead, syncFile, withFd, writeAt, writeDurably)
import Sediment.File (File, positionedFile)
import System.Directory (doesFileExist)
import System.Posix.Files (fileSize, getFdStatus, setFdSize)
import System.Posix.IO (OpenFileFlags (creat), OpenMode (ReadOnly, ReadWrite, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)

-- | The size of a slot record and of the stamp at its start. Made by
-- 'slotShape', which checks them.
data SlotShape = SlotShape
  { -- | the size of a record, in bytes, its stamp included
    recordSize :: !Int,
    -- | the size of the stamp at the start of a record: 1 to 8 bytes
    stampSize :: !Int
  }
  deriving (Eq, Show)

-- | The shape of a slot from the size of its record and of its stamp, or
-- why they cannot be: a stamp of 1 to 8 bytes, in a record at least as
-- large.
slotShape :: Int -> Int -> Either String SlotShape
slotShape size stamp
  | stamp < 1 || stamp > 8 = Left ("a stamp of " <> show stamp <> " bytes: it has 1 to 8")
  | size < stamp = Left ("a record of " <> show size <> " bytes, smaller than its stamp of " <> show stamp)
  | otherwise = Right (SlotShape size stamp)

-- | The stamp of an empty slot: all its bytes @ff@, the largest number
-- that they hold. No fill has it, so the largest stamp of a fill is one
-- less: 2^32 - 2 for a stamp of 4 bytes.
emptyStamp :: SlotShape -> Word64
emptyStamp shape
  | shape.stampSize >= 8 = maxBound
  | otherwise = (1 `shiftL` (8 * shape.stampSize)) - 1

-- | The record of an empty slot: all its bytes @ff@.
emptyRecord :: SlotShape -> ByteString
emptyRecord shape = BS.replicate shape.recordSize 0xff

-- | The stamp at the start of a record: its first @stampSize@ bytes,
-- most significant first.
stampOf :: SlotShape -> ByteString -> Word64
stampOf shape record = BS.foldl' (\stamp byte -> stamp `shiftL` 8 .|. fromIntegral byte) 0 (BS.take shape.stampSize record)

-- | The bytes of a stamp, for the start of a record, or why it cannot be
-- one: the empty stamp and larger numbers are not.
encodeStamp :: SlotShape -> Word64 -> Either String ByteString
encodeStamp shape stamp
  | stamp >= emptyStamp shape = Left ("the stamp " <> show stamp <> " does not fit below the empty stamp of " <> show shape.stampSize <> " bytes")
  | otherwise = Right (BS.pack [fromIntegral (stamp `shiftR` (8 * (shape.stampSize - 1 - i))) | i <- [0 .. shape.stampSize - 1]])

-- | A record as a view of a bound sees it: 'Nothing' when it is empty for
-- that view, which is when its stamp is the empty stamp or is at or above
-- the bound; the record otherwise.
visibleSlot :: SlotShape -> Word64 -> ByteString -> Maybe ByteString
visibleSlot shape bound record
  | stamp == emptyStamp shape || stamp >= bound = Nothing
  | otherwise = Just record
  where
    stamp = stampOf shape record

-- | A count of slots from the slot of a number, as a view of a bound sees
-- them ('visibleSlot'), by one read of the file: through @pread@ from
-- the page cache first, for a file opened with 'Sediment.File.openPart'
-- or 'positionedFile'. Fewer at the end of the file: one for each whole
-- record that the file holds. The caller reads no slot past the count of
-- its view: such a slot reads as empty, or as a fill of a fold that has
-- not committed, which its stamp hides.
readSlots :: (Monad m) => File m -> SlotShape -> Word64 -> Word64 -> Int -> m [Maybe ByteString]
readSlots file shape bound first count = do
  bytes <- recordsAt file shape.recordSize (fromIntegral first) count
  pure (map (visibleSlot shape bound) (records bytes))
  where
    records bytes
      | BS.length bytes < shape.recordSize = []
      | otherwise = let (record, rest) = BS.splitAt shape.recordSize bytes in record : records rest

-- | Adds empty slots to a file of slots, all @ff@, from the slot of a
-- number: the count of the manifest, so that they are past the slots
-- that any view reads. Makes the file if there is none, writes over what
-- a fold that did not commit left there, and has the system write the
-- file to the drive. Refuses a file that holds fewer records than the
-- count: the write would leave a hole of zeros, which reads as slots
-- filled with the stamp 0.
growSlots :: FilePath -> SlotShape -> Word64 -> Word64 -> IO (Either String ())
growSlots path shape count added =
  bracket (openFd path WriteOnly defaultFileFlags {creat = Just 0o644}) closeFd $ \descriptor -> do
    bytes <- fromIntegral . fileSize <$> getFdStatus descriptor
    if bytes < fromIntegral count * shape.recordSize
      then pure (Left (path <> ": " <> show bytes <> " bytes, fewer than its " <> show count <> " slots of " <> show shape.recordSize <> " bytes"))
      else do
        let go at left = when (left > 0) $ do
              let now = min left piece
                  empty = BS.replicate (now * shape.recordSize) 0xff
              unsafeUseAsCStringLen empty $ \(pointer, size) -> writeAt path descriptor (at * shape.recordSize) (castPtr pointer) size
              go (at + now) (left - now)
        go (fromIntegral count) (fromIntegral added)
        fileSynchronise descriptor
        pure (Right ())
  where
    -- 64 kB of records or so in each write
    piece = max 1 (65536 `div` shape.recordSize)

-- | The fills of a fold in one file of slots.
data TableFills = TableFills
  { -- | the name of the table, as the undo list names it
    name :: !ByteString,
    -- | the file of its slots
    path :: !FilePath,
    shape :: !SlotShape,
    -- | the bound of the manifest before the fold: the stamp of each
    -- fill is at or above it
    bound :: !Word64,
    -- | the bound that the fold commits: the stamp of each fill is below
    -- it
    boundAfter :: !Word64,
    -- | each slot that the fold fills, by number, with its record
    fills :: ![(Word64, ByteString)]
  }
  deriving (Eq, Show)

-- | What a fold notes before it fills slots in place, so that a crash
-- before its manifest can be taken back ('takeBack').
data UndoList = UndoList
  { -- | the generation that the fold commits, for a person who looks at
    -- a folder after a crash. 'takeBack' does not ask it: the stamp of
    -- each fill tells whether its fold committed.
    generation :: !Word64,
    -- | for each table that the fold fills, its name and the numbers of
    -- the slots, in order
    filled :: ![(ByteString, [Word64])]
  }
  deriving (Eq, Show)

-- | The first line of an undo list: its format and version.
undoLine :: ByteString
undoLine = "sediment-undo 1\n"

-- | The bytes of an undo list: its first line; the generation in 8
-- bytes; the count of tables in 4; then for each table, the size of its
-- name in 2 bytes, its name, the count of its slots in 8 and each slot
-- in 8. Every number is most significant first.
encodeUndo :: UndoList -> ByteString
encodeUndo undo =
  BL.toStrict . toLazyByteString $
    byteString undoLine
      <> word64BE undo.generation
      <> word32BE (fromIntegral (length undo.filled))
      <> foldMap table undo.filled
  where
    table :: (ByteString, [Word64]) -> Builder
    table (name, slots) =
      word16BE (fromIntegral (BS.length name))
        <> byteString name
        <> word64BE (fromIntegral (length slots))
        <> foldMap word64BE slots

-- | An undo list from its bytes, or why they are not one: another first
-- line, bytes cut short, or bytes left over.
decodeUndo :: ByteString -> Either String UndoList
decodeUndo bytes
  | not (undoLine `BS.isPrefixOf` bytes) = Left "the file is not an undo list of sediment, version 1"
  | otherwise = runGet list (BS.drop (BS.length undoLine) bytes)
  where
    list = do
      generation <- getBE @Word64
      tables <- getBE @Word32
      filled <- replicateM (fromIntegral tables) $ do
        name <- getBytes . fromIntegral =<< getBE @Word16
        count <- getBE @Word64
        left <- remaining
        when (count > fromIntegral left `div` 8) (fail "the undo list names more slots than it holds")
        slots <- replicateM (fromIntegral count) (getBE @Word64)
        pure (name, slots)
      done <- isEmpty
      unless done (fail "bytes after the last table of the undo list")
      pure UndoList {generation, filled}

-- | The undo list of a file: 'Nothing' when there is none, an error when
-- the file is there and is not one. A fold writes it whole or not at all
-- ('Sediment.Drive.writeDurably'), so a list that does not decode is a
-- bug or another program's, never a crash.
readUndo :: FilePath -> IO (Either String (Maybe UndoList))
readUndo path =
  doesFileExist path >>= \case
    False -> pure (Right Nothing)
    True -> either (Left . ((path <> ": ") <>)) (Right . Just) . decodeUndo <$> BS.readFile path

-- | One step of the fills of a fold, in the order of 'fillSteps'. Each is
-- an action of 'runFillStep'; the steps are a value, so that a test can
-- stop the sequence after any of them, as a crash would.
data FillStep
  = -- | write the undo list, whole or not at all, to the drive
    WriteUndo !FilePath !UndoList
  | -- | write records of a file of slots in place, not yet to the drive
    Fill !FilePath !SlotShape ![(Word64, ByteString)]
  | -- | have the system write these files to the drive
    Sync ![FilePath]
  deriving (Eq, Show)

-- | The steps of the fills of a fold, given the path of its undo list and
-- the generation that it commits: the undo list; the fills of each table,
-- in the order of their slots; the sync of the files. Or why the fills
-- cannot be: a bound that falls, a record of another size, a stamp that
-- is empty, below the bound of the manifest before the fold or not below
-- the bound that the fold commits, or a slot filled twice. With a stamp
-- below the first, a crash could leave a fill that a view takes as
-- committed and that 'takeBack' leaves. With one not below the second,
-- the fold would commit a fill that no view sees.
fillSteps :: FilePath -> Word64 -> [TableFills] -> Either String [FillStep]
fillSteps undoPath generation tables = do
  sorted <- forM tables $ \table -> do
    let fills = sortOn fst table.fills
        prefix = BC.unpack table.name <> ": "
    when (table.boundAfter < table.bound) . Left $ prefix <> "the bound falls from " <> show table.bound <> " to " <> show table.boundAfter
    forM_ fills $ \(slot, record) -> do
      let stamp = stampOf table.shape record
      when (BS.length record /= table.shape.recordSize) . Left $
        prefix <> "slot " <> show slot <> " is filled with " <> show (BS.length record) <> " bytes, not " <> show table.shape.recordSize
      when (stamp == emptyStamp table.shape) . Left $ prefix <> "slot " <> show slot <> " is filled with the empty stamp"
      when (stamp < table.bound) . Left $
        prefix <> "slot " <> show slot <> " is filled with the stamp " <> show stamp <> ", below the bound " <> show table.bound
      when (stamp >= table.boundAfter) . Left $
        prefix <> "slot " <> show slot <> " is filled with the stamp " <> show stamp <> ", not below the bound " <> show table.boundAfter <> " that the fold commits"
    case [slot | ((slot, _), (next, _)) <- zip fills (drop 1 fills), slot == next] of
      slot : _ -> Left (prefix <> "slot " <> show slot <> " is filled twice")
      [] -> pure (table, fills)
  pure $
    WriteUndo undoPath UndoList {generation, filled = [(table.name, map fst fills) | (table, fills) <- sorted]}
      : [Fill table.path table.shape fills | (table, fills) <- sorted, not (null fills)]
        <> [Sync [table.path | (table, fills) <- sorted, not (null fills)]]

-- | Does one step of the fills of a fold.
runFillStep :: FillStep -> IO ()
runFillStep = \case
  WriteUndo path undo -> writeDurably path (encodeUndo undo)
  Fill path shape fills -> writeSlots path shape.recordSize fills
  Sync paths -> forConcurrently_ paths syncFile

-- | The fills of a fold, step by step ('fillSteps'), or why they cannot
-- be, before any is written.
fillForFold :: FilePath -> Word64 -> [TableFills] -> IO (Either String ())
fillForFold undoPath generation tables = case fillSteps undoPath generation tables of
  Left why -> pure (Left why)
  Right steps -> Right <$> mapM_ runFillStep steps

-- | Takes a file of slots back to its manifest after a crash, given its
-- count and bound and the slots that the undo list names for it (none
-- when there is no undo list): cuts the file to the count, sets back to
-- empty each slot named below the count that the bound hides and that is
-- not all @ff@ yet, and has the system write the file to the drive. Gives
-- the count of slots set back, or why the file cannot be taken back: it
-- holds fewer records than its count.
--
-- Run it at the start for each file of slots, before any read, and
-- delete the undo list only after it: a crash in the middle leaves the
-- undo list, and the next start takes back again what is left. A slot
-- that a committed fold filled has a stamp below the bound and stays; a
-- fill that did not commit, whole or torn, has a stamp at or above it
-- (the head of the module) and is set back.
takeBack :: FilePath -> SlotShape -> Word64 -> Word64 -> [Word64] -> IO (Either String Int)
takeBack path shape count bound named =
  bracket (openFd path ReadWrite defaultFileFlags) closeFd $ \descriptor -> do
    bytes <- fromIntegral . fileSize <$> getFdStatus descriptor
    let wanted = fromIntegral count * shape.recordSize
    if bytes < wanted
      then pure (Left (path <> ": " <> show bytes <> " bytes, fewer than the " <> show count <> " slots of " <> show shape.recordSize <> " bytes of the manifest"))
      else do
        when (bytes > wanted) (setFdSize descriptor (fromIntegral wanted))
        let file = positionedFile path wanted descriptor
            slots = IntSet.toAscList (IntSet.fromList [fromIntegral slot | slot <- named, slot < count])
        readAhead descriptor shape.recordSize [shape.recordSize * slot | slot <- slots]
        back <- fmap concat . forM slots $ \slot -> do
          record <- recordsAt file shape.recordSize slot 1
          pure [fromIntegral slot | record /= emptyRecord shape, isNothing (visibleSlot shape bound record)]
        writeSlots path shape.recordSize [(slot, emptyRecord shape) | slot <- back]
        fileSynchronise descriptor
        pure (Right (length back))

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
  writeSlots path size slots
  withFd path WriteOnly fileSynchronise

-- | 'writeInPlace' without the sync. It refuses a value that is not the
-- size of a slot.
writeSlots :: FilePath -> Int -> [(Word64, ByteString)] -> IO ()
writeSlots path size slots = unless (null slots) $ do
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
  where
    chunks count items = case splitAt count items of
      ([], _) -> []
      (part, rest) -> part : chunks count rest

-- | The bytes of an undo list of haskoin-indexer: its first line, which
-- names its format and version and ends with a line feed; then bytes of
-- the caller's, such as the block that the fold ends at; then the number
-- of each slot that the fold fills, as 8 bytes, most significant first.
encodeUndoList :: ByteString -> ByteString -> [Word64] -> ByteString
encodeUndoList line header slots =
  line <> BL.toStrict (toLazyByteString (byteString header <> foldMap word64BE slots))

-- | An undo list of 'encodeUndoList' from its bytes, with its first line
-- and the size of the caller's bytes: those bytes, and the slots. The
-- bytes after the header must be whole slots of 8 bytes: a part of one
-- is an error, not dropped.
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
