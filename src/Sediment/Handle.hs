{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Handle
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The handle of a folder and its views, with their insides: the fold
-- (@Sediment.Settle@) needs those. A user imports "Sediment", which
-- gives the same functions and keeps the types abstract.
--
-- == The folder
--
-- A folder holds a manifest ("Sediment.Manifest.Typed"), the files that
-- it names, and @writer.lock@. The manifest names the settled step: the
-- files hold every step up to it. The steps above it are in the recent
-- layer, in memory only ("Sediment.Recent").
--
-- == Opening
--
-- 'open' takes @writer.lock@ (@flock@, exclusive, not waiting). The
-- folder is on a file system of the computer itself ("Sediment.Lock"). A
-- folder with no manifest is made an empty store: generation 0, a new
-- seed, no step, and an empty file for each table. But if it holds files
-- of tables with records ('tablesOf'), it is refused and nothing in it is
-- changed: it may be a store whose manifest is lost, or a build that
-- stopped. Otherwise the manifest is read, and a
-- folder of another version, another @keep@ or other tables is refused.
-- Then the folder is taken back to its manifest, as after a crash in a
-- fold: each file of slots is cut to its count and its fills that the
-- undo list names and that its bound hides are set back to empty
-- ('Sediment.Slots.takeBack'); each array is cut to its count; the files
-- that the manifest does not name are deleted, then the undo list. The
-- layer starts empty on the manifest's step: the caller pushes again the
-- steps above it.
--
-- == Views
--
-- A t'View' is the files of one manifest and one value of the layer. A
-- push or a rollback makes a new layer, and publishes it with the same
-- files, by one swap. A view is never changed: a request takes one,
-- answers from it alone, and lets it go, which 'withView' does whatever
-- happens in between. 'withPushed' and 'withRolledBack' do the same with
-- the view that a change gives.
--
-- 'current', 'push' and 'rollback' give a view that the caller owns: it
-- keeps its files open until the caller calls 'release' on it, once,
-- from any thread. Nothing else lets it go, so an exception between the
-- two leaks the files. They are for a view that outlives a function, as
-- one that answers a stream. A read of a view that was let go throws.
--
-- The files of a manifest count their views, the handle's own included; a
-- fold that publishes the files of a new manifest drops the handle's
-- count of the old ones, and they close when the last view of them lets
-- go. Reads take no lock: @pread@ at a place moves nothing.
--
-- Each change is one step that nothing can cut in two. A push or a
-- rollback computes the new layer, then publishes it and retains the
-- view that it gives in one STM transaction: no reader sees one without
-- the other. The changes ('withWriter', 'close', 'publish', 'release')
-- run under 'mask_', so an asynchronous exception (a kill) comes before
-- a change or after it, never between the swap of the published value
-- and the closes or counts that go with it. The folder on the drive
-- changes only at 'open' (recovery, from the manifest and the undo list
-- alone, never from a count held in memory) and in the fold and the join, whose one
-- commit is the rename of the manifest, after every file it names is
-- synced.
--
-- == Upkeep
--
-- A fold or a join ("Sediment.Settle") holds the handle's @upkeep@ lock
-- from start to end, and takes the writer only to plan and to publish.
-- 'close' takes @upkeep@ first, so it waits for a fold that runs. While a
-- fold runs, a rollback below its newest step is @TooDeep@. A fold that
-- fails before its commit leaves its fills and its undo list: the next
-- fold or join starts with the recovery of 'open' ('recover').
--
-- == Reads
--
-- Each read gives the files' answer, then the layer's over it. A slot in
-- the files is read with the bound of the manifest: a fill that a fold
-- wrote and did not commit has a stamp at or above it and reads as
-- empty, and the layer gives the true value. A run key combines the
-- value of the base tier, of the recent tier and of the layer, older
-- first, with the run's @combine@, from an empty value: a key that is
-- not there reads as one that is gone, so a join may drop the keys that
-- are gone. An empty value is a key that is gone. One who wants many keys
-- of a run asks for them in one call ('finds'), which costs less than a
-- 'find' for each.
module Sediment.Handle
  ( -- * Options
    Options (..),

    -- * The handle
    Sediment (..),
    OpenFailure (..),
    open,
    close,
    settled,

    -- * Tables
    ArrayTable (..),
    SlotsTable (..),
    IndexTable (..),
    RunTable (..),
    arrayTable,
    slotsTable,
    indexTable,
    runTable,

    -- * Changes
    Recent.PushFailure (..),
    push,
    Recent.RollbackFailure (..),
    rollback,

    -- * Views
    View (..),
    withView,
    withPushed,
    withRolledBack,
    current,
    release,
    viewStep,
    count,
    slotCount,
    element,
    slot,
    candidates,
    find,
    finds,
    range,
    tag,

    -- * Upkeep
    Maintained (..),
    FoldFailure (..),

    -- * For the fold
    Writer (..),
    withWriter,
    Published (..),
    publishedNow,
    publish,
    Opened (..),
    ArrayFile (..),
    SlotsFile (..),
    RunFile (..),
    openFiles,
    closeOpened,
    recover,
    floorOf,
    manifestName,
    undoName,
    lockName,
    isOurs,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.STM (STM, TVar, atomically, newTVar, newTVarIO, readTVar, readTVarIO, throwSTM, writeTVar)
import Control.Exception (IOException, bracket, evaluate, finally, mask, mask_, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (sort, sortOn)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr)
import Sediment.Array (recordsAt)
import Sediment.Checksum (checksumBytes)
import Sediment.Drive (removeDurably, syncFile, syncFolder, syncTogether, writeDurably)
import Sediment.File (Expected (..), File (..), openPart, readInto)
import Sediment.Fold (removeUnnamed)
import Sediment.HashIndex (HashIndex (..), HashLayout (..), KeyCut (..), buildIndex, directoryBytes, indexSize, layoutFor, loadDirectory)
import Sediment.HashIndex qualified as HashIndex
import Sediment.Lock qualified as Lock
import Sediment.Manifest (FileName, fileName, fileNameText)
import Sediment.Manifest qualified as Lines
import Sediment.Manifest.Typed (ArrayEntry (..), IndexEntry (..), Manifest (..), RunEntry (..), SlotsEntry (..), Tier (..), decodeManifest, encodeManifest, namedFiles)
import Sediment.Names (isOurs, lockName, manifestName, tablesOf, undoName)
import Sediment.Recent (Recent, SlotRead (..))
import Sediment.Recent qualified as Recent
import Sediment.Run (FirstKeys, Span (..), blockFrom, blockOf, blockSize, blocksAt, bytesBelow, loadKeys)
import Sediment.RunRecord (runRecordAt, runRecordSize)
import Sediment.Schema
import Sediment.Seeded (newSeed)
import Sediment.Slots (SlotShape, UndoList (..), readSlots, readUndo, slotShape, takeBack)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import System.Posix.Files (fileSize, getFileStatus, setFileSize)
import System.Posix.IO (closeFd)
import System.Posix.Types (Fd)

-- * Options

-- | How a folder is kept.
data Options = Options
  { -- | the steps that a fold leaves in the layer: the deepest rollback
    -- that is always possible
    keep :: !Int,
    -- | the steps above @keep@ that make a fold due
    foldEvery :: !Int,
    -- | the bytes of the recent tiers above which a join is due
    joinAbove :: !Int64
  }
  deriving (Eq, Show)

-- * The handle

-- | An open folder: one writer, any number of readers.
data Sediment = Sediment
  { folder :: !FilePath,
    schema :: !Schema,
    options :: !Options,
    -- | @writer.lock@, held while the handle is open
    lock :: !Fd,
    -- | the changes, one at a time: push, rollback, close, and the steps
    -- of a fold
    writer :: !(MVar Writer),
    -- | held by a fold or a join from start to end, and by 'close': one
    -- writes the files at a time, and none after close. Taken before
    -- 'writer', never while holding it.
    upkeep :: !(MVar ()),
    -- | the current files and layer; 'Nothing' once closed
    published :: !(TVar (Maybe Published))
  }

-- | What the changes share.
data Writer = Writer
  { closed :: !Bool,
    -- | the newest step of a fold under way: a rollback below it is
    -- @TooDeep@, since the fold writes it to the files
    folding :: !(Maybe StepId),
    -- | a fold committed its manifest and could not publish it, and why:
    -- the files are ahead of the handle, which folds no more until the
    -- folder is opened again
    stuck :: !(Maybe String)
  }
  deriving (Eq, Show)

-- | The files and the layer that the next view gets.
data Published = Published
  { opened :: !Opened,
    layer :: !Recent
  }

-- | The files of one manifest, open, and the count of their views.
data Opened = Opened
  { manifest :: !Manifest,
    arrays :: !(Map Name ArrayFile),
    slots :: !(Map Name SlotsFile),
    -- | the tiers of each index, base first
    indexes :: !(Map Name [HashIndex]),
    -- | the tiers of each run, base first
    runs :: !(Map Name [RunFile]),
    descriptors :: ![Fd],
    -- | the views of these files, the handle's own included: they close
    -- when it reaches 0
    readers :: !(TVar Int),
    shut :: !(TVar Bool)
  }

-- | An array file and the count of its records in the manifest.
data ArrayFile = ArrayFile
  { file :: !(File IO),
    count :: !Word64
  }

-- | A file of slots, with its count and bound in the manifest.
data SlotsFile = SlotsFile
  { file :: !(File IO),
    shape :: !SlotShape,
    count :: !Word64,
    bound :: !Word64
  }

-- | A tier of a run: its file and its table of first keys.
data RunFile = RunFile
  { file :: !(File IO),
    -- | the read of the file into memory of the caller: room for a count
    -- of bytes, the offset and the count ('Sediment.File.readInto')
    into :: !(Ptr Word8 -> Int -> Int -> IO Int),
    keys :: !FirstKeys
  }

-- | Why a folder was not opened.
data OpenFailure
  = -- | another handle holds @writer.lock@ of the folder
    LockHeld !FilePath
  | -- | @writer.lock@ could not be made or locked, and why
    LockFailed !FilePath !String
  | -- | the schema or the options cannot be, and why
    BadSchema !String
  | -- | the folder has no manifest, and holds these files of tables: a
    -- store that lost its manifest, or a build that stopped. The caller
    -- deletes them if nothing in them is wanted.
    NoManifest ![FilePath]
  | -- | the manifest is of another version of the format
    OtherVersion !Int
  | -- | the manifest cannot be read, and why
    BadManifest !String
  | -- | the folder keeps another count of steps: the folder's, then the
    -- one given
    OtherKeep !Int !Int
  | -- | the folder holds other tables than the schema, and how
    OtherSchema !String
  | -- | a file that the manifest names cannot be taken back or opened, and
    -- why
    BadFiles !String
  deriving (Eq, Show)

-- | Opens a folder, an empty store if it holds no table, and takes it back
-- to its manifest (the head of the module). The layer is empty, on the
-- manifest's step ('settled'): the caller pushes the steps above it
-- again. A kill during it lets go of all that it opened.
open :: FilePath -> Schema -> Options -> IO (Either OpenFailure Sediment)
open folder schema options = case checkSchema schema options of
  Left why -> pure (Left (BadSchema why))
  Right () ->
    try @IOException (createDirectoryIfMissing True folder) >>= \case
      Left e -> pure (Left (LockFailed (folder </> lockName) (ioeGetErrorString e)))
      Right () -> mask $ \restore ->
        Lock.takeLock (folder </> lockName) >>= \case
          Left (Lock.LockHeld path) -> pure (Left (LockHeld path))
          Left (Lock.LockFailed path why) -> pure (Left (LockFailed path why))
          Right fd -> do
            result <- openLocked restore folder schema options fd `onException` closeFd fd
            case result of
              Left failure -> closeFd fd >> pure (Left failure)
              Right sediment -> pure (Right sediment)

-- | The rest of 'open', under its lock and its mask: the work on the
-- folder is restored, and what it opened is never without an owner.
openLocked :: (forall a. IO a -> IO a) -> FilePath -> Schema -> Options -> Fd -> IO (Either OpenFailure Sediment)
openLocked restore folder schema options fd =
  restore ready >>= \case
    Left failure -> pure (Left failure)
    Right manifest ->
      openFilesWith restore folder Nothing manifest >>= \case
        Left why -> pure (Left (BadFiles why))
        Right opened -> case Recent.empty schema (floorOf manifest) of
          Left why -> closeOpened opened >> pure (Left (OtherSchema why))
          Right layer -> do
            writer <- newMVar Writer {closed = False, folding = Nothing, stuck = Nothing}
            upkeep <- newMVar ()
            published <- newTVarIO (Just Published {opened, layer})
            pure (Right Sediment {folder, schema, options, lock = fd, writer, upkeep, published})
  where
    path = folder </> manifestName
    -- The manifest, with the folder taken back to it
    ready = do
      there <- doesFileExist path
      read' <-
        if there
          then
            decodeManifest <$> BS.readFile path >>= \case
              Left (Lines.OtherVersion version) -> pure (Left (OtherVersion version))
              Left (Lines.Malformed why) -> pure (Left (BadManifest why))
              Right manifest -> pure (Right manifest)
          else
            tablesOf folder >>= \case
              [] -> either (Left . BadSchema) Right <$> createEmpty folder schema options
              names -> pure (Left (NoManifest names))
      case read' >>= \manifest -> matches schema options manifest >> pure manifest of
        Left failure -> pure (Left failure)
        Right manifest -> either (Left . BadFiles) (const (Right manifest)) <$> recover folder manifest

-- | Lets go of the folder: the handle's view of its files and
-- @writer.lock@. Views still held stay readable until they are released.
-- A fold or a join under way ends first: nothing writes the folder once
-- the lock is let go. A second close does nothing; any other use of a
-- closed handle throws. If the system refuses to close a file, it throws
-- that, with every other file closed, the lock let go and the handle
-- closed.
close :: Sediment -> IO ()
close sediment = mask_ . withMVar sediment.upkeep $ \() -> do
  lets <- modifyMVar sediment.writer $ \writer ->
    if writer.closed
      then pure (writer, pure ())
      else do
        shut <- atomically $ do
          readTVar sediment.published >>= \case
            Nothing -> pure Nothing
            Just now -> do
              writeTVar sediment.published Nothing
              dropReader now.opened
        pure (writer {closed = True}, mapM_ closeOpened shut `finally` closeFd sediment.lock)
  lets

-- | The settled step: the newest step in the files.
settled :: Sediment -> IO (Maybe StepId)
settled sediment = (\now -> (floorOf now.opened.manifest).step) <$> publishedNow sediment

-- * Tables

-- | An array of the schema, checked once.
data ArrayTable = ArrayTable {name :: !Name, recordSize :: !Int}
  deriving (Eq, Show)

-- | A slots table of the schema, checked once.
data SlotsTable = SlotsTable {name :: !Name, shape :: !SlotShape}
  deriving (Eq, Show)

-- | An index of the schema, checked once.
data IndexTable = IndexTable {name :: !Name, keySize :: !Int}
  deriving (Eq, Show)

-- | A run of the schema, checked once.
data RunTable = RunTable
  { name :: !Name,
    keySize :: !Int,
    combine :: ByteString -> ByteString -> ByteString -> ByteString
  }

-- | The array of a name, if the schema has one.
arrayTable :: Sediment -> Name -> Maybe ArrayTable
arrayTable sediment wanted =
  case [spec | spec <- sediment.schema.arrays, spec.name == wanted] of
    spec : _ -> Just ArrayTable {name = spec.name, recordSize = spec.recordSize}
    [] -> Nothing

-- | The slots table of a name, if the schema has one.
slotsTable :: Sediment -> Name -> Maybe SlotsTable
slotsTable sediment wanted =
  case [shape | spec <- sediment.schema.slots, spec.name == wanted, Right shape <- [slotShape spec.recordSize spec.stampSize]] of
    shape : _ -> Just SlotsTable {name = wanted, shape}
    [] -> Nothing

-- | The index of a name, if the schema has one.
indexTable :: Sediment -> Name -> Maybe IndexTable
indexTable sediment wanted =
  case [spec | spec <- sediment.schema.indexes, spec.name == wanted] of
    spec : _ -> Just IndexTable {name = spec.name, keySize = spec.keySize}
    [] -> Nothing

-- | The run of a name, if the schema has one.
runTable :: Sediment -> Name -> Maybe RunTable
runTable sediment wanted =
  case [spec | spec <- sediment.schema.runs, spec.name == wanted] of
    spec : _ -> Just RunTable {name = spec.name, keySize = spec.keySize, combine = spec.combine}
    [] -> Nothing

-- * Changes

-- | Runs a change with the writer's state, one change at a time, under
-- 'mask_': a kill comes before it or after it. Throws on a closed handle.
withWriter :: Sediment -> (Writer -> IO (Writer, a)) -> IO a
withWriter sediment change = mask_ . modifyMVar sediment.writer $ \writer ->
  if writer.closed then throwIO closedError else change writer

-- | Puts one step on top of the layer and publishes the new view. The
-- caller owns the view that it gives and must 'release' it; 'withPushed'
-- does. The step's height is one above the
-- newest, or 0 for an empty folder; its records fit the schema, and its
-- tags are words that a manifest can hold. A bound never falls. A slots
-- table that the step grows or fills has a bound in the step, and each
-- fill has a stamp from the bound before the step up to, and not at, the
-- step's: a fold relies on it to take back a fill that did not commit
-- ("Sediment.Slots").
push :: Sediment -> Step -> IO (Either Recent.PushFailure View)
push sediment step = withWriter sediment $ \writer -> do
  now <- publishedNow sediment
  case checkTags step >> Recent.push step now.layer of
    Left failure -> pure (writer, Left failure)
    Right layer -> (writer,) . Right <$> publishLayer sediment layer

-- | Drops the steps above a step of the layer, or above the settled
-- step, and publishes the new view. The caller owns the view that it
-- gives and must 'release' it; 'withRolledBack' does. Memory only.
-- @TooDeep@ below the settled step, and below the newest
-- step of a fold under way.
rollback :: Sediment -> StepId -> IO (Either Recent.RollbackFailure View)
rollback sediment target = withWriter sediment $ \writer -> do
  now <- publishedNow sediment
  case writer.folding of
    Just newest | target.height < newest.height -> pure (writer, Left (Recent.TooDeep newest target))
    _ -> case Recent.rollback target now.layer of
      Left failure -> pure (writer, Left failure)
      Right layer -> (writer,) . Right <$> publishLayer sediment layer

-- | Refuses a step whose hash or tags a manifest cannot hold, before the
-- layer takes it: a fold would fail on it later.
checkTags :: Step -> Either Recent.PushFailure ()
checkTags step = do
  when (BS.null step.id.hash) (Left (Recent.Malformed "the step has an empty hash"))
  forM_ step.tags $ \(key, value) ->
    unless (word key && word value) . Left . Recent.Malformed $
      "the tag " <> show key <> " has a key or a value that is not one word of the bytes 0x21 to 0x7e"
  where
    word bytes = not (BS.null bytes) && BS.all (\b -> b >= 0x21 && b <= 0x7e) bytes

-- | Publishes a new layer on the files published now, read in the same
-- transaction, and gives a view of it, retained. Call it in 'withWriter',
-- which made the layer from the one published. The layer is evaluated
-- first: the change does the work, not the first reader.
publishLayer :: Sediment -> Recent -> IO View
publishLayer sediment !layer = atomically $ do
  readTVar sediment.published >>= \case
    Nothing -> throwSTM closedError
    Just now -> do
      writeTVar sediment.published (Just Published {opened = now.opened, layer})
      retain now.opened layer

-- | What is published now. Throws on a closed handle.
publishedNow :: Sediment -> IO Published
publishedNow sediment = readTVarIO sediment.published >>= maybe (throwIO closedError) pure

-- | Publishes new files and a new layer, for a fold or a join: it takes
-- the t'Writer' that 'withWriter' gives, so it runs in a change, after the
-- change read what is published. The new files come from 'openFiles',
-- with the count of the handle's own view. When they are other files than
-- those published, the handle's view of those is dropped, and they close
-- when their last view lets go.
publish :: Sediment -> Writer -> Published -> IO ()
publish sediment _ new = mask_ $ do
  shut <- atomically $ do
    readTVar sediment.published >>= \case
      Nothing -> throwSTM closedError
      Just old -> do
        writeTVar sediment.published (Just new)
        if old.opened.readers == new.opened.readers then pure Nothing else dropReader old.opened
  mapM_ closeOpened shut

closedError :: IOError
closedError = userError "Sediment: the handle is closed"

-- * Upkeep

-- | What a call of @maintain@ did.
data Maintained
  = -- | nothing was due
    Idle
  | -- | a fold wrote so many of the oldest steps to the files
    Folded !Int
  | -- | a join merged the recent tier of a table into its base tier
    Joined !Name
  deriving (Eq, Show)

-- | Why a fold or a join failed, in words. The folder is left as its
-- manifest says: the next 'open' takes it back.
data FoldFailure
  = -- | any failure but the next, in words: also a file that could not
    -- be read while it was compared with its checksum
    FoldFailure !String
  | -- | a file that the fold or the join had to read is not what was
    -- written: which one, in words. Nothing was changed, and the data must
    -- be built again. The handle does not remember this: each later call
    -- reads and compares the files again, so the caller stops calling.
    FileDamaged !String
  deriving (Eq, Show)

-- * Views

-- | The files of a manifest and a value of the layer. Never changed.
data View = View
  { opened :: !Opened,
    layer :: !Recent,
    -- | whether the view still holds its files
    held :: !(TVar Bool)
  }

-- | Counts one more view of files, of a layer on them.
retain :: Opened -> Recent -> STM View
retain opened layer = do
  readTVar opened.readers >>= writeTVar opened.readers . (+ 1)
  held <- newTVar True
  pure View {opened, layer, held}

-- | Counts one view of files fewer: the files, when it was the last.
dropReader :: Opened -> STM (Maybe Opened)
dropReader opened = do
  readers <- subtract 1 <$> readTVar opened.readers
  writeTVar opened.readers readers
  pure (if readers == 0 then Just opened else Nothing)

-- | Runs an action on the current view and lets the view go, also after an
-- exception or a kill: the way to read. Nothing of the view may leave the
-- action, such as the pull of a 'Sediment.Handle.range'. Throws on a closed handle.
withView :: Sediment -> (View -> IO a) -> IO a
withView sediment = bracket (current sediment) release

-- | Pushes a step ('push') and runs an action on its view, which it lets
-- go also after an exception. The step stays, whatever the action does.
withPushed :: Sediment -> Step -> (View -> IO a) -> IO (Either Recent.PushFailure a)
withPushed sediment step = withChanged (push sediment step)

-- | Rolls back to a step ('rollback') and runs an action on the view of
-- it, which it lets go also after an exception. The rollback stays,
-- whatever the action does.
withRolledBack :: Sediment -> StepId -> (View -> IO a) -> IO (Either Recent.RollbackFailure a)
withRolledBack sediment target = withChanged (rollback sediment target)

withChanged :: IO (Either e View) -> (View -> IO a) -> IO (Either e a)
withChanged change action = bracket change (mapM_ release) (traverse action)

-- | The current view. The caller owns it and must 'release' it when its
-- reads are done; 'withView' does. Throws on a closed handle.
current :: Sediment -> IO View
current sediment = atomically $ do
  readTVar sediment.published >>= \case
    Nothing -> throwSTM closedError
    Just now -> retain now.opened now.layer

-- | Lets a view go: no read of it may follow, nor run. The files of a manifest that a fold replaced close
-- when their last view lets go. A second release of a view does nothing.
release :: View -> IO ()
release view = mask_ $ do
  shut <- atomically $ do
    readTVar view.held >>= \case
      False -> pure Nothing
      True -> writeTVar view.held False >> dropReader view.opened
  mapM_ closeOpened shut

-- | Throws when a view was let go: its files may be closed, and their
-- descriptors be those of other files. It finds a mistake of the caller;
-- it does not hold the view against a release in another thread.
checkHeld :: View -> IO ()
checkHeld view = do
  held <- readTVarIO view.held
  unless held (throwIO (userError "Sediment: a read of a view that was released"))

-- | Closes the files, once: each of them, also when one fails.
closeOpened :: Opened -> IO ()
closeOpened opened = do
  first <- atomically $ readTVar opened.shut >>= \was -> writeTVar opened.shut True >> pure (not was)
  when first (closeEach opened.descriptors)

-- | Closes each descriptor, also when one fails, and throws the failure.
closeEach :: [Fd] -> IO ()
closeEach = foldr (\fd rest -> closeFd fd `finally` rest) (pure ())

-- | The newest step of a view: of its layer, or the settled one.
viewStep :: View -> Maybe StepId
viewStep view = Recent.top view.layer

-- | The records of an array, in the files and the layer.
count :: View -> ArrayTable -> Word64
count view table = Recent.arrayCount view.layer table.name

-- | The slots of a slots table, in the files and the layer.
slotCount :: View -> SlotsTable -> Word64
slotCount view table = Recent.slotCount view.layer table.name

-- | The bytes of at most so many records of an array, from the record of
-- a number: fewer at the end.
element :: View -> ArrayTable -> Word64 -> Int -> IO ByteString
element view table from wanted = do
  checkHeld view
  let array = tableIn "array" view.opened.arrays table.name
      n = fromIntegral (max 0 wanted) :: Word64
      inFiles
        | from >= array.count = 0
        | otherwise = min n (array.count - from)
      fromFiles
        | inFiles == 0 = pure BS.empty
        | otherwise = recordsAt array.file table.recordSize (fromIntegral from) (fromIntegral inFiles)
  if inFiles == n
    then fromFiles
    else (<> Recent.elements view.layer table.name from wanted) <$> fromFiles

-- | At most so many slots from the slot of a number, fewer at the end:
-- 'Nothing' for a slot empty for this view. A slot that a step of the
-- layer filled has its record; one in the files is read with the bound
-- of the manifest, so a fill that the manifest does not hold is empty.
slot :: View -> SlotsTable -> Word64 -> Int -> IO [Maybe ByteString]
slot view table from wanted = do
  checkHeld view
  let slots = tableIn "slots table" view.opened.slots table.name
      total = Recent.slotCount view.layer table.name
      n = fromIntegral (max 0 wanted) :: Word64
      inView
        | from >= total = 0
        | otherwise = min n (total - from)
      inFiles
        | from >= slots.count = 0
        | otherwise = min inView (slots.count - from)
  fromFiles <-
    if inFiles == 0
      then pure []
      else readSlots slots.file slots.shape slots.bound from (fromIntegral inFiles)
  when (fromIntegral (length fromFiles) /= inFiles) . throwIO . userError $
    "Sediment: the file of the slots " <> BC.unpack table.name <> " ends before the count of its manifest"
  pure (zipWith pick (take (fromIntegral inView) [from ..]) (map Just fromFiles <> repeat Nothing))
  where
    pick number inFile = case Recent.slot view.layer table.name number of
      Filled record -> Just record
      InFiles -> maybe Nothing id inFile
      Unfilled -> Nothing
      Beyond -> Nothing

-- | The payloads of a key of an index: of the base tier, the recent tier
-- and the layer, oldest first. They are candidates: the caller confirms
-- each. None for a key of another size.
candidates :: View -> IndexTable -> ByteString -> IO [ByteString]
candidates view table key
  | BS.length key /= table.keySize = pure []
  | otherwise = do
      checkHeld view
      fromFiles <- case tableIn "index" view.opened.indexes table.name of
        [] -> pure []
        -- The tiers of an index cut a key the same way
        tiers@(first : _) -> do
          prefix <- orDamaged (HashIndex.prefixOfKey first.directory.layout key)
          mapM (\index -> HashIndex.candidatesAt index prefix >>= orDamaged) tiers
      pure (concat fromFiles <> Recent.candidates view.layer table.name key)
  where
    orDamaged :: Either String a -> IO a
    orDamaged = either (throwIO . userError . (("Sediment: the index " <> BC.unpack table.name <> ": ") <>)) pure

-- | The value of a key of a run: the values of the base tier, the recent
-- tier and the layer combined, older first. 'Nothing' when no tier has
-- the key, when it is gone (an empty value), and for a key of another
-- size.
find :: View -> RunTable -> ByteString -> IO (Maybe ByteString)
find view table key
  | BS.length key /= table.keySize = pure Nothing
  | otherwise = do
      checkHeld view
      fromFiles <- concat <$> mapM (\run -> valuesIn table.keySize run key) (tableIn "run" view.opened.runs table.name)
      pure (combined table key (fromFiles <> maybeToList (Recent.find view.layer table.name key)))

-- | What 'find' gives for each of many keys of a run, in their order. It
-- costs less than as many calls of 'find': the blocks of all the keys are
-- read into one buffer, one after the other, and the values are copied out
-- of it, so that a value does not keep the block that it was in.
finds :: View -> RunTable -> [ByteString] -> IO [Maybe ByteString]
finds view table wanted = do
  buffer <- BI.mallocByteString blockSize
  let one key
        | BS.length key /= table.keySize = pure Nothing
        | otherwise = do
            checkHeld view
            fromFiles <- concat <$> mapM (\run -> valuesThrough buffer table.keySize run key) tiers
            pure $! combined table key (fromFiles <> maybeToList (inLayer key))
  mapM one wanted
  where
    tiers = tableIn "run" view.opened.runs table.name
    inLayer = Recent.find view.layer table.name

-- | The values of a key, older first, as one, from an empty value:
-- 'Nothing' for none, or for an empty value, a key that is gone.
combined :: RunTable -> ByteString -> [ByteString] -> Maybe ByteString
combined table key = \case
  [] -> Nothing
  values -> case List.foldl' (table.combine key) BS.empty values of
    gone | BS.null gone -> Nothing
    result -> Just result

-- | The values of the records of a key in a tier, in their order: one
-- read, of the block of the key.
valuesIn :: Int -> RunFile -> ByteString -> IO [ByteString]
valuesIn keySize run key = case blockOf run.keys key of
  Nothing -> pure []
  Just block -> blocksIn run block >>= orBroken . valuesOfKey keySize key

-- | 'valuesIn' with the block read into a buffer of 'blockSize' bytes,
-- which the next read may write over: the values are copies. A block that
-- is larger, of one key with much in it, is read as in 'valuesIn'.
valuesThrough :: ForeignPtr Word8 -> Int -> RunFile -> ByteString -> IO [ByteString]
valuesThrough buffer keySize run key = case blockOf run.keys key of
  Nothing -> pure []
  Just block
    | block.size > blockSize -> blocksIn run block >>= orBroken . valuesOfKey keySize key
    | otherwise -> do
        got <- withForeignPtr buffer $ \room -> run.into room block.offset block.size
        checkWhole block got
        copiedValues keySize key (BI.BS buffer block.size)

-- | Copies of the values of a key in a block whose memory changes after
-- this. GHC takes the bytes of a string for constant, and may move a look
-- at them to any place where the string is known. So this is a function of
-- the string that is not inlined, called after the read, and it makes all
-- the copies before it returns.
copiedValues :: Int -> ByteString -> ByteString -> IO [ByteString]
copiedValues keySize key bytes = orBroken (valuesOfKey keySize key bytes) >>= mapM (evaluate . BS.copy)
{-# NOINLINE copiedValues #-}

-- | The values of the records of a key in its block, in their order.
valuesOfKey :: Int -> ByteString -> ByteString -> Either String [ByteString]
valuesOfKey keySize key bytes = bytesBelow keySize (runRecordSize keySize) key bytes >>= valuesAt
  where
    valuesAt at
      | at >= BS.length bytes = Right []
      | otherwise = runRecordAt keySize bytes at Left $ \found value size ->
          if found == key then (value :) <$> valuesAt (at + size) else Right []

-- | The bytes of blocks of a tier: one read.
blocksIn :: RunFile -> Span -> IO ByteString
blocksIn run blocks = do
  bytes <- run.file.range blocks.offset blocks.size
  checkWhole blocks (BS.length bytes)
  pure bytes

-- | Refuses a read of blocks that gave another count of bytes.
checkWhole :: Span -> Int -> IO ()
checkWhole blocks got =
  when (got /= blocks.size) . orBroken $
    Left ("the file ends inside the " <> show blocks.size <> " bytes of blocks at " <> show blocks.offset)

-- | What was read of a run, or the error that it is not what was written.
orBroken :: Either String a -> IO a
orBroken = either (throwIO . userError . ("Sediment: a run: " <>)) pure

-- | The keys of a run from a key up, in key order, each with its value
-- as 'find' gives it; keys that are gone are left out. The answer is a
-- pull: each call gives the next key, or 'Nothing' at the end. It reads
-- the tiers of the view as it goes: nothing before the first call, then
-- the block of the key in each tier, as 'find' does, then several blocks
-- at a time. It holds the view's files: pull from it only while the view
-- is held.
range :: View -> RunTable -> ByteString -> IO (IO (Maybe (ByteString, ByteString)))
range view table from = do
  checkHeld view
  let layer = foldr (\(key, value) -> Row key value) End (Recent.range view.layer table.name from)
  sources <- newIORef (map (tierRows table.keySize from) (tableIn "run" view.opened.runs table.name) <> [layer])
  let next = do
        checkHeld view
        rows <- readIORef sources >>= readUp
        case lowest rows of
          NoRow -> writeIORef sources [] >> pure Nothing
          Lowest key values rest -> do
            writeIORef sources rest
            maybe next (\value -> pure (Just (key, value))) (combined table key values)
  pure next

-- | The records of a source of a range from its next one on, in key
-- order: made one by one, as they are asked for.
data Rows
  = -- | a key, its value and the records after it
    Row !ByteString !ByteString Rows
  | -- | the records that a read of the file gives
    Unread (IO Rows)
  | End

-- | The sources that have a record, in their order, each read up to it.
readUp :: [Rows] -> IO [Rows]
readUp = \case
  [] -> pure []
  End : others -> readUp others
  Unread more : others -> more >>= readUp . (: others)
  source : others -> (source :) <$> readUp others

-- | The lowest key of the next records of sources, its values in the
-- order of the sources, and the sources after it.
data Lowest
  = Lowest !ByteString ![ByteString] ![Rows]
  | -- | no source has a record
    NoRow

-- | The lowest key of sources that are 'readUp'.
lowest :: [Rows] -> Lowest
lowest = \case
  source@(Row key _ _) : others -> case lowest others of
    Lowest other values rest | other < key -> Lowest other values (source : rest)
    Lowest other values rest | other == key -> case valuesOf key source of (older, after) -> Lowest key (older <> values) (after : rest)
    _ -> case valuesOf key source of (values, after) -> Lowest key values (after : others)
  _ -> NoRow

-- | The values of a key at the start of the records of a source, and the
-- records after them. A tier that a fold, a join or a builder wrote has
-- one record for each key, but the format allows more, and 'find' reads
-- them all. They are all of one block, so this reads no file.
valuesOf :: ByteString -> Rows -> ([ByteString], Rows)
valuesOf key = \case
  Row other value after | other == key -> case valuesOf key after of (values, rest) -> (value : values, rest)
  rows -> ([], rows)

-- | The records of a tier from the first key not below a key. The first
-- read is the block of the key alone, as in 'find': most ranges are a few
-- records. The later ones are of 4, 8 and then 16 blocks, 64 kB, the most
-- that 'Sediment.CacheFirst.readAt' copies without handing its core over,
-- or of fewer where records larger than a block would make them more than
-- 16, 32 and 64 kB ('blocksAt'). Each is whole blocks, so no record is
-- cut between two reads.
tierRows :: Int -> ByteString -> RunFile -> Rows
tierRows keySize from run = blocks (blockFrom run.keys from) 1 (\bytes -> bytesBelow keySize (runRecordSize keySize) from bytes)
  where
    blocks block many start = case blocksAt run.keys block many of
      Nothing -> End
      Just (place, next) -> Unread $ do
        bytes <- blocksIn run place
        recordsIn bytes (blocks next (min 16 (max 4 (2 * many))) (const (Right 0))) <$> orBroken (start bytes)
    -- The records of blocks from an offset on, then those after them
    recordsIn bytes after at
      | at >= BS.length bytes = after
      | otherwise = runRecordAt keySize bytes at (Unread . orBroken . Left) $ \key value size ->
          Row key value (recordsIn bytes after (at + size))

-- | The newest value of a tag: of the layer's steps, or the manifest's.
tag :: View -> ByteString -> Maybe ByteString
tag view key = case Recent.tag view.layer key of
  Just value -> Just value
  Nothing -> List.lookup key view.opened.manifest.tags

-- | A table of a view by its name. A table of the schema is always
-- there: a missing one comes from the table of another folder.
tableIn :: String -> Map Name a -> Name -> a
tableIn what tables name = case Map.lookup name tables of
  Just found -> found
  Nothing -> error ("Sediment: the " <> what <> " " <> show name <> " is of another folder's schema")

-- * The files of a manifest

-- | The floor of the layer on the files of a manifest.
floorOf :: Manifest -> Recent.Floor
floorOf manifest =
  Recent.Floor
    { step = (\(height, hash) -> StepId height hash) <$> manifest.step,
      counts = Map.fromList [(entry.name, entry.count) | entry <- manifest.arrays],
      slotCounts = Map.fromList [(entry.name, entry.count) | entry <- manifest.slots],
      bounds = Map.fromList [(entry.name, entry.bound) | entry <- manifest.slots]
    }

-- | Opens the files that a manifest names, for reads: each array and
-- file of slots at least as long as its counts (a fold may have added
-- past them), each index and run of its exact size, with their
-- directories and tables of first keys in memory. The count of views is
-- 1, the handle's own. A failure closes what it opened, and says which
-- file and why.
--
-- Given the files open before, a tier that the manifest names with the
-- same file and count keeps their directory or table, and only its file
-- is opened again: a fold reads no table of the tiers that it keeps, such
-- as the base tiers of mainnet.
--
-- A kill during it closes what it opened. The files belong to the caller,
-- who calls it masked and notes them before it is restored.
openFiles :: FilePath -> Maybe Opened -> Manifest -> IO (Either String Opened)
openFiles folder before manifest = mask $ \restore -> openFilesWith restore folder before manifest

-- | 'openFiles' under the mask of the caller, with its restore for the
-- reads.
openFilesWith :: (forall a. IO a -> IO a) -> FilePath -> Maybe Opened -> Manifest -> IO (Either String Opened)
openFilesWith restore folder before manifest = do
  descriptors <- newIORef []
  let opening :: (FilePath, Expected) -> IO (File IO)
      opening = fmap snd . openingBoth
      -- The file with its descriptor
      openingBoth :: (FilePath, Expected) -> IO (Fd, File IO)
      openingBoth part =
        mask_ $
          openPart part >>= \case
            Left (path, why) -> throwIO (userError (path <> ": " <> why))
            Right both@(fd, _) -> modifyIORef' descriptors (fd :) >> pure both
      pathOf name = folder </> fileNameText name
      bytesOf records size = fromIntegral records * size
      tiers named = sortOn (\entry -> entry.tier) . filter (\entry -> entry.name == named)
      knownDirectories =
        Map.fromList
          [ ((entry.file, entry.count), index.directory)
          | Just old <- [before],
            (name, indexes) <- Map.toList old.indexes,
            (entry, index) <- zip (tiers name old.manifest.indexes) indexes
          ]
      knownKeys =
        Map.fromList
          [ ((entry.file, entry.count), run.keys)
          | Just old <- [before],
            (name, runs) <- Map.toList old.runs,
            (entry, run) <- zip (tiers name old.manifest.runs) runs
          ]
      attempt = do
        arrays <- forM manifest.arrays $ \entry -> do
          file <- opening (pathOf entry.file, AtLeast (bytesOf entry.count entry.recordSize))
          pure (entry.name, ArrayFile {file, count = entry.count})
        slots <- forM manifest.slots $ \entry -> do
          shape <- either (throwIO . userError) pure (slotShape entry.recordSize entry.stampSize)
          file <- opening (pathOf entry.file, AtLeast (bytesOf entry.count entry.recordSize))
          pure (entry.name, SlotsFile {file, shape, count = entry.count, bound = entry.bound})
        indexes <- forM (unique [entry.name | entry <- manifest.indexes]) $ \name ->
          fmap (name,) . forM (tiers name manifest.indexes) $ \entry -> do
            let layout = HashLayout {bucketBits = entry.bucketBits, fingerprintSize = entry.fingerprint, payloadSize = entry.payload, cut = if entry.seeded then Seeded manifest.seed else AsIs}
            directory <- case Map.lookup (entry.file, entry.count) knownDirectories of
              Just known | known.layout == layout -> pure known
              _ -> do
                bytes <- BS.readFile (pathOf entry.directory)
                either (throwIO . userError . ((pathOf entry.directory <> ": ") <>)) pure (loadDirectory layout bytes)
            when (indexSize directory /= bytesOf entry.count (entry.fingerprint + entry.payload)) . throwIO . userError $
              pathOf entry.directory <> ": the directory is not of the " <> show entry.count <> " records of the manifest"
            file <- opening (pathOf entry.file, Exactly (indexSize directory))
            pure HashIndex {directory, file}
        runs <- forM (unique [entry.name | entry <- manifest.runs]) $ \name ->
          fmap (name,) . forM (tiers name manifest.runs) $ \entry -> do
            keys <- case Map.lookup (entry.file, entry.count) knownKeys of
              Just known -> pure known
              Nothing -> do
                bytes <- BS.readFile (pathOf entry.keys)
                either (throwIO . userError . ((pathOf entry.keys <> ": ") <>)) pure (loadKeys entry.keySize (fromIntegral entry.count) bytes)
            let path = pathOf entry.file
                size = fromIntegral entry.count
            (fd, file) <- openingBoth (path, Exactly size)
            pure RunFile {file, into = readInto path size fd, keys}
        fds <- readIORef descriptors
        readers <- newTVarIO 1
        shut <- newTVarIO False
        pure
          Opened
            { manifest,
              arrays = Map.fromList arrays,
              slots = Map.fromList slots,
              indexes = Map.fromList indexes,
              runs = Map.fromList runs,
              descriptors = fds,
              readers,
              shut
            }
      closeAll = readIORef descriptors >>= closeEach
  (try @IOException (restore attempt) `onException` closeAll) >>= \case
    Right opened -> pure (Right opened)
    Left e -> Left (show e) <$ closeAll
  where
    unique = map head' . List.group . sort
    head' = \case
      name : _ -> name
      [] -> BS.empty

-- * Opening

-- | Checks a schema and options before the folder is touched.
checkSchema :: Schema -> Options -> Either String ()
checkSchema schema options = do
  unless (options.keep >= 0) (Left "keep is below 0")
  unless (options.foldEvery >= 1) (Left "foldEvery is below 1")
  unless (options.joinAbove >= 0) (Left "joinAbove is below 0")
  forM_ (allNames schema) $ \(kind, name) ->
    unless (not (BS.null name) && BC.all nameByte name) . Left $
      "the " <> kind <> " " <> show name <> " has a name that is not letters, digits, - and _"
  forM_ schema.slots $ \spec -> either (Left . (("the slots " <> show spec.name <> ": ") <>)) (const (Right ())) (slotShape spec.recordSize spec.stampSize)
  forM_ schema.indexes $ \spec -> do
    unless (spec.fingerprint == 2) . Left $
      "the index " <> show spec.name <> " has a fingerprint of " <> show spec.fingerprint <> " bytes: the fewest that this version keeps are 2"
    unless (spec.seeded || spec.keySize >= 8) . Left $
      "the index " <> show spec.name <> " takes its keys as they are, and they have fewer than 8 bytes: make it seeded"
  -- The checks of the layer: names twice, sizes below 1
  () <$ Recent.empty schema (emptyFloor schema)
  where
    nameByte c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("-_" :: String)

allNames :: Schema -> [(String, Name)]
allNames schema =
  [("array", spec.name) | spec <- schema.arrays]
    <> [("slots", spec.name) | spec <- schema.slots]
    <> [("index", spec.name) | spec <- schema.indexes]
    <> [("run", spec.name) | spec <- schema.runs]

emptyFloor :: Schema -> Recent.Floor
emptyFloor schema =
  Recent.Floor
    { step = Nothing,
      counts = Map.fromList [(spec.name, 0) | spec <- schema.arrays],
      slotCounts = Map.fromList [(spec.name, 0) | spec <- schema.slots],
      bounds = Map.fromList [(spec.name, 0) | spec <- schema.slots]
    }

-- | Whether a manifest is of the schema and the options: the same keep,
-- and the same tables of the same sizes, each index and run with a base
-- tier.
matches :: Schema -> Options -> Manifest -> Either OpenFailure ()
matches schema options manifest = do
  unless (manifest.keep == options.keep) (Left (OtherKeep manifest.keep options.keep))
  either (Left . OtherSchema) Right $ do
    same "arrays" [(spec.name, spec.recordSize) | spec <- schema.arrays] [(entry.name, entry.recordSize) | entry <- manifest.arrays]
    same "slots" [(spec.name, spec.recordSize, spec.stampSize) | spec <- schema.slots] [(entry.name, entry.recordSize, entry.stampSize) | entry <- manifest.slots]
    same "indexes" [spec.name | spec <- schema.indexes] (List.nub [entry.name | entry <- manifest.indexes])
    same "runs" [spec.name | spec <- schema.runs] (List.nub [entry.name | entry <- manifest.runs])
    forM_ schema.indexes $ \spec -> do
      let entries = [entry | entry <- manifest.indexes, entry.name == spec.name]
      unless (any (\entry -> entry.tier == Base) entries) (Left ("the index " <> show spec.name <> " has no base tier"))
      forM_ entries $ \entry ->
        unless (entry.fingerprint >= spec.fingerprint && (entry.payload, entry.seeded) == (spec.payload, spec.seeded)) . Left $
          "the index " <> show spec.name <> " of the folder has a smaller fingerprint, or another payload or seeding"
    forM_ schema.runs $ \spec -> do
      let entries = [entry | entry <- manifest.runs, entry.name == spec.name]
      unless (any (\entry -> entry.tier == Base) entries) (Left ("the run " <> show spec.name <> " has no base tier"))
      forM_ entries $ \entry ->
        unless (entry.keySize == spec.keySize) (Left ("the run " <> show spec.name <> " of the folder has keys of another size"))
  where
    same :: (Ord a, Show a) => String -> [a] -> [a] -> Either String ()
    same what wanted found =
      unless (sort wanted == sort found) . Left $
        "the " <> what <> " of the folder are " <> show (sort found) <> ", and those of the schema " <> show (sort wanted)

-- | Makes an empty folder: an empty file for each table, then the
-- manifest of generation 0 with a new seed and no step, whose durable
-- write commits it. The manifest, or why a name cannot be a file.
createEmpty :: FilePath -> Schema -> Options -> IO (Either String Manifest)
createEmpty folder schema options = do
  seed <- newSeed
  case build seed of
    Left why -> pure (Left why)
    Right (manifest, files) -> do
      forM_ files $ \(name, bytes) -> BS.writeFile (folder </> fileNameText name) bytes
      syncTogether folder (map (fileNameText . fst) files)
      case encodeManifest manifest of
        Left why -> pure (Left why)
        Right bytes -> Right manifest <$ writeDurably (folder </> manifestName) bytes
  where
    build seed = do
      arrays <- forM schema.arrays $ \spec -> do
        file <- named spec.name ".arr"
        pure (ArrayEntry {name = spec.name, file, recordSize = spec.recordSize, count = 0}, [(file, BS.empty)])
      slots <- forM schema.slots $ \spec -> do
        file <- named spec.name ".slt"
        pure (SlotsEntry {name = spec.name, file, recordSize = spec.recordSize, stampSize = spec.stampSize, count = 0, bound = 0}, [(file, BS.empty)])
      indexes <- forM schema.indexes $ \spec -> do
        file <- named spec.name ".0.idx"
        directory <- named spec.name ".0.dir"
        let layout = layoutFor [] 0 spec.payload (if spec.seeded then Seeded seed else AsIs)
        (bytes, built) <- buildIndex layout BS.empty
        pure
          ( IndexEntry {name = spec.name, tier = Base, file, directory, bucketBits = layout.bucketBits, fingerprint = layout.fingerprintSize, payload = spec.payload, count = 0, checksum = checksumBytes bytes, directoryChecksum = checksumBytes (directoryBytes built), seeded = spec.seeded},
            [(file, bytes), (directory, directoryBytes built)]
          )
      runs <- forM schema.runs $ \spec -> do
        file <- named spec.name ".0.run"
        keys <- named spec.name ".0.keys"
        pure
          ( RunEntry {name = spec.name, tier = Base, file, keys, keySize = spec.keySize, count = 0, checksum = checksumBytes BS.empty, keysChecksum = checksumBytes BS.empty},
            [(file, BS.empty), (keys, BS.empty)]
          )
      pure
        ( Manifest
            { generation = 0,
              seed,
              keep = options.keep,
              step = Nothing,
              arrays = map fst arrays,
              slots = map fst slots,
              indexes = map fst indexes,
              runs = map fst runs,
              tags = []
            },
          concatMap snd arrays <> concatMap snd slots <> concatMap snd indexes <> concatMap snd runs
        )
    named :: Name -> String -> Either String FileName
    named name suffix = maybe (Left ("no file can be named after " <> show name)) Right (fileName (BC.unpack name <> suffix))

-- | Takes a folder back to its manifest (the head of the module): the
-- fills of the undo list that the bounds hide and the slots past the
-- counts, the records of the arrays past their counts, the files that
-- the manifest does not name, then the undo list. The folder is synced
-- first: a process may have died between the rename that made this
-- manifest and its sync, and a loss of power could then bring back the
-- manifest before, whose files must not be gone.
recover :: FilePath -> Manifest -> IO (Either String ())
recover folder manifest =
  try @IOException steps >>= \case
    Left e -> pure (Left (show e))
    Right result -> pure result
  where
    pathOf name = folder </> fileNameText name
    steps = do
      syncFolder folder
      readUndo (folder </> undoName) >>= \case
        Left why -> pure (Left why)
        Right undo -> do
          let named name = maybe [] (\list -> concat [slots | (table, slots) <- list.filled, table == name]) undo
          backs <- forM manifest.slots $ \entry -> case slotShape entry.recordSize entry.stampSize of
            Left why -> pure (Left why)
            Right shape -> fmap (const ()) <$> takeBack (pathOf entry.file) shape entry.count entry.bound (named entry.name)
          cuts <- forM manifest.arrays $ \entry -> cutTo (pathOf entry.file) (fromIntegral entry.count * entry.recordSize)
          case sequence_ backs >> sequence_ cuts of
            Left why -> pure (Left why)
            Right () -> do
              let names = map fileNameText (namedFiles manifest)
              removeUnnamed folder isOurs (pure (Just names)) names
              removeDurably (folder </> undoName)
              pure (Right ())
    cutTo path bytes = do
      size <- fromIntegral . fileSize <$> getFileStatus path
      case compare size bytes of
        LT -> pure (Left (path <> ": " <> show size <> " bytes, fewer than the " <> show bytes <> " of the counts of the manifest"))
        GT -> Right () <$ (setFileSize path (fromIntegral bytes) >> syncFile path)
        EQ -> pure (Right ())
