{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Settle
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The upkeep of an open folder: the fold, which writes the oldest steps
-- of the layer to the files, and the join, which merges the recent tier
-- of a table into its base tier. 'maintain' does one of them, when it is
-- due.
--
-- == When
--
-- A fold is due when the layer holds @keep + foldEvery@ steps: it writes
-- the oldest, so that @keep@ steps stay. Otherwise a join is due for the
-- first index or run, in the order of the manifest, whose recent tier
-- holds more than @joinAbove@ bytes. A join runs after a fold, never
-- beside it: one call does one of them.
--
-- == How
--
-- One call holds the handle's @upkeep@ lock from start to end, so a
-- second call and 'Sediment.Handle.close' wait for it. It takes the
-- writer three times, briefly, and pushes and rollbacks go on between:
--
-- 1. The plan, under the writer: what is due, and a view of the files
--    and the layer, retained until the end. For a fold, the newest step
--    that it writes: a rollback below it is @TooDeep@ from now on.
-- 2. The files, without the writer. A folder that an earlier fold left
--    with an undo list is first taken back to its manifest
--    ('Sediment.Handle.recover'). A fold then (1) writes the undo list
--    of its fills, whole, to the drive; (2) appends to the arrays and
--    grows the slots, each synced; (3) fills slots in place, then syncs
--    them; (4) writes the new recent tier of each run and index that the
--    steps touch, then syncs them and the folder. A join writes the new
--    base tier of one table, and syncs it. Both then open the new files,
--    and (5) write the new manifest, of the next generation, to
--    @manifest.new@, sync it, rename it to @manifest@ and sync the
--    folder: the rename is the commit.
-- 3. The swap, under the writer: the new files, with the layer published
--    now less the steps folded, in one step ('Sediment.Handle.publish').
--    Then (6) the undo list and the files that the new manifest does not
--    name are deleted. A view that holds the old files reads them until
--    it lets go: a deleted file stays readable through its descriptor.
--
-- Before it writes anything, the second step sums each old file that it
-- makes a new one from, and compares the checksum with the one of the
-- manifest ("Sediment.Verify"): a fold, the recent tiers of the indexes
-- and the runs that its steps touch; a join, both tiers of its table. New
-- files made from damaged bytes would have good checksums, and the damage
-- would no longer show. It sums what it then reads, not what is at the
-- path now, which can be another file: the records, through the open file;
-- the tables (@.dir@, @.keys@), as they are in memory since the folder was
-- opened or the tier written. So each file of records is read twice, and
-- the second read, the one that makes the new file, is __not checked__:
-- damage that comes between the two is not found. This is accepted.
--
-- When a checksum differs, the call gives 'FileDamaged', which names the
-- file. The folder, its manifest and the views stay as they were, and
-- reads go on, but the data must be built again. Nothing remembers the
-- damage: each later call sums the files again, up to the damaged one. So
-- the caller stops calling 'maintain' after a 'FileDamaged'.
--
-- Any other failure before the commit, an error of the drive while a file
-- is summed too, leaves the old manifest and its files: the call gives it
-- as a t'FoldFailure', and the next call tries again, from the files that
-- the manifest names. After the commit, the new files are published
-- whatever happens; a failure of the deletes is left to the next call or
-- to the next 'Sediment.Handle.open'.
--
-- A call that is due first reads the generation of the manifest on the
-- drive. If it is not the handle's, a commit went through that the handle
-- does not know of: the files are ahead of it, and to take them back to
-- the handle's manifest would cut records that the drive's manifest
-- names. The handle then refuses upkeep until it is opened again. Pushes
-- and reads go on.
--
-- == The tiers
--
-- A run's recent tier holds one record for each key: its value is the
-- values of the tier before and of the steps, combined with the run's
-- @combine@, older first. An empty value stays: it hides the key in the
-- base. The join combines the base value and the recent value of each
-- key, and drops the keys that are gone: those whose values, combined
-- from an empty value as a read does, give an empty value.
--
-- A fold and a join run in a server that answers requests, so they take
-- little memory, and as much for a tier of 100 GB as for one of 1 MB
-- (but for the tables of first keys, which are in memory anyway). A tier
-- of a run is made in __parts__ of 16 MiB: a block starts at each, so
-- their size shows in the table. Each part is made in __pieces__ of
-- 'pieceSize': only one piece of each tier is read, merged and written at
-- a time. A record, or the records of one key, longer than that are one
-- piece. An index tier is made by ranges of buckets of about that size.
--
-- An index tier is rebuilt from the records of the tiers before and the
-- new entries, each time with the bucket bits that its count of records
-- needs ('Sediment.HashIndex.layoutFor'), so the buckets of an index that
-- grows from nothing stay as full as those of one that is built whole.
-- The files of the tiers before are only read, and their bits stay: a
-- view of them, or the manifest before after a crash, reads them as they
-- are.
module Sediment.Settle
  ( -- * Upkeep
    maintain,

    -- * For tests
    Drive (..),
    Effect (..),
    maintainWith,
    joinTiers,
    foldTier,
    pieceSize,
  )
where

import Control.Concurrent.MVar (withMVar)
import Control.Exception (Exception, IOException, SomeException, evaluate, finally, fromException, mask, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Bifunctor qualified as Bifunctor
import Data.Bits (shiftL, shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word64)
import GHC.Records (HasField)
import Sediment.Array (replaceEnd)
import Sediment.Checksum (Checksum, checksumBytes, checksumOf, sumsOf)
import Sediment.Drive (removeDurably, syncFile, syncFolder, syncTogether, temporaryOf)
import Sediment.File (File (..))
import Sediment.Fold (removeUnnamed)
import Sediment.Handle hiding (count)
import Sediment.HashIndex (Directory (..), HashIndex (..), HashLayout (..), KeyCut (..), bucketOfRecord, bucketRecords, buildPart, directoryBytes, directoryOf, indexSize, knownBits, layoutFor, recordOf)
import Sediment.Join (Defect (..), Sorted (..), placesOf, readSpan, spans)
import Sediment.Manifest (FileName, fileNameText)
import Sediment.Manifest.Typed (ArrayEntry (..), IndexEntry (..), Manifest (..), RunEntry (..), SlotsEntry (..), Tier (..), decodeManifest, encodeManifest, namedFiles)
import Sediment.Names (indexFiles, runFiles)
import Sediment.Recent (Floor (..), Taken (..), held, takeOldest)
import Sediment.Run (Filling, FirstKeys, Span (..), addRecord, concatKeys, cutKeyed, cutsOf, firstKeys, keysEnd, noRecords, storedKeys)
import Sediment.RunRecord (runRecord, runRecordAt, runRecordSize)
import Sediment.Schema
import Sediment.Slots (FillStep (..), TableFills (..), encodeUndo, fillSteps, growSlots, runFillStep, slotShape)
import Sediment.Verify (Damaged, VerifyFailure (..), compared, showVerifyFailure)
import System.Directory (doesFileExist, renameFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), withBinaryFile)

-- * The drive

-- | What a fold or a join does to the folder, one effect at a time, as
-- its drive sees it.
data Effect
  = -- | writes these files, not yet to the drive
    Writes [FilePath]
  | -- | writes these files and has the system write them to the drive
    WritesSynced [FilePath]
  | -- | has the system write these files, and the folder, to the drive
    Syncs [FilePath]
  | -- | renames a file over another, then syncs the folder
    Renames FilePath FilePath
  | -- | deletes these files
    Removes [FilePath]
  deriving (Eq, Show)

-- | How a fold or a join touches the folder: each effect goes through
-- @perform@, which a test uses to stop it, as a crash would; and the
-- bytes of a part of a run's tier, at which a block starts. What is in
-- memory at a time is a piece ('pieceSize'), or a part if it is smaller.
data Drive = Drive
  { perform :: forall a. Effect -> IO a -> IO a,
    partSize :: Int
  }

-- | Does an effect through a drive.
act :: Drive -> Effect -> IO a -> IO a
act Drive {perform} = perform

-- | The drive of 'maintain': each effect as it is, and parts of 16 MiB.
realDrive :: Drive
realDrive = Drive {perform = \_ action -> action, partSize = 16 * 1024 * 1024}

-- | The most bytes of a tier that a fold or a join reads, and writes, at
-- a time, give or take a block: 256 KiB. The records of a piece are
-- values of the heap while they are merged, with some hundred bytes
-- around each, so a piece of small records takes several times its size.
pieceSize :: Int
pieceSize = 256 * 1024

-- * Upkeep

-- | Does what is due: a fold, else a join, else nothing (the head of the
-- module). A failure before the commit is given, and leaves the folder
-- as its manifest says. Throws on a closed handle.
maintain :: Sediment -> IO (Either FoldFailure Maintained)
maintain = maintainWith realDrive

-- | What is due.
data Job
  = -- | so many of the oldest steps, and what they hold
    FoldJob !Int !Taken
  | -- | the index of a name
    JoinIndex !Name
  | -- | the run of a name
    JoinRun !Name

-- | 'maintain' with a drive.
maintainWith :: Drive -> Sediment -> IO (Either FoldFailure Maintained)
maintainWith drive sediment = withMVar sediment.upkeep $ \() -> mask $ \restore -> do
  due <- withWriter sediment (plan sediment)
  case due of
    Left failure -> pure (Left failure)
    Right Nothing -> pure (Right Idle)
    Right (Just (view, job)) -> (`finally` release view) $ do
      checked <- restore (attempt (firstDamaged (sourcesOf sediment.folder view job))) `onException` unfold
      case checked of
        Left why -> Left (FoldFailure why) <$ unfold
        Right (Just damaged) -> Left (FileDamaged (showVerifyFailure (DamagedFiles [damaged]))) <$ unfold
        Right Nothing -> Bifunctor.first FoldFailure <$> write restore view job
  where
    -- The files, their commit and the swap
    write :: (forall a. IO a -> IO a) -> View -> Job -> IO (Either String Maintained)
    write restore view job = do
      committed <- newIORef False
      pending <- newIORef Nothing
      outcome <- try @SomeException (restore (writeFiles drive sediment view job committed pending))
      done <- readIORef committed
      if not done
        then do
          (readIORef pending >>= mapM_ closeOpened) `finally` unfold
          case outcome of
            Right (Left why) -> pure (Left why)
            Right (Right ()) -> pure (Left "the fold ended before its commit")
            Left e -> throwIO e
        else do
          -- Committed: the new files are published, whatever came after
          -- the rename
          swapped <- readIORef pending >>= maybe (pure (Left "the new files were not opened")) (swap job)
          case (swapped, outcome) of
            (Left why, _) -> pure (Left why)
            (Right maintained, Right (Right ())) -> do
              _ <- try @IOException (cleanUp drive sediment.folder)
              pure (Right maintained)
            (Right _, Right (Left why)) -> pure (Left ("committed and published, then: " <> why))
            (Right _, Left e) -> throwIO e
    -- Before the commit: rollbacks are free again. Neither this nor the
    -- swap is stopped by a kill while it waits for the writer, who is brief
    unfold = uninterruptibleMask_ (withWriter sediment (\writer -> pure (writer {folding = Nothing}, ())))
    swap job new = uninterruptibleMask_ . withWriter sediment $ \writer -> do
      now <- publishedNow sediment
      case job of
        FoldJob n taken -> case takeOldest n now.layer of
          Just (again, rest)
            | again.steps == taken.steps -> do
                publish sediment writer Published {opened = new, layer = rest}
                pure (writer {folding = Nothing}, Right (Folded n))
          _ -> do
            let why = "the layer no longer holds the steps that the fold wrote"
            closeOpened new
            pure (writer {stuck = Just why}, Left why)
        JoinIndex name -> joined writer now new name
        JoinRun name -> joined writer now new name
    joined writer now new name = do
      publish sediment writer Published {opened = new, layer = now.layer}
      pure (writer, Right (Joined name))

-- | What is due, under the writer, and a view of what is published now,
-- retained; for a fold, its newest step goes in @folding@.
plan :: Sediment -> Writer -> IO (Writer, Either FoldFailure (Maybe (View, Job)))
plan sediment writer = case writer.stuck of
  Just why -> pure (writer, Left (ahead why))
  Nothing -> do
    now <- publishedNow sediment
    let options = sediment.options
        steps = held now.layer
    if steps >= options.keep + options.foldEvery
      then case takeOldest (steps - options.keep) now.layer of
        Nothing -> pure (writer, Left (FoldFailure "the layer gave no steps to fold"))
        Just (taken, _) -> whenLevel now $ do
          view <- current sediment
          pure (writer {folding = taken.to.step}, Right (Just (view, FoldJob (steps - options.keep) taken)))
      else case joinDue options.joinAbove now.opened.manifest of
        Nothing -> pure (writer, Right Nothing)
        Just job -> whenLevel now $ do
          view <- current sediment
          pure (writer, Right (Just (view, job)))
  where
    ahead why = FoldFailure ("the files are ahead of the handle; open the folder again: " <> why)
    -- Only when the manifest on the drive is the handle's
    whenLevel now action =
      try @IOException (BS.readFile (sediment.folder </> manifestName)) >>= \case
        Left e -> pure (writer, Left (FoldFailure (show e)))
        Right bytes -> case decodeManifest bytes of
          Left why -> pure (writer, Left (FoldFailure ("the manifest on the drive: " <> show why)))
          Right manifest
            | manifest.generation == now.opened.manifest.generation -> action
            | otherwise -> do
                let why = "the manifest on the drive is of generation " <> show manifest.generation <> ", the handle's of " <> show now.opened.manifest.generation
                pure (writer {stuck = Just why}, Left (ahead why))

-- | The first table whose recent tier holds more bytes than so many.
joinDue :: (Integral a) => a -> Manifest -> Maybe Job
joinDue above manifest =
  listToMaybe $
    [JoinIndex entry.name | entry <- manifest.indexes, entry.tier == Recent, toInteger entry.count * toInteger (entry.fingerprint + entry.payload) > toInteger above]
      <> [JoinRun entry.name | entry <- manifest.runs, entry.tier == Recent, toInteger entry.count > toInteger above]

-- | The old files that a job makes new ones from: the path of each, its
-- checksum in the manifest, and the checksum of what the job reads: the
-- records through the open file, the table as it is in memory.
sourcesOf :: FilePath -> View -> Job -> [(FilePath, Checksum, IO Checksum)]
sourcesOf folder view = \case
  FoldJob _ taken ->
    concat $
      [indexSums tier | name <- tableNames [e.name | e <- manifest.indexes], touched name taken.entries, tier@(entry, _) <- indexTiers name, entry.tier == Recent]
        <> [runSums tier | name <- tableNames [e.name | e <- manifest.runs], touched name taken.records, tier@(entry, _) <- runTiers name, entry.tier == Recent]
  JoinIndex name -> concatMap indexSums (indexTiers name)
  JoinRun name -> concatMap runSums (runTiers name)
  where
    manifest = view.opened.manifest
    touched name = not . null . Map.findWithDefault [] name
    indexTiers name = tiersOf name manifest.indexes view.opened.indexes
    runTiers name = tiersOf name manifest.runs view.opened.runs
    pathOf name = folder </> fileNameText name
    indexSums :: (IndexEntry, HashIndex) -> [(FilePath, Checksum, IO Checksum)]
    indexSums (entry, index) =
      [ (pathOf entry.file, entry.checksum, checksumOf index.file),
        (pathOf entry.directory, entry.directoryChecksum, evaluate (checksumBytes (directoryBytes index.directory)))
      ]
    runSums :: (RunEntry, RunFile) -> [(FilePath, Checksum, IO Checksum)]
    runSums (entry, run) =
      [ (pathOf entry.file, entry.checksum, checksumOf run.file),
        (pathOf entry.keys, entry.keysChecksum, evaluate (checksumBytes (storedKeys run.keys)))
      ]

-- | The first of these files whose checksum is not the one it must have,
-- summed one after the other.
firstDamaged :: [(FilePath, Checksum, IO Checksum)] -> IO (Maybe Damaged)
firstDamaged = \case
  [] -> pure Nothing
  (path, checksum, sums) : rest -> compared path checksum sums >>= maybe (firstDamaged rest) (pure . Just)

-- | Writes the files of a job, up to the commit, and opens them: the new
-- files go in @pending@ once open, and @committed@ is set at the rename.
writeFiles :: Drive -> Sediment -> View -> Job -> IORef Bool -> IORef (Maybe Opened) -> IO (Either String ())
writeFiles drive sediment view job committed pending = attempt $ do
  let folder = sediment.folder
      old = view.opened.manifest
  there <- doesFileExist (folder </> undoName)
  when there $
    recover folder old >>= orFail . either (Left . ("the undo list of an earlier fold: " <>)) Right
  (manifest, written) <-
    orFail =<< case job of
      FoldJob _ fold -> foldFiles drive sediment view fold
      JoinIndex name -> joinIndex drive sediment view name
      JoinRun name -> joinRun drive sediment view name
  orFail (checkNames old written)
  bytes <- orFail (encodeManifest manifest)
  act drive (Syncs (map (folder </>) written)) (syncTogether folder written)
  -- Masked: a kill between the two would lose the open files
  mask_ $ openFiles folder (Just view.opened) manifest >>= orFail >>= writeIORef pending . Just
  durably drive folder (folder </> manifestName) bytes (writeIORef committed True)

-- | Refuses new files that the manifest before names: the new
-- generation is above every generation that it names.
checkNames :: Manifest -> [FilePath] -> Either String ()
checkNames old written =
  case [name | name <- written, name `elem` map fileNameText (namedFiles old)] of
    name : _ -> Left ("the fold would write " <> name <> ", which the manifest before names")
    [] -> Right ()

-- | Writes a file whole or not at all: to its temporary name, synced,
-- then renamed over it, with the folder synced. The action runs right
-- after the rename, and no kill comes between the two: it notes that the
-- file is there.
durably :: Drive -> FilePath -> FilePath -> ByteString -> IO () -> IO ()
durably drive folder path bytes renamed = do
  let temporary = temporaryOf path
  act drive (Writes [temporary]) (BS.writeFile temporary bytes)
  act drive (Syncs [temporary]) (syncFile temporary)
  act drive (Renames temporary path) (mask_ (renameFile temporary path >> renamed) >> syncFolder folder)

-- | Deletes the undo list and the files that the manifest on the drive
-- does not name.
cleanUp :: Drive -> FilePath -> IO ()
cleanUp drive folder = do
  let undo = folder </> undoName
  manifest <- BS.readFile (folder </> manifestName) >>= either (throwIO . userError . show) pure . decodeManifest
  let names = map fileNameText (namedFiles manifest)
  there <- doesFileExist undo
  when there (act drive (Removes [undo]) (removeDurably undo))
  act drive (Removes []) (removeUnnamed folder isOurs (pure (Just names)) names)

-- * The fold

-- | The files of a fold, up to its manifest: the new manifest, and the
-- names of the new tiers, which are still to be synced.
foldFiles :: Drive -> Sediment -> View -> Taken -> IO (Either String (Manifest, [FilePath]))
foldFiles drive sediment view taken = do
  let folder = sediment.folder
      old = view.opened.manifest
      generation = old.generation + 1
      pathOf name = folder </> fileNameText name
      fillsOf name = Map.findWithDefault [] name taken.fills
      boundOf entry = Map.findWithDefault entry.bound entry.name taken.to.bounds
  attempt $ do
    tables <- forM old.slots $ \entry -> do
      shape <- orFail (slotShape entry.recordSize entry.stampSize)
      pure TableFills {name = entry.name, path = pathOf entry.file, shape, bound = entry.bound, boundAfter = boundOf entry, fills = fillsOf entry.name}
    steps <- orFail (fillSteps (folder </> undoName) generation tables)
    -- (1) the undo list
    forM_ [undo | WriteUndo _ undo <- steps] $ \undo -> durably drive folder (folder </> undoName) (encodeUndo undo) (pure ())
    -- (2) the arrays and the new slots
    arrays <- forM old.arrays $ \entry -> do
      let bytes = Map.findWithDefault BS.empty entry.name taken.appended
          count = Map.findWithDefault entry.count entry.name taken.to.counts
      when (fromIntegral (count - entry.count) * entry.recordSize /= BS.length bytes) . orFail . Left $
        "the array " <> BC.unpack entry.name <> " is given bytes that are not its new records"
      unless (BS.null bytes) $
        act drive (WritesSynced [pathOf entry.file]) (replaceEnd (pathOf entry.file) (fromIntegral entry.count * entry.recordSize) bytes)
      pure ArrayEntry {name = entry.name, file = entry.file, recordSize = entry.recordSize, count}
    slots <- forM (zip old.slots tables) $ \(entry, table) -> do
      let count = Map.findWithDefault entry.count entry.name taken.to.slotCounts
          bound = boundOf entry
      when (count < entry.count) . orFail . Left $ "the slots " <> BC.unpack entry.name <> " would shrink"
      when (count > entry.count) $
        act drive (WritesSynced [table.path]) (growSlots table.path table.shape entry.count (count - entry.count)) >>= orFail
      pure SlotsEntry {name = entry.name, file = entry.file, recordSize = entry.recordSize, stampSize = entry.stampSize, count, bound}
    -- (3) the fills, then their sync
    forM_ steps $ \case
      WriteUndo _ _ -> pure ()
      step@(Fill path _ _) -> act drive (Writes [path]) (runFillStep step)
      Sync paths -> unless (null paths) (act drive (Syncs paths) (mapM_ syncFile paths))
    -- (4) the recent tiers
    (indexes, indexFiles') <- fmap unzip . forM (tableNames [entry.name | entry <- old.indexes]) $ \name ->
      case Map.findWithDefault [] name taken.entries of
        [] -> pure (entriesOf name old.indexes, [])
        entries -> do
          let tiers' = tiersOf name old.indexes view.opened.indexes
          (entry, written) <- foldIndex drive folder old generation name tiers' entries
          pure (keepBase name old.indexes <> [entry], written)
    (runs, runFiles') <- fmap unzip . forM (tableNames [entry.name | entry <- old.runs]) $ \name ->
      case Map.findWithDefault [] name taken.records of
        [] -> pure (entriesOf name old.runs, [])
        records -> do
          spec <- runSpecOf sediment name
          let tiers' = tiersOf name old.runs view.opened.runs
              before = [Sorted {keys = run.keys, file = run.file} | (entry, run) <- tiers', entry.tier == Recent]
          (files, table) <- writeRun drive folder generation name $ \handle ->
            foldTier (BS.hPut handle) spec drive.partSize (listToMaybe before) records
          pure (keepBase name old.runs <> [runEntry name Recent spec files table], [fileNameText (fst files), fileNameText (snd files)])
    let manifest =
          Manifest
            { generation,
              seed = old.seed,
              keep = old.keep,
              step = (\stepId -> (stepId.height, stepId.hash)) <$> taken.to.step,
              arrays,
              slots,
              indexes = concat indexes,
              runs = concat runs,
              tags = Map.toList (Map.union taken.tags (Map.fromList old.tags))
            }
    pure (manifest, concat indexFiles' <> concat runFiles')
  where
    keepBase name = filter (\entry -> entry.name == name && entry.tier == Base)

-- | The new recent tier of an index from its recent tier before, if any,
-- and the entries of a fold: its entry and the names of its files.
foldIndex :: Drive -> FilePath -> Manifest -> Word64 -> Name -> [(IndexEntry, HashIndex)] -> [(ByteString, ByteString)] -> IO (IndexEntry, [FilePath])
foldIndex drive folder old generation name tiers' entries = do
  let recent = [(entry, index) | (entry, index) <- tiers', entry.tier == Recent, entry.count > 0]
      template = case tiers' of
        (entry, _) : _ -> entry
        [] -> error "Sediment: an index with no base tier"
      total = length entries + sum [fromIntegral entry.count | (entry, _) <- recent]
      layout = layoutFor [index.directory.layout | (_, index) <- recent] total template.payload (if template.seeded then Seeded old.seed else AsIs)
  records <- orFail (mapM (uncurry (recordOf layout)) entries)
  (file, directory) <- orFail (indexFiles name generation)
  count <- writeIndex drive folder file directory layout (map snd recent) records
  (checksum, directoryChecksum) <- sumsOf (folder </> fileNameText file) (folder </> fileNameText directory)
  pure
    ( IndexEntry {name, tier = Recent, file, directory, bucketBits = layout.bucketBits, fingerprint = layout.fingerprintSize, payload = template.payload, count, checksum, directoryChecksum, seeded = template.seeded},
      [fileNameText file, fileNameText directory]
    )

-- * The join

-- | The files of the join of an index: the new manifest, and the names
-- of the new base tier.
joinIndex :: Drive -> Sediment -> View -> Name -> IO (Either String (Manifest, [FilePath]))
joinIndex drive sediment view name = attempt $ do
  let old = view.opened.manifest
      generation = old.generation + 1
      tiers' = tiersOf name old.indexes view.opened.indexes
      sources = [(entry, index) | (entry, index) <- tiers', entry.count > 0]
      template = case tiers' of
        (entry, _) : _ -> entry
        [] -> error "Sediment: an index with no base tier"
      total = sum [fromIntegral entry.count | (entry, _) <- sources]
      layout = layoutFor [index.directory.layout | (_, index) <- sources] total template.payload (if template.seeded then Seeded old.seed else AsIs)
  (file, directory) <- orFail (indexFiles name generation)
  count <- writeIndex drive sediment.folder file directory layout (map snd sources) []
  (checksum, directoryChecksum) <- sumsOf (sediment.folder </> fileNameText file) (sediment.folder </> fileNameText directory)
  let entry = IndexEntry {name, tier = Base, file, directory, bucketBits = layout.bucketBits, fingerprint = layout.fingerprintSize, payload = template.payload, count, checksum, directoryChecksum, seeded = template.seeded}
      indexes = concat [if other == name then [entry] else entriesOf other old.indexes | other <- tableNames [e.name | e <- old.indexes]]
  pure (retabled old generation indexes old.runs, [fileNameText file, fileNameText directory])

-- | The files of the join of a run: the new manifest, and the names of
-- the new base tier.
joinRun :: Drive -> Sediment -> View -> Name -> IO (Either String (Manifest, [FilePath]))
joinRun drive sediment view name = attempt $ do
  let old = view.opened.manifest
      generation = old.generation + 1
      tiers' = tiersOf name old.runs view.opened.runs
  spec <- runSpecOf sediment name
  let sortedOf tier = listToMaybe [Sorted {keys = run.keys, file = run.file} | (entry, run) <- tiers', entry.tier == tier]
  base <- maybe (orFail (Left ("the run " <> BC.unpack name <> " has no base tier"))) pure (sortedOf Base)
  (files, table) <- writeRun drive sediment.folder generation name $ \handle ->
    joinTiers (BS.hPut handle) spec drive.partSize base (sortedOf Recent)
  let entry = runEntry name Base spec files table
      runs = concat [if other == name then [entry] else entriesOf other old.runs | other <- tableNames [e.name | e <- old.runs]]
  pure (retabled old generation old.indexes runs, [fileNameText (fst files), fileNameText (snd files)])

-- | A manifest of a join: the one before, of a new generation, with new
-- tiers.
retabled :: Manifest -> Word64 -> [IndexEntry] -> [RunEntry] -> Manifest
retabled old generation indexes runs =
  Manifest
    { generation,
      seed = old.seed,
      keep = old.keep,
      step = old.step,
      arrays = old.arrays,
      slots = old.slots,
      indexes,
      runs,
      tags = old.tags
    }

-- * Runs

-- | What a new tier of a run is: its table, and the checksums of its two
-- files.
data NewRun = NewRun
  { table :: !FirstKeys,
    checksum :: !Checksum,
    keysChecksum :: !Checksum
  }

-- | Writes the files of a tier of a run: its records, by an action that
-- gives their table, then the table. Gives the files, and the table with
-- their checksums.
writeRun :: Drive -> FilePath -> Word64 -> Name -> (Handle -> IO FirstKeys) -> IO ((FileName, FileName), NewRun)
writeRun drive folder generation name write = do
  (file, keys) <- orFail (runFiles name generation)
  let path = folder </> fileNameText file
      keysPath = folder </> fileNameText keys
  table <- act drive (Writes [path, keysPath]) $ do
    table <- withBinaryFile path WriteMode write
    BS.writeFile keysPath (storedKeys table)
    pure table
  (checksum, keysChecksum) <- sumsOf path keysPath
  pure ((file, keys), NewRun {table, checksum, keysChecksum})

-- | Writes a recent tier of a run: the tier before, if any, with the
-- records of a fold put in, each key's values combined, older first.
-- Gives its table. A block starts at each part of at least so many bytes
-- of the tier before. The records of the fold are in memory already.
foldTier ::
  -- | writes the next bytes of the new tier
  (ByteString -> IO ()) ->
  RunSpec ->
  -- | the least bytes of a part
  Int ->
  -- | the tier before
  Maybe Sorted ->
  -- | the records of the fold, in key order
  [(ByteString, ByteString)] ->
  IO FirstKeys
foldTier write spec partBytes before records =
  writeParts write spec.keySize $ case before of
    Nothing -> [pure [pure (mergeRecords spec False [] records)]]
    Just old ->
      let cuts = cutsOf old.keys partBytes
          keys = map snd cuts
          places = spans (0 : map fst cuts <> [keysEnd old.keys])
       in zipWith3 (partOf old) places (cutKeyed snd keys (pieceCuts partBytes old)) (cutKeyed fst keys records)
  where
    partOf old part cuts news =
      let places = spans (part.offset : map fst cuts <> [part.offset + part.size])
       in pure (zipWith (piece old) places (cutKeyed fst (map snd cuts) news))
    piece old place news = do
      bytes <- readSpan (Just old) place
      if null news
        then pure [bytes]
        else do
          olds <- orFail (decodeRecords spec.keySize bytes)
          pure (mergeRecords spec False olds news)

-- | Writes the join of the base and the recent tier of a run, and gives
-- its table. A block starts at each part of at least so many bytes of the
-- base; a part with no recent record is copied as it is. A part is cut
-- into pieces at the keys that cut either tier into pieces, so that one
-- piece of each tier at most is in memory, however many recent records
-- fall in one part of the base.
joinTiers ::
  -- | writes the next bytes of the new base
  (ByteString -> IO ()) ->
  RunSpec ->
  -- | the least bytes of a part
  Int ->
  -- | the base
  Sorted ->
  -- | the recent tier
  Maybe Sorted ->
  IO FirstKeys
joinTiers write spec partBytes base recent = do
  let keys = map snd (cutsOf base.keys partBytes)
      cutsIn = cutKeyed id keys . map snd . pieceCuts partBytes
      cuts = zipWith (\olds news -> List.sort (olds <> news)) (cutsIn base) (maybe (repeat []) cutsIn recent)
  olds <- spans <$> placesIn (Just base) keys
  news <- spans <$> placesIn recent keys
  writeParts write spec.keySize (zipWith3 partOf cuts olds news)
  where
    placesIn = placesOf spec.keySize (runRecordSize spec.keySize)
    partOf cuts old new = zipWith (piece (new.size > 0)) <$> within (Just base) old cuts <*> within recent new cuts
    -- A part of a tier, cut at these keys
    within tier part cuts = do
      places <- placesIn tier cuts
      pure (spans ([part.offset] <> take (length cuts) (drop 1 places) <> [part.offset + part.size]))
    piece changed old new = do
      olds <- readSpan (Just base) old
      news <- readSpan recent new
      if changed
        then orFail (mergeRecords spec True <$> decodeRecords spec.keySize olds <*> decodeRecords spec.keySize news)
        else pure [olds]

-- | Where a tier is cut into the pieces of its parts of so many bytes:
-- the offset and the first key of each piece but the first.
pieceCuts :: Int -> Sorted -> [(Int, ByteString)]
pieceCuts partBytes tier = cutsOf tier.keys (min pieceSize partBytes)

-- | Writes a tier of a run by its parts, and gives its table, with a
-- block that starts at each part. A part gives what makes each of its
-- pieces: one is made, and written, before the next. A piece is whole
-- records, in strings of one or more.
writeParts :: (ByteString -> IO ()) -> Int -> [IO [IO [ByteString]]] -> IO FirstKeys
writeParts write keySize parts = do
  tables <- forM parts $ \part -> part >>= foldM piece (noRecords keySize) >>= orFail . firstKeys >>= evaluate
  orFail (concatKeys keySize tables)
  where
    piece filling make = foldM add filling . gathered =<< make
    add filling bytes = write bytes >> orFail (addRecords keySize bytes filling)

-- | Strings joined into longer ones, each of at least 'pieceSize' but the
-- last: the records of a fold can be many more than a piece.
gathered :: [ByteString] -> [ByteString]
gathered = go [] 0
  where
    go strings size = \case
      [] -> [BS.concat (reverse strings) | not (null strings)]
      bytes : rest
        | size + BS.length bytes >= pieceSize -> BS.concat (reverse (bytes : strings)) : go [] 0 rest
        | otherwise -> go (bytes : strings) (size + BS.length bytes) rest

-- | Old and new records of a run, each in key order, as one: each key's
-- values combined, older first; the keys that are gone dropped when asked
-- (a join), else kept.
mergeRecords :: RunSpec -> Bool -> [(ByteString, ByteString)] -> [(ByteString, ByteString)] -> [ByteString]
mergeRecords spec dropGone olds news =
  [ runRecord key (List.foldl' (spec.combine key) first values)
  | (key, first : values) <- grouped olds news,
    not (dropGone && BS.null (List.foldl' (spec.combine key) BS.empty (first : values)))
  ]
  where
    -- The values of each key, of the old records first, in key order
    grouped [] [] = []
    grouped xs ys =
      let key = minimum (map fst (take 1 xs) <> map fst (take 1 ys))
          (oldOf, xs') = span ((== key) . fst) xs
          (newOf, ys') = span ((== key) . fst) ys
       in (key, map snd oldOf <> map snd newOf) : grouped xs' ys'

-- | The records of the bytes of a tier of a run, in order.
decodeRecords :: Int -> ByteString -> Either String [(ByteString, ByteString)]
decodeRecords keySize bytes = go 0
  where
    go at
      | at >= BS.length bytes = Right []
      | otherwise = do
          (key, value, size) <- runRecordAt keySize bytes at
          ((key, value) :) <$> go (at + size)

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

-- | The entry of a tier of a run.
runEntry :: Name -> Tier -> RunSpec -> (FileName, FileName) -> NewRun -> RunEntry
runEntry name tier spec (file, keys) new = RunEntry {name, tier, file, keys, keySize = spec.keySize, count = fromIntegral (keysEnd new.table), checksum = new.checksum, keysChecksum = new.keysChecksum}

runSpecOf :: Sediment -> Name -> IO RunSpec
runSpecOf sediment name = case [spec | spec <- sediment.schema.runs, spec.name == name] of
  spec : _ -> pure spec
  [] -> orFail (Left ("the run " <> BC.unpack name <> " is not of the schema"))

-- * Indexes

-- | Writes an index tier of a layout, and its directory, from the records
-- of tiers before (of as many bucket bits as the layout, or more) and new
-- records ('recordOf'), a range of buckets at a time
-- ('Sediment.HashIndex.buildPart'). Gives its count of records.
writeIndex :: Drive -> FilePath -> FileName -> FileName -> HashLayout -> [HashIndex] -> [ByteString] -> IO Word64
writeIndex drive folder file directory layout sources news = do
  let path = folder </> fileNameText file
      directoryPath = folder </> fileNameText directory
      buckets = 2 ^ layout.bucketBits :: Int
      total = sum [indexSize source.directory | source <- sources] + sum (map BS.length news)
      parts = max 1 (total `div` max 1 (min pieceSize drive.partSize))
      each = max 1 ((buckets + parts - 1) `div` parts)
      sorted = List.sortOn (BS.take 8) news
  forM_ sources $ \source ->
    when (knownBits source.directory.layout < knownBits layout) . orFail . Left $
      "an index tier that knows " <> show (knownBits source.directory.layout) <> " bits of its keys cannot make one that knows " <> show (knownBits layout)
  act drive (Writes [path, directoryPath]) $ do
    counts <- withBinaryFile path WriteMode $ \handle -> do
      let go from rest counted
            | from >= buckets = pure (reverse counted)
            | otherwise = do
                let to = min buckets (from + each)
                    (here, more) = span ((< to) . bucketOfRecord layout) rest
                olds <- mapM (\source -> recordsOf source from to) sources
                (bytes, part) <- orFail (buildPart layout from to (BS.concat (olds <> here)))
                BS.hPut handle bytes
                go to more (part : counted)
      go 0 sorted []
    built <- orFail (directoryOf layout (VU.concat counts))
    BS.writeFile directoryPath (directoryBytes built)
    pure (fromIntegral (sum (map VU.sum counts)))
  where
    -- The records of a tier in the buckets of the layout from one to
    -- before another, from the buckets of the tier that hold them. With
    -- fewer buckets than the layout, the tier's first and last may hold
    -- others too, which are left out: they are in order
    recordsOf source from to = do
      let shift = source.directory.layout.bucketBits - layout.bucketBits
          (first, past)
            | shift >= 0 = (from `shiftL` shift, to `shiftL` shift)
            | otherwise = (from `shiftR` negate shift, ((to - 1) `shiftR` negate shift) + 1)
          start = source.directory.starts VU.! first
          size = source.directory.starts VU.! past - start
      bytes <- if size == 0 then pure BS.empty else source.file.range start size
      records <- orFail (bucketRecords source.directory first past bytes)
      let size' = 8 + layout.payloadSize
          bucketAt i = bucketOfRecord layout (BS.drop (i * size') records)
          (before, rest) = span ((< from) . bucketAt) [0 .. BS.length records `div` size' - 1]
          here = takeWhile ((< to) . bucketAt) rest
      pure $
        if shift >= 0
          then records
          else BS.take (length here * size') (BS.drop (length before * size') records)

-- * Helpers

-- | The tiers of a table, base first, each with its open file.
tiersOf :: (HasField "name" entry Name, HasField "tier" entry Tier) => Name -> [entry] -> Map.Map Name [file] -> [(entry, file)]
tiersOf name entries files = zip (List.sortOn (\entry -> entry.tier) (entriesOf name entries)) (Map.findWithDefault [] name files)

-- | The entries of a table, in the order of the manifest.
entriesOf :: (HasField "name" entry Name) => Name -> [entry] -> [entry]
entriesOf name = filter (\entry -> entry.name == name)

-- | The names of tables, each once, in their first order.
tableNames :: [Name] -> [Name]
tableNames = List.nub

-- | A failure in the files of a fold, thrown to 'attempt'.
newtype Failed = Failed String
  deriving (Show)

instance Exception Failed

orFail :: Either String a -> IO a
orFail = either (throwIO . Failed) pure

-- | The files of a fold or a join, or why not: a refusal of its own, or
-- a failure of the drive.
attempt :: IO a -> IO (Either String a)
attempt action =
  try @SomeException action >>= \case
    Right value -> pure (Right value)
    Left e
      | Just (Failed why) <- fromException e -> pure (Left why)
      | Just (Defect why) <- fromException e -> pure (Left why)
      | Just (io :: IOException) <- fromException e -> pure (Left (show io))
      | otherwise -> throwIO e
