{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Build
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The first build of a sediment folder, from nothing: the bootstrap of
-- haskoin-store and the first build of haskoin-indexer write every table
-- in bulk, then 'commit' writes the manifest, and the folder opens with
-- the handle like any other.
--
-- == How a build goes
--
-- 1. 'create' takes @writer.lock@ of a folder that holds no table, made
--    if it is not there, and makes the seed of its seeded indexes.
-- 2. The caller writes each table, from as many threads as it likes:
--
--     * an array or a table of slots: the caller writes the file at
--       'pathOf' itself, such as from a kernel in C, and closes it.
--       Empty slots are all @ff@ bytes ("Sediment.Slots").
--     * a sorted run: 'addRun' gives an action that takes its records,
--       in the order of their keys, and one that ends the run.
--       'addRunParts' takes the records in parts, such as the buckets of
--       a build, and has several tasks make and write them at once: for a
--       run of many gigabytes.
--     * a hash index: 'addIndex' takes files of its records, a key and
--       a payload each, in any order.
--
--    The files of a run and of an index never change once written: the
--    manifest holds a checksum of each ("Sediment.Checksum"), which is
--    made of the bytes as they are written. No file is read back.
--
-- 3. 'commit' checks that every table of the schema was built and that
--    each file has the size of its count; has the system write every
--    file and the names of the folder to the drive; and only then
--    writes the manifest, of generation 0, with the step that the tables
--    end at and the tags. Its rename, then the sync of the folder, is
--    the commit. No file that the manifest names is left unsynced.
--
-- A build that stops before the manifest leaves a folder with no
-- manifest. 'create' and the handle both refuse it while it holds records
-- of tables, and change nothing in it: a store that lost its manifest
-- looks the same. The caller, who knows that a build stopped there,
-- deletes the files and builds again. The lock keeps a writer out while a
-- build runs.
--
-- The files are named as in "Sediment.Names": @NAME.arr@, @NAME.slt@,
-- and generation 0 for the others, @NAME.0.idx@ and @NAME.0.dir@,
-- @NAME.0.run@ and @NAME.0.keys@, all of the base tier.
--
-- == A hash index too large for memory
--
-- The records of an index go through its cut first ('recordOf', seeded
-- or not), so the caller cannot know their buckets. 'addIndex' reads the
-- files of the caller once and spreads the cut records over parts by the
-- first bits of their bucket, each part a range of buckets small enough
-- to sort in memory; then sorts each part ('buildPart') and writes it at
-- the end of the index, in the order of the buckets. An index whose cut
-- records fit in one part is built in memory with no file between.
module Sediment.Build
  ( -- * A build
    Builder,
    BuildFailure (..),
    create,
    abandon,
    seedOf,

    -- * The tables
    pathOf,
    addRun,
    addRunParts,
    RunPart (..),
    addIndex,
    addIndexWith,

    -- * The commit
    Finish (..),
    commit,

    -- * The writes of the commit
    Syncs (..),
    driveSyncs,
    commitWith,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (IOException, bracket, finally, mask, onException, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeIndex)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (group, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word64)
import Sediment.Blocks (closeBlockWriter, openBlockWriter, writeBlockRecord)
import Sediment.Checksum (Checksum, addBytes, checksumBytes, checksumSoFar, noBytes)
import Sediment.Drive (removeIfThere, syncFolder, syncTogether, writeDurably)
import Sediment.HashIndex (Directory, HashLayout (..), KeyCut (..), buildIndex, buildPart, directoryBytes, directoryOf, layoutFor, recordOf)
import Sediment.Lock (LockFailure, releaseLock, takeLock)
import Sediment.Manifest (FileName, fileNameText)
import Sediment.Manifest.Typed
  ( ArrayEntry (..),
    Form (..),
    IndexEntry (..),
    Manifest (..),
    RunEntry (..),
    SlotsEntry (..),
    Tier (..),
    encodeManifest,
    namedFiles,
  )
import Sediment.Names (arrayFile, indexFiles, isOurs, lockName, manifestName, runFiles, slotsFile, tablesOf)
import Sediment.Run (keysEnd, storedKeys)
import Sediment.RunParts (RunPart (..), writeRunParts)
import Sediment.RunRecord (runRecord)
import Sediment.Schema
import Sediment.Seeded (Seed, newSeed)
import Sediment.Slots (emptyStamp, slotShape)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (ReadMode, WriteMode), hClose, hSetBuffering, openBinaryFile, withBinaryFile)
import System.Posix.Files (fileSize, getFileStatus)
import System.Posix.Types (Fd)

-- | A folder that is being built: its schema, its seed, the lock, and
-- what is built so far.
data Builder = Builder
  { folder :: !FilePath,
    schema :: !Schema,
    seed :: !Seed,
    lock :: !Fd,
    state :: !(MVar State)
  }

-- | What a build has done so far.
data State = State
  { -- | the runs begun, and the bytes of each one ended, with the
    -- checksums of its two files
    runsBegun :: !(Map Name (Maybe (Word64, Sums))),
    -- | the indexes begun, and the layout and the count of records of
    -- each one built, with the checksums of its two files
    indexesBegun :: !(Map Name (Maybe (HashLayout, Word64, Sums))),
    -- | what went wrong, the last first
    failures :: ![BuildFailure],
    -- | whether 'commit' or 'abandon' was called
    finished :: !Bool
  }

-- | The checksums of the two files of a run or of an index: its records,
-- then its table.
type Sums = (Checksum, Checksum)

-- | Why a build was refused or failed.
data BuildFailure
  = -- | 'create': the folder has a manifest, at this path
    ManifestThere !FilePath
  | -- | 'create': the folder has no manifest, and holds these files of
    -- tables: a build that stopped, or a store that lost its manifest
    TablesThere ![FilePath]
  | -- | 'create': the lock of the folder is held, or cannot be taken
    Locked !LockFailure
  | -- | the schema cannot be, or the manifest cannot be written, and why
    BadSchema !String
  | -- | a table was built wrong, and how: keys out of order, built twice,
    -- a file of another size than its count
    BadTable !Name !String
  | -- | a table of the schema that was not built, or whose count or
    -- bound was not given
    NotBuilt !Name
  | -- | a name that is no table of the schema, or a count or a bound for
    -- a table that takes none
    NotInSchema !Name
  | -- | a file could not be read or written, and why
    DriveFailed !String
  | -- | the build was committed or abandoned already
    Finished
  deriving (Eq, Show)

-- | What 'commit' writes in the manifest, besides the tables built.
data Finish = Finish
  { -- | the step that the tables end at
    step :: !StepId,
    -- | the steps that a fold leaves in the recent layer: the @keep@ of
    -- the options that the folder will be opened with
    keep :: !Int,
    -- | the count of records of each array and each table of slots
    counts :: [(Name, Word64)],
    -- | the bound of each table of slots: the stamp that the fills of
    -- the next step start at, above every stamp that the build wrote,
    -- and at most the empty stamp of the table
    bounds :: [(Name, Word64)],
    -- | what the user keeps with the folder
    tags :: [(ByteString, ByteString)]
  }
  deriving (Eq, Show)

-- | Starts the build of a folder, made if it is not there: takes its
-- lock and makes a new seed. Refused: a folder with a manifest, one with
-- files of tables that hold records, a lock that another holds, and a
-- schema that a folder cannot have. Nothing in a refused folder is
-- changed, but @writer.lock@ is made if it is not there.
create :: FilePath -> Schema -> IO (Either BuildFailure Builder)
create folder schema = case checkSchema schema of
  Left why -> pure (Left (BadSchema why))
  Right () ->
    try @IOException (createDirectoryIfMissing True folder) >>= \case
      Left e -> pure (Left (DriveFailed (show e)))
      Right () -> mask $ \restore ->
        takeLock (folder </> lockName) >>= \case
          Left failure -> pure (Left (Locked failure))
          Right lock ->
            (restore (locked lock) `onException` releaseLock lock) >>= \case
              Left failure -> releaseLock lock >> pure (Left failure)
              Right builder -> pure (Right builder)
  where
    locked lock = do
      there <- doesFileExist (folder </> manifestName)
      tables <- tablesOf folder
      if
        | there -> pure (Left (ManifestThere (folder </> manifestName)))
        | not (null tables) -> pure (Left (TablesThere tables))
        | otherwise -> do
            -- Files with no record, of an 'open' that stopped
            names <- listDirectory folder
            forM_ (filter isOurs names) (removeIfThere . (folder </>))
            syncFolder folder
            seed <- newSeed
            state <- newMVar State {runsBegun = Map.empty, indexesBegun = Map.empty, failures = [], finished = False}
            pure (Right Builder {folder, schema, seed, lock, state})

-- | The seed of the build: the one that 'commit' writes in the manifest,
-- and that keys its seeded indexes. A caller that keys records of its own
-- (such as an address key of the store) uses this seed, not one of its own.
seedOf :: Builder -> Seed
seedOf builder = builder.seed

-- | Ends a build with no manifest, and lets the lock go: for a build
-- that stops. The files stay: the caller deletes them before the next
-- 'create' of the folder. Nothing after a 'commit'.
abandon :: Builder -> IO ()
abandon builder = do
  wasDone <- modifyMVar builder.state (\state -> pure (state {finished = True}, state.finished))
  unless wasDone (releaseLock builder.lock)

-- | Checks the schema as the handle does, and that each table has files.
checkSchema :: Schema -> Either String ()
checkSchema schema = do
  forM_ schema.arrays $ \spec -> do
    _ <- arrayFile spec.name
    unless (spec.recordSize >= 1) (Left ("the array " <> show spec.name <> " has records of fewer than 1 byte"))
  forM_ schema.slots $ \spec -> do
    _ <- slotsFile spec.name
    either (Left . (("the slots " <> show spec.name <> ": ") <>)) (const (Right ())) (slotShape spec.recordSize spec.stampSize)
  forM_ schema.indexes $ \spec -> do
    _ <- indexFiles spec.name 0
    unless (spec.fingerprint == 2) (Left ("the index " <> show spec.name <> " has a fingerprint of " <> show spec.fingerprint <> " bytes: the fewest that this version keeps are 2"))
    unless (spec.keySize >= 1 && spec.payload >= 0) (Left ("the index " <> show spec.name <> " has keys of fewer than 1 byte, or a payload below 0"))
    unless (spec.seeded || spec.keySize >= 8) (Left ("the index " <> show spec.name <> " takes its keys as they are, and they have fewer than 8 bytes: make it seeded"))
  forM_ schema.runs $ \spec -> do
    _ <- runFiles spec.name 0
    unless (spec.keySize >= 1) (Left ("the run " <> show spec.name <> " has keys of fewer than 1 byte"))
  twice "array" [spec.name | spec <- schema.arrays]
  twice "slots" [spec.name | spec <- schema.slots]
  twice "index" [spec.name | spec <- schema.indexes]
  twice "run" [spec.name | spec <- schema.runs]
  where
    twice kind names = case [name | name : _ : _ <- group (sort names)] of
      [] -> Right ()
      name : _ -> Left ("the schema has two of the " <> kind <> " " <> show name)

-- | The path of the file of an array or of a table of slots, which the
-- caller writes itself: whole records, @ff@ bytes for an empty slot. The
-- caller closes the file before 'commit', which syncs it: bytes still in
-- a buffer of the caller would not be on the drive. Throws for a name
-- that is neither an array nor a table of slots of the schema: that is a
-- fault of the program.
pathOf :: Builder -> Name -> FilePath
pathOf builder name
  | any (\spec -> spec.name == name) builder.schema.arrays = path (arrayFile name)
  | any (\spec -> spec.name == name) builder.schema.slots = path (slotsFile name)
  | otherwise = error ("Sediment.Build.pathOf: " <> show name <> " is neither an array nor a table of slots of the schema")
  where
    path = either error ((builder.folder </>) . fileNameText)

-- | Notes a failure.
failed :: Builder -> BuildFailure -> IO ()
failed builder failure = modifyMVar_ builder.state (\state -> pure state {failures = failure : state.failures})

-- | Begins a sorted run: an action that takes the next record, a key and
-- its value, and one that ends the run. The keys must rise strictly, be
-- of the key size of the run, and each value must have a byte: a base
-- tier keeps no deletion. The records go from one thread. A record that
-- is refused is noted, the records after it are not taken, and 'commit'
-- gives the reason. The records are gathered to 4 MiB, then compressed on
-- every core of the program and written ("Sediment.Blocks"). Ending the
-- run closes its file and writes its table of first keys; a second end
-- does nothing.
addRun :: Builder -> Name -> IO (ByteString -> ByteString -> IO (), IO ())
addRun builder name = beginRun builder name >>= maybe (pure (\_ _ -> pure (), pure ())) begin
  where
    begin :: (RunSpec, FilePath, FilePath) -> IO (ByteString -> ByteString -> IO (), IO ())
    begin (spec, path, keysPath) = do
      writer <- openBlockWriter path spec.keySize
      -- The key before, the first refusal, and whether the run ended
      lastKey <- newIORef Nothing
      refusal <- newIORef Nothing
      ended <- newIORef False
      let put key value =
            readIORef refusal >>= \case
              Just _ -> pure ()
              Nothing -> do
                before <- readIORef lastKey
                let refuse why = writeIORef refusal (Just why)
                if
                  | BS.length key /= spec.keySize -> refuse ("a key of " <> show (BS.length key) <> " bytes, where the run has keys of " <> show spec.keySize)
                  | BS.null value -> refuse ("the key " <> show key <> " has an empty value: a base tier keeps no deletion")
                  | maybe False (key <=) before -> refuse ("the key " <> show key <> " is not above the key before it")
                  | otherwise -> do
                      writeIORef lastKey (Just (BS.copy key))
                      writeBlockRecord writer (runRecord key value)
          end =
            readIORef ended >>= \case
              True -> pure ()
              False -> do
                writeIORef ended True
                (keys, recordsSum) <- closeBlockWriter writer
                let table = storedKeys keys
                why <- readIORef refusal
                case why of
                  Just reason -> failed builder (BadTable name reason)
                  Nothing ->
                    try @IOException (BS.writeFile keysPath table) >>= \case
                      Left e -> failed builder (DriveFailed (show e))
                      Right () -> endRun builder name (keysEnd keys) (recordsSum, checksumBytes table)
      pure (put, end)

-- | Writes a sorted run from its parts, several at once, and returns when
-- it is written ("Sediment.RunParts"): at most this count of parts at
-- once, which share this many bytes of memory. The parts are in the order
-- of their keys: every key of a part is below those of the next. The run
-- holds the same records as one of 'addRun'; only the cuts of its blocks
-- differ, at the borders of the parts.
--
-- A part that throws, a write that fails and records that no run may hold
-- stop the other parts, and the call throws once all have ended. The run
-- then counts as not ended, and 'commit' refuses the build. A name that is
-- no run of the schema, or a run built already, is noted as by 'addRun',
-- and no part is run.
addRunParts :: Builder -> Name -> Int -> Int -> [RunPart] -> IO ()
addRunParts builder name tasks memory parts =
  beginRun builder name >>= \begun -> forM_ begun $ \(spec, path, keysPath) -> do
    (size, sums) <- writeRunParts path keysPath spec.keySize tasks memory parts
    endRun builder name size sums

-- | Notes that a run is begun, and gives it with the paths of its two
-- files: or nothing, when it cannot be built, for the reason noted.
beginRun :: Builder -> Name -> IO (Maybe (RunSpec, FilePath, FilePath))
beginRun builder name = case [spec | spec <- builder.schema.runs, spec.name == name] of
  [] -> Nothing <$ failed builder (NotInSchema name)
  spec : _ -> do
    begun <- modifyMVar builder.state $ \state ->
      if
        | state.finished -> pure (state, False)
        | Map.member name state.runsBegun ->
            pure (state {failures = BadTable name "the run is built twice" : state.failures}, False)
        | otherwise -> pure (state {runsBegun = Map.insert name Nothing state.runsBegun}, True)
    if not begun
      then pure Nothing
      else case runFiles name 0 of
        Left why -> Nothing <$ failed builder (BadSchema why)
        Right (file, keysFile) -> pure (Just (spec, path file, path keysFile))
  where
    path = (builder.folder </>) . fileNameText

-- | Notes that a run is written, with its bytes and its checksums.
endRun :: Builder -> Name -> Int -> Sums -> IO ()
endRun builder name size sums =
  modifyMVar_ builder.state $ \state ->
    pure state {runsBegun = Map.insert name (Just (fromIntegral size, sums)) state.runsBegun}

-- | The most bytes of the cut records of a part of a hash index that
-- 'addIndex' sorts in memory at once: 256 MiB. The sort and the part
-- built from it take about three times as much.
indexPartBytes :: Int
indexPartBytes = 256 * 1024 * 1024

-- | Builds a hash index from files of its records, each a key of the key
-- size of the index then a payload of its size, in any order, with the
-- seed of the build for a seeded index. The files are only read. A file
-- that is not whole records, or that cannot be read, is noted, and
-- 'commit' gives the reason.
addIndex :: Builder -> Name -> [FilePath] -> IO ()
addIndex = addIndexWith indexPartBytes

-- | 'addIndex' with the most bytes of cut records of a part that is
-- sorted in memory (@indexPartBytes@).
addIndexWith :: Int -> Builder -> Name -> [FilePath] -> IO ()
addIndexWith partBytes builder name paths = case [spec | spec <- builder.schema.indexes, spec.name == name] of
  [] -> failed builder (NotInSchema name)
  spec : _ -> do
    begun <- modifyMVar builder.state $ \state ->
      if
        | state.finished -> pure (state, False)
        | Map.member name state.indexesBegun -> pure (state {failures = BadTable name "the index is built twice" : state.failures}, False)
        | otherwise -> pure (state {indexesBegun = Map.insert name Nothing state.indexesBegun}, True)
    when begun $ case indexFiles name 0 of
      Left why -> failed builder (BadSchema why)
      Right (file, directory) ->
        try @IOException (writeIndex partBytes builder.seed spec paths (builder.folder </> fileNameText file) (builder.folder </> fileNameText directory)) >>= \case
          Left e -> failed builder (DriveFailed (show e))
          Right (Left why) -> failed builder (BadTable name why)
          Right (Right built) -> modifyMVar_ builder.state (\state -> pure state {indexesBegun = Map.insert name (Just built) state.indexesBegun})

-- | Writes the index file and the directory of an index from the files
-- of its records: its layout, its count of records and the checksums of
-- the two, or why the files are not its records.
writeIndex :: Int -> Seed -> IndexSpec -> [FilePath] -> FilePath -> FilePath -> IO (Either String (HashLayout, Word64, Sums))
writeIndex partBytes seed spec paths indexPath directoryPath = do
  sizes <- forM paths (fmap (fromIntegral . fileSize) . getFileStatus)
  case [path | (path, size) <- zip paths sizes, size `mod` inSize /= 0] of
    path : _ -> pure (Left (path <> " is not whole records of " <> show inSize <> " bytes"))
    [] -> do
      let count = sum sizes `div` inSize
          layout = layoutFor [] count spec.payload (if spec.seeded then Seeded seed else AsIs)
          -- The fewest first bits of the buckets that cut the records in
          -- parts of partBytes at most, and no more bits than the buckets
          partBits = length (takeWhile (\b -> count * cutSize > max 1 partBytes * 2 ^ b) [0 .. layout.bucketBits - 1])
      result <-
        if partBits == 0
          then do
            records <- BS.concat . concat <$> forM paths (\path -> cutFile layout path (\cut -> pure [cut]))
            case buildIndex layout records of
              Left why -> pure (Left why)
              Right (index, directory) -> Right (directory, checksumBytes index) <$ BS.writeFile indexPath index
          else inParts layout partBits
      case result of
        Left why -> pure (Left why)
        Right (directory, indexSum) -> do
          let bytes = directoryBytes directory
          BS.writeFile directoryPath bytes
          pure (Right (layout, fromIntegral count, (indexSum, checksumBytes bytes)))
  where
    inSize = spec.keySize + spec.payload
    cutSize = 8 + spec.payload
    -- The cut records of a file, chunk by chunk, each chunk given to an
    -- action, whose answers are joined in order
    cutFile :: HashLayout -> FilePath -> (ByteString -> IO [a]) -> IO [a]
    cutFile layout path each = withBinaryFile path ReadMode $ \handle -> do
      let chunk = inSize * max 1 (4 * 1024 * 1024 `div` inSize)
          go answers = do
            bytes <- BS.hGet handle chunk
            if BS.null bytes
              then pure (concat (reverse answers))
              else do
                cut <- either (ioError . userError . ((path <> ": ") <>)) pure (cutChunk layout bytes)
                answer <- each cut
                go (answer : answers)
      go []
    cutChunk layout bytes =
      BS.concat
        <$> mapM
          (\i -> let record = BS.drop (i * inSize) bytes in recordOf layout (BS.take spec.keySize record) (BS.take spec.payload (BS.drop spec.keySize record)))
          [0 .. BS.length bytes `div` inSize - 1]
    -- The cut records spread over the files of the parts by the first
    -- bits of their buckets, then each part sorted and written at the end
    -- of the index, in the order of the buckets
    inParts :: HashLayout -> Int -> IO (Either String (Directory, Checksum))
    inParts layout partBits = do
      let parts = 2 ^ partBits :: Int
          partPath k = indexPath <> "." <> show k <> ".new"
          bucketsOfPart = 2 ^ (layout.bucketBits - partBits) :: Int
      flip finally (forM_ [0 .. parts - 1] (removeIfThere . partPath)) $ do
        bracket (V.generateM parts (openBuffered . partPath)) (V.mapM_ hClose) $ \handles ->
          forM_ paths $ \path -> cutFile layout path $ \cut -> do
            forM_ [0 .. BS.length cut `div` cutSize - 1] $ \i -> do
              let record = BS.take cutSize (BS.drop (i * cutSize) cut)
              BS.hPut (handles V.! fromIntegral (prefixOf record `shiftR` (64 - partBits))) record
            pure ([] :: [()])
        built <- bracket (openBuffered indexPath) hClose $ \index ->
          foldM
            ( \done k -> case done of
                Left why -> pure (Left why)
                Right (counts, summing) -> do
                  records <- BS.readFile (partPath k)
                  removeIfThere (partPath k)
                  case buildPart layout (k * bucketsOfPart) ((k + 1) * bucketsOfPart) records of
                    Left why -> pure (Left why)
                    Right (bytes, partCounts) -> do
                      BS.hPut index bytes
                      after <- addBytes summing bytes
                      pure (Right (partCounts : counts, after))
            )
            (Right ([], noBytes))
            [0 .. parts - 1]
        case built of
          Left why -> pure (Left why)
          Right (counts, summing) -> do
            indexSum <- checksumSoFar summing
            pure ((,indexSum) <$> directoryOf layout (VU.concat (reverse counts)))
    openBuffered :: FilePath -> IO Handle
    openBuffered path = do
      handle <- openBinaryFile path WriteMode
      hSetBuffering handle (BlockBuffering (Just (64 * 1024)))
      pure handle

-- | The first 8 bytes of a record, most significant first.
prefixOf :: ByteString -> Word64
prefixOf bytes = foldl (\n i -> n `shiftL` 8 .|. fromIntegral (unsafeIndex bytes i)) 0 [0 .. 7]

-- | The writes to the drive of a commit, in their order: the files that
-- the manifest names with the names of the folder, then the manifest.
-- Tests wrap them to see the order.
data Syncs = Syncs
  { -- | has the system write these files of a folder, and the names of
    -- the folder, to the drive
    syncFiles :: FilePath -> [FilePath] -> IO (),
    -- | writes the manifest at a path so that it is there whole or not
    -- at all: under another name, synced, renamed, then the folder synced
    writeManifest :: FilePath -> ByteString -> IO ()
  }

-- | The writes of a commit to the drive: 'syncTogether', then
-- 'writeDurably'.
driveSyncs :: Syncs
driveSyncs = Syncs {syncFiles = syncTogether, writeManifest = writeDurably}

-- | Ends the build: checks that every table of the schema was built,
-- that every count and bound was given once and only for a table that
-- takes it, that no bound is above the empty stamp of its slots, and
-- that each file has the size of its count; deletes the
-- files of tables that the manifest will not name; has the system write
-- every file that it names and the names of the folder to the drive;
-- then writes the manifest, of generation 0, whose rename commits the
-- folder, and syncs the folder. The files of 'pathOf' must be closed
-- before. The lock is let go, whatever the answer: after a build that
-- fails, the caller deletes its files and starts again with 'create'.
commit :: Builder -> Finish -> IO (Either BuildFailure ())
commit = commitWith driveSyncs

-- | 'commit' with these writes to the drive.
commitWith :: Syncs -> Builder -> Finish -> IO (Either BuildFailure ())
commitWith syncs builder finish = do
  state <- modifyMVar builder.state (\state -> pure (state {finished = True}, state))
  if state.finished
    then pure (Left Finished)
    else flip finally (releaseLock builder.lock) $ case reverse state.failures of
      failure : _ -> pure (Left failure)
      [] ->
        try @IOException (written state) >>= \case
          Left e -> pure (Left (DriveFailed (show e)))
          Right result -> pure result
  where
    schema = builder.schema
    folder = builder.folder
    pathIn :: FileName -> FilePath
    pathIn name = folder </> fileNameText name
    -- The manifest, once every file is checked and on the drive
    written state = case checks state >>= \manifest -> (,) manifest <$> either (Left . BadSchema) Right (encodeManifest manifest) of
      Left failure -> pure (Left failure)
      Right (manifest, bytes) -> do
        wrong <- fmap concat . forM (fileSizes manifest) $ \(name, file, size) -> do
          there <- doesFileExist (pathIn file)
          if not there
            then pure [BadTable name (fileNameText file <> " is not there")]
            else do
              actual <- fromIntegral . fileSize <$> getFileStatus (pathIn file)
              pure [BadTable name (fileNameText file <> " has " <> show actual <> " bytes, where its count gives " <> show size) | actual /= size]
        case wrong of
          failure : _ -> pure (Left failure)
          [] -> do
            let kept = map fileNameText (namedFiles manifest)
            names <- listDirectory folder
            forM_ [name | name <- names, isOurs name, name `notElem` kept] (removeIfThere . (folder </>))
            syncs.syncFiles folder kept
            syncs.writeManifest (folder </> manifestName) bytes
            pure (Right ())
    -- The manifest of what was built, or the first table that is wrong
    checks :: State -> Either BuildFailure Manifest
    checks state = do
      given "count" finish.counts ([spec.name | spec <- schema.arrays] <> [spec.name | spec <- schema.slots])
      given "bound" finish.bounds [spec.name | spec <- schema.slots]
      arrays <- forM schema.arrays $ \spec -> do
        count <- lookupIn spec.name finish.counts
        file <- named (arrayFile spec.name)
        pure ArrayEntry {name = spec.name, file, recordSize = spec.recordSize, count}
      slots <- forM schema.slots $ \spec -> do
        count <- lookupIn spec.name finish.counts
        bound <- lookupIn spec.name finish.bounds
        shape <- named (slotShape spec.recordSize spec.stampSize)
        when (bound > emptyStamp shape) . Left . BadTable spec.name $
          "the bound " <> show bound <> " is above the empty stamp, " <> show (emptyStamp shape) <> ": a stamp below it does not fit in " <> show spec.stampSize <> " bytes"
        file <- named (slotsFile spec.name)
        pure SlotsEntry {name = spec.name, file, recordSize = spec.recordSize, stampSize = spec.stampSize, count, bound}
      indexes <- forM schema.indexes $ \spec -> case Map.lookup spec.name state.indexesBegun of
        Just (Just (layout, count, (checksum, directoryChecksum))) -> do
          (file, directory) <- named (indexFiles spec.name 0)
          pure IndexEntry {name = spec.name, tier = Base, file, directory, bucketBits = layout.bucketBits, fingerprint = layout.fingerprintSize, payload = spec.payload, count, checksum, directoryChecksum, seeded = spec.seeded}
        _ -> Left (NotBuilt spec.name)
      runs <- forM schema.runs $ \spec -> case Map.lookup spec.name state.runsBegun of
        Just (Just (bytes, (checksum, keysChecksum))) -> do
          (file, keys) <- named (runFiles spec.name 0)
          pure
            RunEntry
              { name = spec.name,
                tier = Base,
                file,
                keys,
                keySize = spec.keySize,
                count = bytes,
                checksum,
                keysChecksum,
                form = Zstd
              }
        Just Nothing -> Left (BadTable spec.name "the run was not ended")
        Nothing -> Left (NotBuilt spec.name)
      pure
        Manifest
          { generation = 0,
            seed = builder.seed,
            keep = finish.keep,
            step = Just (finish.step.height, finish.step.hash),
            arrays,
            slots,
            indexes,
            runs,
            tags = finish.tags
          }
    named :: Either String a -> Either BuildFailure a
    named = either (Left . BadSchema) Right
    lookupIn name pairs = maybe (Left (NotBuilt name)) Right (lookup name pairs)
    -- Each name given once, and only for a table that takes it
    given :: String -> [(Name, Word64)] -> [Name] -> Either BuildFailure ()
    given what pairs takers = do
      forM_ pairs $ \(name, _) -> unless (name `elem` takers) (Left (NotInSchema name))
      case [name | name : _ : _ <- group (sort (map fst pairs))] of
        [] -> pure ()
        name : _ -> Left (BadTable name ("the " <> what <> " is given twice"))
    -- Every file of the manifest with its table and the bytes that its
    -- count gives
    fileSizes :: Manifest -> [(Name, FileName, Int)]
    fileSizes manifest =
      [(entry.name, entry.file, fromIntegral entry.count * entry.recordSize) | entry <- manifest.arrays]
        <> [(entry.name, entry.file, fromIntegral entry.count * entry.recordSize) | entry <- manifest.slots]
        <> concat
          [ [ (entry.name, entry.file, fromIntegral entry.count * (entry.fingerprint + entry.payload)),
              (entry.name, entry.directory, 5 * (2 ^ entry.bucketBits + 1))
            ]
          | entry <- manifest.indexes
          ]
        <> [(entry.name, entry.file, fromIntegral entry.count) | entry <- manifest.runs]
