{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | A folder written by hand, as a fold would leave it: the files of each
-- table and a manifest that names them. The tests of the handle read
-- such folders, since this version has no fold.
module Sediment.Written
  ( Contents (..),
    emptyContents,
    writeFolder,
    fileOf,
    runBytes,
    runInMemory,
    noise,
  )
where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Sediment.Blocks (RunFile (..), noBlocks, packRecords, packed)
import Sediment.Checksum (checksumBytes)
import Sediment.Drive (writeDurably)
import Sediment.File (bytesFile)
import Sediment.HashIndex (HashLayout (..), KeyCut (..), buildIndex, directoryBytes, layoutFor, recordOf)
import Sediment.Manifest (FileName, fileName)
import Sediment.Manifest.Typed
import Sediment.Run (FirstKeys, collect, sortedStream, storedKeys)
import Sediment.RunRecord (runRecord)
import Sediment.Schema
import Sediment.Seeded (Seed)
import System.FilePath ((</>))

-- | What the files hold. A table that is not named is empty.
data Contents = Contents
  { settledStep :: Maybe StepId,
    -- | the records of each array, as one string
    arrayRecords :: Map Name ByteString,
    -- | the bound of each slots table and its records, all @ff@ for an
    -- empty slot: the count is their number
    slotRecords :: Map Name (Word64, [ByteString]),
    -- | the entries of each index, for each tier, base first
    indexEntries :: Map Name [[(ByteString, ByteString)]],
    -- | the records of each run, for each tier, base first: sorted by key
    -- here, in their order for each key
    runRecords :: Map Name [[(ByteString, ByteString)]],
    -- | how the blocks of the runs are written. A folder of plain runs is
    -- one of version 3, as before the runs were compressed
    runForm :: Form,
    manifestTags :: [(ByteString, ByteString)]
  }
  deriving (Show)

-- | No step and no records.
emptyContents :: Contents
emptyContents =
  Contents
    { settledStep = Nothing,
      arrayRecords = Map.empty,
      slotRecords = Map.empty,
      indexEntries = Map.empty,
      runRecords = Map.empty,
      runForm = Zstd,
      manifestTags = []
    }

-- | The name in the folder of a file of a table: @NAME.SUFFIX@.
fileOf :: Name -> String -> FilePath
fileOf name suffix = BC.unpack name <> suffix

-- | The bytes of the file of a run and its table, from its records in key
-- order, with keys of a size.
runBytes :: Form -> Int -> [(ByteString, ByteString)] -> IO (ByteString, FirstKeys)
runBytes form keySize records = case form of
  Plain -> either fail pure (collect (sortedStream keySize encoded))
  Zstd -> do
    written <- newIORef []
    let write bytes = modifyIORef' written (bytes :)
    keys <- packRecords 1 write (noBlocks keySize) (BS.concat encoded) >>= packed write
    bytes <- BS.concat . reverse <$> readIORef written
    pure (bytes, keys)
  where
    encoded = map (uncurry runRecord) records

-- | A run of these bytes and this table.
runInMemory :: Form -> (ByteString, FirstKeys) -> RunFile
runInMemory form (bytes, keys) = RunFile {file = bytesFile bytes, into, keys, form}
  where
    into room at count = unsafeUseAsCStringLen (BS.take count (BS.drop at bytes)) $ \(from, size) ->
      size <$ copyBytes room (castPtr from) size

-- | So many bytes that a key gives, with no pattern that zstd finds.
noise :: Int -> ByteString -> ByteString
noise size key =
  BS.pack (map (fromIntegral . (`div` 65536)) (take size (drop 1 (iterate next start))))
  where
    start = BS.foldl' (\n byte -> n * 256 + fromIntegral byte) 7 key :: Int
    next n = (n * 1103515245 + 12345) `mod` 2147483648

-- | Writes the files and the manifest of the contents, of generation 1,
-- for a schema, a keep and a seed. The manifest written.
writeFolder :: FilePath -> Schema -> Int -> Seed -> Contents -> IO Manifest
writeFolder folder schema keep seed contents = do
  arrays <- forM schema.arrays $ \spec -> do
    let bytes = Map.findWithDefault BS.empty spec.name contents.arrayRecords
        file = named spec.name ".arr"
    BS.writeFile (folder </> fileOf spec.name ".arr") bytes
    pure ArrayEntry {name = spec.name, file, recordSize = spec.recordSize, count = fromIntegral (BS.length bytes `div` spec.recordSize)}
  slots <- forM schema.slots $ \spec -> do
    let (bound, records) = Map.findWithDefault (0, []) spec.name contents.slotRecords
    BS.writeFile (folder </> fileOf spec.name ".slt") (BS.concat records)
    pure SlotsEntry {name = spec.name, file = named spec.name ".slt", recordSize = spec.recordSize, stampSize = spec.stampSize, count = fromIntegral (length records), bound}
  indexes <- fmap concat . forM schema.indexes $ \spec ->
    forM (zip [Base, Recent] (tiersOf spec.name contents.indexEntries)) $ \(tier, entries) -> do
      let layout = layoutFor [] (length entries) spec.payload (if spec.seeded then Seeded seed else AsIs)
          suffix = "." <> tierNumber tier
          records = BS.concat [orFail (recordOf layout key payload) | (key, payload) <- entries]
          (bytes, directory) = orFail (buildIndex layout records)
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".idx")) bytes
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".dir")) (directoryBytes directory)
      pure
        IndexEntry
          { name = spec.name,
            tier,
            file = named spec.name (suffix <> ".idx"),
            directory = named spec.name (suffix <> ".dir"),
            bucketBits = layout.bucketBits,
            fingerprint = layout.fingerprintSize,
            payload = spec.payload,
            count = fromIntegral (length entries),
            checksum = checksumBytes bytes,
            directoryChecksum = checksumBytes (directoryBytes directory),
            seeded = spec.seeded
          }
  runs <- fmap concat . forM schema.runs $ \spec ->
    forM (zip [Base, Recent] (tiersOf spec.name contents.runRecords)) $ \(tier, records) -> do
      let suffix = "." <> tierNumber tier
      (bytes, keys) <- runBytes contents.runForm spec.keySize (sortOn fst records)
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".run")) bytes
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".keys")) (storedKeys keys)
      pure
        RunEntry
          { name = spec.name,
            tier,
            file = named spec.name (suffix <> ".run"),
            keys = named spec.name (suffix <> ".keys"),
            keySize = spec.keySize,
            count = fromIntegral (BS.length bytes),
            checksum = checksumBytes bytes,
            keysChecksum = checksumBytes (storedKeys keys),
            form = contents.runForm
          }
  let manifest =
        Manifest
          { generation = 1,
            seed,
            keep,
            step = (\stepId -> (stepId.height, stepId.hash)) <$> contents.settledStep,
            arrays,
            slots,
            indexes,
            runs,
            tags = contents.manifestTags
          }
      text = orFail (encodeManifest manifest)
      -- Version 3 is version 4 with no word "zstd"
      written = case contents.runForm of
        Plain -> "sediment-manifest 3" <> BC.dropWhile (/= '\n') text
        Zstd -> text
  writeDurably (folder </> "manifest") written
  pure manifest
  where
    tiersOf name tables = case Map.findWithDefault [] name tables of
      [] -> [[]]
      tiers -> tiers
    tierNumber = \case
      Base -> "0"
      Recent -> "1"
    named :: Name -> String -> FileName
    named name suffix = maybe (error ("no file name for " <> show name)) id (fileName (fileOf name suffix))
    orFail :: Either String a -> a
    orFail = either error id
