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
  )
where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Sediment.Checksum (checksumBytes)
import Sediment.Drive (writeDurably)
import Sediment.HashIndex (HashLayout (..), KeyCut (..), buildIndex, directoryBytes, layoutFor, recordOf)
import Sediment.Manifest (FileName, fileName)
import Sediment.Manifest.Typed
import Sediment.Run (collect, sortedStream, storedKeys)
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
    manifestTags :: [(ByteString, ByteString)]
  }
  deriving (Show)

-- | No step and no records.
emptyContents :: Contents
emptyContents = Contents {settledStep = Nothing, arrayRecords = Map.empty, slotRecords = Map.empty, indexEntries = Map.empty, runRecords = Map.empty, manifestTags = []}

-- | The name in the folder of a file of a table: @NAME.SUFFIX@.
fileOf :: Name -> String -> FilePath
fileOf name suffix = BC.unpack name <> suffix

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
      checksum <- checksumBytes bytes
      directoryChecksum <- checksumBytes (directoryBytes directory)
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
            checksum,
            directoryChecksum,
            seeded = spec.seeded
          }
  runs <- fmap concat . forM schema.runs $ \spec ->
    forM (zip [Base, Recent] (tiersOf spec.name contents.runRecords)) $ \(tier, records) -> do
      let suffix = "." <> tierNumber tier
          (bytes, keys) = orFail (collect (sortedStream spec.keySize [runRecord key value | (key, value) <- sortOn fst records]))
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".run")) bytes
      BS.writeFile (folder </> fileOf spec.name (suffix <> ".keys")) (storedKeys keys)
      checksum <- checksumBytes bytes
      keysChecksum <- checksumBytes (storedKeys keys)
      pure
        RunEntry
          { name = spec.name,
            tier,
            file = named spec.name (suffix <> ".run"),
            keys = named spec.name (suffix <> ".keys"),
            keySize = spec.keySize,
            count = fromIntegral (BS.length bytes),
            checksum,
            keysChecksum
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
  writeDurably (folder </> "manifest") (orFail (encodeManifest manifest))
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
