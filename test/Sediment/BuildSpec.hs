{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The first build of a folder: a folder with every kind of table, read
-- back with the low-level readers record by record; its manifest; the
-- refusals; the order of the writes of the commit; and a seeded index
-- that finds every key; and the same index from any count of tasks.
module Sediment.BuildSpec (spec) where

import Control.Monad (forM, forM_)
import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isRight)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word64, Word8)
import Sediment.Array (recordsAt)
import Sediment.Blocks (RunFile (..), readBlocks)
import Sediment.Build
import Sediment.File (bytesFile)
import Sediment.Folder (withFolder)
import Sediment.HashIndex (HashIndex (..), HashLayout (..), KeyCut (..), bucketBitsFor, buildIndex, candidates, directoryBytes, layoutFor, loadDirectory)
import Sediment.Lock (LockFailure (..))
import Sediment.Manifest (fileNameText)
import Sediment.Manifest.Typed (IndexEntry (..), Manifest (..), RunEntry (..), SlotsEntry (..), Tier (..), decodeManifest, namedFiles)
import Sediment.Run (blockNumber, loadKeys)
import Sediment.RunRecord (runRecordAt)
import Sediment.Schema (ArraySpec (..), IndexSpec (..), Name, RunSpec (..), Schema (..), SlotSpec (..), StepId (..))
import Sediment.Slots (readSlots, slotShape)
import Sediment.Verify (Verified (..), verify)
import Sediment.Written (runInMemory)
import System.Directory (createDirectory, doesFileExist, listDirectory, removeFile)
import System.FilePath (takeExtension, (</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck (Arbitrary (..), Gen, Positive (..), choose, counterexample, elements, forAll, ioProperty, vectorOf, (===))

spec :: Spec
spec = do
  describe "a first build" $ do
    it "reads back every record of every kind of table" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      Right () <- buildAll folder inputs >>= \builder -> commit builder finish
      Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
      -- The array
      blocks <- BS.readFile (folder </> "blocks.arr")
      forM_ (zip [0 ..] blockRecords) $ \(i, record) -> recordsAt (bytesFile blocks) 4 i 1 `shouldReturn` record
      -- The slots, as the bound of the manifest sees them
      slots <- BS.readFile (folder </> "spenders.slt")
      Right shape <- pure (slotShape 8 4)
      [entry] <- pure manifest.slots
      entry.bound `shouldBe` 10
      readSlots (bytesFile slots) shape entry.bound 0 6 `shouldReturn` map snd slotRecords
      -- The indexes: every key among its candidates
      forM_ [("txids", txids, Seeded manifest.seed), ("plain", plainKeys, AsIs)] $ \(name, keys, cut) -> do
        [index] <- pure [e | e <- manifest.indexes, e.name == name]
        (index.tier, index.count, index.bucketBits) `shouldBe` (Base, fromIntegral (length keys), bucketBitsFor (length keys))
        found <- lookups folder index cut keys
        found `shouldBe` replicate (length keys) True
      -- The run: each key from the block that its table gives
      [run] <- pure manifest.runs
      stored <- BS.readFile (folder </> "addresses.0.run")
      Right table <- loadKeys 3 (fromIntegral run.count) <$> BS.readFile (folder </> "addresses.0.keys")
      let addresses = runInMemory run.form (stored, table)
      forM_ runRecords $ \(key, value) -> valueIn addresses key `shouldReturn` Just value
      valueIn addresses "\0\0\1" `shouldReturn` Nothing
    it "writes the seed of its builder in the manifest" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      builder <- buildAll folder inputs
      Right () <- commit builder finish
      Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
      manifest.seed `shouldBe` seedOf builder
    it "writes the checksums of its files in the manifest" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      Right () <- buildAll folder inputs >>= \builder -> commit builder finish
      fmap (.files) <$> verify folder `shouldReturn` Right 6
    it "writes a manifest that names exactly the files of the folder" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      Right () <- buildAll folder inputs >>= \builder -> commit builder finish
      Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
      (manifest.generation, manifest.keep, manifest.step, manifest.tags) `shouldBe` (0, 3, Just (7, "\1\2"), [("store-version", "35")])
      files <- listDirectory folder
      sort files `shouldBe` sort (["manifest", "writer.lock"] <> map fileNameText (namedFiles manifest))
      sort (map fileNameText (namedFiles manifest))
        `shouldBe` sort ["blocks.arr", "spenders.slt", "txids.0.idx", "txids.0.dir", "plain.0.idx", "plain.0.dir", "addresses.0.run", "addresses.0.keys"]
    it "syncs every file that the manifest names before it writes the manifest" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      events <- newIORef []
      let syncs =
            Syncs
              { syncFiles = \at names -> modifyIORef' events (Left names :) >> driveSyncs.syncFiles at names,
                writeManifest = \path bytes -> modifyIORef' events (Right path :) >> driveSyncs.writeManifest path bytes
              }
      Right () <- buildAll folder inputs >>= \builder -> commitWith syncs builder finish
      Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
      readIORef events >>= \case
        [Right path, Left names] -> do
          path `shouldBe` folder </> "manifest"
          sort names `shouldBe` sort (map fileNameText (namedFiles manifest))
        other -> expectationFailure ("the writes of the commit were " <> show other)
    it "lets the lock go, so that the next build may start" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      (put, end) <- addRun builder "addresses"
      put "\0\0\2" "b"
      end
      commit builder bare `shouldReturn` Right ()
      Right again <- create (folder </> "other") runOnly
      abandon again
      Right _ <- create (folder </> "other") runOnly
      pure ()
  describe "refusals" $ do
    it "refuses a folder with a manifest" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      (_, end) <- addRun builder "addresses"
      end
      Right () <- commit builder bare
      fmap (const ()) <$> create folder runOnly `shouldReturn` Left (ManifestThere (folder </> "manifest"))
    it "refuses a folder that another build holds" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      fmap (const ()) <$> create folder runOnly `shouldReturn` Left (Locked (LockHeld (folder </> "writer.lock")))
      abandon builder
    it "refuses keys out of order" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      (put, end) <- addRun builder "addresses"
      put "\0\0\2" "b"
      put "\0\0\1" "a"
      end
      commit builder bare `shouldReturnLeft` isBadTable "addresses"
    it "refuses a key twice, a key of another size and an empty value" $ do
      forM_ [[("\0\0\2", "b"), ("\0\0\2", "c")], [("\0\2", "b")], [("\0\0\2", "")]] $ \records -> withFolder $ \folder -> do
        Right builder <- create folder runOnly
        (put, end) <- addRun builder "addresses"
        mapM_ (uncurry put) records
        end
        commit builder bare `shouldReturnLeft` isBadTable "addresses"
    it "refuses a table that was not built" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      Right builder <- create folder schema
      writeArrays builder
      addIndexWith 1000 builder "txids" 3 4000 inputs
      runAll builder
      commit builder finish `shouldReturn` Left (NotBuilt "plain")
    it "refuses a run that was not ended" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      _ <- addRun builder "addresses"
      commit builder bare `shouldReturnLeft` isBadTable "addresses"
    it "refuses a count that disagrees with the size of the file" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
      inputs <- txidInputs temporary
      builder <- buildAll folder inputs
      commit builder (finishWith [("blocks", 6), ("spenders", 6)] finish.bounds) `shouldReturnLeft` isBadTable "blocks"
    it "takes a bound at the empty stamp, and refuses one above it" $ do
      forM_ [(0xffffffff, True), (0x100000000, False)] $ \(bound, fits) -> withFolder $ \temporary -> do
        inputs <- txidInputs temporary
        builder <- buildAll (temporary </> "store") inputs
        result <- commit builder (finishWith finish.counts [("spenders", bound)])
        either (isBadTable "spenders") (const False) result `shouldBe` not fits
        isRight result `shouldBe` fits
    it "refuses a missing bound, a count for no table, and a count twice" $ do
      forM_
        [ (finishWith finish.counts [], (== NotBuilt "spenders")),
          (finishWith (("nothing", 1) : finish.counts) finish.bounds, (== NotInSchema "nothing")),
          (finishWith finish.counts (("blocks", 1) : finish.bounds), (== NotInSchema "blocks")),
          (finishWith (("blocks", 5) : finish.counts) finish.bounds, isBadTable "blocks")
        ]
        $ \(wrong, expected) -> withFolder $ \temporary -> do
          let folder = temporary </> "store"
          inputs <- txidInputs temporary
          builder <- buildAll folder inputs
          commit builder wrong `shouldReturnLeft` expected
    it "refuses bucket files that are not whole records" $ withFolder $ \temporary -> do
      let folder = temporary </> "store"
          input = temporary </> "short"
      BS.writeFile input (BS.replicate 37 1)
      Right builder <- create folder Schema {arrays = [], slots = [], indexes = [plainSpec], runs = []}
      addIndex builder "plain" 2 1000000 [input]
      commit builder bare `shouldReturnLeft` isBadTable "plain"
    it "refuses a commit after a commit" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      (_, end) <- addRun builder "addresses"
      end
      Right () <- commit builder bare
      commit builder bare `shouldReturn` Left Finished
    it "refuses a schema with an index of short keys taken as they are" $ withFolder $ \folder ->
      fmap (const ()) <$> create folder Schema {arrays = [], slots = [], indexes = [IndexSpec {name = "plain", keySize = 4, fingerprint = 2, payload = 2, seeded = False}], runs = []} `shouldReturnLeft` isBadSchema
    it "refuses what a build that stopped left, changes nothing, and starts once it is deleted" $ withFolder $ \folder -> do
      Right builder <- create folder runOnly
      (put, end) <- addRun builder "addresses"
      put "\0\0\2" "b"
      end
      abandon builder
      BS.writeFile (folder </> "stale.3.idx") "x"
      held <- contentsOf folder
      fmap (const ()) <$> create folder runOnly `shouldReturn` Left (TablesThere ["addresses.0.keys", "addresses.0.run", "stale.3.idx"])
      contentsOf folder `shouldReturn` held
      forM_ ["addresses.0.keys", "addresses.0.run", "stale.3.idx"] $ removeFile . (folder </>)
      -- Files with no record are of no store
      BS.writeFile (folder </> "old.arr") ""
      Right again <- create folder runOnly
      doesFileExist (folder </> "old.arr") `shouldReturn` False
      abandon again
  describe "a seeded index" $
    modifyMaxSuccess (const 10) $
      prop "finds every key, in one part or in several" $ \(Positive n) (Positive partBytes) -> ioProperty . withFolder $ \temporary -> do
        let keys = [BC.pack ("key-" <> show i) | i <- [1 .. n * 37 :: Int]]
            seededSpec = IndexSpec {name = "names", keySize = 12, fingerprint = 2, payload = 4, seeded = True}
            -- Keys of one size: padded to 12 bytes
            padded = map (\key -> BS.take 12 (key <> BS.replicate 12 0)) keys
            folder = temporary </> "store"
        BS.writeFile (temporary </> "in") (BS.concat [key <> payloadOf i | (i, key) <- zip [0 ..] padded])
        Right builder <- create folder Schema {arrays = [], slots = [], indexes = [seededSpec], runs = []}
        addIndexWith (partBytes * 50) builder "names" 3 5000 [temporary </> "in"]
        Right () <- commit builder bare
        Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
        [index] <- pure manifest.indexes
        found <- lookups folder index (Seeded manifest.seed) padded
        pure (found == replicate (length padded) True)

  describe "an index of several tasks" $ do
    modifyMaxSuccess (const 30) $ do
      prop "has the bytes that one task writes, for any keys, memory and size of a part" $ \(Tasks tasks) (Room memory) (PartBytes partBytes) seeded -> forAll (someRecords (choose (0, 600))) $ \input -> ioProperty . withFolder $ \temporary -> do
        -- The two indexes are of one build, so of one seed
        [one, several] <- indexesOf temporary seeded partBytes [(1, 1000000), (tasks, memory)] input
        pure (several === one)
      prop "has the bytes of the index that buildIndex builds, for keys that differ" $ \(Tasks tasks) (Room memory) (PartBytes partBytes) -> forAll (choose (0, 3000)) $ \count -> ioProperty . withFolder $ \temporary -> do
        let input = [bytesOf (mix i) <> payloadOf (fromIntegral i) | i <- [1 .. count]]
            layout = layoutFor [] (length input) 4 AsIs
        [(file, directory)] <- indexesOf temporary False partBytes [(tasks, memory)] input
        pure $ case buildIndex layout (BS.concat input) of
          Left why -> counterexample why False
          Right built -> (file, directory) === (directoryBytes <$> built)
    it "is empty for no file and for an empty file" $ withFolder $ \temporary -> do
      BS.writeFile (temporary </> "empty") ""
      forM_ [[], [temporary </> "empty"]] $ \inputs -> withFolder $ \store -> do
        Right builder <- create store plainOnly
        addIndexWith 1000 builder "plain" 4 4000 inputs
        Right () <- commit builder bare
        BS.readFile (store </> "plain.0.idx") `shouldReturn` ""
        fmap (const ()) <$> verify store `shouldReturn` Right ()
    it "is refused for a cut or a missing file, and leaves no file of a part" $ withFolder $ \temporary -> do
      let whole = temporary </> "whole"
          cut = temporary </> "cut"
      BS.writeFile whole (BS.concat [bytesOf (mix i) <> "ab" | i <- [1 .. 2000]])
      BS.writeFile cut (BS.replicate 37 1)
      forM_ [(cut, isBadTable "plain"), (temporary </> "missing", isDriveFailed)] $ \(wrong, expected) -> withFolder $ \store -> do
        Right builder <- create store plainOnly
        addIndexWith 1000 builder "plain" 4 4000 [whole, wrong]
        partFilesOf store `shouldReturn` []
        commit builder bare `shouldReturnLeft` expected
    it "leaves no file of a part when it is built" $ withFolder $ \temporary -> do
      BS.writeFile (temporary </> "in") (BS.concat [bytesOf (mix i) <> "ab" | i <- [1 .. 2000]])
      withFolder $ \store -> do
        Right builder <- create store plainOnly
        addIndexWith 1000 builder "plain" 4 4000 [temporary </> "in"]
        partFilesOf store `shouldReturn` []
        commit builder bare `shouldReturn` Right ()
        fmap (const ()) <$> verify store `shouldReturn` Right ()
  where
    plainOnly = Schema {arrays = [], slots = [], indexes = [plainSpec], runs = []}
    partFilesOf store = filter ((== ".new") . takeExtension) <$> listDirectory store
    isDriveFailed = \case
      DriveFailed _ -> True
      _ -> False

-- | A count of tasks.
newtype Tasks = Tasks Int
  deriving stock (Show)

instance Arbitrary Tasks where
  arbitrary = Tasks <$> choose (1, 9)

-- | The bytes that the tasks share: from less than a record to more than
-- all of them.
newtype Room = Room Int
  deriving stock (Show)

instance Arbitrary Room where
  arbitrary = Room <$> elements [1, 500, 5000, 50000, 1000000]

-- | The most bytes of a part: from many parts to one.
newtype PartBytes = PartBytes Int
  deriving stock (Show)

instance Arbitrary PartBytes where
  arbitrary = PartBytes <$> elements [1, 1000, 7000, 1000000]

-- | Some thousands of records with a key of 8 bytes and a payload of 4, of
-- so many different keys: some keys come again and again.
someRecords :: Gen Word64 -> Gen [ByteString]
someRecords keys = do
  count <- choose (0, 3000)
  chosen <- vectorOf count keys
  pure [bytesOf (mix key) <> payloadOf i | (i, key) <- zip [0 ..] chosen]

-- | The file and the directory of an index of these records, with keys of 8
-- bytes and payloads of 4, for each count of tasks and memory, all in one
-- build. The records come in two files.
indexesOf :: FilePath -> Bool -> Int -> [(Int, Int)] -> [ByteString] -> IO [(ByteString, ByteString)]
indexesOf temporary seeded partBytes ways input = do
  let store = temporary </> "store"
      named = [("i" <> BC.pack (show i), way) | (i, way) <- zip [0 :: Int ..] ways]
      (first, second) = splitAt (length input `div` 3) input
      inputs = [temporary </> "first", temporary </> "second"]
  mapM_ (\(path, part) -> BS.writeFile path (BS.concat part)) (zip inputs [first, second])
  Right builder <- create store Schema {arrays = [], slots = [], indexes = [IndexSpec {name, keySize = 8, fingerprint = 2, payload = 4, seeded} | (name, _) <- named], runs = []}
  forM_ named $ \(name, (tasks, memory)) -> addIndexWith partBytes builder name tasks memory inputs
  Right () <- commit builder bare
  Right manifest <- decodeManifest <$> BS.readFile (store </> "manifest")
  forM named $ \(name, _) -> do
    [index] <- pure [e | e <- manifest.indexes, e.name == name]
    (,) <$> BS.readFile (store </> fileNameText index.file) <*> BS.readFile (store </> fileNameText index.directory)

-- | Every file of a folder with its bytes.
contentsOf :: FilePath -> IO [(FilePath, ByteString)]
contentsOf folder = listDirectory folder >>= mapM (\name -> (,) name <$> BS.readFile (folder </> name)) . sort

infix 1 `shouldReturnLeft`

-- | A left answer that satisfies a test.
shouldReturnLeft :: (Show a) => IO (Either BuildFailure a) -> (BuildFailure -> Bool) -> Expectation
shouldReturnLeft action check =
  action >>= \case
    Left failure | check failure -> pure ()
    other -> expectationFailure ("got " <> show other)

isBadTable :: Name -> BuildFailure -> Bool
isBadTable name = \case
  BadTable other _ -> other == name
  _ -> False

isBadSchema :: BuildFailure -> Bool
isBadSchema = \case
  BadSchema _ -> True
  _ -> False

-- | Every kind of table: an array of 4 bytes, slots of 8 with a stamp of
-- 4, a seeded index of 32-byte keys, one of 8-byte keys as they are, and
-- a run of 3-byte keys.
schema :: Schema
schema =
  Schema
    { arrays = [ArraySpec {name = "blocks", recordSize = 4}],
      slots = [SlotSpec {name = "spenders", recordSize = 8, stampSize = 4}],
      indexes = [IndexSpec {name = "txids", keySize = 32, fingerprint = 2, payload = 4, seeded = True}, plainSpec],
      runs = [runSpec]
    }

plainSpec :: IndexSpec
plainSpec = IndexSpec {name = "plain", keySize = 8, fingerprint = 2, payload = 2, seeded = False}

runSpec :: RunSpec
runSpec = RunSpec {name = "addresses", keySize = 3, combine = \_ _ newer -> newer}

-- | A schema of the run alone.
runOnly :: Schema
runOnly = Schema {arrays = [], slots = [], indexes = [], runs = [runSpec]}

finish :: Finish
finish = finishWith [("blocks", 5), ("spenders", 6)] [("spenders", 10)]

-- | The finish of the tests with these counts and bounds.
finishWith :: [(Name, Word64)] -> [(Name, Word64)] -> Finish
finishWith counts bounds = Finish {step = StepId 7 "\1\2", keep = 3, counts, bounds, tags = [("store-version", "35")]}

-- | The finish of a folder with no arrays and no slots.
bare :: Finish
bare = finishWith [] []

blockRecords :: [ByteString]
blockRecords = [BS.pack [i, i, i, i] | i <- [1 .. 5]]

-- | Six slots: their records, and what a view of bound 10 sees.
slotRecords :: [(ByteString, Maybe ByteString)]
slotRecords =
  [ (filled 3 "abcd", Just (filled 3 "abcd")),
    (empty, Nothing),
    (filled 9 "efgh", Just (filled 9 "efgh")),
    (empty, Nothing),
    (filled 0 "ijkl", Just (filled 0 "ijkl")),
    (empty, Nothing)
  ]
  where
    filled :: Word8 -> ByteString -> ByteString
    filled stamp rest = BS.pack [0, 0, 0, stamp] <> rest
    empty = BS.replicate 8 0xff

-- | 700 keys of 32 bytes, spread, so that the index has 2 bucket bits.
txids :: [ByteString]
txids = [BS.concat [bytesOf (mix (i * 4 + b)) | b <- [0 .. 3]] | i <- [1 .. 700]]

-- | 300 keys of 8 bytes, as they are.
plainKeys :: [ByteString]
plainKeys = [bytesOf (mix (i + 100000)) | i <- [1 .. 300]]

-- | A number mixed, as by SplitMix, so that keys spread over buckets.
mix :: Word64 -> Word64
mix n = let a = (n `xor` (n `shiftR` 30)) * 0xbf58476d1ce4e5b9; b = (a `xor` (a `shiftR` 27)) * 0x94d049bb133111eb in b `xor` (b `shiftR` 31)

-- | The 8 bytes of a number, the most significant first.
bytesOf :: Word64 -> ByteString
bytesOf n = BS.pack [fromIntegral (n `shiftR` (8 * k)) | k <- [7, 6 .. 0]]

payloadOf :: Int -> ByteString
payloadOf i = BS.pack [fromIntegral (i `shiftR` 24), fromIntegral (i `shiftR` 16), fromIntegral (i `shiftR` 8), fromIntegral i]

-- | 300 records of rising keys, some values past a block of 4,096 bytes.
runRecords :: [(ByteString, ByteString)]
runRecords = [(BS.pack [0, fromIntegral (i `div` 256), fromIntegral i], BS.replicate (if i `mod` 50 == 0 then 5000 else i `mod` 17 + 1) (fromIntegral i)) | i <- [2 .. 301 :: Int]]

-- | The txids in two bucket files, under a folder of their own.
txidInputs :: FilePath -> IO [FilePath]
txidInputs temporary = do
  createDirectory (temporary </> "in")
  let records = [key <> payloadOf i | (i, key) <- zip [0 ..] txids]
      (first, second) = splitAt 333 records
  forM [("a", first), ("b", second)] $ \(name, part) -> do
    BS.writeFile (temporary </> "in" </> name) (BS.concat part)
    pure (temporary </> "in" </> name)

writeArrays :: Builder -> IO ()
writeArrays builder = do
  BS.writeFile (pathOf builder "blocks") (BS.concat blockRecords)
  BS.writeFile (pathOf builder "spenders") (BS.concat (map fst slotRecords))

runAll :: Builder -> IO ()
runAll builder = do
  (put, end) <- addRun builder "addresses"
  mapM_ (uncurry put) runRecords
  end

-- | Every table built: the txids in parts of 1,000 bytes, the plain
-- index in one part.
buildAll :: FilePath -> [FilePath] -> IO Builder
buildAll folder inputs = do
  Right builder <- create folder schema
  writeArrays builder
  addIndexWith 1000 builder "txids" 3 4000 inputs
  plainInput <- pure (folder </> ".." </> "plain-input")
  BS.writeFile plainInput (BS.concat [key <> BS.drop 2 (payloadOf i) | (i, key) <- zip [0 ..] plainKeys])
  addIndex builder "plain" 2 1000000 [plainInput]
  runAll builder
  pure builder

-- | Whether each key finds its payload, the number of the key, among its
-- candidates in an index of the folder.
lookups :: FilePath -> IndexEntry -> KeyCut -> [ByteString] -> IO [Bool]
lookups folder entry cut keys = do
  let layout = HashLayout {bucketBits = entry.bucketBits, fingerprintSize = entry.fingerprint, payloadSize = entry.payload, cut}
  Right directory <- loadDirectory layout <$> BS.readFile (folder </> fileNameText entry.directory)
  file <- bytesFile <$> BS.readFile (folder </> fileNameText entry.file)
  forM (zip [0 ..] keys) $ \(i, key) -> do
    Right found <- candidates HashIndex {directory, file} key
    pure (BS.drop (4 - entry.payload) (payloadOf i) `elem` found)

-- | The value of a key in a run, from the one block that its table
-- gives, as the handle reads it.
valueIn :: RunFile -> ByteString -> IO (Maybe ByteString)
valueIn run key = case blockNumber run.keys key of
  Nothing -> pure Nothing
  Just block -> readBlocks run block (block + 1) >>= \records -> either fail pure (walk records 0)
  where
    walk part at
      | at >= BS.length part = Right Nothing
      | otherwise = runRecordAt 3 part at Left $ \other value size ->
          if other == key then Right (Just value) else walk part (at + size)
