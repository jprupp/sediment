{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The handle: open with its recovery and refusals, push, rollback,
-- views and their reads, over files written by hand and the layer.
module Sediment.HandleSpec
  ( spec,

    -- * For the specs of the fold
    schema,
    options,
    Tables (..),
    tablesOf,
    withOpen,
    withCurrent,
    pushed,
    rolledBack,
    hashOf,
    idKey,
    runKeys,
    tagKeys,
    combineOf,
    Model (..),
    modelSlots,
    modelReads,
    observe,
    genContents,
  )
where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (bracket, throwIO)
import Control.Monad (forM, forM_, when)
import Data.Bits (shiftL)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Word (Word32, Word64, Word8)
import Sediment.Allocated (allocatedFor)
import Sediment.Folder (withFolder)
import Sediment.Handle
import Sediment.HashIndex qualified as HashIndex
import Sediment.Manifest.Typed (Form (..), formatName, formatVersion)
import Sediment.Schema
import Sediment.Seeded (keyed, newSeed, seedFromBytes)
import Sediment.Slots (UndoList (..), encodeUndo)
import Sediment.Written
import System.Directory (doesFileExist, getFileSize, listDirectory, removeFile)
import System.FilePath ((</>))
import System.Posix.IO (closeFd)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "open" $ do
    it "makes an empty folder, and opens it again" $ withFolder $ \folder -> do
      withOpen folder schema options $ \sediment -> do
        settled sediment `shouldReturn` Nothing
        view <- current sediment
        viewStep view `shouldBe` Nothing
        count view (tablesOf sediment).blk `shouldBe` 0
        slotCount view (tablesOf sediment).sp `shouldBe` 0
        find view (tablesOf sediment).last "\0\1" `shouldReturn` Nothing
        release view
      names <- listDirectory folder
      sort names `shouldBe` sort (["manifest", "writer.lock", "blk.arr", "sp.slt", "tq.slt", "ids.0.idx", "ids.0.dir"] <> concat [[fileOf name ".0.run", fileOf name ".0.keys"] | name <- ["last", "acts"]])
      withOpen folder schema options $ \sediment -> settled sediment `shouldReturn` Nothing
    it "writes a manifest whose first line is the format's name and version" $ withFolder $ \folder -> do
      withOpen folder schema options (const (pure ()))
      bytes <- BS.readFile (folder </> "manifest")
      take 1 (BC.lines bytes) `shouldBe` [formatName <> " " <> BC.pack (show formatVersion)]
    it "refuses a folder whose lock is held, and opens it once let go" $ withFolder $ \folder ->
      withOpen folder schema options $ \first -> do
        refusal folder schema options `shouldReturn` Just (LockHeld (folder </> "writer.lock"))
        close first
        withOpen folder schema options (const (pure ()))
    it "refuses another schema, another keep and a bad manifest" $ withFolder $ \folder -> do
      withOpen folder schema options (const (pure ()))
      refusal folder Schema {arrays = schema.arrays, slots = schema.slots, indexes = schema.indexes, runs = take 1 schema.runs} options `shouldReturn'` isOtherSchema
      refusal folder Schema {arrays = [ArraySpec {name = "blk", recordSize = 4}], slots = schema.slots, indexes = schema.indexes, runs = schema.runs} options `shouldReturn'` isOtherSchema
      refusal folder schema options {keep = 7} `shouldReturn` Just (OtherKeep options.keep 7)
      bytes <- BS.readFile (folder </> "manifest")
      BS.writeFile (folder </> "manifest") (BS.take 40 bytes)
      refusal folder schema options `shouldReturn'` \case
        Just (BadManifest _) -> True
        _ -> False
      BS.writeFile (folder </> "manifest") ("sediment-manifest 9\n" <> BS.drop 20 bytes)
      refusal folder schema options `shouldReturn` Just (OtherVersion 9)
      BS.writeFile (folder </> "manifest") bytes
      withOpen folder schema options (const (pure ()))
    it "refuses a schema that it cannot keep" $ withFolder $ \folder -> do
      let index = head' schema.indexes
      refusal folder (withIndex index {fingerprint = 1}) options `shouldReturn'` isBadSchema
      refusal folder (withIndex index {seeded = False}) options `shouldReturn'` isBadSchema
      refusal folder schema options {foldEvery = 0} `shouldReturn'` isBadSchema
      listDirectory folder `shouldReturn` []
    it "refuses a folder with tables and no manifest, and changes nothing in it" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      removeFile (folder </> "manifest")
      BS.writeFile (folder </> "undo") "an undo list"
      BS.writeFile (folder </> "writer.lock") ""
      let contentsOf = listDirectory folder >>= mapM (\name -> (,) name <$> BS.readFile (folder </> name)) . sort
      held <- contentsOf
      refusal folder schema options `shouldReturn'` \case
        Just (NoManifest names) -> "blk.arr" `elem` names && "sp.slt" `elem` names && "ids.0.idx" `elem` names
        _ -> False
      contentsOf `shouldReturn` held
    it "refuses it for one file of any table with a record" $
      forM_ ["blk.arr", "sp.slt", "ids.4.idx", "last.4.run", "last.4.keys", "ids.0.idx.3.new"] $ \name -> withFolder $ \folder -> do
        BS.writeFile (folder </> name) "x"
        refusal folder schema options `shouldReturn` Just (NoManifest [name])
        BS.readFile (folder </> name) `shouldReturn` "x"
        sort <$> listDirectory folder `shouldReturn` sort [name, "writer.lock"]
    it "makes the folder that a crash stopped it from making, at each file" $ withFolder $ \made -> do
      withOpen made schema options (const (pure ()))
      names <- filter (`notElem` ["manifest", "writer.lock"]) . sort <$> listDirectory made
      forM_ [0 .. length names] $ \n -> withFolder $ \folder -> do
        forM_ (take n names) $ \name -> BS.readFile (made </> name) >>= BS.writeFile (folder </> name)
        when (n == length names) (BS.writeFile (folder </> "manifest.new") "half a mani")
        withOpen folder schema options $ \sediment -> settled sediment `shouldReturn` Nothing
        doesFileExist (folder </> "manifest.new") `shouldReturn` False
    it "is closed, with its files closed, when the system refuses to close one" $ withFolder $ \folder -> do
      Right sediment <- open folder schema options
      now <- publishedNow sediment
      -- The lock closed behind the handle: its close fails
      closeFd sediment.lock
      close sediment `shouldThrow` anyIOException
      readTVarIO now.opened.shut `shouldReturn` True
      close sediment
      current sediment `shouldThrow'` "Sediment: the handle is closed"
      withOpen folder schema options (const (pure ()))
    it "takes the folder back to its manifest" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      -- What a fold that did not commit leaves: a fill under the undo
      -- list, records past the counts, files that no manifest names
      BS.appendFile (folder </> "blk.arr") "zzzyyy"
      writeSlot folder "sp" 3 2 (BS.pack [7, 1, 1])
      BS.appendFile (folder </> "sp.slt") (BS.replicate 6 0xff)
      BS.writeFile (folder </> "undo") (encodeUndo UndoList {generation = 2, filled = [("sp", [2])]})
      BS.writeFile (folder </> "last.2.run") "junk"
      BS.writeFile (folder </> "manifest.new") "junk"
      BS.writeFile (folder </> "notes.txt") "kept"
      withOpen folder schema options $ \sediment -> do
        getFileSize (folder </> "blk.arr") `shouldReturn` 6
        BS.readFile (folder </> "sp.slt") `shouldReturn` BS.concat (snd (baseContents.slotRecords Map.! "sp"))
        mapM (doesFileExist . (folder </>)) ["undo", "last.2.run", "manifest.new", "notes.txt"] `shouldReturn` [False, False, False, True]
        settled sediment `shouldReturn` baseContents.settledStep
    it "opens with an empty layer on the old floor: the caller pushes again" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      let model = Model {files = baseContents, steps = []}
          step10 = stepOf model 10 sampleSeed
      withOpen folder schema options $ \sediment -> do
        pushed sediment step10 >>= release
        settled sediment `shouldReturn` baseContents.settledStep
      withOpen folder schema options $ \sediment -> do
        withCurrent sediment $ \view -> observe sediment view `shouldReturn` modelReads model
        view <- pushed sediment step10
        observe sediment view `shouldReturn` modelReads model {steps = [step10]}
        release view
  describe "push and rollback" $ do
    it "read every kind of table, over the files and the layer" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      withOpen folder schema options $ \sediment -> do
        let model0 = Model {files = baseContents, steps = []}
            step10 = withTags [("a", "new")] (stepOf model0 10 sampleSeed)
            model1 = model0 {steps = [step10]}
            step11 = stepOf model1 11 sampleSeed {branch = 1}
            model2 = model1 {steps = [step10, step11]}
            t = tablesOf sediment
        early <- current sediment
        observe sediment early `shouldReturn` modelReads model0
        view1 <- pushed sediment step10
        observe sediment view1 `shouldReturn` modelReads model1
        view2 <- pushed sediment step11
        observe sediment view2 `shouldReturn` modelReads model2
        -- A few reads by hand, so that the model is not the only judge
        count view2 t.blk `shouldBe` 2 + 2
        element view2 t.blk 1 2 `shouldReturn` "defnew"
        slot view2 t.sp 0 9 `shouldReturn` ([Just (BS.pack [1, 9, 9]), Nothing, Nothing, Just (BS.pack [3, 9, 9])] <> replicate 4 Nothing)
        tag view2 "a" `shouldBe` Just "new"
        tag view2 "b" `shouldBe` Just "old"
        find view2 t.last "\0\0" `shouldReturn` Nothing
        find view2 t.acts "\0\1" `shouldReturn` Just "Sxyzqq"
        find view2 t.acts "\0" `shouldReturn` Nothing
        candidates view2 t.ids "\0\0\0" `shouldReturn` []
        -- Rollback
        back <- rolledBack sediment step10.id
        observe sediment back `shouldReturn` modelReads model1
        outcome (rollback sediment (StepId 9 "nope")) `shouldReturn'` either (== NotHeld (StepId 9 "nope")) (const False)
        outcome (rollback sediment (StepId 8 "x")) `shouldReturn'` either (== TooDeep (fromJust baseContents.settledStep) (StepId 8 "x")) (const False)
        outcome (push sediment step10) `shouldReturn'` either (== NotNext 11 step10.id) (const False)
        outcome (push sediment (withTags [("a b", "c")] step11)) `shouldReturn'` \case
          Left (Malformed _) -> True
          _ -> False
        -- The views taken before read as they did
        observe sediment early `shouldReturn` modelReads model0
        observe sediment view2 `shouldReturn` modelReads model2
        mapM_ release [early, view1, view2, back]
    it "keeps the files of a view open until its last release, past close" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      Right sediment <- open folder schema options
      let t = tablesOf sediment
      view <- current sediment
      close sediment
      close sediment
      readTVarIO view.opened.shut `shouldReturn` False
      element view t.blk 0 2 `shouldReturn` "abcdef"
      release view
      readTVarIO view.opened.shut `shouldReturn` True
      release view
    it "refuses a step whose bounds or fills a fold could not take back, and publishes nothing" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      withOpen folder schema options $ \sediment -> do
        let model = Model {files = baseContents, steps = []}
            step10 = stepOf model 10 sampleSeed {grow = 0}
            -- The bounds before are 5 for sp and 300 for tq
            sp bounds stamps = step10 {fills = [("sp", [(1, BS.pack [stamp, 0, 0]) | stamp <- stamps])], bounds = [("sp", bound) | bound <- bounds]} :: Step
            refused step =
              outcome (push sediment step) `shouldReturn'` \case
                Left (Malformed _) -> True
                _ -> False
            taken step = do
              pushed sediment step >>= release
              rolledBack sediment (fromJust baseContents.settledStep) >>= release
        -- A bound that falls, with fills and without
        refused (sp [4] [])
        refused (sp [4] [3])
        -- A stamp below the bound before, at the step's, above it, empty
        refused (sp [8] [4])
        refused (sp [8] [8])
        refused (sp [8] [5, 9])
        refused (sp [1000] [255])
        refused (sp [5] [5])
        -- No bound for a table filled or grown; two bounds
        refused (sp [] [5])
        refused (sp [] []) {grown = [("sp", 1)]}
        refused (sp [6, 7] [5])
        withCurrent sediment $ \view -> observe sediment view `shouldReturn` modelReads model
        -- The edges that it takes
        taken (sp [8] [5, 7])
        taken (sp [255] [254])
        taken (sp [5] [])
        taken (sp [] [])
        -- The bound before is the newest step's, not the files'
        pushed sediment (sp [8] [7]) >>= release
        let step11 = stepOf model {steps = [sp [8] [7]]} 11 sampleSeed {grow = 0}
        refused step11 {bounds = [("sp", 7), ("tq", 301)]}
        refused step11 {fills = [("sp", [(2, BS.pack [7, 0, 0])])]}
        pushed sediment step11 {fills = [("sp", [(2, BS.pack [8, 0, 0])])]} >>= release
    it "lets the view of a bracket go after its action, also when the action throws" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      withOpen folder schema options $ \sediment -> do
        let model = Model {files = baseContents, steps = []}
            step10 = stepOf model 10 sampleSeed
            -- The views of the files, the handle's own included
            readersNow = publishedNow sediment >>= \now -> readTVarIO now.opened.readers
            throws :: IO a -> Expectation
            throws action = action `shouldThrow` (== userError "stop")
            stop view = do
              observed <- readersNow
              viewStep view `seq` observed `shouldBe` 2
              throwIO (userError "stop") :: IO ()
        withView sediment (observe sediment) `shouldReturn` modelReads model
        readersNow `shouldReturn` 1
        throws (withView sediment stop)
        readersNow `shouldReturn` 1
        -- The change stays when the action throws
        throws (withPushed sediment step10 stop)
        readersNow `shouldReturn` 1
        withView sediment (pure . viewStep) `shouldReturn` Just step10.id
        withPushed sediment step10 (const (pure ())) `shouldReturn` Left (NotNext 11 step10.id)
        throws (withRolledBack sediment (fromJust baseContents.settledStep) stop)
        readersNow `shouldReturn` 1
        withView sediment (pure . viewStep) `shouldReturn` baseContents.settledStep
        withPushed sediment step10 (observe sediment) `shouldReturn` Right (modelReads model {steps = [step10]})
        readersNow `shouldReturn` 1
    it "refuses a read of a view that was released" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      withOpen folder schema options $ \sediment -> do
        let t = tablesOf sediment
            released :: IO a -> Expectation
            released action = action `shouldThrow` (== userError "Sediment: a read of a view that was released")
        view <- current sediment
        next <- range view t.last "\0\0"
        release view
        released (element view t.blk 0 1)
        released (slot view t.sp 0 1)
        released (candidates view t.ids (idKey 0))
        released (find view t.last "\0\0")
        released (finds view t.last ["\0\0"])
        released (range view t.last "\0\0")
        released next
  describe "stamp and bound (test 3)" $
    it "reads a fill in the file at or above the bound as empty, and the layer's value over it" $
      withFolder $ \folder -> do
        seed <- newSeed
        _ <- writeFolder folder schema options.keep seed baseContents
        withOpen folder schema options $ \sediment -> do
          let t = tablesOf sediment
          early <- current sediment
          -- A fold in progress: fills straight to the files, stamps at and
          -- above the bound (5 for sp, 300 for tq), one of them torn
          writeSlot folder "sp" 3 1 (BS.pack [5, 8, 8])
          writeSlot folder "sp" 3 2 (BS.pack [200, 8, 8])
          writeSlot folder "tq" 4 0 (BS.pack [0x01, 0x2c, 8, 8])
          writeSlot folder "tq" 4 1 (BS.pack [0xff, 0x2d, 0xff, 0xff])
          slot early t.sp 0 4 `shouldReturn` [Just (BS.pack [1, 9, 9]), Nothing, Nothing, Just (BS.pack [3, 9, 9])]
          slot early t.tq 0 3 `shouldReturn` [Nothing, Nothing, Just (BS.pack [0x01, 0x2b, 7, 7])]
          -- The step that the fold writes, in the layer: its value is given
          let step10 = (stepOf Model {files = baseContents, steps = []} 10 sampleSeed) {fills = [("sp", [(1, BS.pack [5, 8, 8])]), ("tq", [(0, BS.pack [0x01, 0x2c, 8, 8])])]}
          view <- pushed sediment step10
          slot view t.sp 0 4 `shouldReturn` [Just (BS.pack [1, 9, 9]), Just (BS.pack [5, 8, 8]), Nothing, Just (BS.pack [3, 9, 9])]
          slot view t.tq 0 3 `shouldReturn` [Just (BS.pack [0x01, 0x2c, 8, 8]), Nothing, Just (BS.pack [0x01, 0x2b, 7, 7])]
          slot early t.sp 1 1 `shouldReturn` [Nothing]
          mapM_ release [early, view]
  describe "the memory that a read allocates" $ do
    it "is the same for a record of the files, however many steps the layer has" $ withFolder $ \folder -> do
      seed <- newSeed
      _ <- writeFolder folder schema options.keep seed baseContents
      withOpen folder schema options $ \sediment -> do
        let elementsNow = withView sediment $ \view ->
              allocatedFor (replicate 1000 1) (\n -> element view (tablesOf sediment).blk n 1)
        bare <- elementsNow
        -- 31 steps are five segments
        forM_ [10 .. 40] $ \height ->
          pushed sediment (stepOf Model {files = baseContents, steps = []} height sampleSeed) {fills = []} >>= release
        layered <- elementsNow
        abs (layered - bare) `shouldSatisfy` (< 100)
    it "has one hash of a key for all the tiers of an index" $ do
      let seed = fromJust (seedFromBytes (BS.pack [0 .. 15]))
          sought = map idKey [4 .. 255]
          tier = [(idKey n, BS.pack [fromIntegral n, 1]) | n <- [0 .. 3]]
          -- The bytes for the candidates of the index with these tiers, and
          -- for those of its last tier alone
          allocatedWith tiers = withFolder $ \folder -> do
            _ <- writeFolder folder schema options.keep seed baseContents {indexEntries = Map.fromList [("ids", tiers)]}
            withOpen folder schema options $ \sediment -> withView sediment $ \view -> do
              let readers = view.opened.indexes Map.! "ids"
              length readers `shouldBe` length tiers
              every <- allocatedFor sought (fmap length . candidates view (tablesOf sediment).ids)
              alone <- allocatedFor sought (\key -> HashIndex.candidates (last readers) key >>= either (fail . show) (pure . length))
              pure (every, alone)
      (one, _) <- allocatedWith [tier]
      (two, alone) <- allocatedWith [tier, tier]
      hash <- allocatedFor sought (pure . keyed seed)
      -- The second tier costs what it costs alone, less a hash
      (two - one, alone, hash) `shouldSatisfy` \(second, alone', hash') -> second < alone' - hash' `div` 2
  describe "the handle against a model" $
    modifyMaxSuccess (const 10) $
      prop "gives the reads of the model after any push and rollback, in every view kept" $
        forAll genContents $ \contents -> forAll (choose (20, 40) >>= \n -> vectorOf n genOp) $ \ops ->
          ioProperty (withFolder (\folder -> runModel folder contents ops))

-- * The schema

schema :: Schema
schema =
  Schema
    { arrays = [ArraySpec {name = "blk", recordSize = 3}],
      slots = [SlotSpec {name = "sp", recordSize = 3, stampSize = 1}, SlotSpec {name = "tq", recordSize = 4, stampSize = 2}],
      indexes = [IndexSpec {name = "ids", keySize = 4, fingerprint = 2, payload = 2, seeded = True}],
      runs = [RunSpec {name = "last", keySize = 2, combine = \_ _ newer -> newer}, RunSpec {name = "acts", keySize = 2, combine = acts}]
    }

options :: Options
options = Options {keep = 5, foldEvery = 2, joinAbove = 1000000}

-- | A value is an action on a string: empty deletes it, @S@ sets it,
-- @A@ appends to it (as in the spec of the layer).
acts :: ByteString -> ByteString -> ByteString -> ByteString
acts _ older newer = case BC.uncons newer of
  Just ('A', more) -> case BC.uncons older of
    Just (kind, was) -> BC.cons kind (was <> more)
    Nothing -> BC.cons 'S' more
  _ -> newer

combineOf :: Name -> ByteString -> ByteString -> ByteString -> ByteString
combineOf "acts" = acts
combineOf _ = \_ _ newer -> newer

data Tables = Tables
  { blk :: ArrayTable,
    sp :: SlotsTable,
    tq :: SlotsTable,
    ids :: IndexTable,
    last :: RunTable,
    acts :: RunTable
  }

tablesOf :: Sediment -> Tables
tablesOf sediment =
  Tables
    { blk = fromJust (arrayTable sediment "blk"),
      sp = fromJust (slotsTable sediment "sp"),
      tq = fromJust (slotsTable sediment "tq"),
      ids = fromJust (indexTable sediment "ids"),
      last = fromJust (runTable sediment "last"),
      acts = fromJust (runTable sediment "acts")
    }

-- * Helpers

withOpen :: FilePath -> Schema -> Options -> (Sediment -> IO a) -> IO a
withOpen folder schema' options' =
  bracket (open folder schema' options' >>= either (\why -> fail ("open: " <> show why)) pure) close

withCurrent :: Sediment -> (View -> IO a) -> IO a
withCurrent sediment = bracket (current sediment) release

-- | An action whose view is never used throws this error.
shouldThrow' :: IO a -> String -> Expectation
shouldThrow' action why = action `shouldThrow` (== userError why)

-- | The refusal of an open, or 'Nothing' when it opened.
refusal :: FilePath -> Schema -> Options -> IO (Maybe OpenFailure)
refusal folder schema' options' =
  open folder schema' options' >>= \case
    Left failure -> pure (Just failure)
    Right sediment -> Nothing <$ close sediment

shouldReturn' :: (Show a) => IO a -> (a -> Bool) -> Expectation
shouldReturn' action check = action >>= (`shouldSatisfy` check)

isOtherSchema, isBadSchema :: Maybe OpenFailure -> Bool
isOtherSchema = \case
  Just (OtherSchema _) -> True
  _ -> False
isBadSchema = \case
  Just (BadSchema _) -> True
  _ -> False

-- | The schema with another index.
withIndex :: IndexSpec -> Schema
withIndex index = Schema {arrays = schema.arrays, slots = schema.slots, indexes = [index], runs = schema.runs}

-- | The failure of a change, or the release of its view.
outcome :: IO (Either e View) -> IO (Either e ())
outcome change = change >>= either (pure . Left) (fmap Right . release)

-- | A step with other tags.
withTags :: [(ByteString, ByteString)] -> Step -> Step
withTags tags' step = Step {id = step.id, appended = step.appended, grown = step.grown, fills = step.fills, bounds = step.bounds, entries = step.entries, records = step.records, tags = tags'}

head' :: [a] -> a
head' = \case
  x : _ -> x
  [] -> error "empty"

pushed :: Sediment -> Step -> IO View
pushed sediment step = push sediment step >>= either (\why -> fail ("push: " <> show why)) pure

rolledBack :: Sediment -> StepId -> IO View
rolledBack sediment target = rollback sediment target >>= either (\why -> fail ("rollback: " <> show why)) pure

-- | Writes a record straight into a file of slots, as a fold does.
writeSlot :: FilePath -> Name -> Int -> Word64 -> ByteString -> IO ()
writeSlot folder name size number record = do
  bytes <- BS.readFile path
  let at = fromIntegral number * size
  when (BS.length bytes < at + size) (fail "writeSlot: past the end")
  BS.length bytes `seq` BS.writeFile path (BS.take at bytes <> record <> BS.drop (at + size) bytes)
  where
    path = folder </> fileOf name ".slt"

hashOf :: Word8 -> Word32 -> ByteString
hashOf branch height = BS.pack [branch, fromIntegral height, fromIntegral (height `div` 256)]

empty3, empty4 :: ByteString
empty3 = BS.replicate 3 0xff
empty4 = BS.replicate 4 0xff

-- | Files with something in each table, at step 9: slot bounds 5 and
-- 300, two tiers of the index and of each run.
baseContents :: Contents
baseContents =
  Contents
    { settledStep = Just (StepId 9 (hashOf 0 9)),
      arrayRecords = Map.fromList [("blk", "abcdef")],
      slotRecords =
        Map.fromList
          [ ("sp", (5, [BS.pack [1, 9, 9], empty3, empty3, BS.pack [3, 9, 9]])),
            ("tq", (300, [empty4, empty4, BS.pack [0x01, 0x2b, 7, 7]]))
          ],
      indexEntries =
        Map.fromList
          [("ids", [[(idKey 0, BS.pack [0, 1]), (idKey 1, BS.pack [1, 1])], [(idKey 0, BS.pack [0, 2])]])],
      runRecords =
        Map.fromList
          [ ("last", [[(BS.pack [0, 0], "a"), (BS.pack [0, 2], "b")], [(BS.pack [0, 2], "")]]),
            ("acts", [[(BS.pack [0, 1], "Sx"), (BS.pack [0, 1], "Ay")], [(BS.pack [0, 1], "Az"), (BS.pack [1, 1], "Sk")]])
          ],
      runForm = Zstd,
      manifestTags = [("a", "old"), ("b", "old")]
    }

sampleSeed :: StepSeed
sampleSeed =
  StepSeed
    { branch = 0,
      blk = [[110, 101, 119]],
      grow = 2,
      fillRaw = [],
      rise = 1,
      entryRaw = [(0, 3), (2, 1)],
      lasts = [(0, Nothing), (1, Just 66)],
      acted = [(1, 2, 113)],
      tagRaw = [(2, 99)]
    }

idKey :: Int -> ByteString
idKey i = BS.pack [0, 0, 0, fromIntegral i]

idKeys :: [ByteString]
idKeys = map idKey [0 .. 3]

runKeys :: [ByteString]
runKeys = [BS.pack [a, b] | a <- [0 .. 2], b <- [0 .. 2]]

-- | The keys of a run and keys of other sizes, some twice, as one batch.
askedTogether :: [ByteString]
askedTogether = [""] <> runKeys <> ["\0", "\0\0\0"] <> reverse runKeys

tagKeys :: [ByteString]
tagKeys = ["a", "b", "c"]

-- * The model

-- | The files and the steps above them.
data Model = Model {files :: Contents, steps :: [Step]}

modelTop :: Model -> Maybe StepId
modelTop model = case reverse model.steps of
  newest : _ -> Just newest.id
  [] -> model.files.settledStep

itemsOf :: Name -> [(Name, [a])] -> [a]
itemsOf name named = concat [items | (other, items) <- named, other == name]

arrayBytes :: Model -> Name -> ByteString
arrayBytes model name = Map.findWithDefault BS.empty name model.files.arrayRecords <> BS.concat [bytes | step <- model.steps, (other, bytes) <- step.appended, other == name]

modelSlots :: Model -> Name -> Int -> [Maybe ByteString]
modelSlots model name stampSize =
  [ case [record | step <- model.steps, (number, record) <- itemsOf name step.fills, number == fromIntegral i] of
      [] -> case drop i base of
        record : _ | stampOf record < bound -> Just record
        _ -> Nothing
      fills -> Just (List.last fills)
  | i <- [0 .. length base + fromIntegral grown - 1]
  ]
  where
    (bound, base) = Map.findWithDefault (0, []) name model.files.slotRecords
    grown = sum [n | step <- model.steps, (other, n) <- step.grown, other == name]
    stampOf record = BS.foldl' (\n b -> n `shiftL` 8 + fromIntegral b) 0 (BS.take stampSize record) :: Word64

-- | The bound of a slots table after the newest step.
modelBound :: Model -> Name -> Word64
modelBound model name = case [bound | step <- reverse model.steps, (other, bound) <- step.bounds, other == name] of
  bound : _ -> bound
  [] -> fst (Map.findWithDefault (0, []) name model.files.slotRecords)

modelCandidates :: Model -> ByteString -> [ByteString]
modelCandidates model key =
  [payload | tier <- Map.findWithDefault [] "ids" model.files.indexEntries, (other, payload) <- tier, other == key]
    <> [payload | step <- model.steps, (other, payload) <- itemsOf "ids" step.entries, other == key]

modelValues :: Model -> Name -> Map ByteString ByteString
modelValues model name =
  Map.mapMaybeWithKey (\key values -> combined key (reverse values)) $
    Map.fromListWith (<>) [(key, [value]) | (key, value) <- concat (Map.findWithDefault [] name model.files.runRecords) <> concat [itemsOf name step.records | step <- model.steps]]
  where
    combined key = \case
      [] -> Nothing
      values' -> case List.foldl' (combineOf name key) BS.empty values' of
        gone | BS.null gone -> Nothing
        result -> Just result

modelTag :: Model -> ByteString -> Maybe ByteString
modelTag model key = case [value | step <- reverse model.steps, (other, value) <- reverse step.tags, other == key] of
  value : _ -> Just value
  [] -> List.lookup key model.files.manifestTags

-- | Every read of a model, as text.
modelReads :: Model -> [(String, String)]
modelReads model =
  [("step", show (modelTop model))]
    <> [("blk count", show (BS.length blocks `div` 3))]
    <> [("blk " <> show (from, n), show (BS.take (3 * n) (BS.drop (3 * from) blocks))) | (from, n) <- arrayEdges (BS.length blocks `div` 3)]
    <> concat [slotReads name (modelSlots model name size) | (name, size) <- [("sp", 1), ("tq", 2)]]
    <> [("ids " <> show key, show (sort (modelCandidates model key))) | key <- idKeys]
    <> concat
      [ [(BC.unpack name <> " find " <> show key, show (Map.lookup key values)) | key <- runKeys]
          <> [(BC.unpack name <> " finds", show [Map.lookup key values | key <- askedTogether])]
          <> [(BC.unpack name <> " range " <> show from, show (filter ((>= from) . fst) (Map.toList values))) | from <- startKeys]
      | name <- ["last", "acts"],
        let values = modelValues model name
      ]
    <> [("tag " <> show key, show (modelTag model key)) | key <- tagKeys]
  where
    blocks = arrayBytes model "blk"
    slotReads name all' = (BC.unpack name <> " count", show (length all')) : [(BC.unpack name <> " " <> show (from, n), show (take n (drop from all'))) | (from, n) <- arrayEdges (length all')]

-- | Every read of a view, as text, in the order of 'modelReads'.
observe :: Sediment -> View -> IO [(String, String)]
observe sediment view = do
  let t = tablesOf sediment
      blocks = fromIntegral (count view t.blk)
  records <- forM (arrayEdges blocks) $ \(from, n) -> (,) ("blk " <> show (from, n)) . show <$> element view t.blk (fromIntegral from) n
  slotted <- forM [("sp", t.sp), ("tq", t.tq)] $ \(name, table) -> do
    let slotsHeld = fromIntegral (slotCount view table)
    reads' <- forM (arrayEdges slotsHeld) $ \(from, n) -> (,) (BC.unpack name <> " " <> show (from, n)) . show <$> slot view table (fromIntegral from) n
    pure ((BC.unpack name <> " count", show slotsHeld) : reads')
  found <- forM idKeys $ \key -> (,) ("ids " <> show key) . show . sort . filter (confirms key) <$> candidates view t.ids key
  runReads <- forM [("last", t.last), ("acts", t.acts)] $ \(name, table) -> do
    alone <- forM runKeys $ \key -> (,) (BC.unpack name <> " find " <> show key) . show <$> find view table key
    together <- finds view table askedTogether
    ranges <- forM startKeys $ \from -> (,) (BC.unpack name <> " range " <> show from) . show <$> (range view table from >>= pullAll)
    pure (alone <> [(BC.unpack name <> " finds", show together)] <> ranges)
  pure $
    [("step", show (viewStep view)), ("blk count", show blocks)]
      <> records
      <> concat slotted
      <> found
      <> concat runReads
      <> [("tag " <> show key, show (tag view key)) | key <- tagKeys]
  where
    -- A payload of the index starts with the last byte of its key
    confirms key payload = BS.take 1 payload == BS.drop 3 key

pullAll :: IO (Maybe a) -> IO [a]
pullAll next =
  next >>= \case
    Nothing -> pure []
    Just x -> (x :) <$> pullAll next

-- | Ranges around the ends of a table of so many records.
arrayEdges :: Int -> [(Int, Int)]
arrayEdges held = [(from, n) | from <- List.nub [0, 1, max 0 (held - 2), held, held + 1], n <- [0, 1, 3, held + 2]]

startKeys :: [ByteString]
startKeys = [BS.pack [0, 0], BS.pack [0, 1], BS.pack [1, 2], BS.pack [2, 2], BS.pack [255, 255]]

-- * Steps and changes

-- | What a step holds, before the model gives it its height and the
-- slots it may fill.
data StepSeed = StepSeed
  { branch :: Word8,
    blk :: [[Word8]],
    grow :: Word64,
    fillRaw :: [(Word64, Word8)],
    -- | how far the bound of each slots table rises; no fill when it is 0
    rise :: Word64,
    entryRaw :: [(Int, Word8)],
    lasts :: [(Int, Maybe Word8)],
    acted :: [(Int, Int, Word8)],
    tagRaw :: [(Int, Word8)]
  }
  deriving (Show)

data Op
  = Push StepSeed
  | -- | a rollback so many steps below the newest; with another hash
    Rollback Int Bool
  | -- | keep the current view, to read it again at the end
    Keep
  deriving (Show)

stepOf :: Model -> Word32 -> StepSeed -> Step
stepOf model height seed =
  Step
    { id = StepId height (hashOf seed.branch height),
      appended = [("blk", BS.concat (map BS.pack seed.blk))],
      grown = [("sp", seed.grow), ("tq", seed.grow)],
      fills =
        [ ("sp", [(raw `mod` slotsOf "sp" 1, BS.pack (stampOf "sp" 1 value <> [value, 1])) | mayFill "sp" 1, (raw, value) <- seed.fillRaw]),
          ("tq", [(raw `mod` slotsOf "tq" 2, BS.pack (stampOf "tq" 2 value <> [value, 2])) | mayFill "tq" 2, (raw, value) <- seed.fillRaw])
        ],
      bounds = [(name, modelBound model name + seed.rise) | name <- ["sp", "tq"]],
      entries = [("ids", [(idKey (i `mod` length idKeys), BS.pack [fromIntegral (i `mod` length idKeys), p]) | (i, p) <- seed.entryRaw])],
      records =
        [ ("last", [(keyOf i, maybe "" BS.singleton value) | (i, value) <- seed.lasts]),
          ("acts", [(keyOf i, action kind byte) | (i, kind, byte) <- seed.acted])
        ],
      tags = Map.toList (Map.fromList [(tagKeys !! (i `mod` length tagKeys), BS.singleton (0x21 + v `mod` 90)) | (i, v) <- seed.tagRaw])
    }
  where
    slotsOf name size = fromIntegral (length (modelSlots model name size)) + seed.grow
    mayFill name size = slotsOf name size > 0 && seed.rise > 0
    -- A stamp of so many bytes, from the bound before up to the step's
    stampOf :: Name -> Int -> Word8 -> [Word8]
    stampOf name size value = BS.unpack (BS.takeEnd size (BS.pack [fromIntegral (stamp `div` 256), fromIntegral stamp]))
      where
        stamp = modelBound model name + fromIntegral value `mod` seed.rise
    keyOf i = runKeys !! (i `mod` length runKeys)
    action :: Int -> Word8 -> ByteString
    action 0 _ = ""
    action 1 byte = BC.cons 'S' (BS.singleton byte)
    action _ byte = BC.cons 'A' (BS.singleton byte)

genStepSeed :: Gen StepSeed
genStepSeed = do
  branch <- choose (0, 3)
  blk <- short (vectorOf 3 arbitrary)
  grow <- choose (0, 2)
  fillRaw <- short ((,) <$> arbitrary <*> choose (0, 254))
  rise <- choose (0, 3)
  entryRaw <- short ((,) <$> choose (0, 100) <*> arbitrary)
  lasts <- short ((,) <$> choose (0, 100) <*> frequency [(1, pure Nothing), (3, Just <$> arbitrary)])
  acted <- short ((,,) <$> choose (0, 100) <*> choose (0, 2) <*> arbitrary)
  tagRaw <- short ((,) <$> choose (0, 100) <*> arbitrary)
  pure StepSeed {branch, blk, grow, fillRaw, rise, entryRaw, lasts, acted, tagRaw}
  where
    short gen = choose (0, 3) >>= \n -> vectorOf n gen

genOp :: Gen Op
genOp =
  frequency
    [ (70, Push <$> genStepSeed),
      (20, Rollback <$> frequency [(6, choose (0, 4)), (1, choose (5, 20))] <*> frequency [(6, pure False), (1, pure True)]),
      (5, pure Keep)
    ]

-- | Files of any content: with or without a step, one or two tiers.
genContents :: Gen Contents
genContents = do
  step <- oneof [pure Nothing, Just . (\h -> StepId h (hashOf 0 h)) <$> choose (0, 20)]
  blk <- BS.pack . concat <$> short (vectorOf 3 arbitrary)
  sp <- slotsOf 3 1 (choose (0, 20))
  tq <- slotsOf 4 2 (choose (250, 300))
  ids <- tiers $ (\i p -> (idKey i, BS.pack [fromIntegral i, p])) <$> choose (0, length idKeys - 1) <*> arbitrary
  lasts <- tiers $ (,) <$> elements runKeys <*> frequency [(1, pure ""), (3, BS.singleton <$> arbitrary)]
  acteds <- tiers $ (,) <$> elements runKeys <*> elements ["", "Sa", "Ab", "Sc", "Ad"]
  runForm <- elements [Zstd, Plain]
  tags <- Map.toList . Map.fromList <$> short ((,) <$> elements tagKeys <*> elements ["x", "y"])
  pure
    Contents
      { settledStep = step,
        arrayRecords = Map.fromList [("blk", blk)],
        slotRecords = Map.fromList [("sp", sp), ("tq", tq)],
        indexEntries = Map.fromList [("ids", ids)],
        runRecords = Map.fromList [("last", lasts), ("acts", acteds)],
        runForm,
        manifestTags = tags
      }
  where
    short gen = choose (0, 5) >>= \n -> vectorOf n gen
    tiers gen = choose (1, 2) >>= \n -> vectorOf n (List.sortOn fst <$> short gen)
    -- Stamps near the bound: below it, at it and above it
    slotsOf :: Int -> Int -> Gen Word64 -> Gen (Word64, [ByteString])
    slotsOf size stampSize bounds = do
      bound <- bounds
      let stamps = choose (max 0 bound - min bound 2, bound + 2)
      records <- short $ frequency [(1, pure (BS.replicate size 0xff)), (3, (\s -> BS.pack (take stampSize (stampBytes s)) <> BS.replicate (size - stampSize) 7) <$> stamps)]
      pure (bound, records)
    stampBytes :: Word64 -> [Word8]
    stampBytes s = [fromIntegral (s `div` 256), fromIntegral s]

-- | Runs the changes on the handle and the model, and compares every
-- read of each new view, then of each view kept, after close.
runModel :: FilePath -> Contents -> [Op] -> IO Property
runModel folder contents ops = do
  seed <- maybe (fail "seed") pure (seedFromBytes (BS.replicate 16 7))
  _ <- writeFolder folder schema options.keep seed contents
  kept <- newIORef []
  failures <- newIORef []
  bracket (open folder schema options >>= either (fail . show) pure) close $ \sediment -> do
    let checkOn what view model = do
          seen <- observe sediment view
          let wanted = modelReads model
          when (seen /= wanted) $
            modifyIORef' failures (<> [what <> ": " <> show (take 1 [(w, s) | (w, s) <- zip wanted seen, w /= s])])
        go _ [] = pure ()
        go model ((number, op) : rest) = case op of
          Keep -> do
            view <- current sediment
            modifyIORef' kept ((view, model) :)
            go model rest
          Push seedOf -> do
            let height = maybe 0 (\top -> top.height + 1) (modelTop model)
                step = stepOf model height seedOf
                model' = model {steps = model.steps <> [step]}
            push sediment step >>= \case
              Left why -> modifyIORef' failures (<> ["op " <> show number <> ": push refused: " <> show why]) >> go model rest
              Right view -> checkOn ("op " <> show (number :: Int)) view model' >> release view >> go model' rest
          Rollback depth other -> case modelTop model of
            Nothing -> go model rest
            Just newest
              | fromIntegral newest.height < depth -> go model rest
              | otherwise -> do
                  let height = newest.height - fromIntegral depth
                      hash = if other then hashOf 255 height else hashAt model height
                      target = StepId height hash
                      expected = modelRollback target model
                  rollback sediment target >>= \case
                    Right view -> case expected of
                      Right model' -> checkOn ("op " <> show number) view model' >> release view >> go model' rest
                      Left why -> do
                        modifyIORef' failures (<> ["op " <> show number <> ": rollback taken, the model refused: " <> show why])
                        release view
                        go model rest
                    Left why
                      | Left why == fmap (const ()) expected -> go model rest
                      | otherwise -> modifyIORef' failures (<> ["op " <> show number <> ": rollback gave " <> show why <> ", the model " <> show (fmap (const ()) expected)]) >> go model rest
    go Model {files = contents, steps = []} (zip [1 ..] ops)
    -- The views kept, after the changes and after close
    views <- readIORef kept
    forM_ (zip [1 :: Int ..] views) $ \(i, (view, model)) -> checkOn ("kept view " <> show i) view model
    close sediment
    forM_ (zip [1 :: Int ..] views) $ \(i, (view, model)) -> checkOn ("kept view after close " <> show i) view model >> release view
  found <- readIORef failures
  pure (counterexample (unlines found) (null found))

hashAt :: Model -> Word32 -> ByteString
hashAt model height = case [step.id.hash | step <- model.steps, step.id.height == height] <> [settledId.hash | Just settledId <- [model.files.settledStep], settledId.height == height] of
  hash : _ -> hash
  [] -> hashOf 0 height

modelRollback :: StepId -> Model -> Either RollbackFailure Model
modelRollback target model = case [step.id | step <- model.steps, step.id.height == target.height] of
  stepId : _
    | stepId == target -> Right model {steps = filter (\step -> step.id.height <= target.height) model.steps}
    | otherwise -> Left (NotHeld target)
  [] -> case model.files.settledStep of
    Just settledId
      | settledId == target -> Right model {steps = []}
      | target.height < settledId.height -> Left (TooDeep settledId target)
    _ -> Left (NotHeld target)
