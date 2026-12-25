{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The fold and the join of an open folder. Test 2: a crash at each
-- write, sync and rename of a fold and of a join, with a loss of power
-- or without; the folder opens to the files of one of its manifests, a
-- replay of the steps gives the reads of the model, and a view taken
-- before reads the same throughout. A damaged file: the fold or the join
-- that would read it fails, names it and changes nothing, also once a good
-- file is at its path. Test 4: a join gives each key its base and recent
-- values combined, and drops the keys that are gone. Threads that read
-- while the folder changes: each view gives the reads of the model of its
-- step for as long as it is held.
module Sediment.SettleSpec (spec) where

import Control.Concurrent (ThreadId, forkIO, getNumCapabilities)
import Control.Concurrent.Async (concurrently_, forConcurrently, forConcurrently_, replicateConcurrently_)
import Control.Concurrent.MVar
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Concurrent.STM qualified as STM
import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isSuffixOf)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Word (Word64, Word8)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import Sediment.Backoff (waitFor)
import Sediment.Blocks (readBlocks)
import Sediment.Drive (removeIfThere)
import Sediment.Folder (withFolder)
import Sediment.Handle
import Sediment.HandleSpec hiding (spec)
import Sediment.Manifest (fileNameText, versionOf)
import Sediment.Manifest.Typed
  ( Form (..),
    IndexEntry (..),
    Manifest (..),
    RunEntry (..),
    Tier (..),
    decodeManifest,
    formatName,
  )
import Sediment.Run (keysBlockCount)
import Sediment.RunRecord (runRecordAt)
import Sediment.Schema
import Sediment.Seeded (seedFromBytes)
import Sediment.Settle
import Sediment.Verify (Verified (..), verify)
import Sediment.Written
import System.Directory (doesFileExist, listDirectory, renameFile)
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "maintain" $ do
    it "is idle when nothing is due" $ withFolder $ \folder ->
      withOpen folder schema options $ \sediment -> do
        maintain sediment `shouldReturn` Right Idle
        mapM_ (pushed sediment >=> release) (take 6 (fixedSteps 0))
        maintain sediment `shouldReturn` Right Idle
    it "folds the oldest steps down to keep, durably" $ withFolder $ \folder -> do
      let steps = take 7 (fixedSteps 0)
      withOpen folder schema options $ \sediment -> do
        mapM_ (pushed sediment >=> release) steps
        maintain sediment `shouldReturn` Right (Folded 2)
        settled sediment `shouldReturn` Just (steps !! 1).id
        maintain sediment `shouldReturn` Right Idle
        readsAre sediment (modelOf steps)
      withOpen folder schema options $ \sediment -> do
        settled sediment `shouldReturn` Just (steps !! 1).id
        readsAre sediment (modelOf (take 2 steps))
    it "joins each table whose recent tier passes joinAbove, after the fold" $ withFolder $ \folder -> do
      let steps = take 7 (fixedSteps 0)
      withOpen folder schema options {joinAbove = 0} $ \sediment -> do
        mapM_ (pushed sediment >=> release) steps
        untilIdle (maintain sediment) `shouldReturn` Right [Folded 2, Joined "ids", Joined "last", Joined "acts"]
        readsAre sediment (modelOf steps)
      withOpen folder schema options {joinAbove = 0} $ \sediment -> do
        withCurrent sediment $ \view ->
          ([e.tier | e <- view.opened.manifest.indexes], [e.tier | e <- view.opened.manifest.runs]) `shouldBe` ([Base], [Base, Base])
        readsAre sediment (modelOf (take 2 steps))
    it "refuses a rollback below the fold while it runs, and pushes and rolls back above it" $ withFolder $ \folder -> do
      let steps = take 7 (fixedSteps 0)
          other = validStep 1 (modelOf (take 6 steps)) (fixedRaw 60)
      withOpen folder schema options $ \sediment -> do
        mapM_ (pushed sediment >=> release) steps
        (drive, entered, gate) <- gated
        result <- inThread (maintainWith drive sediment)
        takeMVar entered
        rollback sediment (steps !! 0).id >>= \case
          Left (TooDeep _ _) -> pure ()
          refused -> expectationFailure ("a rollback below the fold: " <> either show (const "taken") refused)
        rolledBack sediment (steps !! 5).id >>= release
        pushed sediment other >>= release
        putMVar gate ()
        takeMVar result `shouldReturn` Right (Right (Folded 2))
        readsAre sediment (modelOf (take 6 steps <> [other]))
        rollback sediment (steps !! 0).id >>= \case
          Left (TooDeep _ _) -> pure ()
          refused -> expectationFailure ("a rollback below the files: " <> either show (const "taken") refused)
    it "takes back the fills of a failed fold before the next fold" $ withFolder $ \folder -> do
      let steps = take 9 (fixedSteps 0)
          first = take 2 steps
          others = validSteps 1 (modelOf first) [(fixedRaw h) {fillPicks = []} | h <- [20 .. 26]]
      withOpen folder schema options $ \sediment -> do
        mapM_ (pushed sediment >=> release) (take 7 steps)
        maintain sediment `shouldReturn` Right (Folded 2)
        mapM_ (pushed sediment >=> release) (drop 7 steps)
        -- The fills are written, in slots of the files too, then the
        -- first run tier fails
        let failing =
              Drive
                { perform =
                    \effect action ->
                      if any (".run" `isSuffixOf`) (writes effect)
                        then throwIO (userError "a failed write")
                        else action,
                  pieceBytes = 64
                }
        maintainWith failing sediment >>= \case
          Left (FoldFailure _) -> pure ()
          other -> expectationFailure ("a failed fold: " <> show other)
        doesFileExist (folder </> undoName) `shouldReturn` True
        rolledBack sediment (steps !! 1).id >>= release
        mapM_ (pushed sediment >=> release) others
        maintain sediment `shouldReturn` Right (Folded 2)
        readsAre sediment (modelOf (first <> others))
      withOpen folder schema options $ \sediment -> readsAre sediment (modelOf (first <> take 2 others))
    it "refuses upkeep, and leaves the files, after a commit that it did not see" $ withFolder $ \folder -> do
      let steps = take 9 (fixedSteps 0)
          -- Stopped when the manifest is renamed and nothing notes it
          unseen =
            Drive
              { perform = \effect action -> case effect of
                  Renames from to | to == folder </> "manifest" -> renameFile from to >> throwIO Crash
                  _ -> action,
                pieceBytes = 64
              }
      sediment <- open folder schema options >>= either (fail . show) pure
      mapM_ (pushed sediment >=> release) (take 7 steps)
      maintainWith unseen sediment `shouldThrow` (\Crash -> True)
      forM_ [1 .. 2 :: Int] $ \_ ->
        maintain sediment >>= \case
          Left (FoldFailure why) -> why `shouldContain` "the files are ahead of the handle"
          other -> expectationFailure ("upkeep on files ahead of the handle: " <> show other)
      mapM_ (pushed sediment >=> release) (drop 7 steps)
      readsAre sediment (modelOf steps)
      -- The process ends here
      close sediment
      withOpen folder schema options $ \reopened -> do
        settled reopened `shouldReturn` Just (steps !! 1).id
        readsAre reopened (modelOf (take 2 steps))
    it "makes close wait for a fold" $ withFolder $ \folder -> do
      let steps = take 7 (fixedSteps 0)
      sediment <- open folder schema options >>= either (fail . show) pure
      mapM_ (pushed sediment >=> release) steps
      (drive, entered, gate) <- gated
      result <- inThread (maintainWith drive sediment)
      takeMVar entered
      closed <- newEmptyMVar
      closer <- forkIO (close sediment >>= putMVar closed)
      waitsOnMVar closer `shouldReturn` True
      isEmptyMVar closed `shouldReturn` True
      putMVar gate ()
      takeMVar result `shouldReturn` Right (Right (Folded 2))
      takeMVar closed
      withOpen folder schema options $ \reopened -> settled reopened `shouldReturn` Just (steps !! 1).id
    it "keeps the tables of the tiers that a fold leaves" $ withFolder $ \folder -> do
      let steps = take 9 (fixedSteps 0)
      withOpen folder schema options $ \sediment -> do
        mapM_ (pushed sediment >=> release) (take 7 steps)
        maintain sediment `shouldReturn` Right (Folded 2)
        -- The tables of the base tiers are in memory: a fold reads none
        forM_ [fileOf "ids" ".0.dir", fileOf "last" ".0.keys", fileOf "acts" ".0.keys"] $ \name ->
          removeIfThere (folder </> name)
        mapM_ (pushed sediment >=> release) (drop 7 steps)
        maintain sediment `shouldReturn` Right (Folded 2)
        readsAre sediment (modelOf steps)

    it "gives an index that grows the buckets of its count, in a fold and in a join" $ withFolder $ \folder -> do
      let steps = take 13 bulkSteps
          ids view = [(e.tier, e.count, e.bucketBits) | e <- view.opened.manifest.indexes]
      withOpen folder schema options $ \sediment -> do
        withCurrent sediment $ \view -> ids view `shouldBe` [(Base, 0, 0)]
        mapM_ (pushed sediment >=> release) (take 7 steps)
        maintain sediment `shouldReturn` Right (Folded 2)
        withCurrent sediment $ \view -> ids view `shouldBe` [(Base, 0, 0), (Recent, 262, 1)]
        mapM_ (pushed sediment >=> release) (drop 7 steps)
        old <- current sediment
        -- The recent tier is made again from itself, with more buckets
        maintain sediment `shouldReturn` Right (Folded 6)
        withCurrent sediment $ \view -> do
          ids view `shouldBe` [(Base, 0, 0), (Recent, 8 * 131, 3)]
          missing sediment view steps `shouldReturn` []
        missing sediment old steps `shouldReturn` []
        release old
      withOpen folder schema options {joinAbove = 0} $ \sediment -> do
        old <- current sediment
        untilIdle (maintain sediment) `shouldReturn` Right [Joined "ids", Joined "last", Joined "acts"]
        withCurrent sediment $ \view -> do
          ids view `shouldBe` [(Base, 8 * 131, 3)]
          missing sediment view (take 8 steps) `shouldReturn` []
        ids old `shouldBe` [(Base, 0, 0), (Recent, 8 * 131, 3)]
        missing sediment old (take 8 steps) `shouldReturn` []
        release old

  describe "checksums" $ do
    it "are those of the files of an empty folder, and after a fold, a fold on a fold and the joins" $ withFolder $ \folder -> do
      let steps = take 9 (fixedSteps 0)
          tiersAre indexes runs = do
            Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
            ([e.tier | e <- manifest.indexes], [e.tier | e <- manifest.runs]) `shouldBe` (indexes, runs)
            fmap (.files) <$> verify folder `shouldReturn` Right (2 * length (indexes <> runs))
      withOpen folder schema options $ \sediment -> do
        tiersAre [Base] [Base, Base]
        forM_ [take 7 steps, drop 7 steps] $ \more -> do
          mapM_ (pushed sediment >=> release) more
          maintain sediment `shouldReturn` Right (Folded 2)
          tiersAre [Base, Recent] [Base, Recent, Base, Recent]
      withOpen folder schema options {joinAbove = 0} $ \sediment -> do
        untilIdle (maintain sediment) `shouldReturn` Right [Joined "ids", Joined "last", Joined "acts"]
        tiersAre [Base] [Base, Base]
    forM_ [("ids", [".1.idx", ".1.dir"]), ("last", [".1.run", ".1.keys"]), ("acts", [".1.run", ".1.keys"])] $ \(name, suffixes) ->
      forM_ (map (fileOf name) suffixes) $ \file ->
        it ("stop a fold that would read a damaged " <> file) $ withFolder $ \folder -> do
          -- The recent tier of the index has 2 buckets
          let steps = take 9 bulkSteps
          withOpen folder schema options $ \sediment -> do
            mapM_ (pushed sediment >=> release) (take 7 steps)
            maintain sediment `shouldReturn` Right (Folded 2)
          good <- damage folder file
          withOpen folder schema options $ \sediment -> do
            mapM_ (pushed sediment >=> release) (drop 2 steps)
            stopsAtDamage folder sediment file good
          -- Opened with the good file, the same fold goes through
          withOpen folder schema options $ \sediment -> do
            mapM_ (pushed sediment >=> release) (drop 2 steps)
            maintain sediment `shouldReturn` Right (Folded 2)
            readsAre sediment (modelOf steps)
    forM_ [("ids", [".idx", ".dir"]), ("last", [".run", ".keys"]), ("acts", [".run", ".keys"])] $ \(name, suffixes) ->
      forM_ [fileOf name (tier <> suffix) | tier <- [".0", ".1"], suffix <- suffixes] $ \file ->
        it ("stop a join that would read a damaged " <> file) $ withFolder $ \folder -> do
          let contents
                | name == "ids" = emptyContents {indexEntries = Map.fromList [(name, [entriesOf 0, entriesOf 1])]}
                | otherwise = emptyContents {runRecords = Map.fromList [(name, [[("\0\0", "Sa"), ("\0\1", "Sb")], [("\0\1", "Ac")]])]}
              -- A tier of 2 buckets: a key of both tiers, and 300 of its own
              entriesOf tier = (idKey 1, BS.pack [1, tier]) : [(BS.pack [1, tier, high, low], BS.pack [low, tier]) | (high, low) <- take 300 [(h, l) | h <- [0 ..], l <- [0 .. 255]]]
          seed <- maybe (fail "seed") pure (seedFromBytes (BS.replicate 16 7))
          _ <- writeFolder folder schema options.keep seed contents
          good <- damage folder file
          withOpen folder schema options {joinAbove = 0} $ \sediment -> stopsAtDamage folder sediment file good
          withOpen folder schema options {joinAbove = 0} $ \sediment -> do
            untilIdle (maintain sediment) `shouldReturn` Right [Joined name]
            readsAre sediment Model {files = contents, steps = []}
    -- The fold reads the records from the file, and the table from memory
    it "stop a fold when the records change while the folder is open, and not when the file of the table does" $ withFolder $ \folder -> do
      let steps = take 9 (fixedSteps 0)
          records = fileOf "last" ".1.run"
      withOpen folder schema options $ \sediment -> do
        mapM_ (pushed sediment >=> release) (take 7 steps)
        maintain sediment `shouldReturn` Right (Folded 2)
        mapM_ (pushed sediment >=> release) (drop 7 steps)
        good <- damage folder records
        maintain sediment >>= (`shouldSatisfy` isDamaged (folder </> records))
        BS.writeFile (folder </> records) good
        _ <- damage folder (fileOf "last" ".1.keys")
        maintain sediment `shouldReturn` Right (Folded 2)
        readsAre sediment (modelOf steps)
      verify folder >>= (`shouldSatisfy` either (const False) (const True))

  describe "a crash in a fold or a join (test 2)" $ do
    modifyMaxSuccess (const 10) $
      prop "opens to one manifest's files, replays to the model, and keeps the views" $
        forAll (choose (7, 9) >>= \n -> vectorOf n genRaw) $ \raws ->
          ioProperty (crashes [] (validSteps 0 emptyModel raws))
    -- Two steps are in the base first, in 2 buckets; the fold of four more
    -- and its join give it 4
    it "does so while the buckets of an index grow" $ do
      let (before', steps) = splitAt 7 (take 11 bulkSteps)
      result <- crashes before' steps
      quickCheckWithResult stdArgs {chatty = False} result >>= \case
        Success {} -> pure ()
        failure -> expectationFailure (output failure)

  describe "a join (test 4)" $ do
    modifyMaxSuccess (const 10) $
      prop "gives each key its values combined, drops the keys gone, and reads the same" $
        forAll ((,) <$> genContents <*> elements [1, 24, 1024 * 1024]) $ \(contents, pieceBytes) ->
          ioProperty (withFolder (\folder -> joins folder contents pieceBytes))
    it "drops a key that a recent tier deletes" $ withFolder $ \folder -> do
      let contents =
            emptyContents
              { runRecords =
                  Map.fromList
                    [ ("last", [[("\0\0", "a"), ("\0\1", "b")], [("\0\0", ""), ("\0\2", "c")]]),
                      ("acts", [[("\0\1", "Sx")], [("\0\1", "Ay"), ("\0\1", ""), ("\0\1", "Az")]])
                    ]
              }
      seed <- maybe (fail "seed") pure (seedFromBytes (BS.replicate 16 7))
      _ <- writeFolder folder schema options.keep seed contents
      withOpen folder schema options {joinAbove = 0} $ \sediment -> do
        untilIdle (maintain sediment) `shouldReturn` Right [Joined "last", Joined "acts"]
        withCurrent sediment $ \view -> do
          baseRecords view "last" `shouldReturn` [("\0\1", "b"), ("\0\2", "c")]
          baseRecords view "acts" `shouldReturn` [("\0\1", "Sz")]
          find view (tablesOf sediment).last "\0\0" `shouldReturn` Nothing
          find view (tablesOf sediment).acts "\0\1" `shouldReturn` Just "Sz"

  describe "a folder of version 3, whose runs are plain" $
    it "opens, folds and joins into compressed runs of version 4, and reads the same" $
      withFolder $ \folder -> do
        let steps = take 7 (fixedSteps 0)
            -- Two tiers of many blocks, whose keys no step has
            records from =
              [ (BS.pack [high, low], BS.replicate 90 low)
              | high <- [100 .. 109],
                low <- [from, from + 3 .. 200]
              ]
            contents = emptyContents {runRecords = Map.fromList [("last", [records 0, records 1])], runForm = Plain}
            written = do
              bytes <- BS.readFile (folder </> "manifest")
              manifest <- either (fail . show) pure (decodeManifest bytes)
              pure (versionOf formatName bytes, [(run.name, run.tier, run.form) | run <- manifest.runs])
            readsAll sediment = readsAre sediment Model {files = contents, steps}
        seed <- maybe (fail "seed") pure (seedFromBytes (BS.replicate 16 7))
        _ <- writeFolder folder schema options.keep seed contents
        written `shouldReturn` (Just 3, [("last", Base, Plain), ("last", Recent, Plain), ("acts", Base, Plain)])
        withOpen folder schema options $ \sediment -> do
          mapM_ (pushed sediment >=> release) steps
          readsAll sediment
          maintain sediment `shouldReturn` Right (Folded 2)
          readsAll sediment
        -- The base is as it was, until a join
        fmap (take 2) <$> written `shouldReturn` (Just 4, [("last", Base, Plain), ("last", Recent, Zstd)])
        withOpen folder schema options {joinAbove = 0} $ \sediment -> do
          mapM_ (pushed sediment >=> release) (drop 2 steps)
          _ <- untilIdle (maintain sediment)
          readsAll sediment
        fmap (take 1) <$> written `shouldReturn` (Just 4, [("last", Base, Zstd)])
        verify folder >>= (`shouldSatisfy` either (const False) (const True))

  describe "reads while the folder changes" $
    modifyMaxSuccess (const 5) $
      prop "are those of the model at the step of the view, at once and after more changes" $
        forAll (choose (8, 12) >>= \n -> vectorOf n ((,) <$> choose (0, 3) <*> vectorOf 4 genRaw)) $
          ioProperty . readsDuring . changesOf

-- * Reads while the folder changes

-- | One change of a folder.
data Change = Pushes Step | RollsBackTo StepId

-- | The changes of turns, each with the model after it. A turn goes back
-- at most so many steps and pushes one more than that, of a branch of its
-- own. So each step has an id of its own; and the chain is longer after
-- each turn, so no fold passes the step that a later turn goes back to.
changesOf :: [(Int, [Raw])] -> [(Change, Model)]
changesOf = go [] . zip [1 ..]
  where
    go _ [] = []
    go steps ((branch, (back, raws)) : rest) =
      let depth = min back (max 0 (length steps - 1))
          kept = take (length steps - depth) steps
          new = validSteps branch (modelOf kept) (take (depth + 1) raws)
       in [(RollsBackTo newest.id, modelOf kept) | depth > 0, newest <- take 1 (reverse kept)]
            <> [(Pushes step, modelOf (kept <> take n new)) | (n, step) <- zip [1 ..] new]
            <> go (kept <> new) rest

-- | Makes changes while one thread keeps the folder up, with folds and
-- joins, and three take views. Of each view two threads at once compare
-- every read with the model at its step, and again when the folder has
-- changed since. Each change waits until a reader has compared a view
-- that has the change before it, and until the upkeep after the change
-- before that one has ended.
readsDuring :: [(Change, Model)] -> IO ()
readsDuring changes = withFolder $ \folder -> withOpen folder schema options {joinAbove = 0} $ \sediment -> do
  -- The number of the newest change; of the newest that a compared view
  -- has; and of the newest before the last upkeep that ended
  published <- newTVarIO 0
  compared <- newTVarIO 0
  upkept <- newTVarIO 0
  let newest = length changes
      wanted = [(fmap (.id) (listToMaybe (reverse model.steps)), modelReads model) | model <- emptyModel : map snd changes]
      later n = atomically (readTVar published >>= STM.check . (> n))
      writer = forM_ (zip [1 ..] changes) $ \(n, (change, _)) -> do
        atomically $ do
          readTVar compared >>= STM.check . (>= n - 1)
          readTVar upkept >>= STM.check . (>= n - 2)
        case change of
          Pushes step -> pushed sediment step >>= release
          RollsBackTo target -> rolledBack sediment target >>= release
        atomically (writeTVar published n)
      upkeep = do
        n <- readTVarIO published
        untilIdle (maintain sediment) >>= either (expectationFailure . show) (const (pure ()))
        atomically (writeTVar upkept n)
        unless (n == newest) (later n >> upkeep)
      reader = do
        n <- readTVarIO published
        withCurrent sediment $ \view -> do
          compareTwice view
          atomically (modifyTVar' compared (max n))
          unless (n == newest) (later n)
          compareTwice view
        unless (n == newest) reader
      compareTwice view = forConcurrently_ [1, 2 :: Int] $ \_ -> do
        seen <- observe sediment view
        fmap (`differenceOf` seen) (List.lookup (viewStep view) wanted) `shouldBe` Just Nothing
  concurrently_ writer (concurrently_ upkeep (replicateConcurrently_ 3 reader))
  settled sediment >>= (`shouldSatisfy` isJust)

-- * Steps

-- | What a step holds, before the model gives it a height and the slots
-- that it fills.
data Raw = Raw
  { blocks :: [[Word8]],
    growSp :: Word64,
    growTq :: Word64,
    fillPicks :: [(Int, Word8)],
    entryRaw :: [(Int, Word8)],
    lasts :: [(Int, Maybe Word8)],
    acted :: [(Int, Int, Word8)],
    tagRaw :: [(Int, Word8)]
  }
  deriving (Show)

genRaw :: Gen Raw
genRaw =
  Raw
    <$> short (vectorOf 3 arbitrary)
    <*> choose (0, 2)
    <*> choose (0, 2)
    <*> short ((,) <$> choose (0, 50) <*> arbitrary)
    <*> short ((,) <$> choose (0, 50) <*> arbitrary)
    <*> short ((,) <$> choose (0, 50) <*> frequency [(1, pure Nothing), (3, Just <$> arbitrary)])
    <*> short ((,,) <$> choose (0, 50) <*> choose (0, 2) <*> arbitrary)
    <*> short ((,) <$> choose (0, 50) <*> arbitrary)
  where
    short gen = choose (0, 3) >>= \n -> vectorOf n gen

-- | A raw step of a number, the same each time.
fixedRaw :: Word8 -> Raw
fixedRaw h =
  Raw
    { blocks = [[1, 2, h]],
      growSp = 1,
      growTq = 1,
      fillPicks = [(0, h)],
      entryRaw = [(fromIntegral h, h)],
      lasts = [(fromIntegral h, Just h)],
      acted = [(fromIntegral h, fromIntegral h `mod` 3, h)],
      tagRaw = [(fromIntegral h, h)]
    }

fixedSteps :: Word8 -> [Step]
fixedSteps branch = validSteps branch emptyModel (map fixedRaw [0 .. 30])

-- | The fixed steps, each with 130 more entries of the index: a key of
-- their own each, whose payload is a part of it.
bulkSteps :: [Step]
bulkSteps =
  [ step {entries = [(name, items <> [(BS.pack [1, 0, h, i], BS.pack [h, i]) | i <- [0 .. 129]]) | (name, items) <- step.entries]}
  | (h, step) <- zip [0 ..] (fixedSteps 0)
  ]

-- | The keys of the index's entries in the steps whose payload is not
-- among their candidates in a view.
missing :: Sediment -> View -> [Step] -> IO [ByteString]
missing sediment view steps =
  concat
    <$> forM
      [entry | step <- steps, (_, entries) <- step.entries, entry <- entries]
      ( \(key, payload) -> do
          found <- candidates view (tablesOf sediment).ids key
          pure [key | payload `notElem` found]
      )

emptyModel :: Model
emptyModel = Model {files = emptyContents, steps = []}

modelOf :: [Step] -> Model
modelOf steps = Model {files = emptyContents, steps}

-- | Steps on a model, one after another.
validSteps :: Word8 -> Model -> [Raw] -> [Step]
validSteps branch = go
  where
    go _ [] = []
    go model (raw : rest) = let step = validStep branch model raw in step : go model {steps = model.steps <> [step]} rest

-- | A step that a fold may write: it fills only slots that are empty,
-- with the stamp of its height, and raises the bounds to its height and
-- one.
validStep :: Word8 -> Model -> Raw -> Step
validStep branch model raw =
  Step
    { id = StepId height (hashOf branch height),
      appended = [("blk", BS.concat (map BS.pack raw.blocks))],
      grown = [("sp", raw.growSp), ("tq", raw.growTq)],
      fills =
        [ ("sp", [(n, BS.pack [fromIntegral height, v, v]) | (n, v) <- picks "sp" 1]),
          ("tq", [(n, BS.pack [fromIntegral (height `div` 256), fromIntegral height, v, v]) | (n, v) <- picks "tq" 2])
        ],
      bounds = [("sp", fromIntegral height + 1), ("tq", fromIntegral height + 1)],
      entries = [("ids", [(idKey (i `mod` 4), BS.pack [fromIntegral (i `mod` 4), p]) | (i, p) <- raw.entryRaw])],
      records =
        [ ("last", [(keyOf i, maybe "" BS.singleton value) | (i, value) <- raw.lasts]),
          ("acts", [(keyOf i, action kind byte) | (i, kind, byte) <- raw.acted])
        ],
      tags = Map.toList (Map.fromList [(tagKeys !! (i `mod` length tagKeys), BS.singleton (0x21 + v `mod` 90)) | (i, v) <- raw.tagRaw])
    }
  where
    height = case reverse model.steps of
      newest : _ -> newest.id.height + 1
      [] -> maybe 0 (\stepId -> stepId.height + 1) model.files.settledStep
    picks name size =
      let empties = [i | (i, Nothing) <- zip [0 :: Word64 ..] (modelSlots model name size)]
       in List.nubBy (\a b -> fst a == fst b) [(empties !! (pick `mod` length empties), v) | not (null empties), (pick, v) <- raw.fillPicks]
    keyOf i = runKeys !! (i `mod` length runKeys)
    action :: Int -> Word8 -> ByteString
    action 0 _ = ""
    action 1 byte = "S" <> BS.singleton byte
    action _ byte = "A" <> BS.singleton byte

-- * Helpers

-- | Changes a file so that it still opens: the last byte of the records;
-- the last key of a table of first keys; an offset of a directory, by one
-- record. Gives the bytes that it had.
damage :: FilePath -> FilePath -> IO ByteString
damage folder file = do
  good <- BS.readFile (folder </> file)
  manifest <- BS.readFile (folder </> "manifest") >>= either (fail . show) pure . decodeManifest
  let raised at = BS.take at good <> BS.map (+ 1) (BS.take 1 (BS.drop at good)) <> BS.drop (at + 1) good
      number at = BS.foldl' (\n byte -> n * 256 + fromIntegral byte) 0 (BS.take 5 (BS.drop at good)) :: Int
      stored n = BS.pack [fromIntegral (n `div` 256 ^ power) | power <- [4, 3 .. 0 :: Int]]
      records = sum [e.fingerprint + e.payload | e <- manifest.indexes, fileNameText e.directory == file]
      movable = [at | at <- [5, 10 .. BS.length good - 10], number at + records <= number (at + 5)]
  bad <- case movable of
    -- An entry is a key of 2 bytes and an offset of 6
    _ | ".keys" `isSuffixOf` file -> pure (raised (BS.length good - 7))
    at : _ | ".dir" `isSuffixOf` file -> pure (BS.take at good <> stored (number at + records) <> BS.drop (at + 5) good)
    _ | ".dir" `isSuffixOf` file -> fail (file <> " has no offset to move")
    _ -> pure (raised (BS.length good - 1))
  BS.writeFile (folder </> file) bad
  pure good

-- | Checks an open folder with a file that was damaged before it was
-- opened, whose good bytes are given: upkeep, called twice, fails and
-- names the file; the folder holds the same files with the same bytes; and
-- the reads are the same. Then the good file is renamed over the damaged
-- one, as a restore does: the handle still has the damaged bytes, so all
-- of that stays.
stopsAtDamage :: FilePath -> Sediment -> FilePath -> ByteString -> Expectation
stopsAtDamage folder sediment file good = do
  let path = folder </> file
      held = listDirectory folder >>= mapM (\name -> (,) name <$> BS.readFile (folder </> name)) . List.sort
  seen <- withCurrent sediment (observe sediment)
  let stops = do
        before' <- held
        maintain sediment >>= (`shouldSatisfy` isDamaged path)
        held `shouldReturn` before'
        withCurrent sediment (observe sediment) `shouldReturn` seen
  stops
  stops
  BS.writeFile (path <> ".good") good
  renameFile (path <> ".good") path
  stops

-- | Whether upkeep stopped at the damage of the file at a path, and says
-- what to do.
isDamaged :: FilePath -> Either FoldFailure Maintained -> Bool
isDamaged path = \case
  Left (FileDamaged why) -> (path <> " is damaged") `List.isInfixOf` why && "build the folder again" `List.isInfixOf` why
  _ -> False

readsAre :: Sediment -> Model -> Expectation
readsAre sediment model = withCurrent sediment $ \view -> firstDifference model <$> observe sediment view `shouldReturn` Nothing

-- | The first read of a view that differs from the model's.
firstDifference :: Model -> [(String, String)] -> Maybe ((String, String), (String, String))
firstDifference = differenceOf . modelReads

-- | The first of some reads that differs from the one wanted.
differenceOf :: [(String, String)] -> [(String, String)] -> Maybe ((String, String), (String, String))
differenceOf wanted seen = case [(w, s) | (w, s) <- zip wanted seen, w /= s] of
  difference : _ -> Just difference
  []
    | length wanted /= length seen -> Just (("reads", show (length wanted)), ("reads", show (length seen)))
    | otherwise -> Nothing

-- | Maintains until nothing is due: what each call did.
untilIdle :: IO (Either FoldFailure Maintained) -> IO (Either FoldFailure [Maintained])
untilIdle oneCall = go (20 :: Int) []
  where
    go 0 _ = pure (Left (FoldFailure "still due after 20 calls"))
    go n done =
      oneCall >>= \case
        Left failure -> pure (Left failure)
        Right Idle -> pure (Right (reverse done))
        Right other -> go (n - 1) (other : done)

(>=>) :: (a -> IO b) -> (b -> IO c) -> a -> IO c
(f >=> g) x = f x >>= g

-- | Runs an action in a thread: its result, or what it threw.
inThread :: IO a -> IO (MVar (Either String a))
inThread action = do
  result <- newEmptyMVar
  _ <- forkIO (try @SomeException action >>= putMVar result . either (Left . show) Right)
  pure result

-- | A drive whose first effect waits for a gate: it says when it waits.
gated :: IO (Drive, MVar (), MVar ())
gated = do
  entered <- newEmptyMVar
  gate <- newEmptyMVar
  let perform :: Effect -> IO a -> IO a
      perform _ action = do
        first <- tryPutMVar entered ()
        when first (readMVar gate)
        action
  pure (Drive {perform, pieceBytes = 64}, entered, gate)

-- | Whether a thread waits on an MVar, once it waits or has ended.
waitsOnMVar :: ThreadId -> IO Bool
waitsOnMVar thread = (== ThreadBlocked BlockedOnMVar) <$> waitFor "a thread to wait on an MVar" settledStatus (threadStatus thread)
  where
    settledStatus = \case
      ThreadBlocked BlockedOnMVar -> True
      ThreadFinished -> True
      ThreadDied -> True
      _ -> False

writes :: Effect -> [FilePath]
writes = \case
  Writes paths -> paths
  WritesSynced paths -> paths
  _ -> []

-- * Test 2

data Crash = Crash
  deriving (Show)

instance Exception Crash

data Loss = PowerLoss | ProcessCrash
  deriving (Eq, Show)

-- | A drive that stops, as a crash, at the effect of a number and at
-- each one after; it keeps, for a loss of power, what each file that it
-- wrote and did not sync held before.
data Crasher = Crasher
  { drive :: Drive,
    done :: IORef Int,
    dirty :: IORef (Map FilePath (Maybe ByteString))
  }

crasher :: Int -> IO Crasher
crasher at = do
  done <- newIORef 0
  dirty <- newIORef Map.empty
  let held path = do
        there <- doesFileExist path
        if there then Just <$> BS.readFile path else pure Nothing
      perform :: Effect -> IO a -> IO a
      perform effect action = do
        n <- readIORef done
        when (n >= at) (throwIO Crash)
        writeIORef done (n + 1)
        case effect of
          Writes paths -> forM_ paths $ \path -> do
            known <- Map.member path <$> readIORef dirty
            unless known (held path >>= \was -> modifyIORef' dirty (Map.insert path was))
          WritesSynced paths -> modifyIORef' dirty (\files -> foldr Map.delete files paths)
          Syncs paths -> modifyIORef' dirty (\files -> foldr Map.delete files paths)
          Renames from to -> do
            files <- readIORef dirty
            -- A file renamed before its sync may be lost after the rename
            if Map.member from files
              then held to >>= \was -> writeIORef dirty (Map.insert to was (Map.delete from files))
              else writeIORef dirty (Map.delete to files)
          Removes _ -> pure ()
        action
  pure Crasher {drive = Drive {perform, pieceBytes = 24}, done, dirty}

-- | A loss of power: each file written and not synced holds what it held
-- before.
losePower :: Crasher -> IO ()
losePower c = readIORef c.dirty >>= mapM_ (\(path, was) -> maybe (removeIfThere path) (BS.writeFile path) was) . Map.toList

-- | A crash at every effect of the upkeep that follows some steps, on a
-- folder that settled the steps before them. Each crash has a folder of
-- its own, so the crashes at as many effects as there are capabilities,
-- each with both losses, run at once; the verdict is that of the first
-- effect, in order, that fails or that the upkeep passes without a crash.
crashes :: [Step] -> [Step] -> IO Property
crashes before' steps = getNumCapabilities >>= \width -> go width 0
  where
    go width from
      | from > 500 = pure (counterexample "more than 500 effects" False)
      | otherwise = do
          batch <- forConcurrently [from .. from + width - 1] $ \at ->
            (at,) <$> forConcurrently [PowerLoss, ProcessCrash] (\loss -> withFolder (\folder -> crashAt folder loss at before' steps))
          let verdicts =
                [ verdict
                | (at, results) <- batch,
                  verdict <- case [why | Left why <- results] of
                    why : _ -> [counterexample ("a crash at effect " <> show at <> ": " <> why) False]
                    []
                      | and [finished | Right finished <- results] -> [property True]
                      | otherwise -> []
                ]
          case verdicts of
            verdict : _ -> pure verdict
            [] -> go width (from + width)

-- | Pushes the steps before and maintains, then pushes the others,
-- maintains with a crash at an effect, opens again, replays and
-- maintains: whether it ran to the end without a crash, or what differs.
crashAt :: FilePath -> Loss -> Int -> [Step] -> [Step] -> IO (Either String Bool)
crashAt folder loss at before' after' = do
  let options' = options {joinAbove = 0}
      steps = before' <> after'
      model = modelOf steps
      folded = steps !! (length steps - options.keep - 1)
      check sediment what view = do
        seen <- observe sediment view
        lost <- missing sediment view steps
        pure (maybe [] (\d -> [what <> ": " <> show d]) (firstDifference model seen) <> [what <> ": no payload for " <> show lost | not (null lost)])
  c <- crasher at
  sediment <- open folder schema options' >>= either (fail . show) pure
  mapM_ (pushed sediment >=> release) before'
  _ <- untilIdle (maintain sediment) >>= either (fail . show) pure
  start <- settled sediment
  mapM_ (pushed sediment >=> release) after'
  view <- current sediment
  first <- check sediment "the view before" view
  outcome <- try @Crash (untilIdle (maintainWith c.drive sediment))
  during <- check sediment "the view after the crash" view
  close sediment
  when (loss == PowerLoss) (losePower c)
  afterClose <- check sediment "the view after close" view
  later <- withOpen folder schema options' $ \reopened -> do
    top <- settled reopened
    let replay = [step | step <- steps, maybe True (\stepId -> step.id.height > stepId.height) top]
        settledWell = [show loss <> ": settled at " <> show top | top `notElem` [start, Just folded.id]]
    mapM_ (pushed reopened >=> release) replay
    replayed <- withCurrent reopened (check reopened (show loss <> ": after the replay"))
    maintained <- untilIdle (maintain reopened)
    final <- withCurrent reopened (check reopened (show loss <> ": after maintain"))
    pure $
      settledWell
        <> replayed
        <> either (\why -> [show loss <> ": maintain: " <> show why]) (const []) maintained
        <> final
  release view
  let problems = first <> during <> afterClose <> later
      finished = case outcome of
        Right (Right _) -> True
        _ -> False
  pure $ case (problems, outcome) of
    (_ : _, _) -> Left (unlines problems)
    ([], Right (Left why)) -> Left ("maintain: " <> show why)
    ([], _) -> Right finished

-- * Test 4

-- | Joins every table of a folder of contents: each run's base tier then
-- holds its keys once, with their values combined, older first, and not
-- the keys gone; each index one tier of all its entries; and the reads
-- are those of the contents.
joins :: FilePath -> Contents -> Int -> IO Property
joins folder contents pieceBytes = do
  seed <- maybe (fail "seed") pure (seedFromBytes (BS.replicate 16 7))
  _ <- writeFolder folder schema options.keep seed contents
  withOpen folder schema options {joinAbove = 0} $ \sediment -> do
    done <- untilIdle (maintainWith Drive {perform = \_ action -> action, pieceBytes} sediment)
    withCurrent sediment $ \view -> do
      seen <- observe sediment view
      runs <- forM ["last", "acts"] $ \name -> do
        let tiers = Map.findWithDefault [] name contents.runRecords
            joined = case tiers of
              [_, recent] | not (null recent) -> True
              _ -> False
            wanted
              | joined = combinedRecords name (concat tiers)
              | otherwise = concat (take 1 tiers)
        found <- baseRecords view name
        let entries = [e | e <- view.opened.manifest.runs, e.name == name]
        pure
          [ "the run " <> show name <> ": " <> show found <> ", not " <> show wanted
          | found /= wanted || (joined && map (\e -> (e.tier, e.form)) entries /= [(Base, Zstd)])
          ]
      let indexTiers = Map.findWithDefault [] "ids" contents.indexEntries
          indexes = [(e.tier, e.count) | e <- view.opened.manifest.indexes]
          wantedIndexes = case indexTiers of
            [base, recent] | not (null recent) -> [(Base, fromIntegral (length base + length recent))]
            _ -> [(tier, fromIntegral (length entries)) | (tier, entries) <- zip [Base, Recent] indexTiers]
          problems =
            concat runs
              <> ["the index: " <> show indexes <> ", not " <> show wantedIndexes | indexes /= wantedIndexes]
              <> maybe [] (\d -> ["reads: " <> show d]) (firstDifference Model {files = contents, steps = []} seen)
              <> either (\why -> ["maintain: " <> show why]) (const []) done
      pure (counterexample (unlines problems) (null problems))

-- | The records of runs, each key's values combined, older first; not
-- the keys whose values, combined from an empty value, give none.
combinedRecords :: Name -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
combinedRecords name records =
  [ (key, List.foldl' (combineOf name key) first rest)
  | (key, first : rest) <- Map.toList (Map.fromListWith (flip (<>)) [(key, [value]) | (key, value) <- records]),
    not (BS.null (List.foldl' (combineOf name key) BS.empty (first : rest)))
  ]

-- | The records of the base tier of a run, as the files hold them.
baseRecords :: View -> Name -> IO [(ByteString, ByteString)]
baseRecords view name = case Map.findWithDefault [] name view.opened.runs of
  base : _ -> do
    bytes <- readBlocks base 0 (keysBlockCount base.keys)
    either fail pure (decode bytes 0)
  [] -> fail ("no tier of " <> show name)
  where
    decode bytes at
      | at >= BS.length bytes = Right []
      | otherwise = runRecordAt 2 bytes at Left $ \key value size ->
          ((key, value) :) <$> decode bytes (at + size)
