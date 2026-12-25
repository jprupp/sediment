{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The files of runs: every block reads back, compressed or not, and the
-- file is the one that its records make, however it was written.
module Sediment.BlocksSpec (spec) where

import Control.Monad (foldM, forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import Sediment.Blocks
import Sediment.Folder (withFolder)
import Sediment.Manifest.Typed (Form (..))
import Sediment.Run (keysBlockCount)
import Sediment.RunRecord (runRecord)
import Sediment.Written (noise, runBytes, runInMemory)
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  modifyMaxSuccess (const 20) $ do
    prop "a run gives the records that it was written from, in blocks and between keys, compressed or not" $
      forAllBlind genRecords $ \records -> forAll ((,) <$> genBound <*> genBound) $ \(from, to) -> ioProperty $ do
        let wanted =
              BS.concat
                [ runRecord key value
                | (key, value) <- records,
                  maybe True (key >=) from,
                  maybe True (key <) to
                ]
        checks <- forM [Plain, Zstd] $ \form -> do
          run <- runInMemory form <$> runBytes form 2 records
          whole <- readBlocks run 0 (keysBlockCount run.keys)
          part <- recordsBetween run from to
          pure (whole === BS.concat (map (uncurry runRecord) records) .&&. part === wanted)
        pure (conjoin checks)
    prop "a run has the same bytes and table however its records were cut and on any count of cores" $
      forAllBlind genRecords $ \records ->
        forAll (listOf (choose (1, 60))) $ \cuts -> forAll (choose (1, 4)) $ \cores -> ioProperty $ do
          wanted <- runBytes Zstd 2 records
          strings <- newIORef []
          let write bytes = modifyIORef' strings (bytes :)
          table <-
            foldM (packRecords cores write) (noBlocks 2) (cutInto cuts (map (uncurry runRecord) records))
              >>= packed write
          bytes <- BS.concat . reverse <$> readIORef strings
          pure ((bytes, table) === wanted)
    prop "the writer of single records makes the same file" $
      forAllBlind genRecords $ \records -> ioProperty . withFolder $ \folder -> do
        wanted <- runBytes Zstd 2 records
        let path = folder </> "run"
        writer <- openBlockWriter path 2
        mapM_ (writeBlockRecord writer . uncurry runRecord) records
        (table, _) <- closeBlockWriter writer
        bytes <- BS.readFile path
        pure ((bytes, table) === wanted)
  it "a run with no record gives none" $ forM_ [Plain, Zstd] $ \form -> do
    run <- runInMemory form <$> runBytes form 2 []
    readBlocks run 0 (keysBlockCount run.keys) `shouldReturn` ""
    recordsBetween run (Just "\0\1") (Just "\0\2") `shouldReturn` ""
  it "the writer takes more small records than it gathers at a time" $ withFolder $ \folder -> do
    -- 12 MB: three times what is gathered, in the same memory each time
    let path = folder </> "run"
        numbered n = BS.pack [fromIntegral (n `div` 65536), fromIntegral (n `div` 256), fromIntegral n]
        records = [(key, noise 1000 key) | n <- [1 .. 12000 :: Int], let key = numbered n]
    wanted <- runBytes Zstd 3 records
    writer <- openBlockWriter path 3
    mapM_ (writeBlockRecord writer . uncurry runRecord) records
    (table, _) <- closeBlockWriter writer
    bytes <- BS.readFile path
    (bytes, table) == wanted `shouldBe` True
  it "the writer takes records of megabytes, alone and between small ones" $ withFolder $ \folder -> do
    let path = folder </> "run"
        records =
          [ ("\0\1", "a"),
            ("\0\2", BS.replicate 5000000 7),
            ("\0\3", BS.replicate 3000000 8),
            ("\0\4", BS.replicate 3000000 9),
            ("\0\5", "b")
          ]
    wanted <- runBytes Zstd 2 records
    writer <- openBlockWriter path 2
    mapM_ (writeBlockRecord writer . uncurry runRecord) records
    (table, _) <- closeBlockWriter writer
    bytes <- BS.readFile path
    (bytes, table) == wanted `shouldBe` True
  it "refuses records out of order" $ do
    let write _ = pure ()
    (packRecords 1 write (noBlocks 2) (runRecord "\0\2" "a" <> runRecord "\0\1" "b") >>= packed write)
      `shouldThrow` anyIOException
  it "a lookup's buffers give the block, also one that does not shrink or is longer than they are" $ do
    let records = [(BS.pack [0, n], value n) | n <- [0 .. 99]]
        value n
          | n < 50 = noise 1021 (BS.pack [n])
          | n == 70 = noise 9000 "a"
          | n == 80 = BS.replicate 9000 1
          | otherwise = BS.replicate 300 n
    forM_ [Plain, Zstd] $ \form -> do
      run <- runInMemory form <$> runBytes form 2 records
      buffers <- newBuffers
      forM_ [0 .. keysBlockCount run.keys - 1] $ \block -> do
        alone <- readBlocks run block (block + 1)
        readThrough buffers run block `shouldReturn` alone

-- | A bound of a range: none, or a key.
genBound :: Gen (Maybe ByteString)
genBound = oneof [pure Nothing, Just . keyOf <$> choose (0, 650)]

keyOf :: Int -> ByteString
keyOf n = BS.pack [fromIntegral (n `div` 256), fromIntegral n]

-- | Up to 400 records in key order, some of the same key: values that
-- shrink and values that do not, some longer than a block.
genRecords :: Gen [(ByteString, ByteString)]
genRecords = do
  count <- choose (0, 400)
  sortOn fst <$> vectorOf count ((,) . keyOf <$> choose (0, 600) <*> value)
  where
    value = do
      size <- frequency [(12, choose (0, 200)), (1, choose (4000, 9000))]
      oneof [BS.replicate size <$> arbitrary, BS.pack <$> vectorOf size arbitrary]

-- | The records in strings of so many records each, the rest in the last.
cutInto :: [Int] -> [ByteString] -> [ByteString]
cutInto (count : counts) records@(_ : _) = BS.concat (take count records) : cutInto counts (drop count records)
cutInto _ records = [BS.concat records]
