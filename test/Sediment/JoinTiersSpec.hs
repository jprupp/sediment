{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The join of the two tiers of a run, and the fold into the recent one,
-- made by pieces: the bytes and the table are those of a join or a fold
-- that holds whole parts, and no more than a piece of each tier is read
-- at a time.
module Sediment.JoinTiersSpec (spec) where

import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Sediment.File (File (..), bytesFile)
import Sediment.Fold (writeRecent)
import Sediment.Join (Sorted (..))
import Sediment.Run (FirstKeys, blockSize, collect, cutKeyed, sortedStream)
import Sediment.RunRecord (runRecord, runRecordAt)
import Sediment.Schema (RunSpec (..))
import Sediment.Settle (foldTier, joinTiers, pieceSize)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck hiding (Sorted, collect)

spec :: Spec
spec = describe "joinTiers" $ do
  modifyMaxSuccess (const 10) $
    prop "writes the bytes and the table of a join that holds the recent tier" $
      forAll ((,) <$> genTier <*> genTier) $ \(base, recent) ->
        conjoin [ioProperty (same run size base (Just recent)) | run <- [latest, joined], size <- partSizes]
  it "copies the base when the recent tier is empty or not there, its empty values too" $ do
    let base = tier [(k, if even k then "" else BS.replicate 90 1) | k <- [0 .. 300]]
    forM_ partSizes $ \size -> forM_ [Nothing, Just Map.empty] $ \recent -> do
      (bytes, _) <- streamed latest size base recent
      bytes `shouldBe` fst (tierFile base)
      same latest size base recent >>= (`shouldBe` True)
  it "joins a recent tier of many parts into an empty base" $
    forM_ partSizes $ \size ->
      same latest size Map.empty (Just (tier [(k, BS.replicate 90 2) | k <- [0 .. 300]])) `shouldReturn` True
  it "joins records longer than a part and than a block" $ do
    let long from = tier [(k, BS.replicate 9000 (fromIntegral k)) | k <- [from, from + 3 .. 60]]
    forM_ [0, 1] $ \from -> forM_ partSizes $ \size ->
      same joined size (long 0) (Just (long from)) `shouldReturn` True
  it "drops the keys that the recent tier deletes, whole parts of them" $ do
    let base = tier [(k, BS.replicate 90 1) | k <- [0 .. 300]]
        deleted = tier [(k, "") | k <- [50 .. 250]]
    forM_ partSizes $ \size -> do
      (bytes, _) <- streamed latest size base (Just deleted)
      bytes `shouldBe` fst (tierFile (Map.difference base deleted))
      same latest size base (Just deleted) `shouldReturn` True
  it "holds one part of each tier, however large the tiers are" $ do
    let records keys = tier [(k, BS.replicate 90 1) | k <- keys]
        -- A tier of 280 kB or more, by parts of 8 kB
        many = records [0 .. 2999]
        more = records [0 .. 11999]
        few = records [0, 65535]
        part = 8192 + blockSize
    forM_ [(many, many), (more, more), (few, more), (Map.empty, more), (more, few)] $ \(base, recent) -> do
      (largest, held) <- measured (joinOf 8192) base recent
      largest `shouldSatisfy` (<= part)
      held `shouldSatisfy` (<= 2 * part)

  describe "the memory of a part of 16 MiB" $ do
    -- Tiers of 1.8 MB, seven pieces, in one part. A read or a write of the
    -- whole part, as before, is over the bound of a piece and a block
    let records keys = tier [(k, BS.replicate 90 1) | k <- keys]
        large = records [0 .. 19999]
        few = records [0, 65535]
        part = 16 * 1024 * 1024
        piece = pieceSize + blockSize
    it "is a piece of each tier in a join" $
      forM_ [(large, large), (few, large), (Map.empty, large), (large, few)] $ \(base, recent) -> do
        (largest, held) <- measured (joinOf part) base recent
        largest `shouldSatisfy` (<= piece)
        held `shouldSatisfy` (<= 2 * piece)
    it "is a piece of the tier before in a fold" $
      forM_ [(large, large), (few, large), (Map.empty, large), (large, few)] $ \(former, news) -> do
        (largest, held) <- measured (\write old _ -> foldTier write latest part (Just old) (Map.toList news)) former Map.empty
        largest `shouldSatisfy` (<= piece)
        held `shouldSatisfy` (<= piece)
    it "is a piece in each write, of the records of a first fold too" $
      forM_ [Nothing, Just (sorted few), Just (sorted large)] $ \former -> do
        most <- newIORef 0
        _ <- foldTier (\bytes -> modifyIORef' most (max (BS.length bytes))) latest part former (Map.toList large)
        readIORef most >>= (`shouldSatisfy` (<= piece))
    it "gives the bytes and the table of whole parts" $ do
      -- Seven pieces in a part, or three: the records of the two tiers
      -- fall between and on each other's, and some are deletions
      let base = tier [(k, BS.replicate 90 1) | k <- [0, 2 .. 39998]]
          recent = tier [(k, if k `mod` 7 == 0 then BS.empty else BS.replicate 90 2) | k <- [0, 3 .. 59997]]
      forM_ [part, 700000] $ \size -> do
        same latest size base (Just recent) >>= (`shouldBe` True)
        sameFold latest size (Just base) recent >>= (`shouldBe` True)
        sameFold latest size (Just base) few >>= (`shouldBe` True)
  modifyMaxSuccess (const 10) $
    prop "a fold writes the bytes and the table of one that holds whole parts" $
      forAll ((,) <$> genTier <*> genTier) $ \(former, news) ->
        conjoin [ioProperty (sameFold run size old news) | run <- [latest, joined], size <- partSizes, old <- [Nothing, Just former]]

-- | A tier: its keys of two bytes, with their values.
type Tier = Map ByteString ByteString

tier :: [(Int, ByteString)] -> Tier
tier records = Map.fromList [(BS.pack [fromIntegral (k `div` 256), fromIntegral (k `mod` 256)], value) | (k, value) <- records]

partSizes :: [Int]
partSizes = [1, 5000, 1024 * 1024]

-- | Up to 400 records: most small, some deletions, some past a block.
genTier :: Gen Tier
genTier = do
  count <- choose (0, 400)
  tier <$> vectorOf count ((,) <$> choose (0, 600) <*> value)
  where
    value = do
      size <- frequency [(2, pure 0), (12, choose (1, 200)), (1, choose (4000, 9000))]
      BS.replicate size <$> arbitrary

-- | Runs whose newer value replaces the older, or goes after it.
latest, joined :: RunSpec
latest = RunSpec {name = "latest", keySize = 2, combine = \_ _ new -> new}
joined = RunSpec {name = "joined", keySize = 2, combine = \_ old new -> old <> new}

tierFile :: Tier -> (ByteString, FirstKeys)
tierFile records = either error id (collect (sortedStream 2 (map (uncurry runRecord) (Map.toList records))))

sorted :: Tier -> Sorted
sorted records = let (bytes, keys) = tierFile records in Sorted {keys, file = bytesFile bytes}

-- | Whether the join is that of 'whole'.
same :: RunSpec -> Int -> Tier -> Maybe Tier -> IO Bool
same run size base recent = (==) <$> streamed run size base recent <*> whole run size base recent

streamed :: RunSpec -> Int -> Tier -> Maybe Tier -> IO (ByteString, FirstKeys)
streamed run size base recent = do
  written <- newIORef []
  table <- joinTiers (\bytes -> modifyIORef' written (bytes :)) run size (sorted base) (sorted <$> recent)
  bytes <- BS.concat . reverse <$> readIORef written
  pure (bytes, table)

-- | Whether the fold is one that rewrites each part of the tier before
-- whole, in memory.
sameFold :: RunSpec -> Int -> Maybe Tier -> Tier -> IO Bool
sameFold run size former news = do
  written <- newIORef []
  table <- foldTier (\bytes -> modifyIORef' written (bytes :)) run size (sorted <$> former) (Map.toList news)
  bytes <- BS.concat . reverse <$> readIORef written
  wanted <- rewritten (\_ -> False) run size former (Just news)
  pure ((bytes, table) == wanted)

-- | The join as it was before: the recent records in a list, put into
-- the parts of the base.
whole :: RunSpec -> Int -> Tier -> Maybe Tier -> IO (ByteString, FirstKeys)
whole run size base = rewritten BS.null run size (Just base)

-- | A tier with the records of another put into its parts, each part
-- decoded whole; a key is dropped when its values, combined from an empty
-- one, are as the function says.
rewritten :: (ByteString -> Bool) -> RunSpec -> Int -> Maybe Tier -> Maybe Tier -> IO (ByteString, FirstKeys)
rewritten gone run size former recent = do
  let file = tierFile <$> former
  left <- newIORef (maybe BS.empty fst file)
  written <- newIORef []
  let next count = do
        bytes <- readIORef left
        writeIORef left (BS.drop count bytes)
        pure (BS.take count bytes)
  table <-
    writeRecent (\bytes -> modifyIORef' written (bytes :)) 2 size ((\(_, keys) -> (keys, next)) <$> file) $ \cuts ->
      map rewrite (cutKeyed fst cuts (maybe [] Map.toList recent))
  bytes <- BS.concat . reverse <$> readIORef written
  either fail (pure . (,) bytes) table
  where
    rewrite news part = do
      olds <- decode part 0
      let values = Map.fromListWith (flip (<>)) [(key, [value]) | (key, value) <- olds <> news]
          kept = [(key, List.foldl' (run.combine key) first rest) | (key, first : rest) <- Map.toList values, not (gone (List.foldl' (run.combine key) BS.empty (first : rest)))]
          records = if null news then olds else kept
      collect (sortedStream 2 (map (uncurry runRecord) records))
    decode bytes at
      | at >= BS.length bytes = Right []
      | otherwise = do
          (key, value, size') <- runRecordAt 2 bytes at
          ((key, value) :) <$> decode bytes (at + size')

-- | A join by parts of so many bytes, for 'measured'.
joinOf :: Int -> (ByteString -> IO ()) -> Sorted -> Sorted -> IO FirstKeys
joinOf size write base recent = joinTiers write latest size base (Just recent)

-- | The largest read of a join or a fold of two tiers, and the most
-- bytes that it read between two writes. A read of a block or less counts
-- in the first alone: such reads find where the records of a key start,
-- and each is dropped before the next.
measured :: ((ByteString -> IO ()) -> Sorted -> Sorted -> IO FirstKeys) -> Tier -> Tier -> IO (Int, Int)
measured merge base recent = do
  largest <- newIORef 0
  unwritten <- newIORef 0
  most <- newIORef 0
  let watched records =
        let Sorted {keys, file} = sorted records
            range at count = do
              bytes <- file.range at count
              modifyIORef' largest (max (BS.length bytes))
              when (BS.length bytes > blockSize) (modifyIORef' unwritten (+ BS.length bytes))
              pure bytes
         in Sorted {keys, file = File {size = file.size, range}}
      write _ = do
        readIORef unwritten >>= modifyIORef' most . max
        writeIORef unwritten 0
  _ <- merge write (watched base) (watched recent)
  (,) <$> readIORef largest <*> readIORef most
