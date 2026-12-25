{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The join of the two tiers of a run, and the fold into the recent one,
-- made by pieces: the file and the table are those that the records of the
-- new tier make, whatever the size of the pieces and the form of the tiers
-- before, and no more than a piece of each tier is read at a time.
module Sediment.JoinTiersSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Sediment.Blocks (RunFile (..))
import Sediment.File (File (..))
import Sediment.Manifest.Typed (Form (..))
import Sediment.Run (FirstKeys, Span (..), blockSize, keysBlockCount, spanOf)
import Sediment.Schema (RunSpec (..))
import Sediment.Settle (foldTier, joinTiers, pieceSize)
import Sediment.Written (noise, runBytes, runInMemory)
import Sediment.Zstd (plainSize)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "joinTiers" $ do
    modifyMaxSuccess (const 10) $
      prop "writes the file and the table of the records of both tiers, without the keys gone" $
        -- A base has no key that is gone: the join before dropped them
        forAll ((,) <$> (Map.filter (not . BS.null) <$> genTier) <*> genTier) $ \(base, recent) ->
          conjoin
            [ ioProperty (joinIs run size form base recent)
            | run <- [latest, joined],
              size <- pieceSizes,
              form <- forms
            ]
    it "keeps the records of the base when the recent tier is empty or not there, its empty values too" $ do
      let base = tier [(k, if even k then "" else BS.replicate 90 1) | k <- [0 .. 300]]
      forM_ [(size, form) | size <- pieceSizes, form <- forms] $ \(size, form) -> do
        wanted <- runBytes Zstd 2 (Map.toList base)
        none <- runOf form Map.empty
        forM_ [Nothing, Just none] $ \recent -> do
          old <- runOf form base
          written (\write -> joinTiers write latest size old recent) `shouldReturn` wanted
    it "joins a recent tier of many pieces into an empty base" $
      joinsAll latest Map.empty (tier [(k, BS.replicate 90 2) | k <- [0 .. 300]])
    it "joins records longer than a piece and than a block" $ do
      let long from = tier [(k, BS.replicate 9000 (fromIntegral k)) | k <- [from, from + 3 .. 60]]
      forM_ [0, 1] $ \from -> joinsAll joined (long 0) (long from)
    it "drops the keys that the recent tier deletes, whole pieces of them" $
      joinsAll latest (tier [(k, BS.replicate 90 1) | k <- [0 .. 300]]) (tier [(k, "") | k <- [50 .. 250]])
    it "gives the same file for tiers of many pieces" $
      joinsAll
        latest
        ( tier
            [ (k, BS.replicate 90 1)
            | k <- [0, 2 .. 39998]
            ]
        )
        ( tier
            [ (k, if k `mod` 7 == 0 then "" else BS.replicate 90 2)
            | k <- [0, 3 .. 59997]
            ]
        )

  describe "foldTier" $ do
    modifyMaxSuccess (const 10) $
      prop "writes the file and the table of the records before and the new ones, the empty values too" $
        forAll ((,) <$> genTier <*> genTier) $ \(former, news) ->
          conjoin
            [ ioProperty (foldIs run size form former news)
            | run <- [latest, joined],
              size <- pieceSizes,
              form <- forms
            ]
    it "writes the new records when there is no tier before" $ do
      let news = tier [(k, BS.replicate 90 1) | k <- [0 .. 300]]
      wanted <- runBytes Zstd 2 (Map.toList news)
      written (\write -> foldTier write latest pieceSize Nothing (Map.toList news)) `shouldReturn` wanted

  describe "the memory of a join and of a fold" $ do
    -- Tiers of 1.8 MB, seven pieces and more. The blocks of the compressed
    -- ones are a fiftieth of their records: a piece is bounded by both
    let records keys = tier [(k, BS.replicate 90 1) | k <- keys]
        large = records [0 .. 19999]
        few = records [0, 65535]
        -- A piece, and the blocks that its two ends are inside of
        piece = pieceSize + 2 * blockSize
    it "is a piece of each tier in a join"
      $ forM_
        [ (form, base, recent)
        | form <- forms,
          (base, recent) <- [(large, large), (few, large), (Map.empty, large), (large, few)]
        ]
      $ \(form, base, recent) -> do
        (largest, held) <-
          measured form (\write old new -> joinTiers write latest pieceSize old (Just new)) base recent
        largest `shouldSatisfy` (<= piece)
        held `shouldSatisfy` (<= 2 * piece)
    it "is a piece of the tier before in a fold"
      $ forM_
        [ (form, former, news)
        | form <- forms,
          (former, news) <- [(large, large), (few, large), (Map.empty, large), (large, few)]
        ]
      $ \(form, former, news) -> do
        let fold write old _ = foldTier write latest pieceSize (Just old) (Map.toList news)
        (_, held) <- measured form fold former Map.empty
        held `shouldSatisfy` (<= piece)
    it "is a piece in each write, of the records of a first fold too" $ do
      -- Values that do not shrink, so that a write is as long as its records
      let news = Map.mapWithKey (\key _ -> noise 90 key) large
      most <- newIORef 0
      _ <- foldTier (\bytes -> modifyIORef' most (max (BS.length bytes))) latest pieceSize Nothing (Map.toList news)
      readIORef most >>= (`shouldSatisfy` (<= piece))

-- | The two forms of a tier before.
forms :: [Form]
forms = [Plain, Zstd]

-- | A tier: its keys of two bytes, with their values.
type Tier = Map ByteString ByteString

tier :: [(Int, ByteString)] -> Tier
tier records = Map.fromList [(BS.pack [fromIntegral (k `div` 256), fromIntegral (k `mod` 256)], value) | (k, value) <- records]

pieceSizes :: [Int]
pieceSizes = [1, 5000, 1024 * 1024]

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

-- | A tier in a file of a form.
runOf :: Form -> Tier -> IO RunFile
runOf form records = runInMemory form <$> runBytes form 2 (Map.toList records)

-- | What a join or a fold writes, and the table that it gives.
written :: ((ByteString -> IO ()) -> IO FirstKeys) -> IO (ByteString, FirstKeys)
written merge = do
  strings <- newIORef []
  table <- merge (\bytes -> modifyIORef' strings (bytes :))
  bytes <- BS.concat . reverse <$> readIORef strings
  pure (bytes, table)

-- | The records of two tiers, the values of a key combined.
both :: RunSpec -> Tier -> Tier -> Tier
both run = Map.unionWithKey run.combine

-- | Whether a join writes the file of the records that it must give.
joinIs :: RunSpec -> Int -> Form -> Tier -> Tier -> IO Bool
joinIs run size form base recent = do
  old <- runOf form base
  new <- runOf form recent
  made <- written (\write -> joinTiers write run size old (Just new))
  (made ==) <$> runBytes Zstd 2 (Map.toList (Map.filter (not . BS.null) (both run base recent)))

joinsAll :: RunSpec -> Tier -> Tier -> Expectation
joinsAll run base recent = forM_ [(size, form) | size <- pieceSizes, form <- forms] $ \(size, form) ->
  joinIs run size form base recent `shouldReturn` True

-- | Whether a fold writes the file of the records that it must give.
foldIs :: RunSpec -> Int -> Form -> Tier -> Tier -> IO Bool
foldIs run size form former news = do
  old <- runOf form former
  made <- written (\write -> foldTier write run size (Just old) (Map.toList news))
  (made ==) <$> runBytes Zstd 2 (Map.toList (both run former news))

-- | The most bytes of records that a join or a fold of two tiers of a form
-- reads at a time, and between two writes.
measured :: Form -> ((ByteString -> IO ()) -> RunFile -> RunFile -> IO FirstKeys) -> Tier -> Tier -> IO (Int, Int)
measured form merge base recent = do
  largest <- newIORef 0
  unwritten <- newIORef 0
  most <- newIORef 0
  let watched records = do
        run <- runOf form records
        let range at count = do
              bytes <- run.file.range at count
              size <- recordBytes run at bytes
              modifyIORef' largest (max size)
              modifyIORef' unwritten (+ size)
              pure bytes
        pure RunFile {keys = run.keys, file = File {size = run.file.size, range}, into = run.into, form}
      write _ = do
        readIORef unwritten >>= modifyIORef' most . max
        writeIORef unwritten 0
  old <- watched base
  new <- watched recent
  _ <- merge write old new
  (,) <$> readIORef largest <*> readIORef most

-- | The bytes of the records of whole blocks of a run, read at an offset.
recordBytes :: RunFile -> Int -> ByteString -> IO Int
recordBytes run at bytes = case run.form of
  Plain -> pure (BS.length bytes)
  Zstd -> sum <$> mapM (\place -> plainSize (BS.drop (place.offset - at) bytes)) places
  where
    places =
      [ place
      | block <- [0 .. keysBlockCount run.keys - 1],
        let place = spanOf run.keys block (block + 1),
        place.offset >= at,
        place.offset < at + BS.length bytes
      ]
