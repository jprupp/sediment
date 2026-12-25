{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Point reads and ranges through the handle, on runs of many blocks
-- with keys of 8 bytes and more, against a map: in the base tier, the
-- recent tier and the layer at once.
module Sediment.ManyBlocksSpec (spec) where

import Control.Concurrent.Async (forConcurrently)
import Control.Monad (foldM, forM, forM_)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromJust, fromMaybe, mapMaybe)
import Data.Word (Word32)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Sediment.File (File (..))
import Sediment.Folder (withFolder)
import Sediment.Handle
import Sediment.HandleSpec (pushed, rolledBack, withOpen)
import Sediment.Manifest.Typed (Form (..))
import Sediment.Run (Span (..), blockOf, blockSize, cutsOf, keysEnd)
import Sediment.Schema
import Sediment.Seeded (newSeed)
import Sediment.Settle (maintain)
import Sediment.Written
import System.Mem (getAllocationCounter)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "runs of many blocks" $
    modifyMaxSuccess (const 4) $
      forM_ [8, 10, 32] $ \keySize ->
        prop ("read as a map, with keys of " <> show keySize <> " bytes, compressed and as before") $
          forAllBlind (genTiers keySize) $
            \tiers -> conjoin [readAsMap form keySize tiers | form <- [Zstd, Plain]]
  describe "the first read of a new layer" $
    it "does no work that a push, a rollback or a fold left" $
      withFolder $ \folder ->
        withOpen folder (schemaOf 10) Options {keep = 3, foldEvery = 3, joinAbove = 1000000000} $ \sediment -> do
          let table = fromJust (runTable sediment "run")
              -- 4,000 keys in each step; the lowest key is of the newest step
              step height = stepOf height [(keyOf 10 (8 * n + 7 - fromIntegral height), "v") | n <- [0 .. 3999]]
              -- The bytes that a read of the lowest key of the layer, which
              -- is below every key of the files, allocates: the first read
              -- as many as the second, but for a few hundred. A bucket
              -- table of 4,000 keys alone is 8 KB.
              firstRead height view = do
                let key = keyOf 10 (7 - height)
                    allocated = do
                      counter <- BS.length key `seq` getAllocationCounter
                      found <- find view table key
                      later <- maybe 0 BS.length found `seq` getAllocationCounter
                      found `shouldBe` Just "v"
                      pure (counter - later)
                first <- allocated
                second <- allocated
                release view
                first - second `shouldSatisfy` (< 2000)
          forM_ [0 .. 5] $ \height -> pushed sediment (step height) >>= firstRead (fromIntegral height)
          rolledBack sediment (step 4).id >>= firstRead 4
          pushed sediment (step 5) >>= release
          -- The layer is steps 0 to 3 and steps 4 and 5: the fold cuts the
          -- older of the two
          maintain sediment `shouldReturn` Right (Folded 3)
          current sediment >>= firstRead 5

  describe "the reads of many keys" $ do
    let -- 64 keys, each of a block of its own in the base tier: a record
        -- of a 'plainValue' takes 111 bytes, so a block has 36
        spread = [40 * n | n <- [0 .. 63]]
    it "are of the block of each key in each tier, in the order of the keys, one for each time that a key is asked" $
      withReads 2600 plainValue $ \view table readsNow -> do
        let asked = map (keyOf 10) (reverse spread <> take 3 spread)
            blocks = [mapMaybe (blockOf tier.keys) asked | tier <- view.opened.runs Map.! "run"]
        finds view table asked `shouldReturn` map (const (Just plainValue)) asked
        -- The one key of the recent tier is above them all
        map (length . nub) blocks `shouldBe` [64, 0]
        readsNow `shouldReturn` blocks
    it "are into one buffer: they allocate less than as many finds, by most of a block for each key" $
      withTiers 2600 plainValue $ \view table -> do
        -- Keys that no tier has, each between two records of a block
        let asked = map (above . keyOf 10) spread
            allocated reads' = do
              counter <- sum (map BS.length asked) `seq` getAllocationCounter
              found <- reads'
              later <- length (catMaybes found) `seq` getAllocationCounter
              found `shouldBe` map (const Nothing) asked
              pure (fromIntegral (counter - later))
        alone <- allocated (mapM (find view table) asked)
        together <- allocated (finds view table asked)
        alone - together `shouldSatisfy` (> 48 * blockSize)
    it "refuse a file that ends inside a block, also where a record ends" $
      withReads keyCount plainValue $ \view table _ -> do
        let recordSize = 10 + 1 + BS.length plainValue
            cut _ from size = \file -> file.range from (size - recordSize)
        finds (withRanges cut view) table [keyOf 10 0] `shouldThrow` anyIOException

  describe "the reads of a range" $ do
    it "are none before the first row, then the block of the key alone in each tier" $
      withReads keyCount plainValue $ \view table readsNow -> do
        let from = keyOf 10 650
        next <- range view table from
        readsNow `shouldReturn` [[], []]
        pull 5 next `shouldReturn` [(keyOf 10 n, plainValue) | n <- [650 .. 654]]
        -- The recent tier is one block, and its one key is above
        readsNow `shouldReturn` [[fromMaybe (Span 0 (keysEnd tier.keys)) (blockOf tier.keys from)] | tier <- view.opened.runs Map.! "run"]
    it "are of 4, 8 and then 16 blocks, one after the other, after the first" $
      withReads keyCount plainValue $ \view table readsNow -> do
        rows <- range view table (keyOf 10 0) >>= pull maxBound
        length rows `shouldBe` keyCount
        let tables = [tier.keys | tier <- view.opened.runs Map.! "run"]
            blocksOf keys = [Span at (next - at) | let starts = 0 : map fst (cutsOf keys 1), (at, next) <- zip starts (drop 1 starts <> [keysEnd keys])]
            joined blocks = Span (minimum (map (.offset) blocks)) (sum (map (.size) blocks))
            grouped (many : others) blocks@(_ : _) = joined (take many blocks) : grouped others (drop many blocks)
            grouped _ _ = []
        map (length . blocksOf) tables `shouldSatisfy` any (> 1 + 4 + 8 + 16)
        readsNow `shouldReturn` map (grouped (1 : 4 : 8 : repeat 16) . blocksOf) tables
    it "are of 2, 4 and then 8 blocks after the first where each block is a record of 5,012 bytes" $
      -- 4, 8 and 16 of them are more than 16, 32 and 64 kB
      withReads keyCount (BC.replicate 5000 'v') $ \view table readsNow -> do
        rows <- range view table (keyOf 10 0) >>= pull 23
        length rows `shouldBe` 23
        map (map (.size)) <$> readsNow `shouldReturn` [map (* 5012) [1, 2, 4, 8, 8], [5012]]
    it "refuse a file that ends inside a block, also where a record ends" $
      withReads keyCount plainValue $ \view table _ -> do
        let recordSize = 10 + 1 + BS.length plainValue
            cut _ from size = \file -> file.range from (size - recordSize)
        next <- range (withRanges cut view) table (keyOf 10 0)
        pull maxBound next `shouldThrow` anyIOException

-- | A view of a folder with a base tier of so many records and a recent
-- tier of one record, of their largest key, each with the same value; and
-- the table. The runs are plain, so that the sizes of the blocks in the
-- file are those of the records.
withTiers :: Int -> ByteString -> (View -> RunTable -> IO ()) -> IO ()
withTiers size value act = withFolder $ \folder -> do
  seed <- newSeed
  let records = [(keyOf 10 n, value) | n <- [0 .. size - 1]]
      contents =
        emptyContents
          { settledStep = Just (StepId 9 "settled"),
            runRecords = Map.fromList [("run", [records, take 1 (reverse records)])],
            runForm = Plain
          }
      options = Options {keep = 100, foldEvery = 144, joinAbove = 1000000000}
  _ <- writeFolder folder (schemaOf 10) options.keep seed contents
  withOpen folder (schemaOf 10) options $ \sediment -> withView sediment $ \view ->
    act view (fromJust (runTable sediment "run"))

-- | The view and the table of 'withTiers', and the reads of each tier
-- through the view, in their order.
withReads :: Int -> ByteString -> (View -> RunTable -> IO [[Span]] -> IO ()) -> IO ()
withReads size value act = withTiers size value $ \view table -> do
  done <- newIORef []
  let counted tier from bytes file = modifyIORef done ((tier, Span from bytes) :) >> file.range from bytes
      readsNow = (\made -> [[place | (tier, place) <- reverse made, tier == n] | n <- [0, 1]]) <$> readIORef done
  act (withRanges counted view) table readsNow

-- | A view whose reads of a run go through a function of the number of
-- the tier, the offset, the size and the file.
withRanges :: (Int -> Int -> Int -> File IO -> IO ByteString) -> View -> View
withRanges change view = View {opened = view.opened {shut = view.opened.shut, runs = Map.map (zipWith through [0 ..]) view.opened.runs}, layer = view.layer, held = view.held}
  where
    through tier run =
      RunFile
        { keys = run.keys,
          form = run.form,
          file = File {size = run.file.size, range = \from size -> change tier from size run.file},
          into = \room from size -> do
            bytes <- change tier from size run.file
            unsafeUseAsCStringLen bytes $ \(source, got) -> got <$ copyBytes room (castPtr source) got
        }

plainValue :: ByteString
plainValue = BC.replicate 100 'v'

-- | The records of each tier in key order: base, recent, then the steps
-- of the layer.
data Tiers = Tiers
  { base :: [(ByteString, ByteString)],
    recent :: [(ByteString, ByteString)],
    layer :: [[(ByteString, ByteString)]]
  }

-- | Compares 'find', 'finds' and 'range' with a map: at every key that a
-- tier may have, and just below and above the first and the last key of
-- each block of each file. 'finds' is asked for all of them at once, by
-- several threads on the same view, with keys of other sizes between them.
readAsMap :: Form -> Int -> Tiers -> Property
readAsMap form keySize tiers = ioProperty . withFolder $ \folder -> do
  seed <- newSeed
  let contents =
        emptyContents
          { settledStep = Just (StepId 9 "settled"),
            runRecords = Map.fromList [("run", [tiers.base, tiers.recent])],
            runForm = form
          }
      options = Options {keep = 100, foldEvery = 144, joinAbove = 1000000000}
      model = modelOf tiers
  _ <- writeFolder folder (schemaOf keySize) options.keep seed contents
  withOpen folder (schemaOf keySize) options $ \sediment -> do
    forM_ (zip [10 ..] tiers.layer) $ \(height, records) -> pushed sediment (stepOf height records) >>= release
    let table = fromJust (runTable sediment "run")
    withView sediment $ \view -> do
      let firsts = [map snd (cutsOf file.keys 1) | file <- view.opened.runs Map.! "run"]
          -- the key before the first key of a block is the last of another
          edges = concat (zipWith edgesOf [tiers.base, tiers.recent] firsts)
          near = nub (concat [[below key, key, above key] | key <- edges])
          starts = near <> ["", BS.replicate keySize 0, BS.replicate keySize 255] <> concat [[BS.take 7 key, BS.take 8 key, key <> "\0"] | key <- take 5 edges]
      alone <- forM (nub (near <> map (keyOf keySize) [0 .. keyCount])) $ \key -> do
        found <- find view table key
        pure (counterexample ("find " <> show key) (found === Map.lookup key model))
      let asked = starts <> nub (near <> map (keyOf keySize) [0 .. keyCount]) <> starts
      together <- forConcurrently [asked, reverse asked, asked] $ \batch -> do
        found <- finds view table batch
        pure (counterexample "finds" ((length found, take 1 [(key, got) | (key, got) <- zip batch found, got /= Map.lookup key model]) === (length batch, [])))
      ranges <- forM starts $ \from -> do
        rows <- range view table from >>= pull 4
        pure (counterexample ("range " <> show from) (rows === take 4 (rowsFrom from model)))
      -- To the end, over many refills of the cursors
      whole <- forM (take 3 starts) $ \from -> do
        rows <- range view table from >>= pull maxBound
        pure (counterexample ("the whole range " <> show from) (rows === rowsFrom from model))
      pure $
        conjoin
          [ counterexample "the files have too few blocks for this test" (map ((>= 5) . length) firsts === [True, True]),
            conjoin alone,
            conjoin together,
            conjoin ranges,
            conjoin whole
          ]
  where
    rowsFrom from = Map.toAscList . Map.dropWhileAntitone (< from)
    edgesOf records firsts =
      let keys = map fst records
          starts = Map.fromList (map (,()) firsts)
       in take 1 keys <> [key | (previous, first) <- zip keys (drop 1 keys), first `Map.member` starts, key <- [previous, first]] <> [last keys]

-- | At most so many rows of a range.
pull :: Int -> IO (Maybe a) -> IO [a]
pull most next
  | most <= 0 = pure []
  | otherwise = next >>= maybe (pure []) (\row -> (row :) <$> pull (most - 1) next)

-- | The value of each key: its records of all tiers, older first.
modelOf :: Tiers -> Map ByteString ByteString
modelOf tiers = Map.filter (not . BS.null) (foldl add Map.empty (concat (tiers.base : tiers.recent : tiers.layer)))
  where
    add values (key, value) = Map.insert key (combined key (Map.findWithDefault "" key values) value) values

-- | An empty value deletes, one that starts with @+@ goes after the older
-- one, and any other replaces it: the order of the records counts.
combined :: ByteString -> ByteString -> ByteString -> ByteString
combined _ older newer = case BC.uncons newer of
  Just ('+', more) -> older <> more
  _ -> newer

schemaOf :: Int -> Schema
schemaOf keySize = Schema {arrays = [], slots = [], indexes = [], runs = [RunSpec {name = "run", keySize, combine = combined}]}

stepOf :: Word32 -> [(ByteString, ByteString)] -> Step
stepOf height records =
  Step
    { id = StepId height (BC.pack ("step" <> show height)),
      appended = [],
      grown = [],
      fills = [],
      bounds = [],
      entries = [],
      records = [("run", records)],
      tags = []
    }

-- | The highest number of a key in 'genTiers'.
keyCount :: Int
keyCount = 1200

-- | The key of a number, in the order of the numbers and with room
-- between two of them. Above 8 bytes, four keys in a row share their
-- first 8.
keyOf :: Int -> Int -> ByteString
keyOf keySize n
  | keySize == 8 = bytesOf 8 (spread n)
  | otherwise = bytesOf 8 (spread (n `div` 4)) <> BS.replicate (keySize - 9) 3 <> BS.singleton (fromIntegral (64 * (n `mod` 4) + 32))
  where
    spread i = (toInteger i + 1) * 0x000a0b0c0d0e0f11

-- | The keys just below and just above a key, of its size.
below, above :: ByteString -> ByteString
below key = bytesOf (BS.length key) (numberOf key - 1)
above key = bytesOf (BS.length key) (numberOf key + 1)

numberOf :: ByteString -> Integer
numberOf = BS.foldl' (\n byte -> n `shiftL` 8 .|. toInteger byte) 0

bytesOf :: Int -> Integer -> ByteString
bytesOf size n = BS.pack [fromInteger (n `shiftR` (8 * i)) | i <- [size - 1, size - 2 .. 0]]

-- | A base tier and a recent tier of many blocks, each with values of
-- 5,000 and of 20,000 bytes, and three steps.
genTiers :: Int -> Gen Tiers
genTiers keySize = do
  base <- tier 2 [(1, plain)] >>= large
  recent <- tier 5 newer >>= large
  layer <- vectorOf 3 (tier 12 newer)
  pure Tiers {base, recent, layer}
  where
    newer = [(2, plain), (1, pure ""), (2, BC.cons '+' <$> plain)]
    plain = (\size n -> BC.pack (show (n :: Int)) <> BC.replicate size 'x') <$> choose (0, 120) <*> choose (0, 999999)
    -- one key in so many
    tier every values = do
      chosen <- foldM (\keys n -> (\i -> if i == 1 then n : keys else keys) <$> choose (1, every :: Int)) [] [keyCount - 1, keyCount - 2 .. 0]
      mapM (\n -> (keyOf keySize n,) <$> frequency values) chosen
    large records = do
      places <- Map.fromList . (`zip` [5000, 20000, 5000, 20000]) <$> vectorOf 4 (choose (0, length records - 1))
      pure [(key, maybe value (`BC.replicate` 'y') (Map.lookup place places)) | (place, (key, value)) <- zip [0 ..] records]
