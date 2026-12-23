{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The hash index: built from records in any order, every key finds its
-- payload among its candidates, and the records come back out.
module Sediment.HashIndexSpec (spec) where

import Control.Monad (foldM_, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.List (nub, sort)
import Data.Vector.Unboxed qualified as VU
import Sediment.File (bytesFile)
import Sediment.HashIndex
import Sediment.Hex (hex)
import Sediment.Seeded (Seed, seedFromHex)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "bucketBitsFor" $ do
    it "takes no bucket bit for 256 records or fewer" $
      map bucketBitsFor [0, 1, 256] `shouldBe` [0, 0, 0]
    it "takes the fewest bits that leave 256 records a bucket or fewer" $
      map bucketBitsFor [257, 512, 513, 1468167077] `shouldBe` [1, 1, 2, 23]
  describe "layoutFor" $ do
    let shape layout = (layout.bucketBits, layout.fingerprintSize)
        made sources count = shape (layoutFor sources count 4 AsIs)
        old bits = HashLayout {bucketBits = bits, fingerprintSize = 2, payloadSize = 4, cut = AsIs}
    it "gives few buckets a wide fingerprint, and 23 bits one of 2 bytes" $
      map (made []) [0, 256, 257, 2 ^ (15 :: Int), 2 ^ (16 :: Int), 2 ^ (24 :: Int), 1468167077, 2 ^ (31 :: Int), 2 ^ (32 :: Int)]
        `shouldBe` [(0, 5), (0, 5), (1, 5), (7, 4), (8, 4), (16, 3), (23, 2), (23, 2), (24, 2)]
    it "gives a grown index the layout of one built whole, up to 23 bucket bits" $
      forM_ [0, 256, 300, 2 ^ (16 :: Int), 2 ^ (31 :: Int)] $ \count ->
        map (made [layoutFor [] small 4 AsIs | small <- [0, 100000]]) [count] `shouldBe` [made [] count]
    it "stops at 23 bucket bits for an index that grew" $
      made [layoutFor [] 0 4 AsIs] (2 ^ (33 :: Int)) `shouldBe` (23, 2)
    it "keeps the buckets of an index whose fingerprints are too narrow to grow" $
      map (made [old 4, layoutFor [] 0 4 AsIs]) [0, 1000000] `shouldBe` [(4, 2), (4, 2)]
  describe "buildIndex" $ do
    it "groups the records by bucket and sorts them by fingerprint" $ do
      -- 1 bucket bit: keys 80.. go to bucket 1, keys 00.. to bucket 0
      let layout = HashLayout {bucketBits = 1, fingerprintSize = 2, payloadSize = 1, cut = AsIs}
          records = BS.concat [hex "8002000000000000" <> "a", hex "0001000000000000" <> "b", hex "0000800000000000" <> "c"]
      fmap (\(index, directory) -> (index, directoryBytes directory)) (buildIndex layout records)
        `shouldBe` Right
          ( BS.concat [hex "0001" <> "c", hex "0002" <> "b", hex "0004" <> "a"],
            hex "000000000000000000060000000009"
          )
    it "refuses records that are not whole" $
      buildIndex (HashLayout 2 2 4 AsIs) (BS.replicate 13 0) `shouldSatisfy` isLeft
    it "refuses more than 32 bucket bits" $
      buildIndex (HashLayout 33 2 4 AsIs) BS.empty `shouldSatisfy` isLeft
  describe "buildPart" $ do
    prop "builds, part by part over any ranges of buckets, the index that buildIndex builds" $ \(Keys keys) bits (cuts :: [Int]) -> do
      let layout = HashLayout {bucketBits = bits `mod` 8, fingerprintSize = 2, payloadSize = 1, cut = AsIs}
          buckets = 2 ^ layout.bucketBits :: Int
          ends = sort (nub ([0, buckets] <> [c `mod` (buckets + 1) | c <- cuts]))
          bucketOf record = fromIntegral (BS.index record 0) * buckets `div` 256
      Right records <- pure (mapM (\key -> recordOf layout key "p") keys)
      let parts = [buildPart layout from to (BS.concat [r | r <- records, bucketOf r >= from, bucketOf r < to]) | (from, to) <- zip ends (drop 1 ends)]
      Right built <- pure (sequence parts)
      Right directory <- pure (directoryOf layout (VU.concat (map snd built)))
      fmap (\(index, whole) -> (index, directoryBytes whole)) (buildIndex layout (BS.concat records))
        `shouldBe` Right (BS.concat (map fst built), directoryBytes directory)
    it "refuses a record of a bucket outside its range" $
      -- 1 bucket bit: a key 80.. is of bucket 1
      buildPart (HashLayout 1 2 0 AsIs) 0 1 (hex "8000000000000000") `shouldSatisfy` isLeft
    it "refuses counts that are not one for each bucket" $
      directoryOf (HashLayout 2 2 0 AsIs) (VU.fromList [1, 2, 3]) `shouldSatisfy` isLeft

  describe "candidatesIn" $
    prop "gives the records of a fingerprint, all and no other, in their order" $
      forAll (elements [0, 1, 2, 3, 20] >>= \count -> vectorOf count (elements [0x0001, 0x0100, 0x0101, 0xffff])) $ \unsorted -> do
        let fingerprints = sort unsorted
            layout = HashLayout {bucketBits = 0, fingerprintSize = 2, payloadSize = 1, cut = AsIs}
            records = zip fingerprints (map BS.singleton [0 ..])
            bucket = BS.concat [BS.pack [fromIntegral (f `div` 256), fromIntegral f] <> payload | (f, payload) <- records]
        conjoin
          [ candidatesIn layout bucket sought === [payload | (f, payload) <- records, f == sought]
          | sought <- [0x0000, 0x0001, 0x0002, 0x0100, 0x0101, 0x0200, 0xffff]
          ]
  describe "candidates" $ do
    prop "finds the payload of every key among its candidates" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, fingerprintSize = 2, payloadSize = 4, cut = AsIs}
          payloads = [BS.pack [0, 0, 0, fromIntegral n] | n <- [0 .. length keys - 1]]
      Right (index, directory) <- pure (buildIndex layout . BS.concat =<< sequence (zipWith (recordOf layout) keys payloads))
      let hashIndex = HashIndex {directory, file = bytesFile index}
      found <- mapM (candidates hashIndex) keys
      and (zipWith (\payload got -> either (const False) (payload `elem`) got) payloads found) `shouldBe` True
    it "gives no candidate for a key of an empty bucket" $ do
      let layout = HashLayout {bucketBits = 4, fingerprintSize = 2, payloadSize = 0, cut = AsIs}
      Right (index, directory) <- pure (buildIndex layout (hex "1000000000000000"))
      candidates HashIndex {directory, file = bytesFile index} (hex "2000000000000000") `shouldReturn` Right []
    prop "gives, from one prefix of a key, what each index of the same cut gives for the key" $
      \(Keys keys) seeded -> do
        let cut = if seeded then Seeded seedA else AsIs
            payloads = [BS.singleton (fromIntegral n) | n <- [0 .. length keys - 1]]
            build bucketBits fingerprintSize = do
              let layout = HashLayout {bucketBits, fingerprintSize, payloadSize = 1, cut}
              Right (index, directory) <- pure (buildIndex layout . BS.concat =<< sequence (zipWith (recordOf layout) keys payloads))
              pure HashIndex {directory, file = bytesFile index}
        small <- build 0 5
        large <- build 9 2
        forM_ (take 20 keys) $ \key -> do
          Right prefix <- pure (prefixOfKey small.directory.layout key)
          forM_ [small, large] $ \index -> do
            wanted <- candidates index key
            candidatesAt index prefix `shouldReturn` wanted
    it "refuses a key of fewer than 8 bytes" $ do
      Right (index, directory) <- pure (buildIndex (HashLayout 0 2 0 AsIs) BS.empty)
      candidates HashIndex {directory, file = bytesFile index} "short" >>= (`shouldSatisfy` isLeft)
    it "refuses an index that ends before its bucket" $ do
      let layout = HashLayout {bucketBits = 0, fingerprintSize = 2, payloadSize = 2, cut = AsIs}
      Right (index, directory) <- pure (buildIndex layout (hex "0000000000000000ffff"))
      candidates HashIndex {directory, file = bytesFile (BS.take 2 index)} (hex "0000000000000000") >>= (`shouldSatisfy` isLeft)
  describe "a seeded index" $ do
    modifyMaxSuccess (const 10) $
      prop "finds the payload of every key it was built with, of any length" $ \(Keys keys) bits -> do
        let layout = HashLayout {bucketBits = bits `mod` 12, fingerprintSize = 2, payloadSize = 4, cut = Seeded seedA}
            payloads = [BS.pack [0, 0, 0, fromIntegral n] | n <- [0 .. length keys - 1]]
        Right (index, directory) <- pure (buildIndex layout . BS.concat =<< sequence (zipWith (recordOf layout) keys payloads))
        found <- mapM (candidates HashIndex {directory, file = bytesFile index}) keys
        and (zipWith (\payload got -> either (const False) (payload `elem`) got) payloads found) `shouldBe` True
    it "takes a key of fewer than 8 bytes" $ do
      let layout = HashLayout {bucketBits = 0, fingerprintSize = 2, payloadSize = 1, cut = Seeded seedA}
      Right (index, directory) <- pure (buildIndex layout =<< recordOf layout "ab" "x")
      candidates HashIndex {directory, file = bytesFile index} "ab" `shouldReturn` Right ["x"]
    it "puts the same keys in other buckets under another seed" $ do
      let keys = [BS.pack [fromIntegral (n `div` 256), fromIntegral n] | n <- [0 .. 999 :: Int]]
          payloads = [BS.pack [fromIntegral (n `div` 256), fromIntegral n] | n <- [0 .. 999 :: Int]]
          build seed = do
            let layout = HashLayout {bucketBits = 6, fingerprintSize = 2, payloadSize = 2, cut = Seeded seed}
            Right (index, directory) <- pure (buildIndex layout . BS.concat =<< sequence (zipWith (recordOf layout) keys payloads))
            pure (index, directory)
          hits index directory = do
            found <- mapM (candidates HashIndex {directory, file = bytesFile index}) keys
            pure (length [() | (payload, Right got) <- zip payloads found, payload `elem` got])
      (indexA, directoryA) <- build seedA
      (_, directoryB) <- build seedB
      -- a lookup with the seed of another build finds almost nothing
      let layoutB = HashLayout {bucketBits = 6, fingerprintSize = 2, payloadSize = 2, cut = Seeded seedB}
      hitsA <- hits indexA directoryA
      Right directoryOther <- pure (loadDirectory layoutB (directoryBytes directoryA))
      hitsB <- hits indexA directoryOther
      (directoryBytes directoryA /= directoryBytes directoryB, hitsA, hitsB < 20) `shouldBe` (True, 1000, True)
  describe "indexRecords" $ do
    modifyMaxSuccess (const 10) $
      prop "gives records that find every key in the layouts of other counts, again and again" $
        \(Keys keys) ->
          forAll ((,) <$> elements [Nothing, Just 0, Just 3, Just 11] <*> vectorOf 4 (chooseInt (0, 18))) $ \(narrow, growth) -> do
            let first = maybe (layoutFor [] 0 1 AsIs) (\bits -> HashLayout {bucketBits = bits, fingerprintSize = 2, payloadSize = 1, cut = AsIs}) narrow
                payloads = [BS.singleton (fromIntegral n) | n <- [0 .. length keys - 1]]
                regrow (index, directory) power = do
                  let layout = layoutFor [directory.layout] (2 ^ power) 1 AsIs
                  Right next <- pure (buildIndex layout =<< indexRecords directory index)
                  every next
                  pure next
                every (index, directory) = do
                  found <- mapM (candidates HashIndex {directory, file = bytesFile index}) keys
                  and (zipWith (\payload got -> either (const False) (payload `elem`) got) payloads found) `shouldBe` True
            Right built <- pure (buildIndex first . BS.concat =<< sequence (zipWith (recordOf first) keys payloads))
            foldM_ regrow built growth
    prop "gives records that build the same index again" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, fingerprintSize = 2, payloadSize = 1, cut = AsIs}
      Right (index, directory) <- pure (buildIndex layout . BS.concat =<< mapM (\key -> recordOf layout key "x") keys)
      (buildIndex layout =<< indexRecords directory index) `shouldBe` Right (index, directory)
  describe "loadDirectory" $ do
    prop "reads back the bytes of a directory" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, fingerprintSize = 2, payloadSize = 3, cut = AsIs}
      Right (_, directory) <- pure (buildIndex layout . BS.concat =<< mapM (\key -> recordOf layout key "abc") keys)
      loadDirectory layout (directoryBytes directory) `shouldBe` Right directory
    it "refuses a directory of another count of buckets" $
      loadDirectory (HashLayout 1 2 0 AsIs) (BS.replicate 10 0) `shouldSatisfy` isLeft
    it "refuses a bucket that is not whole records" $
      loadDirectory (HashLayout 0 2 1 AsIs) (hex "00000000000000000004") `shouldSatisfy` isLeft

-- | Two seeds.
seedA, seedB :: Seed
seedA = either error id (seedFromHex "000102030405060708090a0b0c0d0e0f")
seedB = either error id (seedFromHex "ffeeddccbbaa99887766554433221100")

-- | Keys of 8 to 12 bytes, each once.
newtype Keys = Keys [ByteString]
  deriving (Show)

instance Arbitrary Keys where
  arbitrary = do
    count <- chooseInt (0, 300)
    keys <- vectorOf count (chooseInt (8, 12) >>= \size -> BS.pack <$> vectorOf size arbitrary)
    pure (Keys (nub (sort keys)))
