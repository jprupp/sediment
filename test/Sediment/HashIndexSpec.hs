{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The hash index: built from records in any order, every key finds its
-- payload among its candidates, and the records come back out.
module Sediment.HashIndexSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.List (nub, sort)
import Sediment.File (bytesFile)
import Sediment.HashIndex
import Sediment.Hex (hex)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "bucketBitsFor" $ do
    it "takes no bucket bit for 256 records or fewer" $
      map bucketBitsFor [0, 1, 256] `shouldBe` [0, 0, 0]
    it "takes the fewest bits that leave 256 records a bucket or fewer" $
      map bucketBitsFor [257, 512, 513, 1468167077] `shouldBe` [1, 1, 2, 23]
  describe "buildIndex" $ do
    it "groups the records by bucket and sorts them by fingerprint" $ do
      -- 1 bucket bit: keys 80.. go to bucket 1, keys 00.. to bucket 0
      let layout = HashLayout {bucketBits = 1, payloadSize = 1}
          records = BS.concat [hex "8002000000000000" <> "a", hex "0001000000000000" <> "b", hex "0000800000000000" <> "c"]
      fmap (\(index, directory) -> (index, directoryBytes directory)) (buildIndex layout records)
        `shouldBe` Right
          ( BS.concat [hex "0001" <> "c", hex "0002" <> "b", hex "0004" <> "a"],
            hex "000000000000000000060000000009"
          )
    it "refuses records that are not whole" $
      buildIndex (HashLayout 2 4) (BS.replicate 13 0) `shouldSatisfy` isLeft
    it "refuses more than 32 bucket bits" $
      buildIndex (HashLayout 33 4) BS.empty `shouldSatisfy` isLeft
  describe "candidates" $ do
    prop "finds the payload of every key among its candidates" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, payloadSize = 4}
          payloads = [BS.pack [0, 0, 0, fromIntegral n] | n <- [0 .. length keys - 1]]
      Right (index, directory) <- pure (buildIndex layout . BS.concat =<< sequence (zipWith (recordOf layout) keys payloads))
      let hashIndex = HashIndex {directory, file = bytesFile index}
      found <- mapM (candidates hashIndex) keys
      and (zipWith (\payload got -> either (const False) (payload `elem`) got) payloads found) `shouldBe` True
    it "gives no candidate for a key of an empty bucket" $ do
      let layout = HashLayout {bucketBits = 4, payloadSize = 0}
      Right (index, directory) <- pure (buildIndex layout (hex "1000000000000000"))
      candidates HashIndex {directory, file = bytesFile index} (hex "2000000000000000") `shouldReturn` Right []
    it "refuses a key of fewer than 8 bytes" $ do
      Right (index, directory) <- pure (buildIndex (HashLayout 0 0) BS.empty)
      candidates HashIndex {directory, file = bytesFile index} "short" >>= (`shouldSatisfy` isLeft)
    it "refuses an index that ends before its bucket" $ do
      let layout = HashLayout {bucketBits = 0, payloadSize = 2}
      Right (index, directory) <- pure (buildIndex layout (hex "0000000000000000ffff"))
      candidates HashIndex {directory, file = bytesFile (BS.take 2 index)} (hex "0000000000000000") >>= (`shouldSatisfy` isLeft)
  describe "indexRecords" $
    prop "gives records that build the same index again" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, payloadSize = 1}
      Right (index, directory) <- pure (buildIndex layout . BS.concat =<< mapM (\key -> recordOf layout key "x") keys)
      (buildIndex layout =<< indexRecords directory index) `shouldBe` Right (index, directory)
  describe "loadDirectory" $ do
    prop "reads back the bytes of a directory" $ \(Keys keys) bits -> do
      let layout = HashLayout {bucketBits = bits `mod` 12, payloadSize = 3}
      Right (_, directory) <- pure (buildIndex layout . BS.concat =<< mapM (\key -> recordOf layout key "abc") keys)
      loadDirectory layout (directoryBytes directory) `shouldBe` Right directory
    it "refuses a directory of another count of buckets" $
      loadDirectory (HashLayout 1 0) (BS.replicate 10 0) `shouldSatisfy` isLeft
    it "refuses a bucket that is not whole records" $
      loadDirectory (HashLayout 0 1) (hex "00000000000000000004") `shouldSatisfy` isLeft

-- | Keys of 8 to 12 bytes, each once.
newtype Keys = Keys [ByteString]
  deriving (Show)

instance Arbitrary Keys where
  arbitrary = do
    count <- chooseInt (0, 300)
    keys <- vectorOf count (chooseInt (8, 12) >>= \size -> BS.pack <$> vectorOf size arbitrary)
    pure (Keys (nub (sort keys)))
