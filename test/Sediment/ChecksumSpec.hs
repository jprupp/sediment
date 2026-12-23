{-# LANGUAGE OverloadedStrings #-}

-- | The checksum: known answers of XXH64 (seed 0, computed with
-- libxxhash), the file against the bytes, the hex, and that a changed
-- byte changes it.
module Sediment.ChecksumSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)
import Sediment.Checksum
import Sediment.Folder (withFolder)
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "checksumBytes" $ do
    it "gives the known answers of the empty string and of abc" $ do
      checksumBytes "" >>= (`shouldBe` Checksum 0xef46db3751d8e999)
      checksumBytes "abc" >>= (`shouldBe` Checksum 0x44bc2cf5ad770999)
    mapM_
      ( \(size, expected) ->
          it ("gives the known answer for " <> show size <> " bytes") $
            checksumBytes (filler size) >>= (`shouldBe` Checksum expected)
      )
      known
  describe "checksumFile" $
    mapM_
      ( \(size, expected) ->
          it ("equals checksumBytes for " <> show size <> " bytes") $
            withFolder $ \folder -> do
              let path = folder </> "f"
              BS.writeFile path (filler size)
              checksumFile path >>= (`shouldBe` Checksum expected)
              byBytes <- checksumBytes (filler size)
              checksumFile path >>= (`shouldBe` byBytes)
      )
      ((0, 0xef46db3751d8e999) : known)
  describe "hex" $ do
    prop "round trips" $ \word ->
      checksumFromHex (checksumHex (Checksum word)) === Just (Checksum word)
    it "is 16 digits of lower case" $
      checksumHex (Checksum 0xef46db3751d8e999) `shouldBe` "ef46db3751d8e999"
    it "keeps the leading zeros" $
      checksumHex (Checksum 0xab) `shouldBe` "00000000000000ab"
    it "refuses upper case" $
      checksumFromHex "EF46DB3751D8E999" `shouldBe` Nothing
    it "refuses 15 and 17 digits" $ do
      checksumFromHex "ef46db3751d8e99" `shouldBe` Nothing
      checksumFromHex "ef46db3751d8e9990" `shouldBe` Nothing
    it "refuses other letters, signs and spaces" $
      mapM_
        (\bad -> checksumFromHex bad `shouldBe` Nothing)
        ["gf46db3751d8e999", "ef46db3751d8e99g", "+f46db3751d8e999", " f46db3751d8e999", "ef46db3751d8e99\n", ""]
  describe "a changed byte" $
    prop "changes the checksum" $ \(NonEmpty bytes) -> forAll (chooseInt (0, length bytes - 1)) $ \at -> forAll (chooseEnum (1, 255)) $ \delta ->
      ioProperty $ do
        let original = BS.pack bytes
            changed = BS.pack [if i == at then b + delta else b | (i, b) <- zip [0 ..] bytes]
        before <- checksumBytes original
        after <- checksumBytes changed
        pure (before =/= after)

-- | The bytes of a size that the expected values were computed from:
-- byte i is (i * 7 + i div 256) mod 256.
filler :: Int -> ByteString
filler size = fst (BS.unfoldrN size (\i -> Just (fromIntegral (i * 7 + i `div` 256), i + 1)) 0)

-- | Size and XXH64 (seed 0) from libxxhash.so.0 through Python ctypes.
known :: [(Int, Word64)]
known =
  [ (1, 0xe934a84adb052768),
    (4, 0xae5acdc00a55ac41),
    (7, 0xd734a6b26f3da63e),
    (8, 0x87116b3365b924eb),
    (12, 0x14b8433b9a14e611),
    (31, 0x0f187c62b1e722b7),
    (32, 0x91b0cb0931a8c629),
    (33, 0x931b043cf8d65b94),
    (1048575, 0x55e536488e631e3d),
    (1048576, 0xabc3787cb3499706),
    (1048577, 0x7b94201116b83988)
  ]

