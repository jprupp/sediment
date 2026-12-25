{-# LANGUAGE OverloadedStrings #-}

-- | The checksum: known answers of XXH64 (seed 0, computed with
-- libxxhash), the file against the bytes, the hex, and that a changed
-- byte changes it.
module Sediment.ChecksumSpec (spec) where

import Control.Monad (foldM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafePackCStringLen)
import Data.Word (Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (castPtr)
import Sediment.Checksum
import Sediment.Drive (withFd)
import Sediment.File (positionedFile)
import Sediment.Folder (withFolder)
import System.FilePath ((</>))
import System.Posix.IO (OpenMode (ReadOnly))
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "checksumBytes" $ do
    it "gives the known answers of the empty string and of abc" $ do
      checksumBytes "" `shouldBe` Checksum 0xef46db3751d8e999
      checksumBytes "abc" `shouldBe` Checksum 0x44bc2cf5ad770999
    mapM_
      ( \(size, expected) ->
          it ("gives the known answer for " <> show size <> " bytes") $
            checksumBytes (filler size) `shouldBe` Checksum expected
      )
      known
  describe "checksumFile, and checksumOf an open file" $
    mapM_
      ( \(size, expected) ->
          it ("give the known answer for " <> show size <> " bytes") $
            withFolder $ \folder -> do
              let path = folder </> "f"
              BS.writeFile path (filler size)
              checksumFile path `shouldReturn` Checksum expected
              withFd path ReadOnly (checksumOf . positionedFile path size) `shouldReturn` Checksum expected
      )
      ((0, 0xef46db3751d8e999) : known)
  describe "the bytes of a file added as they are written" $ do
    prop "give the checksum of the whole, however they are cut" $ \cuts (NonNegative size) -> ioProperty $ do
      let bytes = filler (size * 7)
          pieces :: ByteString -> [NonNegative (Small Int)] -> [ByteString]
          pieces rest = \case
            [] -> [rest]
            NonNegative (Small cut) : others -> let (piece, left) = BS.splitAt cut rest in piece : pieces left others
      summed <- foldM addBytes noBytes (pieces bytes cuts) >>= checksumSoFar
      pure (summed === checksumBytes bytes)
    it "give the known answer of a mebibyte and a byte, in pieces of 1,000 bytes" $ do
      let thousands bytes
            | BS.null bytes = []
            | otherwise = BS.take 1000 bytes : thousands (BS.drop 1000 bytes)
      (foldM addBytes noBytes (thousands (filler 1048577)) >>= checksumSoFar)
        `shouldReturn` Checksum 0x7b94201116b83988
    it "may change in memory once they are added" $
      -- Less than a stripe of 32 bytes, and more
      forM_ [20, 40] $ \size -> do
        summing <- allocaBytes size $ \memory -> do
          fillBytes memory 1 size
          summed <- unsafePackCStringLen (castPtr memory, size) >>= addBytes noBytes
          fillBytes memory 2 size
          pure summed
        checksumSoFar summing `shouldReturn` checksumBytes (BS.replicate size 1)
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
      checksumBytes (BS.pack bytes) =/= checksumBytes (BS.pack [if i == at then b + delta else b | (i, b) <- zip [0 ..] bytes])

-- | The bytes of a size that the expected values were computed from:
-- byte i is (i * 7 + i div 256) mod 256.
filler :: Int -> ByteString
filler size = fst (BS.unfoldrN size (\(i :: Int) -> Just (fromIntegral (i * 7 + i `div` 256), i + 1)) 0)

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
