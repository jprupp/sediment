{-# LANGUAGE OverloadedStrings #-}

-- | The numbers of variable length of the address file: numbers written
-- out in hex, the forms that are refused, and generated numbers written
-- and read back.
module Sediment.VlqSpec (spec) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Word (Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr, minusPtr)
import Sediment.Hex (hex)
import Sediment.Vlq
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (arbitrary, chooseInt, forAll, ioProperty, (===))

spec :: Spec
spec = do
  describe "pokeVlq" $ do
    it "writes 0 as one byte 00" $
      poked 0 `shouldReturn` hex "00"
    it "writes 127, the largest number of 7 bits, as 7f" $
      poked 127 `shouldReturn` hex "7f"
    it "writes 128 as 8100: the group 1 with the high bit set, then the group 0" $
      poked 128 `shouldReturn` hex "8100"
    it "writes 300 as 822c" $
      -- 300 = 2 × 128 + 44, and 44 is 0x2c
      poked 300 `shouldReturn` hex "822c"
    it "writes 16,383, the largest number of 14 bits, as ff7f" $
      poked 16383 `shouldReturn` hex "ff7f"
    it "writes 16,384 as 818000" $
      poked 16384 `shouldReturn` hex "818000"
    it "writes the largest number of 64 bits in 10 bytes" $
      -- 64 bits are one bit, then 9 groups of 7 bits
      poked maxBound `shouldReturn` hex "81ffffffffffffffff7f"

  describe "vlqSize" $ do
    it "counts 1 byte up to 127, 2 up to 16,383, 3 up to 2,097,151, then 4" $
      map vlqSize [0, 127, 128, 16383, 16384, 2097151, 2097152] `shouldBe` [1, 1, 2, 2, 3, 3, 4]
    it "counts 10 bytes for the largest number of 64 bits" $
      vlqSize maxBound `shouldBe` 10

  describe "vlqAt" $ do
    it "reads 822c at an offset as 300, and gives the offset after it" $
      readAt (hex "ff822c7f") 1 `shouldBe` Right (300, 3)
    it "reads 81ffffffffffffffff7f as the largest number of 64 bits" $
      readAt (hex "81ffffffffffffffff7f") 0 `shouldBe` Right (maxBound, 10)
    it "reads one number and leaves the bytes after it" $
      -- 8100 is 128, and 7f is 127
      (readAt (hex "81007f") 0, readAt (hex "81007f") 2) `shouldBe` (Right (128, 2), Right (127, 3))
    it "refuses 8001, which is 1 with a group of zeros before it" $
      readAt (hex "8001") 0 `shouldSatisfy` isLeft
    it "refuses a number of 65 bits" $
      -- The first group is 2, where the largest number of 64 bits has 1
      readAt (hex "82ffffffffffffffff7f") 0 `shouldSatisfy` isLeft
    it "refuses bytes that end inside a number" $
      readAt (hex "8180") 0 `shouldSatisfy` isLeft
    it "refuses an offset at the end of the bytes" $
      readAt (hex "822c") 2 `shouldSatisfy` isLeft

  describe "a number written and read back" $
    prop "is the same number, after other bytes, in as many bytes as vlqSize says" $
      -- Numbers of every length: a number of 64 bits, less its last bits
      forAll ((,) <$> arbitrary <*> chooseInt (0, 63)) $ \(bits, cut) ->
        let n = (bits :: Word64) `shiftR` cut
         in ioProperty $ do
              bytes <- poked n
              pure ((readAt (hex "ff" <> bytes) 1, BS.length bytes) === (Right (n, 1 + vlqSize n), vlqSize n))

-- | The number that 'vlqAt' reads at an offset, with the offset after
-- it, or why it cannot.
readAt :: ByteString -> Int -> Either String (Word64, Int)
readAt bytes at = vlqAt bytes at Left (\n next -> Right (n, next))

-- | The bytes that 'pokeVlq' writes for a number: from the place that
-- it is given to the place that it gives.
poked :: Word64 -> IO ByteString
poked n = allocaBytes 16 $ \at -> do
  end <- pokeVlq at n
  BS.packCStringLen (castPtr at, end `minusPtr` at)
