{-# LANGUAGE OverloadedStrings #-}

-- | The lines of a manifest: written and read back, and what is refused.
module Sediment.ManifestSpec (spec) where

import Data.Either (isLeft)
import Data.Word (Word32, Word8)
import Sediment.Manifest
import Test.Hspec

spec :: Spec
spec = do
  describe "encodeLines" $
    it "writes the first line, the lines of words and the last line" $
      encodeLines "store" 3 [["height", "12"], ["txs", "txs.dat", "8"]] `shouldBe` "store 3\nheight 12\ntxs txs.dat 8\nend\n"
  describe "decodeLines" $ do
    it "reads the lines of words back" $
      decodeLines "store" 3 "store 3\nheight 12\ntxs txs.dat 8\nend\n" `shouldBe` Right [["height", "12"], ["txs", "txs.dat", "8"]]
    it "refuses a manifest of another version, with its version" $
      decodeLines "store" 3 "store 2\nend\n" `shouldBe` Left (OtherVersion 2)
    it "refuses another first line" $
      decodeLines "store" 3 "other 3\nend\n" `shouldBe` Left (Malformed "not a manifest of this version")
    it "refuses a manifest cut short" $ do
      decodeLines "store" 3 "store 3\nheight 12\n" `shouldBe` Left (Malformed "the manifest is cut short")
      decodeLines "store" 3 "store 3\nend" `shouldBe` Left (Malformed "the manifest is cut short")
    it "refuses an empty line" $
      decodeLines "store" 3 "store 3\n\nend\n" `shouldBe` Left (Malformed "the manifest has an empty line")
  describe "checkLabels" $ do
    it "passes known labels, each once" $
      checkLabels ["a", "b"] [["a", "1"], ["b"]] `shouldBe` Right ()
    it "refuses a label that the version does not know" $
      checkLabels ["a"] [["c", "1"]] `shouldBe` Left "the manifest has a line that this version does not know"
    it "refuses a label that is there twice" $
      checkLabels ["a"] [["a", "1"], ["a", "2"]] `shouldBe` Left "the manifest has two lines a"
  describe "oneValue" $ do
    it "gives the one value of a line" $
      oneValue (number @Word32) [["height", "12"]] "height" `shouldBe` Right 12
    it "refuses a line that is not there" $
      oneValue (number @Word32) [] "height" `shouldBe` Left "the manifest has no line height"
    it "refuses a line with a wrong value" $
      oneValue (number @Word32) [["height", "x"]] "height" `shouldBe` Left "the manifest has a wrong line height"
  describe "number" $ do
    it "reads decimal digits" $
      number @Word32 "4294967295" `shouldBe` Just maxBound
    it "refuses a number that its type does not hold, a sign, a space and a 0 before other digits" $
      map (number @Word8) ["256", "-1", "+1", " 1", "01", ""] `shouldBe` replicate 6 Nothing
    it "reads 0" $
      number @Word8 "0" `shouldBe` Just 0
  describe "fileName" $ do
    it "takes letters, digits, dots, dashes and underscores" $
      fmap fileNameText (fileName "txids-recent-12.keys") `shouldBe` Just "txids-recent-12.keys"
    it "refuses a slash, a space, an empty name, . and .." $
      map fileName ["a/b", "a b", "", ".", ".."] `shouldBe` replicate 5 Nothing
  describe "versionOf" $
    it "gives the version of the first line of the format, and nothing for another format" $
      (versionOf "store" "store 7\nend\n", versionOf "store" "other 7\n", isLeft (decodeLines "store" 1 "")) `shouldBe` (Just 7, Nothing, True)
