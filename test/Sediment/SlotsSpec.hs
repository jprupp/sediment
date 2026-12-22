{-# LANGUAGE OverloadedStrings #-}

-- | Slots filled in place, their undo list, and the ends of arrays.
module Sediment.SlotsSpec (spec) where

import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Sediment.Array (recordsAt, replaceEnd)
import Sediment.File (bytesFile)
import Sediment.Folder (withFolder)
import Sediment.Hex (hex)
import Sediment.Slots
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  describe "writeInPlace" $
    it "writes the bytes of each slot at its place, and leaves the others" $
      withFolder $ \folder -> do
        let path = folder </> "slots"
        BS.writeFile path (BS.replicate 12 0)
        writeInPlace path 3 [(1, "abc"), (3, "xyz")]
        BS.readFile path `shouldReturn` BS.concat [BS.replicate 3 0, "abc", BS.replicate 3 0, "xyz"]
  describe "the undo list" $ do
    it "writes its line, the bytes of the caller and each slot in 8 bytes" $
      encodeUndoList "undo 1\n" "hd" [1, 258] `shouldBe` "undo 1\nhd" <> hex "00000000000000010000000000000102"
    it "reads back what it wrote" $
      decodeUndoList "undo 1\n" 2 (encodeUndoList "undo 1\n" "hd" [1, 258]) `shouldBe` Right ("hd", [1, 258])
    it "refuses another first line" $
      decodeUndoList "undo 1\n" 2 "undo 2\nhd" `shouldSatisfy` isLeft
    it "refuses a list cut inside the bytes of the caller" $
      decodeUndoList "undo 1\n" 4 "undo 1\nhd" `shouldSatisfy` isLeft
  describe "replaceEnd" $ do
    it "writes bytes at an offset and cuts the file where they end" $
      withFolder $ \folder -> do
        let path = folder </> "array"
        BS.writeFile path "0123456789"
        replaceEnd path 4 "ab"
        BS.readFile path `shouldReturn` "0123ab"
    it "cuts the file at the offset with no bytes" $
      withFolder $ \folder -> do
        let path = folder </> "array"
        BS.writeFile path "0123456789"
        replaceEnd path 3 BS.empty
        BS.readFile path `shouldReturn` "012"
  describe "recordsAt" $
    it "gives the records from a number, and fewer at the end of the file" $ do
      recordsAt (bytesFile "aabbccdd") 2 1 2 `shouldReturn` ("bbcc" :: BS.ByteString)
      recordsAt (bytesFile "aabbccdd") 2 3 2 `shouldReturn` ("dd" :: BS.ByteString)
