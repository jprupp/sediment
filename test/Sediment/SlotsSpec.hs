{-# LANGUAGE OverloadedStrings #-}

-- | Slots filled in place, their undo list, the ends of arrays, and
-- arrays kept open.
module Sediment.SlotsSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Sediment.Array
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
  describe "writeInPlace sizes" $
    it "refuses a value that is not the size of a slot" $
      withFolder $ \folder -> do
        let path = folder </> "slots"
        BS.writeFile path (BS.replicate 12 0)
        writeInPlace path 3 [(1, "abcd")] `shouldThrow` anyIOException
        BS.readFile path `shouldReturn` BS.replicate 12 0
  describe "the undo list" $ do
    it "writes its line, the bytes of the caller and each slot in 8 bytes" $
      encodeUndoList "undo 1\n" "hd" [1, 258] `shouldBe` "undo 1\nhd" <> hex "00000000000000010000000000000102"
    it "reads back what it wrote" $
      decodeUndoList "undo 1\n" 2 (encodeUndoList "undo 1\n" "hd" [1, 258]) `shouldBe` Right ("hd", [1, 258])
    it "refuses another first line" $
      decodeUndoList "undo 1\n" 2 "undo 2\nhd" `shouldSatisfy` isLeft
    it "refuses a list cut inside the bytes of the caller" $
      decodeUndoList "undo 1\n" 4 "undo 1\nhd" `shouldSatisfy` isLeft
    it "refuses slots that end in stray bytes" $
      decodeUndoList "undo 1\n" 2 (encodeUndoList "undo 1\n" "hd" [1] <> "abc") `shouldSatisfy` isLeft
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
  describe "Records" $ do
    it "opens a new file empty, and an old one at its last whole record" $
      withFolder $ \folder -> do
        let path = folder </> "records"
        bracket (openRecords path 4) closeRecords $ \records -> recordsEnd records `shouldReturn` 0
        BS.writeFile path "aaaabbbbcc"
        bracket (openRecords path 4) closeRecords $ \records -> recordsEnd records `shouldReturn` 2
    it "reads the records written past the size the file had when it was opened" $
      withFolder $ \folder -> do
        let path = folder </> "records"
        bracket (openRecords path 2) closeRecords $ \records -> do
          writeRecords records 0 "aabb"
          setRecordsEnd records 2
          writeRecords records 2 "ccdd"
          syncRecords records
          readRecords records 1 2 `shouldReturn` "bbcc"
          readRecords records 3 4 `shouldReturn` "dd"
          readRecords records 4 1 `shouldReturn` ""
          recordsEnd records `shouldReturn` 2
        BS.readFile path `shouldReturn` "aabbccdd"
    it "writes a batch again over the one that a crash left past the end" $
      withFolder $ \folder -> do
        let path = folder </> "records"
        BS.writeFile path "aabbx"
        bracket (openRecords path 2) closeRecords $ \records -> do
          end <- recordsEnd records
          writeRecords records end "cc"
          readRecords records 0 3 `shouldReturn` "aabbcc"
    it "refuses a record of no bytes" $
      withFolder $
        \folder -> openRecords (folder </> "records") 0 `shouldThrow` anyIOException
