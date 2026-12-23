{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The blocks of a sorted file and its table of first keys: tables
-- written out in hex, the block of a key, the tables that are refused,
-- and generated files.
module Sediment.RunSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word16BE, word32BE)
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.List (nub, sort)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Sediment.Allocated (allocatedFor, whenOptimised)
import Sediment.Folder (withFolder)
import Sediment.Hex (hex)
import Sediment.Run
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck (Gen, chooseInt, conjoin, counterexample, elements, forAll, frequency, ioProperty, listOf, listOf1, oneof, vectorOf, (===))

spec :: Spec
spec = do
  describe "a table from the records of a file" $ do
    it "starts a block at the record that would take its block past 4,096 bytes" $
      -- 3,000 + 1,000 = 4,000 fit. The record of 200 bytes at offset
      -- 4,000 = 0xfa0 does not. The one of 5,000 bytes at 4,200 = 0x1068
      -- is a block alone, and the last one starts at 9,200 = 0x23f0.
      fmap storedKeys (tableOf 2 fiveRecords)
        `shouldBe` Right (foldMap hex ["0001000000000000", "0003000000000fa0", "0004000000001068", "00050000000023f0"])
    it "keeps in a block the record that ends at its byte 4,096" $
      -- 4,000 + 96 = 4,096: the third record starts a block at 0x1000
      fmap storedKeys (tableOf 1 [("aa", 4000), ("bb", 96), ("cc", 1)])
        `shouldBe` Right (foldMap hex ["aa000000000000", "cc000000001000"])
    it "starts a block at the first record of a key, when a later record of the key would pass 4,096 bytes" $
      -- The second record of key 02 ends at 4,000 + 90 + 90 = 4,180. The
      -- two records of key 02 are a block at 4,000 = 0xfa0, and the
      -- record of key 03 fits in it.
      fmap storedKeys (tableOf 1 [("01", 4000), ("02", 90), ("02", 90), ("03", 5)])
        `shouldBe` Right (foldMap hex ["01000000000000", "02000000000fa0"])
    it "keeps the records of one key in one block, even when they have more than 4,096 bytes" $
      -- Key 01 has 3 × 3,000 bytes: key 02 starts a block at 9,000 =
      -- 0x2328
      fmap storedKeys (tableOf 1 [("01", 3000), ("01", 3000), ("01", 3000), ("02", 10)])
        `shouldBe` Right (foldMap hex ["01000000000000", "02000000002328"])
    it "has no block for a file without a record" $
      fmap (\keys -> (keysBlockCount keys, keysEnd keys)) (tableOf 2 []) `shouldBe` Right (0, 0)
    it "knows the size of the file: the sum of the sizes of the records" $
      -- 3,000 + 1,000 + 200 + 5,000 + 10
      fmap keysEnd (tableOf 2 fiveRecords) `shouldBe` Right 9210
    it "refuses a record whose key is below the key before it" $
      tableOf 2 [("0002", 10), ("0001", 10)] `shouldSatisfy` isLeft
    it "refuses a key that is not of the size of the keys of the file" $
      tableOf 2 [("0001", 10), ("000002", 10)] `shouldSatisfy` isLeft
    it "refuses a record without a byte" $
      tableOf 2 [("0001", 0)] `shouldSatisfy` isLeft

  describe "blockOf" $ do
    it "finds the block of a key that is the first of its block" $
      fmap (`blockOf` hex "0003") (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 4000 200))
    it "finds the block of a key that is inside a block" $
      fmap (`blockOf` hex "0002") (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 0 4000))
    it "gives a block of one large record its whole size" $
      fmap (`blockOf` hex "0004") (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 4200 5000))
    it "ends the last block at the end of the file" $
      fmap (`blockOf` hex "0005") (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 9200 10))
    it "finds no block for a key below the first key of the file" $
      fmap (`blockOf` hex "0000") (tableOf 2 fiveRecords) `shouldBe` Right Nothing
    it "gives the last block for a key above the last key of the file" $
      fmap (`blockOf` hex "ffff") (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 9200 10))
    it "gives the block before for a key that is between two blocks and in neither" $
      -- 0003 is at 4,000 and 0005 at 9,200: a record of key 0004 would
      -- be in the block of 0003
      fmap (`blockOf` hex "0004") (tableOf 2 [("0001", 4000), ("0003", 5200), ("0005", 10)])
        `shouldBe` Right (Just (Span 4000 5200))
    it "finds no block in a file without a record" $
      fmap (`blockOf` hex "0001") (tableOf 2 []) `shouldBe` Right Nothing
    prop "gives the last block whose first key is not above the key, for keys of any size" $
      forAll keysAndSought $ \(keySize, keys, sought) ->
        -- Each record is a block alone, and the block from an offset is
        -- the one of the record there
        let placed = zip keys (map (\n -> Span (n * 4096) 4096) [0 ..])
            expected key = listToMaybe (reverse [place | (first, place) <- placed, first <= key])
         in fmap (\table -> map (blockOf table) sought) (tableOfKeys keySize [(key, 4096) | key <- keys])
              === Right (map expected sought)
    it "allocates its answer and nothing for the search, among 1,000 blocks" $ whenOptimised $ do
      -- A 'Just' and a 'Span' of two numbers are 5 words of 8 bytes. Each
      -- record is a block alone, and each key sought is between two.
      let blocks = tableOfKeys 8 [(BS.take 8 (numbered (2 * k)), 4096) | k <- [1 .. 1000]]
          sought = [BS.take 8 (numbered (2 * k + 1)) | k <- [1 .. 1000]]
      table <- either fail pure blocks
      allocated <- allocatedFor sought (\key -> pure $! blockOf table key)
      allocated `shouldSatisfy` (< 100)

  describe "blockFrom" $ do
    it "gives the number of the block of a key that is in the file" $
      fmap (`blockFrom` hex "0004") (tableOf 2 fiveRecords) `shouldBe` Right 2
    it "gives the first block for a key below the first key of the file" $
      fmap (`blockFrom` hex "0000") (tableOf 2 fiveRecords) `shouldBe` Right 0
    it "gives the last block for a key above the last key of the file" $
      fmap (`blockFrom` hex "ffff") (tableOf 2 fiveRecords) `shouldBe` Right 3

  describe "blocksAt" $ do
    it "gives so many blocks as one place, and the number of the block after them" $
      -- Two blocks of 4,000 and 200 bytes
      fmap (\keys -> blocksAt keys 0 2) (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 0 4200, 2))
    it "gives fewer blocks at the end of the file" $
      fmap (\keys -> blocksAt keys 3 16) (tableOf 2 fiveRecords) `shouldBe` Right (Just (Span 9200 10, 4))
    it "gives half of the blocks when a large record makes them larger than so many of 4,096 bytes" $
      -- The four blocks have 29,010 bytes, more than 4 × 4,096, and the
      -- first two of them 7,000
      fmap (\keys -> blocksAt keys 0 4) (tableOf 2 [("0001", 4000), ("0002", 3000), ("0003", 22000), ("0004", 10)])
        `shouldBe` Right (Just (Span 0 7000, 2))
    it "gives several blocks larger than 4,096 bytes when they fit in the bytes of those asked for" $ do
      -- Five records of 5,000 bytes, each a block alone: all of them fit
      -- in 16 × 4,096 bytes, and two of the first four in 4 × 4,096
      let blocks many = fmap (\keys -> blocksAt keys 0 many) (tableOf 2 [(key, 5000) | key <- ["0001", "0002", "0003", "0004", "0005"]])
      blocks 16 `shouldBe` Right (Just (Span 0 25000, 5))
      blocks 4 `shouldBe` Right (Just (Span 0 10000, 2))
    it "gives one block whole, whatever its size" $
      fmap (\keys -> blocksAt keys 2 16) (tableOf 2 [("0001", 4000), ("0002", 3000), ("0003", 90000), ("0004", 10)])
        `shouldBe` Right (Just (Span 7000 90000, 3))
    it "gives nothing past the last block" $
      fmap (\keys -> blocksAt keys 4 1) (tableOf 2 fiveRecords) `shouldBe` Right Nothing

  describe "fixedKeys" $ do
    it "starts a block every 341 records of 12 bytes, which are 4,092 bytes" $
      -- Records 0, 341 = 0x155 and 682 = 0x2aa, at offsets 0, 4,092 =
      -- 0xffc and 8,184 = 0x1ff8
      fmap storedKeys (fixedKeys 8 12 (foldMap numbered [0 .. 699]))
        `shouldBe` Right (foldMap hex ["0000000000000000000000000000", "0000000000000155000000000ffc", "00000000000002aa000000001ff8"])
    it "moves the start of a block back to the first record of a key that is on both sides of it" $
      -- Records 340, 341 and 342 have the key 340 = 0x154, so the second
      -- block starts at record 340, at offset 4,080 = 0xff0, and the
      -- third 341 records after it, at record 681 = 0x2a9 and 8,172 =
      -- 0x1fec
      fmap storedKeys (fixedKeys 8 12 (foldMap numbered ([0 .. 340] <> [340, 340] <> [343 .. 699])))
        `shouldBe` Right (foldMap hex ["0000000000000000000000000000", "0000000000000154000000000ff0", "00000000000002a9000000001fec"])
    it "keeps in one block the records of one key that have more than 4,096 bytes" $
      -- 400 records of key 7 are 4,800 bytes: the record of key 8 starts
      -- a block at 4,800 = 0x12c0
      fmap storedKeys (fixedKeys 8 12 (foldMap numbered (replicate 400 7 <> [8])))
        `shouldBe` Right (foldMap hex ["0000000000000007000000000000", "00000000000000080000000012c0"])
    it "leaves out the bytes after the last whole record" $
      fmap keysEnd (fixedKeys 8 12 (numbered 1 <> numbered 2 <> "seven b")) `shouldBe` Right 24
    it "refuses a key that is longer than the record" $
      fixedKeys 13 12 (numbered 1) `shouldSatisfy` isLeft
    prop "gives the table that the records give one by one" $
      forAll (listOf1 (frequency [(9, chooseInt (1, 3)), (1, pure 0)])) $ \steps ->
        -- Keys that rise, and stay the same once in ten
        let keys = scanl1 (+) steps
         in fixedKeys 8 12 (foldMap numbered keys) === tableOfKeys 8 [(BS.take 8 (numbered k), 12) | k <- keys]

  describe "concatKeys" $ do
    it "moves the blocks of the second part after the bytes of the first" $ do
      -- The first part has 9,210 bytes: the block of the second part is
      -- at 9,210 = 0x23fa, and the file has 9,210 + 100 bytes
      let parts = sequence [tableOf 2 fiveRecords, tableOf 2 [("0009", 100)]]
          whole = concatKeys 2 =<< parts
      fmap storedKeys whole
        `shouldBe` Right (foldMap hex ["0001000000000000", "0003000000000fa0", "0004000000001068", "00050000000023f0", "00090000000023fa"])
      fmap keysEnd whole `shouldBe` Right 9310
    it "counts the bytes of a part without a record" $
      fmap storedKeys (concatKeys 2 =<< sequence [tableOf 2 [("0001", 7)], tableOf 2 [], tableOf 2 [("0002", 5)]])
        `shouldBe` Right (foldMap hex ["0001000000000000", "0002000000000007"])
    it "refuses a part whose keys are not above those of the part before" $
      (concatKeys 2 =<< sequence [tableOf 2 [("0009", 100)], tableOf 2 fiveRecords]) `shouldSatisfy` isLeft
    it "refuses parts with keys of two sizes" $
      (concatKeys 2 =<< sequence [tableOf 2 [("0001", 7)], tableOf 1 [("02", 7)]]) `shouldSatisfy` isLeft

  describe "loadKeys" $ do
    it "gives the table back from its bytes and the size of the file" $
      (loadKeys 2 9210 . storedKeys =<< tableOf 2 fiveRecords) `shouldBe` tableOf 2 fiveRecords
    it "refuses bytes that do not end with an entry" $
      loadKeys 2 9210 (hex "000100000000000000") `shouldSatisfy` isLeft
    it "refuses a first block that is not at the start of the file" $
      loadKeys 2 9210 (hex "0001000000000001") `shouldSatisfy` isLeft
    it "refuses a block that starts at or after the end of the file" $
      loadKeys 2 4000 (foldMap hex ["0001000000000000", "0003000000000fa0"]) `shouldSatisfy` isLeft
    it "refuses keys that do not rise" $
      loadKeys 2 9210 (foldMap hex ["0003000000000000", "0003000000000fa0"]) `shouldSatisfy` isLeft
    it "refuses a table without a block for a file with bytes" $
      loadKeys 2 9210 "" `shouldSatisfy` isLeft

  describe "partKeys" $ do
    it "gives the table of a file that is one part, and the seam at its end" $
      -- The blocks of the five records start at 0, 4,000, 4,200 and
      -- 9,200, and the file has 9,210 bytes
      fmap (\(entries, seam) -> (entries, seamEnd seam)) (partKeys 2 sizeIn fileStart (foldMap sized fiveRecords))
        `shouldBe` Right (foldMap hex ["0001000000000000", "0003000000000fa0", "0004000000001068", "00050000000023f0"], 9210)
    it "gives the same entries when the file is cut into two parts after its second record" $
      (partKeys 2 sizeIn fileStart (foldMap sized (take 2 fiveRecords)) >>= \(first, seam) -> (first,) <$> partKeys 2 sizeIn seam (foldMap sized (drop 2 fiveRecords)))
        `shouldSatisfy` either (const False) (\(first, (rest, seam)) -> (first, rest, seamEnd seam) == (hex "0001000000000000", foldMap hex ["0003000000000fa0", "0004000000001068", "00050000000023f0"], 9210))
    it "starts no block at the first record of a part, when the record fits in the block that the part before left open" $
      -- 3,000 bytes of the first part, and 1,000 of the second
      (partKeys 2 sizeIn fileStart (sized ("0001", 3000)) >>= \(_, seam) -> fst <$> partKeys 2 sizeIn seam (sized ("0002", 1000)))
        `shouldBe` Right ""
    it "starts a block at the first record of a part, when the record does not fit in the block that is open" $
      -- 3,000 + 1,097 = 4,097. The second part starts at 3,000 = 0xbb8
      (partKeys 2 sizeIn fileStart (sized ("0001", 3000)) >>= \(_, seam) -> fst <$> partKeys 2 sizeIn seam (sized ("0002", 1097)))
        `shouldBe` Right (hex "0002000000000bb8")
    it "gives no entry for a part without a record, and the seam that it got" $
      (partKeys 2 sizeIn fileStart (sized ("0001", 3000)) >>= \(_, seam) -> (\(entries, end) -> (entries, seamEnd end)) <$> partKeys 2 sizeIn seam "")
        `shouldBe` Right ("", 3000)
    it "refuses a record that passes the end of the part" $
      partKeys 2 sizeIn fileStart (BS.take 2999 (sized ("0001", 3000))) `shouldSatisfy` isLeft
    it "refuses a record without a byte" $
      partKeys 2 (\_ _ -> 0) fileStart (sized ("0001", 3000)) `shouldSatisfy` isLeft
    prop "gives, for a file cut into parts at any records, the table that the records give one by one" $
      forAll (cutRecords =<< risingRecords) $ \parts ->
        let records = concat parts
            entries = foldl (\made part -> made >>= \(earlier, seam) -> (\(more, end) -> (earlier <> more, end)) <$> partKeys 4 sizeIn4 seam (foldMap sized4 part)) (Right ("", fileStart)) parts
         in fmap fst entries === fmap storedKeys (tableOfKeys 4 records)

  describe "sortedStream" $ do
    it "gives the records in their order, then the table of the file" $
      -- Two records of 2,000 bytes fit in a block, and the third starts
      -- one at 4,000 = 0xfa0
      fmap (\(bytes, keys) -> (bytes, storedKeys keys, keysEnd keys)) (collect (sortedStream 1 threeRecords))
        `shouldBe` Right (BS.concat threeRecords, foldMap hex ["01000000000000", "03000000000fa0"], 6000)
    it "ends with the reason when the records are not sorted" $
      collect (sortedStream 1 (reverse threeRecords)) `shouldSatisfy` isLeft
    it "refuses a record that is shorter than a key" $
      collect (sortedStream 4 ["abc"]) `shouldSatisfy` isLeft

  describe "writeStream" $ do
    modifyMaxSuccess (const 10) $
      prop "writes the bytes and gives the table that collect gives" $
        forAll recordSizes $ \records -> ioProperty . withFolder $ \folder -> do
          let stream = sortedStream 4 (map sized4 [(key, max 6 size) | (key, size) <- records])
          written <- writeStream (folder </> "run") 4 stream
          bytes <- BS.readFile (folder </> "run")
          pure (fmap (\keys -> (bytes, storedKeys keys)) written === fmap (fmap storedKeys) (collect stream))
    it "writes no record after one out of order, and gives the reason" $ withFolder $ \folder -> do
      written <- writeStream (folder </> "run") 1 (sortedStream 1 [hex "02aa", hex "01bb", hex "03cc"])
      written `shouldSatisfy` isLeft
      BS.readFile (folder </> "run") `shouldReturn` hex "02aa"

  describe "mergeFixed" $ do
    it "puts the records of both runs in the order of their bytes" $
      mergeFixed 2 "a1c3e5" "b2d4" `shouldBe` "a1b2c3d4e5"
    it "puts a record of the second run that is below every record of the first at the start" $
      mergeFixed 2 "b2c3" "a1" `shouldBe` "a1b2c3"
    it "puts a record of the second run that is above every record of the first at the end" $
      mergeFixed 2 "a1b2" "c3" `shouldBe` "a1b2c3"
    it "gives the first run as it is when the second has no record" $
      mergeFixed 2 "a1b2" "" `shouldBe` "a1b2"
    it "gives the second run as it is when the first has no record" $
      mergeFixed 2 "" "a1b2" `shouldBe` "a1b2"
    prop "gives every record of both runs, sorted" $
      forAll ((,) <$> sortedRun <*> sortedRun) $ \(first, second) ->
        let records run = [BS.take 3 (BS.drop at run) | at <- [0, 3 .. BS.length run - 3]]
         in records (mergeFixed 3 first second) === sort (records first <> records second)

  -- Records of 3 bytes with a key of 1 byte: a, b and d. An edit makes
  -- its key then "ee" from a record of its key, and its key then "nn"
  -- when the part has none.
  describe "editPart" $ do
    it "replaces the record of a key that the part holds with the record that the edit makes from it" $
      editPart 1 three (const 0) "a11b22d33" [noted "b"] `shouldBe` Right "a11beed33"
    it "puts the record of a key that the part does not hold where its key falls" $
      editPart 1 three (const 0) "a11b22d33" [noted "c"] `shouldBe` Right "a11b22cnnd33"
    it "puts the records of keys below and above every record of the part at its two ends" $
      editPart 1 three (const 0) "a11b22d33" [noted "0", noted "z"] `shouldBe` Right "0nna11b22d33znn"
    it "gives the part as it is with no edit" $
      editPart 1 three (const 0) "a11b22d33" [] `shouldBe` Right "a11b22d33"
    it "gives the same bytes when the walk starts later, at the block of the key" $
      editPart 1 three (const 6) "a11b22d33" [noted "d"] `shouldBe` Right "a11b22dee"
    it "refuses edits whose keys do not rise" $
      editPart 1 three (const 0) "a11b22d33" [noted "d", noted "b"] `shouldSatisfy` isLeft
    it "ends with a failure among the edits" $
      editPart 1 three (const 0) "a11b22d33" [noted "b", Left "a defect"] `shouldBe` Left "a defect"
    it "ends with the failure of the record that an edit makes" $
      editPart 1 three (const 0) "a11b22d33" [Right Edit {key = "b", make = \_ -> Left "a defect"}] `shouldBe` Left "a defect"
    it "refuses a record of the part that is not whole where the walk reaches it" $
      editPart 1 three (const 0) "a11b2" [noted "z"] `shouldSatisfy` isLeft

  -- Records of 2 bytes with a key of 1 byte
  describe "cutFixed" $ do
    it "cuts the records before the first record whose key is not below each key" $
      cutFixed 1 2 ["b", "c"] "a1b2b3d4" `shouldBe` ["a1", "b2b3", "d4"]
    it "gives the records whole with no key" $
      cutFixed 1 2 [] "a1b2" `shouldBe` ["a1b2"]
    it "gives an empty piece before a key below every record, and after a key above every record" $
      (cutFixed 1 2 ["0"] "a1b2", cutFixed 1 2 ["z"] "a1b2") `shouldBe` (["", "a1b2"], ["a1b2", ""])

  describe "cutKeyed" $ do
    it "cuts the values before the first value whose key is not below each key" $
      cutKeyed id ["b", "d"] ["a", "b", "c", "d", "e"] `shouldBe` [["a"], ["b", "c"], ["d", "e"]]
    it "gives the values whole with no key" $
      cutKeyed id [] ["a", "b"] `shouldBe` [["a", "b"]]
    it "gives an empty list after a key above every value" $
      cutKeyed id ["z"] ["a", "b"] `shouldBe` [["a", "b"], []]

  describe "bytesBelow" $ do
    it "gives the bytes of the records whose keys are below the key" $
      -- Records of 3 bytes with a key of 1 byte: a, b and d are records 0,
      -- 3 and 6, and c would be at 6
      bytesBelow 1 (\_ _ -> 3) "c" "a11b22d33" `shouldBe` Right 6
    it "gives the start of the record of the key, when there is one" $
      bytesBelow 1 (\_ _ -> 3) "b" "a11b22d33" `shouldBe` Right 3
    it "gives 0 for a key below every record" $
      bytesBelow 1 (\_ _ -> 3) "a" "b22d33" `shouldBe` Right 0
    it "gives all the bytes for a key above every record" $
      bytesBelow 1 (\_ _ -> 3) "z" "a11b22d33" `shouldBe` Right 9
    it "refuses a record that passes the end of the bytes" $
      bytesBelow 1 (\_ _ -> 3) "z" "a11b2" `shouldSatisfy` isLeft

  describe "recordsBelow" $ do
    it "gives the count of the records whose keys are below the key" $
      -- Records of 3 bytes: a, b and d are records 0, 1 and 2, and c would
      -- be record 2
      recordsBelow 3 "c" "a11b22d33" `shouldBe` 2
    it "gives the rank of the first record of the key, when several records have it" $
      recordsBelow 3 "b" "a11b22b44b55d33" `shouldBe` 1
    it "gives 0 for a key below every record" $
      recordsBelow 3 "a" "b22d33" `shouldBe` 0
    it "gives the count of all the records for a key above every record" $
      recordsBelow 3 "z" "a11b22d33" `shouldBe` 3
    it "gives 0 when there is no record" $
      recordsBelow 3 "a" "" `shouldBe` 0
    it "does not take the bytes after the last whole record for a record" $
      recordsBelow 3 "z" "a11b2" `shouldBe` 1
    prop "gives the count of the records whose keys are below the key, in any sorted records" $
      forAll ((,) <$> listOf1 (chooseInt (0, 9)) <*> chooseInt (0, 10)) $ \(keys, key) ->
        let records = BS.pack [fromIntegral k | k <- sort keys, _ <- [1 .. 3 :: Int]]
         in recordsBelow 3 (BS.pack (replicate 3 (fromIntegral key))) records === length (filter (< key) keys)

  describe "cutsOf" $ do
    it "cuts a file at the first block that is so many bytes after the cut before" $
      -- The blocks start at 0, 4,000, 4,200 and 9,200: 4,000 is less than
      -- 4,100 after 0, 4,200 is not, and 9,200 is 5,000 after 4,200
      fmap (`cutsOf` 4100) (tableOf 2 fiveRecords) `shouldBe` Right [(4200, hex "0004"), (9200, hex "0005")]
    it "cuts a file at each block for a size of 1 byte" $
      fmap (`cutsOf` 1) (tableOf 2 fiveRecords) `shouldBe` Right [(4000, hex "0003"), (4200, hex "0004"), (9200, hex "0005")]
    it "does not cut a file that is smaller than the size" $
      fmap (`cutsOf` 10000) (tableOf 2 fiveRecords) `shouldBe` Right []

  describe "the blocks of a generated file" $ do
    prop "hold every record of a key in the block that blockOf gives for the key" $
      forAll recordSizes $ \records ->
        let placed = zip3 (map fst records) (scanl (+) 0 (map snd records)) (map snd records)
         in case tableOfKeys 4 records of
              Left problem -> counterexample problem False
              Right keys ->
                conjoin
                  [ counterexample (show (key, offset, size, block)) $
                      maybe False (\b -> b.offset <= offset && offset + size <= b.offset + b.size) block
                  | (key, offset, size) <- placed,
                    let block = blockOf keys key
                  ]
    prop "have 4,096 bytes at most, unless all their records have one key" $
      forAll recordSizes $ \records ->
        let placed = zip (map fst records) (scanl (+) 0 (map snd records))
         in case tableOfKeys 4 records of
              Left problem -> counterexample problem False
              Right keys ->
                conjoin
                  [ counterexample (show block) (block.size <= 4096 || length (nub held) == 1)
                  | Just block <- nub (map (blockOf keys . fst) records),
                    let held = [key | (key, offset) <- placed, offset >= block.offset, offset < block.offset + block.size]
                  ]

-- | Five records with keys of 2 bytes, as their key in hex and their size.
fiveRecords :: [(Text, Int)]
fiveRecords = [("0001", 3000), ("0002", 1000), ("0003", 200), ("0004", 5000), ("0005", 10)]

-- | Three records of 2,000 bytes: the byte 01, 02 or 03, which is the key,
-- then zeros.
threeRecords :: [ByteString]
threeRecords = [BS.cons k (BS.replicate 1999 0) | k <- [1, 2, 3]]

-- | The table of records that are given by the hex of their key and their
-- size, added one by one.
tableOf :: Int -> [(Text, Int)] -> Either String FirstKeys
tableOf keySize records = tableOfKeys keySize [(hex key, size) | (key, size) <- records]

-- | The table of records that are given by their key and their size,
-- added one by one.
tableOfKeys :: Int -> [(ByteString, Int)] -> Either String FirstKeys
tableOfKeys keySize = firstKeys . foldl (\filling (key, size) -> addRecord key size filling) (noRecords keySize)

-- | A size of keys, sorted keys of this size, and keys of 0 to 20 bytes
-- to look for, those of the file among them. A third of the long keys
-- share their first 8 bytes.
keysAndSought :: Gen (Int, [ByteString], [ByteString])
keysAndSought = do
  keySize <- elements [1, 7, 8, 9, 16]
  keys <- nub . sort . map (BS.take keySize) <$> listOf long
  others <- listOf1 (BS.take <$> chooseInt (0, 20) <*> long)
  pure (keySize, keys, keys <> map (<> "\0") keys <> map (BS.dropEnd 1) keys <> others)
  where
    long = (<>) <$> oneof [pure (BS.replicate 8 1), few 8, few 8] <*> few 12
    few size = BS.pack <$> vectorOf size (elements [0, 1, 128, 255])

-- | A record of 12 bytes: a number in 8 bytes, most significant first,
-- which is its key, then 4 bytes ee.
numbered :: Int -> ByteString
numbered k = BL.toStrict (toLazyByteString (word32BE 0 <> word32BE (fromIntegral k))) <> BS.replicate 4 0xee

-- | Records of a file, as a key of 4 bytes and a size: keys that rise,
-- and stay the same once in ten, and sizes from a few bytes to more than
-- a block.
recordSizes :: Gen [(ByteString, Int)]
recordSizes = do
  steps <- listOf1 (frequency [(9, chooseInt (1, 1000)), (1, pure 0)])
  sizes <- mapM (const (frequency [(20, chooseInt (5, 400)), (1, chooseInt (4000, 9000))])) steps
  pure (zip (map (BS.drop 4 . BS.take 8 . numbered) (scanl1 (+) steps)) sizes)

-- | A record of a size with a key of 2 bytes, as its hex: the key, the
-- size of the record in 2 bytes, most significant first, then zeros.
sized :: (Text, Int) -> ByteString
sized (key, size) = hex key <> BL.toStrict (toLazyByteString (word16BE (fromIntegral size))) <> BS.replicate (size - 4) 0

-- | The size of the record of 'sized' at an offset of a part.
sizeIn :: ByteString -> Int -> Int
sizeIn part at = 256 * fromIntegral (BS.index part (at + 2)) + fromIntegral (BS.index part (at + 3))

-- | The same record with a key of 4 bytes.
sized4 :: (ByteString, Int) -> ByteString
sized4 (key, size) = key <> BL.toStrict (toLazyByteString (word16BE (fromIntegral size))) <> BS.replicate (size - 6) 0

-- | The size of the record of 'sized4' at an offset of a part.
sizeIn4 :: ByteString -> Int -> Int
sizeIn4 part at = 256 * fromIntegral (BS.index part (at + 4)) + fromIntegral (BS.index part (at + 5))

-- | Records of a file whose keys all differ, as 'partKeys' wants them,
-- of 6 bytes at least.
risingRecords :: Gen [(ByteString, Int)]
risingRecords = do
  records <- recordSizes
  pure [(key, max 6 size) | ((key, size), earlier) <- zip records (Nothing : map (Just . fst) records), Just key /= earlier]

-- | The size of each record of 3 bytes, at any offset.
three :: ByteString -> Int -> Int
three _ _ = 3

-- | The edit of a key of 1 byte for 'editPart': the key, then "ee" when
-- the part has a record of the key, and "nn" when it has none.
noted :: ByteString -> Either String Edit
noted key = Right Edit {key, make = Right . maybe (key <> "nn") (const (key <> "ee"))}

-- | A run of records of 3 bytes, sorted by their bytes, some of them
-- equal.
sortedRun :: Gen ByteString
sortedRun = do
  count <- chooseInt (0, 40)
  BS.concat . sort <$> mapM (const (BS.pack <$> mapM (const (fromIntegral <$> chooseInt (0, 3))) [1 .. 3 :: Int])) [1 .. count]

-- | A list cut into parts, some of them empty.
cutRecords :: [a] -> Gen [[a]]
cutRecords [] = pure []
cutRecords records = do
  size <- chooseInt (0, min 30 (length records))
  (take size records :) <$> cutRecords (drop size records)
