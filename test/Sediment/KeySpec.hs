{-# LANGUAGE OverloadedStrings #-}

-- | A key against the keys inside a string of records: the order is that
-- of the strings, wherever the key starts and whatever the sizes.
module Sediment.KeySpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (sort)
import Sediment.Hex (hex)
import Sediment.Key (compareAt, firstRecordWhere, soughtKey)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, chooseInt, elements, forAll, oneof, vectorOf, (===))

spec :: Spec
spec = do
  describe "compareAt" compares
  describe "firstRecordWhere" $
    prop "gives the first record of the range for which the test holds, as a look at each does" $
      forAll searches $ \(size, recordSize, keys, sought, from, to) ->
        let records = BS.concat [key <> BS.replicate (recordSize - size) 7 | key <- keys]
            search holds = firstRecordWhere holds size records (* recordSize) (soughtKey sought) from to
            scan holds = case [rank | (rank, key) <- zip [0 ..] keys, rank >= from, rank < to, holds (compare key sought)] of
              rank : _ -> rank
              [] -> to
         in map search [(== GT), (/= LT)] === map scan [(== GT), (/= LT)]

compares :: Spec
compares = do
  it "takes the first byte as the most significant" $
    compareAt 8 (hex "0100000000000002") 0 (soughtKey (hex "0200000000000001")) `shouldBe` LT
  it "takes a byte from 80 as above the bytes below it" $
    compareAt 8 (hex "8000000000000000") 0 (soughtKey (hex "7fffffffffffffff")) `shouldBe` GT
  it "compares the bytes after the first 8 when those are equal" $
    compareAt 9 (hex "ff000102030405060709") 1 (soughtKey (hex "000102030405060708")) `shouldBe` GT
  it "reads only the key of the record" $
    compareAt 8 (hex "0001020304050607ff") 0 (soughtKey (hex "0001020304050607")) `shouldBe` EQ
  prop "orders as the two strings, for all sizes and offsets" $
    forAll cases $ \(size, records, at, key) ->
      compareAt size records at (soughtKey key) === compare (BS.take size (BS.drop at records)) key

-- | The size of a key and of a record, the sorted keys of some records,
-- keys that share their first 8 bytes and equal ones among them, a key to
-- look for, and a range of ranks.
searches :: Gen (Int, Int, [ByteString], ByteString, Int, Int)
searches = do
  size <- elements [1, 7, 8, 9, 16]
  recordSize <- (size +) <$> chooseInt (0, 3)
  keys <- sort . map (BS.take size) <$> (chooseInt (0, 60) >>= (`vectorOf` long))
  sought <- oneof ((BS.take 9 <$> long) : (BS.take <$> chooseInt (0, 20) <*> long) : [elements keys | not (null keys)])
  to <- chooseInt (0, length keys)
  from <- chooseInt (0, to)
  pure (size, recordSize, keys, sought, from, to)
  where
    long = (<>) <$> oneof [pure (BS.replicate 8 1), few 8, few 8] <*> few 12
    few count = BS.pack <$> vectorOf count (elements [0, 1, 128, 255])

-- | The size of a key, records, an offset, and a key: often the key at
-- the offset itself, or one that differs from it in one byte.
cases :: Gen (Int, ByteString, Int, ByteString)
cases = do
  size <- chooseInt (0, 24)
  records <- chooseInt (0, 60) >>= bytesOf
  at <- chooseInt (0, 60)
  let there = BS.take size (BS.drop at records)
  key <-
    oneof
      [ pure there,
        do
          place <- chooseInt (0, max 0 (BS.length there - 1))
          byte <- elements [0x00, 0x01, 0x7f, 0x80, 0xff]
          pure (BS.take place there <> BS.singleton byte <> BS.drop (place + 1) there),
        chooseInt (0, 24) >>= bytesOf
      ]
  pure (size, records, at, key)
  where
    bytesOf count = BS.pack <$> vectorOf count (elements [0x00, 0x01, 0x7f, 0x80, 0xff])
