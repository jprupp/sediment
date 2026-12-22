{-# LANGUAGE OverloadedStrings #-}

-- | A recent sorted file written again by a fold, part by part, on a file
-- before it of records of 1,000 bytes whose key is their first byte: a
-- block of 4,096 bytes holds 4 of them.
module Sediment.FoldSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Sediment.Fold (writeRecent)
import Sediment.Hex (hex)
import Sediment.Run (FirstKeys, collect, cutFixed, fixedKeys, mergeFixed, sortedStream, storedKeys)
import Test.Hspec

spec :: Spec
spec = describe "writeRecent" $ do
  -- The file before holds a, c, e and g in its block at 0, and i and k
  -- in its block at 4,000: by parts of 1 byte, one part for each block.
  -- The fold puts in b, h and j.
  it "writes each part of the file before with the new records of its keys" $ do
    (_, written) <- rewritten 1 (Just "acegik") "bhj"
    written `shouldBe` records "abceghijk"
  it "gives the tables of the parts one after the other, with a block at the start of each part" $ do
    -- The part of a to h has 6,000 bytes, in blocks at 0 and 4,000 =
    -- 0xfa0, and the part of i to k starts at 6,000 = 0x1770
    (table, _) <- rewritten 1 (Just "acegik") "bhj"
    fmap storedKeys table `shouldBe` Right (foldMap hex ["61000000000000", "67000000000fa0", "69000000001770"])
  it "makes one part of the file before when it is smaller than a part" $ do
    -- One part of 9,000 bytes, in blocks at 0, 4,000 and 8,000 = 0x1f40
    (table, _) <- rewritten 10000 (Just "acegik") "bhj"
    fmap storedKeys table `shouldBe` Right (foldMap hex ["61000000000000", "67000000000fa0", "6b000000001f40"])
  it "writes the new records alone when there is no file before" $ do
    (_, written) <- rewritten 1 Nothing "bhj"
    written `shouldBe` records "bhj"
  it "refuses a file before that ends before its table says" $ do
    table <- either fail (pure . snd) (collect (sortedStream 1 (map record "acegik")))
    written <- newIORef []
    result <- writeRecent (\bytes -> modifyIORef' written (bytes :)) 1 1 (Just (table, \_ -> pure "")) (merging "bhj")
    result `shouldSatisfy` isLeft
  it "refuses a fold that gives fewer or more parts than the file before has" $ do
    table <- either fail (pure . snd) (collect (sortedStream 1 (map record "acegik")))
    let run rewrite = writeRecent (\_ -> pure ()) 1 1 (Just (table, \n -> pure (BS.replicate n 0))) rewrite
    run (take 1 . merging "bhj") >>= (`shouldSatisfy` isLeft)
    run (\bounds -> merging "bhj" bounds <> merging "bhj" bounds) >>= (`shouldSatisfy` isLeft)

-- | A record of 1,000 bytes with a key.
record :: Char -> ByteString
record key = BC.cons key (BS.replicate 999 0)

-- | The records of keys, one after the other.
records :: String -> ByteString
records = foldMap record

-- | What each part becomes in a fold that puts new records of 1,000
-- bytes into it, as the fold puts its transaction ids into the recent
-- file of ids.
merging :: String -> [ByteString] -> [ByteString -> Either String (ByteString, FirstKeys)]
merging keys bounds =
  [ \part -> let merged = mergeFixed 1000 part new in (,) merged <$> fixedKeys 1 1000 merged
  | new <- cutFixed 1 1000 bounds (records keys)
  ]

-- | The table that 'writeRecent' gives and the bytes that it writes, by
-- parts of so many bytes, from a file before of the records of keys, if
-- there is one, and the new records of other keys.
rewritten :: Int -> Maybe String -> String -> IO (Either String FirstKeys, ByteString)
rewritten partBytes oldKeys new = do
  old <- traverse (\keys -> either fail pure (collect (sortedStream 1 (map record keys)))) oldKeys
  left <- newIORef (maybe "" fst old)
  written <- newIORef []
  let readBytes size = atomicModifyIORef' left (\bytes -> (BS.drop size bytes, BS.take size bytes))
  table <- writeRecent (\bytes -> modifyIORef' written (bytes :)) 1 partBytes (fmap (\(_, keys) -> (keys, readBytes)) old) (merging new)
  (,) table . BS.concat . reverse <$> readIORef written
