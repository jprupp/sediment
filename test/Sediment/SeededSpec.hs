{-# LANGUAGE OverloadedStrings #-}

-- | The seeded hash: the outputs that its paper publishes, and the seed
-- as hex.
module Sediment.SeededSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Text (Text)
import Sediment.Hex (hex)
import Sediment.Seeded
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)

-- | The key of the paper: the bytes 00 to 0f.
paperSeed :: Seed
paperSeed = maybe (error "the seed of the paper is 16 bytes") id (seedFromBytes (BS.pack [0 .. 15]))

-- | The outputs of SipHash-2-4 for the key of the paper and the messages
-- of 0, 1, 2 ... 63 bytes (00, 00 01, 00 01 02 ...), as the paper lists
-- them: 8 bytes each, least significant first. 'keyed' gives them most
-- significant first, so the tests reverse them.
published :: [Text]
published =
  [ "310e0edd47db6f72",
    "fd67dc93c539f874",
    "5a4fa9d909806c0d",
    "2d7efbd796666785",
    "b7877127e09427cf",
    "8da699cd64557618",
    "cee3fe586e46c9cb",
    "37d1018bf50002ab",
    "6224939a79f5f593",
    "b0e4a90bdf82009e",
    "f3b9dd94c5bb5d7a",
    "a7ad6b22462fb3f4",
    "fbe50e86bc8f1e75",
    "903d84c02756ea14",
    "eef27a8e90ca23f7",
    "e545be4961ca29a1",
    "db9bc2577fcc2a3f",
    "9447be2cf5e99a69",
    "9cd38d96f0b3c14b",
    "bd6179a71dc96dbb",
    "98eea21af25cd6be",
    "c7673b2eb0cbf2d0",
    "883ea3e395675393",
    "c8ce5ccd8c030ca8",
    "94af49f6c650adb8",
    "eab8858ade92e1bc",
    "f315bb5bb835d817",
    "adcf6b0763612e2f",
    "a5c91da7acaa4dde",
    "716595876650a2a6",
    "28ef495c53a387ad",
    "42c341d8fa92d832",
    "ce7cf2722f512771",
    "e37859f94623f3a7",
    "381205bb1ab0e012",
    "ae97a10fd434e015",
    "b4a31508beff4d31",
    "81396229f0907902",
    "4d0cf49ee5d4dcca",
    "5c73336a76d8bf9a",
    "d0a704536ba93e0e",
    "925958fcd6420cad",
    "a915c29bc8067318",
    "952b79f3bc0aa6d4",
    "f21df2e41d4535f9",
    "87577519048f53a9",
    "10a56cf5dfcd9adb",
    "eb75095ccd986cd0",
    "51a9cb9ecba312e6",
    "96afadfc2ce666c7",
    "72fe52975a4364ee",
    "5a1645b276d592a1",
    "b274cb8ebf87870a",
    "6f9bb4203de7b381",
    "eaecb2a30b22a87f",
    "9924a43cc1315724",
    "bd838d3aafbf8db7",
    "0b1a2a3265d51aea",
    "135079a3231ce660",
    "932b2846e4d70666",
    "e1915f5cb1eca46c",
    "f325965ca16d629f",
    "575ff28e60381be5",
    "724506eb4c328a95"
  ]

-- | The message of so many bytes: 00, 00 01, 00 01 02 ...
message :: Int -> ByteString
message n = BS.pack (map fromIntegral [0 .. n - 1])

spec :: Spec
spec = do
  describe "keyed" $ do
    it "gives the 64 outputs that the paper publishes, most significant byte first" $
      [BS.reverse (keyed paperSeed (message n)) | n <- [0 .. length published - 1]]
        `shouldBe` map hex published
    it "gives the published outputs for the lengths at the edges of a word" $
      [(n, keyed paperSeed (message n)) | n <- [0, 1, 7, 8, 15, 63]]
        `shouldBe` [ (0, hex "726fdb47dd0e0e31"),
                     (1, hex "74f839c593dc67fd"),
                     (7, hex "ab0200f58b01d137"),
                     (8, hex "93f5f5799a932462"),
                     (15, hex "a129ca6149be45e5"),
                     (63, hex "958a324ceb064572")
                   ]
    it "gives another output under another seed" $ do
      Right other <- pure (seedFromHex "ffeeddccbbaa99887766554433221100")
      keyed other "txid" `shouldNotBe` keyed paperSeed "txid"
    prop "gives 8 bytes for a key of any length" $ \bytes ->
      BS.length (keyed paperSeed (BS.pack bytes)) `shouldBe` 8
  describe "the seed" $ do
    it "is written as 32 digits of hex in lower case" $
      seedHex paperSeed `shouldBe` "000102030405060708090a0b0c0d0e0f"
    modifyMaxSuccess (const 10) $
      prop "reads back from its hex" $ \bytes -> do
        let key = BS.pack (take 16 (bytes <> replicate 16 0))
        Just seed <- pure (seedFromBytes key)
        fmap seedBytes (seedFromHex (seedHex seed)) `shouldBe` Right key
    it "refuses hex of the wrong length or with other digits" $
      map seedFromHex ["", "00", "000102030405060708090a0b0c0d0e0", "000102030405060708090A0B0C0D0E0F", "000102030405060708090a0b0c0d0e0g"]
        `shouldSatisfy` all isLeft
    it "is 16 bytes and nothing else" $
      map (fmap seedBytes . seedFromBytes) [BS.replicate 15 0, BS.replicate 16 1, BS.replicate 17 0] `shouldBe` [Nothing, Just (BS.replicate 16 1), Nothing]
    it "is made at random, 16 bytes at a time" $ do
      first <- newSeed
      second <- newSeed
      (BS.length (seedBytes first), first == second) `shouldBe` (16, False)
    it "does not show its bytes" $
      show paperSeed `shouldBe` "Seed _"
