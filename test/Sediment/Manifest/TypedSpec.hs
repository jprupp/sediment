{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The manifest as a value: written and read back, the text of the
-- design, and each refusal.
module Sediment.Manifest.TypedSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Sediment.Checksum (Checksum (..), checksumHex)
import Sediment.Hex (hex)
import Sediment.Manifest (FileName, LinesFailure (..), fileName, fileNameText, versionOf)
import Sediment.Manifest.Typed
import Sediment.Seeded (Seed, seedFromBytes)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "formatVersion" $
    prop "is the version on the first line of every manifest written" $ \(Valid manifest) ->
      (versionOf formatName <$> encodeManifest manifest) === Right (Just formatVersion)
  describe "decodeManifest" $ do
    it "reads the example of the design" $
      decodeManifest designText `shouldBe` Right designManifest
    it "reads the lines of the single labels after the others" $ do
      let body = init (drop 1 (BC.lines designText))
      decodeManifest (BC.unlines (["sediment-manifest 4"] <> drop 4 body <> take 4 body <> ["end"]))
        `shouldBe` Right designManifest
    it "reads a manifest with no step, no arrays and no tags" $
      decodeManifest (BC.unlines ["sediment-manifest 4", "generation 0", "seed " <> seedText, "keep 100", "end"])
        `shouldBe` Right (Manifest {generation = 0, seed = theSeed, keep = 100, step = Nothing, arrays = [], slots = [], indexes = [], runs = [], tags = []})
    it "refuses a manifest with no end" $ do
      decodeManifest (BS.take (BS.length designText - 4) designText) `shouldBe` Left (Malformed "the manifest is cut short")
      decodeManifest (BS.dropEnd 1 designText) `shouldBe` Left (Malformed "the manifest is cut short")
    it "refuses another version, with its version" $ do
      decodeManifest (replaceFirst "sediment-manifest 4" "sediment-manifest 1" designText)
        `shouldBe` Left (OtherVersion 1)
      decodeManifest (replaceFirst "sediment-manifest 4" "sediment-manifest 2" designText)
        `shouldBe` Left (OtherVersion 2)
    it "refuses the version after, with its version" $
      decodeManifest (replaceFirst "sediment-manifest 4" "sediment-manifest 5" designText)
        `shouldBe` Left (OtherVersion 5)
    it "reads a manifest of version 3, whose runs are plain" $ do
      let plain = designManifest {runs = [run {form = Plain} | run <- designManifest.runs]}
      (decodeManifest . replaceFirst "sediment-manifest 4" "sediment-manifest 3" <$> encodeManifest plain)
        `shouldBe` Right (Right plain)
    it "refuses a compressed run in a manifest of version 3" $
      decodeManifest (replaceFirst "sediment-manifest 4" "sediment-manifest 3" designText) `shouldSatisfy` isLeft
    it "refuses a last word of a run line that is not zstd" $
      decodeManifest (replaceFirst "1616161616161616 zstd" "1616161616161616 lz4" designText) `shouldSatisfy` isLeft
    it "refuses a version 2 manifest, whose lines hold no checksums" $
      decodeManifest (BC.unlines (["sediment-manifest 2"] <> filter (not . BC.isPrefixOf "end") (drop 1 (BC.lines designText)) <> ["end"]))
        `shouldBe` Left (OtherVersion 2)
    it "refuses an index or run line with no checksums, or with one" $
      mapM_
        (\(old, new) -> decodeManifest (replaceFirst old new designText) `shouldSatisfy` isLeft)
        [ (" 1111111111111111 1212121212121212", ""),
          (" 1212121212121212", ""),
          (" 1515151515151515 1616161616161616", ""),
          (" 1616161616161616", "")
        ]
    it "refuses a checksum that is not 16 digits of lower-case hex" $
      mapM_
        (\(old, new) -> decodeManifest (replaceFirst old new designText) `shouldSatisfy` isLeft)
        [ ("1111111111111111", "111111111111111"),
          ("1111111111111111", "11111111111111111"),
          ("1212121212121212", "121212121212121G"),
          ("1212121212121212", "121212121212121g"),
          ("1a1a1a1a1a1a1a1a", "1A1A1A1A1A1A1A1A"),
          ("1616161616161616", "+616161616161616")
        ]
    it "reads the checksums of the example into the entries" $
      fmap (map (.checksum) . (.indexes)) (decodeManifest designText) `shouldBe` Right [Checksum 0x1111111111111111, Checksum 0x1313131313131313]
    it "refuses another format" $
      decodeManifest (replaceFirst "sediment-manifest 4" "indexer 4" designText) `shouldSatisfy` isLeft
    it "refuses a label that the format does not have" $
      decodeManifest (replaceFirst "keep 100" "keep 100\nmystery 1" designText) `shouldBe` Left (Malformed "the manifest has a line that this version does not know: mystery")
    it "refuses a line that may be there once, twice" $ do
      decodeManifest (replaceFirst "keep 100" "keep 100\nkeep 100" designText) `shouldBe` Left (Malformed "the manifest has two lines keep")
      decodeManifest (replaceFirst "keep 100" "keep 100\ngeneration 1" designText) `shouldBe` Left (Malformed "the manifest has two lines generation")
    it "refuses a missing generation, seed or keep" $ do
      decodeManifest (replaceFirst "generation 412\n" "" designText) `shouldBe` Left (Malformed "the manifest has no line generation")
      decodeManifest (replaceFirst "keep 100\n" "" designText) `shouldBe` Left (Malformed "the manifest has no line keep")
    it "refuses a name that is there twice" $ do
      decodeManifest (replaceFirst "tag left-for-good 4123" "tag left-for-good 4123\ntag left-for-good 5" designText)
        `shouldBe` Left (Malformed "the manifest has two tag lines left-for-good")
      decodeManifest (replaceFirst "array ids ids.arr 32 1488907589" "array ids ids.arr 32 1488907589\narray ids other.arr 32 1" designText)
        `shouldBe` Left (Malformed "the manifest has two array lines ids")
      decodeManifest (replaceFirst "index txids recent txids.412.idx" "index txids base txids.412.idx" designText)
        `shouldBe` Left (Malformed "the manifest has two index lines txids base")
      decodeManifest (replaceFirst "run addresses recent" "run addresses base" designText)
        `shouldBe` Left (Malformed "the manifest has two run lines addresses base")
    it "takes the same name in two kinds" $
      decodeManifest (replaceFirst "array ids ids.arr" "array txids ids.arr" designText) `shouldSatisfy` either (const False) (const True)
    it "refuses a bad number" $
      mapM_
        (\bad -> decodeManifest (replaceFirst "keep 100" ("keep " <> bad) designText) `shouldBe` Left (Malformed ("the manifest has a wrong keep line: keep " <> BC.unpack bad)))
        ["x", "-1", "+1", "01", "1.5", "99999999999999999999999"]
    it "refuses a number in the wrong place of a line" $ do
      decodeManifest (replaceFirst "array blocks blocks.arr 200 978085" "array blocks blocks.arr 200 x" designText)
        `shouldBe` Left (Malformed "the manifest has a wrong array line: array blocks blocks.arr 200 x")
      decodeManifest (replaceFirst "stamp 4 4038492113 bound" "stamp 4 4038492113 limit" designText)
        `shouldBe` Left (Malformed "the manifest has a wrong slots line: slots spenders spenders.slt 8 stamp 4 4038492113 limit 1488907589")
    it "refuses a step whose hash is not lower-case hex" $ do
      decodeManifest (replaceFirst "00000000e5f6" "0000000000E5" designText) `shouldSatisfy` isLeft
      decodeManifest (replaceFirst "00000000e5f6" "00000000e5f" designText) `shouldSatisfy` isLeft
    it "refuses a seed that is not 32 digits of lower-case hex" $
      decodeManifest (replaceFirst seedText "6f1c" designText) `shouldSatisfy` isLeft
    it "refuses a tier that is neither base nor recent, and a flag that is not seeded" $ do
      decodeManifest (replaceFirst "txids base" "txids old" designText) `shouldSatisfy` isLeft
      decodeManifest (replaceFirst "1212121212121212 seeded" "1212121212121212 salted" designText) `shouldSatisfy` isLeft
    it "refuses a file name that is not one" $
      decodeManifest (replaceFirst "blocks.arr" "../blocks.arr" designText) `shouldSatisfy` isLeft
    it "refuses a stamp wider than 8 bytes or than its record" $ do
      decodeManifest (replaceFirst "stamp 4" "stamp 9" designText) `shouldSatisfy` isLeft
      decodeManifest (replaceFirst "spenders.slt 8 stamp 4" "spenders.slt 3 stamp 4" designText) `shouldSatisfy` isLeft
    it "refuses bucket bits above 32" $
      decodeManifest (replaceFirst "txids.397.dir 23" "txids.397.dir 33" designText) `shouldSatisfy` isLeft
    it "refuses two tiers of an index that differ in layout" $
      decodeManifest (replaceFirst "1414141414141414 seeded" "1414141414141414" designText)
        `shouldBe` Left (Malformed "the two tiers of the index txids differ in payload or seeded")
  describe "encodeManifest" $ do
    it "writes the example of the design" $
      encodeManifest designManifest `shouldBe` Right designText
    it "refuses a name with a space, an empty name, and a name with a slash" $
      mapM_
        (\bad -> encodeManifest designManifest {arrays = [ArrayEntry {name = bad, file = named "a.arr", recordSize = 1, count = 0}]} `shouldSatisfy` isLeft)
        ["a b", "", "a/b", "a.b"]
    it "refuses a tag key or value with a space, a control byte, a byte above 0x7e, or nothing" $
      mapM_
        (\bad -> encodeManifest designManifest {tags = [bad]} `shouldSatisfy` isLeft)
        [("a b", "v"), ("k", "a b"), ("k", ""), ("", "v"), ("k", "a\nb"), ("k", "\x7f"), ("k", "\xc3\xa9")]
    it "takes every byte from 0x21 to 0x7e in a tag" $
      decodeManifest <$> encodeManifest designManifest {tags = [(BS.pack [0x21 .. 0x7e], BS.pack [0x7e, 0x7d .. 0x21])]}
        `shouldBe` Right (Right designManifest {tags = [(BS.pack [0x21 .. 0x7e], BS.pack [0x7e, 0x7d .. 0x21])]})
    it "refuses a negative keep and an empty hash" $ do
      encodeManifest designManifest {keep = -1} `shouldSatisfy` isLeft
      encodeManifest designManifest {step = Just (1, BS.empty)} `shouldSatisfy` isLeft
    it "refuses a name twice" $
      encodeManifest designManifest {tags = [("k", "1"), ("k", "2")]} `shouldSatisfy` isLeft
    it "leaves out the step line for a folder with no step" $
      fmap (BC.isInfixOf "step") (encodeManifest designManifest {step = Nothing}) `shouldBe` Right False
  describe "the round trip" $ do
    modifyMaxSuccess (const 10) $
      prop "reads back what it wrote" $ \(Valid manifest) ->
        (encodeManifest manifest >>= either (Left . show) Right . decodeManifest) `shouldBe` Right manifest
    it "writes the checksums as hex" $
      fmap (BC.isInfixOf (checksumHex (Checksum 0x1a1a1a1a1a1a1a1a))) (encodeManifest designManifest) `shouldBe` Right True
    it "reads back the example" $
      (encodeManifest designManifest >>= either (Left . show) Right . decodeManifest) `shouldBe` Right designManifest
  describe "namedFiles" $
    it "lists the files of the arrays, slots, indexes and runs in the order of the lines" $
      map fileNameText (namedFiles designManifest)
        `shouldBe` [ "blocks.arr",
                     "txs.arr",
                     "ids.arr",
                     "spenders.slt",
                     "txids.397.idx",
                     "txids.397.dir",
                     "txids.412.idx",
                     "txids.412.dir",
                     "addresses.397.run",
                     "addresses.397.keys",
                     "addresses.412.run",
                     "addresses.412.keys",
                     "coins.397.run",
                     "coins.397.keys"
                   ]

replaceFirst :: ByteString -> ByteString -> ByteString -> ByteString
replaceFirst old new bytes = case BS.breakSubstring old bytes of
  (ahead, rest) | not (BS.null rest) -> ahead <> new <> BS.drop (BS.length old) rest
  _ -> error ("the test text has no " <> show old)

-- | A file name that a test knows is good.
named :: String -> FileName
named = fromMaybe (error "a file name of a test") . fileName

-- | The seed of the examples.
theSeed :: Seed
theSeed = fromMaybe (error "16 bytes") (seedFromBytes (hex "6f1c0a5b3c2d4e8f9a0b1c2d3e4f5a6b"))

-- | Its hex.
seedText :: ByteString
seedText = "6f1c0a5b3c2d4e8f9a0b1c2d3e4f5a6b"

-- | The hash of the step of the designManifest.
stepHash :: ByteString
stepHash = hex "000000000000000000000000000000000000000000000000000000000000e5f6" -- keeps 32 bytes

-- | The example of section 5 of the design, with its elisions filled in.
designManifest :: Manifest
designManifest =
  Manifest
    { generation = 412,
      seed = theSeed,
      keep = 100,
      step = Just (978084, stepHash),
      arrays =
        [ ArrayEntry {name = "blocks", file = named "blocks.arr", recordSize = 200, count = 978085},
          ArrayEntry {name = "txs", file = named "txs.arr", recordSize = 12, count = 1488907589},
          ArrayEntry {name = "ids", file = named "ids.arr", recordSize = 32, count = 1488907589}
        ],
      slots = [SlotsEntry {name = "spenders", file = named "spenders.slt", recordSize = 8, stampSize = 4, count = 4038492113, bound = 1488907589}],
      indexes =
        [ IndexEntry {name = "txids", tier = Base, file = named "txids.397.idx", directory = named "txids.397.dir", bucketBits = 23, fingerprint = 2, payload = 4, count = 1468167077, checksum = Checksum 0x1111111111111111, directoryChecksum = Checksum 0x1212121212121212, seeded = True},
          IndexEntry {name = "txids", tier = Recent, file = named "txids.412.idx", directory = named "txids.412.dir", bucketBits = 17, fingerprint = 2, payload = 4, count = 20740512, checksum = Checksum 0x1313131313131313, directoryChecksum = Checksum 0x1414141414141414, seeded = True}
        ],
      runs =
        [ RunEntry
            { name = "addresses",
              tier = Base,
              file = named "addresses.397.run",
              keys = named "addresses.397.keys",
              keySize = 16,
              count = 104000000000,
              checksum = Checksum 0x1515151515151515,
              keysChecksum = Checksum 0x1616161616161616,
              form = Zstd
            },
          RunEntry
            { name = "addresses",
              tier = Recent,
              file = named "addresses.412.run",
              keys = named "addresses.412.keys",
              keySize = 16,
              count = 80112997,
              checksum = Checksum 0x1717171717171717,
              keysChecksum = Checksum 0x1818181818181818,
              form = Zstd
            },
          RunEntry
            { name = "coins",
              tier = Base,
              file = named "coins.397.run",
              keys = named "coins.397.keys",
              keySize = 20,
              count = 5000000000,
              checksum = Checksum 0x1919191919191919,
              keysChecksum = Checksum 0x1a1a1a1a1a1a1a1a,
              form = Plain
            }
        ],
      tags = [("store-version", "35"), ("left-for-good", "4123")]
    }

-- | The text of the example.
designText :: ByteString
designText =
  BC.unlines
    [ "sediment-manifest 4",
      "generation 412",
      "seed " <> seedText,
      "keep 100",
      "step 978084 " <> BC.pack (concatMap (\_ -> "00") [1 .. 30 :: Int]) <> "e5f6",
      "array blocks blocks.arr 200 978085",
      "array txs txs.arr 12 1488907589",
      "array ids ids.arr 32 1488907589",
      "slots spenders spenders.slt 8 stamp 4 4038492113 bound 1488907589",
      "index txids base txids.397.idx txids.397.dir 23 2 4 1468167077 1111111111111111 1212121212121212 seeded",
      "index txids recent txids.412.idx txids.412.dir 17 2 4 20740512 1313131313131313 1414141414141414 seeded",
      "run addresses base addresses.397.run addresses.397.keys 16 104000000000 1515151515151515 1616161616161616 zstd",
      "run addresses recent addresses.412.run addresses.412.keys 16 80112997 1717171717171717 1818181818181818 zstd",
      "run coins base coins.397.run coins.397.keys 20 5000000000 1919191919191919 1a1a1a1a1a1a1a1a",
      "tag store-version 35",
      "tag left-for-good 4123",
      "end"
    ]

-- | A manifest that 'encodeManifest' takes.
newtype Valid = Valid Manifest
  deriving (Show)

instance Arbitrary Valid where
  arbitrary = do
    generation <- arbitrary
    seedBytes <- vectorOf 16 arbitrary
    keep <- chooseInt (0, 1000)
    step <- oneof [pure Nothing, Just <$> ((,) <$> arbitrary <*> (BS.pack <$> (chooseInt (1, 40) >>= (`vectorOf` arbitrary))))]
    arrays <- distinctNames >>= mapM (\name -> ArrayEntry name <$> aFile <*> chooseInt (1, 500) <*> arbitrary)
    slots <- distinctNames >>= mapM (\name -> do size <- chooseInt (1, 40); SlotsEntry name <$> aFile <*> pure size <*> chooseInt (1, min 8 size) <*> arbitrary <*> arbitrary)
    indexes <-
      distinctNames
        >>= fmap concat
          . mapM
            ( \name -> do
                layout <- (,,) <$> chooseInt (0, 4) <*> chooseInt (0, 8) <*> arbitrary
                tiers <- sublistOf [Base, Recent]
                mapM
                  ( \tier -> do
                      bits <- chooseInt (0, 32)
                      let (fp, payload, seeded) = layout
                      IndexEntry name tier <$> aFile <*> aFile <*> pure bits <*> pure fp <*> pure payload <*> arbitrary <*> aChecksum <*> aChecksum <*> pure seeded
                  )
                  tiers
            )
    runs <-
      distinctNames
        >>= fmap concat
          . mapM
            ( \name -> do
                tiers <- sublistOf [Base, Recent]
                mapM
                  ( \tier ->
                      RunEntry name tier
                        <$> aFile
                        <*> aFile
                        <*> chooseInt (1, 64)
                        <*> arbitrary
                        <*> aChecksum
                        <*> aChecksum
                        <*> chooseEnum (minBound, maxBound)
                  )
                  tiers
            )
    tagKeys <- distinctWords
    tags <- mapM (\key -> (,) key <$> aWord) tagKeys
    pure (Valid (Manifest {generation, seed = fromMaybe (error "16 bytes") (seedFromBytes (BS.pack seedBytes)), keep, step, arrays, slots, indexes, runs, tags}))
    where
      distinctNames = do
        count <- chooseInt (0, 4)
        pure [BC.pack ("n" <> show i) | i <- [1 .. count]]
      distinctWords = do
        count <- chooseInt (0, 4)
        mapM (\i -> (\w -> w <> BC.pack (show (i :: Int))) <$> aWord) [1 .. count]
      aWord = BS.pack <$> (chooseInt (1, 12) >>= (`vectorOf` chooseEnum (0x21, 0x7e)))
      aChecksum = Checksum <$> arbitrary
      aFile = do
        name <- listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> "._-"))
        pure (named ("f" <> name))
