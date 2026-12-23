{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Slots filled in place, their stamps and bounds, the undo list of a
-- fold and its take-back after a crash, the ends of arrays, and arrays
-- kept open.
module Sediment.SlotsSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Word (Word64)
import Sediment.Array
import Sediment.File (Expected (AtLeast), File, bytesFile, openPart)
import Sediment.Folder (withFolder)
import Sediment.Hex (hex)
import Sediment.Slots
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))
import System.Posix.IO (closeFd)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck (Gen, arbitrary, choose, chooseInt, counterexample, forAll, frequency, ioProperty, vectorOf, (===))

spec :: Spec
spec = do
  stampsSpec
  readSpec
  undoSpec
  crashSpec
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
    it "refuses bytes after the header that are not whole slots" $ do
      decodeUndoList "undo 1\n" 2 (encodeUndoList "undo 1\n" "hd" [1, 258] <> "xyz") `shouldSatisfy` isLeft
      decodeUndoList "undo 1\n" 2 (BS.dropEnd 1 (encodeUndoList "undo 1\n" "hd" [1, 258])) `shouldSatisfy` isLeft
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

-- | A slot of 8 bytes with a stamp of 4, as the spenders of the store.
spenders :: SlotShape
spenders = either error id (slotShape 8 4)

-- | A slot of 3 bytes with a stamp of 2, for a second table.
smalls :: SlotShape
smalls = either error id (slotShape 3 2)

-- | A filled record of a shape: its stamp, then the number of its slot.
filledRecord :: SlotShape -> Word64 -> Word64 -> ByteString
filledRecord shape slot stamp =
  either error id (encodeStamp shape stamp) <> BS.replicate (shape.recordSize - shape.stampSize) (fromIntegral slot)

stampsSpec :: Spec
stampsSpec = describe "stamps and bounds" $ do
  it "reads a stamp most significant first" $ do
    stampOf spenders (hex "000003e8aabbccdd") `shouldBe` 1000
    encodeStamp spenders 1000 `shouldBe` Right (hex "000003e8")
  it "has an empty stamp of all ff, which no fill can have" $ do
    emptyStamp spenders `shouldBe` 0xffffffff
    emptyStamp (either error id (slotShape 8 8)) `shouldBe` maxBound
    stampOf spenders (emptyRecord spenders) `shouldBe` emptyStamp spenders
    encodeStamp spenders 0xfffffffe `shouldBe` Right (hex "fffffffe")
    encodeStamp spenders 0xffffffff `shouldSatisfy` isLeft
    encodeStamp spenders 0x100000000 `shouldSatisfy` isLeft
  it "refuses a stamp of no bytes, of more than 8, or larger than its record" $ do
    slotShape 8 0 `shouldSatisfy` isLeft
    slotShape 16 9 `shouldSatisfy` isLeft
    slotShape 3 4 `shouldSatisfy` isLeft
  it "shows a slot stamped one below the bound" $
    visibleSlot spenders 1000 (filledRecord spenders 1 999) `shouldBe` Just (filledRecord spenders 1 999)
  it "hides a slot stamped at the bound" $
    visibleSlot spenders 1000 (filledRecord spenders 1 1000) `shouldBe` Nothing
  it "hides an empty slot, also when the bound is past the empty stamp" $ do
    visibleSlot spenders 1000 (emptyRecord spenders) `shouldBe` Nothing
    visibleSlot smalls 0x10000 (emptyRecord smalls) `shouldBe` Nothing
    visibleSlot smalls 0x10000 (filledRecord smalls 1 0xfffe) `shouldBe` Just (filledRecord smalls 1 0xfffe)
  it "hides every torn fill of a stamp at the bound: each mix of ff and its bytes" $
    forM_ [0 .. 255 :: Int] $ \mask -> do
      let record = filledRecord spenders 7 1000
          torn = tear mask record
      unless (stampOf spenders torn >= 1000) . expectationFailure $ "torn stamp below the fill: " <> show torn
      visibleSlot spenders 1000 torn `shouldBe` Nothing

-- | A record of which some bytes were never written over all ff: byte
-- @i@ is ff when bit @i@ of the mask is set (the 8 low bits, then again).
tear :: Int -> ByteString -> ByteString
tear mask record = BS.pack [if testBit mask (i `mod` 8) then 0xff else byte | (i, byte) <- zip [0 ..] (BS.unpack record)]

-- | The slots of a file from the first, as a view of a bound and a count
-- sees them, through @pread@.
readView :: FilePath -> SlotShape -> Word64 -> Word64 -> IO [Maybe ByteString]
readView path shape bound count =
  openPart (path, AtLeast 0) >>= \case
    Left (_, why) -> fail why
    Right (fd, file) -> readSlots (file :: File IO) shape bound 0 (fromIntegral count) <* closeFd fd

readSpec :: Spec
readSpec = describe "growing, filling and reading" $ do
  it "reads a run of slots in one read, fewer at the end of the file" $ do
    let bytes = BS.concat [emptyRecord spenders, filledRecord spenders 1 5, filledRecord spenders 2 9, "abc"]
    readSlots (bytesFile bytes) spenders 9 0 10 `shouldReturn` [Nothing, Just (filledRecord spenders 1 5), Nothing]
    readSlots (bytesFile bytes) spenders 10 2 1 `shouldReturn` [Just (filledRecord spenders 2 9)]
  it "grows a file with empty slots, fills them, and shows the fills once the bound passes them" $
    withFolder $ \folder -> do
      let path = folder </> "spenders.slt"
      growSlots path spenders 0 5 `shouldReturn` Right ()
      BS.readFile path `shouldReturn` BS.replicate 40 0xff
      readView path spenders 10 5 `shouldReturn` replicate 5 Nothing
      let fills = [(3, filledRecord spenders 3 11), (1, filledRecord spenders 1 10)]
      fillForFold (folder </> "undo") 1 [TableFills "spenders" path spenders 10 12 fills] `shouldReturn` Right ()
      readView path spenders 10 5 `shouldReturn` replicate 5 Nothing
      readView path spenders 11 5 `shouldReturn` [Nothing, Just (filledRecord spenders 1 10), Nothing, Nothing, Nothing]
      readView path spenders 12 5 `shouldReturn` [Nothing, Just (filledRecord spenders 1 10), Nothing, Just (filledRecord spenders 3 11), Nothing]
      growSlots path spenders 5 2 `shouldReturn` Right ()
      readView path spenders 12 7 `shouldReturn` [Nothing, Just (filledRecord spenders 1 10), Nothing, Just (filledRecord spenders 3 11), Nothing, Nothing, Nothing]
  it "grows over the slots that a fold which did not commit left past the count" $
    withFolder $ \folder -> do
      let path = folder </> "spenders.slt"
      BS.writeFile path (filledRecord spenders 0 1 <> filledRecord spenders 1 2 <> filledRecord spenders 2 3)
      growSlots path spenders 1 1 `shouldReturn` Right ()
      BS.readFile path `shouldReturn` (filledRecord spenders 0 1 <> emptyRecord spenders <> filledRecord spenders 2 3)
  it "refuses to grow a file that holds fewer records than its count" $
    withFolder $ \folder -> do
      let path = folder </> "spenders.slt"
      BS.writeFile path (emptyRecord spenders)
      growSlots path spenders 2 1 >>= (`shouldSatisfy` isLeft)
      BS.readFile path `shouldReturn` emptyRecord spenders
  it "refuses fills of another size, the empty stamp, a stamp out of the two bounds, a bound that falls, or a slot twice" $ do
    let steps fills = fillSteps "undo" 1 [TableFills "spenders" "spenders.slt" spenders 10 12 fills]
    fmap length (steps [(1, filledRecord spenders 1 10)]) `shouldBe` Right 3
    steps [(1, "short")] `shouldSatisfy` isLeft
    steps [(1, emptyRecord spenders)] `shouldSatisfy` isLeft
    steps [(1, filledRecord spenders 1 9)] `shouldSatisfy` isLeft
    fmap length (steps [(1, filledRecord spenders 1 11)]) `shouldBe` Right 3
    steps [(1, filledRecord spenders 1 12)] `shouldSatisfy` isLeft
    fillSteps "undo" 1 [TableFills "spenders" "spenders.slt" spenders 10 9 []] `shouldSatisfy` isLeft
    steps [(1, filledRecord spenders 1 10), (1, filledRecord spenders 1 11)] `shouldSatisfy` isLeft

undoSpec :: Spec
undoSpec = describe "the undo list of a fold" $ do
  let undo = UndoList 413 [("spenders", [1, 258, 0x0102030405060708]), ("smalls", [])]
  it "writes its line, its generation and each table, most significant first" $
    encodeUndo (UndoList 2 [("ab", [1])])
      `shouldBe` "sediment-undo 1\n" <> hex "0000000000000002" <> hex "00000001" <> hex "0002" <> "ab" <> hex "0000000000000001" <> hex "0000000000000001"
  it "reads back what it wrote" $
    decodeUndo (encodeUndo undo) `shouldBe` Right undo
  it "refuses another first line, a list cut short, and bytes left over" $ do
    decodeUndo "sediment-undo 2\n" `shouldSatisfy` isLeft
    decodeUndo (BS.dropEnd 1 (encodeUndo undo)) `shouldSatisfy` isLeft
    decodeUndo (encodeUndo undo <> "x") `shouldSatisfy` isLeft
  it "is none when its file is not there" $
    withFolder $
      \folder -> readUndo (folder </> "undo") `shouldReturn` Right Nothing

-- | A table of a crash test: its file, the bytes that its manifest
-- commits, and its fold.
data Table = Table
  { table :: TableFills,
    -- | the count of slots of the manifest before the fold
    count :: Word64,
    -- | the slots that the fold adds
    grown :: Word64,
    -- | the file as the manifest before the fold has it
    committed :: ByteString
  }

-- | Writes the committed file of each table, with no undo list, then runs
-- the first steps of its fold, as many as the cut says: the growths,
-- then the steps of 'fillSteps', each fill one step of its own. A cut
-- before a fill, with a mask that is not 0, writes a torn copy of that
-- fill.
crashFold :: FilePath -> [Table] -> Int -> Int -> IO ()
crashFold folder tables cut mask = do
  forM_ tables $ \t -> BS.writeFile t.table.path t.committed
  there <- doesFileExist (folder </> "undo")
  when there (removeFile (folder </> "undo"))
  steps <- case fillSteps (folder </> "undo") 2 [t.table | t <- tables] of
    Left why -> fail why
    Right steps -> pure steps
  let grows = [growSlots t.table.path t.table.shape t.count t.grown >>= either fail pure | t <- tables]
      single = concatMap split steps
      split = \case
        Fill path shape fills -> [(Just (path, shape, fill), runFillStep (Fill path shape [fill])) | fill <- fills]
        other -> [(Nothing, runFillStep other)]
      actions = map (Nothing,) grows <> single
  sequence_ (map snd (take cut actions))
  case drop cut actions of
    (Just (path, shape, (slot, record)), _) : _ | mask /= 0 -> writeInPlace path shape.recordSize [(slot, tear mask record)]
    _ -> pure ()

-- | The count of the cut points of 'crashFold': before each of its steps,
-- and after the last.
cutPoints :: [Table] -> Int
cutPoints tables = length tables + 3 + fillCount tables

-- | The count of fills of the tables.
fillCount :: [Table] -> Int
fillCount tables = length (concat [t.table.fills | t <- tables])

-- | Takes back each table after a crash, and checks that each holds the
-- bytes of its manifest again and reads as it did, before and after.
checkTakeBack :: FilePath -> [Table] -> IO ()
checkTakeBack folder tables = do
  undo <- readUndo (folder </> "undo") >>= either fail pure
  forM_ tables $ \t -> do
    let view = readView t.table.path t.table.shape t.table.bound t.count
    seen <- view
    seen `shouldBe` readCommitted t
    let named = maybe [] (\u -> concat [slots | (name, slots) <- u.filled, name == t.table.name]) undo
    takeBack t.table.path t.table.shape t.count t.table.bound named `shouldReturn'` ()
    BS.readFile t.table.path `shouldReturn` t.committed
    view `shouldReturn` seen
  where
    shouldReturn' action () = action >>= either expectationFailure (const (pure ()))

-- | The slots of a table as a view of its manifest before the fold reads them.
readCommitted :: Table -> [Maybe ByteString]
readCommitted t = [visibleSlot t.table.shape t.table.bound record | record <- chunks t.committed]
  where
    size = t.table.shape.recordSize
    chunks bytes = if BS.null bytes then [] else BS.take size bytes : chunks (BS.drop size bytes)

-- | Two tables: spenders, 6 slots of which 2 are filled below the bound
-- 100, grown by 4 and filled at 4 places, 2 of them grown; and smalls, 3
-- slots, grown by 2, with one fill.
exampleTables :: FilePath -> [Table]
exampleTables folder =
  [ Table
      { table = TableFills "spenders" (folder </> "spenders.slt") spenders 100 107 [(1, filled spenders 1 100), (4, filled spenders 4 101), (7, filled spenders 7 105), (9, filled spenders 9 106)],
        count = 6,
        grown = 4,
        committed = BS.concat [filled spenders 0 50, empty spenders, filled spenders 2 99, empty spenders, empty spenders, empty spenders]
      },
    Table
      { table = TableFills "smalls" (folder </> "smalls.slt") smalls 7 9 [(0, filled smalls 0 8)],
        count = 3,
        grown = 2,
        committed = BS.concat [empty smalls, filled smalls 1 6, empty smalls]
      }
  ]
  where
    filled = filledRecord
    empty = emptyRecord

crashSpec :: Spec
crashSpec = describe "a fold stopped by a crash" $ do
  it "is taken back after each of its steps: growths, undo list, each fill, the sync" $
    withFolder $ \folder -> do
      let tables = exampleTables folder
      forM_ [0 .. cutPoints tables - 1] $ \cut -> do
        crashFold folder tables cut 0
        checkTakeBack folder tables
  it "is taken back after a torn fill, at each cut inside the fills" $
    withFolder $ \folder -> do
      let tables = exampleTables folder
      forM_ [length tables + 1 .. length tables + fillCount tables] $ \cut -> forM_ [0x01, 0x0f, 0x5a, 0xfe] $ \mask -> do
        crashFold folder tables cut mask
        checkTakeBack folder tables
  it "is taken back when the undo list is there but no fill is" $
    withFolder $ \folder -> do
      let tables = exampleTables folder
      crashFold folder tables (length tables + 1) 0
      doesFileExist (folder </> "undo") `shouldReturn` True
      checkTakeBack folder tables
  it "keeps its fills once its manifest commits a bound above them" $
    withFolder $ \folder -> do
      let tables = exampleTables folder
      crashFold folder tables (cutPoints tables - 1) 0
      Right (Just undo) <- readUndo (folder </> "undo")
      undo.generation `shouldBe` 2
      forM_ tables $ \t -> do
        let count = t.count + t.grown
            named = concat [slots | (name, slots) <- undo.filled, name == t.table.name]
        file <- BS.readFile t.table.path
        takeBack t.table.path t.table.shape count 1000 named `shouldReturn` Right 0
        BS.readFile t.table.path `shouldReturn` file
        readView t.table.path t.table.shape 1000 count `shouldReturn` [visibleSlot t.table.shape 1000 r | r <- chunksOf t.table.shape.recordSize file]
        length (filter (/= Nothing) [visibleSlot t.table.shape 1000 r | r <- chunksOf t.table.shape.recordSize file])
          `shouldBe` length (filter (/= Nothing) (readCommitted t)) + length t.table.fills
  it "refuses a file shorter than its count" $
    withFolder $ \folder -> do
      let path = folder </> "spenders.slt"
      BS.writeFile path (emptyRecord spenders)
      takeBack path spenders 2 10 [] >>= (`shouldSatisfy` isLeft)
  modifyMaxSuccess (const 10) $
    prop "takes back any fill set from any cut, torn or whole" $
      forAll genTable $ \(random, cutSeed, mask) -> ioProperty . withFolder $ \folder -> do
        let tables = [randomTable (folder </> "spenders.slt") random]
            cut = cutSeed `mod` cutPoints tables
        crashFold folder tables cut mask
        checkTakeBack folder tables
        pure (counterexample (show (cut, mask)) (() === ()))
  where
    chunksOf size bytes = if BS.null bytes then [] else BS.take size bytes : chunksOf size (BS.drop size bytes)

-- | A table of spenders at random, as its count, its growth, its
-- committed bytes and its fills: up to 20 slots, some filled below the
-- bound 100; grown by up to 10; fills of about half the empty slots, at
-- stamps from the bound up. With a cut and a mask to tear the next fill.
genTable :: Gen ((Int, Int, ByteString, [(Word64, ByteString)]), Int, Int)
genTable = do
  count <- chooseInt (0, 20)
  grown <- chooseInt (0, 10)
  marks <- vectorOf count (frequency [(1, Just <$> choose (0, 99)), (2, pure Nothing)])
  -- The new slots are counted as 'Int': as 'Word64', the last one of none
  -- (count and grown both 0) is 2^64 - 1, and the list has no end
  let free = map fromIntegral ([i | (i, Nothing) <- zip [0 ..] marks] <> [count .. count + grown - 1])
  picks <- forM free $ \slot -> frequency [(1, (\stamp -> Just (slot, filledRecord spenders slot stamp)) <$> choose (100, 149)), (1, pure Nothing)]
  cut <- arbitrary
  mask <- frequency [(1, pure 0), (2, chooseInt (1, 255))]
  let committed = BS.concat [maybe (emptyRecord spenders) (filledRecord spenders (fromIntegral i)) mark | (i, mark) <- zip [0 :: Int ..] marks]
  pure ((count, grown, committed, [fill | Just fill <- picks]), abs cut, mask)

-- | The table of 'genTable' in a file.
randomTable :: FilePath -> (Int, Int, ByteString, [(Word64, ByteString)]) -> Table
randomTable path (count, grown, committed, fills) =
  Table
    { table = TableFills "spenders" path spenders 100 maxBound fills,
      count = fromIntegral count,
      grown = fromIntegral grown,
      committed
    }
