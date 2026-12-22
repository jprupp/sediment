{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The reads and the writes of the steps of the first build: files
-- that are whole or not there, and flat files that are read and written
-- at a place.
module Sediment.DriveSpec (spec) where

import Control.Exception (bracket, try)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (castPtr, plusPtr, ptrToWordPtr)
import Sediment.Drive
import Sediment.Folder (withFolder)
import Sediment.OpenedFiles (filesOpenIn)
import System.Directory (createDirectory, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString, ioeGetFileName, isDoesNotExistError)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (choose, forAll, listOf)

spec :: Spec
spec = do
  describe "writeDurablyWith" $ do
    it "leaves the file with the bytes that the action wrote, and no other file" $
      withFolder $ \out -> do
        writeDurablyWith (out </> "table") (\file -> BS.hPut file "one" >> BS.hPut file "two")
        BS.readFile (out </> "table") `shouldReturn` "onetwo"
        listDirectory out `shouldReturn` ["table"]
    it "leaves the file that was there, and no other file, when the action fails" $
      withFolder $ \out -> do
        BS.writeFile (out </> "table") "before"
        failed <- try (writeDurablyWith (out </> "table") (\file -> BS.hPut file "half" >> ioError (userError "stop"))) :: IO (Either IOError ())
        failed `shouldBe` Left (userError "stop")
        BS.readFile (out </> "table") `shouldReturn` "before"
        listDirectory out `shouldReturn` ["table"]

    it "gives what the action gives" $
      withFolder $ \out ->
        writeDurablyWith (out </> "table") (\file -> BS.hPut file "one" >> pure (3 :: Int)) `shouldReturn` 3

  -- 40 files of a folder and the folder: three groups of syncs, of 16,
  -- 16 and 9; file 35 is in the third
  describe "syncTogether" $ do
    it "throws the error of a file of the list that is not there" $
      withFolder $ \out -> do
        failed <- try (syncFilesBut 35 (out </> "store"))
        either (\e -> (isDoesNotExistError e, ioeGetFileName e)) (const (False, Nothing)) failed
          `shouldBe` (True, Just (out </> "store" </> "file-35"))
    it "leaves no descriptor of the folder or of its files open when a file of the list is not there" $
      withFolder $ \out -> do
        _ <- try @IOError (syncFilesBut 35 (out </> "store"))
        filesOpenIn out `shouldReturn` []

  describe "readDecoded" $ do
    it "gives what the decoder gives for the bytes of the file" $
      withFolder $ \out -> do
        BS.writeFile (out </> "marker") "abc"
        readDecoded (Right . BS.length) (out </> "marker") `shouldReturn` Just 3
    it "throws, naming the file, for a file that the decoder refuses" $
      withFolder $ \out -> do
        BS.writeFile (out </> "marker") "abc"
        failed <- try @IOError (readDecoded (const (Left "not a marker") :: BS.ByteString -> Either String Int) (out </> "marker"))
        failed `shouldSatisfy` either (\e -> "marker does not decode: not a marker" `isInfixOf` show e) (const False)
    it "throws a read error that is not a missing file" $
      withFolder $ \out -> do
        createDirectory (out </> "marker")
        failed <- try @IOError (readDecoded (Right . BS.length) (out </> "marker"))
        failed `shouldSatisfy` either (not . isDoesNotExistError) (const False)
    it "gives nothing for a file that is not there" $
      withFolder $ \out ->
        readDecoded (Right . BS.length) (out </> "marker") `shouldReturn` Nothing

  describe "removeIfThere" $ do
    it "removes a file" $
      withFolder $ \out -> do
        BS.writeFile (out </> "marker") "x"
        removeIfThere (out </> "marker")
        doesFileExist (out </> "marker") `shouldReturn` False
    it "does nothing for a file that is not there" $
      withFolder $ \out ->
        removeIfThere (out </> "marker") `shouldReturn` ()

  describe "createFlat" $ do
    it "creates a file of the size that is asked, which reads as zeros" $
      withFolder $ \out -> do
        createFlat (out </> "flat") 5
        BS.readFile (out </> "flat") `shouldReturn` BS.replicate 5 0
    it "removes the file that it made when it cannot give the room" $
      withFolder $ \out -> do
        failed <- try @IOError (createFlat (out </> "flat") (2 ^ (62 :: Int)))
        failed `shouldSatisfy` isLeft
        doesFileExist (out </> "flat") `shouldReturn` False
    it "does not write over a file that is there" $
      withFolder $ \out -> do
        BS.writeFile (out </> "flat") "there"
        failed <- try (createFlat (out </> "flat") 5) :: IO (Either IOError ())
        failed `shouldSatisfy` isLeft
        BS.readFile (out </> "flat") `shouldReturn` "there"

  describe "writeAt" $
    it "writes bytes at their place of a flat file, and leaves the other bytes" $
      withFolder $ \out -> do
        BS.writeFile (out </> "flat") "0123456789"
        bracket (openFd (out </> "flat") WriteOnly defaultFileFlags) closeFd $ \descriptor ->
          unsafeUseAsCStringLen "abc" (\(bytes, size) -> writeAt (out </> "flat") descriptor 4 (castPtr bytes) size)
        BS.readFile (out </> "flat") `shouldReturn` "0123abc789"

  describe "pageRanges" $ do
    it "puts places less than a page of 4 kB apart in one range" $
      -- the last place ends at 4000 + 4 = 4004
      pageRanges 4 [0, 100, 4000] `shouldBe` [(0, 4004)]
    it "starts a range at a place a whole page after the end of the range before" $
      -- 4100 - 4 = 4096 bytes lie between the first place and the second
      pageRanges 4 [0, 4100] `shouldBe` [(0, 4), (4100, 4)]
    it "starts a range at a place before the start of the range before" $
      pageRanges 4 [8192, 0] `shouldBe` [(8192, 4), (0, 4)]
    it "gives no range for no place" $
      pageRanges 4 [] `shouldBe` []
    prop "covers each place whole, whatever their order" $
      forAll ((,) <$> choose (1, 16) <*> listOf (choose (0, 20000))) $ \(size, places) ->
        let ranges = pageRanges size places
         in all (\at -> any (\(first, count) -> first <= at && at + size <= first + count) ranges) places

  describe "readAt" $ do
    it "reads the bytes at a place of a file" $
      withFolder $ \out -> do
        BS.writeFile (out </> "flat") "0123456789"
        readBytes (out </> "flat") 4 3 `shouldReturn` Right [0x34, 0x35, 0x36]
    it "says where a file of 10 bytes ends when 4 bytes are asked at byte 8" $
      withFolder $ \out -> do
        BS.writeFile (out </> "flat") "0123456789"
        read' <- readBytes (out </> "flat") 8 4
        read' `shouldBe` Left (out </> "flat" <> ": the file ends at byte 10, before the 4 bytes that were to be read at byte 8")
    it "says where a file of 10 bytes ends when 4 bytes are asked at byte 20, past its end" $
      withFolder $ \out -> do
        BS.writeFile (out </> "flat") "0123456789"
        read' <- readBytes (out </> "flat") 20 4
        read' `shouldBe` Left (out </> "flat" <> ": the file ends at byte 10, before the 4 bytes that were to be read at byte 20")

  describe "readFileStart" $ do
    it "reads the whole of a file of 10 bytes when 4,096 are asked" $
      withFolder $ \out -> do
        BS.writeFile (out </> "blocks") "0123456789"
        readStartOf (out </> "blocks") 4096 `shouldReturn` (10, "0123456789")
    it "reads the first 4 bytes of a file of 10 bytes when 4 are asked" $
      withFolder $ \out -> do
        BS.writeFile (out </> "blocks") "0123456789"
        readStartOf (out </> "blocks") 4 `shouldReturn` (4, "0123")
    it "reads a file of 5,000 bytes whole, more than one unit of 4,096" $
      withFolder $ \out -> do
        let bytes = BS.pack (take 5000 (cycle [0 .. 250]))
        BS.writeFile (out </> "blocks") bytes
        readStartOf (out </> "blocks") 5000 `shouldReturn` (5000, bytes)
    it "fails with the path of a file that is not there" $
      withFolder $ \out -> do
        failed <- try (readStartOf (out </> "blocks") 10)
        either (\e -> (isDoesNotExistError e, ioeGetFileName e)) (const (False, Nothing)) failed
          `shouldBe` (True, Just (out </> "blocks"))

  describe "mallocForReads" $
    it "gives memory at a multiple of 4,096 bytes" $
      bracket (mallocForReads 10) free (\memory -> pure (ptrToWordPtr memory `mod` 4096)) `shouldReturn` 0

  -- The file of these tests has 5,000 bytes, more than one unit of 4,096
  -- and not a multiple of it, and its byte N is N mod 251
  describe "readPart" $ do
    it "reads the first bytes of a file" $
      withPattern $
        \path -> partsOf path 8 [(0, 4)] `shouldReturn` Right [[0, 1, 2, 3]]
    it "reads the bytes at a place that is not a multiple of 4,096" $
      -- 4,100 = 16 × 251 + 84
      withPattern $
        \path -> partsOf path 8 [(4100, 4)] `shouldReturn` Right [[84, 85, 86, 87]]
    it "reads bytes on both sides of byte 4,096" $
      -- 4,094 = 16 × 251 + 78
      withPattern $
        \path -> partsOf path 8 [(4094, 4)] `shouldReturn` Right [[78, 79, 80, 81]]
    it "reads the last bytes of a file whose size is not a multiple of 4,096" $
      -- 4,996 = 19 × 251 + 227, and the file ends at 4,996 + 4 = 5,000
      withPattern $
        \path -> partsOf path 8 [(4996, 4)] `shouldReturn` Right [[227, 228, 229, 230]]
    it "reads the whole of a file of 5,000 bytes" $
      withPattern $ \path -> do
        parts <- partsOf path 5000 [(0, 5000)]
        -- byte 4,999 = 19 × 251 + 230
        fmap (map (\part -> (length part, take 2 part, drop 4998 part))) parts `shouldBe` Right [(5000, [0, 1], [229, 230])]
    it "reads parts one after the other with one reader" $
      withPattern $
        \path -> partsOf path 4 [(4996, 4), (0, 4), (4100, 4)] `shouldReturn` Right [[227, 228, 229, 230], [0, 1, 2, 3], [84, 85, 86, 87]]
    it "says where the file ends when a part runs past its end" $
      withPattern $ \path ->
        partsOf path 8 [(4996, 8)] `shouldReturn` Left (path <> ": the file ends at byte 5000, before the 8 bytes that were to be read at byte 4996")
    it "says where the file ends when a part is past its end" $
      withPattern $ \path ->
        partsOf path 8 [(6000, 4)] `shouldReturn` Left (path <> ": the file ends at byte 5000, before the 4 bytes that were to be read at byte 6000")
    it "refuses a part larger than its reader has room for" $
      withPattern $ \path ->
        partsOf path 4 [(0, 5)] `shouldReturn` Left (path <> ": a part of 5 bytes is more than the 4 that its reader has room for")
    it "reads the same bytes through the cache when the file system refuses to read past it" $
      -- Memory one byte past a multiple of 4,096: a drive refuses it past
      -- the cache (EINVAL), and the reader reads through the cache
      withPattern $ \path ->
        withPartReader path 8 $ \reader -> do
          let unaligned = reader {memory = reader.memory `plusPtr` 1}
          part <- readPart unaligned 4100 4
          peekArray 4 part `shouldReturn` [84, 85, 86, 87]
    it "fails with the path of a file that is not there" $
      withFolder $ \out -> do
        failed <- try (withPartReader (out </> "missing") 8 (const (pure ())))
        either (\e -> (isDoesNotExistError e, ioeGetFileName e)) (const (False, Nothing)) failed
          `shouldBe` (True, Just (out </> "missing"))

  describe "partReaderMemory" $ do
    it "has room for a part of 4,096 bytes at a place one byte before a multiple of 4,096" $
      -- 4,095 bytes before the part and 4,096 of the part: 8,191, rounded up to 8,192
      partReaderMemory 4096 `shouldBe` 8192
    it "has a unit of 4,096 bytes for a reader of no byte" $
      partReaderMemory 0 `shouldBe` 4096
  where
    -- Makes a folder with files file-0 to file-39 but one, then syncs
    -- the 40 of them together
    syncFilesBut :: Int -> FilePath -> IO ()
    syncFilesBut missing folder = do
      createDirectory folder
      let names = ["file-" <> show n | n <- [0 .. 39 :: Int]]
      mapM_ (\name -> BS.writeFile (folder </> name) "x") (filter (/= "file-" <> show missing) names)
      syncTogether folder names

    -- The count of bytes that 'readFileStart' read, and these bytes
    readStartOf :: FilePath -> Int -> IO (Int, BS.ByteString)
    readStartOf path size =
      bracket (mallocForReads size) free $ \memory -> do
        got <- readFileStart path memory size
        (got,) . BS.pack <$> peekArray got memory

    -- Runs an action with the path of a file of 5,000 bytes whose byte N
    -- is N mod 251, in a folder that is removed after
    withPattern :: (FilePath -> IO a) -> IO a
    withPattern action =
      withFolder $ \out -> do
        BS.writeFile (out </> "pattern") (BS.pack [fromIntegral (n `mod` 251) | n <- [0 .. 4999 :: Int]])
        action (out </> "pattern")

    -- The parts of a file, each a place and a count of bytes, read one
    -- after the other by a reader for parts of so many bytes at most, or
    -- the message of the first failure
    partsOf :: FilePath -> Int -> [(Int, Int)] -> IO (Either String [[Word8]])
    partsOf path largest parts =
      fmap (either (Left . ioeGetErrorString) Right) . try . withPartReader path largest $ \reader ->
        mapM (\(at, size) -> readPart reader at size >>= peekArray size) parts

    -- The bytes of a file at a place, or the message of the failure
    readBytes :: FilePath -> Int -> Int -> IO (Either String [Word8])
    readBytes path at size =
      fmap (either (Left . ioeGetErrorString) Right) . try . bracket (openFd path ReadOnly defaultFileFlags) closeFd $ \descriptor ->
        allocaArray size (\memory -> readAt path descriptor at memory size >> peekArray size memory)
