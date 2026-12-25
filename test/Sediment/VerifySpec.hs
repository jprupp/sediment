{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The check of a folder against the checksums of its manifest. The
-- folders are written by hand: the check looks at no record, so the files
-- hold any bytes.
module Sediment.VerifySpec (spec) where

import Control.Concurrent.Async (poll, wait, withAsync)
import Control.Exception (IOException, bracket, bracket_)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (isInfixOf, nub, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Sediment.Checksum (Checksum (..), checksumBytes)
import Sediment.Folder (withFolder)
import Sediment.Lock (releaseLock, takeLock)
import Sediment.Manifest (FileName, fileName, fileNameText)
import Sediment.Manifest.Typed
import Sediment.OpenedFiles (filesOpenIn)
import Sediment.Seeded (Seed, seedFromHex)
import Sediment.Verify
import System.Directory (createDirectory, listDirectory, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = do
  describe "verify" $ do
    it "counts the files and the bytes that have a checksum" $
      withStore $ \folder ->
        verify folder `shouldReturn` Right (wholeOf 1)
    it "finds one changed byte in each file that has a checksum" $
      forM_ summedSuffixes $ \suffix -> withStore $ \folder -> do
        damaged <- damage folder suffix flipLast
        verify folder `shouldReturn` Left (DamagedFiles [damaged])
    it "finds a file cut short, and one that is empty" $
      forM_ [BS.dropEnd 1, const BS.empty] $ \cut -> withStore $ \folder -> do
        damaged <- damage folder ".run" cut
        verify folder `shouldReturn` Left (DamagedFiles [damaged])
    it "reports every damaged file, in the order of the manifest" $
      withStore $ \folder -> do
        damaged <- mapM (\suffix -> damage folder suffix flipLast) summedSuffixes
        verify folder `shouldReturn` Left (DamagedFiles damaged)
    it "cannot verify a folder that misses a file, and names it" $
      forM_ (map (nameOf 1) summedSuffixes <> ["blocks.arr", "spenders.slt"]) $ \name -> withStore $ \folder -> do
        removeFile (folder </> name)
        verify folder >>= (`shouldSatisfy` cannotFor (folder </> name))
    it "cannot verify a file that cannot be read, and names it" $
      withStore $ \folder -> do
        -- A folder opens as a file does, and its first read fails
        let path = folder </> nameOf 1 ".run"
        removeFile path
        createDirectory path
        verify folder >>= (`shouldSatisfy` cannotFor path)
    it "reads on past files that are missing or cannot be read, and names the damaged ones too" $
      withStore $ \folder -> do
        let missingFile = folder </> nameOf 1 ".idx"
            unreadable = folder </> nameOf 1 ".dir"
        removeFile missingFile
        removeFile unreadable
        createDirectory unreadable
        damaged <- mapM (\suffix -> damage folder suffix flipLast) [".run", ".keys"]
        result <- verify folder
        forM_ [missingFile, unreadable, showVerifyFailure (DamagedFiles damaged)] $ \words' ->
          result `shouldSatisfy` cannotFor words'
    it "cannot verify an array or slots shorter than their counts" $
      forM_ [("blocks.arr", arrayBytes), ("spenders.slt", slotBytes)] $ \(name, whole) -> withStore $ \folder -> do
        BS.writeFile (folder </> name) (BS.dropEnd 1 whole)
        verify folder >>= (`shouldSatisfy` cannotFor (folder </> name))
    it "takes an array and slots longer than their counts, as a fold under way leaves them" $
      withStore $ \folder -> do
        BS.writeFile (folder </> "blocks.arr") (arrayBytes <> "more")
        BS.writeFile (folder </> "spenders.slt") (slotBytes <> "more")
        verify folder >>= (`shouldSatisfy` isWhole)
    it "does not find damage inside an array, which has no checksum" $
      withStore $ \folder -> do
        BS.writeFile (folder </> "blocks.arr") (flipLast arrayBytes)
        verify folder >>= (`shouldSatisfy` isWhole)
    it "cannot verify a folder with no manifest" $
      withFolder $ \folder ->
        verify folder >>= (`shouldSatisfy` cannotFor (folder </> "manifest"))
    it "cannot verify a manifest of another version, and says which" $
      withStore $ \folder -> do
        BS.writeFile (folder </> "manifest") "sediment-manifest 2\nend\n"
        verify folder >>= (`shouldSatisfy` cannotFor "version 2")
    it "cannot verify a manifest cut short" $
      withStore $ \folder -> do
        text <- BS.readFile (folder </> "manifest")
        BS.writeFile (folder </> "manifest") (BS.dropEnd 1 text)
        verify folder >>= (`shouldSatisfy` cannotFor "cut short")
    it "works on a read-only folder, and leaves it as it was" $
      withStore $ \folder -> do
        names <- sort <$> listDirectory folder
        forM_ names $ \name -> setFileMode (folder </> name) 0o444
        bracket_ (setFileMode folder 0o555) (setFileMode folder 0o755) $
          verify folder >>= (`shouldSatisfy` isWhole)
        sort <$> listDirectory folder >>= (`shouldBe` names)
    it "works while a writer holds the folder" $
      withStore $ \folder ->
        bracket (takeLock (folder </> "writer.lock") >>= either (fail . show) pure) releaseLock $ \_ ->
          verify folder >>= (`shouldSatisfy` isWhole)
    it "finds whole files while a writer commits and deletes the files before" $
      withStore $ \folder -> do
        let writer = forM_ [2 .. 300] $ \generation -> do
              commit folder generation
              deleteFiles folder (generation - 1)
            checkUntilDone running = do
              ended <- poll running
              verify folder >>= (`shouldSatisfy` isWhole)
              maybe (checkUntilDone running) (const (wait running)) ended
        withAsync writer checkUntilDone
    it "starts over when the files that it was to open are deleted by a commit" $
      withStore $ \folder -> do
        calls <- newIORef []
        verifyNamed (folder </> "manifest") (during calls folder (\generation -> commit folder (generation + 1) >> deleteFiles folder generation) [1])
          `shouldReturn` Right (wholeOf 2)
        nub <$> readIORef calls `shouldReturn` [1, 2]
        filesOpenIn folder `shouldReturn` []
    it "starts over when a damaged file is no longer one of the folder's" $
      withStore $ \folder -> do
        _ <- damage folder ".run" flipLast
        calls <- newIORef []
        verifyNamed (folder </> "manifest") (during calls folder (\generation -> commit folder (generation + 1)) [1])
          `shouldReturn` Right (wholeOf 2)
        nub <$> readIORef calls `shouldReturn` [1, 2]
        filesOpenIn folder `shouldReturn` []
    it "ends beside commits that keep a damaged file, and reports it" $
      withStore $ \folder -> do
        damaged <- damage folder ".run" flipLast
        calls <- newIORef []
        -- Each manifest names the files of generation 1, as a fold's names
        -- the base tiers of the one before
        let kept _ = Named {summed = [(folder </> nameOf 1 suffix, checksumBytes (contentOf 1 suffix)) | suffix <- summedSuffixes], plain = []}
        verifyNamed (folder </> "manifest") (fmap kept . during calls folder (\generation -> commit folder (generation + 1)) [1 ..])
          `shouldReturn` Left (DamagedFiles [damaged])
        filesOpenIn folder `shouldReturn` []
    it "closes every file, whatever it finds" $
      withStore $ \folder -> do
        _ <- verify folder
        filesOpenIn folder `shouldReturn` []
        _ <- damage folder ".idx" flipLast
        _ <- verify folder
        filesOpenIn folder `shouldReturn` []
        removeFile (folder </> nameOf 1 ".keys")
        _ <- verify folder
        filesOpenIn folder `shouldReturn` []
  describe "checkFile" $ do
    it "gives nothing for a whole file, and both checksums for a damaged one" $
      withStore $ \folder -> do
        let path = folder </> nameOf 1 ".run"
            checksum = checksumBytes (contentOf 1 ".run")
        checkFile path checksum `shouldReturn` Nothing
        damaged <- damage folder ".run" flipLast
        checkFile path checksum `shouldReturn` Just damaged
    it "throws for a missing file, and names it" $
      withFolder $ \folder ->
        checkFile (folder </> "a.run") (Checksum 0) `shouldThrow` (\e -> (folder </> "a.run") `isInfixOf` show (e :: IOException))
  describe "showVerifyFailure" $
    it "names each damaged file with its two checksums" $ do
      let shown = showVerifyFailure (DamagedFiles [Damaged {file = "/d/a.run", wanted = Checksum 1, found = Checksum 2}, Damaged {file = "/d/b.idx", wanted = Checksum 3, found = Checksum 4}])
      take 2 (lines shown)
        `shouldBe` [ "/d/a.run is damaged: its checksum is 0000000000000002, and the manifest says 0000000000000001",
                     "/d/b.idx is damaged: its checksum is 0000000000000004, and the manifest says 0000000000000003"
                   ]

-- | What the manifest of a folder names, for 'verifyNamed'. While it is
-- decoded, at the generations given, the folder changes: what a program
-- beside the check does between the read of the manifest and the opening of
-- its files. Notes the generation of each call.
during :: IORef [Word64] -> FilePath -> (Word64 -> IO ()) -> [Word64] -> ByteString -> Either String Named
during calls folder change generations text = unsafePerformIO $ do
  manifest <- either (fail . show) pure (decodeManifest text)
  modifyIORef calls (<> [manifest.generation])
  when (manifest.generation `elem` takeWhile (<= manifest.generation) generations) $ change manifest.generation
  pure $
    Right
      Named
        { summed =
            concat [[(folder </> fileNameText e.file, e.checksum), (folder </> fileNameText e.directory, e.directoryChecksum)] | e <- manifest.indexes]
              <> concat [[(folder </> fileNameText e.file, e.checksum), (folder </> fileNameText e.keys, e.keysChecksum)] | e <- manifest.runs],
          plain = []
        }

-- | What is found of whole files of a generation.
wholeOf :: Word64 -> Verified
wholeOf generation = Verified {files = 4, bytes = fromIntegral (sum (map (BS.length . contentOf generation) summedSuffixes))}

-- | Deletes the files with a checksum of a generation.
deleteFiles :: FilePath -> Word64 -> IO ()
deleteFiles folder generation = forM_ summedSuffixes $ \suffix -> removeFile (folder </> nameOf generation suffix)

-- | Whether every file was found whole.
isWhole :: Either VerifyFailure Verified -> Bool
isWhole = either (const False) (const True)

-- | Whether a folder could not be verified for a reason with these words.
cannotFor :: String -> Either VerifyFailure Verified -> Bool
cannotFor words' = \case
  Left (CannotVerify why) -> words' `isInfixOf` why
  _ -> False

-- | The suffixes of the files with a checksum, in the order of the
-- manifest.
summedSuffixes :: [String]
summedSuffixes = [".idx", ".dir", ".run", ".keys"]

-- | The name of a file with a checksum, of a generation.
nameOf :: Word64 -> String -> FilePath
nameOf generation suffix = "table." <> show generation <> suffix

-- | Its bytes, other ones for each file and each generation.
contentOf :: Word64 -> String -> ByteString
contentOf generation suffix = BC.pack (concat (replicate 50 (nameOf generation suffix)))

arrayBytes, slotBytes :: ByteString
arrayBytes = "aaaabbbbcccc"
slotBytes = "\0\0\0\1aaaa\0\0\0\2bbbb"

-- | Bytes with their last bit the other way.
flipLast :: ByteString -> ByteString
flipLast whole = case BS.unsnoc whole of
  Just (start, byte) -> BS.snoc start (if even byte then byte + 1 else byte - 1)
  Nothing -> whole

-- | Changes a file of generation 1, and gives what must be reported.
damage :: FilePath -> String -> (ByteString -> ByteString) -> IO Damaged
damage folder suffix change = do
  let path = folder </> nameOf 1 suffix
      whole = contentOf 1 suffix
  BS.writeFile path (change whole)
  pure Damaged {file = path, wanted = checksumBytes whole, found = checksumBytes (change whole)}

-- | A folder of generation 1: an array, slots, an index and a run.
withStore :: (FilePath -> IO a) -> IO a
withStore action = withFolder $ \folder -> do
  BS.writeFile (folder </> "blocks.arr") arrayBytes
  BS.writeFile (folder </> "spenders.slt") slotBytes
  commit folder 1
  action folder

-- | Writes the index and the run of a generation, then renames a manifest
-- that names them over the one before, as a fold does.
commit :: FilePath -> Word64 -> IO ()
commit folder generation = do
  forM_ summedSuffixes $ \suffix -> BS.writeFile (folder </> nameOf generation suffix) (contentOf generation suffix)
  let sumOf = checksumBytes . contentOf generation
      name' = named . nameOf generation
      manifest =
        Manifest
          { generation = generation,
            seed = theSeed,
            keep = 100,
            step = Nothing,
            arrays = [ArrayEntry {name = "blocks", file = named "blocks.arr", recordSize = 4, count = 3}],
            slots = [SlotsEntry {name = "spenders", file = named "spenders.slt", recordSize = 8, stampSize = 4, count = 2, bound = 3}],
            indexes =
              [ IndexEntry
                  { name = "table",
                    tier = Base,
                    file = name' ".idx",
                    directory = name' ".dir",
                    bucketBits = 0,
                    fingerprint = 2,
                    payload = 4,
                    count = 1,
                    checksum = sumOf ".idx",
                    directoryChecksum = sumOf ".dir",
                    seeded = True
                  }
              ],
            runs =
              [ RunEntry
                  { name = "table",
                    tier = Base,
                    file = name' ".run",
                    keys = name' ".keys",
                    keySize = 4,
                    count = 1,
                    checksum = sumOf ".run",
                    keysChecksum = sumOf ".keys",
                    form = Plain
                  }
              ],
            tags = []
          }
  text <- either fail pure (encodeManifest manifest)
  BS.writeFile (folder </> "manifest.new") text
  renameFile (folder </> "manifest.new") (folder </> "manifest")

named :: String -> FileName
named name = fromMaybe (error ("no file can be named " <> name)) (fileName name)

theSeed :: Seed
theSeed = either error id (seedFromHex "000102030405060708090a0b0c0d0e0f")
