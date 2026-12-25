{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | A run built from its parts: it holds the records of one built in one
-- go, with checksums that agree with its files, and a part that fails ends
-- the build.
module Sediment.RunPartsSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), finally, throwIO)
import Control.Monad (forM_)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Sediment.Blocks (RunFile (..), readBlocks, recordsBetween)
import Sediment.Build
import Sediment.Folder (withFolder)
import Sediment.Manifest (fileNameText)
import Sediment.Manifest.Typed (Manifest (..), RunEntry (..), decodeManifest)
import Sediment.Run (keysBlockCount, loadKeys)
import Sediment.RunParts (writeRunParts)
import Sediment.RunRecord (runRecord)
import Sediment.Schema (RunSpec (..), Schema (..), StepId (..))
import Sediment.Verify (Verified (..), verify)
import Sediment.Written (noise, runInMemory)
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

type Records = [(ByteString, ByteString)]

spec :: Spec
spec = do
  modifyMaxSuccess (const 40) $
    prop "a run of parts holds what addRun writes, and its files have their checksums" $
      forAllBlind genParts $ \parts -> forAll (choose (1, 8)) $ \tasks -> forAll (choose (0, 60000)) $ \memory ->
        forAll (choose (1, 20)) $ \cut -> forAll ((,) <$> genKey <*> genKey) $ \(from, to) -> ioProperty $ do
          let inParts builder = addRunParts builder "run" tasks memory (map (partOf cut) parts)
          (whole, between) <- built inParts (readAll from to)
          wanted <- built (`addWhole` concat parts) (readAll from to)
          pure ((whole, between) === wanted .&&. whole === bytesOf (concat parts))
  it "a run of no parts, and one of empty parts, is an empty run" $
    forM_ [[], [[], [], []]] $ \parts ->
      built (\builder -> addRunParts builder "run" 3 1000 (map (partOf 1) parts)) (readAll "\0\0" "\255\255")
        `shouldReturn` ("", "")
  it "takes a part of one record of 9 MB between two others" $ do
    let parts = [[("\0\1", "a"), ("\0\2", "b")], [("\0\3", noise 9000000 "a")], [], [("\0\4", "c")]]
    built (\builder -> addRunParts builder "run" 4 20000000 (map (partOf 1) parts)) (readAll "\0\0" "\1\0")
      `shouldReturn` (bytesOf (concat parts), bytesOf (concat parts))
  it "lets a part write over its memory once it has given a string" $ do
    let records = manyRecords 5000
        -- Every record in the same memory: its block is open when the next comes
        inOneMemory give = do
          memory <- BI.mallocByteString 200
          forM_ records $ \(key, value) -> do
            let record = runRecord key value
            withForeignPtr memory $ \to ->
              unsafeUseAsCStringLen record (\(from, size) -> copyBytes to (castPtr from) size)
            give (BI.BS memory (BS.length record))
        part = RunPart {memory = 1000000, records = inOneMemory}
    built (\builder -> addRunParts builder "run" 2 1000000 [part]) (fmap fst . readAll "\0\0" "\1\0")
      `shouldReturn` bytesOf records
  it "ends with the error of a part, and with no part running" $ withFolder $ \folder -> do
    Right builder <- create folder schema
    running <- newIORef (0 :: Int)
    begun <- newEmptyMVar
    never <- newEmptyMVar
    let count n = atomicModifyIORef' running (\now -> (now + n, ()))
        counted work = (count 1 >> work) `finally` count (-1)
        -- The first waits for ever, so the last cannot write; the second
        -- fails once the first runs
        waits = RunPart {memory = 1, records = \_ -> counted (putMVar begun () >> takeMVar never)}
        fails = RunPart {memory = 1, records = \_ -> counted (takeMVar begun >> throwIO (ErrorCall "no such bucket"))}
        gives = RunPart {memory = 1, records = \give -> counted (give (runRecord "\0\1" "a"))}
    addRunParts builder "run" 3 10 [waits, fails, gives] `shouldThrow` (== ErrorCall "no such bucket")
    readIORef running `shouldReturn` 0
    commit builder finish >>= (`shouldSatisfy` isBadTable)
  it "ends with the error of a write that fails" $ withFolder $ \folder ->
    -- A device that has no room for a byte
    writeRunParts "/dev/full" (folder </> "keys") 2 2 10 (map (partOf 1) [[("\0\1", "a")], [("\0\2", "b")]])
      `shouldThrow` anyIOException
  it "refuses keys that do not rise, in a part, between strings, and between parts"
    $ forM_
      [ [[("\0\2", "a"), ("\0\1", "b")]],
        [[("\0\2", "a"), ("\0\2", "b")]],
        [[("\0\2", "a")], [("\0\2", "b")]],
        [[("\0\2", "a")], [], [("\0\1", "b")]]
      ]
    $ \parts -> forM_ [1, 2] (`refused` parts)
  it "refuses an empty value, and bytes that are not whole records" $ do
    refused 1 [[("\0\1", "a"), ("\0\2", "")]]
    forM_ ["\0", "\0\1", "\0\1\5abc", runRecord "\0\1" "a" <> "\0\2\5x"] $ \bytes ->
      refusedParts [RunPart {memory = 1, records = \give -> give bytes}]
  it "notes a run built twice, and a name of no run" $ do
    forM_ [("run", isBadTable), ("other", (== Left (NotInSchema "other")))] $ \(name, expected) ->
      withFolder $ \folder -> do
        Right builder <- create folder schema
        addRunParts builder "run" 2 10 []
        addRunParts builder name 2 10 [RunPart {memory = 1, records = \_ -> throwIO (ErrorCall "run")}]
        commit builder finish >>= (`shouldSatisfy` expected)
  where
    isBadTable = \case
      Left (BadTable "run" _) -> True
      _ -> False
    refused cut parts = refusedParts (map (partOf cut) parts)
    refusedParts parts = withFolder $ \folder -> do
      Right builder <- create folder schema
      addRunParts builder "run" 2 10 parts `shouldThrow` anyIOException
      result <- commit builder finish
      result `shouldSatisfy` isLeft

-- | A part of these records, given in strings of so many each.
partOf :: Int -> Records -> RunPart
partOf cut part = RunPart {memory = BS.length (bytesOf part), records = \give -> mapM_ (give . bytesOf) (groups part)}
  where
    groups [] = []
    groups some = let (now, later) = splitAt cut some in now : groups later

bytesOf :: Records -> ByteString
bytesOf = BS.concat . map (uncurry runRecord)

addWhole :: Builder -> Records -> IO ()
addWhole builder records = do
  (put, end) <- addRun builder "run"
  mapM_ (uncurry put) records
  end

-- | What an action gives of the run of a folder built so, once the folder
-- is committed and its checksums agree.
built :: (Builder -> IO ()) -> (RunFile -> IO a) -> IO a
built build use = withFolder $ \folder -> do
  Right builder <- create folder schema
  build builder
  Right () <- commit builder finish
  fmap (.files) <$> verify folder `shouldReturn` Right 2
  Right manifest <- decodeManifest <$> BS.readFile (folder </> "manifest")
  [run] <- pure manifest.runs
  stored <- BS.readFile (folder </> fileNameText run.file)
  Right keys <- loadKeys 2 (fromIntegral run.count) <$> BS.readFile (folder </> "run.0.keys")
  use (runInMemory run.form (stored, keys))

-- | All the records of a run, and those between two keys.
readAll :: ByteString -> ByteString -> RunFile -> IO (ByteString, ByteString)
readAll from to run = (,) <$> readBlocks run 0 (keysBlockCount run.keys) <*> recordsBetween run (Just from) (Just to)

schema :: Schema
schema = Schema {arrays = [], slots = [], indexes = [], runs = [run]}
  where
    run = RunSpec {name = "run", keySize = 2, combine = \_ _ newer -> newer}

finish :: Finish
finish = Finish {step = StepId 1 "x", keep = 1, counts = [], bounds = [], tags = []}

keyOf :: Int -> ByteString
keyOf i = BS.pack [fromIntegral (i `shiftR` 8), fromIntegral i]

genKey :: Gen ByteString
genKey = keyOf <$> choose (0, 1200)

manyRecords :: Int -> Records
manyRecords count = [(keyOf i, noise (1 + i `mod` 90) (keyOf i)) | i <- [0 .. count - 1]]

-- | Up to 1,200 records of rising keys, a few larger than a block, cut in
-- parts, some of them empty.
genParts :: Gen [Records]
genParts = do
  count <- choose (0, 1200)
  keys <- map keyOf <$> sublistOf [0 .. count]
  sizes <- vectorOf (length keys) (frequency [(60, choose (1, 90)), (1, choose (4000, 20000))])
  let records = [(key, noise size key) | (key, size) <- zip keys sizes]
  parts <- choose (1, 12)
  cuts <- vectorOf parts (choose (0, 250))
  pure (go records cuts)
  where
    go rest [] = [rest]
    go rest (cut : cuts) = let (now, later) = splitAt cut rest in now : go later cuts
