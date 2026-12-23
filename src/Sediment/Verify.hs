{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Verify
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The files of a folder compared with the checksums of its manifest
-- ("Sediment.Checksum"), for a command that the user runs, and one file
-- compared with its checksum, for a fold or a join before it reads it.
-- Nothing is repaired: the user builds a damaged folder again.
--
-- == What is checked
--
-- The files that never change once written: those of the indexes
-- (@.idx@, @.dir@) and of the runs (@.run@, @.keys@). Arrays (@.arr@) and
-- slots (@.slt@) change in place and have no checksum: they must be there,
-- and at least as long as their counts say, but __damage inside them is
-- not found__. Neither is the undo list looked at.
--
-- == Beside a running program
--
-- 'verify' takes no lock and writes nothing, so it also works on a folder
-- that a program has open, and on a copy that is read-only. It reads the
-- manifest, opens every file that it names, and only then reads them,
-- through their descriptors: a file that a fold or a join deletes
-- meanwhile stays readable until it is closed.
--
-- A fold or a join may commit a new manifest and delete files of the one
-- before while 'verify' opens them. So when a file does not open, or is
-- found damaged, the manifest is read again. If it is another one that
-- names none of the files with a problem, they are gone from the folder,
-- and 'verify' starts over with the files of the new manifest. If it still
-- names one, that problem stands, and 'verify' does not start over: beside
-- a program that commits all the time it would never end. Files that all
-- open are those of the manifest that was read: the name of a file with a
-- checksum carries its generation, generations only go up, and a file that
-- a manifest names is not written again.
--
-- One bad file does not end the check: the others are read all the same,
-- and every problem is reported at the end.
module Sediment.Verify
  ( -- * A folder
    Damaged (..),
    Verified (..),
    VerifyFailure (..),
    verify,
    showVerifyFailure,

    -- * A folder with a manifest of its own
    Named (..),
    verifyNamed,

    -- * One file
    checkFile,
    compared,
  )
where

import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (partitionEithers)
import Data.List (intercalate)
import Data.Word (Word64)
import Sediment.Checksum (Checksum, checksumFd, checksumFile, checksumHex)
import Sediment.File (Expected (..), File (..), openPart)
import Sediment.Manifest (LinesFailure (..), fileNameText)
import Sediment.Manifest.Typed (ArrayEntry (..), IndexEntry (..), Manifest (..), RunEntry (..), SlotsEntry (..), decodeManifest)
import Sediment.Names (manifestName)
import System.FilePath ((</>))
import System.IO.Error (ioeSetFileName, modifyIOError)
import System.Posix.IO (closeFd)
import System.Posix.Types (Fd)

-- | A file whose bytes are not those that were written.
data Damaged = Damaged
  { -- | its path
    file :: !FilePath,
    -- | the checksum that the manifest holds
    wanted :: !Checksum,
    -- | the checksum of the file as it is
    found :: !Checksum
  }
  deriving (Eq, Show)

-- | What was compared with its checksum, and is whole.
data Verified = Verified
  { files :: !Int,
    bytes :: !Word64
  }
  deriving (Eq, Show)

-- | Why a folder is not verified.
data VerifyFailure
  = -- | the folder could not be checked whole, and why: its manifest is
    -- missing, malformed or of another version, a file is missing or
    -- cannot be read, or an array or a file of slots is too short. The
    -- words name each such file on a line of its own, then the files that
    -- were read and are damaged, as 'showVerifyFailure' does.
    CannotVerify !String
  | -- | every file was read, and these are damaged: all of them, in the
    -- order of the manifest
    DamagedFiles ![Damaged]
  deriving (Eq, Show)

-- | A failure in words, for the user: each damaged file on its own line.
showVerifyFailure :: VerifyFailure -> String
showVerifyFailure = \case
  CannotVerify why -> "the folder cannot be verified: " <> why
  DamagedFiles damaged -> intercalate "\n" (damagedLines damaged)

-- | A line for each damaged file, and one that says what to do.
damagedLines :: [Damaged] -> [String]
damagedLines damagedFiles = map line damagedFiles <> ["Nothing repairs a damaged file: build the folder again."]
  where
    line :: Damaged -> String
    line damaged =
      damaged.file <> " is damaged: its checksum is " <> digits damaged.found <> ", and the manifest says " <> digits damaged.wanted
    digits = BC.unpack . checksumHex

-- | Compares the files of a folder with the checksums of its manifest
-- (the head of the module says which, and why this is safe beside a
-- running program). It reads the files whole, one after the other, 1 MiB
-- at a time, up to the last also when one is damaged or cannot be read.
verify :: FilePath -> IO (Either VerifyFailure Verified)
verify folder = verifyNamed path $ \text -> case decodeManifest text of
  Left (OtherVersion version) -> Left ("it is of version " <> show version <> " of the format, which this program does not read")
  Left (Malformed why) -> Left why
  Right manifest -> Right Named {summed = checksummed folder manifest, plain = counted folder manifest}
  where
    path = folder </> manifestName

-- | The files that a manifest names, by their paths.
data Named = Named
  { -- | the files that never change once written, and their checksums
    summed :: ![(FilePath, Checksum)],
    -- | the files that change in place, and the least size of each
    plain :: ![(FilePath, Expected)]
  }

-- | 'verify' for a program that keeps a manifest of its own: from the
-- path of the manifest, and what its bytes name, or why they do not
-- decode. What the head of the module says of a running program must hold
-- for its files too: the manifest is replaced in one rename, and no file
-- in 'summed' is written again under the same name.
verifyNamed :: FilePath -> (ByteString -> Either String Named) -> IO (Either VerifyFailure Verified)
verifyNamed path named = readManifest >>= either cannot against
  where
    cannot = pure . Left . CannotVerify
    readManifest = either (\e -> Left (show (e :: IOException))) Right <$> try (BS.readFile path)
    against :: ByteString -> IO (Either VerifyFailure Verified)
    against text = case named text of
      Left why -> cannot (path <> ": " <> why)
      Right files -> do
        let parts = [(name, AtLeast 0) | (name, _) <- files.summed] <> files.plain
        outcome <- withParts parts $ \opened -> do
          let unopened = [Unread name why | Left (name, why) <- opened]
          -- Before the long read: files that are only gone need none
          standing text unopened >>= \case
            Left newer -> pure (Left newer)
            Right _ -> do
              (problems, sizes) <- compareAll (zip files.summed opened)
              fmap (,sizes) <$> standing text (unopened <> problems)
        case outcome of
          Left newer -> against newer
          Right ([], sizes) -> pure (Right Verified {files = length sizes, bytes = sum sizes})
          Right (problems, _) -> pure (Left (failureOf problems))
    -- The problems found with the files of a manifest that still stand: all
    -- of them, unless the manifest is another one now; then those with
    -- files that it names too. Or the manifest to start over with, if it
    -- names none of them
    standing :: ByteString -> [Problem] -> IO (Either ByteString [Problem])
    standing _ [] = pure (Right [])
    standing text problems =
      readManifest >>= \case
        Right newer
          | newer /= text ->
              pure $ case filter (either (\_ _ -> False) stands (named newer)) problems of
                [] -> Left newer
                left -> Right left
        _ -> pure (Right problems)
    stands :: Named -> Problem -> Bool
    stands files = \case
      Unread name _ -> name `elem` (map fst files.summed <> map fst files.plain)
      Changed damaged -> (damaged.file, damaged.wanted) `elem` files.summed

-- | What is wrong with one file.
data Problem
  = -- | it does not open, is too short or cannot be read, and why
    Unread !FilePath !String
  | -- | its bytes are not those that were written
    Changed !Damaged

-- | One or more problems as a failure.
failureOf :: [Problem] -> VerifyFailure
failureOf problems = case [name <> ": " <> why | Unread name why <- problems] of
  [] -> DamagedFiles damaged
  unread -> CannotVerify (intercalate "\n" (unread <> if null damaged then [] else damagedLines damaged))
  where
    damaged = [one | Changed one <- problems]

-- | Opens files, each as 'openPart' does, also after one that fails, and
-- closes them after the action.
withParts :: [(FilePath, Expected)] -> ([Either (FilePath, String) (Fd, File IO)] -> IO a) -> IO a
withParts parts action = go parts []
  where
    go [] opened = action (reverse opened)
    go (part : rest) opened = bracket (openPart part) (mapM_ (closeFd . fst)) (go rest . (: opened))

-- | The files with a checksum: their paths and checksums. Their sizes are
-- not looked at apart: a file cut short has another checksum.
checksummed :: FilePath -> Manifest -> [(FilePath, Checksum)]
checksummed folder manifest =
  [ (folder </> fileNameText name, checksum)
  | (name, checksum) <-
      concat [[(entry.file, entry.checksum), (entry.directory, entry.directoryChecksum)] | entry <- manifest.indexes]
        <> concat [[(entry.file, entry.checksum), (entry.keys, entry.keysChecksum)] | entry <- manifest.runs]
  ]

-- | The files with no checksum, arrays and slots, and the least size of
-- each. A fold may have added records past the counts.
counted :: FilePath -> Manifest -> [(FilePath, Expected)]
counted folder manifest =
  [ (folder </> fileNameText name, AtLeast (fromIntegral count * size))
  | (name, count, size) <-
      [(entry.file, entry.count, entry.recordSize) | entry <- manifest.arrays]
        <> [(entry.file, entry.count, entry.recordSize) | entry <- manifest.slots]
  ]

-- | Compares the files that are open with their checksums, one after the
-- other, up to the last: the problems, and the sizes of the whole files.
compareAll :: [((FilePath, Checksum), Either (FilePath, String) (Fd, File IO))] -> IO ([Problem], [Word64])
compareAll files = partitionEithers <$> sequence [comparedOne path checksum opened | ((path, checksum), Right opened) <- files]
  where
    comparedOne :: FilePath -> Checksum -> (Fd, File IO) -> IO (Either Problem Word64)
    comparedOne path checksum (fd, part) =
      try (compared path checksum (checksumFd fd)) >>= \case
        Left e -> pure (Left (Unread path (show (e :: IOException))))
        Right (Just damaged) -> pure (Left (Changed damaged))
        Right Nothing -> Right . fromIntegral <$> part.size

-- | Compares one file with its checksum: 'Nothing' for a file that is
-- whole. A file that is missing or cannot be read throws an 'IOError'
-- that names it.
checkFile :: FilePath -> Checksum -> IO (Maybe Damaged)
checkFile path checksum = compared path checksum (checksumFile path)

-- | Compares the checksum that an action computes of a file with the one
-- that it must have. An 'IOError' of the action names the file.
compared :: FilePath -> Checksum -> IO Checksum -> IO (Maybe Damaged)
compared path checksum compute = do
  computed <- modifyIOError (`ioeSetFileName` path) compute
  pure $
    if computed == checksum
      then Nothing
      else Just Damaged {file = path, wanted = checksum, found = computed}
