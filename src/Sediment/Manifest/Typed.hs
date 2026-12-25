{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Manifest.Typed
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The manifest of a sediment folder as a value, in version 4 of the
-- format, on the line codec of "Sediment.Manifest". It names every file
-- of the folder with the counts of its records, and the one step that the
-- files end at. Its rename is the one commit of a fold or a join.
--
-- == The format
--
-- @
-- sediment-manifest 4
-- generation 412
-- seed 6f1c0a…                     16 bytes, 32 digits of lower-case hex
-- keep 100
-- step 978084 0000…e5f6            height, hash in lower-case hex; left out for a folder with no step
-- array blocks blocks.arr 200 978085
-- slots spenders spenders.slt 8 stamp 4 4038492113 bound 1488907589
-- index txids base txids.397.idx txids.397.dir 23 2 4 1468167077 91b1c4e80d2f7a36 0c5de2a9b8147f63 seeded
-- index txids recent txids.412.idx txids.412.dir 17 2 4 20740512 5e0fd1427c9b3a88 d3a6470be19c25f4 seeded
-- run addresses base addresses.397.run addresses.397.keys 16 104000000000 7af3082c5de1946b 28c9b7f0461ea3d5 zstd
-- tag store-version 35
-- end
-- @
--
-- The lines, in this order when written, and in any order when read:
--
-- * @generation N@, @seed HEX@, @keep N@: once each. The generation is in
--   the names of the files that a fold writes.
-- * @step HEIGHT HASH@: at most once.
-- * @array NAME FILE RECORD-SIZE COUNT@
-- * @slots NAME FILE RECORD-SIZE stamp STAMP-SIZE COUNT bound BOUND@
-- * @index NAME TIER INDEX-FILE DIRECTORY-FILE BUCKET-BITS FINGERPRINT PAYLOAD COUNT INDEX-CHECKSUM DIRECTORY-CHECKSUM [seeded]@
-- * @run NAME TIER FILE KEYS-FILE KEY-SIZE COUNT CHECKSUM KEYS-CHECKSUM [zstd]@: the
--   count is the bytes of the file
-- * @tag KEY VALUE@
--
-- A checksum is that of a file which is never changed once written
-- ("Sediment.Checksum"), in 16 digits of lower-case hex. Arrays and slots
-- have none: a fold adds to them in place.
--
-- A run whose blocks are compressed has the last word @zstd@
-- ("Sediment.Blocks"). Version 3 is the same format without that word: its
-- runs are not compressed. It is read, never written, so a folder of
-- version 3 opens, and its next fold or join makes it one of version 4,
-- which a program that knows version 3 alone refuses.
--
-- A tier is @base@ or @recent@. A name is made of ASCII letters, digits,
-- @-@ and @_@; a file name is one of "Sediment.Manifest" ('fileName'); a
-- tag key and a tag value are each one word of the printable ASCII bytes
-- 0x21 to 0x7e, so no space, no control byte and no byte of 0x80 or more.
-- Anything else is refused when written and when read, so what is written
-- reads back as the same value.
--
-- A manifest is refused when it has no @end@ or no @generation@, @seed@
-- or @keep@ line; when it has a label that the format does not have, a
-- line twice that may be there once, or a name twice (arrays and slots
-- by name, indexes and runs by name and tier, tags by key); when a number
-- is not in decimal digits or is out of its range; when the two tiers of
-- an index differ in payload or seeded flag (their buckets and
-- fingerprints may differ: each tier has those of its size); and when it
-- is of a version that is neither 3 nor 4 ('OtherVersion').
module Sediment.Manifest.Typed
  ( -- * The manifest
    Manifest (..),
    ArrayEntry (..),
    SlotsEntry (..),
    IndexEntry (..),
    RunEntry (..),
    Tier (..),
    Form (..),

    -- * The format
    formatName,
    formatVersion,

    -- * Writing and reading
    encodeManifest,
    decodeManifest,
    namedFiles,
  )
where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (group, sort)
import Data.Word (Word32, Word64)
import Sediment.Checksum (Checksum, checksumFromHex, checksumHex)
import Sediment.Manifest
  ( FileName,
    LinesFailure (..),
    decodeLines,
    encodeLines,
    fileName,
    fileNameBytes,
    number,
  )
import Sediment.Seeded (Seed, seedFromHex, seedHex)

-- | The whole manifest.
data Manifest = Manifest
  { -- | counts the manifests of the folder: the files of a fold carry it
    generation :: !Word64,
    -- | the seed of the seeded indexes
    seed :: !Seed,
    -- | the steps that a fold leaves in the recent layer
    keep :: !Int,
    -- | the height and the hash of the step that the files end at, if any
    step :: !(Maybe (Word32, ByteString)),
    arrays :: [ArrayEntry],
    slots :: [SlotsEntry],
    indexes :: [IndexEntry],
    runs :: [RunEntry],
    -- | what the user of the folder keeps with it
    tags :: [(ByteString, ByteString)]
  }
  deriving (Eq, Show)

-- | Which of the two files of a table: the base that a join writes, or
-- the recent tier that a fold writes.
data Tier = Base | Recent
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | An array: records of a fixed size, so many of them.
data ArrayEntry = ArrayEntry
  { name :: !ByteString,
    file :: !FileName,
    recordSize :: !Int,
    count :: !Word64
  }
  deriving (Eq, Show)

-- | A table of slots: the stamp is its first bytes, and the bound is the
-- stamp that the slots of the next fold start at.
data SlotsEntry = SlotsEntry
  { name :: !ByteString,
    file :: !FileName,
    recordSize :: !Int,
    stampSize :: !Int,
    count :: !Word64,
    bound :: !Word64
  }
  deriving (Eq, Show)

-- | A hash index of a tier: its two files, their checksums and its
-- layout.
data IndexEntry = IndexEntry
  { name :: !ByteString,
    tier :: !Tier,
    file :: !FileName,
    directory :: !FileName,
    bucketBits :: !Int,
    fingerprint :: !Int,
    payload :: !Int,
    count :: !Word64,
    checksum :: !Checksum,
    directoryChecksum :: !Checksum,
    seeded :: !Bool
  }
  deriving (Eq, Show)

-- | A sorted run of a tier: its file, the file of its first keys, their
-- checksums, the size of its keys, and how its blocks are written. The
-- count is the bytes of the file.
data RunEntry = RunEntry
  { name :: !ByteString,
    tier :: !Tier,
    file :: !FileName,
    keys :: !FileName,
    keySize :: !Int,
    count :: !Word64,
    checksum :: !Checksum,
    keysChecksum :: !Checksum,
    form :: !Form
  }
  deriving (Eq, Show)

-- | How the blocks of a run are written: as they are, in folders of
-- before, or each compressed with zstd.
data Form = Plain | Zstd
  deriving (Eq, Show, Enum, Bounded)

-- | The name of the format: the first word of a manifest.
formatName :: ByteString
formatName = "sediment-manifest"

-- | The version of the format that 'encodeManifest' writes: the second
-- word of a manifest. 'decodeManifest' reads it and version 3. A
-- manifest of any other version is refused with 'OtherVersion', so a
-- caller that compares the two can tell an older folder from a newer one.
formatVersion :: Int
formatVersion = 4

-- | The version before, whose runs are all 'Plain'.
plainVersion :: Int
plainVersion = 3

-- | Every file that the manifest names, in the order of its lines.
namedFiles :: Manifest -> [FileName]
namedFiles manifest =
  concat $
    [[entry.file] | entry <- manifest.arrays]
      <> [[entry.file] | entry <- manifest.slots]
      <> [[entry.file, entry.directory] | entry <- manifest.indexes]
      <> [[entry.file, entry.keys] | entry <- manifest.runs]

-- | The bytes of a manifest, or why it cannot be written: it has a name,
-- a tag, a number or a tier that no reader would take back.
encodeManifest :: Manifest -> Either String ByteString
encodeManifest manifest = do
  checkManifest manifest
  pure (encodeLines formatName formatVersion (linesOf manifest))

-- | The lines of words of a manifest.
linesOf :: Manifest -> [[ByteString]]
linesOf manifest =
  [["generation", shown manifest.generation], ["seed", seedHex manifest.seed], ["keep", shown manifest.keep]]
    <> [["step", shown height, hexOf hash] | Just (height, hash) <- [manifest.step]]
    <> [["array", entry.name, fileNameBytes entry.file, shown entry.recordSize, shown entry.count] | entry <- manifest.arrays]
    <> [ [ "slots",
           entry.name,
           fileNameBytes entry.file,
           shown entry.recordSize,
           "stamp",
           shown entry.stampSize,
           shown entry.count,
           "bound",
           shown entry.bound
         ]
       | entry <- manifest.slots
       ]
    <> [ [ "index",
           entry.name,
           tierWord entry.tier,
           fileNameBytes entry.file,
           fileNameBytes entry.directory,
           shown entry.bucketBits,
           shown entry.fingerprint,
           shown entry.payload,
           shown entry.count,
           checksumHex entry.checksum,
           checksumHex entry.directoryChecksum
         ]
           <> ["seeded" | entry.seeded]
       | entry <- manifest.indexes
       ]
    <> [ [ "run",
           entry.name,
           tierWord entry.tier,
           fileNameBytes entry.file,
           fileNameBytes entry.keys,
           shown entry.keySize,
           shown entry.count,
           checksumHex entry.checksum,
           checksumHex entry.keysChecksum
         ]
           <> ["zstd" | entry.form == Zstd]
       | entry <- manifest.runs
       ]
    <> [["tag", key, value] | (key, value) <- manifest.tags]
  where
    shown :: (Show a) => a -> ByteString
    shown = BC.pack . show

-- | The word of a tier.
tierWord :: Tier -> ByteString
tierWord Base = "base"
tierWord Recent = "recent"

-- | Checks what a manifest holds, as 'encodeManifest' and
-- 'decodeManifest' both do: names, tags, ranges and repeats.
checkManifest :: Manifest -> Either String ()
checkManifest manifest = do
  unless (manifest.keep >= 0) (Left "the keep of the manifest is below 0")
  case manifest.step of
    Just (_, hash) | BS.null hash -> Left "the hash of the step of the manifest is empty"
    _ -> pure ()
  mapM_ (\entry -> checkName "array" entry.name) manifest.arrays
  mapM_ (\entry -> checkName "slots" entry.name) manifest.slots
  mapM_ (\entry -> checkName "index" entry.name) manifest.indexes
  mapM_ (\entry -> checkName "run" entry.name) manifest.runs
  mapM_ (\entry -> unless (entry.recordSize >= 1) (Left ("the array " <> BC.unpack entry.name <> " has a record size below 1"))) manifest.arrays
  mapM_ checkSlots manifest.slots
  mapM_ checkIndex manifest.indexes
  mapM_ (\entry -> unless (entry.keySize >= 1) (Left ("the run " <> BC.unpack entry.name <> " has a key size below 1"))) manifest.runs
  twice "array" (map (.name) manifest.arrays)
  twice "slots" (map (.name) manifest.slots)
  twice "index" [entry.name <> " " <> tierWord entry.tier | entry <- manifest.indexes]
  twice "run" [entry.name <> " " <> tierWord entry.tier | entry <- manifest.runs]
  twice "tag" (map fst manifest.tags)
  mapM_ checkTag manifest.tags
  mapM_ (checkTiers manifest.indexes) manifest.indexes
  where
    checkSlots entry = do
      let which = "the slots " <> BC.unpack entry.name
      unless (entry.recordSize >= 1) (Left (which <> " have a record size below 1"))
      unless (entry.stampSize >= 1 && entry.stampSize <= min 8 entry.recordSize) (Left (which <> " have a stamp of fewer than 1 or more than 8 bytes, or than the record"))
    checkIndex entry = do
      let which = "the index " <> BC.unpack entry.name
      unless (entry.bucketBits >= 0 && entry.bucketBits <= 32) (Left (which <> " has bucket bits that are not 0 to 32"))
      unless (entry.fingerprint >= 0) (Left (which <> " has a fingerprint below 0 bytes"))
      unless (entry.payload >= 0) (Left (which <> " has a payload below 0 bytes"))
    checkTiers others entry =
      unless (all (\other -> other.name /= entry.name || sameLayout entry other) others) $
        Left ("the two tiers of the index " <> BC.unpack entry.name <> " differ in payload or seeded")
    sameLayout a b = (a.payload, a.seeded) == (b.payload, b.seeded)

-- | Refuses a word that is not a name.
checkName :: String -> ByteString -> Either String ()
checkName kind word =
  unless (not (BS.null word) && BC.all nameByte word) (Left ("a " <> kind <> " has a name that is not letters, digits, - and _: " <> show word))
  where
    nameByte c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("-_" :: String)

-- | Refuses a tag whose key or value is empty or has a byte outside 0x21
-- to 0x7e.
checkTag :: (ByteString, ByteString) -> Either String ()
checkTag (key, value) =
  unless (word key && word value) (Left ("a tag has a key or a value that is not one word of the bytes 0x21 to 0x7e: " <> show key))
  where
    word bytes = not (BS.null bytes) && BS.all (\b -> b >= 0x21 && b <= 0x7e) bytes

-- | Refuses a word that is there twice.
twice :: String -> [ByteString] -> Either String ()
twice kind words' = case [dup | dup : _ : _ <- group (sort words')] of
  [] -> pure ()
  dup : _ -> Left ("the manifest has two " <> kind <> " lines " <> BC.unpack dup)

-- | A manifest from its bytes, or why they are refused ('OtherVersion'
-- for another version, 'Malformed' with the reason otherwise).
decodeManifest :: ByteString -> Either LinesFailure Manifest
decodeManifest bytes = do
  (version, values) <- case decodeLines formatName formatVersion bytes of
    Left (OtherVersion other) | other == plainVersion -> (plainVersion,) <$> decodeLines formatName plainVersion bytes
    decoded -> (formatVersion,) <$> decoded
  either (Left . Malformed) Right $ do
    manifest <- fromLines values
    unless (version == formatVersion || all (\entry -> entry.form == Plain) manifest.runs) $
      Left "the manifest has a compressed run, which its version does not have"
    pure manifest

-- | The labels that may be there once, and those that may repeat.
onceLabels, repeatLabels :: [ByteString]
onceLabels = ["generation", "seed", "keep", "step"]
repeatLabels = ["array", "slots", "index", "run", "tag"]

-- | A manifest from its lines of words.
fromLines :: [[ByteString]] -> Either String Manifest
fromLines values = do
  let labels = [label | label : _ <- values]
  case [label | label <- labels, label `notElem` onceLabels, label `notElem` repeatLabels] of
    unknown : _ -> Left ("the manifest has a line that this version does not know: " <> BC.unpack unknown)
    [] -> pure ()
  case [dup | dup : _ : _ <- group (sort labels), dup `elem` onceLabels] of
    dup : _ -> Left ("the manifest has two lines " <> BC.unpack dup)
    [] -> pure ()
  generation <- single "generation" number
  seed <- single "seed" (either (const Nothing) Just . seedFromHex)
  keep <- single "keep" number
  step <- case linesOfLabel "step" of
    [] -> pure Nothing
    line : _ -> Just <$> parse "step" line stepOf
  arrays <- mapM (\line -> parse "array" line arrayOf) (linesOfLabel "array")
  slots <- mapM (\line -> parse "slots" line slotsOf) (linesOfLabel "slots")
  indexes <- mapM (\line -> parse "index" line indexOf) (linesOfLabel "index")
  runs <- mapM (\line -> parse "run" line runOf) (linesOfLabel "run")
  tags <- mapM (\line -> parse "tag" line tagOf) (linesOfLabel "tag")
  let manifest = Manifest {generation, seed, keep, step, arrays, slots, indexes, runs, tags}
  checkManifest manifest
  pure manifest
  where
    linesOfLabel label = [rest | first : rest <- values, first == label]
    single :: ByteString -> (ByteString -> Maybe a) -> Either String a
    single label parser = case linesOfLabel label of
      [] -> Left ("the manifest has no line " <> BC.unpack label)
      [[value]] | Just parsed <- parser value -> Right parsed
      line : _ -> wrong label line
    parse :: ByteString -> [ByteString] -> ([ByteString] -> Maybe a) -> Either String a
    parse label line parser = maybe (wrong label line) Right (parser line)
    wrong label line = Left ("the manifest has a wrong " <> BC.unpack label <> " line: " <> BC.unpack (BC.unwords (label : line)))

-- | The step line: height and hash.
stepOf :: [ByteString] -> Maybe (Word32, ByteString)
stepOf [height, hash] = (,) <$> number height <*> unhex hash
stepOf _ = Nothing

-- | The array line.
arrayOf :: [ByteString] -> Maybe ArrayEntry
arrayOf [name, file, size, count] = ArrayEntry name <$> file' file <*> number size <*> number count
arrayOf _ = Nothing

-- | The slots line.
slotsOf :: [ByteString] -> Maybe SlotsEntry
slotsOf [name, file, size, "stamp", stamp, count, "bound", bound] =
  SlotsEntry name <$> file' file <*> number size <*> number stamp <*> number count <*> number bound
slotsOf _ = Nothing

-- | The index line.
indexOf :: [ByteString] -> Maybe IndexEntry
indexOf (name : tier : file : directory : bits : fingerprint : payload : count : checksum : directoryChecksum : rest) = do
  seeded <- case rest of
    [] -> Just False
    ["seeded"] -> Just True
    _ -> Nothing
  IndexEntry name <$> tierOf tier <*> file' file <*> file' directory <*> number bits <*> number fingerprint <*> number payload <*> number count <*> checksumFromHex checksum <*> checksumFromHex directoryChecksum <*> pure seeded
indexOf _ = Nothing

-- | The run line.
runOf :: [ByteString] -> Maybe RunEntry
runOf (name : tier : file : keys : size : count : checksum : keysChecksum : rest) = do
  form <- case rest of
    [] -> Just Plain
    ["zstd"] -> Just Zstd
    _ -> Nothing
  RunEntry name
    <$> tierOf tier
    <*> file' file
    <*> file' keys
    <*> number size
    <*> number count
    <*> checksumFromHex checksum
    <*> checksumFromHex keysChecksum
    <*> pure form
runOf _ = Nothing

-- | The tag line.
tagOf :: [ByteString] -> Maybe (ByteString, ByteString)
tagOf [key, value] = Just (key, value)
tagOf _ = Nothing

-- | A tier from its word.
tierOf :: ByteString -> Maybe Tier
tierOf "base" = Just Base
tierOf "recent" = Just Recent
tierOf _ = Nothing

-- | A file name from its word.
file' :: ByteString -> Maybe FileName
file' = fileName . BC.unpack

-- | Bytes as lower-case hex.
hexOf :: ByteString -> ByteString
hexOf = BC.pack . concatMap digits . BS.unpack
  where
    digits byte = [hexDigit (byte `div` 16), hexDigit (byte `mod` 16)]
    hexDigit n = "0123456789abcdef" !! fromIntegral n

-- | Bytes from lower-case hex, two digits to the byte; nothing for an
-- empty word, an odd count of digits or another digit.
unhex :: ByteString -> Maybe ByteString
unhex word
  | BS.null word || odd (BS.length word) = Nothing
  | otherwise = BS.pack <$> pairs (BC.unpack word)
  where
    pairs (high : low : rest) = (\h l r -> fromIntegral (h * 16 + l) : r) <$> digit high <*> digit low <*> pairs rest
    pairs _ = Just []
    digit c
      | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
      | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
      | otherwise = Nothing
