{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Sediment.Manifest
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The manifest of a folder: a small text file that names every file of
-- the folder and gives the counts of their records. Its write is the one
-- commit of a fold and of a join: a new manifest is written beside the
-- old one and renamed over it ('Sediment.Drive.writeDurably'), so a
-- reader sees the store before the change or after it, never between.
--
-- == The format
--
-- Lines of words that spaces part, in ASCII. The first line names the
-- format and its version: @NAME VERSION@. Each line after it starts with
-- its label, and the words after the label are its values. The last line
-- is @end@, then a line feed: a manifest cut short does not end so. A
-- line holds no label twice, and no label that the version does not
-- know.
--
-- The caller chooses the name of the format, the labels and their values:
-- this module reads and writes the lines, and checks them.
module Sediment.Manifest
  ( -- * The lines
    encodeLines,
    LinesFailure (..),
    decodeLines,
    versionOf,
    checkLabels,
    lineOf,
    oneValue,

    -- * Values
    number,
    FileName,
    fileName,
    fileNameText,
    fileNameBytes,
  )
where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (sort)
import Data.Maybe (isJust)
import Text.Read (readMaybe)

-- | The bytes of a manifest: its first line, with the name of the format
-- and its version, its lines of words, and its last line.
encodeLines :: ByteString -> Int -> [[ByteString]] -> ByteString
encodeLines name version values =
  BC.unlines ([firstLine name version] <> map BC.unwords values <> [lastLine])

-- | Why the bytes of a manifest are refused.
data LinesFailure
  = -- | a manifest of this format, in another version
    OtherVersion !Int
  | -- | bytes that are not a whole manifest of this version, and why
    Malformed !String
  deriving (Eq, Show)

-- | The lines of words of a manifest from its bytes, with the name of
-- its format and its version: each line between the first and the last.
-- Refused: a manifest of another version, another first line, a manifest
-- that does not end with its last line, and an empty line.
decodeLines :: ByteString -> Int -> ByteString -> Either LinesFailure [[ByteString]]
decodeLines name version bytes = do
  case versionOf name bytes of
    Just other | other /= version -> Left (OtherVersion other)
    _ -> pure ()
  body <- case BC.lines bytes of
    first : rest | first == firstLine name version -> Right rest
    _ -> Left (Malformed "not a manifest of this version")
  values <- case reverse body of
    final : before | final == lastLine && BC.last bytes == '\n' -> Right (map BC.words (reverse before))
    _ -> Left (Malformed "the manifest is cut short")
  unless (all (not . null) values) (Left (Malformed "the manifest has an empty line"))
  pure values

-- | The version that the first line of bytes gives, when it names the
-- format: 'Nothing' for bytes that are not such a manifest.
versionOf :: ByteString -> ByteString -> Maybe Int
versionOf name bytes = case BC.words (BC.takeWhile (/= '\n') bytes) of
  [other, digits] | other == name -> number digits
  _ -> Nothing

-- | Checks the labels of the lines: each is one that the version knows,
-- and none is there twice.
checkLabels :: [ByteString] -> [[ByteString]] -> Either String ()
checkLabels known values = do
  let labels = [label | label : _ <- values]
      duplicates = [a | (a, b) <- zip (sort labels) (drop 1 (sort labels)), a == b]
  unless (all (`elem` known) labels) (Left "the manifest has a line that this version does not know")
  mapM_ (\label -> Left ("the manifest has two lines " <> BC.unpack label)) (take 1 duplicates)

-- | The values of the line of a label.
lineOf :: [[ByteString]] -> ByteString -> Either String [ByteString]
lineOf values label = maybe (Left ("the manifest has no line " <> BC.unpack label)) Right (lookup label [(l, v) | l : v <- values])

-- | The one value of the line of a label, by a parser.
oneValue :: (ByteString -> Maybe a) -> [[ByteString]] -> ByteString -> Either String a
oneValue parse values label =
  lineOf values label >>= \case
    [value] | Just parsed <- parse value -> Right parsed
    _ -> Left ("the manifest has a wrong line " <> BC.unpack label)

-- | The first line: the name of the format, and its version.
firstLine :: ByteString -> Int -> ByteString
firstLine name version = name <> " " <> BC.pack (show version)

-- | The last line.
lastLine :: ByteString
lastLine = "end"

-- | A number from its decimal digits, and nothing else: no sign, no
-- space, no 0 before other digits, and no number that its type does not
-- hold.
number :: forall a. (Integral a, Bounded a) => ByteString -> Maybe a
number digits = do
  when (BC.null digits || BC.length digits > 20 || not (BC.all isDigit digits)) Nothing
  value <- readMaybe (BC.unpack digits) :: Maybe Integer
  when (value > toInteger (maxBound :: a)) Nothing
  when (isJust (BC.stripPrefix "0" digits) && BC.length digits > 1) Nothing
  pure (fromInteger value)

-- | The name of a file in the folder of a store: letters and digits of
-- ASCII, @.@, @-@ and @_@, and neither @.@ nor @..@.
newtype FileName = FileName ByteString
  deriving (Eq, Ord, Show)

-- | A name, if it is one that a manifest can hold.
fileName :: String -> Maybe FileName
fileName name
  | null name || name `elem` [".", ".."] || not (all allowed name) = Nothing
  | otherwise = Just (FileName (BC.pack name))
  where
    allowed c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String)

-- | The name, to open the file with.
fileNameText :: FileName -> String
fileNameText (FileName name) = BC.unpack name

-- | The name, as a manifest writes it.
fileNameBytes :: FileName -> ByteString
fileNameBytes (FileName name) = name
