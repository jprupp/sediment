{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Join
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The two tiers of a sorted run, and what the join of the two into a
-- new base needs.
--
-- == The problem
--
-- Each fold writes the recent run of a table again, whole: it holds all
-- the blocks since the last base, and a fold takes longer each day. A
-- new base that holds the base and the recent run makes the recent run
-- empty again. It must be written beside the readers, which go on
-- reading the two tiers before it.
--
-- == The design
--
-- The join cuts both tiers at the same keys ('placesOf'), so that each
-- part of the new base is the merge of a part of the base and the part
-- of the recent run with the same keys ('spans', 'readSpan'). The parts
-- may be merged in several threads, each writing its part at its place
-- in the new file ('writeBytes'): the place of a part is the sum of the
-- places of its two halves. This is for the runs of a store with a join
-- of its own, as haskoin-indexer, whose blocks are not compressed.
-- Sediment's own join ("Sediment.Settle") reads and writes the runs of a
-- folder ("Sediment.Blocks"). A file that does not hold
-- what a join reads ends the join with a t'Defect'.
module Sediment.Join
  ( -- * The tiers of a kind
    Sorted (..),
    SortedPair (..),

    -- * The parts of a join
    placesOf,
    spans,
    readSpan,
    writeBytes,

    -- * Failures
    Defect (..),
    orDefect,
  )
where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign.Ptr (castPtr)
import Sediment.Drive (writeAt)
import Sediment.File (File (..))
import Sediment.Run (FirstKeys, Span (..), blockOf, bytesBelow, keysEnd)
import System.Posix.Types (Fd)

-- | A sorted run of a store: its table of first keys, in memory, and
-- its records, on disk.
data Sorted = Sorted
  { keys :: !FirstKeys,
    file :: !(File IO)
  }

-- | The sorted runs of one table: the large base, which a first build or
-- a join writes, and the recent run, which each fold writes again with
-- the blocks of the folds since the base. A lookup reads both, the
-- recent run first: its records are the newer ones.
data SortedPair = SortedPair
  { base :: !Sorted,
    -- | 'Nothing' before the first fold
    recent :: !(Maybe Sorted)
  }

-- | A file of a store that does not hold what a join reads: the reason.
-- Thrown in a join, and given as its failure.
newtype Defect = Defect String
  deriving (Show)

instance Exception Defect

-- | Where the records of keys start in a sorted run, or would start,
-- after 0 and before the end of the file: the bounds of the parts that
-- the keys cut. The keys are in order. A table without a recent run has
-- none: every bound is 0. The function gives the size of the record at
-- an offset of a block, as 'Sediment.Run.bytesBelow' needs it.
placesOf :: Int -> (ByteString -> Int -> Int) -> Maybe Sorted -> [ByteString] -> IO [Int]
placesOf keySize sizeAt sorted keys = case sorted of
  Nothing -> pure (replicate (length keys + 2) 0)
  Just file -> do
    places <- mapM (placeOf file) keys
    pure (0 : places <> [keysEnd file.keys])
  where
    placeOf file key = case blockOf file.keys key of
      Nothing -> pure 0
      Just block -> do
        bytes <- readSpan (Just file) block
        (block.offset +) <$> orDefect "a block of a sorted file" (bytesBelow keySize sizeAt key bytes)

-- | The parts between bounds.
spans :: [Int] -> [Span]
spans places = zipWith (\from to -> Span {offset = from, size = to - from}) places (drop 1 places)

-- | The bytes of a part of a sorted run: none for a table without a
-- recent run. A file that ends before the part is a t'Defect'.
readSpan :: Maybe Sorted -> Span -> IO ByteString
readSpan Nothing _ = pure BS.empty
readSpan (Just sorted) part = do
  bytes <- sorted.file.range part.offset part.size
  unless (BS.length bytes == part.size) $
    throwIO (Defect ("a sorted file ends before byte " <> show (part.offset + part.size)))
  pure bytes

-- | Writes bytes at a place of a file, whose path names it in errors.
writeBytes :: FilePath -> Fd -> Int -> ByteString -> IO ()
writeBytes output descriptor at bytes = unsafeUseAsCStringLen bytes (\(pointer, size) -> writeAt output descriptor at (castPtr pointer) size)

-- | A value, or its failure as a t'Defect' of what is named.
orDefect :: String -> Either String a -> IO a
orDefect what = either (\why -> throwIO (Defect (what <> ": " <> why))) pure
