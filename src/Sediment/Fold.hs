-- |
-- Module      : Sediment.Fold
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- What a fold shares with any store: the recent sorted run written again
-- from the one before it, and the files that no manifest names deleted.
--
-- == The fold
--
-- A fold moves the oldest blocks of the recent layer in memory to the
-- files. It writes, in this order: its undo list ("Sediment.Slots"); the
-- records that it adds to the arrays and the slot files, past the counts
-- of the manifest ("Sediment.Array"); the slots that it fills in place;
-- the new recent tier of each run and index that its steps touch, under a new name
-- ('writeRecent'); and last the manifest, which is the one commit. Then
-- it deletes its undo list and the files that the manifest no longer
-- names ('removeUnnamed').
module Sediment.Fold
  ( writeRecent,
    removeUnnamed,
  )
where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Sediment.Drive (removeIfThere, syncFolder)
import Sediment.Run (FirstKeys, concatKeys, cutsOf, keysEnd)
import System.Directory (listDirectory)
import System.FilePath ((</>))

-- | Writes a recent sorted file from the one before it, if there was
-- one, and gives its table, or why it cannot. The file before is read by
-- parts of at least so many bytes that start at its blocks
-- ('Sediment.Run.cutsOf'), one after the other. The function is given
-- the first key of each part but the first, and gives for each part what
-- the part becomes: its bytes, and their table. The records of a key are
-- all in one part, so the table of the file is the tables of the parts,
-- one after the other ('concatKeys'), and a block starts at each part.
--
-- In haskoin-indexer, a fold went through the records one by one before,
-- in lists: 2.2 s and 33 GB of the heap for the 44 million records of
-- the 531 MB recent file of ids of mainnet after 69 days, with nothing to
-- change.
writeRecent ::
  -- | writes the next bytes of the new file
  (ByteString -> IO ()) ->
  -- | the size of a key
  Int ->
  -- | the least bytes of a part
  Int ->
  -- | the table of the file before, and what reads its next bytes, as
  -- many as it is asked or as are left
  Maybe (FirstKeys, Int -> IO ByteString) ->
  -- | what each part becomes, from the first key of each part but the
  -- first
  ([ByteString] -> [ByteString -> Either String (ByteString, FirstKeys)]) ->
  IO (Either String FirstKeys)
writeRecent write keySize partBytes before rewrite
  | length parts /= length sizes =
      pure . Left $ "the fold gave " <> show (length parts) <> " parts for the " <> show (length sizes) <> " of the file before"
  | otherwise = go [] (zip sizes parts)
  where
    parts = rewrite (map snd cuts)
    cuts = maybe [] (\(table, _) -> cutsOf table partBytes) before
    ends = map fst cuts <> [maybe 0 (keysEnd . fst) before]
    sizes = zipWith (-) ends (0 : ends)
    go tables [] = pure (concatKeys keySize (reverse tables))
    go tables ((size, part) : rest) = do
      old <- maybe (pure BS.empty) (\(_, readBytes) -> readBytes size) before
      if BS.length old /= size
        then pure (Left "the file before the fold ends before its table says")
        else case part old of
          Left why -> pure (Left why)
          Right (bytes, table) -> do
            write bytes
            -- Evaluated now: a table that is not holds the bytes of its part
            _ <- evaluate table
            go (table : tables) rest

-- | Deletes the files of a folder that a store writes and names in its
-- manifest, when neither the new manifest nor the manifest on the drive
-- names them: the recent runs of the folds before, the base runs before
-- a join, and what a fold or a join that stopped left. A file that the
-- manifest on the drive names is never deleted, nor any file when that
-- manifest cannot be read: a reader that failed to open the store after
-- a join or a fold has the manifest before, and the files that it reads
-- must stay until the next fold names the files that it keeps.
removeUnnamed ::
  FilePath ->
  -- | whether a name in the folder is one of the files that the store
  -- names in its manifests, or a temporary name of their writes
  (FilePath -> Bool) ->
  -- | the names that the manifest on the drive names, or 'Nothing' when
  -- it cannot be read
  IO (Maybe [FilePath]) ->
  -- | the names that the new manifest names
  [FilePath] ->
  IO ()
removeUnnamed folder ours onDrive named =
  onDrive
    >>= mapM_
      ( \driveNames -> do
          names <- listDirectory folder
          let kept = named <> driveNames
          forM_ [name | name <- names, ours name, name `notElem` kept] (removeIfThere . (folder </>))
          syncFolder folder
      )
