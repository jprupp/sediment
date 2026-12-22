{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Sediment.Names
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The names of the files of a sediment folder, in one place, for the
-- handle (module Sediment), the fold and the first build ("Sediment.Build").
--
-- @
-- manifest              the manifest ("Sediment.Manifest.Typed")
-- writer.lock           the lock of the one writer
-- undo                  the undo list of a fold
-- NAME.arr              an array
-- NAME.slt              a table of slots
-- NAME.G.idx NAME.G.dir a hash index and its directory, of generation G
-- NAME.G.run NAME.G.keys a sorted run and its table of first keys, of generation G
-- @
--
-- Arrays and slots keep one file for the life of the folder: a fold
-- appends to them and fills them in place. Indexes and runs are written
-- again by a fold or a join, so their names carry the generation of the
-- manifest that first named them. The first build writes generation 0.
module Sediment.Names
  ( -- * The files of the folder
    manifestName,
    lockName,
    undoName,

    -- * The files of the tables
    arrayFile,
    slotsFile,
    indexFiles,
    runFiles,

    -- * The files that a folder may delete
    isOurs,

    -- * A folder with no manifest
    tablesOf,
  )
where

import Control.Monad (filterM)
import Data.ByteString.Char8 qualified as BC
import Data.List (sort)
import Data.Word (Word64)
import Sediment.Manifest (FileName, fileName)
import Sediment.Schema (Name)
import System.Directory (getFileSize, listDirectory)
import System.FilePath (takeExtension, (</>))

-- | The name of the manifest in a folder.
manifestName :: FilePath
manifestName = "manifest"

-- | The name of the lock of the writer in a folder.
lockName :: FilePath
lockName = "writer.lock"

-- | The name of the undo list of a fold in a folder.
undoName :: FilePath
undoName = "undo"

-- | The file of an array: @NAME.arr@.
arrayFile :: Name -> Either String FileName
arrayFile name = named name ".arr"

-- | The file of a table of slots: @NAME.slt@.
slotsFile :: Name -> Either String FileName
slotsFile name = named name ".slt"

-- | The index file and the directory of a hash index of a generation:
-- @NAME.G.idx@ and @NAME.G.dir@.
indexFiles :: Name -> Word64 -> Either String (FileName, FileName)
indexFiles name generation = (,) <$> named name (dot generation <> ".idx") <*> named name (dot generation <> ".dir")

-- | The file and the table of first keys of a sorted run of a
-- generation: @NAME.G.run@ and @NAME.G.keys@.
runFiles :: Name -> Word64 -> Either String (FileName, FileName)
runFiles name generation = (,) <$> named name (dot generation <> ".run") <*> named name (dot generation <> ".keys")

-- | Whether a name in a folder is one of the files of its tables, or a
-- temporary name of a durable write ('Sediment.Drive.writeDurably'):
-- the files that may be deleted when no manifest names them.
isOurs :: FilePath -> Bool
isOurs name = takeExtension name `elem` [".arr", ".slt", ".idx", ".dir", ".run", ".keys", ".new"]

-- | The names of the files in a folder that hold records of tables, for a
-- folder with no manifest: what is there may be a store whose manifest is
-- lost, or a build that stopped, and nothing says what it is, so the
-- caller refuses the folder. The files that 'Sediment.Handle.open' makes
-- before its first manifest hold no record: a crash there leaves empty
-- files, directories of no bucket and @manifest.new@, which do not count.
tablesOf :: FilePath -> IO [FilePath]
tablesOf folder = do
  names <- listDirectory folder
  sort <$> filterM (\name -> (> 0) <$> getFileSize (folder </> name)) (filter holdsRecords names)
  where
    holdsRecords name = isOurs name && takeExtension name /= ".dir" && name /= manifestName <> ".new"

-- | A generation as the part of a name: @.G@.
dot :: Word64 -> String
dot generation = "." <> show generation

-- | The file of a name and a suffix, or why there is none.
named :: Name -> String -> Either String FileName
named name suffix = maybe (Left ("no file can be named after the table " <> show name)) Right (fileName (BC.unpack name <> suffix))
