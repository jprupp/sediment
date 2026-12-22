{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Schema
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- What a folder holds, and what one step adds to it.
--
-- A folder has four kinds of tables, each named:
--
-- * __arrays__: records of one size, numbered from 0, only ever appended;
-- * __slots__: records of one size, grown empty and filled once in place;
--   the first bytes of a record are its stamp;
-- * __indexes__: a key gives the payloads stored with it;
-- * __runs__: records sorted by a key of one size, whose values the
--   user's 'combine' joins, older first.
--
-- A t'Step' is what one block adds to all of them. Its t'StepId' is the
-- height and the hash of the block. The user supplies the schema, the @combine@
-- functions and the steps; the library knows nothing else of the data.
module Sediment.Schema
  ( -- * Names
    Name,

    -- * The schema
    Schema (..),
    ArraySpec (..),
    SlotSpec (..),
    IndexSpec (..),
    RunSpec (..),

    -- * Steps
    StepId (..),
    Step (..),
  )
where

import Data.ByteString (ByteString)
import Data.Word (Word32, Word64)

-- | The name of a table: ASCII letters, digits, @-@ and @_@, as the
-- manifest writes it.
type Name = ByteString

-- | Every table of a folder.
data Schema = Schema
  { arrays :: [ArraySpec],
    slots :: [SlotSpec],
    indexes :: [IndexSpec],
    runs :: [RunSpec]
  }

-- | An array: records of one size.
data ArraySpec = ArraySpec
  { name :: !Name,
    recordSize :: !Int
  }
  deriving (Eq, Show)

-- | A table of slots: records of one size, whose first @stampSize@ bytes
-- are the stamp, most significant first. A stamp of all @ff@ bytes is an
-- empty slot.
data SlotSpec = SlotSpec
  { name :: !Name,
    recordSize :: !Int,
    stampSize :: !Int
  }
  deriving (Eq, Show)

-- | A hash index: keys of one size, each with a payload of one size. A
-- lookup gives candidates, which the caller confirms.
data IndexSpec = IndexSpec
  { name :: !Name,
    keySize :: !Int,
    -- | the fewest bytes of the fingerprint kept in a bucket. A small index
    -- keeps more, to grow ("Sediment.HashIndex").
    fingerprint :: !Int,
    payload :: !Int,
    -- | whether keys go through the folder's seeded hash first
    seeded :: !Bool
  }
  deriving (Eq, Show)

-- | A sorted run: keys of one size, values of any size.
data RunSpec = RunSpec
  { name :: !Name,
    keySize :: !Int,
    -- | the key, the older value, the newer value: the two as one. An
    -- empty value means the key is gone. It must be associative, so that
    -- any grouping of the values of a key gives the same value. A read
    -- combines the values of a key from an empty value, older first: a
    -- key that is not there is one that is gone, and a join drops the
    -- keys that are gone.
    combine :: ByteString -> ByteString -> ByteString -> ByteString
  }

-- | A step: the height and the hash of the block that it adds.
data StepId = StepId
  { height :: !Word32,
    hash :: !ByteString
  }
  deriving (Eq, Ord, Show)

-- | What one step adds to the tables. A name may come more than once in a
-- list; its items are then taken in the order of the list.
data Step = Step
  { id :: !StepId,
    -- | array records, whole records one after the other
    appended :: [(Name, ByteString)],
    -- | new empty slots at the end of a slots table
    grown :: [(Name, Word64)],
    -- | slots filled: the number of the slot and its whole record
    fills :: [(Name, [(Word64, ByteString)])],
    -- | the bound of each slots table after the step
    bounds :: [(Name, Word64)],
    -- | index entries: whole key, payload
    entries :: [(Name, [(ByteString, ByteString)])],
    -- | run records: key, value; an empty value is a deletion
    records :: [(Name, [(ByteString, ByteString)])],
    -- | what the user keeps with the folder, by key; the newest wins
    tags :: [(ByteString, ByteString)]
  }
  deriving (Eq, Show)
