{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- A store of flat files for data that only grows, such as the index of a
-- chain of blocks. The data comes as a list of steps, one for each
-- block; only the newest steps are ever undone.
--
-- == Words used
--
-- [folder]: a directory that holds the whole store: the files of the
--   tables, a text file called the manifest, and @writer.lock@. One
--   process at a time opens it for writing, and it must be on a file
--   system of the computer itself.
--
-- [step]: what one block adds to the tables (@Step@): numbered by its
--   height and named by its hash (@StepId@). Steps arrive in order.
--
-- [layer]: the recent layer, the newest steps, held in memory only. A
--   'push' adds a step to it and a 'rollback' takes steps off it. Nothing
--   is written to the drive for either.
--
-- [settled]: a step is settled when it is in the files. The manifest names
--   the newest settled step ('settled'); the files hold every step up to
--   it, and the layer holds those above it.
--
-- [fold]: the work of 'maintain' that writes the oldest steps of the layer
--   to the files, once the layer holds @keep + foldEvery@ steps, so that
--   @keep@ steps stay. A reorganisation deeper than @keep@ steps cannot be
--   undone ('TooDeep'): the caller builds the store again.
--
-- [join]: the other work of 'maintain'. A table of keys has a large base
--   and a small recent tier, which each fold writes again. When the recent
--   tier passes @joinAbove@ bytes, a join merges it into a new base.
--
-- [manifest]: one small text file that names the files in use and the
--   settled step. A fold or a join commits by writing a new manifest and
--   renaming it over the old one: the rename is the only commit.
--
-- [view]: a picture of the folder that never changes: the files of one
--   manifest and one value of the layer. A push, a rollback or a fold
--   makes a new view and publishes it; a reader takes one, answers from
--   it alone and lets it go ('withView'). A fold changes how the data is
--   held, not what it says: the views before and after answer alike.
--
-- [stamp] and [bound]: the way slots are made safe to fill in place. A
--   slot is a record that is added empty and filled once, later (the
--   spender of an output). A filled slot starts with a stamp, a number
--   that grows with age. Each slots table has a bound, which only rises:
--   a view reads a slot as filled only if its stamp is below the bound of
--   the view. A fold fills slots at or above the bound of the manifest
--   before it, so until it commits no view sees its fills
--   ("Sediment.Slots").
--
-- == After a crash
--
-- Safe: everything up to the settled step. 'open' takes the folder back
-- to its manifest, which is complete whenever it exists, because it is
-- written and synced after the files it names, and renamed last. A fold
-- that was cut short is as if it never ran: its fills are set back to
-- empty (from the undo list that it wrote first), its appended records are
-- cut off, and the files that no manifest names are deleted.
--
-- Not safe, and not kept: the layer. A crash, or a close, loses the steps
-- above the settled one. The caller reads 'settled' after 'open' and pushes
-- those steps again from its own source (for a chain, the node's block
-- files). Also not covered: a folder whose files were changed by hand,
-- and a drive that loses synced writes. A file that was damaged later is
-- found only by a checksum ("Sediment.Verify"), not by 'open'. 'open'
-- refuses a folder with table files and no manifest, and changes nothing
-- in it.
--
-- == Use
--
-- A writer opens a folder ('open'), pushes one step for each block
-- ('push'), takes steps back on a reorganisation ('rollback') and calls
-- 'maintain' now and then. Readers take a view, read from it and let it
-- go ('withView'). Each table is checked by its name once ('arrayTable',
-- 'slotsTable', 'indexTable', 'runTable'), and read through what that
-- gives.
--
-- A view keeps its files open until it is let go. 'withView',
-- 'withPushed' and 'withRolledBack' do that also after an exception. The
-- view that 'current', 'push' or 'rollback' gives belongs to the caller,
-- who calls 'release' on it.
--
-- One run table, @balances@, with a key of 8 bytes. Of two values for a
-- key, the newer wins:
--
-- > import Sediment qualified as S
--
-- > schema :: S.Schema
-- > schema =
-- >   S.Schema
-- >     { S.arrays = [], S.slots = [], S.indexes = [],
-- >       S.runs = [S.RunSpec {S.name = "balances", S.keySize = 8, S.combine = \_key _older newer -> newer}]
-- >     }
--
-- > options :: S.Options
-- > options = S.Options {S.keep = 100, S.foldEvery = 144, S.joinAbove = 2 * 1024 * 1024 * 1024}
--
-- > -- A step for block @n@ that sets the value of one key.
-- > step :: Word -> ByteString -> S.Step
-- > step n value =
-- >   S.Step
-- >     { S.id = S.StepId {S.height = fromIntegral n, S.hash = "hash" <> value},
-- >       S.appended = [], S.grown = [], S.fills = [], S.bounds = [],
-- >       S.entries = [], S.records = [("balances", [("account1", value)])],
-- >       S.tags = []
-- >     }
--
-- > example :: FilePath -> IO (Maybe ByteString)
-- > example folder = do
-- >   Right store <- S.open folder schema options
-- >   Just balances <- pure (S.runTable store "balances")
-- >   _ <- S.withPushed store (step 0 "ten") (const (pure ()))
-- >   _ <- S.withPushed store (step 1 "twelve") (const (pure ()))
-- >   _ <- S.maintain store   -- folds or joins when due; here nothing is
-- >   answer <- S.withView store (\view -> S.find view balances "account1")
-- >   S.close store
-- >   pure answer   -- Just "twelve"
--
-- (The same code is compiled and run by @test\/Sediment\/ExampleSpec.hs@.)
module Sediment
  ( -- * The schema
    module Sediment.Schema,
    Options (..),

    -- * The handle
    Sediment,
    OpenFailure (..),
    open,
    close,
    settled,

    -- * Tables
    ArrayTable,
    SlotsTable,
    IndexTable,
    RunTable,
    arrayTable,
    slotsTable,
    indexTable,
    runTable,

    -- * Changes
    PushFailure (..),
    push,
    RollbackFailure (..),
    rollback,
    withPushed,
    withRolledBack,
    Maintained (..),
    FoldFailure (..),
    maintain,

    -- * Views
    View,
    withView,
    current,
    release,
    viewStep,
    count,
    slotCount,
    element,
    slot,
    candidates,
    find,
    finds,
    range,
    tag,
  )
where

import Sediment.Handle
import Sediment.Schema
import Sediment.Settle (maintain)
