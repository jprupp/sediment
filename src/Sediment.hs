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
-- A store of flat files for the data of a chain of blocks: arrays,
-- slots, hash indexes and sorted runs, with the newest steps in memory.
--
-- A writer opens a folder ('open'), pushes one step for each block
-- ('push'), takes steps back on a reorganisation ('rollback') and calls
-- 'maintain' to write the oldest steps to the files. Readers take a
-- view ('current'), read from it and let it go ('release'). A view never
-- changes: a push, a rollback or a fold publishes a new one.
--
-- Each table is checked by its name once ('arrayTable', 'slotsTable',
-- 'indexTable', 'runTable'), and read through what that gives.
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
    Maintained (..),
    FoldFailure (..),
    maintain,

    -- * Views
    View,
    current,
    release,
    viewStep,
    count,
    slotCount,
    element,
    slot,
    candidates,
    find,
    range,
    tag,
  )
where

import Sediment.Handle
import Sediment.Schema
import Sediment.Settle (maintain)
