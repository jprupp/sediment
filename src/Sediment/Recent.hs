{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Sediment.Recent
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The recent layer: the steps above the settled ones, in memory, as one
-- immutable value.
--
-- == The problem
--
-- The newest blocks can still leave the chain, so they stay out of the
-- files until a fold. The layer holds from 100 to 116 of them, about
-- 2.3 MB each on mainnet, and answers what the files answer for theirs:
-- the records appended to an array, the slots grown and filled, the
-- payloads of an index key, and the value of a run key. Each block gives
-- a new value, and a request keeps the value it started with, so a value
-- must cost little to make and nothing to keep.
--
-- == The design
--
-- The layer is a list of __segments__. A segment covers consecutive
-- steps. For each keyed table it holds one byte string of records sorted
-- by key, then by step, and a table of where each record ends. Each
-- record carries the height of its step, so nothing is combined in
-- memory: a read combines the few records of its key with the run's
-- @combine@, older first.
--
-- A push makes a segment of its one step, then merges the two newest
-- segments while the newer covers at least as many steps as the older.
-- That holds the merges of two segments of equal size, as in a binary
-- counter, and also folds in the odd sizes that a rollback or a
-- take-oldest leaves. Values of neighbouring steps share every segment
-- but the newest few.
--
-- __The bound.__ Newest first, every segment but the oldest covers fewer
-- steps than the one below it. A push keeps this: @settle@ merges the
-- two newest until the newest is the smaller, and leaves the older pairs
-- alone. A rollback drops the newest segments and shrinks the one left
-- newest, which stays smaller than the one below it. A take-oldest drops
-- the oldest segments and shrinks the one left oldest, which the rule
-- leaves free. So the newest @k - 1@ of @k@ segments cover distinct
-- counts, at least @1 + 2 + ... + (k - 1)@ steps, and the oldest at
-- least one: @k@ segments hold at least @1 + k(k-1)\/2@ steps. 116 steps
-- are at most 15 segments; with pushes alone the sizes are a binary
-- counter's, at most 7.
--
-- 'rollback' drops the segments above its target and filters the one
-- that straddles it; 'takeOldest' takes the oldest steps the same way,
-- with what a fold writes for them. Array records are not keyed: a
-- segment holds them one after the other, from the number of its first.
--
-- A string and a storable vector hold no pointer for the garbage
-- collector to follow. A persistent map was not chosen: its pointers on
-- the heap make every collection slower. Nor one merged array for each
-- value: each step would copy the whole layer.
--
-- The layer stands on a t'Floor': the step and the counts of the files
-- beneath it. Numbers of records and slots are those of the whole table,
-- files included. The handle reads the files for what is below the
-- floor and combines it with what the layer gives.
module Sediment.Recent
  ( -- * The layer
    Recent,
    Floor (..),
    empty,
    floorOf,
    top,
    held,
    stepIds,
    segmentSizes,
    layerBytes,

    -- * Changes
    PushFailure (..),
    push,
    RollbackFailure (..),
    rollback,
    Taken (..),
    takeOldest,

    -- * Reads
    arrayCount,
    elements,
    slotCount,
    slotBound,
    SlotRead (..),
    slot,
    candidates,
    find,
    range,
    tag,
  )
where

import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString, toLazyByteString, word32BE, word64BE)
import Data.ByteString.Internal (createAndTrim')
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeDrop, unsafeTake, unsafeUseAsCString)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe, maybeToList)
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as VSM
import Data.Word (Word32, Word64)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Sediment.Key (compareAt, firstRecordWhere)
import Sediment.Key.Unchecked (SoughtKey (..), soughtKey, word64At)
import Sediment.Schema
import Sediment.Slots (SlotShape (recordSize), emptyStamp, slotShape, stampOf)
import System.IO.Unsafe (unsafePerformIO)

-- | The step and the counts of the files beneath the layer.
data Floor = Floor
  { -- | the settled step, if any: 'Nothing' for a folder with no step
    step :: !(Maybe StepId),
    -- | the records of each array
    counts :: !(Map Name Word64),
    -- | the slots of each slots table
    slotCounts :: !(Map Name Word64),
    -- | the bound of each slots table
    bounds :: !(Map Name Word64)
  }
  deriving (Eq, Show)

-- | The layer: an immutable value.
data Recent = Recent
  { shape :: !Shape,
    below :: !Floor,
    -- | newest first
    segments :: ![Segment],
    -- | the keyed records of the segments by the name of their table, so
    -- that a read looks its name up once, not once for each segment
    tables :: !Tables
  }

-- | The tables with a record of each slots table, index and run, newest
-- first. Every map has every name of its kind.
data Tables = Tables
  { fills :: !(Map Name [Table]),
    entries :: !(Map Name [Table]),
    records :: !(Map Name [Table])
  }

-- | A layer of these segments, newest first, on this floor. Its segments
-- are made when it is: whoever publishes a layer evaluates it first, so
-- that no reader pays for a merge or a bucket table.
layerOf :: Shape -> Floor -> [Segment] -> Recent
layerOf shape below segments = foldr seq Recent {shape, below, segments, tables = Tables {fills, entries, records}} segments
  where
    fills = Map.mapWithKey (\name _ -> filled "slots table" name (map (.fills) segments)) shape.slots
    entries = Map.mapWithKey (\name _ -> filled "index" name (map (.entries) segments)) shape.indexes
    records = Map.mapWithKey (\name _ -> filled "run" name (map (.records) segments)) shape.runs
    filled what name = filter ((> 0) . tableSize) . map (\kind -> known what kind name)

-- | The sizes of the schema, by name.
data Shape = Shape
  { arrays :: !(Map Name Int),
    slots :: !(Map Name SlotShape),
    -- | key size, payload size
    indexes :: !(Map Name (Int, Int)),
    runs :: !(Map Name RunSpec)
  }

-- | What one step of a segment adds, beside its keyed records. Every map
-- of counts has every name of its kind.
data StepInfo = StepInfo
  { id :: !StepId,
    -- | records appended to each array
    appended :: !(Map Name Word64),
    -- | slots grown in each slots table
    grown :: !(Map Name Word64),
    bounds :: !(Map Name Word64),
    tags :: !(Map ByteString ByteString)
  }

-- | Consecutive steps. Every map has every name of its kind.
data Segment = Segment
  { -- | oldest first
    infos :: !(NonEmpty StepInfo),
    arrays :: !(Map Name ArrayPart),
    -- | slots grown in all its steps
    grown :: !(Map Name Word64),
    -- | the newest bound of each slots table that its steps give
    bounds :: !(Map Name Word64),
    -- | the newest value of each tag that its steps give
    tags :: !(Map ByteString ByteString),
    -- | keys of 8 bytes, the number of the slot
    fills :: !(Map Name Table),
    entries :: !(Map Name Table),
    records :: !(Map Name Table)
  }

-- | The records that a segment appends to an array.
data ArrayPart = ArrayPart
  { -- | the number of the first
    start :: !Word64,
    bytes :: !ByteString
  }

-- | Keyed records sorted by key, then by step: each is its key, the
-- height of its step in 4 bytes, most significant first, and its value.
data Table = Table
  { keySize :: !Int,
    bytes :: !ByteString,
    -- | where each record ends
    ends :: !(VS.Vector Int),
    -- | none for few records, or keys of less than 8 bytes: a search by
    -- halves then starts from all the records
    index :: !(Maybe Buckets)
  }

-- | Where to look for a key in a table: the span from the first 8 bytes of
-- its first key to those of its last, as numbers, cut into equal buckets,
-- two to four records in each when the keys are spread evenly, as hashed
-- keys are. Two bytes or less for each record.
data Buckets = Buckets
  { first :: !Word64,
    final :: !Word64,
    -- | a bucket is 2 to this power wide
    width :: !Int,
    -- | the rank of the first record in each bucket or after it, then the
    -- count of records
    ranks :: !(VS.Vector Word32)
  }

-- | A record of a table: slices of its bytes.
data Rec = Rec
  { key :: !ByteString,
    height :: !Word32,
    value :: !ByteString
  }

-- | A layer with no step on a floor. The floor has a count for each
-- array and a count and a bound for each slots table of the schema, and
-- no other. A schema with a name twice in a kind, or a size below 1
-- (below 0 for a payload), or a stamp that does not fit its slot, is
-- refused too.
empty :: Schema -> Floor -> Either String Recent
empty schema below = do
  shape <- shapeOf schema
  sameNames "counts of arrays" shape.arrays below.counts
  sameNames "counts of slots" shape.slots below.slotCounts
  sameNames "bounds of slots" shape.slots below.bounds
  pure (layerOf shape below [])
  where
    sameNames :: String -> Map Name a -> Map Name b -> Either String ()
    sameNames what wanted given =
      unless (Map.keys wanted == Map.keys given) $
        Left ("the floor has " <> what <> " for " <> show (Map.keys given) <> ", and the schema names " <> show (Map.keys wanted))

shapeOf :: Schema -> Either String Shape
shapeOf schema = do
  arrays <- named "array" [(a.name, a.recordSize) | a <- schema.arrays] (\size -> size >= 1)
  slotShapes <- forM schema.slots $ \s ->
    either (Left . (("the slots " <> show s.name <> ": ") <>)) (Right . (,) s.name) (slotShape s.recordSize s.stampSize)
  slots <- named "slots table" slotShapes (const True)
  indexes <- named "index" [(i.name, (i.keySize, i.payload)) | i <- schema.indexes] (\(keySize, payload) -> keySize >= 1 && payload >= 0)
  runs <- named "run" [(r.name, r) | r <- schema.runs] (\r -> r.keySize >= 1)
  pure Shape {arrays, slots, indexes, runs}
  where
    named :: String -> [(Name, a)] -> (a -> Bool) -> Either String (Map Name a)
    named what pairs fits = do
      let names = map fst pairs
      unless (length (List.nub names) == length names) $
        Left ("the schema names a " <> what <> " twice: " <> show names)
      case [name | (name, a) <- pairs, not (fits a)] of
        [] -> pure (Map.fromList pairs)
        name : _ -> Left ("the " <> what <> " " <> show name <> " has a size out of range")

-- | The floor of the layer.
floorOf :: Recent -> Floor
floorOf recent = recent.below

-- | The newest step: of the layer, or the settled one when the layer is
-- empty.
top :: Recent -> Maybe StepId
top recent = case recent.segments of
  newest : _ -> Just (NE.last newest.infos).id
  [] -> recent.below.step

-- | How many steps the layer holds.
held :: Recent -> Int
held recent = sum (map segmentSize recent.segments)

-- | The steps of the layer, oldest first.
stepIds :: Recent -> [StepId]
stepIds recent = concatMap (map (\info -> info.id) . NE.toList . (.infos)) (reverse recent.segments)

-- | The steps that each segment covers, oldest first.
segmentSizes :: Recent -> [Int]
segmentSizes recent = reverse (map segmentSize recent.segments)

-- | The bytes that the records of the layer take, with their tables of
-- ends and of buckets.
layerBytes :: Recent -> Int
layerBytes recent = sum (map segmentBytes recent.segments)
  where
    segmentBytes segment =
      sum (map (\part -> BS.length part.bytes) (Map.elems segment.arrays))
        + sum (map tableBytes (Map.elems segment.fills <> Map.elems segment.entries <> Map.elems segment.records))
    tableBytes table = BS.length table.bytes + 8 * VS.length table.ends + maybe 0 (\buckets -> 4 * VS.length buckets.ranks) table.index

segmentSize :: Segment -> Int
segmentSize segment = NE.length segment.infos

firstHeight :: Segment -> Word32
firstHeight segment = (NE.head segment.infos).id.height

lastHeight :: Segment -> Word32
lastHeight segment = (NE.last segment.infos).id.height

-- | Why a step was refused.
data PushFailure
  = -- | the height that the next step must have, and the step given
    NotNext !Word32 !StepId
  | -- | a step that does not fit the schema: an unknown name, a record of
    -- the wrong size, a fill of a slot that does not exist or with a
    -- stamp that its bounds do not allow, or a bound that falls
    Malformed !String
  deriving (Eq, Show)

-- | The layer with one more step on top. Its height is one above 'top',
-- or 0 when there is no step at all. Its records fit the schema: whole
-- array records, fills of slots that exist once it has grown its own,
-- and keys and payloads of their sizes. A bound never falls. A slots
-- table that the step grows or fills has one bound in the step, and each
-- fill has a stamp from the bound before the step up to, and not at, the
-- step's, and is not the empty stamp: a fold relies on it to take back a
-- fill that did not commit ("Sediment.Slots").
push :: Step -> Recent -> Either PushFailure Recent
push step recent = do
  let expected = case top recent of
        Just newest -> newest.height + 1
        Nothing -> 0
  when (step.id.height /= expected) $ Left (NotNext expected step.id)
  segment <- either (Left . Malformed) Right (stepSegment recent step)
  pure (layerOf recent.shape recent.below (settle (segment : recent.segments)))

-- | Merges the two newest segments while the newer covers at least as
-- many steps as the older.
settle :: [Segment] -> [Segment]
settle (newer : older : rest)
  | segmentSize newer >= segmentSize older = settle (mergeSegments older newer : rest)
settle segments = segments

-- | The segment of one step.
stepSegment :: Recent -> Step -> Either String Segment
stepSegment recent step = do
  knownNames "an array" recent.shape.arrays (map fst step.appended)
  knownNames "a slots table" recent.shape.slots (map fst step.grown)
  knownNames "a slots table" recent.shape.slots (map fst step.fills)
  knownNames "a slots table" recent.shape.slots (map fst step.bounds)
  knownNames "an index" recent.shape.indexes (map fst step.entries)
  knownNames "a run" recent.shape.runs (map fst step.records)
  arrays <- Map.traverseWithKey arrayOf recent.shape.arrays
  let grown = Map.mapWithKey (\name _ -> sum [count | (other, count) <- step.grown, other == name]) recent.shape.slots
  fills <- Map.traverseWithKey (fillsOf grown) recent.shape.slots
  entries <- Map.traverseWithKey entriesOf recent.shape.indexes
  records <- Map.traverseWithKey recordsOf recent.shape.runs
  let bounds = Map.fromList step.bounds
      tags = Map.fromList step.tags
      info =
        StepInfo
          { id = step.id,
            appended = Map.mapWithKey (\name part -> partCount recent.shape name part) arrays,
            grown,
            bounds,
            tags
          }
  pure Segment {infos = info :| [], arrays, grown, bounds, tags, fills, entries, records}
  where
    height = step.id.height
    arrayOf name size = do
      let bytes = BS.concat [more | (other, more) <- step.appended, other == name]
      unless (BS.length bytes `mod` size == 0) $
        Left ("the records of the array " <> show name <> " are " <> show (BS.length bytes) <> " bytes, not whole records of " <> show size)
      pure ArrayPart {start = arrayCount recent name, bytes}
    fillsOf grown name shape = do
      let size = shape.recordSize
          end = slotCount recent name + known "slots table" grown name
          given = concat [more | (other, more) <- step.fills, other == name]
      case [n | (n, bytes) <- given, n >= end || BS.length bytes /= size] of
        [] -> pure ()
        n : _ -> Left ("the fill of slot " <> show n <> " of " <> show name <> " is out of its " <> show end <> " slots or not of " <> show size <> " bytes")
      boundsFit name shape (known "slots table" grown name) given
      pure (sortedTable 8 [Rec {key = word64Bytes n, height, value = bytes} | (n, bytes) <- given])
    -- The bound of the step, and the stamps of its fills between the
    -- bound before and it. Found here, where the cause is still known: a
    -- fold would refuse them many steps later.
    boundsFit name shape added given = either (Left . (("the slots " <> show name <> ": ") <>)) Right $ do
      let was = slotBound recent name
          none = emptyStamp shape
      case [bound | (other, bound) <- step.bounds, other == name] of
        [] -> unless (null given && added == 0) (Left "the step grows or fills them and gives no bound")
        [bound] -> do
          when (bound < was) . Left $ "the bound falls from " <> show was <> " to " <> show bound
          forM_ given $ \(n, bytes) -> do
            let stamp = stampOf shape bytes
            when (stamp == none) . Left $ "slot " <> show n <> " is filled with the empty stamp, " <> show stamp
            when (stamp < was || stamp >= bound) . Left $
              "slot " <> show n <> " is filled with the stamp " <> show stamp <> ", not one from the bound before, " <> show was <> ", up to the step's, " <> show bound
        _ -> Left "the step gives more than one bound"
    entriesOf name (keySize, payload) = do
      let given = concat [more | (other, more) <- step.entries, other == name]
      unless (all (\(key, value) -> BS.length key == keySize && BS.length value == payload) given) $
        Left ("an entry of the index " <> show name <> " has no key of " <> show keySize <> " bytes or no payload of " <> show payload)
      pure (sortedTable keySize [Rec {key, height, value} | (key, value) <- given])
    recordsOf name spec = do
      let given = concat [more | (other, more) <- step.records, other == name]
      unless (all (\(key, _) -> BS.length key == spec.keySize) given) $
        Left ("a record of the run " <> show name <> " has no key of " <> show spec.keySize <> " bytes")
      pure (sortedTable spec.keySize [Rec {key, height, value} | (key, value) <- given])

knownNames :: String -> Map Name a -> [Name] -> Either String ()
knownNames what tables names = case filter (`Map.notMember` tables) names of
  [] -> Right ()
  name : _ -> Left ("the step names " <> what <> " " <> show name <> " that the schema does not have")

partCount :: Shape -> Name -> ArrayPart -> Word64
partCount shape name part = fromIntegral (BS.length part.bytes `div` known "array" shape.arrays name)

-- | One segment of an older and a newer one, next to each other.
mergeSegments :: Segment -> Segment -> Segment
mergeSegments older newer =
  Segment
    { infos = older.infos <> newer.infos,
      arrays = Map.intersectionWith (\a b -> ArrayPart {start = a.start, bytes = a.bytes <> b.bytes}) older.arrays newer.arrays,
      grown = Map.unionWith (+) older.grown newer.grown,
      bounds = Map.union newer.bounds older.bounds,
      tags = Map.union newer.tags older.tags,
      fills = Map.intersectionWith mergeTables older.fills newer.fills,
      entries = Map.intersectionWith mergeTables older.entries newer.entries,
      records = Map.intersectionWith mergeTables older.records newer.records
    }

-- | The steps of a segment at or below a height, and those above it.
splitSegment :: Shape -> Word32 -> Segment -> (Maybe Segment, Maybe Segment)
splitSegment shape height segment
  | lastHeight segment <= height = (Just segment, Nothing)
  | firstHeight segment > height = (Nothing, Just segment)
  | otherwise = (part (<= height) lowInfos lowCounts (Map.map (const 0) lowCounts), part (> height) highInfos highCounts lowCounts)
  where
    (lowInfos, highInfos) = NE.span (\info -> info.id.height <= height) segment.infos
    lowCounts = Map.unionsWith (+) (map (.appended) lowInfos)
    highCounts = Map.unionsWith (+) (map (.appended) highInfos)
    part keep infoList counts skips = do
      infos <- NE.nonEmpty infoList
      pure
        Segment
          { infos,
            arrays = Map.mapWithKey (cutPart counts skips) segment.arrays,
            grown = Map.unionsWith (+) (map (.grown) infoList),
            bounds = Map.unions (reverse (map (.bounds) infoList)),
            tags = Map.unions (reverse (map (.tags) infoList)),
            fills = Map.map (filterTable keep) segment.fills,
            entries = Map.map (filterTable keep) segment.entries,
            records = Map.map (filterTable keep) segment.records
          }
    cutPart counts skips name whole =
      let size = known "array" shape.arrays name
          skipped = known "array" skips name
          taken = known "array" counts name
       in ArrayPart
            { start = whole.start + skipped,
              bytes = BS.take (fromIntegral taken * size) (BS.drop (fromIntegral skipped * size) whole.bytes)
            }

-- | Why a rollback was refused.
data RollbackFailure
  = -- | the target is below the settled step, the first given: a fold
    -- has written the steps above it
    TooDeep !StepId !StepId
  | -- | the target is neither the settled step nor a step of the layer
    -- (above the newest, or another hash at a height)
    NotHeld !StepId
  deriving (Eq, Show)

-- | The layer with the steps above a target dropped. The target is a
-- step of the layer or the settled step, with its hash. Memory only.
rollback :: StepId -> Recent -> Either RollbackFailure Recent
rollback target recent = case stepAt target.height recent of
  Just stepId
    | stepId == target -> Right (layerOf recent.shape recent.below (dropAbove recent.shape target.height recent.segments))
    | otherwise -> Left (NotHeld target)
  Nothing -> case recent.below.step of
    Just settled
      | settled == target -> Right (layerOf recent.shape recent.below [])
      | target.height < settled.height -> Left (TooDeep settled target)
    _ -> Left (NotHeld target)

-- | The step of the layer at a height.
stepAt :: Word32 -> Recent -> Maybe StepId
stepAt height recent = case filter (\s -> firstHeight s <= height && height <= lastHeight s) recent.segments of
  segment : _ -> case drop (fromIntegral (height - firstHeight segment)) (NE.toList segment.infos) of
    info : _ -> Just info.id
    [] -> Nothing
  [] -> Nothing

-- | Segments, newest first, with the steps above a height dropped.
dropAbove :: Shape -> Word32 -> [Segment] -> [Segment]
dropAbove _ _ [] = []
dropAbove shape height (segment : older)
  | firstHeight segment > height = dropAbove shape height older
  | otherwise = maybeToList (fst (splitSegment shape height segment)) <> older

-- | What a fold of the oldest steps must write: every map has every name
-- of its kind, and lists are in key order.
data Taken = Taken
  { -- | the floor before
    from :: !Floor,
    -- | the floor after: the counts and bounds that the files then have,
    -- and the newest step taken
    to :: !Floor,
    -- | the steps taken, oldest first
    steps :: ![StepId],
    -- | the records appended to each array, from its count in 'from'
    appended :: !(Map Name ByteString),
    -- | the slots filled, each once with its newest record
    fills :: !(Map Name [(Word64, ByteString)]),
    -- | the entries of each index; those of one key oldest first
    entries :: !(Map Name [(ByteString, ByteString)]),
    -- | the records of each run, combined for each key; an empty value
    -- is a deletion, which the files must keep
    records :: !(Map Name [(ByteString, ByteString)]),
    -- | the newest value of each tag that the steps give
    tags :: !(Map ByteString ByteString)
  }
  deriving (Eq, Show)

-- | The oldest steps out of the layer, for a fold: what the fold must
-- write, and the layer on its new floor. 'Nothing' when the count is
-- below 1 or above 'held'.
takeOldest :: Int -> Recent -> Maybe (Taken, Recent)
takeOldest count recent
  | count < 1 || count > held recent = Nothing
  | otherwise = do
      oldest <- case reverse recent.segments of
        segment : _ -> Just segment
        [] -> Nothing
      let cut = firstHeight oldest + fromIntegral count - 1
          pieces = map (splitSegment recent.shape cut) (reverse recent.segments)
      lowers <- NE.nonEmpty (mapMaybe fst pieces)
      let taken = takenOf recent (List.foldl' mergeSegments (NE.head lowers) (NE.tail lowers))
      pure (taken, layerOf recent.shape taken.to (reverse (mapMaybe snd pieces)))

takenOf :: Recent -> Segment -> Taken
takenOf recent segment =
  Taken
    { from,
      to =
        Floor
          { step = Just (NE.last segment.infos).id,
            counts = Map.unionWith (+) from.counts (Map.mapWithKey (partCount recent.shape) segment.arrays),
            slotCounts = Map.unionWith (+) from.slotCounts segment.grown,
            bounds = Map.union segment.bounds from.bounds
          },
      steps = map (\info -> info.id) (NE.toList segment.infos),
      appended = Map.map (\part -> part.bytes) segment.arrays,
      fills = Map.map (map (\(key, value) -> (word64Of key, value)) . combineGroups (\_ _ newer -> newer) . allRecords) segment.fills,
      entries = Map.map (map (\r -> (r.key, r.value)) . allRecords) segment.entries,
      records = Map.mapWithKey (\name table -> combineGroups (runOf recent name).combine (allRecords table)) segment.records,
      tags = segment.tags
    }
  where
    from = recent.below

-- | The records of each array: the files' and the layer's.
arrayCount :: Recent -> Name -> Word64
arrayCount recent name = case recent.segments of
  newest : _ ->
    let part = known "array" newest.arrays name
     in part.start + partCount recent.shape name part
  [] -> known "array" recent.below.counts name

-- | The bytes of the records from a number, at most so many, that are in
-- the layer: those numbered from the floor's count up to 'arrayCount'.
-- Records below the floor's count are left out; the files have them.
elements :: Recent -> Name -> Word64 -> Int -> ByteString
elements recent name from count = BS.concat (map slice (reverse recent.segments))
  where
    size = known "array" recent.shape.arrays name
    end = from + fromIntegral (max 0 count)
    slice segment =
      let part = known "array" segment.arrays name
          low = max from part.start
          high = min end (part.start + partCount recent.shape name part)
       in if low >= high
            then BS.empty
            else BS.take (fromIntegral (high - low) * size) (BS.drop (fromIntegral (low - part.start) * size) part.bytes)

-- | The slots of a slots table: the files' and those the layer grew.
slotCount :: Recent -> Name -> Word64
slotCount recent name =
  known "slots table" recent.below.slotCounts name
    + sum (map (\segment -> known "slots table" segment.grown name) recent.segments)

-- | The newest bound of a slots table: of the layer's steps, or the
-- floor's.
slotBound :: Recent -> Name -> Word64
slotBound recent name = case mapMaybe (\segment -> Map.lookup name segment.bounds) recent.segments of
  bound : _ -> bound
  [] -> known "slots table" recent.below.bounds name

-- | What the layer says of a slot.
data SlotRead
  = -- | a step of the layer filled it: its newest record
    Filled !ByteString
  | -- | the layer grew it and no step filled it
    Unfilled
  | -- | it is in the files and no step filled it: read it there, with
    -- the floor's bound
    InFiles
  | -- | at or above 'slotCount'
    Beyond
  deriving (Eq, Show)

-- | A slot, by its number.
slot :: Recent -> Name -> Word64 -> SlotRead
slot recent name n = case mapMaybe newest (known "slots table" recent.tables.fills name) of
  bytes : _ -> Filled bytes
  []
    | n < known "slots table" recent.below.slotCounts name -> InFiles
    | n < slotCount recent name -> Unfilled
    | otherwise -> Beyond
  where
    sought = soughtKey (word64Bytes n)
    newest table = case keyValues table sought of
      [] -> Nothing
      values -> Just (last values)

-- | The payloads of a key of an index in the layer, oldest first.
candidates :: Recent -> Name -> ByteString -> [ByteString]
candidates recent name key = valuesOf (known "index" recent.tables.entries name) key

-- | The value of a key of a run in the layer: its records combined,
-- older first. 'Nothing' when the layer has no record of the key; an
-- empty value when the layer deleted it. The handle combines it over
-- the value in the files.
--
-- For many keys, apply it to the layer and the name once: the name is
-- looked up then, and not for each key.
find :: Recent -> Name -> ByteString -> Maybe ByteString
find recent name = \key -> case valuesOf tables key of
  [] -> Nothing
  value : values -> Just (List.foldl' (combine key) value values)
  where
    tables = known "run" recent.tables.records name
    combine = (runOf recent name).combine
{-# INLINE find #-}

-- | The keys of a run in the layer from a key up, in key order, each
-- with its records combined, older first; an empty value is a key that
-- the layer deleted. The list is lazy.
range :: Recent -> Name -> ByteString -> [(ByteString, ByteString)]
range recent name key =
  combineGroups (runOf recent name).combine $
    List.foldl' mergeRecs [] [recordsFrom table (lowerBound table sought) | table <- reverse (known "run" recent.tables.records name)]
  where
    sought = soughtKey key

-- | The newest value of a tag in the layer.
tag :: Recent -> ByteString -> Maybe ByteString
tag recent key = case mapMaybe (\segment -> Map.lookup key segment.tags) recent.segments of
  value : _ -> Just value
  [] -> Nothing

runOf :: Recent -> Name -> RunSpec
runOf recent = known "run" recent.shape.runs

-- | A table of a name that the schema has, or a loud error: a name that
-- the schema does not have is a mistake of the caller.
known :: String -> Map Name a -> Name -> a
known what tables name = case Map.lookup name tables of
  Just table -> table
  Nothing -> error ("Sediment.Recent: the schema has no " <> what <> " named " <> show name)

-- | The records sorted by key, in their order for each key.
sortedTable :: Int -> [Rec] -> Table
sortedTable keySize = tableOf keySize . List.sortOn (.key)

-- | A table of records already in order.
tableOf :: Int -> [Rec] -> Table
tableOf keySize recs =
  withIndex
    keySize
    (BL.toStrict (toLazyByteString (foldMap encode recs)))
    (VS.fromList (drop 1 (List.scanl' (+) 0 (map recordSize recs))))
  where
    encode r = byteString r.key <> word32BE r.height <> byteString r.value
    recordSize r = BS.length r.key + 4 + BS.length r.value

-- | A table of the bytes of its records and of where each ends, with the
-- index that is made from them.
withIndex :: Int -> ByteString -> VS.Vector Int -> Table
withIndex keySize bytes ends = plain {index = bucketsOf plain}
  where
    plain = Table {keySize, bytes, ends, index = Nothing}

bucketsOf :: Table -> Maybe Buckets
bucketsOf table
  | table.keySize < 8 || size < 16 = Nothing
  | otherwise = Just $! Buckets {first, final, width, ranks}
  where
    size = tableSize table
    startOf i = word64At table.bytes (recordStart table i)
    first = startOf 0
    final = startOf (size - 1)
    -- the narrowest that gives one bucket for two records or more
    width = until (\w -> (final - first) `shiftR` w < fromIntegral (size `div` 2)) (+ 1) 0
    count = fromIntegral ((final - first) `shiftR` width) + 1
    ranks = VS.snoc (VS.unfoldrExactN count next (0, 0)) (fromIntegral size)
    next (bucket, rank) =
      let from = reach bucket rank
       in (fromIntegral from, (bucket + 1, from))
    reach :: Word64 -> Int -> Int
    reach bucket i
      | i < size && (startOf i - first) `shiftR` width < bucket = reach bucket (i + 1)
      | otherwise = i

tableSize :: Table -> Int
tableSize table = VS.length table.ends

-- | Where a record starts. Its rank is below 'tableSize', as in every search
-- here.
recordStart :: Table -> Int -> Int
recordStart table i
  | i == 0 = 0
  | otherwise = VS.unsafeIndex table.ends (i - 1)

recordAt :: Table -> Int -> Rec
recordAt table i =
  Rec
    { key = BS.take table.keySize raw,
      height = heightAt table i,
      value = valueAt table i
    }
  where
    start = recordStart table i
    raw = BS.take (table.ends VS.! i - start) (BS.drop start table.bytes)

-- | The height of the step of a record.
heightAt :: Table -> Int -> Word32
heightAt table i = word32Of (BS.take 4 (BS.drop (recordStart table i + table.keySize) table.bytes))

-- | The value of a record of a table, which must have it, as in
-- 'recordStart'.
valueAt :: Table -> Int -> ByteString
valueAt table i = BS.drop (recordStart table i + table.keySize + 4) (BS.take (VS.unsafeIndex table.ends i) table.bytes)

-- | The rank of the first record whose key is not below the one sought.
lowerBound :: Table -> SoughtKey -> Int
lowerBound table sought = case table.index of
  Just buckets | BS.length sought.bytes >= 8 -> inBuckets buckets
  _ -> between 0 (tableSize table)
  where
    between = firstRecordWhere (/= LT) table.keySize table.bytes (recordStart table) sought
    inBuckets Buckets {first, final, width, ranks}
      | sought.start < first = 0
      | sought.start > final = tableSize table
      -- For a bucket with no record the two ranks are the same: no key is
      -- looked at
      | otherwise = between (rankAt bucket) (rankAt (bucket + 1))
      where
        bucket = fromIntegral ((sought.start - first) `shiftR` width)
        rankAt = fromIntegral . VS.unsafeIndex ranks

recordsFrom :: Table -> Int -> [Rec]
recordsFrom table rank = map (recordAt table) [rank .. tableSize table - 1]

allRecords :: Table -> [Rec]
allRecords table = recordsFrom table 0

-- | The values of a key in tables given newest first, oldest first.
valuesOf :: [Table] -> ByteString -> [ByteString]
valuesOf tables key = List.foldl' (\newer table -> keyValues table sought <> newer) [] tables
  where
    !sought = soughtKey key

-- | The values of a key in a table, oldest first.
keyValues :: Table -> SoughtKey -> [ByteString]
keyValues table sought = valuesFrom table sought (lowerBound table sought)

-- | The values of the records from a rank up that have a key, oldest
-- first. A function of its own, so that a table without the key, which is
-- what most reads find, costs no object of the heap.
valuesFrom :: Table -> SoughtKey -> Int -> [ByteString]
valuesFrom table sought !rank
  | rank < tableSize table && compareAt table.keySize table.bytes (recordStart table rank) sought == EQ =
      let !value = valueAt table rank in value : valuesFrom table sought (rank + 1)
  | otherwise = []

-- | Records of an older and a newer list, by key, then by step; on a tie
-- the older first.
mergeRecs :: [Rec] -> [Rec] -> [Rec]
mergeRecs older [] = older
mergeRecs [] newer = newer
mergeRecs (x : xs) (y : ys)
  | (y.key, y.height) < (x.key, x.height) = y : mergeRecs (x : xs) ys
  | otherwise = x : mergeRecs xs (y : ys)

-- | One table of an older and a newer one: the steps of the newer all come
-- after those of the older, so on a tie of the keys the older goes first.
-- The largest merge has the records of 64 blocks, so they go from bytes to
-- bytes, with no object of the heap for a record.
mergeTables :: Table -> Table -> Table
mergeTables older newer
  | tableSize newer == 0 = older
  | tableSize older == 0 = newer
  | otherwise = written older.keySize (tableSize older + tableSize newer) (BS.length older.bytes + BS.length newer.bytes) go
  where
    go :: (Table -> Int -> Int -> Int -> IO Int) -> IO Int
    go put = loop 0 0 0
      where
        loop !i !j !at
          | i == tableSize older = rest newer j i at
          | j == tableSize newer = rest older i j at
          | keyOrder older i newer j == GT = put newer j (i + j) at >>= loop i (j + 1)
          | otherwise = put older i (i + j) at >>= loop (i + 1) j
        -- the records of one table from a rank up, with the count of the
        -- other's before them
        rest table !k !others !at
          | k == tableSize table = pure (k + others)
          | otherwise = put table k (k + others) at >>= rest table (k + 1) others

-- | How the keys of two records compare, of tables with one size of keys.
keyOrder :: Table -> Int -> Table -> Int -> Ordering
keyOrder a i b j
  | size >= 8 = case compare (word64At a.bytes from) (word64At b.bytes from') of
      EQ | size > 8 -> compareRest (size - 8) (from + 8) (from' + 8)
      order -> order
  | otherwise = compareRest size from from'
  where
    size = a.keySize
    from = recordStart a i
    from' = recordStart b j
    compareRest count x y = compare (slice count x a.bytes) (slice count y b.bytes)
    slice count at = unsafeTake count . unsafeDrop at
{-# INLINE keyOrder #-}

-- | The records of a table whose steps are to be kept.
filterTable :: (Word32 -> Bool) -> Table -> Table
filterTable keep table = written table.keySize (tableSize table) (BS.length table.bytes) $ \put ->
  let loop !i !kept !at
        | i == tableSize table = pure kept
        | keep (heightAt table i) = put table i kept at >>= loop (i + 1) (kept + 1)
        | otherwise = loop (i + 1) kept at
   in loop 0 0 0

-- | A table of at most so many records and bytes, written by an action
-- that gives the count of its records. It writes them in order, with a
-- function that copies a record of a table, by its rank there, to a rank
-- and a place, and gives the place after it.
written :: Int -> Int -> Int -> ((Table -> Int -> Int -> Int -> IO Int) -> IO Int) -> Table
written keySize most mostBytes write = unsafePerformIO $ do
  ends <- VSM.unsafeNew most
  (bytes, count) <- createAndTrim' mostBytes $ \out -> do
    let put table i rank at = do
          let start = recordStart table i
              size = VS.unsafeIndex table.ends i - start
          unsafeUseAsCString (unsafeDrop start table.bytes) $ \from ->
            copyBytes (out `plusPtr` at) (castPtr from) size
          VSM.unsafeWrite ends rank (at + size)
          pure (at + size)
        {-# INLINE put #-}
    count <- write put
    size <- if count == 0 then pure 0 else VSM.unsafeRead ends (count - 1)
    pure (0, size, count)
  -- a copy when fewer were kept, so that it does not hold the room of all
  kept <- VS.unsafeFreeze (VSM.unsafeTake count ends)
  pure (withIndex keySize bytes (if count == most then kept else VS.force kept))
{-# INLINE written #-}

-- | The records of each key combined, older first, in key order.
combineGroups :: (ByteString -> ByteString -> ByteString -> ByteString) -> [Rec] -> [(ByteString, ByteString)]
combineGroups _ [] = []
combineGroups combine (x : xs) =
  let (same, rest) = span (\y -> y.key == x.key) xs
   in (x.key, List.foldl' (combine x.key) x.value (map (.value) same)) : combineGroups combine rest

word64Bytes :: Word64 -> ByteString
word64Bytes n = BL.toStrict (toLazyByteString (word64BE n))

word64Of :: ByteString -> Word64
word64Of = BS.foldl' (\n byte -> n `shiftL` 8 .|. fromIntegral byte) 0

word32Of :: ByteString -> Word32
word32Of = BS.foldl' (\n byte -> n `shiftL` 8 .|. fromIntegral byte) 0
