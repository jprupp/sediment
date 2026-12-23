{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The recent layer against a model: for each step, its records as
-- plain lists and maps. Any sequence of push, rollback and take-oldest
-- gives the same reads from both.
module Sediment.RecentSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft, isRight)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Word (Word32, Word64, Word8)
import Sediment.Allocated (allocatedFor, whenOptimised)
import Sediment.Recent (Floor (..), PushFailure (..), Recent, RollbackFailure (..), SlotRead (..), Taken)
import Sediment.Recent qualified as Recent
import Sediment.Schema
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "the layer against a model" $
    modifyMaxSuccess (const 10) $
      prop "gives the reads of the model after any push, rollback and take-oldest" $
        forAll (choose (150, 250) >>= \n -> vectorOf n genOp) $ \ops ->
          either (\why -> counterexample why False) (const (property True)) (runOps (layer startFloor) (Model {below = startFloor, above = []}) (zip [1 :: Int ..] ops))
  describe "many long keys" $
    prop "are found, and read in order, as in a map, spread or in clusters" $
      forAll (vectorOf 5 (choose (0, 300) >>= flip vectorOf longKey)) $ \stepKeys ->
        forAll (vectorOf 50 (oneof [longKey, BS.take <$> elements [7, 8, 9] <*> longKey, (<> "\0") <$> longKey, pure "", elements (BS.replicate 10 255 : concat stepKeys)])) $ \sought ->
          let put (height, keys) = (plainStep height) {records = [("long", Map.toList (Map.fromList [(key, BC.pack (show height)) | key <- keys]))]}
              layered = pushAll (longLayer startFloor) (map put (zip [10 ..] stepKeys))
              model = Map.fromList [(key, BC.pack (show height)) | (height, keys) <- zip [10 :: Int ..] stepKeys, key <- keys]
           in conjoin
                [ conjoin [Recent.find layered "long" key === Map.lookup key model | key <- sought, BS.length key == 10],
                  conjoin [take 5 (Recent.range layered "long" key) === take 5 (Map.toAscList (Map.dropWhileAntitone (< key) model)) | key <- sought],
                  Recent.range layered "long" "" === Map.toAscList model
                ]
  describe "a key that the layer does not hold" $
    it "costs no memory to look for, in three segments" $
      whenOptimised $ do
        let key tag' n = BS.pack [fromIntegral n, fromIntegral (n `div` 256)] <> BC.pack "between" <> BC.singleton tag'
            held step = List.sort [key 'a' n | n <- [step * 100 .. step * 100 + 99]]
            layered = pushAll (longLayer startFloor) [(plainStep (10 + fromIntegral step)) {records = [("long", [(k, "v") | k <- held step])]} | step <- [0 .. 6 :: Int]]
            absent = [key 'b' n | n <- [0 .. 699 :: Int]]
        Recent.segmentSizes layered `shouldBe` [4, 2, 1]
        map (Recent.find layered "long") absent `shouldSatisfy` all isNothing
        allocated <- allocatedFor absent (\sought -> pure $! Recent.find layered "long" sought)
        allocated `shouldSatisfy` (< 100)
  describe "tables of long keys, small and with repeats" $
    modifyMaxSuccess (const 40) . prop "read as lists of their records, also after a rollback and a take-oldest" $
      forAll genLongSteps $ \steps ->
        forAll (vectorOf 5 longKey) $ \others ->
          let layered = pushAll (longLayer startFloor) (map longStep steps)
              held = List.nub (concatMap (map fst . (.pairs)) steps)
              -- keys to look for, and starts of a range of other sizes
              keys = held <> others
              starts = "" : keys <> concat [[BS.take 7 key, BS.take 8 key, BS.take 9 key, key <> "\0"] | key <- keys]
              reads' what recent kept slotsBelow =
                let joined = joinedOf kept
                    rowsFrom from = Map.toAscList (Map.dropWhileAntitone (< from) joined)
                    slotOfModel n = case [longFill step n | step <- reverse kept, n `elem` step.filled] of
                      bytes : _ -> Filled bytes
                      []
                        | n < slotsBelow -> InFiles
                        | n < 45 -> Unfilled
                        | otherwise -> Beyond
                 in counterexample what $
                      conjoin
                        [ conjoin [Recent.find recent "joined" key === Map.lookup key joined | key <- starts],
                          conjoin [take 5 (Recent.range recent "joined" from) === take 5 (rowsFrom from) | from <- starts],
                          Recent.range recent "joined" "" === rowsFrom "",
                          conjoin [Recent.candidates recent "longs" (wide key) === [value | step <- kept, (other, value) <- step.pairs, other == key] | key <- keys],
                          conjoin [Recent.slot recent "sp" n === slotOfModel n | n <- [0 .. 46]]
                        ]
              back = either (error . show) id (Recent.rollback (StepId 12 (hashOf 0 12)) layered)
              (taken, rest) = maybe (error "nothing taken") id (Recent.takeOldest 2 layered)
           in conjoin
                [ reads' "all the steps" layered steps 5,
                  reads' "after the rollback" back (take 3 steps) 5,
                  reads' "after the take-oldest" rest (drop 2 steps) 45,
                  Map.lookup "joined" taken.records === Just (Map.toAscList (joinedOf (take 2 steps))),
                  Map.lookup "longs" taken.entries === Just (List.sortOn fst [(wide key, value) | step <- take 2 steps, (key, value) <- step.pairs])
                ]
  describe "layerBytes" $
    it "counts the records, their ends and the bucket table, which starts at 16 records" $ do
      -- Keys whose first bytes are 0, 1, 2 and so on: a bucket for two of
      -- them, so 16 records have 8 buckets and an end, of 4 bytes each
      let bytesFor count = Recent.layerBytes (pushAll (longLayer startFloor) [(plainStep 10) {records = [("long", [(BS.pack (n : replicate 9 0), "") | n <- take count [0 ..]])]}])
      map bytesFor [0, 15, 16] `shouldBe` [0, 15 * (14 + 8), 16 * (14 + 8) + 9 * 4]
  describe "segments" $ do
    it "merges the two newest of equal size" $
      map Recent.segmentSizes (scanSteps (layer startFloor) (map plainStep [10 .. 17]))
        `shouldBe` [[1], [2], [2, 1], [4], [4, 1], [4, 2], [4, 2, 1], [8]]
    it "merges an odd newest segment that a rollback left" $ do
      let seven = pushAll (layer startFloor) (map plainStep [10 .. 16])
      Recent.segmentSizes seven `shouldBe` [4, 2, 1]
      back <- expectRight (Recent.rollback (StepId 13 (hashOf 0 13)) seven)
      Recent.segmentSizes back `shouldBe` [4]
      back2 <- expectRight (Recent.rollback (StepId 12 (hashOf 0 12)) seven)
      Recent.segmentSizes back2 `shouldBe` [3]
      Recent.segmentSizes (pushAll back2 (map plainStep [13 .. 15])) `shouldBe` [3, 2, 1]
      Recent.segmentSizes (pushAll back2 (map plainStep [13 .. 16])) `shouldBe` [7]
  describe "push" $ do
    it "refuses a step that is not the next height" $
      Recent.push (plainStep 11) (layer startFloor) `shouldBe'` Left (NotNext 10 (StepId 11 (hashOf 0 11)))
    it "starts at height 0 on a floor with no step" $ do
      let bare = layer startFloor {step = Nothing}
      Recent.push (plainStep 0) bare `shouldSatisfy'` either (const False) (const True)
      Recent.push (plainStep 10) bare `shouldBe'` Left (NotNext 0 (StepId 10 (hashOf 0 10)))
    it "refuses a step that does not fit the schema" $ do
      let base = plainStep 10
          unfit step = malformed (() <$ Recent.push step (layer startFloor))
      base {appended = [("blk", "ab")]} `shouldSatisfy` unfit
      base {appended = [("nope", "abc")]} `shouldSatisfy` unfit
      base {fills = [("sp", [(5, "abc")])], bounds = [("sp", 0xffff)]} `shouldSatisfy` unfit
      base {fills = [("sp", [(0, "ab")])], bounds = [("sp", 0xffff)]} `shouldSatisfy` unfit
      base {entries = [("ids", [("abc", "p")])]} `shouldSatisfy` unfit
      base {records = [("last", [("a", "v")])]} `shouldSatisfy` unfit
    it "takes a stamp from the bound before up to the step's, and no other" $ do
      -- The bound of the floor is 7
      let pushed bound stamps = Recent.push (filling 10 bound stamps) (layer startFloor)
      pushed 9 [7, 8] `shouldSatisfy'` isRight
      pushed 9 [6] `shouldSatisfy'` malformed
      pushed 9 [7, 9] `shouldSatisfy'` malformed
      pushed 9 [10] `shouldSatisfy'` malformed
      -- The bound before is the newest step's, not the floor's
      let above = pushAll (layer startFloor) [filling 10 9 [8]]
      Recent.push (filling 11 12 [9]) above `shouldSatisfy'` isRight
      Recent.push (filling 11 12 [8]) above `shouldSatisfy'` malformed
    it "refuses the empty stamp, whatever the bound" $ do
      let pushed stamp = Recent.push (filling 10 0x10000 [stamp]) (layer startFloor)
      pushed 0xfffe `shouldSatisfy'` isRight
      pushed 0xffff `shouldSatisfy'` malformed
    it "refuses a bound that falls, with no fill" $ do
      Recent.push (filling 10 7 []) (layer startFloor) `shouldSatisfy'` isRight
      Recent.push (filling 10 6 []) (layer startFloor) `shouldSatisfy'` malformed
      Recent.push (filling 11 8 []) (pushAll (layer startFloor) [filling 10 9 []]) `shouldSatisfy'` malformed
    it "refuses a table filled or grown with no bound, and two bounds" $ do
      let refused step = Recent.push step (layer startFloor) `shouldSatisfy'` malformed
      refused (bounded 10 [] [7])
      refused (plainStep 10) {grown = [("sp", 1)]}
      refused (bounded 10 [9, 10] [7])
    it "fills a slot that the same step grows" $ do
      grown <- expectRight (Recent.push (plainStep 10) {grown = [("sp", 2)], fills = [("sp", [(6, "xyz")])], bounds = [("sp", 0x787a)]} (layer startFloor))
      Recent.slot grown "sp" 6 `shouldBe` Filled "xyz"
      Recent.slot grown "sp" 5 `shouldBe` Unfilled
      Recent.slot grown "sp" 4 `shouldBe` InFiles
      Recent.slot grown "sp" 7 `shouldBe` Beyond
  describe "rollback" $ do
    it "to the floor drops every step" $ do
      let three = pushAll (layer startFloor) (map plainStep [10 .. 12])
      back <- expectRight (Recent.rollback (StepId 9 (hashOf 0 9)) three)
      Recent.held back `shouldBe` 0
      Recent.top back `shouldBe` Just (StepId 9 (hashOf 0 9))
      Recent.arrayCount back "blk" `shouldBe` 4
    it "below the floor is too deep" $ do
      let three = pushAll (layer startFloor) (map plainStep [10 .. 12])
      Recent.rollback (StepId 8 (hashOf 0 8)) three `shouldBe'` Left (TooDeep (StepId 9 (hashOf 0 9)) (StepId 8 (hashOf 0 8)))
    it "refuses a step of another hash, or above the newest" $ do
      let three = pushAll (layer startFloor) (map plainStep [10 .. 12])
      Recent.rollback (StepId 11 (hashOf 1 11)) three `shouldSatisfy'` isLeft
      Recent.rollback (StepId 9 (hashOf 1 9)) three `shouldSatisfy'` isLeft
      Recent.rollback (StepId 13 (hashOf 0 13)) three `shouldSatisfy'` isLeft
  describe "takeOldest" $ do
    it "takes all the steps, and the next push follows them" $ do
      let five = pushAll (layer startFloor) (map recordStep [10 .. 14])
      (taken, rest) <- expectRight (maybe (Left ("nothing taken" :: String)) Right (Recent.takeOldest 5 five))
      Recent.held rest `shouldBe` 0
      taken.steps `shouldBe` map (\h -> StepId h (hashOf 0 h)) [10 .. 14]
      taken.to.step `shouldBe` Just (StepId 14 (hashOf 0 14))
      Map.lookup "blk" taken.to.counts `shouldBe` Just 9
      Recent.floorOf rest `shouldBe` taken.to
      Recent.arrayCount rest "blk" `shouldBe` 9
      Recent.push (plainStep 15) rest `shouldSatisfy'` either (const False) (const True)
    it "takes nothing below 1 or above the steps held" $ do
      let two = pushAll (layer startFloor) (map plainStep [10, 11])
      isNothing (Recent.takeOldest 0 two) `shouldBe` True
      isNothing (Recent.takeOldest 3 two) `shouldBe` True
  describe "a key deleted, then added again" $
    it "reads the deletion, then the new value, and a fold keeps the deletion" $ do
      let put h value = (plainStep h) {records = [("last", [(keyA, value)])]}
          layered = pushAll (layer startFloor) [put 10 "x", put 11 "", put 12 "y"]
      Recent.find layered "last" keyA `shouldBe` Just "y"
      Recent.range layered "last" "" `shouldBe` [(keyA, "y")]
      back <- expectRight (Recent.rollback (StepId 11 (hashOf 0 11)) layered)
      Recent.find back "last" keyA `shouldBe` Just ""
      Recent.range back "last" "" `shouldBe` [(keyA, "")]
      case Recent.takeOldest 2 layered of
        Nothing -> expectationFailure "nothing taken"
        Just (taken, rest) -> do
          Map.lookup "last" taken.records `shouldBe` Just [(keyA, "")]
          Recent.find rest "last" keyA `shouldBe` Just "y"
  describe "empty" $
    it "refuses a floor that lacks a table of the schema" $
      isLeft (Recent.empty schema startFloor {counts = Map.fromList [("blk", 4)]}) `shouldBe` True
  where
    keyA = BS.pack [0, 1]
    malformed = \case
      Left (Malformed _) -> True
      _ -> False

-- | 'shouldBe' for values with no 'Show' on the right.
shouldBe' :: (Eq a, Show a) => Either a Recent -> Either a () -> Expectation
shouldBe' got wanted = fmap (const ()) got `shouldBe` wanted

shouldSatisfy' :: (Show a) => Either a Recent -> (Either a () -> Bool) -> Expectation
shouldSatisfy' got test = fmap (const ()) got `shouldSatisfy` test

expectRight :: (Show a) => Either a b -> IO b
expectRight = either (\why -> expectationFailure (show why) >> error "unreachable") pure

-- * The schema

schema :: Schema
schema =
  Schema
    { arrays = [ArraySpec {name = "blk", recordSize = 3}, ArraySpec {name = "tx", recordSize = 2}],
      slots = [SlotSpec {name = "sp", recordSize = 3, stampSize = 2}],
      indexes = [IndexSpec {name = "ids", keySize = 2, fingerprint = 1, payload = 1, seeded = False}],
      runs =
        [ RunSpec {name = "last", keySize = 2, combine = \_ _ newer -> newer},
          RunSpec {name = "acts", keySize = 2, combine = acts}
        ]
    }

-- | A value is an action on a string: empty deletes it, @S@ sets it,
-- @A@ appends to it. The newer action after the older one is an action
-- again, and the composition of actions is associative and not
-- commutative, so the order of the records counts.
acts :: ByteString -> ByteString -> ByteString -> ByteString
acts _ older newer = case BC.uncons newer of
  Just ('A', more) -> case BC.uncons older of
    Just (kind, was) -> BC.cons kind (was <> more)
    Nothing -> BC.cons 'S' more
  _ -> newer

combineOf :: Name -> ByteString -> ByteString -> ByteString -> ByteString
combineOf "acts" = acts
combineOf _ = \_ _ newer -> newer

arraySize :: Name -> Int
arraySize "blk" = 3
arraySize _ = 2

startFloor :: Floor
startFloor =
  Floor
    { step = Just (StepId 9 (hashOf 0 9)),
      counts = Map.fromList [("blk", 4), ("tx", 6)],
      slotCounts = Map.fromList [("sp", 5)],
      bounds = Map.fromList [("sp", 7)]
    }

layer :: Floor -> Recent
layer = either error id . Recent.empty schema

-- | A layer whose schema has also two runs of keys of 10 bytes, the
-- newer value in place of the older or after it, and an index of keys of
-- 32 bytes.
longLayer :: Floor -> Recent
longLayer =
  either error id
    . Recent.empty
      schema
        { indexes = IndexSpec {name = "longs", keySize = 32, fingerprint = 2, payload = 2, seeded = False} : schema.indexes,
          runs =
            [ RunSpec {name = "long", keySize = 10, combine = \_ _ newer -> newer},
              RunSpec {name = "joined", keySize = 10, combine = \_ older newer -> older <> newer}
            ]
              <> schema.runs
        }

-- | What a step puts into the tables of long keys.
data LongStep = LongStep
  { height :: Word32,
    -- | keys of 10 bytes, each with a value of 2 bytes, for the run
    -- @joined@ and the index @longs@
    pairs :: [(ByteString, ByteString)],
    -- | the slots filled, each once
    filled :: [Word64]
  }
  deriving (Show)

-- | Five steps with few keys, so that a key often comes again, and as
-- many records as leave a table just without its buckets, or just with.
genLongSteps :: Gen [LongStep]
genLongSteps = do
  pool <- vectorOf 12 longKey
  mapM (stepWith pool) [10 .. 14]
  where
    stepWith pool height = do
      count <- elements [0, 1, 15, 16, 17, 40]
      keys <- vectorOf count (elements pool)
      filled <- elements [0, 15, 16, 17, 40] >>= \size -> take size <$> shuffle [0 .. 44]
      pure LongStep {height, pairs = [(key, BS.pack [fromIntegral height, n]) | (key, n) <- zip keys [0 ..]], filled}

-- | The first step grows the 5 slots to 45; each has a stamp of its own.
longStep :: LongStep -> Step
longStep step =
  (plainStep step.height)
    { grown = [("sp", if step.height == 10 then 40 else 0)],
      fills = [("sp", [(n, longFill step n) | n <- step.filled])],
      bounds = [("sp", fromIntegral step.height)],
      entries = [("longs", [(wide key, value) | (key, value) <- step.pairs])],
      records = [("joined", step.pairs)]
    }

longFill :: LongStep -> Word64 -> ByteString
longFill step n = slotOf (fromIntegral n) (fromIntegral step.height - 1)

joinedOf :: [LongStep] -> Map ByteString ByteString
joinedOf steps = Map.fromListWith (flip (<>)) (concatMap (.pairs) steps)

-- | A key of 10 bytes as one of 32.
wide :: ByteString -> ByteString
wide key = key <> BS.replicate 22 5

-- | Keys of 10 bytes: any, or in clusters that share their first 8 bytes
-- or all but one of them.
longKey :: Gen ByteString
longKey =
  BS.pack
    <$> oneof
      [ vectorOf 10 arbitrary,
        (\a b -> [a] <> replicate 7 1 <> [b, 0]) <$> elements [0, 7, 255] <*> arbitrary,
        (\a -> replicate 7 9 <> [a, 0, 0]) <$> arbitrary
      ]

hashOf :: Word8 -> Word32 -> ByteString
hashOf branch height = BS.pack [branch, fromIntegral height, fromIntegral (height `div` 256)]

plainStep :: Word32 -> Step
plainStep height =
  Step
    { id = StepId height (hashOf 0 height),
      appended = [],
      grown = [],
      fills = [],
      bounds = [],
      entries = [],
      records = [],
      tags = []
    }

-- | A step that fills the first slots with these stamps, under a bound.
filling :: Word32 -> Word64 -> [Word64] -> Step
filling height bound = bounded height [bound]

-- | 'filling' with any count of bounds.
bounded :: Word32 -> [Word64] -> [Word64] -> Step
bounded height given stamps = (plainStep height) {fills = [("sp", zip [0 ..] (map (slotOf 1) stamps))], bounds = map ("sp",) given}

-- | A record of the slots, from its last byte and its stamp.
slotOf :: Word8 -> Word64 -> ByteString
slotOf value stamp = BS.pack [fromIntegral (stamp `div` 256), fromIntegral stamp, value]

recordStep :: Word32 -> Step
recordStep height = (plainStep height) {appended = [("blk", "abc")], records = [("acts", [(BS.pack [1, 1], "A" <> BC.pack (show height))])]}

pushAll :: Recent -> [Step] -> Recent
pushAll = List.foldl' (\recent step -> either (error . show) id (Recent.push step recent))

scanSteps :: Recent -> [Step] -> [Recent]
scanSteps recent steps = drop 1 (scanl (\r step -> either (error . show) id (Recent.push step r)) recent steps)

-- * The model

-- | The floor, and the steps above it, oldest first.
data Model = Model
  { below :: Floor,
    above :: [Step]
  }

modelTop :: Model -> Maybe StepId
modelTop model = case reverse model.above of
  newest : _ -> Just newest.id
  [] -> model.below.step

itemsOf :: Name -> [(Name, [a])] -> [a]
itemsOf name pairs = concat [items | (other, items) <- pairs, other == name]

arrayBytes :: Model -> Name -> ByteString
arrayBytes model name = BS.concat [bytes | step <- model.above, (other, bytes) <- step.appended, other == name]

floorCount :: Model -> Name -> Word64
floorCount model name = Map.findWithDefault (error "no such array") name model.below.counts

modelArrayCount :: Model -> Name -> Word64
modelArrayCount model name = floorCount model name + fromIntegral (BS.length (arrayBytes model name) `div` arraySize name)

modelElements :: Model -> Name -> Word64 -> Int -> ByteString
modelElements model name from count
  | low >= high = BS.empty
  | otherwise = BS.take (fromIntegral (high - low) * size) (BS.drop (fromIntegral (low - floorCount model name) * size) (arrayBytes model name))
  where
    size = arraySize name
    low = max from (floorCount model name)
    high = min (from + fromIntegral (max 0 count)) (modelArrayCount model name)

modelSlotCount :: Model -> Name -> Word64
modelSlotCount model name = Map.findWithDefault (error "no such slots") name model.below.slotCounts + sum [n | step <- model.above, (other, n) <- step.grown, other == name]

modelBound :: Model -> Name -> Word64
modelBound model name = case reverse [bound | step <- model.above, (other, bound) <- step.bounds, other == name] of
  bound : _ -> bound
  [] -> Map.findWithDefault (error "no such slots") name model.below.bounds

modelSlot :: Model -> Name -> Word64 -> SlotRead
modelSlot model name n
  | n >= modelSlotCount model name = Beyond
  | otherwise = case reverse [bytes | step <- model.above, (slot, bytes) <- itemsOf name step.fills, slot == n] of
      bytes : _ -> Filled bytes
      []
        | n < Map.findWithDefault (error "no such slots") name model.below.slotCounts -> InFiles
        | otherwise -> Unfilled

modelCandidates :: Model -> Name -> ByteString -> [ByteString]
modelCandidates model name key = [payload | step <- model.above, (other, payload) <- itemsOf name step.entries, other == key]

-- | The records of a run in one step, as a map: those of one key
-- combined in their order.
stepMap :: Name -> Step -> Map ByteString ByteString
stepMap name step = Map.fromListWithKey (\key newer older -> combineOf name key older newer) (itemsOf name step.records)

modelFind :: Model -> Name -> ByteString -> Maybe ByteString
modelFind model name key = case [value | step <- model.above, Just value <- [Map.lookup key (stepMap name step)]] of
  [] -> Nothing
  value : values -> Just (List.foldl' (combineOf name key) value values)

modelRange :: Model -> Name -> ByteString -> [(ByteString, ByteString)]
modelRange model name from =
  [ (key, value)
  | key <- Map.keys (Map.filterWithKey (\key _ -> key >= from) (Map.unions (map (stepMap name) model.above))),
    Just value <- [modelFind model name key]
  ]

modelTag :: Model -> ByteString -> Maybe ByteString
modelTag model key = case reverse [value | step <- model.above, (other, value) <- step.tags, other == key] of
  value : _ -> Just value
  [] -> Nothing

modelTake :: Int -> Model -> Maybe (Taken, Model)
modelTake count model
  | count < 1 || count > length model.above = Nothing
  | otherwise = Just (taken, Model {below = taken.to, above = drop count model.above})
  where
    front = Model {below = model.below, above = take count model.above}
    taken =
      Recent.Taken
        { Recent.from = model.below,
          Recent.to =
            Floor
              { step = modelTop front,
                counts = Map.fromList [(name, modelArrayCount front name) | name <- ["blk", "tx"]],
                slotCounts = Map.fromList [("sp", modelSlotCount front "sp")],
                bounds = Map.fromList [("sp", modelBound front "sp")]
              },
          Recent.steps = map (\step -> step.id) front.above,
          Recent.appended = Map.fromList [(name, arrayBytes front name) | name <- ["blk", "tx"]],
          Recent.fills = Map.fromList [("sp", [(n, bytes) | n <- [0 .. modelSlotCount front "sp" - 1], Filled bytes <- [modelSlot front "sp" n]])],
          Recent.entries = Map.fromList [("ids", List.sortOn fst (concat [itemsOf "ids" step.entries | step <- front.above]))],
          Recent.records = Map.fromList [(name, modelRange front name "") | name <- ["acts", "last"]],
          Recent.tags = Map.fromList [(key, value) | key <- tagKeys, Just value <- [modelTag front key]]
        }

-- * Reads of both

data Reads = Reads
  { top :: Maybe StepId,
    held :: Int,
    stepIds :: [StepId],
    floor :: Floor,
    arrayCount :: Name -> Word64,
    elements :: Name -> Word64 -> Int -> ByteString,
    slotCount :: Name -> Word64,
    slotBound :: Name -> Word64,
    slot :: Name -> Word64 -> SlotRead,
    candidates :: Name -> ByteString -> [ByteString],
    find :: Name -> ByteString -> Maybe ByteString,
    range :: Name -> ByteString -> [(ByteString, ByteString)],
    tag :: ByteString -> Maybe ByteString
  }

layerReads :: Recent -> Reads
layerReads recent =
  Reads
    { top = Recent.top recent,
      held = Recent.held recent,
      stepIds = Recent.stepIds recent,
      floor = Recent.floorOf recent,
      arrayCount = Recent.arrayCount recent,
      elements = Recent.elements recent,
      slotCount = Recent.slotCount recent,
      slotBound = Recent.slotBound recent,
      slot = Recent.slot recent,
      candidates = Recent.candidates recent,
      find = Recent.find recent,
      range = Recent.range recent,
      tag = Recent.tag recent
    }

modelReads :: Model -> Reads
modelReads model =
  Reads
    { top = modelTop model,
      held = length model.above,
      stepIds = map (\step -> step.id) model.above,
      floor = model.below,
      arrayCount = modelArrayCount model,
      elements = modelElements model,
      slotCount = modelSlotCount model,
      slotBound = modelBound model,
      slot = modelSlot model,
      candidates = modelCandidates model,
      find = modelFind model,
      range = modelRange model,
      tag = modelTag model
    }

-- | Every read, named, as text.
observe :: Reads -> [(String, String)]
observe r =
  [("top", show r.top), ("held", show r.held), ("steps", show r.stepIds), ("floor", show r.floor)]
    <> concat
      [ ("count " <> show name, show (r.arrayCount name))
          : [ ("elements " <> show (name, from, count), show (r.elements name from count))
            | from <- edges (r.floor.counts Map.! name) (r.arrayCount name),
              count <- [0, 1, 3, 1000]
            ]
      | name <- ["blk", "tx"]
      ]
    <> [("slots", show (r.slotCount "sp")), ("bound", show (r.slotBound "sp"))]
    <> [("slot " <> show n, show (r.slot "sp" n)) | n <- [0 .. r.slotCount "sp" + 1]]
    <> [("candidates " <> show key, show (r.candidates "ids" key)) | key <- runKeys]
    <> [("find " <> show (name, key), show (r.find name key)) | name <- ["acts", "last"], key <- runKeys]
    <> [("range " <> show (name, key), show (r.range name key)) | name <- ["acts", "last"], key <- startKeys]
    <> [("tag " <> show key, show (r.tag key)) | key <- tagKeys]

-- | Numbers around the floor's count and the end, and a few between.
edges :: Word64 -> Word64 -> [Word64]
edges floorAt end = List.nub ([0, 1] <> near floorAt <> near end <> [floorAt, floorAt + 7 .. end])
  where
    near n = [n - 1 | n > 0] <> [n, n + 1]

runKeys :: [ByteString]
runKeys = [BS.pack [a, b] | a <- [0 .. 2], b <- [0 .. 2]]

startKeys :: [ByteString]
startKeys = ["", BS.pack [1], BS.pack [255, 255]] <> runKeys

tagKeys :: [ByteString]
tagKeys = ["a", "b", "c"]

-- * Sequences of changes

-- | What a step holds, before the model gives it its height and the
-- slots it may fill.
data Seed = Seed
  { branch :: Word8,
    blk :: [[Word8]],
    tx :: [[Word8]],
    grow :: Word64,
    fillRaw :: [(Word64, Word8)],
    -- | how far the bound rises; no fill when it is 0
    rise :: Word64,
    entryRaw :: [(Int, Word8)],
    lasts :: [(Int, Maybe Word8)],
    acted :: [(Int, Int, Word8)],
    tagRaw :: [(Int, Word8)]
  }
  deriving (Show)

data Op
  = Push Seed
  | -- | a push at a height off the next by so much
    BadPush Int Seed
  | -- | a rollback so many steps below the newest; with another hash
    Rollback Int Bool
  | -- | take-oldest of the number modulo the steps held, plus 2
    Take Int
  deriving (Show)

genSeed :: Gen Seed
genSeed = do
  branch <- choose (0, 3)
  blk <- short (vectorOf 3 arbitrary)
  tx <- short (vectorOf 2 arbitrary)
  grow <- choose (0, 3)
  fillRaw <- short ((,) <$> arbitrary <*> arbitrary)
  rise <- frequency [(1, pure 0), (3, choose (1, 100))]
  entryRaw <- short ((,) <$> arbitrary <*> arbitrary)
  lasts <- short ((,) <$> arbitrary <*> frequency [(1, pure Nothing), (3, Just <$> arbitrary)])
  acted <- short ((,,) <$> arbitrary <*> choose (0, 2) <*> arbitrary)
  tagRaw <- short ((,) <$> arbitrary <*> arbitrary)
  pure Seed {branch, blk, tx, grow, fillRaw, rise, entryRaw, lasts, acted, tagRaw}
  where
    short gen = choose (0, 3) >>= \n -> vectorOf n gen

genOp :: Gen Op
genOp =
  frequency
    [ (70, Push <$> genSeed),
      (3, BadPush <$> elements [-1, 1, 2] <*> genSeed),
      (14, Rollback <$> frequency [(6, choose (0, 4)), (1, choose (5, 30))] <*> frequency [(6, pure False), (1, pure True)]),
      (4, Take <$> choose (0, 100))
    ]

-- | The step of a seed at a height, on a model.
stepOf :: Model -> Word32 -> Seed -> Step
stepOf model height seed =
  Step
    { id = StepId height (hashOf seed.branch height),
      appended = case map BS.pack seed.blk of
        first : rest -> [("blk", first), ("tx", BS.concat (map BS.pack seed.tx)), ("blk", BS.concat rest)]
        [] -> [("tx", BS.concat (map BS.pack seed.tx))],
      grown = [("sp", seed.grow)],
      fills =
        [ ( "sp",
            [ (raw `mod` slots, slotOf value (was + fromIntegral value `mod` seed.rise))
            | slots > 0,
              seed.rise > 0,
              (raw, value) <- seed.fillRaw
            ]
          )
        ],
      -- A step that neither grows nor fills may leave the bound out
      bounds = [("sp", was + seed.rise) | seed.rise > 0 || seed.grow > 0],
      entries = [("ids", [(keyOf i, BS.singleton p) | (i, p) <- seed.entryRaw])],
      records =
        [ ("last", [(keyOf i, maybe "" BS.singleton value) | (i, value) <- seed.lasts]),
          ("acts", [(keyOf i, action kind byte) | (i, kind, byte) <- seed.acted])
        ],
      tags = [(tagKeys !! (i `mod` length tagKeys), BS.singleton v) | (i, v) <- seed.tagRaw]
    }
  where
    slots = modelSlotCount model "sp" + seed.grow
    was = modelBound model "sp"
    keyOf i = runKeys !! (i `mod` length runKeys)
    action :: Int -> Word8 -> ByteString
    action 0 _ = ""
    action 1 byte = BC.cons 'S' (BS.singleton byte)
    action _ byte = BC.cons 'A' (BS.singleton byte)

nextHeight :: Model -> Word32
nextHeight model = maybe 0 (\newest -> newest.height + 1) (modelTop model)

-- | The model's rollback.
modelRollback :: StepId -> Model -> Either RollbackFailure Model
modelRollback target model = case [step.id | step <- model.above, step.id.height == target.height] of
  stepId : _
    | stepId == target -> Right Model {below = model.below, above = filter (\step -> step.id.height <= target.height) model.above}
    | otherwise -> Left (NotHeld target)
  [] -> case model.below.step of
    Just settled
      | settled == target -> Right Model {below = model.below, above = []}
      | target.height < settled.height -> Left (TooDeep settled target)
    _ -> Left (NotHeld target)

-- | The hash of the model at a height: of its steps, its floor, or none.
hashAt :: Model -> Word32 -> ByteString
hashAt model height = case [step.id.hash | step <- model.above, step.id.height == height] <> [settled.hash | Just settled <- [model.below.step], settled.height == height] of
  hash : _ -> hash
  [] -> hashOf 0 height

-- | Runs the changes on both, and compares each result and every read
-- after it: the first difference.
runOps :: Recent -> Model -> [(Int, Op)] -> Either String ()
runOps _ _ [] = Right ()
runOps recent model ((number, op) : ops) = do
  (recent', model') <- case op of
    Push seed -> do
      let step = stepOf model (nextHeight model) seed
      case Recent.push step recent of
        Right pushed -> pure (pushed, Model {below = model.below, above = model.above <> [step]})
        Left why -> failure ("a push was refused: " <> show why)
    BadPush off seed -> do
      let height = fromIntegral (fromIntegral (nextHeight model) + off :: Int)
          step = stepOf model height seed
      case Recent.push step recent of
        Left (NotNext expected _) | expected == nextHeight model -> pure (recent, model)
        other -> failure ("a push off the next height gave " <> show (fmap (const ()) other))
    Rollback depth other -> case modelTop model of
      Nothing -> pure (recent, model)
      Just newest
        | fromIntegral newest.height < depth -> pure (recent, model)
        | otherwise -> do
            let height = newest.height - fromIntegral depth
                target = StepId height (if other then hashOf 255 height else hashAt model height)
            case (Recent.rollback target recent, modelRollback target model) of
              (Right back, Right modelBack) -> pure (back, modelBack)
              (Left why, Left wanted) | why == wanted -> pure (recent, model)
              (got, wanted) -> failure ("rollback to " <> show target <> " gave " <> show (fmap (const ()) got) <> " and the model " <> show (fmap (const ()) wanted))
    Take raw -> do
      let count = raw `mod` (length model.above + 2)
      case (Recent.takeOldest count recent, modelTake count model) of
        (Just (taken, rest), Just (wanted, modelRest))
          | taken == wanted -> pure (rest, modelRest)
          | otherwise -> failure ("take-oldest " <> show count <> " gave " <> show taken <> " and the model " <> show wanted)
        (Nothing, Nothing) -> pure (recent, model)
        (got, wanted) -> failure ("take-oldest " <> show count <> " gave " <> show (fmap fst got) <> " and the model " <> show (fmap fst wanted))
  -- The bound in "Sediment.Recent": oldest first, every segment after the
  -- oldest covers more steps than the next, so k segments hold at least
  -- 1 + k(k-1)/2 steps.
  let sizes = Recent.segmentSizes recent'
      held = Recent.held recent'
      count = length sizes
      falling = drop 1 sizes
  if sum sizes /= held
    || or (zipWith (<=) falling (drop 1 falling))
    || (count > 0 && 2 * (held - 1) < count * (count - 1))
    then failure ("segments " <> show sizes <> " for " <> show held <> " steps")
    else pure ()
  case [(what, got, wanted) | ((what, got), (_, wanted)) <- zip (observe (layerReads recent')) (observe (modelReads model')), got /= wanted] of
    [] -> runOps recent' model' ops
    (what, got, wanted) : _ -> failure (what <> ": the layer gives " <> got <> " and the model " <> wanted)
  where
    failure :: String -> Either String a
    failure why = Left ("after change " <> show number <> " (" <> take 300 (show op) <> "): " <> why)
