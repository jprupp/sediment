-- | Items and parts several at once: the order of the results, the
-- threads that run them, and the attempts from memory.
module Sediment.ParallelSpec (spec) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (atomically, check, modifyTVar', newTVarIO, readTVar)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Sediment.Backoff (backstopSeconds, stagger)
import Sediment.CacheFirst (fromDrive, fromMemory)
import Sediment.Parallel
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "pooled" $ do
    it "gives the results in the order of the items, though the later items end first" $
      -- Item i waits (41 - i) × 100 µs, and gives i × 10
      pooled 4 [1 .. 40 :: Int] (\item -> stagger ((41 - item) * 100) >> pure (item * 10)) `shouldReturn` [10, 20 .. 400]
    it "runs the action once for each item" $ do
      runs <- newIORef (0 :: Int)
      _ <- pooled 8 [1 .. 1000 :: Int] (\_ -> atomicModifyIORef' runs (\count -> (count + 1, ())))
      readIORef runs `shouldReturn` 1000
    it "runs so many items at once at most" $ do
      -- The items running, and the most of them seen at once
      running <- newIORef (0 :: Int, 0 :: Int)
      let enter = atomicModifyIORef' running (\(now, most) -> ((now + 1, max most (now + 1)), ()))
          leave = atomicModifyIORef' running (\(now, most) -> ((now - 1, most), ()))
      _ <- pooled 3 [1 .. 30 :: Int] (\_ -> enter >> stagger 200 >> leave)
      snd <$> readIORef running >>= (`shouldSatisfy` (<= 3))
    it "gives no result for no item" $
      pooled 4 ([] :: [Int]) pure `shouldReturn` []
    it "runs the items in the thread of the caller when one is run at once" $ do
      caller <- myThreadId
      pooled 1 [1 .. 3 :: Int] (const myThreadId) `shouldReturn` [caller, caller, caller]
    it "runs a single item in the thread of the caller" $ do
      caller <- myThreadId
      pooled 4 [1 :: Int] (const myThreadId) `shouldReturn` [caller]

  describe "takeNext" $
    it "gives each number once to threads that take them at once" $ do
      counter <- newCounter
      taken <- pooled 8 [1 .. 1000 :: Int] (const (takeNext counter))
      (minimum taken, maximum taken, length taken) `shouldBe` (0, 999, 1000)

  describe "inParallel" $ do
    it "gives the result of each item, in the order of the items" $
      inParallel 32 (ok . (* 2)) [1 .. 20 :: Int] `shouldReturn` Right [2, 4 .. 40]
    it "runs a few items whose bytes are in memory in the thread of the caller" $ do
      caller <- myThreadId
      inParallel 32 (\_ -> Right <$> myThreadId) [1 .. 3 :: Int] `shouldReturn` (Right [caller, caller, caller] :: Either String [ThreadId])
    it "gives the result of each of many items that would wait for the drive, in the order of the items" $
      inParallel 32 (fromDrive . ok) [1 .. 20 :: Int] `shouldReturn` Right [1 .. 20]
    it "gives the result of each of many items, in the order of the items, when only some would wait for the drive" $
      inParallel 32 (\item -> if even item then fromDrive (ok item) else ok item) [1 .. 20 :: Int] `shouldReturn` Right [1 .. 20]
    it "runs each of many items whose bytes are in memory once" $ do
      runs <- newIORef (0 :: Int)
      let item one = Right <$> atomicModifyIORef' runs (\count -> (count + 1, one))
      inParallel 32 item [1 .. 20 :: Int] `shouldReturn` (Right [1 .. 20] :: Either String [Int])
      readIORef runs `shouldReturn` 20
    it "runs the items that would wait for the drive at once" $ do
      meet <- meeting 2
      timeout (backstopSeconds * 1000000) (inParallel 32 (\item -> fromDrive (meet >> ok item)) [1, 2 :: Int])
        `shouldReturn` Just (Right [1, 2])
    it "gives the failure of the first item that fails, in the order of the items" $
      inParallel 32 (\item -> pure (if item >= 2 then Left (show item) else Right item)) [1, 2, 3 :: Int]
        `shouldReturn` Left "2"
    it "ends the attempt of its caller when an item would wait for the drive" $
      fromMemory (inParallel 32 (fromDrive . ok) [1, 2 :: Int]) `shouldReturn` Nothing
    it "runs the items after the first that would wait for the drive once each, with no attempt from memory" $ do
      runs <- newIORef (0 :: Int)
      let item one = atomicModifyIORef' runs (\count -> (count + 1, ())) >> fromDrive (ok one)
      inParallel 32 item [1, 2, 3 :: Int] `shouldReturn` Right [1, 2, 3]
      -- the attempt of item 1, then a run of each of the 3 items: 1 + 3 = 4
      readIORef runs `shouldReturn` 4
    it "runs a single item that would wait for the drive once, in the thread of the caller" $ do
      caller <- myThreadId
      runs <- newIORef (0 :: Int)
      let item _ = atomicModifyIORef' runs (\count -> (count + 1, ())) >> fromDrive (Right <$> myThreadId)
      inParallel 32 item [1 :: Int] `shouldReturn` (Right [caller] :: Either String [ThreadId])
      readIORef runs `shouldReturn` 1

  describe "together" $ do
    it "runs two parts whose bytes are in memory in the thread of the caller" $ do
      caller <- myThreadId
      together (Right <$> myThreadId) (Right <$> myThreadId) `shouldReturn` (Right (caller, caller) :: Either String (ThreadId, ThreadId))
    it "gives both results when one of the two would wait for the drive" $
      together (ok 'a') (fromDrive (ok 'b')) `shouldReturn` Right ('a', 'b')
    it "runs the second part once, with no attempt from memory, when the first would wait for the drive" $ do
      runs <- newIORef (0 :: Int)
      together (fromDrive (ok 'a')) (Right <$> atomicModifyIORef' runs (\count -> (count + 1, 'b')))
        `shouldReturn` (Right ('a', 'b') :: Either String (Char, Char))
      readIORef runs `shouldReturn` 1
    it "gives the failure of the first part that fails" $
      together (pure (Left "one")) (pure (Left "two") :: IO (Either String ())) `shouldReturn` (Left "one" :: Either String ((), ()))
    it "runs two parts that would wait for the drive at once" $ do
      meet <- meeting 2
      timeout (backstopSeconds * 1000000) (together (fromDrive (meet >> ok 'a')) (fromDrive (meet >> ok 'b')))
        `shouldReturn` Just (Right ('a', 'b'))

  describe "atOnce" $
    it "runs two parts on two threads of their own" $ do
      caller <- myThreadId
      Right (first', second') <- atOnce (Right <$> myThreadId) (Right <$> myThreadId) :: IO (Either String (ThreadId, ThreadId))
      (first' == caller, second' == caller, first' == second') `shouldBe` (False, False, False)
  where
    ok :: a -> IO (Either String a)
    ok = pure . Right
    -- An action that returns once as many threads as the count run it:
    -- threads that run it one after the other never all return
    meeting :: Int -> IO (IO ())
    meeting count = do
      arrived <- newTVarIO (0 :: Int)
      pure $ do
        atomically (modifyTVar' arrived (+ 1))
        atomically (readTVar arrived >>= check . (>= count))
