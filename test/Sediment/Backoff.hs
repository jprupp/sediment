-- | How a spec waits for something that it cannot hear as an event: it
-- looks again, with a pause that starts at 20 ms and doubles up to
-- 250 ms, until what it waits for holds. A spec passes or fails on what
-- it sees, never on how long it took: the one clock here is a backstop
-- of 'backstopSeconds', whose end is always a failure, so that a wait
-- that never ends turns into a failure with a message instead of a hang.
-- The backstop is generous on purpose, for a slow or loaded machine.
--
-- The one module of the tests that calls 'threadDelay'.
-- A pause that a spec needs comes from here, under a name that says why.
module Sediment.Backoff
  ( waitFor,
    retrying,
    backstop,
    backstopSeconds,
    blockedOnStm,
    stagger,
  )
where

import Control.Concurrent (ThreadId, threadDelay)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import System.Timeout (timeout)

-- | The seconds after which a wait that has not seen what it waits for
-- fails: never the expected end of a wait.
backstopSeconds :: Int
backstopSeconds = 300

-- | Runs an action, and fails with a message if it has not ended after
-- 'backstopSeconds'.
backstop :: String -> IO a -> IO a
backstop what action =
  timeout (backstopSeconds * 1000000) action >>= \case
    Just value -> pure value
    Nothing -> fail ("A spec waited " <> show backstopSeconds <> " seconds for " <> what <> ".")

-- | Runs an action again, with a pause between two runs that grows from
-- 20 ms to 250 ms, until it gives a value that meets a condition, and
-- gives that value; fails after 'backstopSeconds'.
waitFor :: String -> (a -> Bool) -> IO a -> IO a
waitFor what holds action = backstop what (retrying ((\value -> if holds value then Just value else Nothing) <$> action))

-- | Runs an action again, with a pause between two runs that grows from
-- 20 ms to 250 ms, until it gives a value; with no backstop, for a wait
-- on another process that may hold a lock for as long as a spec runs.
retrying :: IO (Maybe a) -> IO a
retrying action = go 20000
  where
    go pause = action >>= maybe (threadDelay pause >> go (min 250000 (pause * 2))) pure

-- | Waits until a thread waits in a transaction of STM for a change, or
-- has ended: whether it waits. A thread that waits for a lock of STM, as
-- a take of a room or a reader's hold does, waits there and nowhere else.
blockedOnStm :: ThreadId -> IO Bool
blockedOnStm thread = (== ThreadBlocked BlockedOnSTM) <$> waitFor "a thread to wait in STM or to end" settled (threadStatus thread)
  where
    settled = \case
      ThreadBlocked BlockedOnSTM -> True
      ThreadFinished -> True
      ThreadDied -> True
      _ -> False

-- | A pause of so many microseconds, in a job of a spec that runs jobs
-- at once, to change the order in which they end. It widens a race that
-- the spec looks for; the spec passes or fails on what the jobs give,
-- never on the pause.
stagger :: Int -> IO ()
stagger = threadDelay
