-- | The bytes that a call allocates on the heap: a count, the same in
-- each run, and no measure of time.
module Sediment.Allocated
  ( allocatedFor,
    whenOptimised,
  )
where

import Control.Exception (evaluate)
import Data.Int (Int64)
import System.Mem (getAllocationCounter)
import Test.Hspec (Expectation, pendingWith)

-- | The bytes that a call allocates until its result is evaluated: the
-- mean of one call for each of the arguments, less what a call that does
-- nothing costs here. Each call is made once before the count, so that
-- the count has no work that is done only once.
allocatedFor :: [a] -> (a -> IO b) -> IO Int
allocatedFor arguments call = do
  _ <- counted arguments call
  calls <- counted arguments call
  nothing <- counted arguments (const (pure ()))
  pure (fromIntegral (calls - nothing) `div` length arguments)

-- | The bytes that this thread allocates for the calls. It is not inlined,
-- so that the compiler treats every call the same.
counted :: [a] -> (a -> IO b) -> IO Int64
counted arguments call = do
  before <- getAllocationCounter
  mapM_ (\argument -> call argument >>= evaluate) arguments
  after <- getAllocationCounter
  pure (before - after)
{-# NOINLINE counted #-}

-- | A bound that only the optimiser can keep. In a build without
-- optimisation, as @haskell-dev test@ makes, each number is an object on
-- the heap and the test is pending. @haskell-dev test --release@ and
-- Stack, which CI uses, build with optimisation.
whenOptimised :: Expectation -> Expectation
whenOptimised expectation
  | optimised = expectation
  | otherwise = pendingWith "its bound holds in an optimised build only"

-- | Whether the build is optimised: GHC applies a rule only then.
optimised :: Bool
optimised = False
{-# NOINLINE optimised #-}

{-# RULES "optimised" optimised = True #-}
