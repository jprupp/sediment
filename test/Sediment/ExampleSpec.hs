{-# LANGUAGE OverloadedStrings #-}

-- | The example of the module "Sediment", compiled and run, so that the
-- documentation cannot go stale.
module Sediment.ExampleSpec (spec) where

import Data.ByteString (ByteString)
import Sediment qualified as S
import Sediment.Folder (withFolder)
import Test.Hspec hiding (example)

-- One run table, @balances@: an 8-byte key, a value of any size. The
-- newer value wins; an empty value deletes the key.
schema :: S.Schema
schema =
  S.Schema
    { S.arrays = [],
      S.slots = [],
      S.indexes = [],
      S.runs = [S.RunSpec {S.name = "balances", S.keySize = 8, S.combine = \_key _older newer -> newer}]
    }

options :: S.Options
options = S.Options {S.keep = 100, S.foldEvery = 144, S.joinAbove = 2 * 1024 * 1024 * 1024}

-- A step: block number @n@ sets one key.
step :: Word -> ByteString -> S.Step
step n value =
  S.Step
    { S.id = S.StepId {S.height = fromIntegral n, S.hash = "hash" <> value},
      S.appended = [],
      S.grown = [],
      S.fills = [],
      S.bounds = [],
      S.entries = [],
      S.records = [("balances", [("account1", value)])],
      S.tags = []
    }

example :: FilePath -> IO (Maybe ByteString)
example folder = do
  Right store <- S.open folder schema options
  Just balances <- pure (S.runTable store "balances")
  _ <- S.withPushed store (step 0 "ten") (const (pure ()))
  _ <- S.withPushed store (step 1 "twelve") (const (pure ()))
  _ <- S.maintain store
  answer <- S.withView store (\view -> S.find view balances "account1")
  S.close store
  pure answer

spec :: Spec
spec =
  describe "the example of Sediment" $
    it "reads the newest value of a key" $
      withFolder example `shouldReturn` Just "twelve"
