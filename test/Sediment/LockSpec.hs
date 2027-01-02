{-# LANGUAGE OverloadedRecordDot #-}

module Sediment.LockSpec (spec) where

import Control.Exception (bracket)
import Sediment.Folder (withFolder)
import Sediment.Handle (Options (..), Sediment (..), close, open)
import Sediment.Lock (LockFailure (..), releaseLock, takeLock)
import Sediment.Schema (Schema (..))
import System.FilePath ((</>))
import System.Posix.IO (closeFd, dup)
import Test.Hspec

spec :: Spec
spec =
  describe "the lock of a folder" $ do
    it "is free once released, though a copy of its descriptor is open" $
      withFolder $ \folder -> do
        let path = folder </> "writer.lock"
            take' = takeLock path >>= either (fail . show) pure
        lock <- take'
        -- what a program has that another thread is about to start: it closes the
        -- copy only when it begins to run
        bracket (dup lock) closeFd $ \_ -> do
          takeLock path `shouldReturn` Left (LockHeld path)
          releaseLock lock
          take' >>= releaseLock
    it "is free once a handle is closed, though a copy of its descriptor is open" $
      withFolder $ \folder -> do
        let empty = Schema [] [] [] []
            opts = Options {keep = 2, foldEvery = 1, joinAbove = 1024}
            open' = open folder empty opts >>= either (fail . show) pure
        s <- open'
        bracket (dup s.lock) closeFd $ \_ -> do
          close s
          open' >>= close
