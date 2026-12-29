module Sediment.LockSpec (spec) where

import Control.Exception (bracket)
import Sediment.Folder (withFolder)
import Sediment.Lock (LockFailure (..), releaseLock, takeLock)
import System.FilePath ((</>))
import System.Posix.IO (closeFd, dup)
import Test.Hspec

spec :: Spec
spec =
  describe "the lock of a folder" $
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
