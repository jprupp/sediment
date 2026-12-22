-- | An empty folder for the files of a test, deleted when the test ends.
module Sediment.Folder
  ( withFolder,
  )
where

import Control.Exception (bracket)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)

-- | Runs an action with a new empty folder, under the temporary folder of
-- the system, and deletes the folder and what it holds after it.
withFolder :: (FilePath -> IO a) -> IO a
withFolder action = do
  temporary <- getTemporaryDirectory
  bracket (mkdtemp (temporary </> "sediment-test-")) removeDirectoryRecursive action
