-- | The files that the process of the specs holds open, as
-- @\/proc\/self\/fd@ gives them: for the specs that check that a step
-- closes what it opened, also when it is refused or throws. A count of
-- every descriptor of the process would change with the specs that run
-- at the same time; the files of a folder of one spec do not.
module Sediment.OpenedFiles
  ( openedPaths,
    filesOpenIn,
    closeOpenIn,
  )
where

import Control.Exception (IOException, try)
import Data.List (isPrefixOf)
import System.Directory (canonicalizePath, getSymbolicLinkTarget, listDirectory)
import System.FilePath ((</>))
import System.Posix.IO (closeFd)
import System.Posix.Types (Fd (..))
import Text.Read (readMaybe)

-- | The paths of the descriptors that the process holds now. The system
-- names a descriptor of a deleted file "PATH (deleted)".
openedPaths :: IO [FilePath]
openedPaths = map snd <$> descriptors

-- | The descriptors that the process holds now, each with its path.
descriptors :: IO [(Fd, FilePath)]
descriptors = do
  numbers <- listDirectory "/proc/self/fd"
  -- A descriptor may be closed between the list and its link
  links <- mapM (\number -> try (getSymbolicLinkTarget ("/proc/self/fd" </> number))) numbers
  pure [(Fd fd, path) | (number, Right path) <- zip numbers (links :: [Either IOException FilePath]), Just fd <- [readMaybe number]]

-- | The files under a folder that the process holds open, the folders
-- in it included.
filesOpenIn :: FilePath -> IO [FilePath]
filesOpenIn folder = map snd <$> descriptorsIn folder

-- | Closes every descriptor of a file under a folder: after a case that
-- leaves open descriptors that no value of it closes, such as locks
-- that it does not release. Never after
-- a case that leaves a file to a 'System.IO.Handle', which the collector
-- would close a second time, maybe as another file by then.
closeOpenIn :: FilePath -> IO ()
closeOpenIn folder = mapM_ (closeFd . fst) =<< descriptorsIn folder

-- | The descriptors of the files under a folder, with their paths.
descriptorsIn :: FilePath -> IO [(Fd, FilePath)]
descriptorsIn folder = do
  inside <- canonicalizePath folder
  filter (((inside <> "/") `isPrefixOf`) . snd) <$> descriptors
