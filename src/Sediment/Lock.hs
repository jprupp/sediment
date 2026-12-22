{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Sediment.Lock
-- Copyright   : (c) JP Rupp
-- License     : MIT
-- Stability   : experimental
-- Portability : POSIX
--
-- The lock of the one writer of a folder, @writer.lock@
-- ("Sediment.Names"): @flock@, exclusive, not waiting. The handle
-- (module Sediment) and the first build ("Sediment.Build") take it, so that
-- a build and a writer never share a folder. The system lets it go when
-- the descriptor is closed, also when the process dies.
module Sediment.Lock
  ( LockFailure (..),
    takeLock,
    releaseLock,
  )
where

import Control.Exception (IOException, try)
import Data.Bits ((.|.))
import Foreign.C.Error (Errno, eAGAIN, eINTR, eWOULDBLOCK, errnoToIOError, getErrno)
import Foreign.C.Types (CInt (..))
import System.IO.Error (ioeGetErrorString)
import System.Posix.IO (OpenFileFlags (cloexec, creat), OpenMode (ReadWrite), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))

-- | Why the lock was not taken.
data LockFailure
  = -- | another process, or another handle of this one, holds the lock
    LockHeld !FilePath
  | -- | the lock could not be made or locked, and why
    LockFailed !FilePath !String
  deriving (Eq, Show)

-- | Takes the lock of this path, made if it is not there, at once or
-- not at all: the descriptor that holds it.
takeLock :: FilePath -> IO (Either LockFailure Fd)
takeLock path =
  try @IOException (openFd path ReadWrite defaultFileFlags {creat = Just 0o644, cloexec = True}) >>= \case
    Left e -> pure (Left (LockFailed path (ioeGetErrorString e)))
    Right fd ->
      flockNow fd >>= \case
        Nothing -> pure (Right fd)
        Just errno -> do
          closeFd fd
          pure . Left $
            if errno `elem` [eWOULDBLOCK, eAGAIN]
              then LockHeld path
              else LockFailed path (ioeGetErrorString (errnoToIOError "flock" errno Nothing (Just path)))

-- | Lets the lock go: closes its descriptor.
releaseLock :: Fd -> IO ()
releaseLock = closeFd

-- | @flock(LOCK_EX | LOCK_NB)@ on a descriptor: 'Nothing' once it holds,
-- or the error of the system. A signal during the call makes it again.
flockNow :: Fd -> IO (Maybe Errno)
flockNow fd@(Fd raw) = do
  result <- c_flock raw (lockExclusive .|. lockNonBlocking)
  if result == 0
    then pure Nothing
    else getErrno >>= \errno -> if errno == eINTR then flockNow fd else pure (Just errno)

foreign import capi unsafe "sys/file.h flock" c_flock :: CInt -> CInt -> IO CInt

foreign import capi "sys/file.h value LOCK_EX" lockExclusive :: CInt

foreign import capi "sys/file.h value LOCK_NB" lockNonBlocking :: CInt
