{-# LANGUAGE OverloadedStrings #-}

-- | Reads from the page cache first, and the attempts of a thread to run
-- with its bytes in memory only.
module Sediment.CacheFirstSpec (spec) where

import Control.Concurrent.Async (async, wait)
import Control.Exception (ErrorCall (..), bracket, throwIO, try)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (createAndTrim)
import Sediment.CacheFirst
import Sediment.Folder (withFolder)
import System.FilePath ((</>))
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import Test.Hspec

spec :: Spec
spec = do
  attemptSpec
  readSpec

attemptSpec :: Spec
attemptSpec = describe "fromMemory" $ do
  it "gives the value of an action that reads nothing from the drive" $
    fromMemory (pure (7 :: Int)) `shouldReturn` Just 7
  it "gives nothing when the action would read from the drive" $
    fromMemory (fromDrive (pure (7 :: Int))) `shouldReturn` Nothing
  it "leaves a read from the drive outside an attempt to run" $
    fromDrive (pure (7 :: Int)) `shouldReturn` 7
  it "runs an attempt inside an attempt as a part of it: a read from the drive ends the outer one" $
    fromMemory (fromMemory (fromDrive (pure (7 :: Int)))) `shouldReturn` Nothing
  it "says that the thread is in an attempt while it runs one" $
    fromMemory inMemoryOnly `shouldReturn` Just True
  it "says that the thread is out of the attempt once a read from the drive ended it" $ do
    _ <- fromMemory (fromDrive (pure ()))
    inMemoryOnly `shouldReturn` False
  it "lets another error of the action through, and the thread out of the attempt" $ do
    result <- try (fromMemory (throwIO (ErrorCall "no disk") :: IO ()))
    result `shouldBe` Left (ErrorCall "no disk")
    inMemoryOnly `shouldReturn` False
  it "lets a thread that an attempt starts read from the drive" $
    fromMemory (async (fromDrive (pure (7 :: Int))) >>= wait) `shouldReturn` Just 7

readSpec :: Spec
readSpec = describe "readAt" $ do
  it "reads the bytes at a place of a file" $
    withTenBytes (\read' -> read' 3 4) `shouldReturn` "3456"
  it "gives the bytes up to the end of the file" $
    withTenBytes (\read' -> read' 8 5) `shouldReturn` "89"
  it "gives the bytes of a file just written in an attempt, from memory" $
    withTenBytes (\read' -> fromMemory (read' 0 10)) `shouldReturn` Just "0123456789"
  where
    -- A file of ten bytes, "0123456789", and a read of it that gives the
    -- bytes that one call of readAt gives
    withTenBytes action =
      withFolder $ \folder -> do
        BS.writeFile (folder </> "ten") "0123456789"
        bracket (openFd (folder </> "ten") ReadOnly defaultFileFlags) closeFd $ \fd ->
          action (\offset count -> createAndTrim count (\buffer -> readAt "ten" fd buffer count offset))
