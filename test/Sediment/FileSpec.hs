{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Files read at a place, and the check of their sizes when they open.
module Sediment.FileSpec (spec) where

import Control.Exception (IOException, bracket, try)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Sediment.File
import Sediment.Folder (withFolder)
import System.FilePath ((</>))
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import Test.Hspec

spec :: Spec
spec = do
  describe "positionedFile" $ do
    it "reads the bytes at a place of a file" $
      withTenBytes $ \file ->
        file.range 3 4 `shouldReturn` "3456"
    it "gives the bytes up to the end of the file, and none past it" $
      withTenBytes $ \file ->
        file.range 8 5 `shouldReturn` "89"
    it "gives no byte for a read at the end of the file" $
      withTenBytes $ \file ->
        file.range 10 1 `shouldReturn` ""
    it "throws an error that names the file when the system refuses the read" $
      withFolder $ \folder -> do
        BS.writeFile (folder </> "ten") "0123456789"
        fd <- openFd (folder </> "ten") ReadOnly defaultFileFlags
        closeFd fd
        -- A descriptor that is closed: the system refuses the read
        result <- try ((positionedFile (folder </> "ten") 10 fd).range 0 4)
        either (\problem -> "ten" `isInfixOf` show (problem :: IOException)) (const False) result `shouldBe` True
  describe "openParts" $ do
    it "opens files of at least or exactly their sizes" $
      withFolder $ \folder -> do
        BS.writeFile (folder </> "ten") "0123456789"
        Right opened <- openParts [(folder </> "ten", AtLeast 4), (folder </> "ten", Exactly 10)]
        mapM (\(_, file) -> file.size) opened `shouldReturn` [10, 10]
        mapM_ (closeFd . fst) opened
    it "refuses a file shorter than its counts, and one of another size than it must have, with the path" $
      withFolder $ \folder -> do
        BS.writeFile (folder </> "ten") "0123456789"
        Left (path, _) <- openParts [(folder </> "ten", AtLeast 11)]
        path `shouldBe` folder </> "ten"
        openParts [(folder </> "ten", Exactly 9)] >>= (`shouldSatisfy` isLeft) . fmap (map (const ()))
    it "refuses a file that is not there" $
      withFolder $ \folder ->
        openParts [(folder </> "none", AtLeast 0)] >>= (`shouldSatisfy` isLeft) . fmap (map (const ()))
  where
    withTenBytes action =
      withFolder $ \folder -> do
        BS.writeFile (folder </> "ten") "0123456789"
        bracket (openFd (folder </> "ten") ReadOnly defaultFileFlags) closeFd $ \fd ->
          action (positionedFile (folder </> "ten") 10 fd)
