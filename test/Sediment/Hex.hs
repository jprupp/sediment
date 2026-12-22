-- | Bytes from the hex that a test writes out. A test writes its bytes
-- as hex, and not as a Haskell string, so that each byte is two digits
-- that a reader can check.
--
-- Hex that does not decode is a mistake in the test, so 'hex' stops the
-- test on it.
module Sediment.Hex
  ( hex,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (digitToInt, isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T

-- | Bytes from their hex: two digits a byte, the high digit first.
hex :: Text -> ByteString
hex text
  | odd (length digits) || not (all isHexDigit digits) = error ("not hex: " <> digits)
  | otherwise = BS.pack (pairs digits)
  where
    digits = T.unpack text
    pairs (high : low : rest) = fromIntegral (digitToInt high * 16 + digitToInt low) : pairs rest
    pairs _ = []
