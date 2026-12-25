-- | Nostr writes IDs, keys and signatures as lowercase hex text.
module Nostr.Hex (fromHex, toHex) where

import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Short (ShortByteString)
import Data.ByteString.Short qualified as Short
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Data.Word (Word8)

toHex :: ShortByteString -> Text
toHex = T.decodeLatin1 . B.toStrict . Builder.toLazyByteString . Builder.byteStringHex . Short.fromShort

-- | Reads exactly this number of bytes. Refuses uppercase letters, as NIP-01 demands.
fromHex :: Int -> Text -> Maybe ShortByteString
fromHex size text
  | B.length digits == 2 * size && B.all isHexDigit digits =
      Just (Short.pack [16 * digit (2 * i) + digit (2 * i + 1) | i <- [0 .. size - 1]])
  | otherwise = Nothing
  where
    digits = T.encodeUtf8 text
    digit = hexValue . B.index digits

isHexDigit :: Word8 -> Bool
isHexDigit c = (c >= 48 && c <= 57) || (c >= 97 && c <= 102) -- 0-9, a-f

hexValue :: Word8 -> Word8
hexValue c
  | c <= 57 = c - 48
  | otherwise = c - 87
