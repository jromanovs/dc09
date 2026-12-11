-- | Hexadecimal digits: read in either case, written in upper case
-- (SPECIFICATION.md, FRM-08).
module DC09.Hex (decodeHex, encodeHex, isHexDigit, hexValue, showHex, showDecimal) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Word (Word8)

-- | Upper-case hexadecimal text of the bytes, two characters per byte.
encodeHex :: ByteString -> ByteString
encodeHex = ByteString.concatMap (\byte -> ByteString.pack [digit (byte `shiftR` 4), digit (byte .&. 15)])

-- | The bytes of hexadecimal text in either case, or 'Nothing' for an odd
-- length or a character that is not a digit.
--
-- >>> :set -XOverloadedStrings
-- >>> decodeHex "0aFf"
-- Just "\n\255"
decodeHex :: ByteString -> Maybe ByteString
decodeHex text
  | odd (ByteString.length text) = Nothing
  | otherwise = ByteString.pack <$> pairs (ByteString.unpack text)
  where
    pairs (high : low : rest) = (:) <$> byte high low <*> pairs rest
    pairs _ = Just []
    byte high low = (\h l -> h `shiftL` 4 .|. l) <$> hexValue high <*> hexValue low

isHexDigit :: Word8 -> Bool
isHexDigit = (/= Nothing) . hexValue

-- | The value of one hexadecimal digit in either case.
hexValue :: Word8 -> Maybe Word8
hexValue character
  | character >= 0x30 && character <= 0x39 = Just (character - 0x30)
  | character >= 0x41 && character <= 0x46 = Just (character - 0x37)
  | character >= 0x61 && character <= 0x66 = Just (character - 0x57)
  | otherwise = Nothing

-- | A number as upper-case hexadecimal text of the given width.
--
-- >>> showHex 4 47933
-- "BB3D"
showHex :: Int -> Integer -> ByteString
showHex width number =
  ByteString.pack
    [digit (fromIntegral ((number `shiftR` (4 * place)) .&. 15)) | place <- [width - 1, width - 2 .. 0]]

-- | A number as decimal digits of the given width, with leading zeros.
--
-- >>> showDecimal 4 7
-- "0007"
showDecimal :: Int -> Integer -> ByteString
showDecimal width number =
  ByteString.pack
    [0x30 + fromIntegral ((number `div` (10 ^ place)) `mod` 10) | place <- [width - 1, width - 2 .. 0]]

digit :: Word8 -> Word8
digit value
  | value < 10 = 0x30 + value
  | otherwise = 0x37 + value
