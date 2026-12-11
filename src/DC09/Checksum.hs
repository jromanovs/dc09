-- | The checksum of a frame (SPECIFICATION.md, CRC-01).
module DC09.Checksum (checksum) where

import Data.Bits (shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Word (Word16)

-- | CRC-16 as DC-07 defines it: reflected polynomial 0xA001, initial value
-- zero, the catalogue entry CRC-16/ARC.
--
-- >>> import Data.ByteString.Char8 qualified as Char8
-- >>> checksum (Char8.pack "123456789")
-- 47933
checksum :: ByteString -> Word16
checksum = ByteString.foldl' addByte 0
  where
    addByte crc byte = foldl' (const . shiftBit) (crc `xor` fromIntegral byte) bitsPerByte
    shiftBit crc
      | crc .&. 1 == 1 = (crc `shiftR` 1) `xor` 0xA001
      | otherwise = crc `shiftR` 1
    bitsPerByte = [1 .. 8 :: Int]
