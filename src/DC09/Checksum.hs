module DC09.Checksum (checksum) where

import Data.ByteString (ByteString)
import Data.Word (Word16)

checksum :: ByteString -> Word16
checksum _ = 0
