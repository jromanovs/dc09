-- | The characters of Windows-1252, which data blocks may carry
-- (SPECIFICATION.md, FRM-06, annex E of the standard). The text libraries
-- have no decoder for it: the 27 characters between 0x80 and 0x9F that
-- differ from Latin-1 are this table.
module DC09.Windows1252 (unassigned, toChar, fromString) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (chr, ord)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)

-- | The five bytes Windows-1252 leaves without a character.
unassigned :: Word8 -> Bool
unassigned = (`elem` [0x81, 0x8D, 0x8F, 0x90, 0x9D])

-- | The character of a byte; an unassigned byte gives the replacement
-- character.
--
-- >>> toChar 0x80
-- '\8364'
toChar :: Word8 -> Char
toChar byte
  | unassigned byte = '\xFFFD'
  | otherwise = fromMaybe (chr (fromIntegral byte)) (lookup byte differences)

-- | The bytes of a text a user gives, when Windows-1252 has every
-- character of it.
--
-- >>> fromString "NRP \x20AC"
-- Just "NRP \128"
-- >>> fromString "\x0101"
-- Nothing
fromString :: String -> Maybe ByteString
fromString = fmap ByteString.pack . traverse fromChar

fromChar :: Char -> Maybe Word8
fromChar character = case [byte | (byte, other) <- differences, other == character] of
  byte : _ -> Just byte
  []
    | ord character < 0x80 || (ord character >= 0xA0 && ord character <= 0xFF) ->
        Just (fromIntegral (ord character))
    | otherwise -> Nothing

differences :: [(Word8, Char)]
differences =
  [ (0x80, '\x20AC')
  , (0x82, '\x201A')
  , (0x83, '\x0192')
  , (0x84, '\x201E')
  , (0x85, '\x2026')
  , (0x86, '\x2020')
  , (0x87, '\x2021')
  , (0x88, '\x02C6')
  , (0x89, '\x2030')
  , (0x8A, '\x0160')
  , (0x8B, '\x2039')
  , (0x8C, '\x0152')
  , (0x8E, '\x017D')
  , (0x91, '\x2018')
  , (0x92, '\x2019')
  , (0x93, '\x201C')
  , (0x94, '\x201D')
  , (0x95, '\x2022')
  , (0x96, '\x2013')
  , (0x97, '\x2014')
  , (0x98, '\x02DC')
  , (0x99, '\x2122')
  , (0x9A, '\x0161')
  , (0x9B, '\x203A')
  , (0x9C, '\x0153')
  , (0x9E, '\x017E')
  , (0x9F, '\x0178')
  ]
