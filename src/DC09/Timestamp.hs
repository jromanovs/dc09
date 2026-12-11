{-# LANGUAGE OverloadedStrings #-}

-- | The timestamp of a frame and the window around the receiver's clock
-- (SPECIFICATION.md, section 5).
module DC09.Timestamp
  ( Timestamp
  , Window (..)
  , defaultWindow
  , toTimestamp
  , timestampTime
  , formatTimestamp
  , timestampParser
  , parseTimestamp
  , onTime
  ) where

import DC09.Refusal (Parser, Refusal, parseWith, refuse, within)
import DC09.Refusal qualified as Refusal
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (ord)
import Data.Time
  ( NominalDiffTime
  , TimeOfDay (..)
  , UTCTime (..)
  , diffUTCTime
  , fromGregorianValid
  , makeTimeOfDayValid
  , secondsToDiffTime
  , timeOfDayToTime
  , timeToTimeOfDay
  , toGregorian
  )
import Data.Word (Word8)
import Text.Megaparsec (count, eof, getOffset)
import Text.Megaparsec.Byte (char, digitChar)

-- | A time in UTC to the whole second, the precision of the wire.
newtype Timestamp = Timestamp UTCTime
  deriving (Eq, Ord, Show)

-- | How far a timestamp may be from the receiver's clock (TIM-02).
data Window = Window {ahead :: NominalDiffTime, behind :: NominalDiffTime}
  deriving (Eq, Show)

defaultWindow :: Window
defaultWindow = Window {ahead = 20, behind = 40}

-- | The time without the fraction of a second.
toTimestamp :: UTCTime -> Timestamp
toTimestamp (UTCTime day time) = Timestamp (UTCTime day (secondsToDiffTime (floor time)))

timestampTime :: Timestamp -> UTCTime
timestampTime (Timestamp time) = time

-- | @_HH:MM:SS,MM-DD-YYYY@ (TIM-01).
formatTimestamp :: Timestamp -> ByteString
formatTimestamp (Timestamp (UTCTime day time)) =
  Char8.pack
    ( concat
        [ "_"
        , two hour
        , ":"
        , two minute
        , ":"
        , two (floor second :: Int)
        , ","
        , two month
        , "-"
        , two dayOfMonth
        , "-"
        , padded 4 year
        ]
    )
  where
    (year, month, dayOfMonth) = toGregorian day
    TimeOfDay hour minute second = timeToTimeOfDay time
    two :: (Show a) => a -> String
    two = padded 2
    padded width number = let digits = show number in replicate (width - length digits) '0' <> digits

-- | Reads a timestamp; a date or time that does not exist is refused with
-- the field "timestamp" (TIM-01).
timestampParser :: Parser Timestamp
timestampParser = within Refusal.Timestamp "_HH:MM:SS,MM-DD-YYYY expected" $ do
  start <- getOffset
  _ <- char (ascii '_')
  hour <- number 2 <* char (ascii ':')
  minute <- number 2 <* char (ascii ':')
  second <- number 2 <* char (ascii ',')
  month <- number 2 <* char (ascii '-')
  day <- number 2 <* char (ascii '-')
  year <- number 4
  case ( fromGregorianValid (toInteger year) month day
       , makeTimeOfDayValid hour minute (fromIntegral second)
       ) of
    (Just date, Just time)
      | second < 60 -> pure (Timestamp (UTCTime date (timeOfDayToTime time)))
    _ -> refuse Refusal.Timestamp start "a date and time that exist expected"
  where
    number :: Int -> Parser Int
    number width = foldl (\total digit -> total * 10 + fromIntegral (digit - ascii '0')) 0 <$> count width digitChar

-- | A timestamp alone, as the whole input.
parseTimestamp :: ByteString -> Either Refusal Timestamp
parseTimestamp = parseWith Refusal.Timestamp 0 (timestampParser <* eof)

-- | Whether a timestamp lies in the window around the receiver's clock.
onTime :: Window -> UTCTime -> Timestamp -> Bool
onTime window clock (Timestamp time) =
  let difference = diffUTCTime time clock
   in difference <= ahead window && negate difference <= behind window

ascii :: Char -> Word8
ascii = fromIntegral . ord
