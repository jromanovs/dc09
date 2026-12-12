{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | The two protocols a frame travels over and the address of the other
-- side, as a user gives it (SPECIFICATION.md, RCV-11, TX-06).
module DC09.Transport (Protocol (..), protocolName, Endpoint (..), parseEndpoint) where

import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Read (readMaybe)

data Protocol = Tcp | Udp
  deriving (Eq, Show)

protocolName :: Protocol -> Text
protocolName Tcp = "tcp"
protocolName Udp = "udp"

data Endpoint = Endpoint {host :: String, port :: String}
  deriving (Eq, Show)

-- | @HOST:PORT@, or @[ADDRESS]:PORT@ for an IPv6 address.
--
-- >>> parseEndpoint "[::1]:5000"
-- Right (Endpoint {host = "::1", port = "5000"})
parseEndpoint :: String -> Either Text Endpoint
parseEndpoint given = case Text.breakOnEnd ":" text of
  (front, number)
    | validPort number
    , Just host' <- hostOf (Text.dropEnd 1 front) ->
        Right (Endpoint (Text.unpack host') (Text.unpack number))
  _ -> Left ("HOST:PORT expected, such as 127.0.0.1:5000 or [::1]:5000, not " <> text)
  where
    text = Text.pack given
    hostOf candidate
      | Just inner <- Text.stripPrefix "[" candidate >>= Text.stripSuffix "]"
      , not (Text.null inner) =
          Just inner
      | not (Text.null candidate) && not (":" `Text.isInfixOf` candidate) = Just candidate
      | otherwise = Nothing
    validPort number =
      not (Text.null number)
        && Text.all isDigit number
        && Text.compareLength number 5 /= GT
        && maybe False (\value -> value >= 1 && value <= (65535 :: Int)) (readMaybe (Text.unpack number))
