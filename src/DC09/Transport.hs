{-# LANGUAGE OverloadedStrings #-}

-- | The two protocols a frame travels over and the address of the other
-- side, as a user gives it (SPECIFICATION.md, RCV-11, TX-06).
module DC09.Transport (Protocol (..), protocolName, Endpoint (..), parseEndpoint) where

import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text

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
parseEndpoint text = case break (== ']') text of
  ('[' : address, ']' : ':' : number) | validPort number -> Right (Endpoint address number)
  _ -> case break (== ':') (reverse text) of
    (reversedPort, ':' : reversedHost)
      | validPort (reverse reversedPort) && not (null reversedHost) && ':' `notElem` reversedHost ->
          Right (Endpoint (reverse reversedHost) (reverse reversedPort))
    _ -> Left ("HOST:PORT expected, such as 127.0.0.1:5000 or [::1]:5000, not " <> Text.pack text)
  where
    validPort number = not (null number) && all isDigit number && length number <= 5
