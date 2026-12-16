{-# LANGUAGE OverloadedStrings #-}

module DC09.ServiceSpec (spec) where

import DC09.Cipher (Key)
import DC09.Frame (Address (..), Frame (..), Kind (..), Token (..), encode)
import DC09.Generators (hexNumber, noon, otherKey, sequenceOf, testKey, wire)
import DC09.Receiver (Reception (..))
import DC09.Service (accountOf, respond, resultValue, verdict)
import DC09.Timestamp (toTimestamp)
import DC09.Transport (Protocol (..))
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Time (addUTCTime)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "frames of the service" $ do
  it "SRV-04 reads the account of a frame from its header, of an encrypted one without its key" $
    (accountOf plain, accountOf (sealed testKey), accountOf "not a frame")
      `shouldBe` (Just account', Just account', Nothing)
  it "SRV-05 acknowledges an encrypted event with the key of the test, and a plain event as well" $
    fmap (answerKind . respond (Just testKey) account' noon pad) [sealed testKey, plain]
      `shouldBe` [Just (Ack, True), Just (Ack, False)]
  it "SRV-05 gives no answer to an event encrypted with another key, and says why" $ do
    let reception = respond (Just testKey) account' noon pad (sealed otherKey)
    (answerKind reception, verdict noon reception)
      `shouldBe` (Nothing, "Refused, no answer: the key of the PE is not the key of this test.")
  it
    "SRV-05 refuses an event whose time is out of the window and names how far the clock of the PE is off"
    $ do
      let late = addUTCTime 192 noon
          reception = respond (Just testKey) account' late pad (sealed testKey)
      (answerKind reception, verdict late reception)
        `shouldBe` ( Just (Nak, False)
                   , "Refused, NAK sent: the clock of the PE is 3 min 12 s slow. Set the clock in the PE."
                   )
  it "SRV-05 says that a plain event was accepted unencrypted" $
    verdict noon (respond (Just testKey) account' noon pad plain) `shouldBe` "Accepted. Not encrypted."
  it "SRV-10 gives the time of a result in UTC, for the page to show by the visitor's clock" $
    case resultValue noon Tcp "198.51.100.24:51022" Nothing (respond Nothing account' noon pad plain) of
      Object fields -> KeyMap.lookup "time" fields `shouldBe` Just (String "2026-09-25T14:12:04Z")
      _ -> expectationFailure "the result is not an object"
  where
    account' = hexNumber "1234"
    pad = "0123456789abcdef"
    answerKind = fmap (\(reply, _) -> (kind (token reply), encrypted (token reply))) . answer

plain :: ByteString
plain = wire "\"SIA-DCS\"0001L0#1234[#1234|NBA1]"

-- | A burglary event of account 1234 at noon, encrypted with the key.
sealed :: Key -> ByteString
sealed key' =
  fromRight "" $
    encode
      (Just key')
      "0123456789abcdef"
      ( Frame
          (Token SiaDcs True)
          (Address (sequenceOf 2) Nothing (hexNumber "0") (hexNumber "1234"))
          "#1234|NBA1"
          []
          (Just (toTimestamp noon))
      )
