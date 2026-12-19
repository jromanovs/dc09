{-# LANGUAGE OverloadedStrings #-}

module DC09.ServiceSpec (spec) where

import DC09.Cipher (Key)
import DC09.Frame (Address (..), Decoded (..), Frame (..), Kind (..), Token (..), decode, encode)
import DC09.Generators (hexNumber, noon, otherKey, sealedContent, sequenceOf, testKey, wire)
import DC09.Receiver (Forced (..), Mode (..), Reception (..), force)
import DC09.Service (accountOf, frameHandler, respond, resultValue, verdict)
import DC09.Session (Choice (..), SessionId (..), answerIn, defaultRules, newStore, startIn)
import DC09.Timestamp (toTimestamp)
import DC09.Transport (Protocol (..))
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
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
  it "SRV-05 says when the key of the test opens a frame and names the fault found in it" $ do
    let reception = respond (Just testKey) account' noon pad unstamped
    (answerKind reception, verdict noon reception)
      `shouldBe` ( Nothing
                 , "Refused, no answer: the key of the account opens the frame; timestamp: _HH:MM:SS,MM-DD-YYYY expected."
                 )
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
    case resultValue noon Tcp "198.51.100.24:51022" Nothing Nothing (respond Nothing account' noon pad plain) of
      Object fields -> KeyMap.lookup "time" fields `shouldBe` Just (String "2026-09-25T14:12:04Z")
      _ -> expectationFailure "the result is not an object"
  it "SRV-12 marks a forced answer in its result, not accepted, and says what the PE should do" $
    case resultValue noon Tcp "198.51.100.24:51022" Nothing (Just ForcedNak) forced of
      Object fields ->
        fmap (`KeyMap.lookup` fields) ["forced", "accepted", "verdict"]
          `shouldBe` [ Just (String "nak")
                     , Just (Bool False)
                     , Just
                         ( String
                             "Answered on purpose: NAK. The PE should send the message again with the time of this receiver."
                         )
                     ]
      _ -> expectationFailure "the result is not an object"
  it "SRV-12 sends the forced answer of a test for the count set, then the rules' answer" $ do
    store <- newStore
    _ <- startIn store defaultRules noon "198.51.100.1" (SessionId "a") Nothing (Own account')
    _ <- answerIn store (SessionId "a") (Forcing ForcedNak (Just 1))
    let handle =
          frameHandler
            store
            defaultRules
            (pure noon)
            (\size -> pure (ByteString.replicate size 7))
            Nothing
            Tcp
            "peer"
    (first, _) <- handle plain
    (second, _) <- handle plain
    fmap (fmap kindOf) [first, second] `shouldBe` [Just (Just Nak), Just (Just Ack)]
  where
    account' = hexNumber "1234"
    forced = force ForcedNak noon (respond Nothing account' noon pad plain)
    kindOf bytes = either (const Nothing) (Just . kind . token . frame) (decode (const []) bytes)
    pad = "0123456789abcdef"
    answerKind = fmap (\(reply, _) -> (kind (token reply), encrypted (token reply))) . answer

plain :: ByteString
plain = wire "\"SIA-DCS\"0001L0#1234[#1234|NBA1]"

-- | A burglary event of account 1234 encrypted with the test key, without
-- the timestamp an encrypted frame must carry.
unstamped :: ByteString
unstamped = wire (sealedContent testKey "\"*SIA-DCS\"0002L0#1234" "abcd|#1234|NBA1]")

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
