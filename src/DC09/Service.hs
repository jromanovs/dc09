{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the service does with a frame (SPECIFICATION.md, section 12): it
-- finds the test that holds the account and answers with the receiver of
-- section 6 and the key of that test; a frame of an account that no test
-- holds gets no answer and is not kept (SRV-04, SRV-05).
module DC09.Service (accountOf, respond, verdict, resultValue, frameHandler) where

import DC09.Cipher (Key)
import DC09.Event (Names)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Token (..)
  , openedByKey
  , readEnvelope
  , readHeader
  )
import DC09.Receiver
  ( Forced (..)
  , Reception (..)
  , Settings (..)
  , defaultSettings
  , force
  , forcedName
  , receive
  )
import DC09.Refusal (Refusal (..), describeRefusal)
import DC09.Refusal qualified as Field
import DC09.Report (heardRecord, recordValue)
import DC09.Session (Rules, Store, claimIn, forAccount, lookupIn, recordIn, sessionId)
import DC09.Session qualified as Session
import DC09.Timestamp (timestampTime)
import DC09.Transport (Protocol)
import Data.Aeson (Value, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, diffUTCTime)

-- | The account of a frame, from its header, which is never encrypted.
accountOf :: ByteString -> Maybe HexNumber
accountOf given = either (const Nothing) (fmap (account . snd) . readHeader) (readEnvelope bytes)
  where
    bytes = if "\r\n" `ByteString.isSuffixOf` given then ByteString.dropEnd 1 given else given

-- | The receiver's answer for a test of the account: with its key when it
-- has one, and plain events acknowledged too, as the key is the visitor's
-- choice (SRV-05).
respond :: Maybe Key -> HexNumber -> UTCTime -> ByteString -> ByteString -> Reception
respond key' account' = receive settings
  where
    settings =
      defaultSettings
        { accountKeys = Map.fromList [(account', [k]) | Just k <- [key']]
        , plainAccounts = Set.singleton account'
        }

-- | What happened to the frame, in words for the page.
verdict :: UTCTime -> Reception -> Text
verdict clock reception = case (outcome reception, fmap fst (answer reception)) of
  (Right decoded, Just reply) -> case kind (token reply) of
    Ack -> "Accepted." <> if encrypted (token (frame decoded)) then "" else " Not encrypted."
    Nak -> "Refused, NAK sent: " <> clockOff (frame decoded) <> " Set the clock in the PE."
    _ -> "Refused, DUH sent: this receiver does not take this kind of message."
  (Right decoded, Nothing)
    | checksumReceived (envelope decoded) /= checksumComputed (envelope decoded) -> wrongChecksum
    | otherwise -> "Refused, no answer."
  (Left refusal, Just _) -> "Refused, DUH sent: " <> describeRefusal refusal
  (Left refusal, Nothing)
    | openedByKey refusal -> "Refused, no answer: " <> reason refusal <> "."
    | field refusal == Field.Decryption ->
        "Refused, no answer: the key of the PE is not the key of this test."
    | field refusal == Field.Key -> "Refused, no answer: the PE encrypts, but this test has no key."
    | field refusal == Field.Checksum -> wrongChecksum
    | otherwise -> "Refused, no answer: " <> describeRefusal refusal
  where
    wrongChecksum = "Refused, no answer: the checksum is wrong. The PE should send the message again."
    clockOff frame' = case timestamp frame' of
      Nothing -> "the message has no time."
      Just stamp ->
        let off = round (diffUTCTime (timestampTime stamp) clock) :: Integer
         in "the clock of the PE is " <> duration (abs off) <> (if off > 0 then " fast." else " slow.")
    duration seconds
      | seconds < 60 = Text.pack (show seconds) <> " s"
      | otherwise =
          Text.pack (show (seconds `div` 60)) <> " min " <> Text.pack (show (seconds `mod` 60)) <> " s"

-- | A result as the page receives it: the time in UTC, which the page shows
-- by the visitor's clock (SRV-10), the verdict, the answer forced on
-- purpose if any (SRV-12) and the frame as @listen@ reports it.
resultValue :: UTCTime -> Protocol -> Text -> Maybe Names -> Maybe Forced -> Reception -> Value
resultValue clock protocol' peer names forced reception =
  object
    [ "time" .= clock
    , "accepted" .= (isNothing forced && maybe False ((== Ack) . kind . token . fst) (answer reception))
    , "verdict" .= maybe (verdict clock reception) forcedVerdict forced
    , "forced" .= fmap forcedName forced
    , "frame" .= recordValue (heardRecord protocol' peer names reception)
    ]

-- | What a forced answer asks of the PE, in words for the page.
forcedVerdict :: Forced -> Text
forcedVerdict = \case
  Silence -> "Answered on purpose: no answer. The PE should send the message again."
  ForcedNak -> "Answered on purpose: NAK. The PE should send the message again with the time of this receiver."
  ForcedDuh -> "Answered on purpose: DUH. The PE should report the message as refused."
  WrongChecksum ->
    "Answered on purpose with a wrong checksum. The PE should ignore the answer and send the message again."
  WrongLength ->
    "Answered on purpose with a wrong length field. The PE should ignore the answer and send the message again."

-- | The handler of 'DC09.Network.serve' for the service: no answer and
-- nothing kept for an account without a test (SRV-04); otherwise the
-- answer, and a report that only adds the result to the test, so that it
-- cannot fail or wait on a browser.
frameHandler ::
  Store Value ->
  Rules ->
  IO UTCTime ->
  (Int -> IO ByteString) ->
  Maybe Names ->
  Protocol ->
  Text ->
  ByteString ->
  IO (Maybe ByteString, IO ())
frameHandler store rules now random names protocol' peer bytes = case accountOf bytes of
  Nothing -> pure (Nothing, pure ())
  Just account' -> do
    clock <- now
    found <- lookupIn store (forAccount clock account')
    case found of
      Nothing -> pure (Nothing, pure ())
      Just session -> do
        pad <- random 16
        let ruled = respond (fmap fst (Session.key session)) account' clock pad bytes
        -- Only a frame the rules answer takes a forced answer (RCV-14).
        forced <- if isNothing (answer ruled) then pure Nothing else claimIn store (sessionId session)
        let reception = maybe ruled (\chosen -> force chosen clock ruled) forced
        pure
          ( fmap snd (answer reception)
          , recordIn
              store
              rules
              clock
              (sessionId session)
              (resultValue clock protocol' peer names forced reception)
          )
