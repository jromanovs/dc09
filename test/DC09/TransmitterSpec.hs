{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DC09.TransmitterSpec (spec) where

import DC09.Cipher (Key, decrypt)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Frame (..)
  , Kind (..)
  , Token (..)
  , decode
  , encode
  , nakAddress
  , sequenceNumber
  )
import DC09.Generators (hexNumber, noon, sequenceOf, testKey, wrongChecksum)
import DC09.Hex (decodeHex)
import DC09.Timestamp (Timestamp, toTimestamp)
import DC09.Transmitter
  ( Action (..)
  , Failure (..)
  , Input (..)
  , Message (..)
  , Settings (..)
  , defaultSettings
  , initialState
  , startingAt
  , step
  , timeoutSetting
  )
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromRight)
import Data.List (mapAccumL)
import Data.Time (addUTCTime)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Prelude hiding (sequence)

spec :: Spec
spec = do
  describe "sequence" $ do
    it "TX-01 numbers events per account from 0001 and keeps the number on a further attempt" $
      sentSequences
        ( run
            [ NewMessage (event "1234")
            , Timeout
            , Answer (ack "1234" 1)
            , NewMessage (event "1234")
            , Answer (ack "1234" 2)
            , NewMessage (event "5678")
            ]
        )
        `shouldBe` [1, 1, 2, 1]
    it "TX-01 runs from 9999 to 0001" $
      lastSequence
        ( run
            ( concat [[NewMessage (event "1234"), Answer (ack "1234" n)] | n <- [1 .. 9999]]
                <> [NewMessage (event "1234")]
            )
        )
        `shouldBe` Just 1
    it "TX-01 gives supervision messages the sequence 0000" $
      sentSequences (run [NewMessage (supervision Null)]) `shouldBe` [0]
  describe "attempts" $ do
    it "TX-02 sends the frame again after a timeout, and fails after the last attempt" $
      kinds (run [NewMessage (event "1234"), Timeout, Timeout, Timeout])
        `shouldBe` ["send", "send", "send", "failed: no answer"]
    it "TX-02 takes a timeout of 20 seconds and 3 attempts unless set, the timeout only from 5 to 60" $
      ((timeout defaultSettings, attempts defaultSettings), fmap timeoutSetting [4, 5, 60, 61])
        `shouldBe` ((20, 3), [Nothing, Just 5, Just 60, Nothing])
    it "TX-02 sends the same bytes again" $
      case run [NewMessage (event "1234"), Timeout] of
        [Transmit first, Transmit second] -> first `shouldBe` second
        other -> fmap describe' other `shouldBe` ["send", "send"]
    it
      "TX-02 builds a repeated encrypted frame again with the time of the attempt and a new pad, with the same sequence"
      $ let later = addUTCTime 20 clock
            actions =
              concat
                ( snd
                    ( mapAccumL
                        (\state (time, n, input) -> step defaultSettings time (ByteString.replicate 16 n) state input)
                        initialState
                        [(clock, 1, NewMessage (encryptedEvent "1234")), (later, 2, Timeout)]
                    )
                )
         in case actions of
              [Transmit first, Transmit second] -> do
                differentPads first second
                fmap stampAndSequence (opened second) `shouldBe` Right (Just (toTimestamp later), 1)
              other -> fmap describe' other `shouldBe` ["send", "send"]
    it "TX-01 CLI-02 a run may start the sequence of an account at the number given" $
      [ [ fmap stampAndSequence (opened bytes)
        | Transmit bytes <-
            snd
              (step defaultSettings clock random (startingAt (hexNumber "1234") number) (NewMessage (event "1234")))
        ]
      | number <- [1, 42, 9999]
      ]
        `shouldBe` [[Right (Nothing, 1)], [Right (Nothing, 42)], [Right (Nothing, 9999)]]
  describe "negative acknowledgement" $ do
    it "TX-03 builds the frame again with the time of the NAK and a new pad, with the same sequence" $
      case runRandom [NewMessage (encryptedEvent "1234"), Answer (nak nakTime)] of
        [Transmit first, Transmit second] -> do
          differentPads first second
          fmap stampAndSequence (opened second) `shouldBe` Right (Just (toTimestamp nakTime), 1)
        other -> fmap describe' other `shouldBe` ["send", "send"]
    it "TX-03 counts the attempt after a NAK under TX-02; CLI-07 a NAK then silence fails as negative" $
      kinds (run [NewMessage (encryptedEvent "1234"), Answer (nak nakTime), Timeout, Timeout])
        `shouldBe` ["send", "send", "send", "failed: Negative"]
  describe "answers" $ do
    it "TX-04 reports a DUH as a failure with the frame that was refused" $
      kinds (run [NewMessage (event "1234"), Answer (unable "1234" 1)])
        `shouldBe` ["send", "failed: unable"]
    it "TX-05 ignores an answer whose sequence, receiver number, prefix or account differ" $
      kinds
        (run [NewMessage (event "1234"), Answer (ack "1234" 2), Answer (ack "9999" 1), Answer (ack "1234" 1)])
        `shouldBe` ["send", "acknowledged"]
    it "TX-05 ignores an answer with a wrong checksum" $
      kinds (run [NewMessage (event "1234"), Answer (wrongChecksum (ack "1234" 1))]) `shouldBe` ["send"]
    it "TX-05 counts only an encrypted acknowledgement for an encrypted frame" $
      ( kinds (run [NewMessage (encryptedEvent "1234"), Answer (ack "1234" 1)])
      , kinds (run [NewMessage (encryptedEvent "1234"), Answer (encryptedAck "1234" 1)])
      )
        `shouldBe` (["send"], ["send", "acknowledged"])
    it "TX-05 counts an RSP to a supervision message as an acknowledgement" $
      kinds (run [NewMessage (supervision Null), Answer (response 0)]) `shouldBe` ["send", "acknowledged"]
  where
    clock = addUTCTime 600 noon
    nakTime = addUTCTime 90 clock
    random = ByteString.replicate 16 5
    address' account' number = Address (sequenceOf number) Nothing (hexNumber "0") (hexNumber account')
    template kind' account' = Frame (Token kind' False) (address' account' 0) "#1234|NRP" [] Nothing
    event account' = Message (template SiaDcs account') Nothing
    encryptedEvent account' = Message (template SiaDcs account') {token = Token SiaDcs True} (Just testKey)
    supervision kind' = Message (template kind' "1234") {dataBlock = ""} Nothing
    answerBytes kind' address'' stamp = fromRight "" (encode Nothing random (Frame (Token kind' False) address'' "" [] stamp))
    ack account' number = answerBytes Ack (address' account' number) Nothing
    unable account' number = answerBytes Duh (address' account' number) Nothing
    encryptedAck account' number =
      fromRight
        ""
        ( encode
            (Just testKey)
            random
            (Frame (Token Ack True) (address' account' number) "" [] (Just (toTimestamp clock)))
        )
    response number = answerBytes Rsp (address' "1234" number) Nothing
    nak time = answerBytes Nak nakAddress (Just (toTimestamp time))
    run inputs = concat (snd (mapAccumL (step defaultSettings clock random) initialState inputs))
    -- Each step gets other random bytes, as the command line gives them.
    runRandom inputs =
      concat
        ( snd
            ( mapAccumL
                (\state (n, input) -> step defaultSettings clock (ByteString.replicate 16 n) state input)
                initialState
                (zip [1 ..] inputs)
            )
        )
    sentSequences actions = [number | number <- fmap sequences actions, number >= 0]
    sequences = \case
      Transmit bytes ->
        either (const (-1)) (sequenceNumber . sequence . address . frame) (decode (const [testKey]) bytes)
      _ -> -1
    kinds = fmap describe'
    lastSequence actions = case reverse (sentSequences actions) of
      (number : _) -> Just number
      [] -> Nothing
    describe' :: Action -> String
    describe' = \case
      Transmit _ -> "send"
      Succeeded _ -> "acknowledged"
      Failed NoAnswer -> "failed: no answer"
      Failed (Unable _) -> "failed: unable"
      Failed other -> "failed: " <> show other
    -- The pads of two encrypted frames, decrypted, must differ (TX-03).
    differentPads first second = case (padOf first, padOf second) of
      (Just one, Just other) -> one `shouldSatisfy` (/= other)
      _ -> expectationFailure "the pad of a frame cannot be read"
    -- The encrypted region runs from the bracket to the carriage return
    -- (ENC-02); the pad is what comes before the bar.
    padOf bytes =
      ByteString.takeWhile (/= 0x7C)
        <$> ( decrypt testKey
                =<< decodeHex
                  (ByteString.takeWhile (/= 0x0D) (ByteString.drop 1 (ByteString.dropWhile (/= 0x5B) bytes)))
            )
    opened :: ByteString -> Either String Decoded
    opened = either (Left . show) Right . decode (const [testKey :: Key])
    stampAndSequence decoded =
      (timestamp (frame decoded) :: Maybe Timestamp, sequenceNumber (sequence (address (frame decoded))))
