{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DC09.CheckSpec (spec) where

import DC09.Check
  ( Case (..)
  , Context (..)
  , Exchange (..)
  , Moment (..)
  , Plan (..)
  , Shape (..)
  , Step (..)
  , Verdict (..)
  , acknowledges
  , cases
  , exchangeAfter
  , expect
  , judge
  , verdict
  )
import DC09.Cipher (makeKey)
import DC09.Event (Block (..), ContactId (..), Event (..), readEvent)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , ExtendedBlock (..)
  , Frame (..)
  , Kind (..)
  , Token (..)
  , decode
  , encode
  , hexText
  , nakAddress
  , readEnvelope
  , sequenceNumber
  )
import DC09.Generators (hexNumber, noon, sequenceOf, testKey, wire, wrongChecksum)
import DC09.Timestamp (toTimestamp)
import DC09.Transport (Protocol (..))
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as ByteString
import Data.Either (fromRight, isLeft)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Prelude hiding (sequence)

spec :: Spec
spec = do
  describe "judged cases" $ do
    it "CHK-01 a plain SIA-DCS test event is acknowledged" $
      answers "CHK-01" `shouldBe` [[Just (Ack, False, 1)]]
    it "CHK-02 a plain ADM-CID test event is acknowledged" $
      answers "CHK-02" `shouldBe` [[Just (Ack, False, 2)]]
    it "CHK-03 NULL and XNM with an extended data block are acknowledged with 0000" $
      (answers "CHK-03", fmap (fmap (length . extendedBlocks)) (sentFrames "CHK-03"))
        `shouldBe` ([[Just (Ack, False, 0), Just (Ack, False, 0)]], [[0, 1]])
    it "CHK-04 a test event with extended data blocks M and V is acknowledged" $
      (answers "CHK-04", fmap (fmap (fmap letter . extendedBlocks)) (sentFrames "CHK-04"))
        `shouldBe` ([[Just (Ack, False, 4)]], [["MV"]])
    it
      "CHK-05 an account of 16 digits without receiver number and a prefix of six digits, then one of three digits"
      $ fmap
        ( fmap
            ( \f ->
                ( ByteString.length (hexText (account (address f)))
                , receiverNumber (address f)
                , ByteString.length (hexText (prefix (address f)))
                )
            )
        )
        (sentFrames "CHK-05")
        `shouldBe` [[(16, Nothing, 6), (3, Nothing, 6)]]
    it "CHK-06 a checksum and an account in lower-case hexadecimal are acknowledged" $
      ( fmap (fmap (fmap (\(kind', marked, _) -> (kind', marked)))) (answers "CHK-06")
      , fmap
          (fmap (ByteString.any (\byte -> byte >= 0x61 && byte <= 0x66) . ByteString.take 5))
          (sentBytes "CHK-06")
      )
        `shouldBe` ([[Just (Ack, False)]], [[True]])
    it
      "CHK-06 writes an account with letters in lower case, and the title says when the account has none"
      $ let lettered = context {site = hexNumber "12AB"}
         in ( [build s (moment noon) | c <- cases lettered, identifier c == "CHK-06", s <- stepsOf c]
            , [title c | context' <- [lettered, context], c <- cases context', identifier c == "CHK-06"]
            )
              `shouldSatisfy` \(sent, titles) ->
                fmap (fmap ("L0#12ab[" `ByteString.isInfixOf`)) sent == [[True]]
                  && titles
                    == [ "checksum and account in lower-case hexadecimal"
                       , "checksum in lower-case hexadecimal; the account 1234 has no letters to write in lower case"
                       ]
    it "CHK-07 events with sequences 9999 and 0001 are answered with their sequences" $
      answers "CHK-07" `shouldBe` [[Just (Ack, False, 9999), Just (Ack, False, 1)]]
    it "CHK-08 a frame with a wrong checksum gets no answer" $
      answers "CHK-08" `shouldBe` [[Nothing]]
    it "CHK-09 the token ABC-XYZ gets DUH" $
      answers "CHK-09" `shouldBe` [[Just (Duh, False, 9)]]
    it "CHK-10 an encrypted test event, *NULL and *XNM get *ACK for each key length given" $
      fmap answers ["CHK-10 128", "CHK-10 192", "CHK-10 256"]
        `shouldBe` replicate 3 [[Just (Ack, True, 10), Just (Ack, True, 0), Just (Ack, True, 0)]]
    it
      "CHK-11 10 minutes behind gets NAK; 15 s ahead and 35 s behind *ACK; 25 s ahead and 45 s behind NAK"
      $ answers "CHK-11"
        `shouldBe` [ [Just (Nak, False, 0)]
                   , [Just (Ack, True, 11)]
                   , [Just (Ack, True, 11)]
                   , [Just (Nak, False, 0)]
                   , [Just (Nak, False, 0)]
                   ]
    it "CHK-11 takes the receiver's time from the first NAK" $
      fmap learnsClock (steps "CHK-11") `shouldBe` [True, False, False, False, False]
    it "CHK-12 an encrypted event with another key of the same length gets no answer" $
      answers "CHK-12" `shouldBe` [[Nothing]]
  describe "reported cases" $ do
    it "CHK-13 to CHK-20 are reported, not judged" $
      fmap (\c -> (identifier c, judged c)) (filter (not . judged) (cases context))
        `shouldBe` [ (name, False)
                   | name <- ["CHK-13", "CHK-14", "CHK-15", "CHK-16", "CHK-17", "CHK-18", "CHK-19", "CHK-20"]
                   ]
    it "CHK-13 sends a byte above 127 in the data block" $
      fmap (fmap (ByteString.any (> 127))) (sentBytes "CHK-13") `shouldBe` [[True]]
    it "CHK-14 ends a frame with a carriage return and a line feed" $
      fmap (fmap (ByteString.isSuffixOf "\r\n")) (sentBytes "CHK-14") `shouldBe` [[True]]
    it
      "CHK-14 over TCP expects the answer to the frame the carriage return ends, as a listener cuts the stream"
      $ answers "CHK-14" `shouldBe` [[Just (Ack, False, 14)]]
    it "CHK-15 sends a length field that disagrees with the content" $
      fmap
        (fmap (either (const False) (\e -> lengthReceived e /= ByteString.length (counted e)) . readEnvelope))
        (sentBytes "CHK-15")
        `shouldBe` [[True]]
    it
      "CHK-15 over TCP expects no answer, as a listener waits for the byte the length field names; over UDP DUH"
      $ ( answers "CHK-15"
        , [ fmap (fmap summary . expect context {protocol = Udp} noon) bytes
          | bytes <- sentBytesOver Udp "CHK-15"
          ]
        )
        `shouldBe` ([[Nothing]], [[Just (Duh, False, 15)]])
    it "CHK-16 sends an encrypted frame without a timestamp" $
      fmap (fmap (isLeft . decode (const [testKey]))) (sentBytes "CHK-16") `shouldBe` [[True]]
    it "CHK-17 sends an encrypted frame again, unchanged" $
      fmap (\case [first, second] -> first == second; _ -> False) (sentBytes "CHK-17") `shouldBe` [True]
    it "CHK-18 sends a plain event for an account that has a key" $
      fmap (fmap (encrypted . token)) (sentFrames "CHK-18") `shouldBe` [[False]]
    it "CHK-19 over TCP writes two frames at once, and one frame in two writes a second apart" $
      fmap shape (steps "CHK-19") `shouldBe` [Together, Split]
    it "CHK-20 over UDP sends a frame followed by 100 bytes, and a datagram of 8,192 bytes" $
      fmap (fmap ByteString.length) (sentBytesOver Udp "CHK-20") `shouldSatisfy` \case
        [[withTail], [large]] -> large == 8192 && withTail > 100
        _ -> False
  describe "cases not run" $ do
    it "cases that need a key are not run without one, with the lengths missing" $
      [(identifier c, reason) | c <- cases context {keys = []}, NotRun reason <- [plan c]]
        `shouldBe` [ ("CHK-10 128", "no key of 128 bits given")
                   , ("CHK-10 192", "no key of 192 bits given")
                   , ("CHK-10 256", "no key of 256 bits given")
                   , ("CHK-11", "no key given: 128, 192 or 256 bits")
                   , ("CHK-12", "no key given: 128, 192 or 256 bits")
                   , ("CHK-16", "no key given: 128, 192 or 256 bits")
                   , ("CHK-17", "no key given: 128, 192 or 256 bits")
                   , ("CHK-18", "no key given: 128, 192 or 256 bits")
                   , ("CHK-20", "over UDP only")
                   ]
    it "CHK-19 is not run over UDP" $
      [identifier c | c <- cases context {protocol = Udp}, NotRun _ <- [plan c]] `shouldBe` ["CHK-19"]
  describe "verdicts" $ do
    it "CLI-04 every event check sends is a test report: RP in SIA-DCS, 602 in ADM-CID" $
      [ readEvent (kind (token f)) (dataBlock f)
      | c <- cases context
      , f <- concat (concatMap (\s -> [mapMaybe decoded (build s (moment noon))]) (stepsOf c))
      , kind (token f) `elem` [SiaDcs, AdmCid]
      ]
        `shouldSatisfy` all testReport
    it "judges an answer by token, sequence, receiver number, prefix and account" $
      fmap (judge context (Just (ack 1)) . Just . fromRight "" . encode Nothing "" . ack) [1, 2] `shouldSatisfy` \case
        [Right (), Left _] -> True
        _ -> False
    it
      "a judged case passes when every answer matches and NULL is acknowledged after it, and fails otherwise"
      $ ( verdict True [exchange (Right ())] True
        , verdict True [exchange (Left "sequence 0002, 0001 expected")] True
        , verdict True [exchange (Right ())] False
        )
        `shouldSatisfy` \case
          (Passed, Failed _, Failed _) -> True
          _ -> False
    it "TX-05 an answer with a wrong checksum is a difference" $
      Bifunctor.first
        ("with a wrong checksum received" `Text.isInfixOf`)
        (judge context (Just (ack 1)) (Just (wrongChecksum (fromRight "" (encode Nothing "" (ack 1))))))
        `shouldBe` Left True
    it "CHK-11 accepts a NAK written as section 5.5.3.2 writes it, with A0, and refuses one with #0" $
      fmap
        (Bifunctor.first (const ()) . judge context (Just (nak (Just stamp) "")) . Just . wire)
        ["\"NAK\"0000R0L0A0[]_12:00:00,01-01-2026", "\"NAK\"0000R0L0#0[]_12:00:00,01-01-2026"]
        `shouldBe` [Right (), Left ()]
    it "CHK-11 an expected NAK without the receiver's time, or with data, is a difference" $
      fmap
        ( Bifunctor.first ("with the receiver's time and no data" `Text.isInfixOf`)
            . judge context (Just (nak (Just stamp) ""))
            . Just
            . fromRight ""
            . encode Nothing ""
            . uncurry nak
        )
        [(Just stamp, ""), (Nothing, ""), (Just stamp, "x")]
        `shouldBe` [Right (), Left True, Left True]
    it "CLI-04 a judged case in which no frame was sent fails" $
      verdict True [] True `shouldSatisfy` \case
        Failed _ -> True
        _ -> False
    it "CLI-04 a frame that could not be sent is a difference, not an answer awaited" $
      fmap
        (\e -> (received e, isLeft (difference e)))
        [exchangeAfter context noon "frame" (Left "cannot send: closed")]
        `shouldBe` [(Nothing, True)]
    it "CLI-04 NULL after a case counts only when its ACK came; a NULL that could not be built does not" $
      ( acknowledges context noon nullBytes (Just (fromRight "" (encode Nothing "" (ack 0))))
      , acknowledges context noon nullBytes Nothing
      , acknowledges context noon "" Nothing
      )
        `shouldBe` (True, False, False)
    it "a reported case says what happened, and fails only when NULL is not acknowledged after it" $
      (verdict False [exchange (Left "no answer")] True, verdict False [exchange (Right ())] False)
        `shouldSatisfy` \case
          (Reported _, Failed _) -> True
          _ -> False
    it
      "a reported case names an answer that agrees with the receiver function by the frame expected, and otherwise the difference"
      $ ( verdict False [Exchange "" (Just (ack 1)) (Just "") (Right ())] True
        , verdict False [Exchange "" Nothing (Just "") (Left "no answer expected, DUH received")] True
        )
        `shouldBe` (Reported "ACK 0001 L0 #1234", Reported "no answer expected, DUH received")
  where
    context = Context Tcp (hexNumber "1234") (hexNumber "0") Nothing [testKey, key 24, key 32]
    key size = fromMaybe testKey (makeKey (ByteString.replicate size 7))
    moment clock = Moment clock (ByteString.pack [1 .. 96])
    find name = [c | c <- cases context, identifier c == name]
    stepsOf c = case plan c of
      Steps list -> list
      NotRun _ -> []
    steps name = concatMap stepsOf (find name)
    sentBytesOver protocol' name =
      [ build s (moment noon)
      | c <- cases context {protocol = protocol'}
      , identifier c == name
      , s <- stepsOf c
      ]
    sentBytes = sentBytesOver Tcp
    sentFrames name = fmap (mapMaybe decoded) (sentBytes name)
    decoded bytes = frame <$> either (const Nothing) Just (decode (const [testKey, key 24, key 32]) bytes)
    -- The answers the receiver function gives, with the receiver's clock at
    -- the timestamp check put in the frames.
    answers :: Text -> [[Maybe (Kind, Bool, Int)]]
    answers name = [fmap (fmap summary . expect context noon) (build s (moment noon)) | s <- steps name]
    summary f = (kind (token f), encrypted (token f), sequenceNumber (sequence (address f)))
    testReport = \case
      Sia _ blocks -> Code "RP" Nothing `elem` blocks
      Cid _ (ContactId _ "602" _ _) -> True
      _ -> False
    ack number =
      Frame
        (Token Ack False)
        (Address (sequenceOf number) Nothing (hexNumber "0") (hexNumber "1234"))
        ""
        []
        Nothing
    exchange = Exchange "" Nothing Nothing
    stamp = toTimestamp noon
    nak stamp' data' = Frame (Token Nak False) nakAddress data' [] stamp'
    nullBytes = fromRight "" (encode Nothing "" (ack 0) {token = Token Null False})
