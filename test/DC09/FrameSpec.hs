{-# LANGUAGE OverloadedStrings #-}

module DC09.FrameSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad ((<=<))
import DC09.Checksum (checksum)
import DC09.Cipher (decrypt)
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
  , padOf
  , sequenceNumber
  )
import DC09.Generators
  ( ValidFrame (..)
  , header
  , hexNumber
  , noon
  , otherKey
  , sealedContent
  , sequenceOf
  , testKey
  , wire
  )
import DC09.Hex (decodeHex, showHex)
import DC09.Refusal (Refusal (..))
import DC09.Refusal qualified as Field
import DC09.Timestamp (formatTimestamp, toTimestamp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (fromRight, isRight)
import Data.Maybe (fromMaybe, maybeToList)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck
  ( Gen
  , Property
  , choose
  , counterexample
  , forAll
  , ioProperty
  , property
  , vectorOf
  , withNumTests
  , within
  , (===)
  )
import Prelude hiding (sequence)

spec :: Spec
spec = do
  describe "decoder" $ do
    it "FRM-01 gives every field of a plain frame" $ do
      let counted = header "SIA-DCS" <> "[#78919|NFA129][M00:0A:3C][Xsite]" <> formatTimestamp (toTimestamp noon)
      fmap fields (decode none (wire counted))
        `shouldBe` Right
          ( (SiaDcs, False)
          , (2, Just "1", "232", "78919")
          , ("#78919|NFA129", [('M', "00:0A:3C"), ('X', "site")], Just (toTimestamp noon))
          , (checksum counted, checksum counted, ByteString.length counted)
          )
    it "FRM-01 refuses a letter in the sequence with sequence and its position" $
      decode none (wire "\"SIA-DCS\"00A2L0#1234[]")
        `shouldBe` Left (Refusal Field.Sequence 20 "four decimal digits expected")
    it "FRM-03 refuses a length field that disagrees with the content" $
      decode none (lengthened (wire (header "SIA-DCS" <> "[]"))) `shouldSatisfy` refusedAs Field.Length
    it "FRM-03 refuses a length field that is not 0 and three hexadecimal digits" $
      decode none ("\nABCD1012" <> header "NULL" <> "[]\r") `shouldSatisfy` refusedAs Field.Length
    it "FRM-04 refuses a sequence of three digits" $
      decode none (wire "\"SIA-DCS\"002L0#1234[]") `shouldSatisfy` refusedAs Field.Sequence
    it
      "FRM-04 refuses a sequence other than 0000 in a supervision message and a negative acknowledgement"
      $ fmap (decode none . wire) ["\"NULL\"0001L0#1234[]", "\"NAK\"0001R0L0A0[]_12:00:00,01-01-2026"]
        `shouldSatisfy` all (refusedAs Field.Sequence)
    it "FRM-04 refuses R0 outside a negative acknowledgement, and seven digits" $
      fmap (decode none . wire) ["\"ACK\"0001R0L0#1234[]", "\"ACK\"0001R1234567L0#1234[]"]
        `shouldSatisfy` all (refusedAs Field.ReceiverNumber)
    it "FRM-04 refuses a prefix of seven digits and a missing prefix" $
      fmap (decode none . wire) ["\"ACK\"0001L1234567#1234[]", "\"ACK\"0001#1234[]"]
        `shouldSatisfy` all (refusedAs Field.Prefix)
    it "FRM-04 refuses an account of two or seventeen digits, and #0 outside a negative acknowledgement" $
      fmap
        (decode none . wire)
        ["\"ACK\"0001L0#12[]", "\"ACK\"0001L0#" <> Char8.replicate 17 '1' <> "[]", "\"ACK\"0001L0#0[]"]
        `shouldSatisfy` all (refusedAs Field.Account)
    it
      "FRM-04 reads the negative acknowledgement with 0000, R0, L0 and A0, as section 5.5.3.2 writes it"
      $ fmap (address . frame) (decode none (wire "\"NAK\"0000R0L0A0[]_12:00:00,01-01-2026"))
        `shouldBe` Right nakAddress
    it "FRM-04 refuses #0 in a negative acknowledgement: section 5.5.3.2 writes A0" $
      decode none (wire "\"NAK\"0000R0L0#0[]_12:00:00,01-01-2026") `shouldSatisfy` refusedAs Field.Account
    it "FRM-04 writes the account field of a negative acknowledgement as A0" $
      encode Nothing "" (Frame (Token Nak False) nakAddress "" [] (Just (toTimestamp noon)))
        `shouldSatisfy` either (const False) ("\"NAK\"0000R0L0A0[]_" `ByteString.isInfixOf`)
    it "FRM-06 keeps extended data blocks in order, unknown letters included" $
      fmap (extendedBlocks . frame) (decode none (wire (header "SIA-DCS" <> "[#1|NRP][Zlast][Afirst]")))
        `shouldBe` Right [ExtendedBlock 'Z' "last", ExtendedBlock 'A' "first"]
    it "FRM-06 reads Windows-1252 characters in an extended data block" $
      decode none (wire (header "SIA-DCS" <> "[#1|NRP][N\x80\xFF]")) `shouldSatisfy` isRight
    it "FRM-06 refuses |, an unassigned byte and a control character in an extended data block" $
      fmap
        (decode none . wire . (header "SIA-DCS" <>))
        ["[#1|NRP][Na|b]", "[#1|NRP][N\x81]", "[#1|NRP][N\x07]"]
        `shouldSatisfy` all (refusedAs Field.ExtendedBlock)
    it "FRM-06 refuses an extended data block without an upper-case letter" $
      decode none (wire (header "SIA-DCS" <> "[#1|NRP][mdata]"))
        `shouldSatisfy` refusedAs Field.ExtendedBlock
    it "FRM-07 reads the eight tokens, and the encryption mark where the standard allows it" $
      fmap
        (fmap (token . frame) . decode none . wire . (<> "[]") . zeroHeader)
        ["SIA-DCS", "ADM-CID", "NULL", "XNM", "ACK", "DUH", "RSP"]
        `shouldBe` fmap (Right . (`Token` False)) [SiaDcs, AdmCid, Null, Xnm, Ack, Duh, Rsp]
    it "FRM-07 decodes any other token as an unknown token" $
      fmap
        (fmap (kind . token . frame) . decode none . wire . (<> "[]") . header)
        ["ABC-XYZ", "*NAK", "*DUH"]
        `shouldBe` fmap (Right . Unknown) ["ABC-XYZ", "*NAK", "*DUH"]
    it "FRM-08 reads hexadecimal digits in either case in every field" $ do
      let counted = "\"SIA-DCS\"0002Rab1Lc2#7891f[]"
          lower = ByteString.map (\byte -> if byte >= 0x41 && byte <= 0x46 then byte + 32 else byte)
          frame' = "\n" <> lower (ByteString.take 8 (ByteString.drop 1 (wire counted))) <> counted <> "\r"
      fmap
        ( \decoded ->
            let a = address (frame decoded)
             in (fmap hexText (receiverNumber a), hexText (prefix a), hexText (account a))
        )
        (decode none frame')
        `shouldBe` Right (Just "AB1", "C2", "7891F")
    it "FRM-08 reads the encrypted region in lower case" $ do
      let counted =
            sealedContent
              testKey
              (header "*SIA-DCS")
              (padded ("#78919|NRP]" <> formatTimestamp (toTimestamp noon)))
          lowered = ByteString.map (\byte -> if byte >= 0x41 && byte <= 0x46 then byte + 32 else byte)
          (head', region) = ByteString.breakSubstring "[" counted
      decode (keys testKey) (wire (head' <> lowered region)) `shouldSatisfy` isRight
    it
      "ENC-02 gives the pad of an encrypted frame as it was decrypted, and none of a plain frame (C.1.1)"
      $ do
        let text = "#78919|NRP]" <> formatTimestamp (toTimestamp noon)
            sealed = wire (sealedContent testKey (header "*SIA-DCS") (padded text))
        ( fmap padOf (decode (keys testKey) sealed)
          , fmap padOf (decode none (wire (header "SIA-DCS" <> "[#1|NRP]")))
          )
          `shouldBe` (Right (Just (Char8.replicate (16 - (ByteString.length text + 1) `mod` 16) 'p')), Right Nothing)
    it "FRM-09 refuses a plain data block that starts with |" $
      decode none (wire (header "SIA-DCS" <> "[|#1|NRP]")) `shouldSatisfy` refusedAs Field.DataBlock
    it "FRM-10 gives a wrong checksum with the one received and the one computed" $ do
      let counted = header "SIA-DCS" <> "[#1|NRP]"
          broken = "\n0000" <> ByteString.drop 5 (wire counted)
      fmap
        (\decoded -> (checksumReceived (envelope decoded), checksumComputed (envelope decoded)))
        (decode none broken)
        `shouldBe` Right (0, checksum counted)
  describe "encoder" $ do
    it "FRM-02 every frame the encoder accepts decodes to the same frame, plain and encrypted" $
      withNumTests 2000 $
        property $ \(ValidFrame frame' key random) ->
          let encoded = encode key random frame'
           in counterexample (show encoded) $
                fmap frame (encoded >>= decode (const (maybeToList key))) === Right frame'
    it "FRM-08 writes hexadecimal digits in upper case" $
      fmap (ByteString.take 9) (encode Nothing "" plainNull)
        `shouldSatisfy` either (const False) (ByteString.all (\byte -> byte < 0x61 || byte > 0x66))
    it "CRC-02 computes the checksum of an encrypted frame over its hexadecimal form" $
      fmap
        ( \bytes ->
            (ByteString.take 4 (ByteString.drop 1 bytes), showHex 4 (toInteger (checksum (countedOf bytes))))
        )
        (encode (Just testKey) pad16 encryptedNull)
        `shouldSatisfy` either (const False) (uncurry (==))
  describe "pad" $ do
    it
      "ENC-02 brings the region to a multiple of 16, ends with |, holds no | [ ], and is 16 bytes when the rest is a multiple"
      $ withNumTests 500
      $ property
      $ \(ValidFrame frame' _ _) -> forAll padSource $ \random ->
        let sealed =
              encode
                (Just testKey)
                random
                frame' {token = (token frame') {encrypted = True}, timestamp = Just (toTimestamp noon)}
            plain = either (const Nothing) (decrypt testKey <=< decodeHex . regionOf) sealed
            (pad, rest) = ByteString.break (== 0x7C) (fromMaybe "" plain)
         in counterexample (show plain) $
              notElem (kind (token frame')) [SiaDcs, AdmCid, Null, Xnm, Ack]
                || ( maybe False ((== 0) . (`mod` 16) . ByteString.length) plain
                       && ByteString.take 1 rest == "|"
                       && not (ByteString.any (`elem` [0x7C, 0x5B, 0x5D]) pad)
                       && ByteString.length pad == 16 - ByteString.length rest `mod` 16
                   )
    it "ENC-02 two frames built from the same value with other random bytes differ" $
      encode (Just testKey) pad16 encryptedNull `shouldSatisfy` \first ->
        first /= encode (Just testKey) (ByteString.replicate 16 7) encryptedNull && isRight first
    it "ENC-02 reads an encrypted acknowledgement without | after the pad" $
      fmap
        (dataBlock . frame)
        ( decode
            (keys testKey)
            (wire (sealedContent testKey (header "*ACK") (padded' ("]" <> formatTimestamp (toTimestamp noon)))))
        )
        `shouldBe` Right ""
  describe "decryption" $ do
    it "ENC-03 refuses a frame encrypted with another key, without the decrypted bytes" $
      decode
        (keys otherKey)
        ( wire
            ( sealedContent
                testKey
                (header "*SIA-DCS")
                (padded ("#78919|NRP]" <> formatTimestamp (toTimestamp noon)))
            )
        )
        `shouldSatisfy` refusedAs Field.Decryption
    it "ENC-03 refuses an encrypted frame without a timestamp" $
      decode (keys testKey) (wire (sealedContent testKey (header "*SIA-DCS") (padded "#78919|NRP]")))
        `shouldSatisfy` refusedAs Field.Decryption
    it "ENC-03 names the fault when the key of the account opens a frame that has no timestamp" $
      fmap reason (either Just (const Nothing) (decode (keys testKey) unstamped))
        `shouldBe` Just "the key of the account opens the frame; timestamp: _HH:MM:SS,MM-DD-YYYY expected"
    it "ENC-03 says only that no key gives a readable text when the key is another" $
      fmap reason (either Just (const Nothing) (decode (keys otherKey) unstamped))
        `shouldBe` Just "no key gives a readable text"
    it "ENC-03 refuses a region that is not hexadecimal or not a multiple of 16 bytes" $
      fmap
        (decode (keys testKey) . wire . (header "*SIA-DCS" <>))
        ["[" <> Char8.replicate 32 'G', "[" <> Char8.replicate 30 'A']
        `shouldSatisfy` all (refusedAs Field.Decryption)
    it "ENC-03 refuses an encrypted frame when there is no key, with key" $
      decode none (wire (sealedContent testKey (zeroHeader "*NULL") (padded "]")))
        `shouldSatisfy` refusedAs Field.Key
  describe "robustness" $ do
    it "FRM-05 gives a value or a refusal for any input of up to 65,536 bytes within a second" $
      withNumTests 200 $
        forAll (anyInput 65536) total
    it "FRM-05 gives a value or a refusal for 10,000 valid frames with one byte changed" $
      withNumTests 10000 $
        property $ \(ValidFrame frame' key random) -> forAll (choose (0, 1000)) $ \place -> forAll (choose (0, 255)) $ \byte ->
          let bytes = fromRight "\n" (encode key random frame')
              index = place `mod` ByteString.length bytes
           in total
                (ByteString.take index bytes <> ByteString.singleton byte <> ByteString.drop (index + 1) bytes)
  where
    none = const []
    -- Supervision messages carry the sequence 0000 (FRM-04).
    zeroHeader token' = "\"" <> token' <> "\"0000R1L232#78919"
    keys key = const [key]
    fields decoded =
      let f = frame decoded
          a = address f
          e = envelope decoded
       in ( (kind (token f), encrypted (token f))
          ,
            ( sequenceNumber (sequence a)
            , fmap hexText (receiverNumber a)
            , hexText (prefix a)
            , hexText (account a)
            )
          ,
            ( dataBlock f
            , fmap (\(ExtendedBlock letter content) -> (letter, content)) (extendedBlocks f)
            , timestamp f
            )
          , (checksumReceived e, checksumComputed e, lengthReceived e)
          )
    refusedAs expected = either ((== expected) . field) (const False)
    -- The length field one greater than the content.
    lengthened bytes =
      ByteString.take 5 bytes
        <> "0"
        <> showHex 3 (toInteger (ByteString.length bytes - 9))
        <> ByteString.drop 9 bytes
    padded text = Char8.replicate (16 - (ByteString.length text + 1) `mod` 16) 'p' <> "|" <> text
    padded' text = Char8.replicate (16 - ByteString.length text `mod` 16) 'p' <> text
    unstamped = wire (sealedContent testKey (header "*SIA-DCS") (padded "#78919|NRP]"))
    pad16 = ByteString.replicate 16 65
    plainNull = encryptedNull {token = Token Null False, timestamp = Nothing}
    encryptedNull =
      Frame
        (Token Null True)
        (Address (sequenceOf 0) Nothing (hexNumber "ABC") (hexNumber "78919"))
        ""
        []
        (Just (toTimestamp noon))
    countedOf bytes = ByteString.take (ByteString.length bytes - 10) (ByteString.drop 9 bytes)
    regionOf bytes = ByteString.drop 1 (snd (ByteString.breakSubstring "[" (countedOf bytes)))
    padSource :: Gen ByteString
    padSource = ByteString.pack <$> vectorOf 16 (choose (0, 255))
    anyInput :: Int -> Gen ByteString
    anyInput longest = do
      size <- choose (0, longest)
      start <- choose (0 :: Int, 1)
      body <- ByteString.pack <$> vectorOf size (choose (0, 255))
      pure (if start == 0 then body else "\n" <> body)
    total :: ByteString -> Property
    total input = within 1000000 $ ioProperty $ do
      result <- evaluate (length (show (decode (const [testKey]) input)))
      pure (result > 0)
