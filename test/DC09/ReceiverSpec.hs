{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DC09.ReceiverSpec (spec) where

import DC09.Cipher (Key, decrypt)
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
  , readEnvelope
  , sequenceNumber
  , wrap
  )
import DC09.Generators (ValidFrame (..), hexNumber, noon, otherKey, sequenceOf, testKey, wire)
import DC09.Hex (decodeHex, encodeHex, showHex)
import DC09.Receiver
  ( Forced (..)
  , Mode (..)
  , Reception (..)
  , Settings (..)
  , defaultSettings
  , force
  , forcing
  , receive
  )
import DC09.Stream (splitFrames)
import DC09.Timestamp (Timestamp, Window (..), toTimestamp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromRight)
import Data.Foldable (fold)
import Data.Map qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Time (addUTCTime)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck
  ( Arbitrary (..)
  , Positive (..)
  , elements
  , listOf
  , oneof
  , property
  , withNumTests
  )
import Prelude hiding (sequence)

spec :: Spec
spec = do
  describe "answers" $ do
    it "RCV-01 acknowledges a plain event with its sequence, receiver number, prefix and account" $
      answerOf plainSettings (event False)
        `shouldBe` Just ((Ack, False), (7, Just "5", "AB", "1234"), Nothing)
    it "RCV-01 acknowledges an encrypted event with *ACK, a pad and the receiver's time" $
      answerOf keyed (event True)
        `shouldBe` Just ((Ack, True), (7, Just "5", "AB", "1234"), Just (toTimestamp later))
    it "RCV-02 gives no answer to a frame with a wrong checksum" $
      answer
        (receive plainSettings later random ("\n0000" <> ByteString.drop 5 (bytes Nothing (event False))))
        `shouldSatisfy` isNothing
    it "RCV-03 gives no answer to a frame that does not decrypt" $
      answer
        ( receive
            keyed {accountKeys = Map.singleton (hexNumber "1234") [otherKey]}
            later
            random
            (bytes (Just testKey) (event True))
        )
        `shouldSatisfy` isNothing
    it
      "RCV-03 gives no answer to an encrypted frame for an account without a key when the port has no key"
      $ answer (receive plainSettings later random (bytes (Just testKey) (event True)))
        `shouldSatisfy` isNothing
    it "RCV-03 uses the key of the port when the account has none" $
      answerOf plainSettings {portKeys = [testKey]} (event True)
        `shouldSatisfy` maybe False (\(token', _, _) -> token' == (Ack, True))
    it
      "RCV-04 answers an encrypted frame out of the window with NAK, 0000, R0, L0, A0, no data and the receiver's time"
      $ answerOf keyed (event True) {timestamp = Just (toTimestamp (addUTCTime (-41) later))}
        `shouldBe` Just ((Nak, False), (0, Just "0", "0", "0"), Just (toTimestamp later))
    it "RCV-04 takes the window from the settings" $
      answerOf
        keyed {window = Window {ahead = 30, behind = 40}}
        (event True) {timestamp = Just (toTimestamp (addUTCTime 21 later))}
        `shouldSatisfy` maybe False (\(token', _, _) -> token' == (Ack, True))
    it "RCV-05 answers an unknown token with DUH and the frame's address" $
      answerOf
        plainSettings
        (event False)
          { token = Token (Unknown "ABC-XYZ") False
          , dataBlock = "]"
          , extendedBlocks = []
          , timestamp = Nothing
          }
        `shouldBe` Just ((Duh, False), (7, Just "5", "AB", "1234"), Nothing)
    it
      "RCV-05 gives no answer to an answer, ACK, NAK, DUH or RSP, so two receivers cannot answer each other without end"
      $ ( [ answerOf keyed (event marked) {token = Token kind' marked}
          | (kind', marked) <-
              [(Ack, False), (Nak, False), (Duh, False), (Rsp, False), (Ack, True), (Rsp, True)]
          ]
        , -- a DUH refused for its account of 2 digits, as a DUH of RCV-08 repeats it
          fmap snd (answer (receive plainSettings later random (wrap "\"DUH\"0001L0#12[]")))
        )
        `shouldBe` (replicate 6 Nothing, Nothing)
    it "RCV-06 acknowledges a supervision message, plain and encrypted, with sequence 0000" $
      [ answerOf keyed (supervision kind' marked)
      | (kind', marked) <- [(Null, False), (Xnm, False), (Null, True), (Xnm, True)]
      ]
        `shouldSatisfy` all (maybe False (\((kind', _), (number, _, _, _), _) -> kind' == Ack && number == 0))
    it "RCV-07 an answer never contains a key, plain or encrypted" $
      withNumTests 300 $
        property $ \(ValidFrame generated generatedKey random') ->
          let settings = keyed {portKeys = [testKey, otherKey]}
              -- Either key of the port, but only the key of its own for
              -- the account 1234.
              usable =
                if odd (ByteString.foldl' (+) 0 random') && account (address generated) /= hexNumber "1234"
                  then otherKey
                  else testKey
              (frame', key) = known usable generated generatedKey
              given = fromRight "" (encode key random' frame')
              reply = answer (receive settings later random given)
              answered = maybe "" snd reply
           in answeredInKind frame' key (fmap fst reply)
                && all
                  ( \secret ->
                      not (secret `ByteString.isInfixOf` answered) && not (secret `ByteString.isInfixOf` opened answered)
                  )
                  secrets
    it "RCV-08 answers a plain frame with a right checksum refused for another reason with DUH" $
      fmap
        (\(f, _) -> (kind (token f), sequenceNumber (sequence (address f)), hexText (account (address f))))
        (answer (receive plainSettings later random (wire "\"SIA-DCS\"0007L0#1234[|starts with a bar]")))
        `shouldBe` Just (Duh, 7, "1234")
    it
      "RCV-08 answers with DUH a frame refused in its address: an account of 2 digits, R0 on an event, a prefix of 7"
      $ fmap
        ( fmap
            (\(f, _) -> (kind (token f), sequenceNumber (sequence (address f)), hexText (account (address f))))
            . answer
            . receive plainSettings later random
            . wire
        )
        [ "\"SIA-DCS\"0007L0#12[#12|NRP]"
        , "\"SIA-DCS\"0008R0L0#1234[#1234|NRP]"
        , "\"SIA-DCS\"0009L1234567#1234[]"
        ]
        `shouldBe` [Just (Duh, 7, "12"), Just (Duh, 8, "1234"), Just (Duh, 9, "1234")]
    it "RCV-08 gives no answer when the sequence or the account cannot be read" $
      answer (receive plainSettings later random (wire "\"SIA-DCS\"00x7L0#1234[]"))
        `shouldSatisfy` isNothing
    it
      "RCV-09 answers a plain event for an account with a key with DUH, unless plain events are allowed for it"
      $ ( fmap (\(token', _, _) -> token') (answerOf keyed {plainAccounts = Set.empty} (event False))
        , fmap (\(token', _, _) -> token') (answerOf keyed (event False))
        )
        `shouldBe` (Just (Duh, False), Just (Ack, False))
    it "RCV-10 extended data blocks with any letter do not change the answer, and no answer is RSP" $
      withNumTests 300 $
        property $ \(ValidFrame generated generatedKey random') ->
          let settings = keyed {portKeys = [testKey]}
              (frame', key) = known testKey generated generatedKey
              withBlocks = frame' {extendedBlocks = [ExtendedBlock letter' "x" | letter' <- "KQZ"]}
              answerFor value =
                fmap
                  (\(f, _) -> (token f, address f))
                  (answer (receive settings later random (fromRight "" (encode key random' value))))
           in kind (token frame') == Unknown "ABC-XYZ"
                || ( answeredInKind
                       frame'
                       key
                       (fmap (\(token', address') -> Frame token' address' "" [] Nothing) (answerFor frame'))
                       && answerFor withBlocks == answerFor frame' {extendedBlocks = []}
                       && maybe True ((/= Rsp) . kind . fst) (answerFor frame')
                   )
  describe "forced answers" $ do
    it
      "RCV-14 forces no answer, a NAK with the receiver's time or a DUH with the frame's address, in place of the rules' answer"
      $ fmap
        ( \forced' ->
            summary
              <$> answer (force forced' later (receive plainSettings later random (bytes Nothing (event False))))
        )
        [Silence, ForcedNak, ForcedDuh]
        `shouldBe` [ Nothing
                   , Just ((Nak, False), (0, Just "0", "0", "0"), Just (toTimestamp later))
                   , Just ((Duh, False), (7, Just "5", "AB", "1234"), Nothing)
                   ]
    it "RCV-14 sends the rules' answer with a wrong checksum or a wrong length field, of the same size" $ do
      let ruled = receive plainSettings later random (bytes Nothing (event False))
          sent forced' = maybe "" snd (answer (force forced' later ruled))
          original = maybe "" snd (answer ruled)
          envelopeOf = either (const Nothing) Just . readEnvelope
      ( fmap (\e -> checksumReceived e /= checksumComputed e) (envelopeOf (sent WrongChecksum))
        , fmap (\e -> lengthReceived e /= ByteString.length (counted e)) (envelopeOf (sent WrongLength))
        , fmap ByteString.length [sent WrongChecksum, sent WrongLength]
        )
        `shouldBe` (Just True, Just True, [ByteString.length original, ByteString.length original])
    it
      "RCV-14 forces no answer to an answer, to a frame with a wrong checksum or to a frame that does not decrypt"
      $ fmap
        (\(settings, given) -> answer (force ForcedNak later (receive settings later random given)))
        [ (plainSettings, bytes Nothing (event False) {token = Token Ack False})
        , (plainSettings, "\n0000" <> ByteString.drop 5 (bytes Nothing (event False)))
        , (keyed, bytes (Just otherKey) (event True))
        ]
        `shouldSatisfy` all isNothing
    it
      "RCV-14 forces every answer, or the first ones when a count is given and then answers by the rules"
      $ ( fmap (forcing (Forcing ForcedNak Nothing)) [0, 5]
        , fmap (forcing (Forcing ForcedNak (Just 2))) [0, 1, 2]
        , forcing ByRules 0
        )
        `shouldBe` ([Just ForcedNak, Just ForcedNak], [Just ForcedNak, Just ForcedNak, Nothing], Nothing)
  describe "stream" $ do
    it "RCV-11 skips bytes before a line feed and cuts frames where their length fields end them" $ do
      let first = bytes Nothing (event False)
          second = bytes Nothing (supervision Null False)
      splitFrames ("noise" <> first <> second <> ByteString.take 6 first)
        `shouldBe` ([first, second], ByteString.take 6 first)
    it "RCV-11 waits for the rest of a frame split over two reads" $ do
      let first = bytes Nothing (event False)
      splitFrames (ByteString.take 12 first) `shouldBe` ([], ByteString.take 12 first)
    it "RCV-11 a line feed left after a carriage return does not spoil the next frame (CHK-14)" $ do
      let first = bytes Nothing (event False)
          second = bytes Nothing (supervision Null False)
      fst (splitFrames (first <> "\n" <> second)) `shouldBe` [first, second]
    it "RCV-11 a line feed followed by no length header is skipped, and the frame after it is read" $ do
      let first = bytes Nothing (event False)
      splitFrames ("\nhello" <> first <> "\n0A") `shouldBe` ([first], "\n0A")
    it "RCV-11 frames are cut the same whether the stream arrives in one read or in several" $
      withNumTests 500 $
        property $ \(Pieces pieces) (Positive step) ->
          let stream = foldMap (piece (bytes Nothing (event False))) pieces
           in readInParts step stream == splitFrames stream
    it
      "RCV-11 a datagram ended by a carriage return and one line feed is answered as without the line feed"
      $ do
        let first = bytes Nothing (event False)
        fmap snd (answer (receive plainSettings later random (first <> "\n")))
          `shouldBe` fmap snd (answer (receive plainSettings later random first))
  where
    -- An encrypted event or supervision message must get an encrypted
    -- answer, or a property about answers compares nothing for it.
    -- A generated encrypted frame with a key the receiver has and a time
    -- in its window, so that it is answered.
    known usable frame' = \case
      Just _ -> (frame' {timestamp = Just (toTimestamp later)}, Just usable)
      Nothing -> (frame', Nothing)
    answeredInKind frame' key reply =
      isNothing key
        || kind (token frame') `notElem` [SiaDcs, AdmCid, Null, Xnm]
        || maybe False (encrypted . token) reply
    -- The frames a reader cuts when the stream comes in reads of the given
    -- size, each read added to the bytes kept from the one before.
    readInParts step stream =
      let go (frames, kept) part = let (new, kept') = splitFrames (kept <> part) in (frames <> new, kept')
       in foldl' go ([], ByteString.empty) (chunks step stream)
    chunks step stream
      | ByteString.null stream = []
      | otherwise = let (part, rest) = ByteString.splitAt step stream in part : chunks step rest
    later = addUTCTime 3600 noon
    random = ByteString.replicate 16 9
    plainSettings = defaultSettings
    keyed =
      defaultSettings
        { accountKeys = Map.singleton (hexNumber "1234") [testKey]
        , plainAccounts = Set.singleton (hexNumber "1234")
        }
    stamp = toTimestamp (addUTCTime (-5) later)
    event marked =
      Frame
        (Token SiaDcs marked)
        (Address (sequenceOf 7) (Just (hexNumber "5")) (hexNumber "AB") (hexNumber "1234"))
        "#1234|NRP"
        []
        (Just stamp)
    supervision kind' marked =
      (event marked)
        { token = Token kind' marked
        , address = (address (event marked)) {sequence = sequenceOf 0}
        , dataBlock = ""
        }
    bytes :: Maybe Key -> Frame -> ByteString
    bytes key = fromRight "" . encode key random
    answerOf ::
      Settings ->
      Frame ->
      Maybe ((Kind, Bool), (Int, Maybe ByteString, ByteString, ByteString), Maybe Timestamp)
    answerOf settings frame' =
      let key = if encrypted (token frame') then Just testKey else Nothing
       in summary <$> answer (receive settings later random (bytes key frame'))
    summary (Frame (Token kind' marked) (Address sequence' receiver prefix' account') _ _ stamp', _) =
      ( (kind', marked)
      , (sequenceNumber sequence', fmap hexText receiver, hexText prefix', hexText account')
      , stamp'
      )
    secrets = ["0123456789abcdef", encodeHex "0123456789abcdef", "000102030405060708090A0B0C0D0E0F"]
    opened answered =
      either
        (const "")
        (maybe "" (const (plainText answered)) . key)
        (decode (const [testKey, otherKey]) answered)
    plainText answered =
      fold
        [ text
        | Just sealed <-
            [ decodeHex (ByteString.drop 1 (snd (ByteString.breakSubstring "[" (ByteString.dropEnd 1 answered))))
            ]
        , k <- [testKey, otherKey]
        , Just text <- [decrypt k sealed]
        ]

-- | Parts of a TCP stream: a frame, the frame with a length field that
-- points elsewhere, or bytes of the characters a header is made of.
newtype Pieces = Pieces [Piece] deriving (Show)

data Piece = Whole | Stretched !Int | Noise !ByteString deriving (Show)

instance Arbitrary Pieces where
  arbitrary =
    Pieces
      <$> listOf
        ( oneof
            [ pure Whole
            , Stretched <$> elements [-3, -1, 1, 2, 40]
            , Noise . ByteString.pack <$> listOf (elements [10, 13, 48, 49, 65, 104])
            ]
        )

-- | The bytes of a piece, made from one frame.
piece :: ByteString -> Piece -> ByteString
piece frame' = \case
  Whole -> frame'
  Stretched by ->
    let size = ByteString.length frame' - 10 + by
     in ByteString.take 5 frame' <> "0" <> showHex 3 (toInteger size) <> ByteString.drop 9 frame'
  Noise bytes' -> bytes'
