{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | The cases of @check@ (SPECIFICATION.md, section 10). A case is a plan
-- of frames; the answer expected for each frame is the answer of the
-- receiver function (decision 0007). Sending and waiting are left to the
-- command line.
module DC09.Check
  ( Context (..)
  , Case (..)
  , Plan (..)
  , Step (..)
  , Shape (..)
  , Moment (..)
  , Exchange (..)
  , Verdict (..)
  , cases
  , clockStep
  , expect
  , judge
  , verdict
  , exchangeAfter
  , acknowledges
  , receiverClock
  , supervisionFrame
  , describeFrame
  , describeBytes
  ) where

import DC09.Checksum (checksum)
import DC09.Cipher (Key, keyLength, makeKey)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , ExtendedBlock (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Sequence
  , Token (..)
  , accountText
  , decode
  , encode
  , hexText
  , makeHexNumber
  , makeSequence
  , readEnvelope
  , readHeader
  , seal
  , sequenceNumber
  , supervisionSequence
  , tokenName
  , wrap
  )
import DC09.Hex (showHex)
import DC09.Receiver (Reception (answer), Settings (..), defaultSettings, receive)
import DC09.Refusal (Refusal (..), describeRefusal)
import DC09.Refusal qualified as Field
import DC09.Stream (splitFrames)
import DC09.Timestamp (timestampTime, toTimestamp)
import DC09.Transport (Protocol (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (fromLeft, fromRight, lefts)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Prelude hiding (sequence)

-- | What the user named: the protocol, the account with its prefix and
-- receiver number, and the keys of the account.
data Context = Context
  { protocol :: Protocol
  , site :: HexNumber
  , sitePrefix :: HexNumber
  , siteReceiver :: Maybe HexNumber
  , keys :: [Key]
  }

data Case = Case
  { identifier :: Text
  , title :: Text
  , sections :: [Text]
  -- ^ Sections of the standard; none for a case it does not settle.
  , judged :: Bool
  , plan :: Plan
  }

data Plan = NotRun Text | Steps [Step]

-- | Frames sent together, built from the moment they are sent.
data Step = Step
  { shape :: Shape
  , build :: Moment -> [ByteString]
  , learnsClock :: Bool
  -- ^ The receiver's time is taken from the answer (CHK-11).
  }

data Shape
  = -- | Each frame on its own, its answer read before the next is sent.
    Separately
  | -- | All frames in one write, then one answer read for each.
    Together
  | -- | The frame in two writes a second apart (CHK-19).
    Split
  deriving (Eq, Show)

-- | The receiver's time as @check@ knows it, and random bytes for pads and
-- for another key (96 bytes).
data Moment = Moment {estimate :: UTCTime, random :: ByteString}

-- | One frame sent, the answer expected and the answer received.
data Exchange = Exchange
  { sent :: ByteString
  , expected :: Maybe Frame
  , received :: Maybe ByteString
  , difference :: Either Text ()
  }

data Verdict = Passed | Failed Text | Reported Text | NotRunBecause Text
  deriving (Eq, Show)

-- | The first frame of CHK-11, ten minutes behind, sent once before the
-- cases when a key is given: the receiver's time taken from its @NAK@
-- lets the encrypted cases before CHK-11 be judged by the receiver's
-- clock too (section 10).
clockStep :: Context -> Maybe Step
clockStep context =
  listToMaybe
    [first | case' <- cases context, identifier case' == "CHK-11", Steps (first : _) <- [plan case']]

-- | Every case, in order.
cases :: Context -> [Case]
cases context =
  [ judgedCase
      "CHK-01"
      "plain SIA-DCS test event"
      ["5.5.3.1", "C.2.3.9"]
      [each [plain (event SiaDcs 1)]]
  , judgedCase "CHK-02" "plain ADM-CID test event" ["5.5.3.1"] [each [plain (event AdmCid 2)]]
  , judgedCase
      "CHK-03"
      "NULL, and XNM with an extended data block"
      ["5.5.2.1", "C.2.3.14"]
      [each [plain (supervision Null), plain extendedNull]]
  , judgedCase
      "CHK-04"
      "test event with extended data blocks M and V"
      ["5.5.1.8", "C.2.3.10", "C.2.3.11"]
      [each [plain marked]]
  , judgedCase
      "CHK-05"
      "account of 16 digits, prefix of 6, no receiver number; then account of 3"
      ["5.5.1.6", "C.2.3.8"]
      [each [plain (wide "0123456789ABCDEF"), plain (wide "123")]]
  , judgedCase
      "CHK-06"
      ( if ByteString.any (`ByteString.elem` "ABCDEFabcdef") (hexText (site context))
          then "checksum and account in lower-case hexadecimal"
          else
            "checksum in lower-case hexadecimal; the account "
              <> decodeLatin1 (hexText (site context))
              <> " has no letters to write in lower case"
      )
      ["5.4.7"]
      [each [const lowered]]
  , judgedCase
      "CHK-07"
      "sequences 9999 and 0001"
      ["5.5.1.5", "C.2.3.7"]
      [each [plain (event SiaDcs 9999), plain (event SiaDcs 1)]]
  , judgedCase "CHK-08" "wrong checksum" ["5.6.2.2", "C.2.3.5"] [each [const wrongChecksum]]
  , judgedCase
      "CHK-09"
      "token ABC-XYZ"
      ["5.5.3.3", "5.6.2.3", "C.2.3.6", "C.2.3.15"]
      [each [plain unknown]]
  ]
    <> fmap encryptedCase [16, 24, 32]
    <> [ withKey "CHK-11" "timestamp window" ["5.5.1.9", "5.5.3.2", "5.6.2.1", "C.2.3.13"] True $ \key ->
           Step Separately (sealedAt key (-600)) True
             : [each [sealedAt key offset] | offset <- [15, -35, 25, -45]]
       , withKey "CHK-12" "encrypted event with another key of the same length" ["5.6.2.4"] True $ \key ->
           [ each
               [ \moment -> [bytes | Just other <- [anotherKey key moment], bytes <- sealed other moment (event SiaDcs 12)]
               ]
           ]
       , reported
           "CHK-13"
           "a byte above 127 in the data block"
           (Steps [each [plain (event SiaDcs 13) {dataBlock = report <> "/A\xE9"}]])
       , reported
           "CHK-14"
           "a frame ended by carriage return and line feed"
           (Steps [each [fmap (<> "\n") . plain (event SiaDcs 14)]])
       , reported
           "CHK-15"
           "a length field that disagrees with the content"
           (Steps [each [fmap longer . plain (event SiaDcs 15)]])
       , withKey "CHK-16" "an encrypted frame without a timestamp" [] False $ \key -> [each [unstamped key]]
       , withKey "CHK-17" "an encrypted frame sent again, unchanged, after it was acknowledged" [] False $ \key ->
           [each [\moment -> concat (replicate 2 (sealed key moment (event SiaDcs 17)))]]
       , withKey "CHK-18" "a plain event for an account that has a key" [] False $
           const [each [plain (event SiaDcs 18)]]
       , reported "CHK-19" "two frames in one TCP write, and one frame in two writes a second apart" $ case protocol context of
           Tcp ->
             Steps
               [ Step Together (\moment -> plain (event SiaDcs 19) moment <> plain (event SiaDcs 20) moment) False
               , Step Split (plain (event SiaDcs 21)) False
               ]
           Udp -> NotRun "over TCP only"
       , reported "CHK-20" "a frame and 100 bytes in one datagram, and a datagram of 8,192 bytes" $ case protocol context of
           Udp -> Steps [each [fmap (<> Char8.replicate 100 'x') . plain (event SiaDcs 22)], each [const [large]]]
           Tcp -> NotRun "over UDP only"
       ]
  where
    judgedCase name title' sections' steps = Case name title' sections' True (Steps steps)
    reported name title' = Case name title' [] False
    each builders = Step Separately (\moment -> concatMap ($ moment) builders) False
    withKey name title' sections' judged' steps = Case name title' sections' judged' $ case keys context of
      key : _ -> Steps (steps key)
      [] -> NotRun "no key given: 128, 192 or 256 bits"
    encryptedCase size =
      let name = "CHK-10 " <> Text.pack (show (8 * size))
          title' = "encrypted test event, *NULL and *XNM with a key of " <> Text.pack (show (8 * size)) <> " bits"
       in Case name title' ["5.4", "5.5.2.1", "5.5.3.1", "C.2.3.3", "C.2.3.4"] True $ case filter ((== size) . keyLength) (keys context) of
            key : _ ->
              Steps
                [each [\moment -> concatMap (sealed key moment) [event SiaDcs 10, supervision Null, extendedNull]]]
            [] -> NotRun ("no key of " <> Text.pack (show (8 * size)) <> " bits given")
    address' number = Address (sequenceOf number) (siteReceiver context) (sitePrefix context) (site context)
    report = "#" <> hexText (site context) <> "|NRP"
    event kind' number =
      Frame
        (Token kind' False)
        (address' number)
        (if kind' == AdmCid then "#" <> hexText (site context) <> "|1602 00 000" else report)
        []
        Nothing
    supervision kind' = Frame (Token kind' False) (address' 0) "" [] Nothing
    extendedNull = (supervision Xnm) {extendedBlocks = [ExtendedBlock 'M' "0123456789AB"]}
    marked = (event SiaDcs 4) {extendedBlocks = [ExtendedBlock 'M' "0123456789AB", ExtendedBlock 'V' "1"]}
    wide digits =
      (event SiaDcs 5)
        { address = Address (sequenceOf 5) Nothing (hex "123456") (hex digits)
        , dataBlock = "#" <> digits <> "|NRP"
        }
    unknown = (event SiaDcs 9) {token = Token (Unknown "ABC-XYZ") False, dataBlock = report <> "]"}
    plain frame' _ = either (const []) pure (encode Nothing ByteString.empty frame')
    sealed key moment frame' =
      either
        (const [])
        pure
        ( encode
            (Just key)
            (random moment)
            frame' {token = (token frame') {encrypted = True}, timestamp = Just (toTimestamp (estimate moment))}
        )
    sealedAt :: Key -> NominalDiffTime -> Moment -> [ByteString]
    sealedAt key offset moment = sealed key moment {estimate = addUTCTime offset (estimate moment)} (event SiaDcs 11)
    -- The first sequence from 6 on whose checksum has a letter, so that the
    -- checksum has something to write in lower case.
    lowered =
      take
        1
        [ bytes
        | number <- [6, 106 .. 9906]
        , bytes <- concatMap lowerCase (plain (event SiaDcs number) ())
        , ByteString.any (>= 0x61) (ByteString.take 5 bytes)
        ]
    -- The address, between the quote that ends the token and the data
    -- block, in lower case, then the checksum of the frame so written.
    lowerCase bytes =
      let (name, afterName) = ByteString.break (== 0x22) (ByteString.drop 1 (counted' bytes))
          (header', rest) = ByteString.break (== 0x5B) (ByteString.drop 1 afterName)
          framed = wrap ("\"" <> name <> "\"" <> ByteString.map lowerHex header' <> rest)
       in [ ByteString.take 1 framed
              <> ByteString.map lowerHex (ByteString.take 4 (ByteString.drop 1 framed))
              <> ByteString.drop 5 framed
          ]
    wrongChecksum =
      concatMap
        ( \bytes ->
            [ ByteString.take 1 bytes
                <> showHex 4 (toInteger (checksum (counted' bytes) + 1))
                <> ByteString.drop 5 bytes
            ]
        )
        (plain (event SiaDcs 8) ())
    longer bytes =
      ByteString.take 5 bytes
        <> "0"
        <> showHex 3 (toInteger (ByteString.length (counted' bytes) + 1))
        <> ByteString.drop 9 bytes
    counted' bytes = ByteString.dropEnd 1 (ByteString.drop 9 bytes)
    unstamped key moment =
      [ wrap (ByteString.takeWhile (/= 0x5B) starred <> "[" <> region)
      | bytes <- plain (event SiaDcs 16) ()
      , let starred = "\"*" <> ByteString.drop 1 (counted' bytes)
      , Just region <- [seal key (random moment) (report <> "]")]
      ]
    large =
      let filled text = wrap ("\"SIA-DCS\"0022L0#" <> hexText (site context) <> "[" <> report <> "/A" <> text <> "]")
       in filled (Char8.replicate (8192 - ByteString.length (filled "")) 'x')
    anotherKey key moment = makeKey (ByteString.take (keyLength key) (ByteString.drop 16 (random moment)))
    hex digits = fromMaybe (site context) (makeHexNumber digits)
    lowerHex byte = if byte >= 0x41 && byte <= 0x46 then byte + 32 else byte

sequenceOf :: Int -> Sequence
sequenceOf number = fromMaybe supervisionSequence (makeSequence number)

-- | The receiver function as @check@ expects a receiver to behave: the
-- keys of the account, and plain events allowed for it (CHK-01).
model :: Context -> Settings
model context =
  defaultSettings
    { accountKeys = Map.singleton (site context) (keys context)
    , plainAccounts = Set.singleton (site context)
    }

-- | The answer the receiver function gives to a frame at the given time.
expect :: Context -> UTCTime -> ByteString -> Maybe Frame
expect context clock bytes = case protocol context of
  -- Over TCP the receiver cuts the stream into frames first (RCV-11). When
  -- it cuts none, as for a length field past the end (CHK-15), it waits for
  -- more bytes and gives no answer.
  Tcp -> case splitFrames bytes of
    (first : _, _) -> answerTo first
    ([], _) -> Nothing
  Udp -> answerTo bytes
  where
    answerTo = fmap fst . answer . receive (model context) clock (ByteString.replicate 16 0)

-- | Compares an answer received with the answer expected: the checksum,
-- the token, the sequence, the receiver number, the prefix and the account;
-- an encrypted answer must also decrypt with a key of the case, and the
-- decoder reads an encrypted frame only with its timestamp. A @NAK@ must
-- carry the receiver's time and no data (RCV-04). The pad and the time are
-- not compared.
judge :: Context -> Maybe Frame -> Maybe ByteString -> Either Text ()
judge context wanted got = case (wanted, got) of
  (Nothing, Nothing) -> Right ()
  (Nothing, Just bytes) -> Left ("no answer expected, " <> describeBytes (keys context) bytes <> " received")
  (Just frame', Nothing) -> Left (describeFrame frame' <> " expected, no answer received")
  (Just frame', Just bytes) -> case decode (const (keys context)) bytes of
    Left _ ->
      Left (describeFrame frame' <> " expected, " <> describeBytes (keys context) bytes <> " received")
    Right decoded
      | checksumReceived (envelope decoded) /= checksumComputed (envelope decoded) ->
          Left
            ( describeFrame frame'
                <> " expected, "
                <> describeFrame (frame decoded)
                <> " with a wrong checksum received"
            )
      | token (frame decoded) /= token frame' || address (frame decoded) /= address frame' ->
          Left (describeFrame frame' <> " expected, " <> describeFrame (frame decoded) <> " received")
      | kind (token frame') == Nak
          && (isNothing (timestamp (frame decoded)) || not (ByteString.null (dataBlock (frame decoded)))) ->
          Left
            (describeFrame frame' <> " expected with the receiver's time and no data, another form received")
      | otherwise -> Right ()

-- | One frame of a case: the answer received, or why the frame could not be
-- sent, which is a difference and not an answer awaited.
exchangeAfter :: Context -> UTCTime -> ByteString -> Either Text (Maybe ByteString) -> Exchange
exchangeAfter context estimate' bytes = \case
  Left why -> Exchange bytes wanted Nothing (Left ("not sent: " <> why))
  Right got -> Exchange bytes wanted got (judge context wanted got)
  where
    wanted = expect context estimate' bytes

-- | Whether the receiver acknowledged the @NULL@ sent after a case: an
-- answer must be expected and agree; a @NULL@ that could not be built is
-- never acknowledged (section 10).
acknowledges :: Context -> UTCTime -> ByteString -> Maybe ByteString -> Bool
acknowledges context estimate' bytes got = case expect context estimate' bytes of
  Just wanted -> judge context (Just wanted) got == Right ()
  Nothing -> False

-- | The verdict of a case from its exchanges and whether the receiver
-- acknowledged the @NULL@ sent after it.
verdict :: Bool -> [Exchange] -> Bool -> Verdict
verdict judged' exchanges acknowledged
  | not acknowledged = Failed "the receiver did not acknowledge NULL after the case"
  | not judged' = Reported (Text.intercalate "; " (fmap happened exchanges))
  | null exchanges = Failed "no frame of the case could be built"
  | otherwise = case lefts (fmap difference exchanges) of
      [] -> Passed
      why : _ -> Failed why
  where
    -- An answer that agrees is named by the frame expected, which the
    -- keys of the case have read; one that does not, by the difference.
    happened exchange = fromLeft (maybe "no answer" describeFrame (expected exchange)) (difference exchange)

-- | The time of the receiver in a negative acknowledgement (CHK-11).
receiverClock :: ByteString -> Maybe UTCTime
receiverClock bytes = case decode (const []) bytes of
  Right decoded | kind (token (frame decoded)) == Nak -> timestampTime <$> timestamp (frame decoded)
  _ -> Nothing

-- | The plain @NULL@ sent after every case.
supervisionFrame :: Context -> ByteString
supervisionFrame context =
  fromRight
    ByteString.empty
    ( encode
        Nothing
        ByteString.empty
        ( Frame
            (Token Null False)
            (Address supervisionSequence (siteReceiver context) (sitePrefix context) (site context))
            ""
            []
            Nothing
        )
    )

-- | Token, sequence, receiver number, prefix and account in one line.
describeFrame :: Frame -> Text
describeFrame frame' =
  decodeLatin1 (tokenName (token frame'))
    <> " "
    <> describeAddress (kind (token frame')) (address frame')

describeAddress :: Kind -> Address -> Text
describeAddress kind' (Address sequence' receiver prefix' account') =
  Text.justifyRight 4 '0' (Text.pack (show (sequenceNumber sequence')))
    <> maybe "" ((" R" <>) . decodeLatin1 . hexText) receiver
    <> " L"
    <> decodeLatin1 (hexText prefix')
    <> " "
    <> decodeLatin1 (accountText kind' account')

-- | Bytes of a frame in words, read with the keys given. The header of an
-- encrypted frame is plain, so it is shown even when no key reads it.
describeBytes :: [Key] -> ByteString -> Text
describeBytes keys' bytes = case decode (const keys') bytes of
  Right decoded -> describeFrame (frame decoded)
  Left refusal
    | field refusal `elem` [Field.Decryption, Field.Key]
    , Right envelope' <- readEnvelope bytes
    , Just (token', address') <- readHeader envelope' ->
        decodeLatin1 (ByteString.takeWhile (/= 0x22) (ByteString.drop 1 (counted envelope')))
          <> " "
          <> describeAddress (kind token') address'
          <> ", not decrypted"
    | otherwise ->
        Text.pack (show (ByteString.length bytes))
          <> " bytes that are not a frame ("
          <> describeRefusal refusal
          <> ")"
