{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | What the commands print, as text or as one JSON object a line
-- (SPECIFICATION.md, CLI-01 to CLI-06). Every builder gives both forms, so
-- that they cannot say different things.
module DC09.Report
  ( Format (..)
  , formatNames
  , Record
  , render
  , decodedRecord
  , listeningRecord
  , heardRecord
  , sentRecord
  , answerRecord
  , resultRecord
  , checkHeader
  , caseRecord
  , checkSummary
  , probeRecord
  , problemRecord
  ) where

import DC09.Check
  ( Case (..)
  , Context (..)
  , Exchange (..)
  , Verdict (..)
  , describeBytes
  , describeFrame
  )
import DC09.Cipher (Key, keyLength)
import DC09.Event (Block (..), ContactId (..), Event (..), Names, Qualifier (..), nameOf, readEvent)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , ExtendedBlock (..)
  , Frame (..)
  , Token (..)
  , hexText
  , sequenceNumber
  , tokenName
  )
import DC09.Hex (showHex)
import DC09.Receiver (Reception (..))
import DC09.Refusal (Refusal (..), describeRefusal, fieldName)
import DC09.Timestamp (formatTimestamp)
import DC09.Transport (Protocol, protocolName)
import DC09.Windows1252 (toChar)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Prelude hiding (sequence)

data Format = Plain | Json
  deriving (Eq, Show)

-- | The words of @--format@.
formatNames :: [(String, Format)]
formatNames = [("text", Plain), ("json", Json)]

-- | Lines of text and the JSON object that say the same.
data Record = Record [Text] Value

render :: Format -> Record -> [Text]
render Plain (Record lines' _) = lines'
render Json (Record _ value) = [decodeUtf8Lenient (Lazy.toStrict (Aeson.encode value))]

-- | Lines of a label and a value, the values in one column.
labelled :: [(Text, Text)] -> [Text]
labelled = fmap (\(label, value) -> Text.justifyLeft 10 ' ' label <> value)

-- | A frame as decoded, or the refusal (CLI-01).
decodedRecord :: Maybe Names -> Either Refusal Decoded -> Record
decodedRecord _ (Left refusal) = refusalRecord refusal
decodedRecord names (Right decoded) =
  Record
    (labelled (frameLines frame' <> envelopeLines <> keyLine <> eventLines))
    ( object
        ( frameFields frame'
            <> [ "checksum"
                   .= object
                     ["received" .= hex4 (checksumReceived envelope'), "computed" .= hex4 (checksumComputed envelope')]
               , "length"
                   .= object ["received" .= lengthReceived envelope', "counted" .= ByteString.length (counted envelope')]
               , "keyBits" .= fmap ((* 8) . keyLength) (key decoded)
               , "event" .= eventValue names frame'
               ]
        )
    )
  where
    frame' = frame decoded
    envelope' = envelope decoded
    envelopeLines =
      [
        ( "checksum"
        , "received "
            <> hex4 (checksumReceived envelope')
            <> ", computed "
            <> hex4 (checksumComputed envelope')
        )
      ,
        ( "length"
        , "received "
            <> lengthText (lengthReceived envelope')
            <> ", counted "
            <> lengthText (ByteString.length (counted envelope'))
        )
      ]
    keyLine = [("key", Text.pack (show key')) | Just key' <- [key decoded]]
    eventLines = [("event", text) | text <- eventText names frame']

frameLines :: Frame -> [(Text, Text)]
frameLines frame' =
  [ ("token", windows (tokenName (token frame')))
  , ("sequence", sequenceText (address frame'))
  , ("receiver", maybe "-" (("R" <>) . windows . hexText) (receiverNumber (address frame')))
  , ("prefix", "L" <> windows (hexText (prefix (address frame'))))
  , ("account", "#" <> windows (hexText (account (address frame'))))
  , ("data", windows (dataBlock frame'))
  ]
    <> [ ("extended", "[" <> Text.singleton letter' <> "] " <> windows content')
       | ExtendedBlock letter' content' <- extendedBlocks frame'
       ]
    <> [("timestamp", windows (formatTimestamp stamp)) | Just stamp <- [timestamp frame']]

frameFields :: Frame -> [(Aeson.Key, Value)]
frameFields frame' =
  [ "token" .= windows (tokenName (token frame'))
  , "encrypted" .= encrypted (token frame')
  , "sequence" .= sequenceText (address frame')
  , "receiver" .= fmap (windows . hexText) (receiverNumber (address frame'))
  , "prefix" .= windows (hexText (prefix (address frame')))
  , "account" .= windows (hexText (account (address frame')))
  , "data" .= windows (dataBlock frame')
  , "extended"
      .= [ object ["letter" .= letter', "content" .= windows content']
         | ExtendedBlock letter' content' <- extendedBlocks frame'
         ]
  , "timestamp" .= fmap (windows . formatTimestamp) (timestamp frame')
  ]

-- | The event of the data block in words, with names from the user's
-- file (PAY-01 to PAY-03).
eventText :: Maybe Names -> Frame -> [Text]
eventText names frame'
  | ByteString.null (dataBlock frame') = []
  | otherwise = case readEvent (kind (token frame')) (dataBlock frame') of
      Sia _ blocks -> fmap siaBlock blocks
      Cid _ (ContactId qualifier code group zone) ->
        [ qualifierName qualifier
            <> " "
            <> windows code
            <> named code
            <> ", group "
            <> windows group
            <> ", zone or user "
            <> windows zone
        ]
      Raw bytes -> [windows bytes]
  where
    siaBlock (Code code number) = windows code <> maybe "" ((" " <>) . windows) number <> named code
    siaBlock (Text bytes) = windows bytes
    named code = maybe "" (\name -> " (" <> name <> ")") (names >>= (`nameOf` code))

eventValue :: Maybe Names -> Frame -> Value
eventValue names frame' = case readEvent (kind (token frame')) (dataBlock frame') of
  Sia account' blocks ->
    object
      [ "form" .= ("SIA-DCS" :: Text)
      , "account" .= fmap windows account'
      , "blocks" .= fmap siaBlock blocks
      ]
  Cid account' (ContactId qualifier code group zone) ->
    object
      [ "form" .= ("Contact ID" :: Text)
      , "account" .= fmap windows account'
      , "qualifier" .= qualifierName qualifier
      , "code" .= windows code
      , "name" .= nameFor code
      , "group" .= windows group
      , "zone" .= windows zone
      ]
  Raw bytes -> object ["form" .= ("other" :: Text), "text" .= windows bytes]
  where
    siaBlock (Code code number) = object ["code" .= windows code, "number" .= fmap windows number, "name" .= nameFor code]
    siaBlock (Text bytes) = object ["text" .= windows bytes]
    nameFor code = names >>= (`nameOf` code)

qualifierName :: Qualifier -> Text
qualifierName = \case
  New -> "new"
  Restore -> "restore"
  Repeat -> "repeat"

refusalRecord :: Refusal -> Record
refusalRecord refusal =
  Record
    (labelled [("refused", describeRefusal refusal)])
    (object ["refused" .= refusalValue refusal])

refusalValue :: Refusal -> Value
refusalValue refusal =
  object
    ["field" .= fieldName (field refusal), "position" .= position refusal, "reason" .= reason refusal]

-- | The listener is ready (CLI-03).
listeningRecord :: Int -> Record
listeningRecord port =
  Record
    ["listening on port " <> showNumber port <> " over TCP and UDP"]
    (object ["listening" .= port])

-- | One frame a listener received and its answer (CLI-03).
heardRecord :: Protocol -> Text -> Maybe Names -> Reception -> Record
heardRecord protocol' peer names reception =
  Record
    [protocolName protocol' <> " " <> peer <> " received " <> receivedText <> "; " <> answerText]
    ( object
        [ "protocol" .= protocolName protocol'
        , "peer" .= peer
        , "received"
            .= either
              refusalValue
              (\decoded -> object (frameFields (frame decoded) <> ["event" .= eventValue names (frame decoded)]))
              (outcome reception)
        , "answer" .= fmap (object . frameFields . fst) (answer reception)
        ]
    )
  where
    receivedText = case outcome reception of
      Left refusal -> "a refused frame: " <> describeRefusal refusal
      Right decoded ->
        describeFrame (frame decoded)
          <> foldMap (" " <>) (eventText names (frame decoded))
          <> if checksumReceived (envelope decoded) /= checksumComputed (envelope decoded)
            then " with a wrong checksum"
            else ""
    answerText = maybe "no answer" (("answered " <>) . describeFrame . fst) (answer reception)

-- | A frame a transmitter sent (CLI-02).
sentRecord :: [Key] -> Int -> ByteString -> Record
sentRecord keys' attempt' bytes =
  Record
    [ "sent "
        <> describeBytes keys' bytes
        <> ", attempt "
        <> showNumber attempt'
        <> ", "
        <> showNumber (ByteString.length bytes)
        <> " bytes"
    ]
    ( object
        ["sent" .= describeBytes keys' bytes, "attempt" .= attempt', "bytes" .= ByteString.length bytes]
    )

-- | An answer, or none, to a frame sent (CLI-02).
answerRecord :: [Key] -> Maybe ByteString -> Record
answerRecord keys' got =
  Record
    [maybe "answer none within the timeout" (("answer " <>) . describeBytes keys') got]
    (object ["answer" .= fmap (describeBytes keys') got])

-- | How a message ended (CLI-02).
resultRecord :: Bool -> Text -> Record
resultRecord succeeded detail =
  Record
    [(if succeeded then "result acknowledged: " else "result failed: ") <> detail]
    (object ["result" .= (if succeeded then "acknowledged" else "failed" :: Text), "detail" .= detail])

-- | The receiver and the account, before the first frame (CLI-04).
checkHeader :: Text -> Context -> Record
checkHeader receiver context =
  Record
    [ "receiver "
        <> receiver
        <> " over "
        <> protocolName (protocol context)
        <> ", account #"
        <> windows (hexText (site context))
        <> ", prefix L"
        <> windows (hexText (sitePrefix context))
        <> maybe "" ((", receiver number R" <>) . windows . hexText) (siteReceiver context)
        <> ", keys of "
        <> ( if null (keys context)
               then "none"
               else Text.intercalate ", " (fmap (showNumber . (* 8) . keyLength) (keys context)) <> " bits"
           )
    ]
    ( object
        [ "receiver" .= receiver
        , "protocol" .= protocolName (protocol context)
        , "account" .= windows (hexText (site context))
        , "prefix" .= windows (hexText (sitePrefix context))
        , "receiverNumber" .= fmap (windows . hexText) (siteReceiver context)
        , "keyBits" .= fmap ((* 8) . keyLength) (keys context)
        ]
    )

-- | One case: the frames sent, the answers expected and received, the
-- verdict and the sections of the standard (CLI-04).
caseRecord :: Context -> Case -> [Exchange] -> Verdict -> Record
caseRecord context case' exchanges verdict' =
  Record
    ( (identifier case' <> " " <> title case' <> sectionText)
        : concatMap exchangeLines exchanges
          <> ["  " <> verdictText verdict']
    )
    ( object
        [ "case" .= identifier case'
        , "title" .= title case'
        , "sections" .= sections case'
        , "judged" .= judged case'
        , "exchanges" .= fmap exchangeValue exchanges
        , "verdict" .= verdictName verdict'
        , "detail" .= verdictDetail verdict'
        ]
    )
  where
    sectionText = if null (sections case') then "" else " (" <> Text.intercalate ", " (sections case') <> ")"
    exchangeLines exchange =
      fmap
        ("  " <>)
        ( labelled
            [ ("sent", describeBytes (keys context) (sent exchange))
            , ("expected", maybe "no answer" describeFrame (expected exchange))
            , ("received", maybe "no answer" (describeBytes (keys context)) (received exchange))
            ]
        )
    exchangeValue exchange =
      object
        [ "sent" .= describeBytes (keys context) (sent exchange)
        , "expected" .= fmap describeFrame (expected exchange)
        , "received" .= fmap (describeBytes (keys context)) (received exchange)
        , "difference" .= either Just (const Nothing) (difference exchange)
        ]

verdictText :: Verdict -> Text
verdictText verdict' = verdictName verdict' <> maybe "" (": " <>) (verdictDetail verdict')

verdictName :: Verdict -> Text
verdictName = \case
  Passed -> "passed"
  Failed _ -> "failed"
  Reported _ -> "reported"
  NotRunBecause _ -> "not run"

verdictDetail :: Verdict -> Maybe Text
verdictDetail = \case
  Passed -> Nothing
  Failed why -> Just why
  Reported what -> Just what
  NotRunBecause why -> Just why

-- | The counts of the verdicts, after the last case.
checkSummary :: [Verdict] -> Record
checkSummary verdicts =
  Record
    [Text.intercalate ", " [name <> " " <> showNumber count | (name, count) <- counts]]
    (object [Key.fromText (Text.replace " " "_" name) .= count | (name, count) <- counts])
  where
    tally = Map.fromListWith (+) [(verdictName verdict', 1 :: Int) | verdict' <- verdicts]
    counts = [(name, Map.findWithDefault 0 name tally) | name <- ["passed", "failed", "reported", "not run"]]

-- | The one line of @probe@ (CLI-05).
probeRecord :: Bool -> Text -> Int -> Record
probeRecord ok detail milliseconds =
  Record
    [(if ok then "OK " else "FAIL ") <> detail <> " " <> showNumber milliseconds <> " ms"]
    ( object
        [ "result" .= (if ok then "OK" else "FAIL" :: Text)
        , "answer" .= detail
        , "milliseconds" .= milliseconds
        ]
    )

-- | A fault that ends a command: no connection, a key not found, a file
-- that cannot be read.
problemRecord :: Text -> Record
problemRecord why = Record [why] (object ["problem" .= why])

hex4 :: (Integral a) => a -> Text
hex4 = windows . showHex 4 . toInteger

-- | A length as the frame writes it, and in decimal.
lengthText :: Int -> Text
lengthText size = "0" <> windows (showHex 3 (toInteger size)) <> " (" <> showNumber size <> ")"

sequenceText :: Address -> Text
sequenceText = Text.justifyRight 4 '0' . showNumber . sequenceNumber . sequence

showNumber :: Int -> Text
showNumber = Text.pack . show

-- | Bytes of a frame as Windows-1252 characters (FRM-08).
windows :: ByteString -> Text
windows = Text.pack . fmap toChar . ByteString.unpack
