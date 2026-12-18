{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | What the commands print, as text or as one JSON object a line
-- (SPECIFICATION.md, CLI-01 to CLI-06). Every builder gives both forms, so
-- that they cannot say different things. Colour is chosen here and only
-- here; JSON never carries it.
module DC09.Report
  ( Format (..)
  , formatNames
  , Colour (..)
  , ColourChoice (..)
  , colourNames
  , chooseColour
  , allowsColour
  , withColour
  , Record
  , render
  , recordValue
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
  , accountText
  , hexText
  , padOf
  , sequenceNumber
  , tokenName
  )
import DC09.Hex (encodeHex, showHex)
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
import Data.Char (isControl, ord)
import Data.List (intersperse)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time (NominalDiffTime)
import Prelude hiding (sequence)

data Format = Plain Colour | Json
  deriving (Eq, Show)

-- | Whether text carries the escape codes of terminal colours (CLI-06).
data Colour = NoColour | AnsiColour
  deriving (Eq, Show)

-- | The words of @--color@.
data ColourChoice = Auto | Always | Never

-- | The words of @--format@; the colour of text is set after the choice
-- of @--color@ is known.
formatNames :: [(String, Format)]
formatNames = [("text", Plain NoColour), ("json", Json)]

colourNames :: [(String, ColourChoice)]
colourNames = [("auto", Auto), ("always", Always), ("never", Never)]

-- | The colour of the text, given whether the place it goes allows it.
chooseColour :: ColourChoice -> Bool -> Colour
chooseColour Auto allowed = if allowed then AnsiColour else NoColour
chooseColour Always _ = AnsiColour
chooseColour Never _ = NoColour

-- | Standard output allows colour when it is a terminal and the variable
-- NO_COLOR is unset or empty (https://no-color.org).
allowsColour :: Bool -> Maybe String -> Bool
allowsColour terminal variable = terminal && maybe True null variable

withColour :: Colour -> Format -> Format
withColour colour (Plain _) = Plain colour
withColour _ Json = Json

-- | A piece of a line of text and the colour it has on a terminal.
data Piece = Piece (Maybe Tint) Text

data Tint = Green | Red | Yellow | Dim

-- | Lines of text and the JSON object that say the same.
data Record = Record [[Piece]] Value

-- | A record whose text has no colour.
textRecord :: [Text] -> Value -> Record
textRecord = Record . fmap plain

plain :: Text -> [Piece]
plain text = [Piece Nothing text]

-- | The JSON form of a record, for a page that shows it (SRV-05).
recordValue :: Record -> Value
recordValue (Record _ value) = value

render :: Format -> Record -> [Text]
render (Plain colour) (Record lines' _) = fmap (foldMap (paint colour . visible)) lines'
render Json (Record _ value) = [decodeUtf8Lenient (Lazy.toStrict (Aeson.encode value))]

-- | Control characters written as @\\xHH@ (CLI-06): the data of a frame
-- comes from the sender, and in a terminal or a log a raw escape or line
-- feed would move the cursor or start a forged line. Colour is painted
-- after this, so its own escapes stay.
visible :: Piece -> Piece
visible (Piece tint text) = Piece tint (Text.concatMap escaped text)
  where
    escaped c
      | isControl c = "\\x" <> windows (showHex 2 (toInteger (ord c)))
      | otherwise = Text.singleton c

paint :: Colour -> Piece -> Text
paint AnsiColour (Piece (Just tint) text) = "\ESC[" <> tintCode tint <> "m" <> text <> "\ESC[0m"
paint _ (Piece _ text) = text

-- | Select Graphic Rendition codes of ECMA-48.
tintCode :: Tint -> Text
tintCode = \case
  Green -> "32"
  Red -> "31"
  Yellow -> "33"
  Dim -> "2"

-- | A word in its colour, then the spaces that make it a label of 10.
labelPieces :: Tint -> Text -> [Piece]
labelPieces tint word =
  [Piece (Just tint) word, Piece Nothing (Text.takeWhileEnd (== ' ') (Text.justifyLeft 10 ' ' word))]

-- | Lines of a label and a value, the values in one column.
labelled :: [(Text, Text)] -> [Text]
labelled = fmap (\(label, value) -> Text.justifyLeft 10 ' ' label <> value)

-- | A frame as decoded, or the refusal (CLI-01).
decodedRecord :: Maybe Names -> Either Refusal Decoded -> Record
decodedRecord _ (Left refusal) = refusalRecord refusal
decodedRecord names (Right decoded) =
  textRecord
    (labelled (frameLines frame' <> envelopeLines <> keyLine <> eventLines))
    ( object
        ( frameFields frame'
            <> [ "checksum"
                   .= object
                     ["received" .= hex4 (checksumReceived envelope'), "computed" .= hex4 (checksumComputed envelope')]
               , "length"
                   .= object ["received" .= lengthReceived envelope', "counted" .= ByteString.length (counted envelope')]
               , "keyBits" .= fmap ((* 8) . keyLength) (key decoded)
               , "pad" .= padValue decoded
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
    keyLine =
      [("key", Text.pack (show key')) | Just key' <- [key decoded]]
        <> [ ("pad", windows pad <> " (hexadecimal " <> windows (encodeHex pad) <> ")")
           | Just pad <- [padOf decoded]
           ]
    eventLines = [("event", text) | text <- eventText names frame']

frameLines :: Frame -> [(Text, Text)]
frameLines frame' =
  [ ("token", windows (tokenName (token frame')))
  , ("sequence", sequenceText (address frame'))
  , ("receiver", maybe "-" (("R" <>) . windows . hexText) (receiverNumber (address frame')))
  , ("prefix", "L" <> windows (hexText (prefix (address frame'))))
  , ("account", windows (accountText (kind (token frame')) (account (address frame'))))
  , ("data", windows (dataBlock frame'))
  ]
    <> [ ("extended", "[" <> Text.singleton letter' <> "] " <> windows content')
       | ExtendedBlock letter' content' <- extendedBlocks frame'
       ]
    <> [("timestamp", windows (formatTimestamp stamp)) | Just stamp <- [timestamp frame']]

-- | The pad of an encrypted frame as text and as hexadecimal digits.
padValue :: Decoded -> Maybe Value
padValue decoded = (\pad -> object ["text" .= windows pad, "hex" .= windows (encodeHex pad)]) <$> padOf decoded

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
  textRecord
    (labelled [("refused", describeRefusal refusal)])
    (object ["refused" .= refusalValue refusal])

refusalValue :: Refusal -> Value
refusalValue refusal =
  object
    ["field" .= fieldName (field refusal), "position" .= position refusal, "reason" .= reason refusal]

-- | The listener is ready (CLI-03).
listeningRecord :: Int -> Record
listeningRecord port =
  textRecord
    ["listening on port " <> showNumber port <> " over TCP and UDP"]
    (object ["listening" .= port])

-- | One frame a listener received and its answer (CLI-03).
heardRecord :: Protocol -> Text -> Maybe Names -> Reception -> Record
heardRecord protocol' peer names reception =
  textRecord
    [protocolName protocol' <> " " <> peer <> " received " <> receivedText <> "; " <> answerText]
    ( object
        [ "protocol" .= protocolName protocol'
        , "peer" .= peer
        , "received"
            .= either
              refusalValue
              ( \decoded ->
                  object
                    ( frameFields (frame decoded)
                        <> ["pad" .= padValue decoded, "event" .= eventValue names (frame decoded)]
                    )
              )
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
  textRecord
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
  textRecord
    [maybe "answer none within the timeout" (("answer " <>) . describeBytes keys') got]
    (object ["answer" .= fmap (describeBytes keys') got])

-- | How a message ended (CLI-02).
resultRecord :: Bool -> Text -> Record
resultRecord succeeded detail =
  Record
    [
      [ Piece Nothing "result "
      , if succeeded then Piece (Just Green) "acknowledged" else Piece (Just Red) "failed"
      , Piece Nothing (": " <> detail)
      ]
    ]
    (object ["result" .= (if succeeded then "acknowledged" else "failed" :: Text), "detail" .= detail])

-- | The receiver and the account, before the first frame (CLI-04).
checkHeader :: Text -> Context -> Record
checkHeader receiver context =
  textRecord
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
-- difference of the receiver's clock when the case learnt it (CHK-11),
-- the verdict and the sections of the standard (CLI-04).
caseRecord :: Context -> Case -> [Exchange] -> Maybe NominalDiffTime -> Verdict -> Record
caseRecord context case' exchanges clock verdict' =
  Record
    ( plain (identifier case' <> " " <> title case' <> sectionText)
        : fmap plain (concatMap exchangeLines exchanges <> maybeToList (fmap clockLine clock))
          <> [
               [ Piece Nothing "  "
               , Piece (Just (verdictTint verdict')) (verdictName verdict')
               , Piece Nothing (maybe "" (": " <>) (verdictDetail verdict'))
               ]
             ]
    )
    ( object
        ( [ "case" .= identifier case'
          , "title" .= title case'
          , "sections" .= sections case'
          , "judged" .= judged case'
          , "exchanges" .= fmap exchangeValue exchanges
          , "verdict" .= verdictName verdict'
          , "detail" .= verdictDetail verdict'
          ]
            <> maybeToList (fmap (("clockDifferenceMs" .=) . milliseconds) clock)
        )
    )
  where
    -- Positive when the receiver's clock runs ahead of this computer's.
    milliseconds difference' = round (difference' * 1000) :: Int
    clockLine difference' =
      "  "
        <> Text.justifyLeft 14 ' ' "clock"
        <> "receiver "
        <> (if difference' < 0 then "behind" else "ahead")
        <> " by "
        <> showNumber (abs (milliseconds difference'))
        <> " ms"
    sectionText = if null (sections case') then "" else " (" <> Text.intercalate ", " (sections case') <> ")"
    -- In a case the standard does not settle, the answer looked for is
    -- what the receiver of dc09 gives, not a rule (decision 0007).
    expectedLabel = if judged case' then "expected" else "dc09 answers"
    exchangeLines exchange =
      fmap
        (\(label, value) -> "  " <> Text.justifyLeft 14 ' ' label <> value)
        [ ("sent", describeBytes (keys context) (sent exchange))
        , (expectedLabel, maybe "no answer" describeFrame (expected exchange))
        , ("received", maybe "no answer" (describeBytes (keys context)) (received exchange))
        ]
    exchangeValue exchange =
      object
        [ "sent" .= describeBytes (keys context) (sent exchange)
        , "expected" .= fmap describeFrame (expected exchange)
        , "received" .= fmap (describeBytes (keys context)) (received exchange)
        , "difference" .= either Just (const Nothing) (difference exchange)
        ]

verdictName :: Verdict -> Text
verdictName = \case
  Passed -> "passed"
  Failed _ -> "failed"
  Reported _ -> "reported"
  NotRunBecause _ -> "not run"

verdictTint :: Verdict -> Tint
verdictTint = \case
  Passed -> Green
  Failed _ -> Red
  Reported _ -> Yellow
  NotRunBecause _ -> Dim

verdictDetail :: Verdict -> Maybe Text
verdictDetail = \case
  Passed -> Nothing
  Failed why -> Just why
  Reported what -> Just what
  NotRunBecause why -> Just why

-- | After the last case: the counts of the verdicts, each failed case with
-- its reason, and the cases reported and not run with what they mean
-- (CLI-04); the JSON object holds the same lists (CLI-06).
checkSummary :: [(Case, Verdict)] -> Record
checkSummary results =
  Record
    ( intersperse
        (Piece Nothing ", ")
        [ Piece (if count > 0 then Just tint else Nothing) (name <> " " <> showNumber count)
        | (name, tint, count) <- counts
        ]
        : [ labelPieces Red "failed" <> plain (identifier case' <> " " <> title case' <> ": " <> why)
          | (case', Failed why) <- results
          ]
          <> listed
            Yellow
            "reported"
            [case' | (case', Reported _) <- results]
            "not judged, as the standard sets no answer; \"dc09 answers\" is what dc09 listen answers"
          <> listed
            Dim
            "not run"
            [case' | (case', NotRunBecause _) <- results]
            "each case says why; keys are named with --key, the protocol with --protocol"
    )
    ( object
        ( [Key.fromText (Text.replace " " "_" name) .= count | (name, _, count) <- counts]
            <> [ "failedCases"
                   .= [object ["case" .= identifier case', "reason" .= why] | (case', Failed why) <- results]
               , "reportedCases" .= [identifier case' | (case', Reported _) <- results]
               , "notRunCases" .= [identifier case' | (case', NotRunBecause _) <- results]
               ]
        )
    )
  where
    tally = Map.fromListWith (+) [(verdictName verdict', 1 :: Int) | (_, verdict') <- results]
    counts =
      [ (name, tint, Map.findWithDefault 0 name tally)
      | (name, tint) <- [("passed", Green), ("failed", Red), ("reported", Yellow), ("not run", Dim)]
      ]
    listed tint word cases' meaning =
      [ labelPieces tint word <> plain (Text.intercalate ", " (fmap identifier cases') <> ": " <> meaning)
      | not (null cases')
      ]

-- | The one line of @probe@ (CLI-05).
probeRecord :: Bool -> Text -> Int -> Record
probeRecord ok detail milliseconds =
  Record
    [
      [ if ok then Piece (Just Green) "OK" else Piece (Just Red) "FAIL"
      , Piece Nothing (" " <> detail <> " " <> showNumber milliseconds <> " ms")
      ]
    ]
    ( object
        [ "result" .= (if ok then "OK" else "FAIL" :: Text)
        , "answer" .= detail
        , "milliseconds" .= milliseconds
        ]
    )

-- | A fault that ends a command: no connection, a key not found, a file
-- that cannot be read.
problemRecord :: Text -> Record
problemRecord why = textRecord [why] (object ["problem" .= why])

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
