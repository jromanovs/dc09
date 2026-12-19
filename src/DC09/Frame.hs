{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | The frame: its fields, the decoder and the encoder (SPECIFICATION.md,
-- section 2).
module DC09.Frame
  ( Frame (..)
  , Token (..)
  , Kind (..)
  , Address (..)
  , ExtendedBlock (..)
  , Sequence
  , makeSequence
  , sequenceNumber
  , nextSequence
  , supervisionSequence
  , HexNumber
  , makeHexNumber
  , hexText
  , accountText
  , Envelope (..)
  , Decoded (..)
  , padOf
  , decode
  , openedByKey
  , encode
  , render
  , readEnvelope
  , readFrame
  , readHeader
  , nakAddress
  , tokenName
  , wrap
  , seal
  ) where

import Control.Monad (unless, when)
import DC09.Checksum (checksum)
import DC09.Cipher (Key, decrypt, encrypt)
import DC09.Hex (decodeHex, encodeHex, hexValue, isHexDigit, showDecimal, showHex)
import DC09.Refusal (Parser, Refusal (..), parseWith, refuse, within)
import DC09.Refusal qualified as Field
import DC09.Timestamp (Timestamp, formatTimestamp, timestampParser)
import DC09.Windows1252 (unassigned)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (chr, ord, toUpper)
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word16, Word8)
import Text.Megaparsec
  ( count
  , eof
  , getOffset
  , many
  , optional
  , satisfy
  , takeRest
  , takeWhile1P
  , takeWhileP
  )
import Text.Megaparsec.Byte (char, digitChar)
import Prelude hiding (sequence)

-- | The kind of message a token names (FRM-07).
data Kind = SiaDcs | AdmCid | Null | Xnm | Ack | Nak | Duh | Rsp | Unknown ByteString
  deriving (Eq, Show)

-- | The token: the kind and the encryption mark @*@.
data Token = Token {kind :: Kind, encrypted :: Bool}
  deriving (Eq, Show)

-- | The four-digit number of a message, 0 to 9999.
newtype Sequence = Sequence Int
  deriving (Eq, Ord, Show)

makeSequence :: Int -> Maybe Sequence
makeSequence number
  | number >= 0 && number <= 9999 = Just (Sequence number)
  | otherwise = Nothing

sequenceNumber :: Sequence -> Int
sequenceNumber (Sequence number) = number

-- | The sequence of the next event: 0001 first, 0001 again after 9999
-- (TX-01).
nextSequence :: Maybe Sequence -> Sequence
nextSequence = maybe (Sequence 1) (\(Sequence number) -> Sequence (if number >= 9999 then 1 else number + 1))

-- | 0000, the sequence of supervision messages and negative
-- acknowledgements (FRM-04).
supervisionSequence :: Sequence
supervisionSequence = Sequence 0

-- | The hexadecimal digits of a receiver number, a prefix or an account,
-- kept in upper case (FRM-08) and with their leading zeros.
newtype HexNumber = HexNumber ByteString
  deriving (Eq, Ord, Show)

makeHexNumber :: ByteString -> Maybe HexNumber
makeHexNumber digits
  | not (ByteString.null digits) && ByteString.all isHexDigit digits =
      Just (HexNumber (Char8.map toUpper digits))
  | otherwise = Nothing

hexText :: HexNumber -> ByteString
hexText (HexNumber digits) = digits

-- | The account field as a frame writes it: @#@ and the digits, but @A0@ in
-- a negative acknowledgement (FRM-04; section 5.5.3.2 writes @A0@ where an
-- acknowledgement has @#@ and the account).
accountText :: Kind -> HexNumber -> ByteString
accountText Nak digits = "A" <> hexText digits
accountText _ digits = "#" <> hexText digits

-- | The fields an answer repeats (RCV-01).
data Address = Address
  {sequence :: Sequence, receiverNumber :: Maybe HexNumber, prefix :: HexNumber, account :: HexNumber}
  deriving (Eq, Show)

-- | The address of a negative acknowledgement: sequence 0000, @R0@, @L0@
-- and the account 0, which 'accountText' writes as @A0@ (FRM-04, RCV-04).
nakAddress :: Address
nakAddress = Address supervisionSequence (Just (HexNumber "0")) (HexNumber "0") (HexNumber "0")

-- | @[@, a letter, the data, @]@ (FRM-06).
data ExtendedBlock = ExtendedBlock {letter :: Char, content :: ByteString}
  deriving (Eq, Show)

-- | A frame as a value. For an unknown token the data block is everything
-- after the first bracket, as it came, so that a receiver can answer it.
data Frame = Frame
  { token :: Token
  , address :: Address
  , dataBlock :: ByteString
  , extendedBlocks :: [ExtendedBlock]
  , timestamp :: Maybe Timestamp
  }
  deriving (Eq, Show)

-- | The parts every frame has around its counted characters, read before
-- the counted characters are understood.
data Envelope = Envelope
  { checksumReceived :: Word16
  , checksumComputed :: Word16
  , lengthReceived :: Int
  , counted :: ByteString
  }
  deriving (Eq, Show)

-- | A frame read, with its envelope and the key that decrypted it.
data Decoded = Decoded {envelope :: Envelope, frame :: Frame, key :: Maybe Key}
  deriving (Eq, Show)

-- | Reads a frame. The keys are those that may decrypt a frame of the
-- account, tried in order.
decode :: (HexNumber -> [Key]) -> ByteString -> Either Refusal Decoded
decode keysFor bytes = do
  envelope' <- readEnvelope bytes
  (frame', key') <- readFrame keysFor envelope'
  pure (Decoded envelope' frame' key')

-- | The pad of an encrypted frame as it was decrypted: the characters
-- before the first @|@ or @]@ (ENC-02; section C.1.1 lists them among what a
-- receiver simulator shows). A plain frame has none.
padOf :: Decoded -> Maybe ByteString
padOf decoded = do
  key' <- key decoded
  text <-
    decodeHex (ByteString.drop 1 (ByteString.dropWhile (/= ascii '[') (counted (envelope decoded))))
      >>= decrypt key'
  pure (ByteString.takeWhile (`notElem` [ascii '|', ascii '[', ascii ']']) text)

-- | Line feed, checksum, length field, counted characters up to the
-- carriage return. The checksum is computed here and not compared: a wrong
-- checksum is no refusal (FRM-10).
readEnvelope :: ByteString -> Either Refusal Envelope
readEnvelope = parseWith Field.LineFeed 0 $ do
  _ <- within Field.LineFeed "a line feed expected" (char 10)
  received <- within Field.Checksum "four hexadecimal digits expected" (hexDigits 4)
  stated <-
    within Field.Length "0 and three hexadecimal digits expected" (char (ascii '0') *> hexDigits 3)
  counted' <- takeWhileP Nothing (/= 13)
  _ <- within Field.CarriageReturn "a carriage return expected" (char 13)
  within Field.CarriageReturn "nothing after the carriage return expected" eof
  pure (Envelope (fromInteger received) (checksum counted') (fromInteger stated) counted')
  where
    hexDigits width =
      foldl' (\total digit -> total * 16 + toInteger (fromMaybe 0 (hexValue digit))) 0
        <$> count width (satisfy isHexDigit)

-- | The counted characters as a frame, and the key that decrypted them.
readFrame :: (HexNumber -> [Key]) -> Envelope -> Either Refusal (Frame, Maybe Key)
readFrame keysFor envelope'
  | lengthReceived envelope' /= ByteString.length (counted envelope') =
      Left (Refusal Field.Length 5 "the length field disagrees with the content")
  | otherwise = parseWith Field.CarriageReturn countedStart (frameParser keysFor) (counted envelope')

-- | The token, and the sequence, receiver number, prefix and account read
-- without their ranges, for an answer to a frame refused for another reason
-- (RCV-08).
readHeader :: Envelope -> Maybe (Token, Address)
readHeader envelope' =
  either
    (const Nothing)
    Just
    (parseWith Field.Token countedStart (headerParser Lenient) (counted envelope'))

-- | The first counted character, the opening quote of the token.
countedStart :: Int
countedStart = 9

data Rules = Strict | Lenient

frameParser :: (HexNumber -> [Key]) -> Parser (Frame, Maybe Key)
frameParser keysFor = do
  (token', address') <- headerParser Strict
  _ <- within Field.DataBlock "[ expected" (char (ascii '['))
  case token' of
    Token (Unknown _) _ -> (\rest -> (Frame token' address' rest [] Nothing, Nothing)) <$> takeRest
    Token _ False -> (\(data', blocks, stamp) -> (Frame token' address' data' blocks stamp, Nothing)) <$> plainBody
    Token _ True ->
      (\((data', blocks, stamp), key') -> (Frame token' address' data' blocks (Just stamp), Just key'))
        <$> encryptedBody (account address') (keysFor (account address'))

headerParser :: Rules -> Parser (Token, Address)
headerParser rules = do
  token' <- within Field.Token "a token in quotes expected" tokenParser
  sequence' <- sequenceParser rules (kind token')
  receiver <-
    optional
      ( hexField
          rules
          Field.ReceiverNumber
          'R'
          "R and one to six hexadecimal digits expected"
          (validReceiver (kind token'))
      )
  prefix' <-
    hexDigitsField
      (prefixDigit (kind token'))
      rules
      Field.Prefix
      'L'
      "L and one to six hexadecimal digits expected"
      ((<= 6) . ByteString.length)
  account' <-
    if kind token' == Nak
      then hexField rules Field.Account 'A' "A0 expected, as section 5.5.3.2 writes it" (== "0")
      else
        hexField rules Field.Account '#' "# and three to sixteen hexadecimal digits expected" validAccount
  pure (token', Address sequence' receiver prefix' account')
  where
    validReceiver kind' digits = ByteString.length digits <= 6 && (digits /= "0" || kind' == Nak)
    validAccount digits = ByteString.length digits >= 3 && ByteString.length digits <= 16
    -- The A of the account field ends the prefix of a negative acknowledgement.
    prefixDigit Nak byte = isHexDigit byte && byte /= ascii 'A' && byte /= ascii 'a'
    prefixDigit _ byte = isHexDigit byte

tokenParser :: Parser Token
tokenParser = do
  _ <- char quote
  name <- takeWhile1P Nothing (\byte -> byte /= quote && byte >= 0x20 && byte < 0x7F)
  _ <- char quote
  pure (classify name)
  where
    quote = ascii '"'
    classify name = case ByteString.stripPrefix "*" name of
      Just plain | Just kind' <- known plain, kind' `notElem` [Nak, Duh] -> Token kind' True
      _ -> Token (fromMaybe (Unknown name) (known name)) False
    known name = lookup name [(kindName kind', kind') | kind' <- [SiaDcs, AdmCid, Null, Xnm, Ack, Nak, Duh, Rsp]]

sequenceParser :: Rules -> Kind -> Parser Sequence
sequenceParser rules kind' = do
  start <- getOffset
  digits <- within Field.Sequence "four decimal digits expected" (count 4 digitChar)
  let number = foldl' (\total digit -> total * 10 + fromIntegral (digit - ascii '0')) 0 digits
  when (strict rules && number /= 0 && kind' `elem` [Null, Xnm, Nak]) $
    refuse Field.Sequence start "0000 expected in a supervision message and a negative acknowledgement"
  pure (Sequence number)

-- | A letter and hexadecimal digits; the range is checked under strict
-- rules only.
hexField :: Rules -> Field.Field -> Char -> Text -> (ByteString -> Bool) -> Parser HexNumber
hexField = hexDigitsField isHexDigit

-- | 'hexField' with the digits a field may hold.
hexDigitsField ::
  (Word8 -> Bool) -> Rules -> Field.Field -> Char -> Text -> (ByteString -> Bool) -> Parser HexNumber
hexDigitsField digit rules part mark expected valid = do
  start <- getOffset
  digits <- within part expected (char (ascii mark) *> takeWhile1P Nothing digit)
  unless (not (strict rules) || valid digits) $ refuse part start expected
  pure (HexNumber (Char8.map toUpper digits))

strict :: Rules -> Bool
strict Strict = True
strict Lenient = False

-- | Data block, extended data blocks, optional timestamp.
plainBody :: Parser (ByteString, [ExtendedBlock], Maybe Timestamp)
plainBody = do
  start <- getOffset
  data' <- dataParser
  when (ByteString.take 1 data' == "|") $
    refuse Field.DataBlock start "a plain data block does not start with |"
  blocks <- many extendedBlockParser
  stamp <- optional timestampParser
  within Field.CarriageReturn "the end of the frame expected" eof
  pure (data', blocks, stamp)

-- | The data up to the closing bracket.
dataParser :: Parser ByteString
dataParser = do
  start <- getOffset
  data' <- takeWhileP Nothing (/= ascii ']')
  allowedIn Field.DataBlock (/= ascii '[') start data'
  _ <- within Field.DataBlock "] expected" (char (ascii ']'))
  pure data'

extendedBlockParser :: Parser ExtendedBlock
extendedBlockParser = do
  _ <- char (ascii '[')
  within Field.ExtendedBlock "an upper-case letter from A to Z, the data and ] expected" $ do
    letter' <- satisfy (\byte -> byte >= ascii 'A' && byte <= ascii 'Z')
    start <- getOffset
    content' <- takeWhileP Nothing (/= ascii ']')
    allowedIn Field.ExtendedBlock (`notElem` [ascii '[', ascii '|']) start content'
    _ <- char (ascii ']')
    pure (ExtendedBlock (chr (fromIntegral letter')) content')

-- | Refuses the first character that is a control character, a byte
-- Windows-1252 leaves unassigned, or one the field forbids (FRM-06).
allowedIn :: Field.Field -> (Word8 -> Bool) -> Int -> ByteString -> Parser ()
allowedIn part permitted start text =
  case ByteString.findIndex (\byte -> byte < 0x20 || unassigned byte || not (permitted byte)) text of
    Just place -> refuse part (start + place) "a character that is not allowed here"
    Nothing -> pure ()

-- | The hexadecimal region after the first bracket, decrypted with the
-- first key that gives a readable text. Every fault inside counts as
-- decryption, and no decrypted byte is shown (ENC-03). When a key gives
-- a text whose data names the account of the header, that key opened the
-- frame, and the refusal names the fault found after decryption.
encryptedBody :: HexNumber -> [Key] -> Parser ((ByteString, [ExtendedBlock], Timestamp), Key)
encryptedBody account' keys = do
  start <- getOffset
  region <- takeRest
  sealed <- case decodeHex region of
    Just bytes | not (ByteString.null bytes) && ByteString.length bytes `mod` 16 == 0 -> pure bytes
    _ -> refuse Field.Decryption start "hexadecimal text of whole blocks of 16 bytes expected"
  when (null keys) $ refuse Field.Key start "no key for the account"
  let tries = [(key', open sealed key') | key' <- keys]
  case [(body, key') | (key', Right body) <- tries] of
    (opened : _) -> pure opened
    [] ->
      refuse
        Field.Decryption
        start
        (fromMaybe "no key gives a readable text" (listToMaybe [why | (_, Left (Just why)) <- tries]))
  where
    open sealed key' = case decrypt key' sealed of
      Nothing -> Left Nothing
      Just text -> case parseWith Field.Decryption 0 decryptedParser text of
        Right body -> Right body
        Left inner
          | namesAccount text ->
              Left (Just (keyOpened <> Field.fieldName (field inner) <> ": " <> reason inner))
          | otherwise -> Left Nothing
    namesAccount text =
      ("#" <> Char8.map toUpper (hexText account') <> "|")
        `ByteString.isPrefixOf` Char8.map toUpper (ByteString.drop 1 (Char8.dropWhile (/= '|') text))

-- | The start of the reason of a refusal after a key of the account opened
-- the frame (ENC-03).
keyOpened :: Text
keyOpened = "the key of the account opens the frame; "

-- | Whether a key of the account opened the refused frame, so that the
-- fault is in its content and not in the key (ENC-03).
openedByKey :: Refusal -> Bool
openedByKey refusal = field refusal == Field.Decryption && keyOpened `Text.isPrefixOf` reason refusal

-- | Pad, @|@, data, @]@, extended data blocks, timestamp. The encrypted
-- supervision message and acknowledgement of the standard have no @|@
-- (ENC-02): then the pad ends at the bracket and the data is empty.
decryptedParser :: Parser (ByteString, [ExtendedBlock], Timestamp)
decryptedParser = do
  _ <- takeWhileP Nothing (`notElem` [ascii '|', ascii '[', ascii ']'])
  end <- satisfy (`elem` [ascii '|', ascii ']'])
  data' <- if end == ascii '|' then dataParser else pure ""
  blocks <- many extendedBlockParser
  stamp <- timestampParser
  eof
  pure (data', blocks, stamp)

-- | The bytes of a frame. The key and the random bytes for the pad are
-- used only for an encrypted token. The bytes are read back before they
-- are given, so the encoder accepts exactly what the decoder reads
-- (FRM-02).
encode :: Maybe Key -> ByteString -> Frame -> Either Refusal ByteString
encode key' random frame' = do
  counted' <- render key' random frame'
  when (ByteString.length counted' > 0xFFF) $
    Left (Refusal Field.Length 5 "more than 4095 counted characters")
  let bytes = wrap counted'
  decoded <- decode (const (maybeToList key')) bytes
  if frame decoded == frame'
    then Right bytes
    else
      Left
        (Refusal (firstDifference frame' (frame decoded)) countedStart "the value cannot be written as given")

-- | Line feed, checksum, length field, the counted characters, carriage
-- return. 'encode' writes every frame through it; @check@ also writes
-- frames that 'encode' refuses.
wrap :: ByteString -> ByteString
wrap counted' =
  "\n"
    <> showHex 4 (toInteger (checksum counted'))
    <> "0"
    <> showHex 3 (toInteger (ByteString.length counted'))
    <> counted'
    <> "\r"

-- | The counted characters of a frame as given, not read back: the
-- receiver writes with it a @DUH@ to an address out of range (RCV-08).
render :: Maybe Key -> ByteString -> Frame -> Either Refusal ByteString
render key' random frame' = (header <>) . ("[" <>) <$> body
  where
    Address sequence' receiver prefix' account' = address frame'
    header =
      "\""
        <> tokenName (token frame')
        <> "\""
        <> showDecimal 4 (toInteger (sequenceNumber sequence'))
        <> maybe "" (("R" <>) . hexText) receiver
        <> "L"
        <> hexText prefix'
        <> accountText (kind (token frame')) account'
    rest =
      dataBlock frame'
        <> "]"
        <> foldMap block (extendedBlocks frame')
        <> maybe "" formatTimestamp (timestamp frame')
    block (ExtendedBlock letter' content') = "[" <> Char8.singleton letter' <> content' <> "]"
    body = case (token frame', key') of
      (Token (Unknown _) _, _) -> Right (dataBlock frame')
      (Token _ False, _) -> Right rest
      (Token _ True, Nothing) -> Left (Refusal Field.Key countedStart "an encrypted frame needs a key")
      (Token _ True, Just keyGiven) -> seal' keyGiven
    seal' keyGiven =
      maybe
        (Left (Refusal Field.Decryption countedStart "16 random bytes are needed for the pad"))
        Right
        (seal keyGiven random rest)

-- | The encrypted region in hexadecimal: a pad from the random bytes, @|@
-- and the text, encrypted (ENC-02). 'Nothing' when there are fewer random
-- bytes than the pad needs.
seal :: Key -> ByteString -> ByteString -> Maybe ByteString
seal key' random text = do
  let size = 16 - (ByteString.length text + 1) `mod` 16
  if ByteString.length random < size
    then Nothing
    else
      encodeHex
        <$> encrypt key' (ByteString.map padCharacter (ByteString.take size random) <> "|" <> text)

-- | A pad character from a random byte: a letter or a digit, which is
-- none of @|@, @[@ and @]@ (ENC-02) and no control character for a
-- receiver to stumble on.
padCharacter :: Word8 -> Word8
padCharacter byte
  | value < 10 = ascii '0' + value
  | value < 36 = ascii 'A' + value - 10
  | otherwise = ascii 'a' + value - 36
  where
    value = byte `mod` 62

firstDifference :: Frame -> Frame -> Field.Field
firstDifference wanted got
  | token wanted /= token got = Field.Token
  | sequence (address wanted) /= sequence (address got) = Field.Sequence
  | receiverNumber (address wanted) /= receiverNumber (address got) = Field.ReceiverNumber
  | prefix (address wanted) /= prefix (address got) = Field.Prefix
  | account (address wanted) /= account (address got) = Field.Account
  | dataBlock wanted /= dataBlock got = Field.DataBlock
  | extendedBlocks wanted /= extendedBlocks got = Field.ExtendedBlock
  | otherwise = Field.Timestamp

-- | The token as it is written between the quotes.
tokenName :: Token -> ByteString
tokenName (Token kind' marked) = (if marked then "*" else "") <> kindName kind'

kindName :: Kind -> ByteString
kindName = \case
  SiaDcs -> "SIA-DCS"
  AdmCid -> "ADM-CID"
  Null -> "NULL"
  Xnm -> "XNM"
  Ack -> "ACK"
  Nak -> "NAK"
  Duh -> "DUH"
  Rsp -> "RSP"
  Unknown name -> name

ascii :: Char -> Word8
ascii = fromIntegral . ord
