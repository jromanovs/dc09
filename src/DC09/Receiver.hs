{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TupleSections #-}

-- | The receiver: one pure function from the settings, the clock, random
-- bytes and a frame to the answer (SPECIFICATION.md, section 6). @listen@
-- sends the answer and @check@ expects it, so the rules are written once
-- (decision 0007).
module DC09.Receiver
  ( Settings (..)
  , defaultSettings
  , Reception (..)
  , receive
  , keysFor
  , Forced (..)
  , Mode (..)
  , forcedName
  , allForced
  , forcing
  , force
  ) where

import DC09.Cipher (Key)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Token (..)
  , encode
  , nakAddress
  , readEnvelope
  , readFrame
  , readHeader
  , render
  , wrap
  )
import DC09.Hex (showHex)
import DC09.Refusal (Refusal (..))
import DC09.Refusal qualified as Field
import DC09.Timestamp (Window, defaultWindow, onTime, toTimestamp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import Prelude hiding (sequence)

data Settings = Settings
  { portKeys :: [Key]
  -- ^ Keys for every account that has none of its own.
  , accountKeys :: Map HexNumber [Key]
  -- ^ Keys of one account, which replace those of the port (5.4.5.1).
  , window :: Window
  , plainAccounts :: Set HexNumber
  -- ^ Accounts with a key whose plain events are still acknowledged (RCV-09).
  }

-- | No keys, the window of TIM-02.
defaultSettings :: Settings
defaultSettings = Settings [] Map.empty defaultWindow Set.empty

-- | The frame as read, for printing, and the answer with its bytes.
data Reception = Reception {outcome :: Either Refusal Decoded, answer :: Maybe (Frame, ByteString)}

-- | An answer sent on purpose in place of the rules' answer, to watch how a
-- transmitter repeats a frame and handles NAK and DUH (RCV-14).
data Forced = Silence | ForcedNak | ForcedDuh | WrongChecksum | WrongLength
  deriving (Eq, Show)

-- | The rules' answers, or a forced answer to every frame or to the first
-- ones (RCV-14).
data Mode = ByRules | Forcing Forced (Maybe Int)
  deriving (Eq, Show)

-- | The word of a forced answer in options, requests and JSON.
forcedName :: Forced -> Text
forcedName Silence = "silence"
forcedName ForcedNak = "nak"
forcedName ForcedDuh = "duh"
forcedName WrongChecksum = "wrong-checksum"
forcedName WrongLength = "wrong-length"

-- | Every forced answer, in the order of the options and of the page. A list
-- in place of a derived @Enum@, whose @succ@, @pred@ and @toEnum@ are partial.
allForced :: [Forced]
allForced = [Silence, ForcedNak, ForcedDuh, WrongChecksum, WrongLength]

-- | What the mode sends after this many forced answers.
forcing :: Mode -> Int -> Maybe Forced
forcing ByRules _ = Nothing
forcing (Forcing forced' limit) done
  | maybe True (done <) limit = Just forced'
  | otherwise = Nothing

-- | The reception with the forced answer in place of the rules' answer. A
-- frame the rules do not answer, such as an answer, a frame with a wrong
-- checksum or one that does not decrypt, still gets none (RCV-02, RCV-03,
-- RCV-05).
force :: Forced -> UTCTime -> Reception -> Reception
force forced' clock reception = reception {answer = answer reception >>= forced}
  where
    forced (reply, bytes) = case forced' of
      Silence -> Nothing
      ForcedNak -> written (Frame (Token Nak False) nakAddress "" [] (Just (toTimestamp clock)))
      ForcedDuh
        | kind (token reply) == Duh -> Just (reply, bytes)
        | otherwise -> written (Frame (Token Duh False) (framed reply) "" [] Nothing)
      WrongChecksum -> Just (reply, spoilt 1 4 (toInteger . checksumReceived) bytes)
      WrongLength -> Just (reply, spoilt 6 3 (toInteger . lengthReceived) bytes)
    framed reply = either (const (address reply)) (address . frame) (outcome reception)
    written frame' = either (const Nothing) (Just . (frame',)) (encode Nothing ByteString.empty frame')
    -- The hexadecimal field of the width at the place, one more than it was,
    -- so that the size of the answer stays the same.
    spoilt place width value bytes = case readEnvelope bytes of
      Right envelope' ->
        ByteString.take place bytes
          <> showHex width ((value envelope' + 1) `mod` (16 ^ width))
          <> ByteString.drop (place + width) bytes
      Left _ -> bytes

-- | The keys that may decrypt a frame of the account.
keysFor :: Settings -> HexNumber -> [Key]
keysFor settings account' = Map.findWithDefault (portKeys settings) account' (accountKeys settings)

-- | What the receiver makes of the bytes of one frame. The clock is the
-- receiver's; the random bytes give the pad of an encrypted answer.
receive :: Settings -> UTCTime -> ByteString -> ByteString -> Reception
receive settings clock random given = case readEnvelope bytes of
  Left refusal -> Reception (Left refusal) Nothing
  Right envelope' ->
    let outcome' = uncurry (Decoded envelope') <$> readFrame (keysFor settings) envelope'
     in Reception outcome' (answerTo settings clock envelope' outcome' >>= written)
  where
    -- A datagram ended by a carriage return and a line feed is read as the
    -- stream reader would read it (RCV-11).
    bytes = if "\r\n" `ByteString.isSuffixOf` given then ByteString.dropEnd 1 given else given
    written (frame', key') = either (const (unchecked frame')) (Just . (frame',)) (encode key' random frame')
    -- A DUH repeats the address of the frame, read without its ranges, so
    -- it is written as given when the encoder refuses that address.
    unchecked frame'
      | kind (token frame') == Duh =
          either (const Nothing) (Just . (frame',) . wrap) (render Nothing ByteString.empty frame')
      | otherwise = Nothing

answerTo :: Settings -> UTCTime -> Envelope -> Either Refusal Decoded -> Maybe (Frame, Maybe Key)
answerTo settings clock envelope' outcome'
  | checksumReceived envelope' /= checksumComputed envelope' = Nothing -- RCV-02
  | otherwise = case outcome' of
      Left refusal
        | field refusal `elem` [Field.Decryption, Field.Key] -> Nothing -- RCV-03
        | otherwise -> case readHeader envelope' of
            Just (token', address') | not (isAnswer token') -> Just (unable address') -- RCV-08
            _ -> Nothing -- RCV-05
      Right decoded
        | isAnswer (token (frame decoded)) -> Nothing -- RCV-05
        | otherwise -> Just (judge (frame decoded) (key decoded))
  where
    -- An answer is never answered: a forged datagram with the source
    -- address of another receiver would start answers without end.
    isAnswer (Token kind' _) = kind' `elem` [Ack, Nak, Duh, Rsp]
    judge frame' key' = case token frame' of
      Token kind' marked
        | kind' `notElem` [SiaDcs, AdmCid, Null, Xnm] -> unable (address frame') -- RCV-05
        | marked, not (all (onTime (window settings) clock) (timestamp frame')) -> negative -- RCV-04
        | not marked && kind' `elem` [SiaDcs, AdmCid] && plainRefused (account (address frame')) ->
            unable (address frame') -- RCV-09
        | otherwise -> (Frame (Token Ack marked) (address frame') "" [] (stampIf marked), key') -- RCV-01, RCV-06
    plainRefused account' = not (null (keysFor settings account')) && Set.notMember account' (plainAccounts settings)
    unable address' = (Frame (Token Duh False) address' "" [] Nothing, Nothing)
    negative = (Frame (Token Nak False) nakAddress "" [] (stampIf True), Nothing)
    stampIf marked = if marked then Just (toTimestamp clock) else Nothing
