{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TupleSections #-}

-- | The receiver: one pure function from the settings, the clock, random
-- bytes and a frame to the answer (SPECIFICATION.md, section 6). @listen@
-- sends the answer and @check@ expects it, so the rules are written once
-- (decision 0007).
module DC09.Receiver (Settings (..), defaultSettings, Reception (..), receive, keysFor) where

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
import DC09.Refusal (Refusal (..))
import DC09.Refusal qualified as Field
import DC09.Timestamp (Window, defaultWindow, onTime, toTimestamp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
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
