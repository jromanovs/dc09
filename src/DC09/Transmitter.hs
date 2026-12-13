{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}

-- | The transmitter: one pure function from the settings, the state of the
-- message in flight and an input to the new state and the actions
-- (SPECIFICATION.md, section 7). The command line keeps the timer and the
-- socket, and feeds answers and timeouts in.
module DC09.Transmitter
  ( Settings (..)
  , defaultSettings
  , timeoutSetting
  , Message (..)
  , State
  , initialState
  , startingAt
  , Input (..)
  , Action (..)
  , Failure (..)
  , step
  ) where

import DC09.Cipher (Key)
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Sequence
  , Token (..)
  , decode
  , encode
  , makeSequence
  , nextSequence
  , supervisionSequence
  )
import DC09.Refusal (Refusal)
import DC09.Timestamp (timestampTime, toTimestamp)
import Data.ByteString (ByteString)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (maybeToList)
import Data.Time (NominalDiffTime, UTCTime)
import Prelude hiding (sequence)

-- | How long to wait for an answer, and how many attempts a message has
-- (TX-02).
data Settings = Settings {timeout :: NominalDiffTime, attempts :: Int}
  deriving (Eq, Show)

-- | 20 seconds and 3 attempts (5.6.1.1).
defaultSettings :: Settings
defaultSettings = Settings {timeout = 20, attempts = 3}

-- | A timeout a user gives: 5 to 60 seconds.
timeoutSetting :: Int -> Maybe NominalDiffTime
timeoutSetting seconds
  | seconds >= 5 && seconds <= 60 = Just (fromIntegral seconds)
  | otherwise = Nothing

-- | What to send. The transmitter sets the sequence of the template, and
-- the timestamp when the token is encrypted.
data Message = Message {template :: Frame, sealing :: Maybe Key}

data State = State {lastSequences :: Map HexNumber Sequence, flight :: Maybe Flight}

-- | The message in flight; whether a @NAK@ answered an earlier attempt
-- decides how it fails after the last one (CLI-07).
data Flight = Flight {message :: Message, sent :: Frame, written :: ByteString, attempt :: Int, refused :: Bool}

initialState :: State
initialState = State Map.empty Nothing

-- | A state in which the next event of the account gets the sequence given,
-- 1 to 9999: a run of the command line goes on where an earlier one ended
-- (TX-01, CLI-02).
startingAt :: HexNumber -> Int -> State
startingAt account' number =
  State
    (Map.fromList [(account', previous) | number > 1, Just previous <- [makeSequence (number - 1)]])
    Nothing

data Input = NewMessage Message | Answer ByteString | Timeout

data Action
  = -- | Send these bytes and start the timer.
    Transmit ByteString
  | -- | The message was acknowledged by this answer.
    Succeeded Decoded
  | Failed Failure

data Failure
  = -- | No answer after the last attempt.
    NoAnswer
  | -- | A @DUH@ to this frame (TX-04).
    Unable Frame
  | -- | A @NAK@ to the last attempt, or to an earlier one when no attempt
    -- was acknowledged.
    Negative
  | -- | The message cannot be written as a frame.
    Unwritable Refusal
  | -- | A message is already in flight.
    Busy
  deriving (Show)

-- | The next state and the actions for one input. The clock reading and
-- the random bytes are used when a frame is built.
step :: Settings -> UTCTime -> ByteString -> State -> Input -> (State, [Action])
step settings clock random state = \case
  NewMessage message'
    | Just _ <- flight state -> (state, [Failed Busy])
    | otherwise -> send state message' (numberFor message') clock 1 False
  Timeout -> case flight state of
    Just current
      -- An encrypted frame is built again with the time of this attempt
      -- and a new pad: its first timestamp may be outside the receiver's
      -- window by now (TX-02). A plain frame is written as before.
      | attempt current < attempts settings
      , encrypted (token (sent current)) ->
          send
            state {flight = Nothing}
            (message current)
            (sequence (address (sent current)))
            clock
            (attempt current + 1)
            (refused current)
      | attempt current < attempts settings ->
          (state {flight = Just current {attempt = attempt current + 1}}, [Transmit (written current)])
      | otherwise -> (state {flight = Nothing}, [Failed (if refused current then Negative else NoAnswer)])
    Nothing -> (state, [])
  Answer bytes -> case flight state of
    Just current ->
      case decode (const (maybeToList (sealing (message current)))) bytes of
        -- An answer with a wrong checksum is ignored (TX-05).
        Right decoded
          | checksumReceived (envelope decoded) == checksumComputed (envelope decoded) ->
              respond current decoded
        _ -> (state, [])
    Nothing -> (state, [])
  where
    numberFor message'
      | supervision (template message') = supervisionSequence
      | otherwise =
          nextSequence (Map.lookup (account (address (template message'))) (lastSequences state))
    respond current decoded =
      let answer = frame decoded
          done = state {flight = Nothing}
          sameAddress = address answer == address (sent current)
          -- An encrypted frame counts only an encrypted acknowledgement; a
          -- DUH is never encrypted (TX-05, RCV-05).
          matches = sameAddress && encrypted (token answer) == encrypted (token (sent current))
       in case kind (token answer) of
            Nak
              | attempt current < attempts settings ->
                  send
                    done
                    (message current)
                    (sequence (address (sent current)))
                    (maybe clock timestampTime (timestamp answer))
                    (attempt current + 1)
                    True
              | otherwise -> (done, [Failed Negative])
            Ack | matches -> (done, [Succeeded decoded])
            Rsp | matches && supervision (sent current) -> (done, [Succeeded decoded])
            Duh | sameAddress -> (done, [Failed (Unable (sent current))])
            _ -> (state, [])
    send base message' number time attempt' refused' =
      let frame' = stamped time ((template message') {address = (address (template message')) {sequence = number}})
       in case encode (sealing message') random frame' of
            Left refusal -> (base {flight = Nothing}, [Failed (Unwritable refusal)])
            Right bytes ->
              ( base
                  { flight = Just (Flight message' frame' bytes attempt' refused')
                  , lastSequences = remember frame' (lastSequences base)
                  }
              , [Transmit bytes]
              )
    stamped time frame'
      | encrypted (token frame') = frame' {timestamp = Just (toTimestamp time)}
      | otherwise = frame'
    remember frame' known
      | supervision frame' = known
      | otherwise = Map.insert (account (address frame')) (sequence (address frame')) known

-- | @NULL@ and @XNM@ carry the sequence 0000 (TX-01).
supervision :: Frame -> Bool
supervision frame' = kind (token frame') `elem` [Null, Xnm]
