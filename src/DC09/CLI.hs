{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | The command line: parses the arguments, reads the clock, the random
-- source, keys and files, and hands the work to the library (decision
-- 0003). Everything the program says goes through 'Environment', so that
-- a test runs every command in its own process.
module DC09.CLI
  ( main
  , programInfo
  , Environment (..)
  , systemEnvironment
  , colourFrom
  , run
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, takeMVar, tryPutMVar, withMVar)
import Control.Exception
  ( IOException
  , SomeAsyncException
  , SomeException
  , catch
  , finally
  , fromException
  , throwIO
  , try
  )
import Control.Monad (forever, void, when)
import Crypto.Random (getRandomBytes)
import DC09.Check
  ( Case (..)
  , Context (Context)
  , Moment (..)
  , Plan (..)
  , Shape (..)
  , Step (..)
  , Verdict (NotRunBecause)
  , acknowledges
  , cases
  , clockStep
  , describeBytes
  , describeFrame
  , exchangeAfter
  , receiverClock
  , supervisionFrame
  , verdict
  )
import DC09.Check qualified as Check
import DC09.Cipher (Key)
import DC09.Event (Names, readNames)
import DC09.ExitCodes (Outcome, exitCode)
import DC09.ExitCodes qualified as Exit
import DC09.Frame
  ( Address (..)
  , Decoded (..)
  , Envelope (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Token (..)
  , decode
  , hexText
  , makeHexNumber
  , nakAddress
  , supervisionSequence
  )
import DC09.Hex (decodeHex)
import DC09.Keychain (KeyFault (..), Keys (..), systemKeys)
import DC09.Network
  ( Limits (..)
  , Link
  , Received (..)
  , closeLink
  , defaultLimits
  , drain
  , openLink
  , receiveFrame
  , sendBytes
  , serve
  )
import DC09.Receiver
  ( Reception (..)
  , allForced
  , defaultSettings
  , force
  , forcedName
  , forcing
  , receive
  )
import DC09.Receiver qualified as Receiver
import DC09.Refusal (Refusal (..))
import DC09.Refusal qualified as Field
import DC09.Report
  ( Colour (..)
  , ColourChoice (..)
  , Format (..)
  , Record
  , allowsColour
  , chooseColour
  , colourNames
  , formatNames
  , render
  , withColour
  )
import DC09.Report qualified as Report
import DC09.Service (frameHandler)
import DC09.Session qualified as Session
import DC09.Transmitter
  ( Action (..)
  , Failure (..)
  , Input (..)
  , Message (..)
  , initialState
  , startingAt
  , step
  )
import DC09.Transmitter qualified as Transmitter
import DC09.Transport (Endpoint (Endpoint), Protocol (..), parseEndpoint)
import DC09.Web (Web (Web), application, runWeb)
import DC09.Windows1252 (fromString)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isSpace)
import Data.Either (fromRight)
import Data.Foldable (traverse_)
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as Text.IO
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Traversable (for)
import Data.Version (showVersion)
import GHC.Clock (getMonotonicTime)
import Options.Applicative
import Paths_dc09 (version)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO
  ( BufferMode (..)
  , Handle
  , hFlush
  , hIsTerminalDevice
  , hSetBuffering
  , hSetEncoding
  , stderr
  , stdout
  , utf8
  )
import Text.Read (readMaybe)

-- | What a command may do outside itself.
data Environment = Environment
  { say :: Text -> IO ()
  -- ^ A line of the report, on standard output.
  , complain :: Text -> IO ()
  -- ^ A line on standard error.
  , colourAllowed :: IO Bool
  -- ^ Standard output takes colour when @--color auto@ (CLI-06).
  , now :: IO UTCTime
  , randomBytes :: Int -> IO ByteString
  , keys :: Keys
  , readInput :: FilePath -> IO (Either Text ByteString)
  -- ^ A file, or standard input for @-@.
  }

-- | The machine itself; lines of concurrent connections do not mix.
systemEnvironment :: IO Environment
systemEnvironment = do
  lock <- newMVar ()
  traverse_ (`hSetEncoding` utf8) [stdout, stderr]
  hSetBuffering stdout LineBuffering
  pure
    Environment
      { say = \line -> withMVar lock (const (Text.IO.putStrLn line >> hFlush stdout))
      , complain = withMVar lock . const . Text.IO.hPutStrLn stderr
      , colourAllowed = colourFrom hIsTerminalDevice lookupEnv
      , now = getCurrentTime
      , randomBytes = getRandomBytes
      , keys = systemKeys
      , readInput = \path -> do
          read' <- try (if path == "-" then ByteString.getContents else ByteString.readFile path)
          pure (either (\failure -> Left (Text.pack (show (failure :: IOException)))) Right read')
      }

-- | Whether standard output takes colour with @--color auto@, from
-- whether it is a terminal and from the variable @NO_COLOR@ (CLI-06).
colourFrom :: (Handle -> IO Bool) -> (String -> IO (Maybe String)) -> IO Bool
colourFrom terminal variable = allowsColour <$> terminal stdout <*> variable "NO_COLOR"

main :: IO ()
main = do
  environment <- systemEnvironment
  arguments <- getArgs
  run environment arguments >>= exitWith

-- | Runs one command line and gives its exit code (CLI-07).
run :: Environment -> [String] -> IO ExitCode
run environment arguments = case execParserPure (prefs showHelpOnEmpty) programInfo arguments of
  Success (Run format' choice command') -> guarded $ do
    colour <- chooseColour choice <$> colourAllowed environment
    exitCode <$> perform environment (withColour colour format') command'
  Failure failure -> case renderFailure failure "dc09" of
    (text, ExitSuccess) -> say environment (Text.pack text) >> pure ExitSuccess
    (text, _) -> complain environment (Text.pack text) >> pure (exitCode Exit.Arguments)
  CompletionInvoked completion -> do
    script <- execCompletion completion "dc09"
    say environment (Text.pack script)
    pure ExitSuccess
  where
    guarded running =
      running `catch` \failure -> case fromException failure of
        Just async -> throwIO (async :: SomeAsyncException)
        Nothing -> do
          complain environment ("internal fault: " <> Text.pack (show (failure :: SomeException)))
          pure (exitCode Exit.Internal)

data Run = Run Format ColourChoice Command

data Command
  = Decode DecodeOptions
  | Send SendOptions
  | Listen ListenOptions
  | CheckReceiver CheckOptions
  | Probe ProbeOptions
  | Serve ServeOptions
  | KeySet Text

data DecodeOptions = DecodeOptions
  { frameText :: Maybe String
  , file :: Maybe FilePath
  , hexadecimal :: Bool
  , keyNames :: [Text]
  , eventNames :: Maybe FilePath
  }

-- | Where to send and for whom.
data Target = Target
  { endpoint :: Endpoint
  , protocol :: Protocol
  , targetAccount :: HexNumber
  , targetPrefix :: HexNumber
  , targetReceiver :: Maybe HexNumber
  }

data SendOptions = SendOptions
  { sendTarget :: Target
  , sendKind :: Kind
  , dataText :: Maybe ByteString
  , sendKey :: Maybe Text
  , transmitter :: Transmitter.Settings
  , firstSequence :: Int
  }

data ListenOptions = ListenOptions
  { port :: Int
  , portKeyNames :: [Text]
  , accountKeyNames :: [(HexNumber, Text)]
  , plainAccounts :: [HexNumber]
  , listenNames :: Maybe FilePath
  , listenLimits :: Limits
  , answering :: Receiver.Mode
  }

data CheckOptions = CheckOptions {checkTarget :: Target, checkKeys :: [Text], checkTimeout :: NominalDiffTime}

-- | The test service (SRV-01): its DC-09 port, where its page listens and
-- its limits.
data ServeOptions = ServeOptions
  { servePort :: Int
  , webPort :: Int
  , webHost :: String
  , behindProxy :: Bool
  , serveRules :: Session.Rules
  , serveLimits :: Limits
  , serveNames :: Maybe FilePath
  }

data ProbeOptions = ProbeOptions {probeTarget :: Target, probeKey :: Maybe Text, probeTimeout :: NominalDiffTime}

-- | Arguments, help text and version of the program (CLI-09).
programInfo :: ParserInfo Run
programInfo =
  info
    (commands <**> helper <**> simpleVersioner ("dc09 " <> showVersion version))
    (fullDesc <> progDesc "Decode, send, receive and check SIA DC-09 frames" <> footer exitCodes)
  where
    commands =
      hsubparser
        ( command
            "decode"
            ( info
                (Run <$> formatOption <*> colourOption <*> (Decode <$> decodeOptions))
                (progDesc "Show the fields of one frame")
            )
            <> command
              "send"
              ( info
                  (Run <$> formatOption <*> colourOption <*> (Send <$> sendOptions))
                  (progDesc "Send an event or a supervision message as a transmitter")
              )
            <> command
              "listen"
              ( info
                  (Run <$> formatOption <*> colourOption <*> (Listen <$> listenOptions))
                  (progDesc "Answer frames on TCP and UDP as a receiver")
              )
            <> command
              "serve"
              ( info
                  (Run <$> formatOption <*> colourOption <*> (Serve <$> serveOptions))
                  (progDesc "Run the test receiver with its web page, for testing premises equipment")
              )
            <> command
              "check"
              ( info
                  (Run <$> formatOption <*> colourOption <*> (CheckReceiver <$> checkOptions))
                  (progDesc "Run the cases of a receiver check")
              )
            <> command
              "probe"
              ( info
                  (Run <$> formatOption <*> colourOption <*> (Probe <$> probeOptions))
                  (progDesc "Send one supervision message and print one line")
              )
            <> command "key" (info keyCommands (progDesc "Store keys in the macOS keychain"))
        )
    keyCommands =
      hsubparser
        ( command
            "set"
            ( info
                ( Run (Plain NoColour) Never . KeySet
                    <$> argument nameReader (metavar "NAME" <> help "Name of the key; security prompts for the key itself")
                )
                (progDesc "Store a key under a name")
            )
        )
    exitCodes =
      "Exit codes: 0 success; 1 internal fault; 2 wrong arguments or a port that cannot be opened; "
        <> "3 a refused frame, a NAK, a DUH or a failed case; 4 no answer or no connection; 5 a key not found."

formatOption :: Parser Format
formatOption =
  option
    (wordReader formatNames)
    ( long "format"
        <> value (Plain NoColour)
        <> metavar "text|json"
        <> help "Print text, or one JSON object a line"
    )

colourOption :: Parser ColourChoice
colourOption =
  option
    (wordReader colourNames)
    ( long "color"
        <> value Auto
        <> metavar "auto|always|never"
        <> help "Colour of text: auto on a terminal unless NO_COLOR is set, always or never"
    )

decodeOptions :: Parser DecodeOptions
decodeOptions =
  DecodeOptions
    <$> optional (argument str (metavar "FRAME" <> help "The frame; without it and --file, standard input"))
    <*> optional (strOption (long "file" <> metavar "PATH" <> help "Read the frame from a file"))
    <*> switch (long "hex" <> help "The frame is written as hexadecimal digits")
    <*> many
      ( option
          nameReader
          (long "key" <> metavar "NAME" <> help "Name of a key to decrypt with; may be repeated")
      )
    <*> eventsOption

eventsOption :: Parser (Maybe FilePath)
eventsOption =
  optional
    (strOption (long "events" <> metavar "PATH" <> help "A file of event codes and names (PAY-03)"))

targetOptions :: Parser Target
targetOptions =
  Target
    <$> argument
      (eitherReader (either (Left . Text.unpack) Right . parseEndpoint))
      (metavar "HOST:PORT" <> help "The receiver")
    <*> option
      (wordReader [("tcp", Tcp), ("udp", Udp)])
      (long "protocol" <> value Tcp <> metavar "tcp|udp" <> help "TCP (default) or UDP")
    <*> option
      (hexReader 3 16)
      (long "account" <> metavar "HEX" <> help "Account: 3 to 16 hexadecimal digits")
    <*> option
      (hexReader 1 6)
      ( long "prefix"
          <> value (prefix nakAddress)
          <> metavar "HEX"
          <> help "Account prefix: 1 to 6 hexadecimal digits; 0 by default"
      )
    <*> optional
      ( option
          receiverReader
          (long "receiver" <> metavar "HEX" <> help "Receiver number: 1 to 6 hexadecimal digits, not 0")
      )

sendOptions :: Parser SendOptions
sendOptions =
  SendOptions
    <$> targetOptions
    <*> option
      (wordReader [("SIA-DCS", SiaDcs), ("ADM-CID", AdmCid), ("NULL", Null), ("XNM", Xnm)])
      ( long "token"
          <> value SiaDcs
          <> metavar "SIA-DCS|ADM-CID|NULL|XNM"
          <> help "The kind of message; a test report by default"
      )
    <*> optional
      ( option
          windows1252Reader
          (long "data" <> metavar "TEXT" <> help "The data block; a test report (RP, 602) by default")
      )
    <*> optional
      (option nameReader (long "key" <> metavar "NAME" <> help "Name of the key to encrypt with"))
    <*> ( Transmitter.Settings
            <$> option
              (secondsReader 5 60)
              ( long "timeout"
                  <> value 20
                  <> metavar "SECONDS"
                  <> help "Wait for each answer: 5 to 60 s, 20 by default"
              )
            <*> option
              (numberReader 1 10)
              (long "attempts" <> value 3 <> metavar "N" <> help "Attempts of a message: 1 to 10, 3 by default")
        )
    <*> option
      (numberReader 1 9999)
      ( long "sequence"
          <> value 1
          <> metavar "N"
          <> help "Sequence of the event: 1 to 9999, 1 by default; a supervision message has 0000"
      )

listenOptions :: Parser ListenOptions
listenOptions =
  ListenOptions
    <$> argument
      (numberReader 1 65535)
      (metavar "PORT" <> help "The port on every IPv4 address, and IPv6 when the system allows")
    <*> many
      ( option
          nameReader
          (long "key" <> metavar "NAME" <> help "Name of a key for every account without keys of its own")
      )
    <*> many
      ( option
          accountKeyReader
          (long "account-key" <> metavar "ACCOUNT=NAME" <> help "Name of a key of one account; may be repeated")
      )
    <*> many
      ( option
          (hexReader 3 16)
          ( long "allow-plain"
              <> metavar "ACCOUNT"
              <> help "Acknowledge plain events of an account that has a key"
          )
      )
    <*> eventsOption
    <*> limitsOptions
    <*> answeringOptions

-- | How @listen@ answers: by the rules, or forced for every frame the rules
-- answer or for the first N (RCV-14).
answeringOptions :: Parser Receiver.Mode
answeringOptions =
  maybe (const Receiver.ByRules) Receiver.Forcing
    <$> optional
      ( option
          (wordReader forcedWords)
          ( long "answer"
              <> metavar (Text.unpack (Text.intercalate "|" (fmap (Text.pack . fst) forcedWords)))
              <> help "Answer every frame the rules answer this way instead, to watch a transmitter"
          )
      )
    <*> optional
      ( option
          (numberReader 1 1000000)
          ( long "answer-count"
              <> metavar "N"
              <> help "Force only the first N answers, then answer by the rules"
          )
      )
  where
    forcedWords = [(Text.unpack (forcedName forced'), forced') | forced' <- allForced]

serveOptions :: Parser ServeOptions
serveOptions =
  ServeOptions
    <$> argument
      (numberReader 1 65535)
      (metavar "PORT" <> help "The DC-09 port of every test, TCP and UDP")
    <*> option
      (numberReader 1 65535)
      (long "web-port" <> metavar "PORT" <> value 8080 <> showDefault <> help "The port of the page")
    <*> strOption
      ( long "web-host"
          <> metavar "ADDRESS"
          <> value "127.0.0.1"
          <> showDefault
          <> help "The address the page listens on; 0.0.0.0 for every address"
      )
    <*> switch
      ( long "behind-proxy"
          <> help
            "Count a visitor by the last address of X-Forwarded-For: only for a page that a proxy alone reaches"
      )
    <*> rulesOptions
    <*> limitsOptions
    <*> eventsOption

-- | The limits of the tests, each with its default (SRV-02, SRV-03, SRV-05, SRV-07).
rulesOptions :: Parser Session.Rules
rulesOptions =
  Session.Rules
    <$> option
      ((* 60) <$> secondsReader 1 1440)
      ( long "test-minutes"
          <> metavar "MINUTES"
          <> value (Session.duration Session.defaultRules)
          <> showDefaultWith (\seconds -> show (round (seconds / 60) :: Int))
          <> help "How long a test holds its account"
      )
    <*> option
      ((* 3600) <$> secondsReader 0 720)
      ( long "quarantine-hours"
          <> metavar "HOURS"
          <> value (Session.quarantine Session.defaultRules)
          <> showDefaultWith (\seconds -> show (round (seconds / 3600) :: Int))
          <> help "How long an account the service chose is not chosen again"
      )
    <*> option
      (numberReader 1 100000)
      ( long "results"
          <> metavar "N"
          <> value (Session.kept Session.defaultRules)
          <> showDefault
          <> help "Results kept for one test"
      )
    <*> option
      (numberReader 1 100000)
      ( long "tests"
          <> metavar "N"
          <> value (Session.tests Session.defaultRules)
          <> showDefault
          <> help "Tests at once in all"
      )
    <*> option
      (numberReader 1 1000)
      ( long "tests-per-address"
          <> metavar "N"
          <> value (Session.perAddress Session.defaultRules)
          <> showDefault
          <> help "Tests at once from one address"
      )
    <*> option
      (numberReader 1 1000)
      ( long "starts-per-address"
          <> metavar "N"
          <> value (Session.startsPerHour Session.defaultRules)
          <> showDefault
          <> help "Tests one address may start within an hour"
      )

-- | The limits of TCP connections, each with its default (RCV-11 to RCV-13).
limitsOptions :: Parser Limits
limitsOptions =
  Limits
    <$> option
      (numberReader 1 100000)
      ( long "max-connections"
          <> metavar "N"
          <> value (connections defaultLimits)
          <> showDefault
          <> help "Open TCP connections in all"
      )
    <*> option
      (numberReader 1 100000)
      ( long "max-connections-per-address"
          <> metavar "N"
          <> value (perAddress defaultLimits)
          <> showDefault
          <> help "Open TCP connections from one address"
      )
    <*> option
      (secondsReader 1 3600)
      ( long "idle-time"
          <> metavar "SECONDS"
          <> value (idle defaultLimits)
          <> showDefault
          <> help "Close a TCP connection after this time without data"
      )
    <*> option
      (secondsReader 1 86400)
      ( long "connection-lifetime"
          <> metavar "SECONDS"
          <> value (lifetime defaultLimits)
          <> showDefault
          <> help "Close a TCP connection after this time, whatever it sends"
      )

checkOptions :: Parser CheckOptions
checkOptions =
  CheckOptions
    <$> targetOptions
    <*> many
      ( option
          nameReader
          (long "key" <> metavar "NAME" <> help "Name of a key of the account, one for each length to check")
      )
    <*> option
      (secondsReader 1 60)
      ( long "timeout"
          <> value 5
          <> metavar "SECONDS"
          <> help "Wait for each answer: 1 to 60 s, 5 by default"
      )

probeOptions :: Parser ProbeOptions
probeOptions =
  ProbeOptions
    <$> targetOptions
    <*> optional (option nameReader (long "key" <> metavar "NAME" <> help "Name of the key: send *NULL"))
    <*> option
      (secondsReader 1 60)
      ( long "timeout"
          <> value 10
          <> metavar "SECONDS"
          <> help "Wait for the answer: 1 to 60 s, 10 by default"
      )

-- | Text a user types, as the bytes of a frame (FRM-08).
windows1252Reader :: ReadM ByteString
windows1252Reader = eitherReader (maybe (Left (Text.unpack (outsideWindows1252 "the data"))) Right . fromString)

outsideWindows1252 :: Text -> Text
outsideWindows1252 what =
  what
    <> " has a character Windows-1252 does not have; give the frame as hexadecimal digits with --hex"

wordReader :: [(String, a)] -> ReadM a
wordReader words' = eitherReader $ \given ->
  maybe (Left ("one of " <> unwords (fmap fst words') <> " expected")) Right (lookup given words')

hexReader :: Int -> Int -> ReadM HexNumber
hexReader shortest longest = eitherReader (hexNumberOf shortest longest)

hexNumberOf :: Int -> Int -> String -> Either String HexNumber
hexNumberOf shortest longest given =
  let digits = encodeUtf8 (Text.pack given)
   in case makeHexNumber digits of
        Just number | ByteString.length digits >= shortest && ByteString.length digits <= longest -> Right number
        _ -> Left (show shortest <> " to " <> show longest <> " hexadecimal digits expected")

-- | The receiver number of a frame: 0 is carried only by a negative
-- acknowledgement (FRM-04).
receiverReader :: ReadM HexNumber
receiverReader =
  hexReader 1 6 >>= \number ->
    if ByteString.all (== 0x30) (hexText number)
      then readerError "a receiver number other than 0 expected: 0 is only in a NAK"
      else pure number

numberReader :: Int -> Int -> ReadM Int
numberReader lowest highest = eitherReader $ \given -> case readMaybe given of
  Just number | number >= lowest && number <= highest -> Right number
  _ -> Left ("a whole number from " <> show lowest <> " to " <> show highest <> " expected")

secondsReader :: Int -> Int -> ReadM NominalDiffTime
secondsReader lowest highest = fromIntegral <$> numberReader lowest highest

nameReader :: ReadM Text
nameReader = eitherReader nameOf

nameOf :: String -> Either String Text
nameOf given =
  if not (null given) && all (\c -> c `elem` ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_.") given
    then Right (Text.pack given)
    else Left "a key name of letters, digits, - _ and . expected"

-- | An account and a key name, each read as @--account@ and @--key@ read
-- theirs.
accountKeyReader :: ReadM (HexNumber, Text)
accountKeyReader = eitherReader $ \given -> case break (== '=') given of
  (number, '=' : name) ->
    either (\why -> Left ("ACCOUNT=NAME expected, such as 1234=panel: " <> why)) Right $
      (,) <$> hexNumberOf 3 16 number <*> nameOf name
  _ -> Left "ACCOUNT=NAME expected, such as 1234=panel"

perform :: Environment -> Format -> Command -> IO Outcome
perform environment format' = \case
  Decode options -> decodeCommand environment format' options
  Send options -> sendCommand environment format' options
  Listen options -> listenCommand environment format' options
  CheckReceiver options -> checkCommand environment format' options
  Probe options -> probeCommand environment format' options
  Serve options -> serveCommand environment format' options
  KeySet name -> do
    stored <- storeKey (keys environment) name
    either (\why -> complain environment why >> pure Exit.Arguments) (const (pure Exit.Success)) stored

emit :: Environment -> Format -> Record -> IO ()
emit environment format' = traverse_ (say environment) . render format'

-- | Keys by name; the first missing or malformed one ends the command
-- with code 5 (CLI-08).
withKeys :: Environment -> [Text] -> ([Key] -> IO Outcome) -> IO Outcome
withKeys environment names next = go names []
  where
    go [] found = next found
    go (name : rest) found =
      findKey (keys environment) name >>= \case
        Right key' -> go rest (found <> [key'])
        Left (Missing why) -> complain environment why >> pure Exit.KeyMissing
        Left (Malformed why) -> complain environment why >> pure Exit.KeyMissing

withNames :: Environment -> Maybe FilePath -> (Maybe Names -> IO Outcome) -> IO Outcome
withNames _ Nothing next = next Nothing
withNames environment (Just path) next =
  readInput environment path >>= \case
    Left why -> complain environment (Text.pack path <> ": " <> why) >> pure Exit.Arguments
    Right bytes ->
      either
        (\why -> complain environment (Text.pack path <> ": " <> why) >> pure Exit.Arguments)
        (next . Just)
        (readNames (decodeUtf8Lenient bytes))

decodeCommand :: Environment -> Format -> DecodeOptions -> IO Outcome
decodeCommand environment format' options = do
  given <- case (frameText options, file options) of
    (Just _, Just _) -> pure (Left "give the frame as an argument or with --file, not both")
    (Just text, _) -> pure (maybe (Left (outsideWindows1252 "the frame")) Right (fromString text))
    (Nothing, path) -> readInput environment (fromMaybe "-" path)
  case given >>= bytesOf of
    Left why -> complain environment why >> pure Exit.Arguments
    Right bytes -> withKeys environment (keyNames options) $ \keys' -> withNames environment (eventNames options) $ \names -> do
      let decoded = decode (const keys') bytes
      emit environment format' (Report.decodedRecord names decoded)
      pure $ case decoded of
        Left refusal
          | field refusal == Field.Key -> Exit.KeyMissing
          | otherwise -> Exit.Refused
        Right result
          | checksumReceived (envelope result) /= checksumComputed (envelope result) -> Exit.Refused
          | otherwise -> Exit.Success
  where
    bytesOf raw
      | hexadecimal options =
          maybe
            (Left "hexadecimal digits expected")
            (Right . withoutLineFeed)
            (decodeHex (Char8.filter (not . isSpace) raw))
      | otherwise = Right (withoutLineFeed raw)
    -- A frame ended by carriage return and line feed, as a file holds it.
    withoutLineFeed bytes
      | "\r\n" `ByteString.isSuffixOf` bytes = ByteString.dropEnd 1 bytes
      | otherwise = bytes

-- | The frame a message starts from: a test report unless data is given.
templateOf :: Target -> Kind -> Maybe ByteString -> Frame
templateOf target kind' given =
  Frame (Token kind' False) address' (fromMaybe defaultData given) [] Nothing
  where
    address' = Address supervisionSequence (targetReceiver target) (targetPrefix target) (targetAccount target)
    accountText = "#" <> hexText (targetAccount target) <> "|"
    defaultData = case kind' of
      SiaDcs -> accountText <> "NRP"
      AdmCid -> accountText <> "1602 00 000"
      _ -> ""

-- | Runs a transmitter over a link until the message ends; each frame sent
-- and each answer, or its absence, go to the callbacks.
transmit ::
  Environment ->
  Link ->
  Transmitter.Settings ->
  Transmitter.State ->
  Message ->
  (Int -> ByteString -> IO ()) ->
  (Maybe ByteString -> IO ()) ->
  IO (Either Failure Decoded)
transmit environment link settings start message' onSent onAnswer = feed start (NewMessage message') 0 0
  where
    feed state input attempt' deadline = do
      clock <- now environment
      random <- randomBytes environment 16
      let (state', actions) = step settings clock random state input
      case actions of
        Transmit bytes : _ -> do
          onSent (attempt' + 1) bytes
          sent <- sendBytes link bytes
          deadline' <- (+ realToFrac (Transmitter.timeout settings)) <$> getMonotonicTime
          case sent of
            Left _ ->
              pause (attempt' + 1) deadline' >> onAnswer Nothing >> feed state' Timeout (attempt' + 1) deadline'
            Right () -> wait state' (attempt' + 1) deadline'
        Succeeded decoded : _ -> pure (Right decoded)
        Failed failure : _ -> pure (Left failure)
        -- An answer to another frame: wait out the same timeout.
        [] -> wait state' attempt' deadline
    wait state attempt' deadline = do
      left <- (deadline -) <$> getMonotonicTime
      got <- if left > 0 then receiveFrame link (realToFrac left) else pure Quiet
      case got of
        Got bytes -> onAnswer (Just bytes) >> feed state (Answer bytes) attempt' deadline
        Closed -> pause attempt' deadline >> onAnswer Nothing >> feed state Timeout attempt' deadline
        Quiet -> onAnswer Nothing >> feed state Timeout attempt' deadline
    -- A frame that could not be sent, or a connection the receiver closed,
    -- waits out the timeout before the next attempt, as silence does
    -- (TX-02); after the last attempt the message fails at once.
    pause attempt' deadline = do
      left <- (deadline -) <$> getMonotonicTime
      when (attempt' < Transmitter.attempts settings && left > 0) (threadDelay (round (left * 1000000)))

failureOutcome :: Failure -> (Outcome, Text)
failureOutcome = \case
  NoAnswer -> (Exit.Silence, "no answer after the last attempt")
  Unable _ -> (Exit.Refused, "the receiver answered DUH")
  Negative -> (Exit.Refused, "the receiver answered NAK and no attempt was acknowledged")
  Unwritable refusal -> (Exit.Arguments, "the message cannot be written as a frame: " <> Text.pack (show refusal))
  Busy -> (Exit.Internal, "a message is already in flight")

withLink :: Environment -> Format -> NominalDiffTime -> Target -> (Link -> IO Outcome) -> IO Outcome
withLink environment format' patience' target next =
  openLink patience' (protocol target) (endpoint target) >>= \case
    Left why -> emit environment format' (Report.problemRecord why) >> pure Exit.Silence
    Right link -> next link `finally` closeLink link

sendCommand :: Environment -> Format -> SendOptions -> IO Outcome
sendCommand environment format' options =
  withKeys environment (maybeToList (sendKey options)) $ \keys' ->
    withLink environment format' (Transmitter.timeout (transmitter options)) (sendTarget options) $ \link -> do
      let template' = templateOf (sendTarget options) (sendKind options) (dataText options)
          message' = Message template' {token = (token template') {encrypted = not (null keys')}} (safeFirst keys')
      result <-
        transmit
          environment
          link
          (transmitter options)
          (startingAt (targetAccount (sendTarget options)) (firstSequence options))
          message'
          (\attempt' bytes -> emit environment format' (Report.sentRecord keys' attempt' bytes))
          (emit environment format' . Report.answerRecord keys')
      case result of
        Right decoded ->
          emit environment format' (Report.resultRecord True (describeFrame (frame decoded)))
            >> pure Exit.Success
        Left failure -> do
          let (outcome', why) = failureOutcome failure
          emit environment format' (Report.resultRecord False why)
          pure outcome'

safeFirst :: [a] -> Maybe a
safeFirst = \case
  first : _ -> Just first
  [] -> Nothing

listenCommand :: Environment -> Format -> ListenOptions -> IO Outcome
listenCommand environment format' options =
  withKeys environment (portKeyNames options) $ \portKeys' ->
    withKeys environment (fmap snd (accountKeyNames options)) $ \accountKeys' ->
      withNames environment (listenNames options) $ \names -> do
        forcedSoFar <- newIORef (0 :: Int)
        let settings =
              defaultSettings
                { Receiver.portKeys = portKeys'
                , Receiver.accountKeys =
                    Map.fromListWith (flip (<>)) (zip (fmap fst (accountKeyNames options)) (fmap pure accountKeys'))
                , Receiver.plainAccounts = Set.fromList (plainAccounts options)
                }
            handler protocol' peer bytes = do
              clock <- now environment
              random <- randomBytes environment 16
              let ruled = receive settings clock random bytes
              forced' <-
                if isJust (answer ruled)
                  then atomicModifyIORef' forcedSoFar $ \done ->
                    maybe (done, Nothing) (\chosen -> (done + 1, Just chosen)) (forcing (answering options) done)
                  else pure Nothing
              let reception = maybe ruled (\chosen -> force chosen clock ruled) forced'
              -- The answer is sent before the line is printed, so that
              -- output that blocks or fails does not hold it back.
              pure
                ( snd <$> answer reception
                , emit environment format' (Report.heardRecord protocol' peer names reception)
                )
        served <-
          try
            ( serve
                (port options)
                (listenLimits options)
                (emit environment format' (Report.listeningRecord (port options)))
                handler
            )
        case served of
          Left failure -> do
            complain environment ("the output cannot be written: " <> Text.pack (show (failure :: IOException)))
            pure Exit.Internal
          Right opened ->
            either (\why -> complain environment why >> pure Exit.Arguments) (const (pure Exit.Success)) opened

-- | Runs the DC-09 port and the page together until one of them stops
-- (SRV-01); a port that cannot be opened ends the command with code 2.
serveCommand :: Environment -> Format -> ServeOptions -> IO Outcome
serveCommand environment format' options =
  withNames environment (serveNames options) $ \names -> do
    store <- Session.newStore
    outcome <- newEmptyMVar
    let finish = void . tryPutMVar outcome
        handler = frameHandler store (serveRules options) (now environment) (randomBytes environment) names
        web =
          Web
            store
            (serveRules options)
            (now environment)
            (randomBytes environment)
            (servePort options)
            (behindProxy options)
        ready = emit environment format' (Report.listeningRecord (servePort options))
        pageReady =
          say
            environment
            ("page on http://" <> Text.pack (webHost options) <> ":" <> Text.pack (show (webPort options)))
        failed what failure = Left (what <> Text.pack (show (failure :: SomeException)))
    receiving <-
      forkIO $
        try (serve (servePort options) (serveLimits options) ready handler)
          >>= finish . either (failed "the receiver stopped: ") id
    paging <-
      forkIO $
        try (runWeb (webHost options) (webPort options) pageReady (application web))
          >>= finish . either (failed "the page cannot be served: ") Right
    -- Ended tests are deleted every minute, not only when a test starts (SRV-03).
    sweeping <-
      forkIO . forever $
        threadDelay 60000000 >> now environment >>= Session.expireIn store (serveRules options)
    result <-
      takeMVar outcome `finally` (killThread receiving >> killThread paging >> killThread sweeping)
    either (\why -> complain environment why >> pure Exit.Arguments) (const (pure Exit.Success)) result

checkCommand :: Environment -> Format -> CheckOptions -> IO Outcome
checkCommand environment format' options =
  withKeys environment (checkKeys options) $ \keys' -> do
    let target = checkTarget options
        context =
          Context (protocol target) (targetAccount target) (targetPrefix target) (targetReceiver target) keys'
        Endpoint host' port' = endpoint target
    emit environment format' (Report.checkHeader (Text.pack (host' <> ":" <> port')) context)
    withLink environment format' (checkTimeout options) target $ \link -> do
      offset <- newIORef (0 :: NominalDiffTime)
      -- The difference learnt in the case being run, printed with it (CHK-11).
      learnt <- newIORef (Nothing :: Maybe NominalDiffTime)
      let awaitAnswer =
            receiveFrame link (checkTimeout options) >>= \case
              Got bytes -> pure (Just bytes)
              _ -> pure Nothing
          -- Over TCP each frame, or the frames sent together, go on a new
          -- connection, as a receiver may close it after each answer (TX-06);
          -- over UDP an answer that came after its timeout is dropped, so
          -- that it is not read as the answer to the next frame.
          fresh = if protocol target == Tcp then closeLink link else drain link
          awaitAfter sending = sending >>= either (pure . Left) (const (Right <$> awaitAnswer))
          -- The receiver's time as far as it is known.
          estimateNow = addUTCTime <$> readIORef offset <*> now environment
          runStep step' = do
            estimate' <- estimateNow
            random <- randomBytes environment 96
            let frames = build step' (Moment estimate' random)
            case shape step' of
              -- Each frame is built, and its answer expected, at the moment
              -- it is sent: the frames before it may have waited a timeout.
              Separately ->
                fmap concat . for (zip [0 :: Int ..] frames) $ \(index, _) -> do
                  sending <- if index == 0 then pure estimate' else estimateNow
                  case drop index (build step' (Moment sending random)) of
                    bytes : _ ->
                      pure
                        <$> ( (fresh >> awaitAfter (sendBytes link bytes) >>= traverse (learn step'))
                                <&> exchangeAfter context sending bytes
                            )
                    [] -> pure []
              Together -> do
                fresh
                sent' <- sendBytes link (mconcat frames)
                answers <- traverse (const (awaitAfter (pure sent'))) frames
                pure (zipWith (exchangeAfter context estimate') frames answers)
              Split -> do
                fresh
                traverse (\bytes -> awaitAfter (splitSend bytes) <&> exchangeAfter context estimate' bytes) frames
          splitSend bytes = do
            let (first, second) = ByteString.splitAt (ByteString.length bytes `div` 2) bytes
            sendBytes link first >>= \case
              Left why -> pure (Left why)
              Right () -> threadDelay 1000000 >> sendBytes link second
          learn step' got = do
            clock <- now environment
            when (learnsClock step') $
              traverse_
                ( \time -> writeIORef offset (diffUTCTime time clock) >> writeIORef learnt (Just (diffUTCTime time clock))
                )
                (got >>= receiverClock)
            pure got
          acknowledgedAfter = do
            estimate' <- estimateNow
            let bytes = supervisionFrame context
            -- Over TCP on a new connection, so that bytes a case left in
            -- the receiver's buffer do not decide the verdict (section 10).
            fresh
            got <- fromRight Nothing <$> awaitAfter (sendBytes link bytes)
            pure (acknowledges context estimate' bytes got)
          runCase case' = case plan case' of
            NotRun why -> finish case' [] Nothing (NotRunBecause why)
            Steps steps -> do
              writeIORef learnt Nothing
              exchanges <- concat <$> traverse runStep steps
              clock <- readIORef learnt
              acknowledged <- acknowledgedAfter
              finish case' exchanges clock (verdict (judged case') exchanges acknowledged)
          finish case' exchanges clock verdict' =
            emit environment format' (Report.caseRecord context case' exchanges clock verdict')
              >> pure (case', verdict')
      -- The receiver's time, learnt before the first encrypted case.
      traverse_ runStep (clockStep context) >> writeIORef learnt Nothing
      results <- traverse runCase (cases context)
      emit environment format' (Report.checkSummary results)
      pure (if any (failed . snd) results then Exit.Refused else Exit.Success)
  where
    failed = \case
      Check.Failed _ -> True
      _ -> False

probeCommand :: Environment -> Format -> ProbeOptions -> IO Outcome
probeCommand environment format' options =
  withKeys environment (maybeToList (probeKey options)) $ \keys' -> do
    start <- getMonotonicTime
    let elapsed = (\finish -> round ((finish - start) * 1000)) <$> getMonotonicTime
        target = probeTarget options
    opened <- openLink (probeTimeout options) (protocol target) (endpoint target)
    case opened of
      Left why -> elapsed >>= emit environment format' . Report.probeRecord False why >> pure Exit.Silence
      Right link -> flip finally (closeLink link) $ do
        -- The time the connection took counts against the timeout (CLI-05).
        connecting <- subtract start <$> getMonotonicTime
        lastAnswer <- newIORef Nothing
        let template' = templateOf target Null Nothing
            message' = Message template' {token = (token template') {encrypted = not (null keys')}} (safeFirst keys')
        result <-
          transmit
            environment
            link
            (Transmitter.Settings (probeTimeout options - realToFrac connecting) 1)
            initialState
            message'
            (\_ _ -> pure ())
            (traverse_ (writeIORef lastAnswer . Just))
        answered <- readIORef lastAnswer
        milliseconds <- elapsed
        let answerText = maybe "no answer" (describeBytes keys') answered
        case result of
          Right _ -> emit environment format' (Report.probeRecord True answerText milliseconds) >> pure Exit.Success
          Left failure -> do
            let (outcome', why) = failureOutcome failure
            emit environment format' (Report.probeRecord False (answerText <> ", " <> why) milliseconds)
            pure outcome'
