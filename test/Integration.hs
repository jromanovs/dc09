{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The program on sockets of the local machine (CONTRIBUTING.md, two test
-- suites): every command through 'run', with output captured and keys
-- given in memory.
module Main (main) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Control.Monad (void)
import DC09.CLI (Environment (..), run, systemEnvironment)
import DC09.Checksum (checksum)
import DC09.Cipher (parseKey)
import DC09.Frame (makeHexNumber, seal, wrap)
import DC09.Hex (encodeHex, showHex)
import DC09.Keychain (Platform (..), Security (..), keychainKeys)
import DC09.Network
  ( Limits (..)
  , Received (..)
  , closeLink
  , defaultLimits
  , drain
  , freePort
  , openLink
  , receiveFrame
  , sendBytes
  , serve
  )
import DC09.Receiver (Reception (..), Settings (..), defaultSettings, receive)
import DC09.Service (frameHandler)
import DC09.Session
  ( Choice (..)
  , SessionId (..)
  , defaultRules
  , lookupIn
  , newStore
  , resultsAfter
  , sessionOf
  , startIn
  )
import DC09.Timestamp (parseTimestamp, timestampTime)
import DC09.Transport (Endpoint (..), Protocol (..))
import Data.Aeson (Value (..), decodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit, isUpper)
import Data.Foldable (toList, traverse_)
import Data.Function ((&))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import GHC.Clock (getMonotonicTime)
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import Test.Hspec (Spec, around, describe, expectationFailure, hspec, it, shouldBe, shouldSatisfy)

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "decode" $ do
    it "CLI-01 shows every field, the checksum received and the one computed, and the data of the event" $ do
      (code, out, _) <- dc09 [] ["decode", Char8.unpack plainFrame]
      code `shouldBe` ExitSuccess
      out
        `shouldSatisfy` mentions
          [ "SIA-DCS"
          , "0002"
          , "R1"
          , "L232"
          , "#78919"
          , "#78919|NFA129"
          , "[M] 00:0A:3C"
          , "_14:12:04,09-25-2026"
          , "received " <> plainChecksum
          , "computed " <> plainChecksum
          , "FA"
          , "129"
          ]
    it "CLI-01 reads hexadecimal text from standard input and a file" $ do
      (fromInput, _, _) <- dc09With (inputs [("-", encodeHex plainFrame)]) ["decode", "--hex"]
      (fromFile, out, _) <-
        dc09With (inputs [("frame.txt", plainFrame <> "\n")]) ["decode", "--file", "frame.txt"]
      (fromInput, fromFile) `shouldBe` (ExitSuccess, ExitSuccess)
      out `shouldSatisfy` mentions ["SIA-DCS"]
    it "CLI-01 CLI-07 decode refuses a frame given both as an argument and with --file, exit 2" $ do
      (code, _, err) <-
        dc09With
          (inputs [("frame.txt", plainFrame)])
          ["decode", Char8.unpack plainFrame, "--file", "frame.txt"]
      (code, mentions ["--file"] err) `shouldBe` (ExitFailure 2, True)
    it "CLI-01 drops a line feed after the frame in hexadecimal text as in bytes" $ do
      (code, out, _) <- dc09 [] ["decode", "--hex", Char8.unpack (encodeHex (plainFrame <> "\n"))]
      (code, mentions ["SIA-DCS"] out) `shouldBe` (ExitSuccess, True)
    it "CLI-07 decode exits with 0 for a NAK or DUH frame it reads" $ do
      results <-
        traverse
          (\bytes -> dc09 [] ["decode", Char8.unpack bytes])
          [wrap "\"DUH\"0001L0#1234[]", wrap "\"NAK\"0000R0L0A0[]_12:00:00,01-01-2026"]
      fmap (\(code, _, _) -> code) results `shouldBe` [ExitSuccess, ExitSuccess]
    it "CLI-01 decrypts the frame first when a key is named" $ do
      (code, out, _) <- dc09 keyring ["decode", "--key", "panel", Char8.unpack encryptedFrame]
      code `shouldBe` ExitSuccess
      out `shouldSatisfy` mentions ["*SIA-DCS", "#1234|NRP", "pad"]
    it "PAY-03 decode shows the names of a user's file" $ do
      (_, out, _) <-
        dc09With
          (inputs [("names.txt", "FA Fire alarm\n")])
          ["decode", "--events", "names.txt", Char8.unpack plainFrame]
      out `shouldSatisfy` mentions ["Fire alarm"]
    it "CLI-06 prints JSON with --format json" $ do
      (_, out, _) <- dc09 [] ["decode", "--format", "json", Char8.unpack plainFrame]
      fmap (decodeStrict . encodeUtf8) out `shouldSatisfy` \case
        [Just (Object fields)] -> all (`KeyMap.member` fields) ["token", "sequence", "account", "checksum", "event"]
        _ -> False
    it "CLI-07 exits with 3 on a refused frame and names the field" $ do
      (code, out, _) <- dc09 [] ["decode", "\n0000000A\"SIA-DCS\"00x2L0#1234[]\r"]
      code `shouldBe` ExitFailure 3
      out `shouldSatisfy` mentions ["length"]
    it "CLI-07 exits with 2 on wrong arguments" $ do
      results <-
        traverse
          (dc09 [])
          [ ["decode", "--hex", "xyz"]
          , ["send", "nowhere", "--account", "1234"]
          , ["send", "127.0.0.1:1", "--account", "12"]
          , ["frobnicate"]
          , ["check", "127.0.0.1:1", "--account", "1234", "--receiver", "0"]
          , ["probe", "127.0.0.1:99999", "--account", "1234"]
          , ["probe", "127.0.0.1:0", "--account", "1234"]
          ]
      fmap (\(code, _, _) -> code) results `shouldBe` replicate 7 (ExitFailure 2)
    it "CLI-07 exits with 2 on an account or data with a character the frame cannot carry" $ do
      results <-
        traverse
          (dc09 [])
          [ ["send", "127.0.0.1:1", "--account", "12\x0141" <> "4"]
          , ["send", "127.0.0.1:1", "--account", "1234", "--data", "#1234|NRP \x0101"]
          , ["decode", "\n0000000A\"SIA-DCS\"0001L0#1234[#1234|A\x0101]\r"]
          ]
      fmap (\(code, _, _) -> code) results `shouldBe` replicate 3 (ExitFailure 2)
    it "CLI-01 reads a frame given as text in Windows-1252, the euro sign included" $ do
      (code, out, _) <-
        dc09 [] ["decode", Char8.unpack (wrap "\"SIA-DCS\"0001L0#1234[#1234|NRP/A\x80]") & fmap euro]
      code `shouldBe` ExitSuccess
      out `shouldSatisfy` mentions ["#1234|NRP/A\x20AC"]
    it "CLI-08 exits with 5 when a key is needed and none is found, and names both places" $ do
      (code, _, err) <- dc09 [] ["decode", "--key", "panel", Char8.unpack encryptedFrame]
      code `shouldBe` ExitFailure 5
      err `shouldSatisfy` mentions ["dc09 key set panel", "DC09_KEY_PANEL"]
    it "CLI-09 every command has help, and completion scripts are printed for bash, zsh and fish" $ do
      helps <-
        traverse
          (\command -> dc09 [] [command, "--help"])
          ["decode", "send", "listen", "check", "probe", "key", "serve"]
      scripts <-
        traverse (\shell -> dc09 [] ["--" <> shell <> "-completion-script", "dc09"]) ["bash", "zsh", "fish"]
      fmap (\(code, out, _) -> code == ExitSuccess && not (null out)) (helps <> scripts)
        `shouldSatisfy` and
  describe "receiver and transmitter on this machine" $ around withListener $ do
    it "CLI-03 listen prints each frame received and the answer given" $ \(port, heard) -> do
      _ <- dc09 [] ["send", local port, "--account", "1234"]
      said <- readIORef heard
      said `shouldSatisfy` mentions ["SIA-DCS", "#1234", "ACK"]
    it "CLI-02 send shows the frame sent and the answer, and exits with 0 over TCP and UDP" $ \(port, _) -> do
      results <-
        traverse
          ( \protocol -> dc09 keyring ["send", local port, "--protocol", protocol, "--account", "1234", "--key", "panel"]
          )
          ["tcp", "udp"]
      fmap
        (\(code, out, _) -> (code, all (`elem` Text.words (Text.unwords out)) ["sent", "answer"]))
        results
        `shouldBe` replicate 2 (ExitSuccess, True)
    it "CLI-02 send --sequence N sends the event with that sequence" $ \(port, heard) -> do
      (code, _, _) <- dc09 [] ["send", local port, "--account", "1234", "--sequence", "42"]
      said <- readIORef heard
      (code, mentions ["SIA-DCS 0042"] said) `shouldBe` (ExitSuccess, True)
    it
      "CLI-02 CLI-03 send over UDP to localhost reaches the listener, whichever address the name gives first"
      $ \(port, _) -> do
        (code, _, _) <-
          dc09
            []
            ["send", "localhost:" <> show port, "--protocol", "udp", "--account", "1234", "--timeout", "5"]
        code `shouldBe` ExitSuccess
    it "CLI-06 --color always colours without a terminal; auto, never and JSON do not" $ \(port, _) -> do
      runs <-
        traverse
          (dc09 [] . (["probe", local port, "--account", "1234"] <>))
          [["--color", "always"], [], ["--color", "never"], ["--color", "always", "--format", "json"]]
      fmap (\(_, out, _) -> any (Text.isInfixOf "\ESC[32mOK") out) runs
        `shouldBe` [True, False, False, False]
    it "CLI-06 auto colours on a terminal" $ \(port, _) -> do
      (environment, out, _, _) <- program [] Map.empty
      code <- run environment {colourAllowed = pure True} ["probe", local port, "--account", "1234"]
      said <- readIORef out
      (code, any (Text.isInfixOf "\ESC[32mOK") said) `shouldBe` (ExitSuccess, True)
    it "TX-06 RCV-11 a TCP connection stays open for further frames" $ \(port, _) -> do
      opened <- openLink 2 Tcp (Endpoint "127.0.0.1" (show port))
      answers <- case opened of
        Right link -> do
          answers <- traverse (\frame -> sendBytes link frame >> receiveFrame link 2) [nullFrame, nullFrame]
          closeLink link
          pure answers
        Left _ -> pure []
      fmap isAnswer answers `shouldBe` [True, True]
    it "CLI-04 check passes every judged case over TCP, and prints the receiver and the account first" $ \(port, _) -> do
      (code, out, _) <- dc09 keyring (checkArguments port "tcp")
      take 1 out `shouldSatisfy` mentions ["127.0.0.1", "#1234"]
      out `shouldSatisfy` mentions ["CHK-01", "CHK-12", "CHK-20", "passed", "reported", "not run"]
      code `shouldBe` ExitSuccess
    it "CHK-15 over TCP agrees with listen, which waits for the byte the length field names" $ \(port, _) -> do
      (_, out, _) <- dc09 keyring (checkArguments port "tcp")
      filter ("expected, no answer received" `Text.isInfixOf`) out `shouldBe` []
    it "CLI-04 check sends the NULL after a case over TCP on a new connection (section 10)" $ \(port, heard) -> do
      _ <- dc09 keyring (checkArguments port "tcp")
      said <- readIORef heard
      let peer line = take 1 (drop 1 (Text.words line))
          afterCase =
            [ (previous, line)
            | (previous, line) <- zip said (drop 1 said)
            , plainNull line
            , not (plainNull previous)
            ]
          plainNull = (" received NULL 0000 " `Text.isInfixOf`)
      (length afterCase > 10, [pair | pair@(previous, line) <- afterCase, peer previous == peer line])
        `shouldBe` (True, [])
    it
      "CLI-04 TX-06 check sends each frame over TCP on a new connection, so a receiver may close after each answer"
      $ \(port, heard) -> do
        _ <- dc09 keyring (checkArguments port "tcp")
        said <- readIORef heard
        let received = [line | line <- said, "tcp " `Text.isPrefixOf` line, " received " `Text.isInfixOf` line]
            peers = fmap (take 1 . drop 1 . Text.words) received
            shared = [peer | peer <- peers, length (filter (== peer) peers) > 1]
        -- Only the two frames CHK-19 sends together share a connection.
        (length received > 40, length shared) `shouldBe` (True, 2)
    it "CLI-04 check passes every judged case over UDP and TCP within the bound of nfr.md" $ \(port, _) -> do
      runs <- traverse (timedCheck port) ["udp", "tcp"]
      fmap (\(code, elapsed, bound, _) -> (code, elapsed <= bound)) runs
        `shouldBe` replicate 2 (ExitSuccess, True)
      fmap (\(_, _, _, out) -> mentions ["CHK-20"] out) runs `shouldBe` [True, True]
    it "CLI-05 PRB-01 probe prints one line with OK, the answer and the time in milliseconds" $ \(port, _) -> do
      (code, out, _) <- dc09 keyring ["probe", local port, "--account", "1234", "--key", "panel"]
      (code, length out) `shouldBe` (ExitSuccess, 1)
      out `shouldSatisfy` mentions ["OK", "*ACK", "ms"]
    it "PRB-02 probe sends only a supervision message" $ \(port, heard) -> do
      _ <- dc09 [] ["probe", local port, "--account", "1234"]
      said <- readIORef heard
      said `shouldSatisfy` \lines' ->
        mentions ["NULL"] lines' && not (mentions ["SIA-DCS"] lines') && not (mentions ["ADM-CID"] lines')
    it "no output of any command carries the key, in hexadecimal or as text" $ \(port, heard) -> do
      -- The output of each run and the arguments of its calls of security.
      outputs <-
        traverse
          ( \arguments' -> do
              (environment, out, err, asked) <- program keyring Map.empty
              _ <- run environment arguments'
              (,) <$> ((<>) <$> readIORef out <*> readIORef err) <*> readIORef asked
          )
          [ ["decode", "--key", "k128", Char8.unpack encryptedFrame]
          , ["decode", "--key", "k128", "--format", "json", Char8.unpack encryptedFrame]
          , ["send", local port, "--account", "1234", "--key", "k256"]
          , ["probe", local port, "--account", "1234", "--key", "k192", "--format", "json"]
          , checkArguments port "tcp" <> ["--format", "json"]
          ]
      (storing, _, _, calls) <- program keyring Map.empty
      stored <- run storing ["key", "set", "k128"]
      said <- readIORef heard
      arguments <- readIORef calls
      let everything =
            Text.toUpper (Text.unwords (said <> arguments <> concatMap (uncurry (<>)) outputs))
      stored `shouldBe` ExitSuccess
      arguments `shouldSatisfy` any ("add-generic-password -s dc09 -a k128 -U -w" `Text.isSuffixOf`)
      fmap (any ("find-generic-password -s dc09 -a k" `Text.isInfixOf`) . snd) outputs
        `shouldBe` replicate 5 True
      fmap (`Text.isInfixOf` everything) secrets `shouldBe` fmap (const False) secrets
  describe "requirements" $ do
    it "finds an identifier of SPECIFICATION.md that no test description names" $
      untested
        "- **FRM-01** a frame\n- **FRM-02** another\n"
        ["  it \"FRM-01 reads\" $ pure ()", "-- FRM-02 in a comment"]
        `shouldBe` ["FRM-02"]
    it
      "counts a description on the line after it, and no identifier in a string that is not a description"
      $ untested
        "- **FRM-01** a frame\n- **FRM-02** another\n"
        ["  it\n    \"FRM-01 reads\" $ pure ()\n  frame = \"FRM-02 in data\"\n"]
        `shouldBe` ["FRM-02"]
    it "finds identifiers of two and of three letters, as TX-01 and CHK-01" $
      identifiers "- **TX-01** an attempt\n- **CHK-01** a case\n- **bold** text\n"
        `shouldBe` ["TX-01", "CHK-01"]
    it "every requirement of SPECIFICATION.md is named by a test (nfr.md, Functional suitability)" $ do
      system <- systemEnvironment
      let readText path = either (const "") decodeLatin1 <$> readInput system path
      specification <- readText "docs/SPECIFICATION.md"
      package <- readText "dc09.cabal"
      sources <- traverse readText ("test/Integration.hs" : testFiles package)
      (null (identifiers specification), untested specification sources) `shouldBe` (False, [])
  describe "receiver limits" $ do
    it "RCV-12 closes a TCP connection over the limit of one address and still answers the open ones" $
      withLimited defaultLimits {connections = 10, perAddress = 2} $ \port -> do
        (opened, refused) <- overLimit port
        (opened, refused) `shouldBe` ([Got nullFrame, Got nullFrame], Closed)
    it "RCV-12 closes a TCP connection over the limit of all connections" $
      withLimited defaultLimits {connections = 2, perAddress = 10} $ \port -> do
        (opened, refused) <- overLimit port
        (opened, refused) `shouldBe` ([Got nullFrame, Got nullFrame], Closed)
    it "RCV-13 closes a TCP connection at the end of its lifetime although bytes keep coming" $
      withLimited defaultLimits {lifetime = 1, idle = 5} $ \port -> do
        opened <- openLink 2 Tcp (Endpoint "127.0.0.1" (show port))
        case opened of
          Left why -> expectationFailure (Text.unpack why)
          Right link -> do
            started <- getMonotonicTime
            let trickle tries = do
                  _ <- sendBytes link "S"
                  got <- receiveFrame link 0.2
                  if got == Closed || tries <= (0 :: Int) then pure got else trickle (tries - 1)
            got <- trickle 20
            took <- subtract started <$> getMonotonicTime
            closeLink link
            (got, took > 0.8 && took < 3) `shouldBe` (Closed, True)
  describe "service on this machine" $ do
    it
      "SRV-11 serve, run as a command, starts a test per address of X-Forwarded-For with --behind-proxy, and one per connection without it"
      $ do
        answered <- traverse servedFrom [["--behind-proxy"], []]
        fmap (fmap isAnswer) answered `shouldBe` [[True, True], [True, False]]
    it
      "SRV-01 serves two tests on one port, each keeps only the frames of its own account, and SRV-04 leaves others unanswered"
      $ do
        environment <- systemEnvironment
        store <- newStore
        clock <- now environment
        let reserve name number = startIn store defaultRules clock "127.0.0.1" (SessionId name) Nothing (Own number)
        traverse_
          (uncurry reserve)
          [(name, number) | (name, Just number) <- [("a", makeHexNumber "1111"), ("b", makeHexNumber "2222")]]
        port <- freePort
        ready <- newEmptyMVar
        let handler = frameHandler store defaultRules (now environment) (randomBytes environment) Nothing
        bracket (forkIO (void (serve port defaultLimits (putMVar ready ()) handler))) killThread $ \_ -> do
          _ <- timeout 5000000 (takeMVar ready)
          answers <- traverse (exchangeOnce port) ["1111", "2222", "3333"]
          kept <-
            traverse
              (\name -> lookupIn store (fmap (length . resultsAfter 0) . sessionOf (SessionId name)))
              ["a", "b"]
          (fmap isAnswer answers, kept) `shouldBe` ([True, True, False], [Just 1, Just 1])
  describe "listener whose output fails" $
    it "CLI-03 listen answers a frame although its output fails, says so and ends with exit 1" $ do
      port <- freePort
      (environment, out, err, _) <- program [] Map.empty
      ended <- newEmptyMVar
      let broken line
            | "received" `Text.isInfixOf` line = ioError (userError "standard output is closed")
            | otherwise = say environment line
      bracket (forkIO (run environment {say = broken} ["listen", show port] >>= putMVar ended)) killThread $ \_ -> do
        _ <- waitUntil (mentions ["listening"] <$> readIORef out) (50 :: Int)
        opened <- openLink 2 Udp (Endpoint "127.0.0.1" (show port))
        answered <- case opened of
          Right link -> (sendBytes link nullFrame >> receiveFrame link 2) <* closeLink link
          Left _ -> pure Quiet
        code <- timeout 5000000 (takeMVar ended)
        said <- readIORef err
        (isAnswer answered, code, mentions ["output"] said) `shouldBe` (True, Just (ExitFailure 1), True)
  describe "listener that answers on purpose"
    $ around (withListenerFrom id ["--answer", "nak", "--answer-count", "1"])
    $ it
      "CLI-03 RCV-14 TX-03 send gets a NAK on purpose, builds the frame again with its time and is acknowledged"
    $ \(port, heard) -> do
      (code, _, _) <- dc09 keyring ["send", local port, "--account", "1234", "--key", "k128"]
      said <- readIORef heard
      (code, mentions ["NAK", "*ACK"] said) `shouldBe` (ExitSuccess, True)
  describe "listener in JSON" $
    around (withListenerFrom id ["--format", "json"]) $
      it "CLI-06 listen prints in JSON the port first, then per frame protocol, peer, received and answer" $
        \(port, heard) -> do
          _ <- dc09 [] ["send", local port, "--account", "1234"]
          said <- readIORef heard
          let objects = [fields | Just (Object fields) <- fmap (decodeStrict . encodeUtf8) said]
              framed fields = all (`KeyMap.member` fields) ["protocol", "peer", "received", "answer"]
          (fmap (KeyMap.member "listening") (take 1 objects), fmap framed (take 1 (drop 1 objects)))
            `shouldBe` ([True], [True])
  describe "check whose clock is wrong" $ around withListener $ do
    it "CHK-10 check learns the receiver's clock before the first encrypted case, so CHK-10 passes" $ \(port, _) -> do
      -- The clock of check stands at noon of 1 January 2026.
      (environment, out, _, _) <- program keyring Map.empty
      clock <- movingClock 0
      _ <- run environment {now = clock} (checkArguments port "udp" <> ["--format", "json"])
      said <- readIORef out
      verdicts said ["CHK-10 128", "CHK-11"] `shouldBe` ["passed", "passed"]
  describe "check whose clock moves on" $
    around (withListenerFrom id ["--format", "json"]) $
      it "CHK-10 check builds each frame of a step at the moment it is sent" $ \(port, heard) -> do
        -- Each reading of the clock of check is 30 seconds after the one before.
        (environment, _, _, _) <- program keyring Map.empty
        clock <- movingClock 30
        _ <- run environment {now = clock} (checkArguments port "udp")
        said <- readIORef heard
        let stamps =
              [ (token', stamp)
              | Just (Object line) <- fmap (decodeStrict . encodeUtf8) said
              , Just (Object frame') <- [KeyMap.lookup "received" line]
              , Just (String token') <- [KeyMap.lookup "token" frame']
              , Just (String stamp) <- [KeyMap.lookup "timestamp" frame']
              ]
            -- The encrypted event, *NULL and *XNM of CHK-10 128: the first
            -- \*XNM and the two frames before it.
            firstStep = take 3 (drop (length (takeWhile ((/= "*XNM") . fst) stamps) - 2) stamps)
        (fmap fst firstStep, Set.size (Set.fromList (fmap snd firstStep)))
          `shouldBe` (["*SIA-DCS", "*NULL", "*XNM"], 3)
  describe "late answer over UDP" $
    it "CHK-01 a datagram that came after the timeout is dropped before the next frame is sent" $
      withScripted 1500000 (pure . Just) $ \port -> do
        opened <- openLink 2 Udp (Endpoint "127.0.0.1" (show port))
        got <- case opened of
          Right link -> do
            _ <- sendBytes link plainFrame >> receiveFrame link 0.5
            threadDelay 1500000
            drain link
            _ <- sendBytes link nullFrame
            receiveFrame link 3 <* closeLink link
          Left _ -> pure Quiet
        got `shouldBe` Got nullFrame
  describe "receiver that answers wrongly" $ do
    it
      "CLI-07 check exits with 3 when judged cases fail, against a receiver that answers DUH to every frame"
      $ withScripted 0 (const (pure (Just (wrap "\"DUH\"0001L0#1234[]"))))
      $ \port -> do
        (code, out, _) <- dc09 keyring (checkArguments port "udp")
        (code, mentions ["failed    CHK-01"] out) `shouldBe` (ExitFailure 3, True)
    it "CLI-07 TX-04 send exits with 3 on DUH, and with 4 when the connection closes without an answer" $ do
      runs <-
        traverse
          ( \given -> withResult $ \result -> withScripted 0 (const (pure given)) $ \port ->
              dc09 [] ["send", local port, "--account", "1234", "--attempts", "1"] >>= result
          )
          [Just (wrap "\"DUH\"0001L0#1234[]"), Nothing]
      fmap (fmap (\(code, _, _) -> code)) runs `shouldBe` [Just (ExitFailure 3), Just (ExitFailure 4)]
    it "TX-05 send ignores an ACK with a wrong checksum, and a plain ACK to an encrypted frame" $ do
      let ack = wrap "\"ACK\"0001L0#1234[]"
          spoilt = ByteString.take 1 ack <> "0000" <> ByteString.drop 5 ack
      runs <-
        traverse
          ( \(given, arguments) -> withResult $ \result -> withScripted 0 (const (pure (Just given))) $ \port ->
              dc09 keyring (["send", local port, "--account", "1234", "--attempts", "1"] <> arguments) >>= result
          )
          [(spoilt, []), (ack, ["--key", "panel"]), (ack, [])]
      fmap (fmap (\(code, _, _) -> code)) runs
        `shouldBe` [Just (ExitFailure 4), Just (ExitFailure 4), Just ExitSuccess]
    it "CLI-07 TX-03 send exits with 3 after a NAK followed by silence" $ do
      answered <- newIORef False
      let once _ = do
            before <- atomicModifyIORef' answered (True,)
            pure (if before then Nothing else Just (wrap "\"NAK\"0000R0L0A0[]_12:00:00,01-01-2026"))
      withScripted 0 once $ \port -> do
        (code, _, _) <- dc09 [] ["send", local port, "--account", "1234", "--attempts", "2"]
        code `shouldBe` ExitFailure 3
    it
      "CLI-04 TX-06 check over TCP passes every judged case against a receiver that closes after each answer"
      $ do
        system <- systemEnvironment
        let respond frame = do
              clock <- now system
              pure (snd <$> answer (receive listenerSettings clock (ByteString.replicate 16 7) frame))
        withScripted 0 respond $ \port -> do
          (code, out, _) <- dc09 keyring (checkArguments port "tcp")
          (code, mentions ["failed 0"] out) `shouldBe` (ExitSuccess, True)
  describe "receiver that closes the connection"
    $ it
      "TX-02 send waits out the timeout before the next attempt when the receiver closes without an answer"
    $ withScripted 0 (const (pure Nothing))
    $ \port -> do
      start <- getMonotonicTime
      (code, _, _) <-
        dc09 [] ["send", local port, "--account", "1234", "--timeout", "5", "--attempts", "2"]
      finish <- getMonotonicTime
      (code, finish - start >= 4.5) `shouldBe` (ExitFailure 4, True)
  describe "no receiver" $ do
    it "CLI-07 probe exits with 4 within its timeout when nothing answers" $ do
      port <- freePort
      start <- getMonotonicTime
      results <-
        traverse
          ( \protocol -> dc09 [] ["probe", local port, "--protocol", protocol, "--account", "1234", "--timeout", "1"]
          )
          ["tcp", "udp"]
      finish <- getMonotonicTime
      (fmap (\(code, out, _) -> (code, mentions ["FAIL"] out)) results, finish - start < 4)
        `shouldBe` (replicate 2 (ExitFailure 4, True), True)
    it "CLI-05 probe over TCP ends within its timeout when the connection is never answered" $ do
      -- 192.0.2.1 is reserved for documentation (RFC 5737): nothing answers it.
      start <- getMonotonicTime
      (code, _, _) <- dc09 [] ["probe", "192.0.2.1:5000", "--account", "1234", "--timeout", "1"]
      finish <- getMonotonicTime
      (code, finish - start < 2) `shouldBe` (ExitFailure 4, True)
  where
    -- A run of check with its time and the bound of nfr.md: every awaited
    -- answer, the NULL after each case run included, times the timeout of
    -- 1 second, and 1 second more for CHK-19.
    timedCheck port protocol = do
      start <- getMonotonicTime
      (code, out, _) <- dc09 keyring (checkArguments port protocol <> ["--format", "json"])
      finish <- getMonotonicTime
      let cases' =
            [fields | Just (Object fields) <- fmap (decodeStrict . encodeUtf8) out, KeyMap.member "case" fields]
          runs =
            [ exchanges
            | fields <- cases'
            , KeyMap.lookup "verdict" fields /= Just (String "not run")
            , Just (Array exchanges) <- [KeyMap.lookup "exchanges" fields]
            ]
          bound = fromIntegral (length (foldMap toList runs) + length runs) + 1 :: Double
      pure (code, finish - start, bound, out)
    local port = "127.0.0.1:" <> show port
    checkArguments port protocol =
      [ "check"
      , local port
      , "--protocol"
      , protocol
      , "--account"
      , "1234"
      , "--key"
      , "k128"
      , "--key"
      , "k192"
      , "--key"
      , "k256"
      , "--timeout"
      , "1"
      ]
    -- The verdicts of the cases named, from the JSON output of check.
    verdicts out names =
      [ verdict'
      | name <- names
      , Just (Object fields) <- fmap (decodeStrict . encodeUtf8) out
      , KeyMap.lookup "case" fields == Just (String name)
      , Just (String verdict') <- [KeyMap.lookup "verdict" fields]
      ]
    -- A clock that starts at noon of 1 January 2026 and moves on by the
    -- seconds given at each reading; times are read from timestamps, as
    -- this suite does not use the time library itself.
    movingClock step = do
      let stampText n =
            let total = n * step
                two value = encodeUtf8 (Text.justifyRight 2 '0' (Text.pack (show (value :: Int))))
             in "_"
                  <> two (12 + total `div` 3600)
                  <> ":"
                  <> two (total `mod` 3600 `div` 60)
                  <> ":"
                  <> two (total `mod` 60)
                  <> ",01-01-2026"
      case [timestampTime stamp | n <- [0 .. 1000], Right stamp <- [parseTimestamp (stampText n)]] of
        times@(first : _) -> do
          readings <- newIORef times
          pure $ atomicModifyIORef' readings $ \case
            next : rest@(_ : _) -> (rest, next)
            [last'] -> ([last'], last')
            [] -> ([], first)
        [] -> ioError (userError "the timestamps of the clock cannot be read")
    isAnswer = \case
      Got bytes -> "ACK" `ByteString.isInfixOf` bytes
      _ -> False

-- | The euro sign as a terminal gives it, in place of its Windows-1252 byte.
euro :: Char -> Char
euro character = if character == '\x80' then '\x20AC' else character

-- | The identifiers of requirements, written in bold where they are set.
identifiers :: Text -> [Text]
identifiers specification =
  [ identifier'
  | piece <- drop 1 (Text.splitOn "**" specification)
  , let identifier' = Text.takeWhile (/= '*') piece
  , (letters, number) <- [Text.breakOn "-" identifier']
  , Text.compareLength letters 2 /= LT && Text.compareLength letters 3 /= GT
  , Text.all isUpper letters
  , Text.compareLength number 3 == EQ
  , Text.all isDigit (Text.drop 1 number)
  ]

-- | Identifiers no test description names.
untested :: Text -> [Text] -> [Text]
untested specification sources =
  [ identifier'
  | identifier' <- identifiers specification
  , not (any (any (identifier' `Text.isInfixOf`) . descriptions) sources)
  ]

-- | The descriptions of the Hspec tests of a module: the string literal
-- after each @it@, on its line or on the next.
descriptions :: Text -> [Text]
descriptions source =
  [ Text.takeWhile (/= '"') body
  | rest <- drop 1 (Text.splitOn " it" (Text.replace "\n" " " source))
  , Just body <- [Text.stripPrefix "\"" (Text.stripStart rest)]
  ]

-- | The test modules the package lists, as paths.
testFiles :: Text -> [FilePath]
testFiles package =
  [ "test/" <> Text.unpack (Text.replace "." "/" word) <> ".hs"
  | word <- Text.words package
  , "DC09." `Text.isPrefixOf` word
  , "Spec" `Text.isSuffixOf` word || word == "DC09.Generators"
  ]

-- | A listener on a free port with the keys of 'keyring' for the account
-- 1234, plain events allowed for it; its output is collected.
withListener :: ((Int, IORef [Text]) -> IO ()) -> IO ()
withListener = withListenerFrom id []

-- | 'withListener' with the environment of the listener changed and more
-- arguments given to it.
withListenerFrom ::
  (Environment -> Environment) -> [String] -> ((Int, IORef [Text]) -> IO ()) -> IO ()
withListenerFrom change more test = attempt (5 :: Int) []
  where
    -- A free port can be taken by another socket before the listener
    -- binds it: such a start is tried again on another port, and the
    -- test fails with what the listener said only after five.
    attempt tries complaints = do
      port <- freePort
      (environment, heard, err, _) <- program keyring Map.empty
      bracket (forkIO (void (run (change environment) (arguments port <> more)))) killThread $ \_ -> do
        started <- waitFor heard (50 :: Int)
        said <- readIORef err
        if started
          then test (port, heard)
          else
            if tries > 1
              then attempt (tries - 1) (complaints <> said)
              else (complaints <> said) `shouldBe` ["listening"]
    arguments port =
      [ "listen"
      , show port
      , "--account-key"
      , "1234=k128"
      , "--account-key"
      , "1234=k192"
      , "--account-key"
      , "1234=k256"
      , "--allow-plain"
      , "1234"
      ]
    waitFor heard = waitUntil (mentions ["listening"] <$> readIORef heard)

-- | A receiver on a free port that answers each frame as the script says,
-- after the delay given in microseconds, and closes a TCP connection 0.3
-- seconds after the last bytes.
withScripted :: Int -> (ByteString -> IO (Maybe ByteString)) -> (Int -> IO ()) -> IO ()
withScripted delay script test = do
  port <- freePort
  ready <- newEmptyMVar
  let answer' _ _ frame = threadDelay delay >> (,pure ()) <$> script frame
  bracket
    (forkIO (void (serve port defaultLimits {idle = 0.3} (putMVar ready ()) answer')))
    killThread
    $ \_ -> do
      started <- timeout 5000000 (takeMVar ready)
      maybe (expectationFailure "the scripted receiver did not start") (const (test port)) started

-- | A receiver on a free port with the limits given, answering every frame
-- with 'nullFrame'.
withLimited :: Limits -> (Int -> IO ()) -> IO ()
withLimited limits test = do
  port <- freePort
  ready <- newEmptyMVar
  let answer' _ _ _ = pure (Just nullFrame, pure ())
  bracket (forkIO (void (serve port limits (putMVar ready ()) answer'))) killThread $ \_ -> do
    started <- timeout 5000000 (takeMVar ready)
    maybe (expectationFailure "the limited receiver did not start") (const (test port)) started

-- | Opens two TCP connections that are answered, then a third: what the
-- first two received and what the third did.
overLimit :: Int -> IO ([Received], Received)
overLimit port = do
  let open = openLink 2 Tcp (Endpoint "127.0.0.1" (show port))
      exchange link = sendBytes link nullFrame >> receiveFrame link 2
  first <- open
  second <- open
  case (first, second) of
    (Right one, Right two) -> do
      answered <- traverse exchange [one, two]
      third <- open
      refused <- either (const (pure Closed)) exchange third
      traverse_ closeLink ([one, two] <> either (const []) pure third)
      pure (answered, refused)
    _ -> pure ([], Quiet)

-- | Runs @dc09 serve@ with one test per address and the options given,
-- starts tests for the accounts 1111 and 2222 on its page from one
-- connection address but two addresses of X-Forwarded-For, and gives what
-- an event of each account got on the DC-09 port.
servedFrom :: [String] -> IO [Received]
servedFrom options = do
  environment <- systemEnvironment
  port <- freePort
  webPort <- freePort
  let quiet = environment {say = const (pure ()), complain = const (pure ())}
      arguments = ["serve", show port, "--web-port", show webPort, "--tests-per-address", "1"] <> options
      page = Endpoint "127.0.0.1" (show webPort)
      listening = openLink 1 Tcp page >>= either (const (pure False)) (\link -> True <$ closeLink link)
  bracket (forkIO (void (run quiet arguments))) killThread $ \_ -> do
    _ <- waitUntil listening 50
    traverse_ (uncurry (startTest webPort)) [("198.51.100.1", "1111"), ("198.51.100.2", "2222")]
    traverse (exchangeOnce port) ["1111", "2222"]

-- | Starts a test for the account on the page as a proxy would pass it on,
-- with the visitor's address in X-Forwarded-For.
startTest :: Int -> ByteString -> ByteString -> IO ()
startTest webPort forwarded account = do
  opened <- openLink 2 Tcp (Endpoint "127.0.0.1" (show webPort))
  case opened of
    Left _ -> pure ()
    Right link -> do
      let body = "{\"account\":\"" <> account <> "\",\"keyBits\":0}"
          address = encodeUtf8 (Text.pack ("127.0.0.1:" <> show webPort))
          size = encodeUtf8 (Text.pack (show (ByteString.length body)))
      _ <-
        sendBytes link $
          ByteString.concat
            [ "POST /test HTTP/1.1\r\nHost: "
            , address
            , "\r\nOrigin: http://"
            , address
            , "\r\nX-Forwarded-For: "
            , forwarded
            , "\r\nContent-Type: application/json\r\nContent-Length: "
            , size
            , "\r\nConnection: close\r\n\r\n"
            , body
            ]
      -- The answer is not read; the page has the time to start the test.
      threadDelay 300000
      closeLink link

-- | Sends a plain burglary event of the account over UDP and waits two
-- seconds for the answer.
exchangeOnce :: Int -> ByteString -> IO Received
exchangeOnce port number = do
  opened <- openLink 2 Udp (Endpoint "127.0.0.1" (show port))
  case opened of
    Left _ -> pure Quiet
    Right link -> do
      _ <- sendBytes link (wrap ("\"SIA-DCS\"0001L0#" <> number <> "[#" <> number <> "|NBA1]"))
      receiveFrame link 2 <* closeLink link

-- | What the test given its result put there, if it ran.
withResult :: ((a -> IO ()) -> IO ()) -> IO (Maybe a)
withResult test = do
  result <- newIORef Nothing
  test (writeIORef result . Just)
  readIORef result

-- | The settings of the listener of 'withListener', for a receiver of the
-- library itself.
listenerSettings :: Settings
listenerSettings =
  defaultSettings
    { accountKeys =
        Map.fromList
          [ (account', [key | (_, text) <- take 3 keyring, Right key <- [parseKey text]])
          | Just account' <- [makeHexNumber "1234"]
          ]
    , plainAccounts = Set.fromList (maybeToList (makeHexNumber "1234"))
    }

-- | Whether the condition held within the number of tries, 0.1 second apart.
waitUntil :: IO Bool -> Int -> IO Bool
waitUntil condition tries = do
  held <- condition
  if held || tries <= 0 then pure held else threadDelay 100000 >> waitUntil condition (tries - 1)

dc09 :: [(Text, Text)] -> [String] -> IO (ExitCode, [Text], [Text])
dc09 keys' = dc09With (keys', Map.empty)

dc09With ::
  ([(Text, Text)], Map.Map FilePath ByteString) -> [String] -> IO (ExitCode, [Text], [Text])
dc09With (keys', files) arguments = do
  (environment, out, err, _) <- program keys' files
  code <- run environment arguments
  (,,) code <$> readIORef out <*> readIORef err

inputs :: [(FilePath, ByteString)] -> ([(Text, Text)], Map.Map FilePath ByteString)
inputs files = ([], Map.fromList files)

-- | The program with its output collected, files in memory and a keychain
-- of the keys given, by name and in text form; the arguments of every
-- call of security are collected too.
program ::
  [(Text, Text)] ->
  Map.Map FilePath ByteString ->
  IO (Environment, IORef [Text], IORef [Text], IORef [Text])
program keys' files = do
  out <- newIORef []
  err <- newIORef []
  calls <- newIORef []
  system <- systemEnvironment
  let append ref line = atomicModifyIORef' ref (\lines' -> (lines' <> Text.lines line, ()))
      record arguments = append calls (Text.unwords (fmap Text.pack arguments))
      stored arguments = case dropWhile (/= "-a") arguments of
        _ : name : _ -> lookup (Text.pack name) keys'
        _ -> Nothing
      security =
        Security
          { capture = \arguments -> do
              record arguments
              pure
                (maybe (ExitFailure 44, "") (\key' -> (ExitSuccess, encodeUtf8 key' <> "\n")) (stored arguments))
          , prompt = \arguments -> record arguments >> pure ExitSuccess
          }
      environment =
        system
          { say = append out
          , complain = append err
          , colourAllowed = pure False
          , keys = keychainKeys MacOS security (const (pure Nothing))
          , readInput = \path -> pure (maybe (Left "no such file") Right (Map.lookup path files))
          }
  pure (environment, out, err, calls)

mentions :: [Text] -> [Text] -> Bool
mentions words' lines' = all (`Text.isInfixOf` Text.unlines lines') words'

-- | Keys by name, in the form a user stores them.
keyring :: [(Text, Text)]
keyring =
  [ ("k128", textKey)
  , ("k192", Text.replicate 48 "B")
  , ("k256", Text.replicate 64 "C")
  , ("panel", textKey)
  ]

textKey :: Text
textKey = "text:dc09-test-key-42"

-- | The keys of 'keyring' in the forms a leak would show them.
secrets :: [Text]
secrets =
  [ "DC09-TEST-KEY-42"
  , "646330392D746573742D6B65792D3432"
  , Text.replicate 48 "B"
  , Text.replicate 64 "C"
  ]

plainCounted :: ByteString
plainCounted = "\"SIA-DCS\"0002R1L232#78919[#78919|NFA129][M00:0A:3C]_14:12:04,09-25-2026"

plainFrame :: ByteString
plainFrame = wrap plainCounted

plainChecksum :: Text
plainChecksum = decodeLatin1 (showHex 4 (toInteger (checksum plainCounted)))

-- | An encrypted test event for the account 1234 with the key of 128 bits.
encryptedFrame :: ByteString
encryptedFrame = case parseKey textKey of
  Right key' ->
    wrap
      ( "\"*SIA-DCS\"0001L0#1234["
          <> fromMaybe "" (seal key' (ByteString.replicate 16 1) "#1234|NRP]_12:00:00,01-01-2026")
      )
  Left _ -> ""

nullFrame :: ByteString
nullFrame = wrap "\"NULL\"0000L0#1234[]"
