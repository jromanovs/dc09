{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | TCP and UDP sockets (SPECIFICATION.md, RCV-11, TX-06; decision 0003).
-- The only module that knows the network library.
module DC09.Network
  ( Link
  , openLink
  , sendBytes
  , receiveFrame
  , Received (..)
  , closeLink
  , serve
  , freePort
  ) where

import Control.Concurrent (forkFinally, forkIO, killThread)
import Control.Exception (IOException, SomeException, bracket, bracketOnError, finally, try)
import Control.Monad (forever, void, when)
import DC09.Stream (splitFrames)
import DC09.Transport (Endpoint (..), Protocol (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import GHC.Clock (getMonotonicTime)
import Network.Socket
  ( AddrInfo (..)
  , Family (..)
  , HostAddress
  , SockAddr (..)
  , Socket
  , SocketOption (..)
  , SocketType (..)
  , accept
  , bind
  , close
  , connect
  , defaultHints
  , defaultProtocol
  , getAddrInfo
  , listen
  , openSocket
  , setSocketOption
  , socket
  , socketPort
  )
import Network.Socket.ByteString (recv, recvFrom, sendAll, sendAllTo)
import System.Timeout (timeout)

-- | A connection to a receiver over TCP, or a UDP socket that sends from
-- the port it waits on (TX-06). A TCP connection closed by the receiver
-- is opened again for the next frame, within the same time as the first.
data Link = Link
  { protocol :: Protocol
  , endpoint :: Endpoint
  , patience :: NominalDiffTime
  -- ^ How long a connection may take to open.
  , connection :: IORef (Maybe Socket)
  , pending :: IORef ByteString
  }

data Received = Got ByteString | Quiet | Closed
  deriving (Eq, Show)

-- | Opens the link now, so that a receiver that cannot be reached is
-- reported before anything is sent; the connection must open within the
-- time given, which counts against the timeout of the command (CLI-05).
openLink :: NominalDiffTime -> Protocol -> Endpoint -> IO (Either Text Link)
openLink patience' protocol' endpoint' = do
  opened <- connectTo patience' protocol' endpoint'
  case opened of
    Left why -> pure (Left why)
    Right socket' ->
      Right
        <$> (Link protocol' endpoint' patience' <$> newIORef (Just socket') <*> newIORef ByteString.empty)

connectTo :: NominalDiffTime -> Protocol -> Endpoint -> IO (Either Text Socket)
connectTo patience' protocol' (Endpoint host' port') = do
  deadline <- (+ realToFrac patience') <$> getMonotonicTime
  resolved <- try (getAddrInfo (Just hints) (Just host') (Just port'))
  case resolved of
    Left failure -> pure (Left ("cannot resolve " <> Text.pack host' <> ": " <> describe failure))
    Right addresses -> first deadline addresses
  where
    hints = defaultHints {addrSocketType = if protocol' == Tcp then Stream else Datagram}
    first _ [] = pure (Left ("no connection to " <> Text.pack host' <> " port " <> Text.pack port'))
    first deadline (address : rest) = do
      left <- (deadline -) <$> getMonotonicTime
      attempt <-
        try $ bracketOnError (openSocket address) close $ \socket' -> do
          connected <- timeout (micro (realToFrac left)) (connect socket' (addrAddress address))
          maybe (close socket' >> pure Nothing) (const (pure (Just socket'))) connected
      case attempt of
        Right (Just socket') -> pure (Right socket')
        Right Nothing -> first deadline rest
        Left failure -> if null rest then pure (Left ("no connection: " <> describe failure)) else first deadline rest

-- | Sends the bytes; a TCP connection the receiver closed is opened again.
sendBytes :: Link -> ByteString -> IO (Either Text ())
sendBytes link bytes = do
  current <- readIORef (connection link)
  socket' <- maybe (connectTo (patience link) (protocol link) (endpoint link)) (pure . Right) current
  case socket' of
    Left why -> pure (Left why)
    Right open -> do
      writeIORef (connection link) (Just open)
      sent <- try (sendAll open bytes)
      case sent of
        Right () -> pure (Right ())
        Left failure -> forget link >> pure (Left ("cannot send: " <> describe failure))

-- | The next frame from the receiver within the time: over UDP one
-- datagram, over TCP the bytes up to the end of a frame (RCV-11).
receiveFrame :: Link -> NominalDiffTime -> IO Received
receiveFrame link limit = do
  deadline <- (+ realToFrac limit) <$> getMonotonicTime
  current <- readIORef (connection link)
  case current of
    Nothing -> pure Closed
    Just socket' -> case protocol link of
      Udp -> do
        got <- try (timeout (micro limit) (recv socket' 65536))
        pure $ case got of
          Right (Just bytes) -> Got bytes
          Right Nothing -> Quiet
          Left (_ :: IOException) -> Closed
      Tcp -> stream socket' deadline
  where
    stream socket' deadline = do
      kept <- readIORef (pending link)
      case splitFrames kept of
        (frame : others, rest) -> writeIORef (pending link) (mconcat others <> rest) >> pure (Got frame)
        ([], rest) -> do
          writeIORef (pending link) rest
          now <- getMonotonicTime
          if now >= deadline
            then pure Quiet
            else do
              got <- try (timeout (micro (realToFrac (deadline - now))) (recv socket' 4096))
              case got of
                Right Nothing -> pure Quiet
                Right (Just bytes)
                  | ByteString.null bytes -> forget link >> pure Closed
                  | otherwise -> writeIORef (pending link) (rest <> bytes) >> stream socket' deadline
                Left (_ :: IOException) -> forget link >> pure Closed

closeLink :: Link -> IO ()
closeLink = forget

forget :: Link -> IO ()
forget link = do
  current <- readIORef (connection link)
  traverse_ close current
  writeIORef (connection link) Nothing
  writeIORef (pending link) ByteString.empty

-- | Waits on TCP and UDP on the port of every IPv4 address, calls the
-- handler with each frame and sends its answer. A TCP connection stays
-- open for further frames and is closed after the idle time (RCV-11).
-- 'Left' when a port cannot be opened.
serve ::
  Int ->
  NominalDiffTime ->
  IO () ->
  (Protocol -> Text -> ByteString -> IO (Maybe ByteString)) ->
  IO (Either Text ())
serve port' idle ready handler = do
  opened <- try ((,) <$> bound Stream <*> bound Datagram)
  case opened of
    Left failure -> pure (Left ("cannot open port " <> Text.pack (show port') <> ": " <> describe failure))
    Right (tcp, udp) ->
      Right
        <$> ( (ready >> bracket (forkIO (datagrams udp)) killThread (const (connections tcp)))
                `finally` (close tcp >> close udp)
            )
  where
    bound kind = bracketOnError (socket AF_INET kind defaultProtocol) close $ \socket' -> do
      setSocketOption socket' ReuseAddr 1
      bind socket' (SockAddrInet (fromIntegral port') everyAddress)
      when (kind == Stream) (listen socket' 64)
      pure socket'
    connections tcp = forever $ do
      (client, peer) <- accept tcp
      void
        (forkFinally (conversation client (Text.pack (show peer)) ByteString.empty) (const (close client)))
    conversation client peer kept = do
      got <- try (timeout (micro idle) (recv client 4096))
      case got :: Either IOException (Maybe ByteString) of
        Right (Just bytes) | not (ByteString.null bytes) -> do
          let (frames, rest) = splitFrames (kept <> bytes)
          traverse_ (answerWith (sendAll client) Tcp peer) frames
          conversation client peer rest
        _ -> pure ()
    datagrams udp = forever $ do
      got <- try (recvFrom udp 65536)
      case got of
        Right (bytes, peer) ->
          answerWith
            (\answer -> void (try (sendAllTo udp answer peer) :: IO (Either IOException ())))
            Udp
            (Text.pack (show peer))
            bytes
        Left (_ :: IOException) -> pure ()
    answerWith reply protocol' peer frame = do
      answered <- try (handler protocol' peer frame)
      case answered of
        Right answer -> traverse_ reply answer
        Left (_ :: SomeException) -> pure ()

-- | A TCP port that nothing listens on now.
freePort :: IO Int
freePort = bracket (socket AF_INET Stream defaultProtocol) close $ \socket' -> do
  bind socket' (SockAddrInet 0 everyAddress)
  fromIntegral <$> socketPort socket'

-- | The IPv4 address 0.0.0.0: every address of the machine.
everyAddress :: HostAddress
everyAddress = 0

micro :: NominalDiffTime -> Int
micro limit = max 0 (round (limit * 1000000))

describe :: IOException -> Text
describe = Text.pack . show
