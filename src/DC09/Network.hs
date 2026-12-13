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

import Control.Concurrent (forkFinally, forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception
  ( IOException
  , SomeException
  , bracket
  , bracketOnError
  , finally
  , throwIO
  , try
  )
import Control.Monad (forever, unless, void, when)
import DC09.Stream (splitFrames)
import DC09.Transport (Endpoint (..), Protocol (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef, writeIORef)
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
  , connection :: IORef (Maybe Open)
  , pending :: IORef ByteString
  }

-- | An open socket and what its reader has received (see 'reading').
data Open = Open Socket (MVar (Maybe ByteString))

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
    Right socket' -> do
      open <- opening protocol' socket'
      Right
        <$> (Link protocol' endpoint' patience' <$> newIORef (Just open) <*> newIORef ByteString.empty)

opening :: Protocol -> Socket -> IO Open
opening protocol' socket' = Open socket' <$> reading (protocol' == Tcp) socket'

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
          result <- background (connect socket' (addrAddress address))
          connected <- timeout (micro (realToFrac left)) (takeMVar result)
          case connected of
            -- Closing the socket ends the call left waiting.
            Nothing -> close socket' >> pure Nothing
            Just (Left failure) -> throwIO failure
            Just (Right ()) -> pure (Just socket')
      case attempt of
        Right (Just socket') -> pure (Right socket')
        Right Nothing -> first deadline rest
        Left failure -> if null rest then pure (Left ("no connection: " <> describe failure)) else first deadline rest

-- | Sends the bytes; a TCP connection the receiver closed is opened again.
sendBytes :: Link -> ByteString -> IO (Either Text ())
sendBytes link bytes = do
  current <- readIORef (connection link)
  opened <- maybe reopened (pure . Right) current
  case opened of
    Left why -> pure (Left why)
    Right open@(Open socket' _) -> do
      writeIORef (connection link) (Just open)
      sent <- try (sendAll socket' bytes)
      case sent of
        Right () -> pure (Right ())
        Left failure -> forget link >> pure (Left ("cannot send: " <> describe failure))
  where
    reopened =
      connectTo (patience link) (protocol link) (endpoint link) >>= traverse (opening (protocol link))

-- | The next frame from the receiver within the time: over UDP one
-- datagram, over TCP the bytes up to the end of a frame (RCV-11).
receiveFrame :: Link -> NominalDiffTime -> IO Received
receiveFrame link limit = do
  deadline <- (+ realToFrac limit) <$> getMonotonicTime
  current <- readIORef (connection link)
  case current of
    Nothing -> pure Closed
    Just (Open _ received) -> case protocol link of
      Udp -> maybe Quiet (maybe Closed Got) <$> timeout (micro limit) (takeMVar received)
      Tcp -> stream received deadline
  where
    stream received deadline = do
      kept <- readIORef (pending link)
      case splitFrames kept of
        (frame : others, rest) -> writeIORef (pending link) (mconcat others <> rest) >> pure (Got frame)
        ([], rest) -> do
          writeIORef (pending link) rest
          now <- getMonotonicTime
          if now >= deadline
            then pure Quiet
            else do
              got <- timeout (micro (realToFrac (deadline - now))) (takeMVar received)
              case got of
                Nothing -> pure Quiet
                Just Nothing -> forget link >> pure Closed
                Just (Just bytes) -> writeIORef (pending link) (rest <> bytes) >> stream received deadline

closeLink :: Link -> IO ()
closeLink = forget

forget :: Link -> IO ()
forget link = do
  current <- readIORef (connection link)
  traverse_ (\(Open socket' _) -> close socket') current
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
    Right (tcp, udp) -> do
      stopped <- newIORef False
      Right
        <$> ( (ready >> waiting stopped tcp udp)
                `finally` (atomicWriteIORef stopped True >> close tcp >> close udp)
            )
  where
    -- The sockets are read by threads of their own, and this one waits
    -- for the end of the thread that accepts connections (see 'reading'):
    -- when 'serve' is stopped, closing the sockets ends both threads.
    waiting stopped tcp udp = do
      _ <- forkIO (datagrams stopped udp)
      ended <- background (connections tcp)
      takeMVar ended >>= either throwIO pure
    bound kind = bracketOnError (socket AF_INET kind defaultProtocol) close $ \socket' -> do
      setSocketOption socket' ReuseAddr 1
      bind socket' (SockAddrInet (fromIntegral port') everyAddress)
      when (kind == Stream) (listen socket' 64)
      pure socket'
    connections tcp = forever $ do
      (client, peer) <- accept tcp
      void (forkFinally (talk client (Text.pack (show peer))) (const (close client)))
    talk client peer = do
      received <- reading True client
      conversation client received peer ByteString.empty
    conversation client received peer kept = do
      got <- timeout (micro idle) (takeMVar received)
      case got of
        Just (Just bytes) -> do
          let (frames, rest) = splitFrames (kept <> bytes)
          traverse_ (answerWith (sendAll client) Tcp peer) frames
          conversation client received peer rest
        _ -> pure ()
    datagrams stopped udp = do
      got <- try (recvFrom udp 65536)
      case got of
        Right (bytes, peer) -> do
          answerWith
            (\answer -> void (try (sendAllTo udp answer peer) :: IO (Either IOException ())))
            Udp
            (Text.pack (show peer))
            bytes
          datagrams stopped udp
        Left (_ :: IOException) -> readIORef stopped >>= \done -> unless done (datagrams stopped udp)
    answerWith reply protocol' peer frame = do
      answered <- try (handler protocol' peer frame)
      case answered of
        Right answer -> traverse_ reply answer
        Left (_ :: SomeException) -> pure ()

-- | Reads the socket in a thread of its own and hands over each piece:
-- 'Nothing' at the end of a TCP stream, or on an error, after which a UDP
-- socket is read on. On Windows sockets block, and a thread inside a
-- socket call takes an exception only when the call returns, so neither
-- 'timeout' nor 'killThread' could end a wait on the socket itself; a wait
-- on the 'MVar' they can. The reader holds at most one piece: it goes on
-- when the piece is taken.
reading :: Bool -> Socket -> IO (MVar (Maybe ByteString))
reading stream' socket' = do
  received <- newEmptyMVar
  let next = do
        got <- try (recv socket' (if stream' then 4096 else 65536))
        case got :: Either IOException ByteString of
          Right bytes | not (stream' && ByteString.null bytes) -> putMVar received (Just bytes) >> next
          _ -> putMVar received Nothing >> unless stream' next
  _ <- forkIO next
  pure received

-- | Runs a socket call in a thread of its own and puts its result in the
-- 'MVar', for the reason given at 'reading'.
background :: IO a -> IO (MVar (Either SomeException a))
background call = do
  result <- newEmptyMVar
  _ <- forkIO (try call >>= putMVar result)
  pure result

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
