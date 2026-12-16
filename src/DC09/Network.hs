{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TupleSections #-}

-- | TCP and UDP sockets (SPECIFICATION.md, RCV-11, TX-06; decision 0003).
-- The only module that knows the network library.
module DC09.Network
  ( Link
  , openLink
  , sendBytes
  , receiveFrame
  , Received (..)
  , closeLink
  , drain
  , serve
  , Limits (..)
  , defaultLimits
  , hostOf
  , freePort
  ) where

import Control.Concurrent (forkFinally, forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception
  ( IOException
  , SomeAsyncException
  , SomeException
  , bracket
  , bracketOnError
  , fromException
  , mask
  , throwIO
  , try
  )
import Control.Monad (unless, void, when)
import DC09.Stream (splitFrames)
import DC09.Transport (Endpoint (..), Protocol (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import GHC.Clock (getMonotonicTime)
import Network.Socket
  ( AddrInfo (..)
  , AddrInfoFlag (..)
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
  , hostAddress6ToTuple
  , hostAddressToTuple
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

-- | Drops what the receiver sent that was not read: over UDP an answer
-- that came after its timeout would otherwise be read as the answer to
-- the next frame (CLI-04).
drain :: Link -> IO ()
drain link = do
  writeIORef (pending link) ByteString.empty
  readIORef (connection link) >>= traverse_ (\(Open _ received) -> dropping received True)
  where
    -- After the last piece, a short wait lets the reader hand over one
    -- that it holds.
    dropping received again =
      tryTakeMVar received >>= \case
        Just _ -> dropping received True
        Nothing -> when again (threadDelay 1000 >> dropping received False)

forget :: Link -> IO ()
forget link = do
  current <- readIORef (connection link)
  traverse_ (\(Open socket' _) -> close socket') current
  writeIORef (connection link) Nothing
  writeIORef (pending link) ByteString.empty

-- | How many TCP connections a receiver keeps open and for how long
-- (RCV-11 to RCV-13). Each has a default here and an option of the
-- command that serves.
data Limits = Limits
  { connections :: Int
  -- ^ Open connections in all.
  , perAddress :: Int
  -- ^ Open connections from one address.
  , idle :: NominalDiffTime
  -- ^ Time without bytes after which a connection is closed.
  , lifetime :: NominalDiffTime
  -- ^ Time after which a connection is closed, whatever it sends.
  }
  deriving (Eq, Show)

-- | 1,000 connections, 20 from one address, 60 seconds idle, 10 minutes in all.
defaultLimits :: Limits
defaultLimits = Limits {connections = 1000, perAddress = 20, idle = 60, lifetime = 600}

-- | Waits on TCP and UDP on the port of every IPv4 address, and of every
-- IPv6 address when the system lets it open those sockets too; calls the
-- handler with each frame, sends the answer it gives and then runs the
-- report it gives. A TCP connection stays open for further frames and is
-- closed after the idle time (RCV-11) or its lifetime (RCV-13); one over
-- the limits is closed at once (RCV-12). 'Left' when a port cannot be
-- opened. A report that fails ends 'serve' with its exception, after the
-- answer was sent (CLI-03); an error of a single connection or datagram
-- does not.
serve ::
  Int ->
  Limits ->
  IO () ->
  (Protocol -> Text -> ByteString -> IO (Maybe ByteString, IO ())) ->
  IO (Either Text ())
serve port' limits ready handler = mask $ \restore -> do
  opened <- try (pair AF_INET)
  case opened of
    Left failure -> pure (Left ("cannot open port " <> Text.pack (show port') <> ": " <> describe failure))
    Right four -> do
      -- A name such as localhost may give a sender the IPv6 address
      -- first; a system without IPv6, or with the port taken there, is
      -- served on IPv4 alone.
      six <- try (pair AF_INET6)
      let sockets = four : either (\(_ :: IOException) -> []) pure six
      stopped <- newIORef False
      clients <- newIORef (0 :: Int, Map.empty)
      ended <- newEmptyMVar
      result <- try (restore (ready >> waiting stopped clients ended sockets))
      -- Closing the sockets ends the threads that read them, the
      -- connections accepted included.
      atomicWriteIORef stopped True
      traverse_ (\(tcp, udp) -> close tcp >> close udp) sockets
      readIORef clients >>= traverse_ (close . fst) . snd
      either throwIO (pure . Right) (result :: Either SomeException ())
  where
    waiting stopped clients ended sockets = do
      for_ sockets $ \(tcp, udp) -> do
        _ <- forkIO (datagrams stopped ended udp)
        forkIO (accepting stopped clients ended tcp)
      takeMVar ended >>= throwIO
    pair family = bracketOnError (bound family Stream) close (\tcp -> (tcp,) <$> bound family Datagram)
    bound family kind = bracketOnError (socket family kind defaultProtocol) close $ \socket' -> do
      setSocketOption socket' ReuseAddr 1
      case family of
        AF_INET6 -> do
          -- IPv6 only, so that the port of the IPv4 socket is not taken twice.
          setSocketOption socket' IPv6Only 1
          -- Every IPv6 address of the machine, as the system writes it.
          everywhere <-
            getAddrInfo
              (Just defaultHints {addrFlags = [AI_PASSIVE], addrFamily = AF_INET6, addrSocketType = kind})
              Nothing
              (Just (show port'))
          case everywhere of
            address : _ -> bind socket' (addrAddress address)
            [] -> ioError (userError "no IPv6 address to wait on")
        _ -> bind socket' (SockAddrInet (fromIntegral port') everyAddress)
      when (kind == Stream) (listen socket' 64)
      pure socket'
    -- An error of accept, such as no descriptor left, is waited out:
    -- connections already open go on, and so does the receiver.
    accepting stopped clients ended tcp = do
      accepted <- try (accept tcp)
      case accepted of
        Left (_ :: IOException) -> do
          done <- readIORef stopped
          unless done (threadDelay 100000 >> accepting stopped clients ended tcp)
        Right (client, peer) -> do
          let host = hostOf peer
          taken <- atomicModifyIORef' clients (admit host client)
          case taken of
            Nothing -> close client -- RCV-12
            Just number -> do
              done <- readIORef stopped
              when done (close client)
              void $
                forkFinally
                  (talk ended client (Text.pack (show peer)))
                  ( const
                      (atomicModifyIORef' clients (\(next, open) -> ((next, Map.delete number open), ())) >> close client)
                  )
          accepting stopped clients ended tcp
    -- A number for the connection, unless it would pass a limit (RCV-12).
    admit host client (next, open)
      | Map.size open >= connections limits = ((next, open), Nothing)
      | length (filter ((== host) . snd) (Map.elems open)) >= perAddress limits = ((next, open), Nothing)
      | otherwise = ((next + 1, Map.insert next (client, host) open), Just next)
    talk ended client peer = do
      received <- reading True client
      void (timeout (micro (lifetime limits)) (conversation ended client received peer ByteString.empty)) -- RCV-13
    conversation ended client received peer kept = do
      got <- timeout (micro (idle limits)) (takeMVar received)
      case got of
        Just (Just bytes) -> do
          let (frames, rest) = splitFrames (kept <> bytes)
          traverse_ (answerWith ended (sendAll client) Tcp peer) frames
          conversation ended client received peer rest
        _ -> pure ()
    datagrams stopped ended udp = do
      got <- try (recvFrom udp 65536)
      case got of
        Right (bytes, peer) -> do
          answerWith
            ended
            (\answer -> void (try (sendAllTo udp answer peer) :: IO (Either IOException ())))
            Udp
            (Text.pack (show peer))
            bytes
          datagrams stopped ended udp
        Left (_ :: IOException) -> readIORef stopped >>= \done -> unless done (datagrams stopped ended udp)
    answerWith ended reply protocol' peer frame = do
      answered <- synchronously (handler protocol' peer frame)
      case answered of
        Right (answer, report) -> do
          traverse_ reply answer
          synchronously report >>= either (void . tryPutMVar ended) pure
        Left _ -> pure ()

-- | The action's exception, unless it is asynchronous, such as 'timeout'
-- or 'killThread' send: those are thrown on, so that the thread ends.
synchronously :: IO a -> IO (Either SomeException a)
synchronously action =
  try action >>= \case
    Left failure | Just asynchronous <- fromException failure -> throwIO (asynchronous :: SomeAsyncException)
    other -> pure other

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

-- | The address of a peer without its port, so that connections from one
-- machine count together (RCV-12).
hostOf :: SockAddr -> Text
hostOf = \case
  SockAddrInet _ address -> Text.pack (show (hostAddressToTuple address))
  SockAddrInet6 _ _ address _ -> Text.pack (show (hostAddress6ToTuple address))
  other -> Text.pack (show other)

-- | The IPv4 address 0.0.0.0: every address of the machine.
everyAddress :: HostAddress
everyAddress = 0

micro :: NominalDiffTime -> Int
micro limit = max 0 (round (limit * 1000000))

describe :: IOException -> Text
describe = Text.pack . show
