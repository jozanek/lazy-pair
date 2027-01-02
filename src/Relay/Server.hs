-- | Connects the relay to the network with WebSockets.
module Relay.Server
  ( listenOn
  , serve
  , serveWith
  , Times (..)
  , normalTimes
  ) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.Async (race_)
import Control.Exception
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (toLower)
import Data.Foldable (for_)
import Data.IORef
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTime)
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv)
import Network.Socket.ByteString.Lazy (sendAll)
import Network.WebSockets qualified as WS
import Network.WebSockets.Connection qualified as WS (PendingConnection (..))
import Network.WebSockets.Stream (Stream, makeStream)
import Nostr.Message (writeMessage)
import Relay.Hub
import Relay.Info
import Relay.Stream
import Relay.Visitors

-- | How long the relay waits before it ends a connection, in seconds.
data Times = Times
  { request :: !Double -- for the whole first request
  , ping :: !Double -- between two pings. This does not end a connection.
  , silence :: !Double -- for any sign of the client. It is long, because a slow phone reads a ping late.
  , sending :: !Double -- until the client takes one message, or a few small ones
  , answer :: !Double -- until the client takes one complete answer with stored events
  }

normalTimes :: Times
normalTimes = Times {request = 10, ping = 50, silence = 300, sending = 120, answer = 600}

-- | Listens only on this computer. Other computers can only connect through a proxy that runs here.
listenOn :: Int -> IO Socket
listenOn port = bracketOnError (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \listening -> do
  Socket.setSocketOption listening Socket.ReuseAddr 1
  Socket.setSocketOption listening Socket.NoDelay 1
  Socket.bind listening (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
  -- So many new connections can wait until the relay accepts them. The system can have a lower limit.
  -- With the 5 of @makeListenSocket@, some clients failed when 400 came at once.
  Socket.listen listening 1024
  pure listening

-- | Accepts connections until the program stops.
--
-- @websockets@ has a server too, but it keeps some memory for each connection that ever came,
-- and one failed 'Socket.accept' ends it.
serve :: Relay -> Socket -> IO a
serve = serveWith normalTimes

-- | Only the tests use other times, so that they do not have to wait.
serveWith :: Times -> Relay -> Socket -> IO a
serveWith times relay listening = do
  visitors <- newVisitors getMonotonicTime
  forever $ do
    accepted <- try (Socket.accept listening)
    case accepted of
      Right (socket, peer) -> void (forkFinally (handleConnection times visitors relay page socket peer) (finish socket))
      Left problem -> do
        -- For example: the system has no more file handles. Wait until some connections end.
        report relay (problem :: IOException)
        threadDelay 100000
  where
    page = Lazy.toStrict (infoPage relay.config maxMessage)
    finish socket result = do
      Socket.close socket
      either (reportUnexpected relay) pure result

handleConnection :: Times -> Visitors -> Relay -> ByteString -> Socket -> Socket.SockAddr -> IO ()
handleConnection times visitors relay page socket peer = do
  finishedSends <- newIORef 0
  stream <- openStream times finishedSends socket
  pending <- within times.request (readRequest (recv socket 4096)) >>= readPending stream
  -- A request for the info page does not count as a connection, because it ends at once.
  if asksForInfo (WS.pendingRequest pending)
    then within times.sending (WS.rejectRequestWith pending (withPage page))
    else do
      source <- findSource peer (WS.requestHeaders (WS.pendingRequest pending))
      bracket (enter visitors source) (mapM_ (const (leave visitors source))) $ \entered -> case entered of
        Nothing -> WS.rejectRequestWith pending WS.defaultRejectRequest {WS.rejectCode = 429, WS.rejectMessage = "Too Many Connections"}
        Just eventTimes -> bracket (connect relay eventTimes) (disconnect relay) $ \client ->
          WS.acceptRequest pending >>= talk times finishedSends relay client

talk :: Times -> IORef Int -> Relay -> Client -> WS.Connection -> IO ()
talk times finishedSends relay client connection =
  -- The first one that ends also stops the others.
  receiving `race_` sending `race_` pinging `race_` waitUntilTooSlow times.answer client
  where
    receiving = forever (WS.receiveData connection >>= receive relay client)
    sending = forever $ do
      messages <- map writeMessage <$> nextMessages client
      for_ (inSteps messages) $ \step -> do
        within times.sending (WS.sendTextDatas connection step)
        modifyIORef' finishedSends (+ 1)
    pinging = forever $ do
      threadDelay (inMicroseconds times.ping)
      within times.sending (WS.sendPing connection Lazy.empty)
    -- Together, small messages need half the time. But each big one gets its own time, for clients with a slow network.
    inSteps messages
      | sum (map Lazy.length messages) <= 64 * 1024 = [messages]
      | otherwise = map pure messages

-- | The bytes from and to the client, after its first request.
openStream :: Times -> IORef Int -> Socket -> IO Stream
openStream times finishedSends socket = do
  receiveNext <- limitParts (unlessSilent times.silence finishedSends (recv socket 8192))
  makeStream ((\bytes -> if B.null bytes then Nothing else Just bytes) <$> receiveNext) (mapM_ (sendAll socket))

-- | The library reads the request from its own stream, which has nothing else. If not, it could take bytes for a part
-- of the request that 'limitParts' takes for a part of a message.
readPending :: Stream -> ByteString -> IO WS.PendingConnection
readPending stream bytes = do
  unread <- newIORef (Just bytes)
  onlyRequest <- makeStream (atomicModifyIORef' unread (Nothing,)) (const (pure ()))
  pending <- WS.makePendingConnectionFromStream onlyRequest options
  pure pending {WS.pendingStream = stream}

-- | Behind a proxy, all connections come from this computer. The proxy must write the real address into a header.
-- A client can send this header too, and then the proxy adds the real address at the end. So only the last one counts.
-- Nobody can connect from outside without the proxy, see 'listenOn'. But the relay cannot see if the proxy wrote the
-- header. If the proxy only passes it on, a client can invent an address.
findSource :: Socket.SockAddr -> WS.Headers -> IO Source
findSource peer headers = do
  forwarded <- case [value | ("X-Forwarded-For", value) <- headers] of
    [] -> pure Nothing
    values -> readSource (B8.strip (B8.takeWhileEnd (/= ',') (last values)))
  pure (fromMaybe (fromMaybe (IPv4 0) (sourceOf peer)) forwarded)

-- | A client gets the info page from the same address, if it names this type (NIP-11).
asksForInfo :: WS.RequestHead -> Bool
asksForInfo request = or [infoType `B8.isInfixOf` B8.map toLower value | ("Accept", value) <- WS.requestHeaders request]

infoType :: ByteString
infoType = "application/nostr+json"

-- | For the library, each answer without a WebSocket is a "reject", also a good one.
--
-- With the @Access-Control@ headers, a web app from any address can read the page. The library knows only @GET@.
-- So a browser that asks for permission first, with @OPTIONS@, gets no answer. It does not ask if @Accept@ is the
-- only header that the web app sets.
withPage :: ByteString -> WS.RejectRequest
withPage page =
  WS.defaultRejectRequest
    { WS.rejectCode = 200
    , WS.rejectMessage = "OK"
    , WS.rejectHeaders =
        [ ("Content-Type", infoType)
        , ("Content-Length", B8.pack (show (B8.length page)))
        , ("Connection", "close")
        , ("Access-Control-Allow-Origin", "*")
        , ("Access-Control-Allow-Headers", "*")
        , ("Access-Control-Allow-Methods", "GET")
        ]
    , WS.rejectBody = page
    }

-- | Without these limits, a client could fill the memory with one endless message.
options :: WS.ConnectionOptions
options =
  WS.defaultConnectionOptions
    { WS.connectionFramePayloadSizeLimit = WS.SizeLimit (fromIntegral maxMessage)
    , WS.connectionMessageDataSizeLimit = WS.SizeLimit (fromIntegral maxMessage)
    }

-- | In bytes. A bigger message ends the connection. Real lists and articles can have about 300 KiB.
maxMessage :: Int
maxMessage = 512 * 1024

-- | It is normal that a client goes away or sends something that is not a WebSocket message.
reportUnexpected :: Relay -> SomeException -> IO ()
reportUnexpected relay problem
  | Just (_ :: WS.ConnectionException) <- fromException problem = pure ()
  | Just (_ :: WS.HandshakeException) <- fromException problem = pure ()
  | Just (_ :: IOException) <- fromException problem = pure ()
  | otherwise = report relay problem
