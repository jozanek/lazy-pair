-- | Connects the relay to the network with WebSockets.
module Relay.Server (serve) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.Async (race_)
import Control.Exception
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (toLower)
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.WebSockets qualified as WS
import Nostr.Message (writeMessage)
import Relay.Hub
import Relay.Info

-- | Accepts connections until the program stops.
--
-- @websockets@ has a server too, but it keeps some memory for each connection that ever came,
-- and one failed 'Socket.accept' ends it.
serve :: Relay -> Socket -> IO a
serve relay listening = forever $ do
  accepted <- try (Socket.accept listening)
  case accepted of
    Right (socket, _) -> void (forkFinally (handleConnection relay page socket) (finish socket))
    Left problem -> do
      -- For example: the system has no more file handles. Wait until some connections end.
      report relay (problem :: IOException)
      threadDelay 100000
  where
    page = Lazy.toStrict (infoPage relay.config maxMessage)
    finish socket result = do
      Socket.close socket
      either (reportUnexpected relay) pure result

handleConnection :: Relay -> ByteString -> Socket -> IO ()
handleConnection relay page socket = do
  pending <- WS.makePendingConnection socket options
  if asksForInfo (WS.pendingRequest pending)
    then WS.rejectRequestWith pending (withPage page)
    else WS.acceptRequest pending >>= talk relay

talk :: Relay -> WS.Connection -> IO ()
talk relay connection =
  bracket (connect relay) (disconnect relay) $ \client -> do
    let receiving = forever (WS.receiveData connection >>= receive relay client)
        sending = forever (nextMessages client >>= WS.sendTextDatas connection . map writeMessage)
    -- The first one that ends also stops the others.
    receiving `race_` sending `race_` waitUntilTooSlow client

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
