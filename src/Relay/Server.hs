-- | Connects the relay to the network with WebSockets.
module Relay.Server (serve) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.Async (race_)
import Control.Exception
import Control.Monad (forever, void)
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.WebSockets qualified as WS
import Nostr.Message (writeMessage)
import Relay.Hub
import System.IO (hPutStrLn, stderr)

-- | Accepts connections until the program stops.
--
-- @websockets@ has a server too, but it keeps some memory for each connection that ever came,
-- and one failed 'Socket.accept' ends it.
serve :: Relay -> Socket -> IO a
serve relay listening = forever $ do
  accepted <- try (Socket.accept listening)
  case accepted of
    Right (socket, _) -> void (forkFinally (handleConnection relay socket) (finish socket))
    Left problem -> do
      -- For example: the system has no more file handles. Wait until some connections end.
      report (problem :: IOException)
      threadDelay 100000
  where
    finish socket result = do
      Socket.close socket
      either reportUnexpected pure result

handleConnection :: Relay -> Socket -> IO ()
handleConnection relay socket = do
  connection <- WS.makePendingConnection socket options >>= WS.acceptRequest
  bracket (connect relay) (disconnect relay) $ \client -> do
    let receiving = forever (WS.receiveData connection >>= receive relay client)
        sending = forever (nextMessages client >>= WS.sendTextDatas connection . map writeMessage)
    -- The first one that ends also stops the others.
    receiving `race_` sending `race_` waitUntilTooSlow client

-- | Without these limits, a client could fill the memory with one endless message.
options :: WS.ConnectionOptions
options =
  WS.defaultConnectionOptions
    { WS.connectionFramePayloadSizeLimit = WS.SizeLimit maxMessage
    , WS.connectionMessageDataSizeLimit = WS.SizeLimit maxMessage
    }
  where
    -- A bigger message ends the connection. Real lists and articles can have about 300 KiB.
    maxMessage = 512 * 1024

-- | It is normal that a client goes away or sends something that is not a WebSocket message.
reportUnexpected :: SomeException -> IO ()
reportUnexpected problem
  | Just (_ :: WS.ConnectionException) <- fromException problem = pure ()
  | Just (_ :: WS.HandshakeException) <- fromException problem = pure ()
  | Just (_ :: IOException) <- fromException problem = pure ()
  | otherwise = report problem

report :: Exception e => e -> IO ()
report = hPutStrLn stderr . ("Problem: " ++) . displayException
