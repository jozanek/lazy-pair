-- | The bytes from a client, before the library @websockets@ reads them. The library has no limit for the size of
-- the first request, nor for the number of parts of a message, nor for the time. So the relay has its own limits here.
module Relay.Stream
  ( within
  , unlessSilent
  , inMicroseconds
  , readRequest
  , maxRequest
  , limitParts
  , maxParts
  ) where

import Control.Exception (throwIO)
import Data.Bits (testBit, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.IORef
import Network.WebSockets (ConnectionException (..))
import System.Timeout (timeout)

-- | Ends the connection if the action needs more seconds than this.
within :: Double -> IO a -> IO a
within seconds action = timeout (inMicroseconds seconds) action >>= maybe (throwIO ConnectionClosed) pure

-- | @unlessSilent seconds finishedSends receive@ ends the connection if nothing comes from the client in this time.
-- A client that is still there answers each ping. The time runs only while the relay waits for bytes. So it does not
-- run while a request of the client waits for its place.
--
-- A slow client reads a ping only after all messages before it. So each finished send is a sign of life too.
unlessSilent :: Double -> IORef Int -> IO a -> IO a
unlessSilent seconds finishedSends receive = go
  where
    go = do
      before <- readIORef finishedSends
      received <- timeout (inMicroseconds seconds) receive
      after <- readIORef finishedSends
      case received of
        Just bytes -> pure bytes
        Nothing -> if after /= before then go else throwIO ConnectionClosed

inMicroseconds :: Double -> Int
inMicroseconds seconds = round (seconds * 1000000)

-- | The first request of a client has at most this many bytes. Browsers send about 500, and cookies can add some KB.
maxRequest :: Int
maxRequest = 16 * 1024

-- | @readRequest receive@ returns the first request of a client, from the first byte to the empty line at its end.
-- A client must wait for the answer before it sends more, so nothing can follow in the same bytes.
readRequest :: IO ByteString -> IO ByteString
readRequest receive = go ""
  where
    go before = receive >>= \bytes -> check bytes (before <> bytes)
    check new request
      | B.null new || B.length request > maxRequest = throwIO ConnectionClosed
      | "\r\n\r\n" `B.isSuffixOf` request = pure request
      | otherwise = go request

-- | A client can send one message in at most this many parts. Without this limit, a message could have empty parts
-- without an end. Each one needs memory, but the size of the message stays the same.
maxParts :: Int
maxParts = 1000

-- | @limitParts receive@ returns the same bytes as @receive@, but it ends the connection of a client that sends
-- a message in too many parts.
limitParts :: IO ByteString -> IO (IO ByteString)
limitParts receive = do
  position <- newIORef (Position "" 0 0)
  pure $ do
    bytes <- receive
    after <- (`follow` bytes) <$> readIORef position
    if after.parts > maxParts then throwIO ConnectionClosed else bytes <$ (writeIORef position $! after)

-- | Where the relay is in the bytes of a client. A client sends frames, and each frame has a part of a message,
-- a whole message, or a ping or something similar.
data Position = Position
  { begin :: !ByteString -- of the next frame, until its size is known
  , left :: !Int -- so many bytes of this frame are still to come
  , parts :: !Int -- of the message that is not complete yet
  }

follow :: Position -> ByteString -> Position
follow position bytes
  | B.null bytes || position.parts > maxParts = position
  | position.left > 0 =
      follow position {left = max 0 (position.left - B.length bytes)} (B.drop position.left bytes)
  | otherwise = follow (maybe position {begin} (\left -> Position "" left (countPart begin)) (sizeAfter begin)) (B.drop 1 bytes)
  where
    begin = position.begin <> B.take 1 bytes
    countPart frame
      | B.head frame .&. 0x0f >= 8 = position.parts -- a ping, for example. It can come between two parts.
      | testBit (B.head frame) 7 = 0 -- the last part
      | otherwise = position.parts + 1

-- | How many bytes of the frame come after these first ones, if they are enough to know it (RFC 6455, 5.2).
sizeAfter :: ByteString -> Maybe Int
sizeAfter begin
  | B.length begin < 2 || B.length begin < 2 + more = Nothing
  -- The library reads a size below zero as an empty frame.
  | otherwise = Just (mask + max 0 size)
  where
    second = B.index begin 1
    short = fromIntegral (second .&. 0x7f)
    more = case short of
      126 -> 2
      127 -> 8
      _ -> 0
    size
      | more == 0 = short
      | otherwise = B.foldl' (\number byte -> number * 256 + fromIntegral byte) 0 (B.drop 2 begin)
    mask = if testBit second 7 then 4 else 0
