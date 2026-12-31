-- | What the relay remembers about the source of each connection. So a client cannot avoid a limit
-- with more connections, or with a new one.
module Relay.Visitors
  ( Source (..)
  , sourceOf
  , readSource
  , Visitors
  , newVisitors
  , enter
  , leave
  , knownSources
  , maxConnections
  ) where

import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (IOException, try)
import Control.Monad (filterM)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word32)
import Network.Socket

-- | One IPv4 address, or one IPv6 network with 64 bits. A provider normally gives such a whole network to one customer,
-- so a single IPv6 address would be no limit.
data Source
  = IPv4 !Word32
  | IPv6 !Word32 !Word32
  deriving (Eq, Ord, Show)

sourceOf :: SockAddr -> Maybe Source
sourceOf address = case address of
  SockAddrInet _ host -> Just (fromIPv4 (hostAddressToTuple host))
  -- An IPv4 address in the form of IPv6. All of them are in one network, so they must not count together.
  SockAddrInet6 _ _ (0, 0, 0xffff, host) _ -> Just (IPv4 host)
  SockAddrInet6 _ _ (first, second, _, _) _ -> Just (IPv6 first second)
  _ -> Nothing
  where
    fromIPv4 (a, b, c, d) = IPv4 (foldl (\number byte -> number `shiftL` 8 .|. fromIntegral byte) 0 [a, b, c, d])

-- | Reads an address like @192.0.2.1@ or @2001:db8::1@. It never asks the network for a name.
readSource :: ByteString -> IO (Maybe Source)
readSource text = do
  found <- try (getAddrInfo (Just defaultHints {addrFlags = [AI_NUMERICHOST]}) (Just (B8.unpack text)) Nothing)
  pure $ case found of
    Right (info : _) -> sourceOf info.addrAddress
    Right [] -> Nothing
    Left (_ :: IOException) -> Nothing

-- | One source can have this many connections at the same time. It is enough for a family with some devices.
maxConnections :: Int
maxConnections = 20

data Visitors = Visitors
  { clock :: !(IO Double)
  , known :: !(MVar Known)
  }

data Known = Known
  { bySource :: !(Map Source Visitor)
  , cleaned :: !Double -- when the relay last removed old visitors
  }

data Visitor = Visitor
  { connections :: !Int
  , eventTimes :: !(TVar [Double]) -- when its last events came, newest first. All its connections share this.
  }

-- | The clock gives the time in seconds. It must be the clock of the relay, because both use the times of events.
newVisitors :: IO Double -> IO Visitors
newVisitors clock = do
  now <- clock
  known <- newMVar (Known Map.empty now)
  pure Visitors {clock, known}

-- | Counts a new connection. Returns the times of the last events from this source,
-- or 'Nothing' if it has too many connections already.
enter :: Visitors -> Source -> IO (Maybe (TVar [Double]))
enter visitors source = modifyMVar visitors.known $ \before -> do
  now <- visitors.clock
  known <- if now - before.cleaned < 60 then pure before else (`Known` now) <$> withoutOld now before.bySource
  visitor <- maybe (Visitor 0 <$> newTVarIO []) pure (Map.lookup source known.bySource)
  pure $
    if visitor.connections >= maxConnections
      then (known, Nothing)
      else
        ( known {bySource = Map.insert source visitor {connections = visitor.connections + 1} known.bySource}
        , Just visitor.eventTimes
        )

-- | A visitor without a connection stays as long as its events count. If not, it could connect again
-- and send 30 new ones.
withoutOld :: Double -> Map Source Visitor -> IO (Map Source Visitor)
withoutOld now = fmap Map.fromDistinctAscList . filterM (isNeeded . snd) . Map.toAscList
  where
    isNeeded visitor
      | visitor.connections > 0 = pure True
      | otherwise = any (> now - 60) <$> readTVarIO visitor.eventTimes

-- | The number of sources that need memory now.
knownSources :: Visitors -> IO Int
knownSources visitors = Map.size . (.bySource) <$> readMVar visitors.known

leave :: Visitors -> Source -> IO ()
leave visitors source = modifyMVar_ visitors.known $ \known -> do
  bySource <- Map.alterF (maybe (pure Nothing) goOne) source known.bySource
  pure known {bySource}
  where
    goOne visitor = do
      times <- readTVarIO visitor.eventTimes
      pure $
        if visitor.connections <= 1 && null times
          then Nothing
          else Just visitor {connections = visitor.connections - 1}
