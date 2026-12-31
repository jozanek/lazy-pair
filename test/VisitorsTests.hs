module VisitorsTests (visitorsTests) where

import Check
import Control.Concurrent.STM (atomically, readTVarIO, writeTVar)
import Control.Monad (forM_, replicateM)
import Data.IORef
import Data.Maybe (isJust)
import Relay.Visitors

visitorsTests :: IO (String, [Test])
visitorsTests = (,) "The sources of connections" . concat <$> sequence [readsAddresses, countsConnections, forgetsOldVisitors]

readsAddresses :: IO [Test]
readsAddresses = do
  same <- mapM readSource ["192.0.2.1", "::ffff:192.0.2.1", "::ffff:c000:201"]
  networks <- mapM readSource ["2001:db8:1:2::1", "2001:db8:1:2:ffff::", "2001:db8:1:3::1"]
  wrong <- mapM readSource ["", "unknown", "localhost", "example.com", "192.0.2.1:80", "192.0.2.256", "2001:db8::1::"]
  pure
    [ equal "an IPv4 address, also in the form of IPv6" same (replicate 3 (Just (IPv4 0xc0000201)))
    , equal "an IPv6 address counts with its network" networks (map (Just . IPv6 0x20010db8) [0x10002, 0x10002, 0x10003])
    , equal "a text without an address, also a name" wrong (map (const Nothing) wrong)
    ]

countsConnections :: IO [Test]
countsConnections = do
  visitors <- newVisitors (pure 0)
  accepted <- replicateM (maxConnections + 1) (enter visitors one)
  other <- enter visitors two
  leave visitors one
  again <- replicateM 2 (enter visitors one)
  pure
    [ equal "20 connections are fine, one more is not" (map isJust accepted) (replicate maxConnections True ++ [False])
    , check "another source has its own number" (isJust other)
    , equal "a refused connection does not count, and one that is gone makes room for one" (map isJust again) [True, False]
    ]

forgetsOldVisitors :: IO [Test]
forgetsOldVisitors = do
  time <- newIORef 1000
  visitors <- newVisitors (readIORef time)
  -- Some visitors come and go. Each second one of them sends an event.
  forM_ [1 .. 100] $ \n -> do
    Just times <- enter visitors (IPv4 n)
    if even n then atomically (writeTVar times [1000]) else pure ()
    leave visitors (IPv4 n)
  leftAtOnce <- knownSources visitors
  Just _ <- enter visitors one
  Just early <- enter visitors (IPv4 2) <* writeIORef time 1059
  earlyTimes <- readTVarIO early
  leave visitors (IPv4 2)
  writeIORef time 1060
  Just late <- enter visitors (IPv4 2)
  lateTimes <- readTVarIO late
  leftLater <- knownSources visitors
  pure
    [ equal "a visitor without events is forgotten at once" leftAtOnce 50
    , equal "the events of a source count for a minute, also without a connection" (earlyTimes, lateTimes) ([1000], [])
    , equal "after a minute, only the sources with a connection are left" leftLater 2
    ]

one, two :: Source
one = IPv4 1
two = IPv4 2
