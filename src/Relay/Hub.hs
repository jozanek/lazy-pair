-- | The running relay without its network: the store, the clients, and what each client asked for.
module Relay.Hub
  ( Relay (config)
  , newRelay
  , newRelayWith
  , maxSubscriptions
  , maxStored
  , Client
  , connect
  , disconnect
  , receive
  , nextMessages
  , waitUntilTooSlow
  , report
  ) where

import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (Exception (..), IOException, evaluate, mask_, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Foreign (lengthWord8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Unique (Unique, newUnique)
import GHC.Clock (getMonotonicTime)
import Nostr.Event
import Nostr.Filter
import Nostr.Login
import Nostr.Message
import Relay.Access
import Relay.Config
import Relay.Store
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isFullError)
import System.Timeout (timeout)

data Relay = Relay
  { config :: !Config
  , keep :: !(File -> Event -> Store -> IO ())
  , store :: !(TVar Store)
  , clients :: !(TVar (Map Unique Client))
  , writing :: !(MVar ()) -- held by the one client that publishes at this moment
  , clock :: !(IO Double)
  , say :: !(String -> IO ())
  , lastLines :: !(MVar [(Double, String)]) -- what it said and when, newest first, for 'report'
  }

data Client = Client
  { name :: !Unique
  , challenge :: !Text -- the client signs this text to log in
  , logins :: !(TVar (Set PubKey)) -- the keys that this client has proved
  , subscriptions :: !(TVar (Map SubId Subscription))
  , sent :: !(TVar [Double]) -- when the last events from its source came, for 'countEvent'
  , outgoing :: !(TBQueue Outgoing) -- everything that the relay sends to this client
  , waitingAnswers :: !(TVar Int) -- the number of 'Stored' in the queue
  , finishedAnswers :: !(TVar Int) -- the number of 'Stored' that left the queue
  , tooSlow :: !(TVar Bool)
  }

data Subscription = Subscription
  { filters :: ![Filter]
  , room :: !Int -- see 'filterRoom'
  }

-- | One place in the queue of a client.
data Outgoing
  = Stored [RelayMessage] -- the answer to a request. It can have 50,000 events, see 'maxWaitingAnswers'.
  | Other [RelayMessage]

-- | A client can have this many subscriptions, and this many filters in each.
maxSubscriptions, maxFilters :: Int
maxSubscriptions = 200
maxFilters = 100

-- | A client can log in with this many keys. Without a limit, new keys could fill the memory.
maxLogins :: Int
maxLogins = 20

-- | All filters of a client together need at most this much room. It is enough for 40,000 IDs and keys, for example
-- eight subscriptions that each name 5,000 authors.
maxFilterRoom :: Int
maxFilterRoom = 4000000

-- | About how many bytes of memory the filter needs. Measured: 320 for a filter without values, 104 for an ID or a key,
-- 106 for an empty tag list, and 96 for a text of 3 letters.
filterRoom :: Filter -> Int
filterRoom wanted =
  300 + 100 * (count wanted.ids + count wanted.authors + count wanted.kinds) + sum (fmap listRoom wanted.tagLists)
  where
    count = maybe 0 Set.size
    listRoom values = 100 + sum [100 + lengthWord8 value | value <- Set.toList values]

-- | One filter returns at most this many stored events. A client asks for older ones with @until@.
maxStored :: Int
maxStored = 500

-- | At most this many answers with stored events wait for each client, together with the one that the relay sends
-- now. The next search starts when the client has read enough. Without this, a client that never reads would fill
-- the memory with answers. While a request waits, the relay reads nothing else from this client, not even a pong.
maxWaitingAnswers :: Int
maxWaitingAnswers = 2

-- | The network gets at most this many messages at once. It prepares all of them before it sends the first one.
-- Measured with a client that does not read, and events of 500 KB: 10 hold 3 MB, 50 hold 24 MB.
-- One at a time needs even less memory, but small events then need twice the time.
maxPiece :: Int
maxPiece = 10

-- | An answer to a wrong message has at most this many characters of text, and as many of an ID.
maxAnswerText :: Int
maxAnswerText = 200

-- | @newRelay config keep store@ starts with the events of this store. It calls @keep@ for each new event,
-- before it tells anybody about the event. The store that @keep@ gets has this event already.
-- If @keep@ throws an 'IOException', the relay does not take the event.
newRelay :: Config -> (File -> Event -> Store -> IO ()) -> Store -> IO Relay
newRelay = newRelayWith getMonotonicTime (hPutStrLn stderr) -- not the time of day, because that can jump

-- | The clock gives the time in seconds, and @say@ gets each line about a problem. Only the tests use their own ones.
newRelayWith :: IO Double -> (String -> IO ()) -> Config -> (File -> Event -> Store -> IO ()) -> Store -> IO Relay
newRelayWith clock say config keep initial = do
  store <- newTVarIO initial
  clients <- newTVarIO Map.empty
  writing <- newMVar ()
  lastLines <- newMVar []
  pure Relay {config, keep, store, clients, writing, clock, say, lastLines}

-- | @connect relay sent@ adds a client. All connections from one source have the same @sent@, see "Relay.Visitors".
--
-- The first message to each client is the challenge. The relay does not wait for a request that needs a login:
-- a request for everything gets no refusal, only an answer without the direct messages.
connect :: Relay -> TVar [Double] -> IO Client
connect relay sent = do
  name <- newUnique
  challenge <- newChallenge
  client <-
    Client name challenge
      <$> newTVarIO Set.empty
      <*> newTVarIO Map.empty
      <*> pure sent
      <*> newTBQueueIO 1000
      <*> newTVarIO 0
      <*> newTVarIO 0
      <*> newTVarIO False
  atomically $ do
    send client [Challenge challenge]
    modifyTVar' relay.clients (Map.insert name client)
  pure client

disconnect :: Relay -> Client -> IO ()
disconnect relay client = atomically (modifyTVar' relay.clients (Map.delete client.name))

-- | Waits for the next messages to this client.
--
-- A long list comes in pieces, see 'maxPiece'. Its rest stays the first in the queue.
nextMessages :: Client -> IO [RelayMessage]
nextMessages client = atomically $ do
  next <- readTBQueue client.outgoing
  case next of
    Other messages -> takePiece Other messages (pure ())
    -- The answer counts until here. When its subscription ends, it still waits.
    Stored messages -> takePiece Stored messages $ do
      modifyTVar' client.waitingAnswers (subtract 1)
      modifyTVar' client.finishedAnswers (+ 1)
  where
    takePiece kind messages afterLast = do
      let (piece, rest) = splitAt maxPiece messages
      if null rest then afterLast else unGetTBQueue client.outgoing (kind rest)
      pure piece

-- | Returns when the client did not read its messages for so long that its queue is full. Also returns when an answer
-- waits for more than this many seconds. An answer keeps its events in memory, also after the store dropped them.
-- So a client that reads very slowly could keep many old events.
waitUntilTooSlow :: Double -> Client -> IO ()
waitUntilTooSlow seconds client = do
  start <- atomically ((Nothing <$ isFull) `orElse` (Just <$> anAnswerWaits))
  for_ start $ \before -> do
    -- Not 'registerDelay', because its timer stays in memory for the whole time, also when the answer is finished.
    inTime <- timeout (round (seconds * 1000000)) (atomically ((False <$ isFull) `orElse` (True <$ oneMoreThan before)))
    when (inTime == Just True) (waitUntilTooSlow seconds client)
  where
    isFull = readTVar client.tooSlow >>= check
    anAnswerWaits = (readTVar client.waitingAnswers >>= check . (> 0)) >> readTVar client.finishedAnswers
    oneMoreThan before = readTVar client.finishedAnswers >>= check . (/= before)

-- | Handles one message from a client.
receive :: Relay -> Client -> ByteString -> IO ()
receive relay client bytes = case readMessage bytes of
  Right (Publish event) -> do
    tooFast <- isTooFast relay event client
    answer <- if tooFast then pure (Answer event.eventId False slowDown) else publish relay event client
    small <- evaluate (makeSmall answer)
    atomically (send client [small])
  Right (Subscribe subId filters) -> do
    -- This also reads the filters completely. If not, they could keep the whole message in memory.
    room <- evaluate (sum (map filterRoom filters))
    atomically (subscribe relay client subId Subscription {filters, room})
  Right (Unsubscribe subId) -> atomically (unsubscribe client subId)
  Right (LogIn event) -> do
    small <- logIn relay event client >>= evaluate . makeSmall
    atomically (send client [small])
  Left answer -> do
    small <- evaluate (makeSmall answer)
    atomically $ do
      -- After CLOSED, an older subscription with this ID must not send events either.
      case answer of
        Closed subId _ -> unsubscribe client subId
        _ -> pure ()
      send client [small]
  where
    slowDown = "rate-limited: this relay takes at most 30 events in a minute, try again later"

-- | An answer can keep the whole message of the client in memory: its ID or its text is not computed yet,
-- or it repeats a very long name. The result is complete and short, so many of them can wait.
makeSmall :: RelayMessage -> RelayMessage
makeSmall answer = Lazy.length (writeMessage small) `seq` small -- this computes the ID and the text
  where
    small = case answer of
      Answer eventId accepted reason -> Answer eventId accepted (shorten reason)
      Closed subId reason
        -- Only a COUNT can have such an ID. A part of the ID would not help the client.
        | T.length subId > maxAnswerText -> Notice "invalid: this ID is too long"
        | otherwise -> Closed subId (shorten reason)
      Notice reason -> Notice (shorten reason)
      other -> other
    shorten = T.copy . T.take maxAnswerText -- without the copy, the long text stays in memory

-- | Checks the login, and remembers its key until the connection ends. From then on, the subscriptions that the client
-- has already bring new direct messages too. For the stored ones, the client must ask again.
logIn :: Relay -> Event -> Client -> IO RelayMessage
logIn relay event client = do
  now <- floor <$> getPOSIXTime
  checked <- evaluate (checkLogin relay.config.urls client.challenge now event)
  atomically $ do
    earlier <- readTVar client.logins
    case checked of
      Left reason -> pure (Answer event.eventId False reason)
      Right ()
        | Set.notMember event.author earlier && Set.size earlier >= maxLogins ->
            pure (Answer event.eventId False "error: this connection has too many logins")
        | otherwise -> do
            writeTVar client.logins $! Set.insert event.author earlier
            pure (Answer event.eventId True "")

-- | Counts the event, if there is a limit for it. An event that is too fast does not count,
-- so a client that tries again and again still gets its 30 events in a minute.
isTooFast :: Relay -> Event -> Client -> IO Bool
isTooFast relay event client = do
  now <- relay.clock
  atomically $ do
    loggedIn <- readTVar client.logins
    if isLimited relay.config loggedIn event then count now else pure False
  where
    count now = do
      earlier <- readTVar client.sent
      case countEvent now earlier of
        Just times -> False <$ writeTVar client.sent times
        Nothing -> pure True

-- | Decides, stores and sends to the live readers. Only one client at a time can do this,
-- because the decision must fit the store that the event goes to.
publish :: Relay -> Event -> Client -> IO RelayMessage
publish relay event client = withMVar relay.writing $ \_ -> do
  now <- floor <$> getPOSIXTime
  loggedIn <- readTVarIO client.logins
  current <- readTVarIO relay.store
  decision <- evaluate (accept relay.config loggedIn now current event)
  case decision of
    SaveTo file -> do
      let new = save event current
      -- If this client leaves now, its thread ends. With 'mask_' it does not end between file and memory.
      saved <- try . mask_ $ do
        relay.keep file event new
        atomically $ do
          writeTVar relay.store $! new
          sendToReaders relay event
      case saved of
        Right () -> pure (Answer event.eventId True "")
        Left problem -> do
          report relay problem
          pure (Answer event.eventId False (reasonFor problem))
    ForwardOnly -> do
      atomically (sendToReaders relay event)
      pure (Answer event.eventId True "")
    Skip reason -> pure (Answer event.eventId True reason)
    Refuse reason -> pure (Answer event.eventId False reason)
  where
    -- The exact problem is only for the owner, because it has the names of files.
    reasonFor :: IOException -> Text
    reasonFor problem
      | isFullError problem = "error: the relay has no room for this event now, try again later"
      | otherwise = "error: the relay could not save this event"

-- | Sends a new event to each client that asked for it and may see it. This never waits:
-- a client with a full queue is marked, and its connection ends.
sendToReaders :: Relay -> Event -> STM ()
sendToReaders relay event = do
  everyone <- readTVar relay.clients
  for_ everyone $ \client -> do
    loggedIn <- readTVar client.logins
    active <- readTVar client.subscriptions
    let messages = [Found subId event | (subId, wanted) <- Map.toList active, any (`matches` event) wanted.filters]
    unless (null messages || not (canRead relay.config loggedIn event)) $ do
      full <- isFullTBQueue client.outgoing
      if full then writeTVar client.tooSlow True else send client messages

-- | The search and the new subscription are one step. So the client misses no event,
-- and it gets none twice. A second request with the same ID replaces the first one.
subscribe :: Relay -> Client -> SubId -> Subscription -> STM ()
subscribe relay client subId new = do
  loggedIn <- readTVar client.logins
  active <- readTVar client.subscriptions
  case refusal loggedIn (Map.delete subId active) of
    Just reason -> endSubscription client subId reason
    Nothing -> do
      waitForPlace
      -- Read the store only now. While a request waits for a place, a new event must not start its search again.
      current <- readTVar relay.store
      writeTVar client.subscriptions $! Map.insert subId new active
      modifyTVar' client.waitingAnswers (+ 1)
      let stored = query (canRead relay.config loggedIn) (map withMaxStored new.filters) current
          answer = map (Found subId) stored ++ [EndOfStored subId]
      -- The search is complete before the answer goes to the queue. If not, the answer could keep the old store.
      answer `seq` writeTBQueue client.outgoing (Stored answer)
  where
    waitForPlace = do
      waiting <- readTVar client.waitingAnswers
      full <- isFullTBQueue client.outgoing
      check (waiting < maxWaitingAnswers && not full)
    withMaxStored wanted = wanted {limit = Just (maybe maxStored (min maxStored) wanted.limit)}
    refusal :: Set PubKey -> Map SubId Subscription -> Maybe Text
    refusal loggedIn others
      | length new.filters > maxFilters = Just "error: this request has too many filters"
      | Map.size others >= maxSubscriptions = Just "error: you have too many subscriptions"
      | new.room + sum (fmap (.room) others) > maxFilterRoom =
          Just "error: all your filters together are too big, close a subscription or ask for less"
      | otherwise = refuseRequest relay.config loggedIn new.filters

unsubscribe :: Client -> SubId -> STM ()
unsubscribe client subId = modifyTVar' client.subscriptions (Map.delete subId)

-- | After @CLOSED@, an older subscription with this ID must not send events either.
endSubscription :: Client -> SubId -> Text -> STM ()
endSubscription client subId reason = do
  unsubscribe client subId
  send client [Closed subId reason]

-- | Waits while the queue is full. Only use it for the client that is served here.
--
-- The list is complete before it goes to the queue. If not, the rest of a list from 'sendToReaders' would keep
-- the filters that the client had at that moment.
send :: Client -> [RelayMessage] -> STM ()
send client messages =
  unless (null messages) $ foldr seq () messages `seq` writeTBQueue client.outgoing (Other messages)

-- | Tells the owner about a problem, in the terminal. The same line comes at most once in a minute: strangers can
-- cause a problem again and again, and a log file with all these lines could fill the disk.
--
-- The relay remembers only the last ten lines, so strangers cannot fill the memory either.
--
-- The relay can fail to print the line, for example because the log file is on the same full disk. This must not
-- stop the relay or end a connection. The relay does not remember this line, so it tries again the next time.
report :: Exception e => Relay -> e -> IO ()
report relay problem = modifyMVar_ relay.lastLines $ \earlier -> do
  now <- relay.clock
  if or [now - time < 60 | (time, old) <- earlier, old == line]
    then pure earlier
    else do
      printed <- try (relay.say line)
      pure $ case printed of
        Right () -> take 10 ((now, line) : earlier)
        Left (_ :: IOException) -> earlier
  where
    line = "Problem: " ++ displayException problem
