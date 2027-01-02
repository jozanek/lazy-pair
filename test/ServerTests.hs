{-# LANGUAGE DisambiguateRecordFields #-}

-- | Starts the relay on a free port and talks to it over real connections.
module ServerTests (serverTests, memoryTests) where

import Check
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently, mapConcurrently, withAsync)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (Handler (..), IOException, bracket, catches, evaluate)
import Control.Monad (forM, forM_, forever, replicateM, replicateM_, unless)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef
import Data.Int (Int64)
import Data.List (sort, uncons)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Tuple (swap)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv)
import Network.Socket.ByteString qualified as Socket
import Network.Socket.ByteString.Lazy (sendAll)
import Network.WebSockets qualified as WS
import Network.WebSockets.Stream qualified as WS (makeSocketStream, write)
import Nostr.Event
import Nostr.Login (readRelayUrl)
import Nostr.Message (RelayMessage (..))
import People
import Relay.Config
import Relay.Hub
import Relay.Server
import Relay.Store (emptyStore, save)
import Relay.Stream
import Relay.Visitors (maxConnections)
import System.IO (hGetLine)
import System.Mem (performMajorGC)
import System.Process (CreateProcess (..), StdStream (..), proc, withCreateProcess)
import System.Timeout (timeout)

-- | Alice owns the relay.
serverTests :: IO [(String, [Test])]
serverTests =
  mapConcurrently
    id
    [ group "Live events" [seesLive, seesStored, stopsAfterClose, replacesRequest, twoSubscriptions, endsAfterClosed, keepsOrder]
    , group "Answers" [answersEvents, hidesEnvelopes, survivesBadMessages]
    , group "The login" [showsEnvelopesToOwner, checksLogin, acceptsOwnUrls, allowsMoreAfterLogin, limitsLogins]
    , group "Limits" [limitsStored, limitsRequests, limitsSize, limitsOthers, limitsAnswers, marksSlowClient, endsSlowConnection]
    , group "Many clients at once" [losesNothing, publishesInTurn]
    , group "Dead and slow connections" [endsWithoutRequest, endsDeadClient, endsStalledClient, keepsSlowClient, limitsAnswerTime]
    , group "Limits for each source" [limitsConnections, limitsReconnects, letsManyWait]
    , group "Limits that the library does not have" [limitsRequestSize, limitsParts, countsParts]
    , group "Two problems at once" [servesWithoutTerminal]
    , group "The info page" [showsInfo, tellsMessageLimit]
    ]
  where
    -- Each scenario has its own relay, so they can all run at the same time.
    group title scenarios = (,) title . concat <$> mapConcurrently id scenarios

-- | These tests look at the memory of the whole program, so nothing else may run at the same time.
memoryTests :: IO (String, [Test])
memoryTests = (,) "Memory for one client" . concat <$> sequence [holdsFewAnswers, holdsFewLiveEvents, holdsFewFilters, forgetsFinishedAnswers, forgetsOldFilters, forgetsWrongMessages]

-- * The scenarios

seesLive :: IO [Test]
seesLive = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [[]]
  before <- hear reader
  publish writer note
  answer <- hear writer
  live <- hear reader
  pure
    [ equal "an empty relay sends only EOSE" before (eose "a")
    , equal "the writer gets OK" answer (ok note True "")
    , equal "another client sees the event live" live (found "a" note)
    ]

seesStored :: IO [Test]
seesStored = withRelay $ \port -> do
  _ <- client port $ \writer -> publish writer note >> hear writer >> publish writer note2 >> hear writer
  heard <- client port $ \reader -> request reader "a" [[]] >> replicateM 3 (hear reader)
  pure [equal "a later client gets the stored events, then EOSE" heard [found "a" note2, found "a" note, eose "a"]]

stopsAfterClose :: IO [Test]
stopsAfterClose = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [[]]
  _ <- hear reader
  say reader ["CLOSE", "a"]
  -- The answer to this request says that the relay has read the CLOSE.
  _ <- nextIsMarker reader
  publish writer note
  _ <- hear writer
  silent <- nextIsMarker reader
  pure [check "no event after CLOSE" silent]

replacesRequest :: IO [Test]
replacesRequest = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [["kinds" .= [int 1]]]
  request reader "a" [["kinds" .= [int 7]]]
  _ <- replicateM 2 (hear reader)
  publish writer note
  _ <- hear writer
  silent <- nextIsMarker reader
  pure [check "a new request with the same ID replaces the old one" silent]

twoSubscriptions :: IO [Test]
twoSubscriptions = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [[], ["kinds" .= [int 1]]]
  request reader "b" [["limit" .= int 0]]
  _ <- replicateM 2 (hear reader)
  publish writer note
  heard <- replicateM 2 (hear reader)
  silent <- nextIsMarker reader
  pure
    [ equal "each subscription gets the event once" heard [found "a" note, found "b" note]
    , check "two filters in one subscription do not send it twice" silent
    ]

endsAfterClosed :: IO [Test]
endsAfterClosed = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [[]]
  _ <- hear reader
  request reader "a" [["search" .= T.pack "cats"]]
  answer <- hear reader
  publish writer note
  _ <- hear writer
  silent <- nextIsMarker reader
  pure
    [ equal "a wrong filter gets CLOSED" (start answer) ["CLOSED", "a", "invalid"]
    , check "after CLOSED, the old subscription with this ID sends nothing" silent
    ]

-- | Without a network, so that the new event comes in the middle of the answer for sure.
keepsOrder :: IO [Test]
keepsOrder = do
  relay <- relayWith (notes 120)
  [writer, reader] <- replicateM 2 (join relay)
  receive relay reader (requestWith "{}" "a")
  first <- nextMessages reader
  receive relay writer (Lazy.toStrict (encode [String "EVENT", toJSON note2]))
  rest <- messagesFor reader (length expected - length first)
  pure
    [ check "a long answer comes in pieces" (length first < 120)
    , equal "a new event comes after the whole answer" (first ++ rest) expected
    ]
  where
    expected = map (Found "a") (reverse (notes 120)) ++ [EndOfStored "a", Found "a" note2]

answersEvents :: IO [Test]
answersEvents = withRelay $ \port -> client port $ \writer -> do
  let answerTo e = publish writer e >> hear writer
  _ <- answerTo note
  again <- answerTo note
  changed <- answerTo note2 {content = "changed"}
  stranger <- answerTo (event bob 1 1000 [] "spam")
  reply <- answerTo (event bob 1 1000 [to alice] "reply")
  say writer ["EVENT", object ["id" .= note.eventId]]
  broken <- hear writer
  pure
    [ equal "a second copy is accepted as a duplicate" (start again) ["OK", idText note, "true", "duplicate"]
    , equal "a changed event is refused" (start changed) ["OK", idText note2, "false", "invalid"]
    , equal "a note from somebody else is refused" (last (start stranger)) "blocked"
    , equal "a reply to the owner is accepted" (start reply !! 2) "true"
    , equal "an event with missing parts gets an answer" (start broken) ["OK", idText note, "false", "invalid"]
    ]

hidesEnvelopes :: IO [Test]
hidesEnvelopes = withRelay $ \port -> client port $ \reader -> client port $ \writer -> do
  request reader "a" [[]]
  _ <- hear reader
  publish writer (event bob 1059 1000 [to alice] "secret")
  answer <- hear writer
  notLive <- nextIsMarker reader
  request reader "b" [["#p" .= [keyText alice]]]
  stored <- hear reader
  request reader "c" [["kinds" .= [int 1059]]]
  refused <- hear reader
  pure
    [ equal "an envelope for the owner is accepted" (start answer !! 2) "true"
    , check "nobody sees it live" notLive
    , equal "nobody finds it" stored (eose "b")
    , equal "a request for envelopes gets CLOSED" (start refused) ["CLOSED", "c", "auth-required"]
    ]

-- | Alice, Bob and Carol have the same subscription. Bob logs in too, but only Alice is the owner.
showsEnvelopesToOwner :: IO [Test]
showsEnvelopesToOwner = withRelay $ \port ->
  clientWithChallenge port $ \owner ownersChallenge -> clientWithChallenge port $ \other othersChallenge ->
    client port $ \unknown -> client port $ \writer -> do
      _ <- publish writer letter1 >> hear writer
      before <- forM [owner, other, unknown] $ \c -> request c "live" [[]] >> hear c
      login <- logIn owner ownersChallenge alice
      othersLogin <- logIn other othersChallenge bob
      stored <- request owner "a" [["kinds" .= [int 1059]]] >> replicateM 2 (hear owner)
      byId <- request other "b" [["ids" .= [idText letter1]]] >> hear other
      refused <- request other "c" [["kinds" .= [int 1059]]] >> hear other
      _ <- say owner ["CLOSE", "a"] >> nextIsMarker owner
      _ <- publish writer letter2 >> hear writer
      live <- hear owner
      silent <- mapM nextIsMarker [other, unknown]
      pure
        [ equal "without a login, nobody sees the envelope" before (replicate 3 (eose "live"))
        , equal "each login is accepted" (map (drop 2 . start) [login, othersLogin]) (replicate 2 ["true", ""])
        , equal "the owner gets the stored envelope" stored [found "a" letter1, eose "a"]
        , equal "somebody else does not find it by its ID" byId (eose "b")
        , equal "and a request for envelopes gets CLOSED" (start refused) ["CLOSED", "c", "restricted"]
        , equal "the owner sees a new envelope live, also in a subscription from before the login" live (found "live" letter2)
        , equal "nobody else sees it live" silent [True, True]
        ]
  where
    letter1 = event bob 1059 1000 [to alice] "letter 1"
    letter2 = event bob 1059 1001 [to alice] "letter 2"

-- | A login must be made for this connection. And it counts only there.
checksLogin :: IO [Test]
checksLogin = withRelay $ \port ->
  clientWithChallenge port $ \c1 challenge1 -> clientWithChallenge port $ \c2 challenge2 -> do
    let envelopes c = request c "a" [["kinds" .= [int 1059]]] >> hear c
    login <- loginFor alice challenge1
    stolen <- say c2 ["AUTH", toJSON login] >> hear c2
    old <- loginWith ownUrl (-700) alice challenge1
    late <- say c1 ["AUTH", toJSON old] >> hear c1
    asEvent <- publish c1 login >> hear c1
    stillClosed <- mapM envelopes [c1, c2]
    first <- logIn c1 challenge1 alice
    second <- logIn c1 challenge1 bob
    both <- (,) <$> envelopes c1 <*> (publish c1 bobsProtected >> hear c1)
    otherConnection <- envelopes c2
    again <- client port envelopes
    pure
      [ equal "a challenge has 32 characters" (map T.length [challenge1, challenge2]) [32, 32]
      , -- By chance, 2 of the 32 characters are the same. A counter would change only the last ones.
        check "two challenges have almost nothing in common" (length (filter (uncurry (/=)) (T.zip challenge1 challenge2)) > 16)
      , equal "a login for another connection is refused" (drop 2 (start stolen)) ["false", "invalid"]
      , equal "an old login is refused" (drop 2 (start late)) ["false", "invalid"]
      , equal "a login does not work as a normal event" (drop 2 (start asEvent)) ["false", "invalid"]
      , equal "a refused login changes nothing" (map (drop 2 . start) stillClosed) (replicate 2 ["auth-required"])
      , equal "a client can log in with two keys" (map ((!! 2) . start) [first, second]) ["true", "true"]
      , equal "and both of them count" both (eose "a", ok bobsProtected True "")
      , equal "another connection needs its own login" (map (drop 2 . start) [otherConnection, again]) (replicate 2 ["auth-required"])
      ]
  where
    bobsProtected = event bob 1 1000 [to alice, ["-"]] "a protected reply"

-- | The URLs come from the arguments of the real program.
acceptsOwnUrls :: IO [Test]
acceptsOwnUrls = do
  local <- withProgram [] $ \port -> mapM (logsIn port) ["ws://localhost:" <> number port, "ws://127.0.0.1:" <> number port, public]
  other <- withProgram ["--url", T.unpack public] $ \port -> mapM (logsIn port) [public, "ws://localhost:" <> number port]
  pure
    [ equal "without --url, a login must name a local URL" local ["true", "true", "false"]
    , equal "with --url, it must name that one" other ["true", "false"]
    ]
  where
    public = "wss://relay.example.com"
    number = T.pack . show
    logsIn port url = clientWithChallenge port $ \c challenge -> do
      login <- loginWith url 0 alice challenge
      say c ["AUTH", toJSON login]
      (!! 2) . start <$> hear c

-- | Starts the real program with Alice as the owner, and stops it at the end.
withProgram :: [String] -> (Int -> IO a) -> IO a
withProgram options use = do
  port <- bracket (WS.makeListenSocket "127.0.0.1" 0) Socket.close (fmap fromIntegral . Socket.socketPort)
  let program = (proc "lazy-pair" ([T.unpack (keyText alice), show port] ++ options)) {std_out = CreatePipe, close_fds = True}
  withCreateProcess program $ \_ output _ _ -> do
    -- The second line says that the relay listens.
    started <- timeout 10000000 (mapM (replicateM 2 . hGetLine) output)
    if isJust started then use port else fail "the relay did not start"

-- | What the login changes for a writer.
allowsMoreAfterLogin :: IO [Test]
allowsMoreAfterLogin = withRelay $ \port -> clientWithChallenge port $ \c challenge -> do
  let answerTo e = publish c e >> hear c
      protected = event alice 1 1000 [["-"]] "protected"
      replies = [event bob 1 n [to alice] "reply" | n <- [1 .. 40]]
  before <- answerTo protected
  _ <- logIn c challenge alice
  after <- answerTo protected
  answers <- mapM answerTo replies
  pure
    [ equal "a protected event needs a login" (drop 2 (start before)) ["false", "auth-required"]
    , equal "after the login, its author can publish it" after (ok protected True "")
    , equal "the owner can bring more than 30 events from others in a minute" (map ((!! 2) . start) answers) (replicate 40 "true")
    ]

limitsLogins :: IO [Test]
limitsLogins = do
  relay <- relayInMemory
  c <- newTVarIO [] >>= connect relay
  greeting <- nextMessages c
  challenge <- case greeting of
    [Challenge text] -> pure text
    _ -> fail ("the first message is not a challenge: " ++ show greeting)
  let accepted person = do
        login <- loginFor person challenge
        receive relay c (Lazy.toStrict (encode [String "AUTH", toJSON login]))
        answers <- nextMessages c
        pure [yes | Answer _ yes _ <- answers]
  first <- mapM (accepted . someone) [11 .. 30]
  tooMany <- accepted (someone 31)
  again <- accepted (someone 11)
  pure
    [ equal "20 logins are fine" first (replicate 20 [True])
    , equal "one more key is refused" tooMany [False]
    , equal "but a key from before is fine" again [True]
    ]

survivesBadMessages :: IO [Test]
survivesBadMessages = withRelay $ \port -> do
  answers <- client port $ \c -> do
    WS.sendTextData c (T.pack "hello")
    first <- hear c
    WS.sendBinaryData c (Lazy.pack [0, 255])
    second <- hear c
    working <- nextIsMarker c
    pure [equal "wrong messages get a NOTICE" (map (take 1 . start) [first, second]) [["NOTICE"], ["NOTICE"]], check "the connection still works" working]
  -- This client connects and leaves at once, without a WebSocket message.
  _ <- bracket (tcp port) Socket.close (const (pure ()))
  after <- client port nextIsMarker
  pure (answers ++ [check "the relay still works after a client left early" after])

limitsStored :: IO [Test]
limitsStored = withRelay $ \port -> client port $ \c -> do
  forM_ (notes 501) (publish c)
  replicateM_ 501 (hear c)
  request c "a" [["limit" .= int 1000]]
  heard <- replicateM 501 (hear c)
  pure [equal "one filter returns at most 500 stored events" (map (take 1 . start) heard) (replicate 500 ["EVENT"] ++ [["EOSE"]])]

limitsRequests :: IO [Test]
limitsRequests = withRelay $ \port -> client port $ \c -> do
  forM_ [1 .. 200 :: Int] $ \n -> request c (T.pack (show n)) [[]]
  answers <- replicateM 200 (hear c)
  request c "201" [[]]
  tooMany <- hear c
  request c "200" [[]]
  replaced <- hear c
  request c "1" (replicate 101 [])
  tooLong <- hear c
  pure
    [ equal "200 subscriptions are fine" (map (take 1 . start) answers) (replicate 200 ["EOSE"])
    , equal "one more gets CLOSED" (start tooMany) ["CLOSED", "201", "error"]
    , equal "but a client can replace one" replaced (eose "200")
    , equal "101 filters get CLOSED" (start tooLong) ["CLOSED", "1", "error"]
    ]

limitsSize :: IO [Test]
limitsSize = withRelay $ \port -> do
  let big size = event alice 1 1000 [] (T.replicate size "a")
  fits <- client port $ \c -> publish c (big 500000) >> hear c
  tooBig <- client port $ \c -> unlessEnded (publish c (big 550000) >> hear c)
  after <- client port nextIsMarker
  pure
    [ equal "an event of 500 KB is accepted" (start fits !! 2) "true"
    , check "an event of 550 KB ends the connection" (isNothing tooBig)
    , check "the relay still works for others" after
    ]

-- | 'AccessTests' has the tests for the time.
limitsOthers :: IO [Test]
limitsOthers = withRelay $ \port -> client port $ \c -> do
  let reply n = event bob 1 n [to alice] "reply"
      answerTo connection e = publish connection e >> hear connection
  answers <- mapM (answerTo c . reply) [1 .. 30]
  tooFast <- answerTo c (reply 31)
  owners <- answerTo c note
  false <- answerTo c note {content = "Alice did not sign this"}
  other <- clientFrom "192.0.2.1" port $ \c2 -> answerTo c2 (reply 31)
  big <- clientFrom "192.0.2.1" port $ \c2 -> answerTo c2 (event bob 1 1 [to alice] (T.replicate 65536 "a"))
  pure
    [ equal "30 replies in a minute are fine" (map ((!! 2) . start) answers) (replicate 30 "true")
    , equal "one more is refused" (start tooFast) ["OK", idText (reply 31), "false", "rate-limited"]
    , equal "the owner can still write on this connection" owners (ok note True "")
    , equal "nobody else can do that with the owner's key" (drop 2 (start false)) ["false", "rate-limited"]
    , equal "another source has its own limit" other (ok (reply 31) True "")
    , equal "a reply of more than 64 KiB is refused, and the connection stays" (drop 2 (start big)) ["false", "invalid"]
    ]

-- | Without a network, to see exactly when a request waits.
limitsAnswers :: IO [Test]
limitsAnswers = do
  relay <- relayInMemory
  c <- join relay
  let ask subId = receive relay c ("[\"REQ\",\"" <> subId <> "\",{}]")
      close subId = receive relay c ("[\"CLOSE\",\"" <> subId <> "\"]")
      isDoneWithin time action = isJust <$> timeout time action
  -- The second request replaces the first one, and then the subscription ends. But both answers still wait.
  two <- isDoneWithin 5000000 (ask "a" >> ask "a" >> close "a")
  three <- isDoneWithin 50000 (ask "b")
  first <- nextMessages c
  afterReading <- isDoneWithin 5000000 (ask "b")
  others <- replicateM 2 (nextMessages c)
  -- Some of these subscriptions end before their answer is gone, and every third request is wrong.
  let many = forM_ [1 .. 300 :: Int] $ \n -> case n `mod` 3 of
        0 -> receive relay c "[\"REQ\",\"wrong\",{\"search\":1}]"
        1 -> ask "a"
        _ -> ask "b" >> close "b"
  answers <- withAsync many $ \_ -> timeout 10000000 (replicateM 300 (nextMessages c))
  pure
    [ check "two answers can wait" two
    , check "the third request waits, also when the subscription of the first two ended" (not three)
    , equal "the first answer is for the first request" first [EndOfStored "a"]
    , check "the third request goes on when the client reads" afterReading
    , equal "the other answers come in order" others [[EndOfStored "a"], [EndOfStored "b"]]
    , equal "300 requests at once get 300 answers" (length . filter isEnd . concat <$> answers, length <$> answers) (Just 200, Just 300)
    ]
  where
    isEnd message = case message of
      EndOfStored _ -> True
      _ -> False

-- | Without a network, to see exactly when it happens.
marksSlowClient :: IO [Test]
marksSlowClient = do
  relay <- relayInMemory
  [writer, good, slow] <- replicateM 3 (join relay)
  forM_ [good, slow] $ \c -> receive relay c "[\"REQ\",\"a\",{}]"
  let publishAndRead e = do
        receive relay writer (Lazy.toStrict (encode [String "EVENT", toJSON e]))
        mapM_ nextMessages [writer, good]
      isMarkedWithin time c = isJust <$> timeout time (waitUntilTooSlow 60 c)
  -- One place in the queue holds EOSE, so 999 events fit.
  mapM_ publishAndRead (take 999 (notes 1000))
  tooEarly <- isMarkedWithin 50000 slow
  mapM_ publishAndRead (drop 999 (notes 1000))
  marked <- isMarkedWithin 5000000 slow
  goodIsMarked <- isMarkedWithin 50000 good
  pure
    [ check "a client with a full queue is not marked yet" (not tooEarly)
    , check "it is marked when one more event comes" marked
    , check "a client that reads is not marked" (not goodIsMarked)
    ]

-- | The computer itself holds some megabytes for a slow connection, so this needs many big events.
-- They are short-lived events, so the relay does not store them.
endsSlowConnection :: IO [Test]
endsSlowConnection = withRelay $ \port -> client port $ \slow -> do
  request slow "a" [[]]
  _ <- hear slow
  let big = event alice 20001 1000 [] (T.replicate 20000 "a")
  accepted <- client port $ \writer -> replicateM count (publish writer big >> hear writer)
  heard <- timeout 10000000 (countUntilEnd slow)
  pure
    [ equal "a slow client does not disturb the writer" (length (filter (== ok big True "") accepted)) count
    , check "the relay ends the slow connection" (maybe False (< count) heard)
    ]
  where
    count = 2500

-- | This socket does not listen, so the relay cannot accept a connection. And it cannot print this problem.
servesWithoutTerminal :: IO [Test]
servesWithoutTerminal = do
  relay <- newRelayWith (pure 0) cannotPrint config (\_ _ _ -> pure ()) (emptyStore config)
  stillRuns <- bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \socket ->
    unlessEnded (timeout 300000 (serve relay socket :: IO ()))
  pure [equal "the relay does not stop when it can neither accept a connection nor print the problem" stillRuns (Just Nothing)]
  where
    config = newConfig (key alice)
    cannotPrint _ = ioError (userError "a test, not a real problem")

-- | The numbers are here again on purpose. Other tests check that the relay really has these limits.
showsInfo :: IO [Test]
showsInfo = withRelay $ \port -> do
  (headers, body) <- httpGet port ["Accept: application/nostr+json"]
  inList <- httpGet port ["accept: text/html, Application/Nostr+JSON;q=0.9"]
  other <- httpGet port ["Accept: text/html"]
  after <- client port nextIsMarker
  let page = decodeStrict body :: Maybe Object
      field name = page >>= KeyMap.lookup name
  pure
    [ equal "a request for the info page gets an answer" (take 1 headers) ["HTTP/1.1 200 OK"]
    , equal "the headers name its type, and web apps may read it" (filter (`notElem` headers) expectedHeaders) []
    , check "the headers have the right length" (("Content-Length: " <> B8.pack (show (B.length body))) `elem` headers)
    , equal "the page names the owner" (field "pubkey") (Just (String (keyText alice)))
    , equal "the page names the NIPs" (field "supported_nips") (Just (toJSON [int 1, 9, 11, 42, 70]))
    , equal "the page has the real limits" (field "limitation") (Just limits)
    , equal "the type can be one of many, in big letters" inList (headers, body)
    , equal "a request for a web page gets no answer" other ([], "")
    , check "WebSocket clients still work" after
    ]
  where
    expectedHeaders =
      [ "Content-Type: application/nostr+json"
      , "Access-Control-Allow-Origin: *"
      , "Access-Control-Allow-Headers: *"
      , "Access-Control-Allow-Methods: GET"
      ]
    limits =
      object
        [ "max_message_length" .= int 524288
        , "max_subscriptions" .= int 200
        , "max_subid_length" .= int 64
        , "max_limit" .= int 500
        , "default_limit" .= int 500
        , "created_at_upper_limit" .= int 900
        , "restricted_writes" .= True
        ]

-- | 'limitsSize' uses events. This one checks the exact number on the info page.
tellsMessageLimit :: IO [Test]
tellsMessageLimit = withRelay $ \port -> do
  let answerTo size = client port $ \c -> unlessEnded (WS.sendTextData c (B8.replicate size 'a') >> WS.receiveData c :: IO B.ByteString)
  fits <- answerTo 524288
  tooBig <- answerTo 524289
  pure
    [ check "a message with the biggest size on the info page gets an answer" (isJust fits)
    , check "one byte more ends the connection" (isNothing tooBig)
    ]

-- | Four clients write while twelve others arrive. Each reader must get each event exactly once,
-- no matter if the event was already stored or came live.
losesNothing :: IO [Test]
losesNothing = withRelay $ \port -> do
  results <- forConcurrently [1 .. 16 :: Int] $ \n ->
    client port $ \c ->
      if n <= 4
        then [] <$ forM_ [e | (i, e) <- zip [0 ..] events, i `mod` 4 == n - 1] (\e -> publish c e >> hear c)
        else do
          -- The readers start at different moments.
          replicateM_ (n * 5) (nextIsMarker c)
          request c "a" [[]]
          pure <$> collect c (length events)
  let readers = concat results
  pure
    [ equal "twelve readers got an answer" (length readers) 12
    , check "each reader got each event exactly once" (all ((== sort (map idText events)) . sort . fst) readers)
    , check "some events were stored and some came live" (any ((`notElem` [0, length events]) . snd) readers)
    ]
  where
    events = notes 400
    -- The IDs in the order of arrival, and how many of them came before EOSE.
    collect c = go [] 0
      where
        go ids stored 0 = pure (ids, stored)
        go ids stored missing = do
          message <- hear c
          case start message of
            ["EOSE", _] -> go ids (length ids) missing
            "EVENT" : _ : eventId : _ -> go (eventId : ids) stored (missing - 1 :: Int)
            other -> go (T.concat other : ids) stored 0

-- | Four clients send the same events at the same time. Each event must be new only once.
publishesInTurn :: IO [Test]
publishesInTurn = withRelay $ \port -> client port $ \reader -> do
  request reader "live" [["limit" .= int 0]]
  _ <- hear reader
  answers <- forConcurrently [1 .. 4 :: Int] $ \_ ->
    client port $ \c -> mapM_ (publish c) events >> mapM (const (hear c)) events
  live <- mapM (const (hear reader)) events
  onlyOnce <- nextIsMarker reader
  request reader "all" [[]]
  stored <- replicateM (length events + 1) (hear reader)
  pure
    [ equal "each event is new for exactly one client" (length (filter ((== Just "") . lastText) (concat answers))) (length events)
    , check "all other copies are duplicates" (all ((`elem` ["", "duplicate"]) . last . start) (concat answers))
    , equal "a reader gets each event live once" (sort (map (!! 2) (map start live)), onlyOnce) (sort (map idText events), True)
    , equal "no event is missing in the store" (map (take 1 . start) stored) (map (const ["EVENT"]) events ++ [["EOSE"]])
    ]
  where
    events = notes 400
    lastText message = case fromJSON message of
      Success parts | String text <- last parts -> Just text
      _ -> Nothing

-- | The first client sends nothing, and the second one sends one byte after the other.
endsWithoutRequest :: IO [Test]
endsWithoutRequest = withTimes normalTimes {request = 0.3} relayInMemory $ \port -> do
  silent <- bracket (tcp port) Socket.close (endsWithin 5)
  dripping <- bracket (tcp port) Socket.close $ \socket ->
    withAsync (unlessEnded (forever (sendAll socket "G" >> threadDelay 50000))) (const (endsWithin 5 socket))
  stays <- client port $ \c -> threadDelay 600000 >> nextIsMarker c
  pure
    [ check "the relay ends a connection without a request" silent
    , check "also if the request comes too slowly" dripping
    , check "a client with a complete request stays" stays
    ]

-- | Both clients are quiet. The library answers a ping only while the program reads, so the second one is like dead.
endsDeadClient :: IO [Test]
endsDeadClient = withTimes normalTimes {ping = 0.1, silence = 0.8} relayInMemory $ \port -> do
  quiet <- client port $ \c -> do
    nothing <- timeout 2500000 (WS.receiveData c :: IO Lazy.ByteString)
    (isNothing nothing &&) <$> nextIsMarker c
  dead <- client port $ \c -> do
    threadDelay 2500000
    -- The pings are still there. The answers to them, and then the end, come only now.
    timeout 5000000 (unlessEnded (WS.receiveData c :: IO Lazy.ByteString))
  pure
    [ check "a quiet client that answers the pings stays" quiet
    , equal "the relay ends the connection of a client that does not answer them" dead (Just Nothing)
    ]

-- | This client asks only for old events, and reads nothing. All answers together have 120 MB.
endsStalledClient :: IO [Test]
endsStalledClient = withTimes normalTimes {sending = 0.5} (relayWith (notes 5000)) $ \port -> client port $ \slow -> do
  replicateM_ 100 (request slow "a" [["until" .= int (500 * n)] | n <- [1 .. 10]])
  threadDelay 2000000
  heard <- timeout 20000000 (countUntilEnd slow)
  pure [check "the relay ends the connection of a client that does not read old events" (maybe False (< 500000) heard)]

-- | A slow client answers a ping late, because it first reads all messages before it. Here, no ping comes at all.
-- So nothing comes from the client, and only the live events show that it is still there.
keepsSlowClient :: IO [Test]
keepsSlowClient = do
  relay <- relayInMemory
  writer <- join relay
  servingWith normalTimes {silence = 1} relay $ \port -> client port $ \c -> do
    request c "a" [[]]
    _ <- hear c
    heard <- unlessEnded $ forM [1 .. 25] $ \n -> do
      threadDelay 100000
      receive relay writer (Lazy.toStrict (encode [String "EVENT", toJSON (event alice 1 n [] "")]))
      take 1 . start <$> hear c
    ended <- unlessEnded (hear c)
    pure
      [ equal "a client that takes messages stays, also when it sends nothing" heard (Just (replicate 25 ["EVENT"]))
      , equal "after the last message, the relay ends the connection" ended Nothing
      ]

-- | Without a network. Each client reads a piece now and then, but only the first one is fast enough.
limitsAnswerTime :: IO [Test]
limitsAnswerTime = do
  relay <- relayWith (notes 100)
  [fast, slow, idle] <- replicateM 3 (join relay)
  -- Each answer has 11 pieces.
  let isMarked c pause =
        withAsync (replicateM_ 33 (threadDelay pause >> nextMessages c)) $ \_ ->
          withAsync (replicateM_ 3 (receive relay c (requestWith "{}" "a"))) $ \_ ->
            isJust <$> timeout 3000000 (waitUntilTooSlow 1 c)
  [fastIsMarked, slowIsMarked] <- forConcurrently [(fast, 35000), (slow, 150000)] (uncurry isMarked)
  idleIsMarked <- isJust <$> timeout 1500000 (waitUntilTooSlow 1 idle)
  pure
    [ check "a client can need more time for all answers than for one" (not fastIsMarked)
    , check "a client that needs too much time for one answer is marked" slowIsMarked
    , check "a client without a request is not marked" (not idleIsMarked)
    ]

limitsConnections :: IO [Test]
limitsConnections = withRelay $ \port -> do
  let isAccepted source = isJust <$> unlessEnded (clientFrom source port nextIsMarker)
      -- Keeps this many connections open.
      holding count source use
        | count == (0 :: Int) = use
        | otherwise = clientFrom source port $ \_ -> holding (count - 1) source use
      -- The relay needs a moment to see that a connection is gone.
      isAcceptedSoon tries source = do
        accepted <- isAccepted source
        if accepted || tries == (0 :: Int) then pure accepted else threadDelay 100000 >> isAcceptedSoon (tries - 1) source
  (ipv4, info) <- holding maxConnections "192.0.2.1" $ do
    ipv4 <- mapM isAccepted ["192.0.2.1", "198.51.100.7, 192.0.2.1", "192.0.2.1, 198.51.100.7", "192.0.2.2", "2001:db8::1"]
    (headers, _) <- httpGet port ["Accept: application/nostr+json", "X-Forwarded-For: 192.0.2.1"]
    pure (ipv4, take 1 headers)
  ipv6 <- holding maxConnections "2001:db8::1" $ mapM isAccepted ["2001:db8::2", "2001:db8:0:1::1"]
  local <- client port $ \_ -> holding (maxConnections - 1) "unknown" $ mapM isAccepted ["not an address", "192.0.2.3"]
  later <- replicateM (2 * maxConnections) (isAcceptedSoon 50 "192.0.2.1")
  pure
    [ equal "21 connections are too many, and only the last address in the header counts" ipv4 [False, False, True, True, True]
    , equal "but the info page still comes" info ["HTTP/1.1 200 OK"]
    , equal "all addresses in one IPv6 network count together" ipv6 [False, True]
    , equal "without a real address in the header, all clients count together" local [False, True]
    , check "a connection that is gone does not count" (and later)
    ]

-- | Each event comes with a new connection.
limitsReconnects :: IO [Test]
limitsReconnects = withRelay $ \port -> do
  let reply n = event bob 1 n [to alice] "reply"
      sendFrom source n = clientFrom source port $ \c -> publish c (reply n) >> (!! 2) . start <$> hear c
  answers <- mapM (sendFrom "192.0.2.1") [1 .. 30]
  tooFast <- sendFrom "192.0.2.1" 31
  other <- sendFrom "192.0.2.2" 31
  owner <- clientWithHeaders [("X-Forwarded-For", "192.0.2.1")] port $ \c challenge -> do
    _ <- logIn c challenge alice
    publish c (reply 32) >> (!! 2) . start <$> hear c
  pure
    [ equal "30 replies in 30 connections are fine" answers (replicate 30 "true")
    , equal "one more is refused, so a new connection does not help" tooFast "false"
    , equal "another source can still send it" other "true"
    , equal "the limit does not count for the owner after the login, also from the same source" owner "true"
    ]

-- | The relay does not accept any of these connections. The system has a limit too, for example 128 on macOS.
letsManyWait :: IO [Test]
letsManyWait = bracket (listenOn 0) Socket.close $ \listening -> do
  port <- Socket.socketPort listening
  connected <- forConcurrently [1 .. 50 :: Int] $ \_ ->
    unlessEnded (timeout 5000000 (bracket (tcp (fromIntegral port)) Socket.close (const (threadDelay 1000000))))
  pure [equal "50 new connections can wait at the same time" (length (filter (== Just (Just ())) connected)) 50]

limitsRequestSize :: IO [Test]
limitsRequestSize = withRelay $ \port -> do
  let withCookie size = clientWithHeaders [("Cookie", B8.replicate size 'a')] port (\c _ -> nextIsMarker c)
  fits <- withCookie (maxRequest - 500)
  tooBig <- unlessEnded (withCookie maxRequest)
  endless <- bracket (tcp port) Socket.close $ \socket -> do
    _ <- unlessEnded (sendAll socket "GET / HTTP/1.1\r\n" >> replicateM_ 100 (sendAll socket ("a: " <> Lazy.replicate 1000 98 <> "\r\n")))
    endsWithin 5 socket
  pure
    [ check "a request of almost 16 KiB is fine" fits
    , equal "a bigger one ends the connection" tooBig Nothing
    , check "also when it has no end" endless
    ]

-- | The parts of a message are empty, except the last one.
limitsParts :: IO [Test]
limitsParts = withRelay $ \port -> bracket (tcp port) Socket.close $ \socket -> do
  stream <- WS.makeSocketStream socket
  WS.runClientWithStream stream "127.0.0.1" "/" WS.defaultConnectionOptions [] $ \c -> do
    _ <- hear c -- the challenge
    let inParts count = do
          WS.write stream (frame 0x01 "" <> mconcat (replicate 500 (frame 0x00 "")))
          WS.write stream (frame 0x89 "a ping")
          WS.write stream (mconcat (replicate (count - 502) (frame 0x00 "")) <> frame 0x80 "[\"REQ\",\"a\",{}]")
          hear c
    fits <- replicateM 2 (inParts (maxParts + 1))
    tooMany <- unlessEnded (inParts (maxParts + 2))
    pure
      [ equal "two messages with 1001 parts are fine, also with a ping in the middle" fits [eose "a", eose "a"]
      , equal "one more part ends the connection" tooMany Nothing
      ]
  where
    -- A client must mask its text, and a mask of zeros changes nothing.
    frame first text = Lazy.pack [first, 0x80 + fromIntegral (Lazy.length text), 0, 0, 0, 0] <> text

-- | Without a network. The text of these messages looks like the start of many parts.
countsParts :: IO [Test]
countsParts = do
  results <- sequence [(,) name <$> mapM (passes . (`cut` bytes)) [1, 3, 1000, 8192] | (name, bytes, _) <- streams]
  pure
    [ equal "it does not matter how the bytes of a client are cut" results [(name, replicate 4 expected) | (name, _, expected) <- streams]
    ]
  where
    streams :: [(String, B.ByteString, Bool)]
    streams =
      [ ("whole messages of every size", B.concat [frame True size | size <- [0, 1, 125, 126, 1000, 65535, 65536, 200000]], True)
      , ("many whole messages", B.concat (replicate 3000 (frame True 2)), True)
      , ("1000 parts", B.concat (replicate 1000 (frame False 200)), True)
      , ("1000 parts and the last one, two times", B.concat (concat (replicate 2 (replicate 1000 (frame False 130) ++ [frame True 5]))), True)
      , ("1001 parts", B.concat (replicate 1001 (frame False 200)), False)
      , ("a size below zero", B.pack [0x81, 0xff, 0xff] <> B.replicate 11 0 <> B.concat (replicate 1001 (frame False 0)), False)
      ]
    frame isLast size = B.pack ((if isLast then 0x81 else 0x01) : sizeBytes size) <> B.replicate (4 + size) 0x01
    sizeBytes size
      | size < 126 = [0x80 + fromIntegral size]
      | size < 65536 = 0xfe : bytesOf 2 size
      | otherwise = 0xff : bytesOf 8 size
    bytesOf count size = [fromIntegral (size `div` 256 ^ n) | n <- [count - 1, count - 2 .. 0 :: Int]]
    cut size bytes
      | B.null bytes = []
      | otherwise = let (first, rest) = B.splitAt size bytes in first : cut size rest
    passes pieces = do
      left <- newIORef pieces
      receiveNext <- limitParts (atomicModifyIORef' left (maybe ([], "") swap . uncons))
      isJust <$> unlessEnded (replicateM_ (length pieces) receiveNext)

-- | This client sends 1000 requests and reads nothing. Each answer has all 5000 events, so 1000 answers need 240 MB.
holdsFewAnswers :: IO [Test]
holdsFewAnswers = do
  relay <- relayWith (notes 5000)
  serving relay $ \port -> client port $ \slow -> do
    before <- calmBytes
    withAsync (replicateM_ 1000 (request slow "a" [["until" .= int (500 * n)] | n <- [1 .. 10]])) $ \_ -> do
      most <- mostBytes (before + limit)
      first <- hear slow
      pure
        [ lessThan "a client that does not read holds less than 20 MB" limit (most - before)
        , equal "and the relay did get its requests" (take 2 (start first)) ["EVENT", "a"]
        ]
  where
    limit = 20000000

-- | This client has 200 subscriptions and reads nothing. One event of the owner matches all of them,
-- so the relay must send 80 MB.
holdsFewLiveEvents :: IO [Test]
holdsFewLiveEvents = do
  relay <- relayInMemory
  bytes <- evaluate (Lazy.toStrict (encode [String "EVENT", toJSON (event alice 1 1000 [] (T.replicate 400000 "a"))]))
  serving relay $ \port -> client port $ \slow -> do
    forM_ [1 .. 200 :: Int] $ \n -> request slow (T.pack (show n)) [[]] >> hear slow
    before <- calmBytes
    writer <- join relay
    receive relay writer bytes
    most <- mostBytes (before + limit)
    first <- hear slow
    pure
      [ lessThan "a live event for 200 subscriptions holds less than 10 MB" limit (most - before)
      , equal "and it arrives" (take 1 (start first)) ["EVENT"]
      ]
  where
    limit = 10000000

-- | This client reads everything, but it asks with the biggest filters that fit into a message.
-- Without a limit, its filters need more than 150 MB.
holdsFewFilters :: IO [Test]
holdsFewFilters = withRelay $ \port -> client port $ \c -> do
  let ask filters n = WS.sendTextData c (requestWith filters (B8.pack (show (n :: Int)))) >> hear c
  -- The test needs memory for these texts too, so they must be complete before it starts to count.
  tags <- evaluate (manyTags 60000)
  authors <- evaluate (B.concat ["{\"authors\":[", commaList [T.justifyRight 64 '0' (T.pack (show n)) | n <- [1 .. 7000 :: Int]], "]}"])
  before <- calmBytes
  withTags <- mapM (ask tags) [1 .. 20]
  withAuthors <- mapM (ask authors) [21 .. 70]
  after <- liveBytes
  replaced <- ask authors 21
  say c ["CLOSE", "21"]
  afterClose <- ask authors 71
  pure
    [ lessThan "a client with big filters holds less than 20 MB" 20000000 (after - before)
    , equal "a filter with 60000 tags is too big" (map (drop 2 . start) withTags) (replicate 20 ["error"])
    , equal "five requests with 7000 authors are fine, but no more" (map (take 1 . start) withAuthors) (replicate 5 ["EOSE"] ++ replicate 45 ["CLOSED"])
    , equal "a client can still replace one of them" replaced (eose "21")
    , equal "after CLOSE, there is room for another one" afterClose (eose "71")
    ]

-- | The relay waits 10 minutes for each answer. But when the client has taken it, nothing of it may stay in memory.
forgetsFinishedAnswers :: IO [Test]
forgetsFinishedAnswers = withRelay $ \port -> client port $ \c -> do
  before <- calmBytes
  replicateM_ 20000 (request c "a" [[]] >> hear c)
  after <- liveBytes
  pure [lessThan "20000 finished answers hold less than 0.5 MB" 500000 (after - before)]

-- | Without a network, so that the live event waits for sure.
forgetsOldFilters :: IO [Test]
forgetsOldFilters = do
  relay <- relayInMemory
  [writer, slow] <- replicateM 2 (join relay)
  receive relay slow (requestWith "{}" "a")
  before <- calmBytes
  receive relay slow (requestWith (manyTags 30000) "b")
  receive relay writer (Lazy.toStrict (encode [String "EVENT", toJSON note]))
  receive relay slow "[\"CLOSE\",\"b\"]"
  after <- liveBytes
  waiting <- replicateM 3 (nextMessages slow)
  pure
    [ lessThan "a waiting live event does not keep the 3 MB of an old filter" 1000000 (after - before)
    , equal "and it still arrives" waiting [[EndOfStored "a"], [EndOfStored "b"], [Found "a" note]]
    ]

-- | Without a network, so that the answers wait for sure.
forgetsWrongMessages :: IO [Test]
forgetsWrongMessages = do
  relay <- relayInMemory
  slow <- join relay
  before <- calmBytes
  forM_ [1 .. 10 :: Int] $ \_ -> forM_ [lists, count, name, wrongId "EVENT", wrongId "AUTH", tooBig] (receive relay slow)
  after <- liveBytes
  answers <- replicateM 60 (nextMessages slow)
  pure
    [ lessThan "60 answers to big wrong messages need less than 1 MB" 1000000 (after - before)
    , equal "20 of them are a NOTICE" (length [() | [Notice _] <- answers]) 20
    , equal "20 of them refuse an event or a login" (length [() | [Answer _ False _] <- answers]) 20
    , equal "a request with a very long name still gets CLOSED" (length [() | [Closed "a" _] <- answers]) 10
    , equal "a request with too big filters too" (length [() | [Closed "b" _] <- answers]) 10
    ]
  where
    wrongId message =
      B.concat
        [ "[\"" <> message <> "\",{\"id\":\"" <> B8.replicate 64 '0' <> "\",\"pubkey\":\"" <> B8.replicate 64 '1'
        , "\",\"created_at\":1,\"kind\":1,\"content\":\"\",\"sig\":\"" <> B8.replicate 128 '2'
        , "\",\"tags\":[" <> B.intercalate "," (replicate 50000 "[\"p\"]") <> "]}]"
        ]
    tooBig = requestWith (manyTags 60000) "b"
    lists = "[\"EVENT\",[" <> B.intercalate "," (replicate 100000 "[]") <> "]]"
    count = "[\"COUNT\",\"" <> B8.replicate 300000 'a' <> "\"]"
    name = "[\"REQ\",\"a\",{\"" <> B8.replicate 300000 'a' <> "\":1}]"

-- * Helpers

-- | Takes pieces from the queue until there are this many messages.
messagesFor :: Client -> Int -> IO [RelayMessage]
messagesFor reader count
  | count <= 0 = pure []
  | otherwise = nextMessages reader >>= \piece -> (piece ++) <$> messagesFor reader (count - length piece)

-- | A request as text, so that it needs little memory.
requestWith :: B.ByteString -> B.ByteString -> B.ByteString
requestWith filters subId = B.concat ["[\"REQ\",\"", subId, "\",", filters, "]"]

manyTags :: Int -> B.ByteString
manyTags count = B.concat ["{\"#t\":[", commaList [T.pack (show n) | n <- [1 .. count]], "]}"]

commaList :: [Text] -> B.ByteString
commaList texts = T.encodeUtf8 (T.intercalate "," ["\"" <> text <> "\"" | text <- texts])

-- | The memory that the program needs now, without garbage.
liveBytes :: IO Int
liveBytes = do
  performMajorGC
  stats <- getRTSStats
  pure (fromIntegral stats.gc.gcdetails_live_bytes)

-- | The memory when the connections of earlier tests are really gone. If not, a test could look better than it is.
calmBytes :: IO Int
calmBytes = do
  earlier <- liveBytes
  threadDelay 200000
  now <- liveBytes
  if earlier - now > 50000 then calmBytes else pure now

-- | Looks at the memory for three seconds, and returns the highest number. It stops as soon as there is too much.
-- On a slow computer, a bad relay may need more time to fill the memory. But a good relay never fails here.
mostBytes :: Int -> IO Int
mostBytes tooMuch = go (30 :: Int) 0
  where
    go 0 most = pure most
    go left most = do
      now <- max most <$> liveBytes
      if now > tooMuch then pure now else threadDelay 100000 >> go (left - 1) now

lessThan :: String -> Int -> Int -> Test
lessThan name limit actual = check (name ++ " (" ++ show (actual `div` 100000) ++ " x 0.1 MB)") (actual < limit)

note, note2 :: Event
note = event alice 1 1000 [] "note"
note2 = event alice 1 2000 [] "note 2"

notes :: Int -> [Event]
notes count = [event alice 1 (fromIntegral n) [] (T.pack (show n)) | n <- [1 .. count]]

relayInMemory :: IO Relay
relayInMemory = relayWith []

relayWith :: [Event] -> IO Relay
relayWith events = newRelay config (\_ _ _ -> pure ()) $! foldl' (flip save) (emptyStore config) events
  where
    config = (newConfig (key alice)) {urls = mapMaybe readRelayUrl [ownUrl]}

-- | The relay in the tests uses a free port, so its real URL is not known before.
ownUrl :: Text
ownUrl = "ws://relay.test"

withRelay :: (Int -> IO a) -> IO a
withRelay use = relayInMemory >>= (`serving` use)

withTimes :: Times -> IO Relay -> (Int -> IO a) -> IO a
withTimes times makeRelay use = makeRelay >>= \relay -> servingWith times relay use

serving :: Relay -> (Int -> IO a) -> IO a
serving = servingWith normalTimes

servingWith :: Times -> Relay -> (Int -> IO a) -> IO a
servingWith times relay use =
  bracket (listenOn 0) Socket.close $ \listening -> do
    port <- Socket.socketPort listening
    withAsync (serveWith times relay listening) $ \_ -> use (fromIntegral port)

client :: Int -> (WS.Connection -> IO a) -> IO a
client port use = clientWithChallenge port (\c _ -> use c)

-- | The first message of the relay is always the challenge for the login.
clientWithChallenge :: Int -> (WS.Connection -> Text -> IO a) -> IO a
clientWithChallenge = clientWithHeaders []

clientWithHeaders :: WS.Headers -> Int -> (WS.Connection -> Text -> IO a) -> IO a
clientWithHeaders headers port use = WS.runClientWith "127.0.0.1" port "/" WS.defaultConnectionOptions headers $ \c -> do
  message <- hear c
  case fromJSON message of
    Success ["AUTH", challenge] -> use c challenge
    _ -> fail ("the first message is not a challenge: " ++ show message)

-- | The same without a network. Each of these clients has its own source.
join :: Relay -> IO Client
join relay = newTVarIO [] >>= connect relay >>= \c -> c <$ nextMessages c

-- | The event that proves the key of this person.
loginFor :: Person -> Text -> IO Event
loginFor = loginWith ownUrl 0

-- | @loginWith url seconds person challenge@. The time of the event is this many seconds after now.
loginWith :: Text -> Int64 -> Person -> Text -> IO Event
loginWith url seconds person challenge = do
  now <- floor <$> getPOSIXTime
  pure (event person 22242 (now + seconds) [["relay", url], ["challenge", challenge]] "")

-- | Logs in and returns the answer.
logIn :: WS.Connection -> Text -> Person -> IO Value
logIn c challenge person = do
  login <- loginFor person challenge
  say c ["AUTH", toJSON login]
  hear c

-- | A client that comes through a proxy. The first argument is the header with its address.
clientFrom :: B.ByteString -> Int -> (WS.Connection -> IO a) -> IO a
clientFrom source port use = clientWithHeaders [("X-Forwarded-For", source)] port (\c _ -> use c)

-- | How many messages come before the relay ends the connection.
countUntilEnd :: WS.Connection -> IO Int
countUntilEnd c = go 0
  where
    go n = unlessEnded (WS.receiveData c :: IO Lazy.ByteString) >>= maybe (pure n) (const (go $! n + 1))

-- | Does the relay end this connection in so many seconds?
endsWithin :: Int -> Socket.Socket -> IO Bool
endsWithin seconds socket = isJust <$> timeout (seconds * 1000000) (unlessEnded readAll)
  where
    readAll = recv socket 4096 >>= \bytes -> unless (B.null bytes) readAll

tcp :: Int -> IO Socket.Socket
tcp port = do
  socket <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.connect socket (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
  pure socket

-- | A normal HTTP request with these headers. Returns the lines before the empty line, and the body.
-- The relay must close the connection, so this never waits for more than five seconds.
httpGet :: Int -> [B.ByteString] -> IO ([B.ByteString], B.ByteString)
httpGet port headers = bracket (tcp port) Socket.close $ \socket -> do
  Socket.sendAll socket (B.concat (map (<> "\r\n") (["GET / HTTP/1.1", "Host: localhost"] ++ headers ++ [""])))
  answer <- timeout 5000000 (readAll socket)
  let (top, body) = B.breakSubstring "\r\n\r\n" (fromMaybe "the relay did not close the connection" answer)
  pure (map (B8.filter (/= '\r')) (B8.lines top), B.drop 4 body)
  where
    readAll socket = do
      piece <- Socket.recv socket 4096
      if B.null piece then pure "" else (piece <>) <$> readAll socket

say :: WS.Connection -> [Value] -> IO ()
say c = WS.sendTextData c . encode

publish :: WS.Connection -> Event -> IO ()
publish c e = say c ["EVENT", toJSON e]

request :: WS.Connection -> Text -> [[Pair]] -> IO ()
request c subId filters = say c (["REQ", String subId] ++ map object filters)

-- | The next message. It never waits for more than five seconds.
hear :: WS.Connection -> IO Value
hear c = do
  message <- timeout 5000000 (WS.receiveData c)
  pure (if isNothing message then "no message came" else maybe "not JSON" id (message >>= decode))

-- | 'Nothing' if the relay has ended the connection. A client that reads gets a 'WS.ConnectionException'.
-- A client that is still writing gets an 'IOException', for example "Broken pipe".
-- A client that the relay does not accept gets a 'WS.HandshakeException'.
unlessEnded :: IO a -> IO (Maybe a)
unlessEnded action =
  (Just <$> action)
    `catches` [ Handler (\(_ :: WS.ConnectionException) -> pure Nothing)
              , Handler (\(_ :: IOException) -> pure Nothing)
              , Handler (\(_ :: WS.HandshakeException) -> pure Nothing)
              ]

-- | Asks for nothing and looks at the next message. If it is the answer to this request,
-- the relay had nothing else to send. So a test does not have to wait to see that nothing comes.
nextIsMarker :: WS.Connection -> IO Bool
nextIsMarker c = do
  request c "marker" [["limit" .= int 0, "kinds" .= [int 40000]]]
  (== eose "marker") <$> hear c

found :: Text -> Event -> Value
found subId e = toJSON [String "EVENT", String subId, toJSON e]

eose :: Text -> Value
eose subId = toJSON ["EOSE", subId]

ok :: Event -> Bool -> Text -> Value
ok e accepted reason = toJSON [String "OK", toJSON e.eventId, Bool accepted, String reason]

-- | The parts of a message as text: of an event only the ID, of a reason only its first word.
start :: Value -> [Text]
start message = case fromJSON message of
  Success parts -> map part parts
  Error _ -> [T.pack (show message)]
  where
    part value = case value of
      String text -> T.takeWhile (/= ':') text
      Bool True -> "true"
      Bool False -> "false"
      other -> case fromJSON other of
        Success e -> idText e
        Error _ -> "?"

int :: Int -> Int
int = id
