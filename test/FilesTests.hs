-- | Starts and stops the relay with real files, but without a network.
module FilesTests (filesTests) where

import Check
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (cancel, mapConcurrently, withAsync)
import Control.Exception (IOException, bracket, bracket_, try, uninterruptibleMask_)
import Control.Monad (forM, replicateM, when)
import Data.Aeson
import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.IORef
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import Nostr.Message
import People
import Relay.Access
import Relay.Config
import Relay.Files
import Relay.Hub
import Relay.Store
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix (FileMode, fileMode, fileSize, getFileStatus)
import System.Posix.Resource
import System.Posix.Signals (Handler (Ignore), fileSizeLimitExceeded, installHandler)
import System.Posix.Temp (mkdtemp)
import System.Process (proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

-- | Alice owns the relay. Each scenario has its own folder.
-- No test can see if an event survives a power loss, so nothing here checks the calls of @sync@.
filesTests :: IO [(String, [Test])]
filesTests = do
  alone <- (++) <$> withFolder undoesHalfWrite <*> withFolder usesFolderOnce
  together <-
    mapConcurrently
      withFolder
      [ sameAfterRestart
      , keepsOldVersions
      , repairsEnd
      , keepsWholeEnd
      , startsWithoutCleanup
      , stopsAtDamage
      , stopsForOtherOwner
      , explainsBadFolder
      , finishesForLeavingClient
      , survivesFailure
      , hidesFiles
      , cleansFullInbox
      , cleansShortTags
      , keepsDeletedAway
      , survivesFailedCleanup
      , forgetsRefusedRequest
      , savesDeletedIdsFirst
      , cleansWithoutTerminal
      ]
  pure [("Files", alone ++ concat together)]

-- * The scenarios

sameAfterRestart :: FilePath -> IO [Test]
sameAfterRestart folder = do
  (before, _) <- session folder $ \relay _ -> mapM_ (publish relay) life >> answers relay
  written <- mapM idsIn [mine folder, inbox folder]
  (after, said) <- session folder $ \relay _ -> answers relay
  cleaned <- mapM idsIn [mine folder, inbox folder]
  (again, saidAgain) <- session folder $ \relay _ -> answers relay
  pure
    [ equal "the files hold all events in the order of arrival, but no short-lived event" written $
        map (map idText) [[profile1, note, mistake, profile2, request1, request2], [reply, badReply, bobsRequest, letter1, letter2]]
    , equal "the relay gives the same answers after a restart" after before
    , equal "the start removes deleted events from the files, but not the old profile" cleaned $
        map (map idText) [[profile1, note, profile2, request1, request2], [reply, bobsRequest, letter1]]
    , equal "it says so for each file" (length said) 2
    , equal "the answers are still the same after a second restart" again before
    , equal "the second start has nothing to remove" saidAgain []
    ]
  where
    note = event alice 1 2000 [] "note"
    mistake = event alice 1 1000 [] "a mistake"
    profile1 = event alice 0 1000 [] "old"
    profile2 = event alice 0 1001 [] "new"
    reply = event bob 1 1000 [to alice] "a \"reply\"\nwith two lines, \\ and \1 \8232 \128512"
    badReply = event bob 1 1001 [to alice] "a bad reply"
    letter1 = event bob 1059 1000 [to alice] "letter 1"
    letter2 = event carol 1059 1001 [to alice] "letter 2"
    request1 = event alice 5 1002 [deletes mistake] "request 1"
    request2 = event alice 5 1003 [deletes letter2] "request 2"
    bobsRequest = event bob 5 1004 [deletes badReply] "Bob's request"
    typing = event alice 20001 1000 [] "typing"
    life = [profile1, note, reply, mistake, profile2, badReply, bobsRequest, letter1, typing, letter2, request1, request2]
    -- Sends some requests, and then all events a second time. So a deleted event has the chance to come back.
    answers relay = do
      reader <- connect relay
      found <- forM requests $ \wanted -> ask relay reader (toJSON ([String "REQ", "a"] ++ wanted))
      again <- mapM (publish relay) life
      foundLater <- ask relay reader (toJSON [String "REQ", "a", object []])
      pure (found, again, foundLater)
    requests =
      [ [object []]
      , [object ["limit" .= (2 :: Int)]]
      , [object ["kinds" .= [0 :: Int]], object ["authors" .= [keyText bob]]]
      , [object ["#p" .= [keyText alice]]]
      , [object ["ids" .= map idText life]]
      , [object ["kinds" .= [1059 :: Int]]]
      ]

-- | An app can overwrite a follow list by mistake. Then the file has the last good one.
keepsOldVersions :: FilePath -> IO [Test]
keepsOldVersions folder = do
  replaced <- twoStartsAfter "replaced" [good, broken]
  deleted <- twoStartsAfter "deleted" [good, broken, request]
  renewed <- twoStartsAfter "renewed" [good, broken, request, new]
  pure
    [ equal "an old list stays in the file, but the relay uses only the newest one" replaced $
        (["good", "broken"], [["broken"], ["broken"]])
    , equal "if the newest list is deleted, the older ones go too, and none comes back" deleted $
        (["request"], [["request"], ["request"]])
    , equal "but they stay if there is a new list before the next start" renewed $
        (["good", "request", "new"], [["new", "request"], ["new", "request"]])
    ]
  where
    good = event alice 3 1 [] "good"
    broken = event alice 3 2 [] "broken"
    request = event alice 5 3 [deletes broken] "request"
    new = event alice 3 4 [] "new"
    -- What the file has after two more starts, and what the relay uses after each of them.
    twoStartsAfter name events = do
      let own = folder </> name
      _ <- session own $ \relay _ -> mapM_ (publish relay) events
      used <- replicateM 2 (fst <$> session own (\_ store -> pure (contents store)))
      kept <- eventsIn (mine own)
      pure (map (.content) kept, used)

-- | Cuts the last line at different places, as a crash can do it.
repairsEnd :: FilePath -> IO [Test]
repairsEnd folder = do
  _ <- session folder $ \relay _ -> mapM_ (publish relay) events
  whole <- B.readFile (mine folder)
  let lineStart = B.length (fst (B8.breakEnd (== '\n') (B.init whole)))
      places = [lineStart + 1, lineStart + 2, (lineStart + B.length whole) `div` 2, B.length whole - 2]
  results <- forM places $ \place -> do
    B.writeFile (mine folder) (B.take place whole)
    ((stored, answer), said) <- session folder $ \relay store -> (,) (contents store) <$> publish relay (last events)
    repaired <- B.readFile (mine folder)
    pure (stored, answer, length said, repaired == whole)
  pure
    [ equal "a cut last line is removed, and the relay takes this event again" results $
        map (const (["two", "one"], [Answer (last events).eventId True ""], 1, True)) places
    ]
  where
    events = [event alice 1 1 [] "one", event alice 1 2 [] "two", event alice 1 3 [] "three"]

-- | Some editors remove the end of the last line.
keepsWholeEnd :: FilePath -> IO [Test]
keepsWholeEnd folder = do
  _ <- session folder $ \relay _ -> mapM_ (publish relay) [one, two]
  whole <- B.readFile (mine folder)
  B.writeFile (mine folder) (B.init whole)
  (stored, said) <- session folder $ \relay store -> contents store <$ publish relay three
  (later, _) <- session folder $ \_ store -> pure (contents store)
  pure
    [ equal "a whole last line without its end is kept" (stored, said) (["two", "one"], [])
    , equal "the next event gets its own line" later ["three", "two", "one"]
    ]
  where
    one = event alice 1 1 [] "one"
    two = event alice 1 2 [] "two"
    three = event alice 1 3 [] "three"

-- | The cleanup needs space for a new file, so it can fail on a full disk. Here, a folder has the name of that file.
startsWithoutCleanup :: FilePath -> IO [Test]
startsWithoutCleanup folder = do
  _ <- session folder $ \relay _ -> mapM_ (publish relay) mistakeAndRequest
  whole <- B.readFile (mine folder)
  createDirectory (mine folder ++ ".new")
  (stored, said) <- session folder $ \_ store -> pure (contents store)
  after <- B.readFile (mine folder)
  pure
    [ equal "the relay also starts when the cleanup fails" stored ["request"]
    , check "it says so" (any ("Could not remove" `isInfixOf`) said)
    , equal "the old file stays as it was" after whole
    ]

stopsAtDamage :: FilePath -> IO [Test]
stopsAtDamage folder = do
  _ <- session folder $ \relay _ -> mapM_ (publish relay) [event alice 1 n [] "note" | n <- [1 .. 3]]
  whole <- B.readFile (mine folder)
  let damaged = case B8.lines whole of
        first : second : rest -> B8.unlines (first : B.drop 10 second : rest) <> "{\"id\":"
        other -> B8.unlines other
  B.writeFile (mine folder) damaged
  problem <- problemOf (session folder (\_ _ -> pure ()))
  untouched <- B.readFile (mine folder)
  pure
    [ check "a damaged line stops the start, and the message has its number" ("Line 2 of " `isInfixOf` problem)
    , equal "the relay does not change this file" untouched damaged
    ]

stopsForOtherOwner :: FilePath -> IO [Test]
stopsForOtherOwner folder = do
  -- At first, the folder has only a reply from Bob, and then also a note from Alice.
  problems <- forM [event bob 1 1 [to alice] "reply", event alice 1 1 [] "note"] $ \e -> do
    _ <- session folder $ \relay _ -> publish relay e
    problemOf (withFiles (const (pure ())) folder (newConfig (key bob)) (\_ _ -> pure ()))
  pure
    [ equal "the relay does not start with the files of another owner" problems $
        map (++ " belongs to another key. Check the key and the folder.") [inbox folder, mine folder]
    ]

-- | The lock works between two programs, so this starts the real one. As long as the new process runs,
-- it also holds all locks of this program, so no other scenario may run at the same time.
usesFolderOnce :: FilePath -> IO [Test]
usesFolderOnce folder = do
  (second, _) <- session folder $ \_ _ -> timeout 5000000 (readCreateProcessWithExitCode program "")
  pure
    [ equal
        "a second relay cannot use the same folder"
        second
        (Just (ExitFailure 1, "", "Another relay already uses the folder " ++ folder ++ ".\n"))
    ]
  where
    program = proc "lazy-pair" [T.unpack (keyText alice), "--data", folder]

-- | A wrong folder must give a message that a person can read.
explainsBadFolder :: FilePath -> IO [Test]
explainsBadFolder folder = do
  B.writeFile (folder </> "file") ""
  problem <- problemOf (session (folder </> "file") (\_ _ -> pure ()))
  pure [check "a file cannot be the folder, and the relay says so" ("Cannot use this folder" `isInfixOf` problem)]

-- | The system lets the relay write only a part of the line, as with a full disk.
-- The limit counts for the whole program, so no other scenario may run at the same time.
undoesHalfWrite :: FilePath -> IO [Test]
undoesHalfWrite folder = do
  _ <- installHandler fileSizeLimitExceeded Ignore Nothing
  withFiles (const (pure ())) folder config $ \files store -> do
    let add e = append files Mine e store
    add one
    before <- B.readFile (mine folder)
    limits <- getResourceLimit ResourceFileSize
    let limited = limits {softLimit = ResourceLimit (fromIntegral (B.length before) + 100)}
    failed <- bracket_ (setResourceLimit ResourceFileSize limited) (setResourceLimit ResourceFileSize limits) $
      try @IOException (add two)
    after <- B.readFile (mine folder)
    add three
    ids <- idsIn (mine folder)
    pure
      [ check "a write that fails in the middle of a line is an error" (isLeft failed)
      , equal "the file is the same as before" after before
      , equal "the next event gets its own line after that" ids (map idText [one, three])
      ]
  where
    one = event alice 1 1 [] "one"
    two = event alice 1 2 [] "two"
    three = event alice 1 3 [] "three"

-- | The connection of a client ends while the relay saves its event.
finishesForLeavingClient :: FilePath -> IO [Test]
finishesForLeavingClient _ = do
  saving <- newEmptyMVar
  relay <- newRelay config (\_ _ _ -> putMVar saving () >> uninterruptibleMask_ (threadDelay 50000)) (emptyStore config)
  withAsync (publish relay note) $ \client -> takeMVar saving >> cancel client
  reader <- connect relay
  stored <- ask relay reader (toJSON [String "REQ", "a", object []])
  pure [equal "an event in the file is also in memory when its client leaves" stored [Found "a" note, EndOfStored "a"]]
  where
    note = event alice 1 1 [] "note"

-- | The first try to save fails, as with a full disk.
survivesFailure :: FilePath -> IO [Test]
survivesFailure _ = do
  isFull <- newIORef True
  let keep _ _ _ = readIORef isFull >>= \full -> when full (ioError (userError "a test, not a real problem"))
  relay <- newRelay config keep (emptyStore config)
  reader <- connect relay
  _ <- ask relay reader (toJSON [String "REQ", "live", object []])
  refused <- publish relay note
  nothing <- ask relay reader (toJSON [String "REQ", "a", object []])
  writeIORef isFull False
  accepted <- publish relay note
  live <- hear reader
  pure
    [ equal "an event that cannot be saved is refused" refused [Answer note.eventId False "error: the relay could not save this event"]
    , equal "nobody sees it, live or stored" nothing [EndOfStored "a"]
    , equal "the relay takes it when saving works again" accepted [Answer note.eventId True ""]
    , equal "then the reader sees it" live [Found "a" note, Found "live" note]
    ]
  where
    note = event alice 1 1 [] "note"

hidesFiles :: FilePath -> IO [Test]
hidesFiles folder = do
  let modes = mapM modeOf [mine folder, inbox folder]
  _ <- session folder $ \relay _ -> mapM_ (publish relay) mistakeAndRequest
  new <- modes
  (_, said) <- session folder (\_ _ -> pure ())
  cleaned <- modes
  pure
    [ equal "only the user can read the files" new [0o600, 0o600]
    , equal "also after a cleanup" (cleaned, length said) ([0o600, 0o600], 1)
    ]

-- | The file has room for 20 replies. When it is full, the newest 18 stay.
cleansFullInbox :: FilePath -> IO [Test]
cleansFullInbox folder = do
  ((sizes, live), said) <- sessionWith small folder $ \relay _ -> do
    sizes <- forM replies $ \e -> publish relay e >> fromIntegral . fileSize <$> getFileStatus (inbox folder)
    (,) sizes <$> everything relay
  ids <- idsIn (inbox folder)
  mode <- modeOf (inbox folder)
  (later, _) <- sessionWith small folder $ \relay _ -> everything relay
  pure
    [ equal "the file is never bigger than its limit, and the relay does not clean it for each event" sizes $
        map (* lineSize) ([1 .. 20] ++ concat (replicate 10 [18, 19, 20]))
    , equal "the relay says so each time" (length said) 10
    , equal "the newest arrivals stay in memory, no matter which time they have" live (map idText (drop 32 replies))
    , equal "the file has them in the order of arrival" (drop 2 ids) (map idText (drop 32 replies))
    , equal "only the user can read the new file" mode 0o600
    , equal "a restart changes nothing" later live
    ]
  where
    replies = take 50 smallReplies

-- | The memory has room for 10 of these events, and the newest 9 stay when it is full. In the file, they are small.
-- But the next start reads the whole file, so it may have only 20 of them.
cleansShortTags :: FilePath -> IO [Test]
cleansShortTags folder = do
  (before, _) <- linesAfterEach (take 40 events)
  (after, _) <- linesAfterEach (drop 40 events)
  pure
    [ equal "many events with short tags do not stay in the file for long" before ([1 .. 20] ++ [9 .. 20] ++ [9 .. 16])
    , equal "also after a restart" after ([10 .. 20] ++ [9])
    ]
  where
    linesAfterEach new = sessionWith settings folder $ \relay _ ->
      forM new $ \e -> publish relay e >> length <$> idsIn (inbox folder)
    events = [event bob 1 n (to alice : replicate 100 ["a"]) "" | n <- [1 .. 52]]
    -- Each event has 102 strings, and each string counts as 64 bytes.
    settings = config {maxInbox = 10 * 102 * 64}

-- | Bob deletes his reply. Later, neither the reply nor his request is in the file.
keepsDeletedAway :: FilePath -> IO [Test]
keepsDeletedAway folder = do
  (first, _) <- sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (bad : request : smallReplies)
    publish relay bad
  ids <- idsIn (inbox folder)
  mode <- modeOf (folder </> "deleted.jsonl")
  (later, _) <- sessionWith small folder $ \relay _ -> publish relay bad
  (last', _) <- sessionWith small folder $ \relay _ -> publish relay bad
  pure
    [ check "the deleted reply and its request are not in the file any more" (all ((`notElem` ids) . idText) [bad, request])
    , equal "the relay still refuses the reply, also after two restarts" [first, later, last'] (replicate 3 [blocked])
    , equal "only the user can read the file with the deleted IDs" mode 0o600
    ]
  where
    bad = event bob 1 1 [to alice] "a bad reply"
    request = event bob 5 2 [deletes bad] ""
    blocked = Answer bad.eventId False "blocked: this event was deleted"

survivesFailedCleanup :: FilePath -> IO [Test]
survivesFailedCleanup folder = do
  ((refused, during, unchanged, accepted), _) <- sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (take 20 smallReplies)
    before <- B.readFile (inbox folder)
    (refused, during) <- cannotReplace (inbox folder) ((,) <$> publish relay next <*> everything relay)
    after <- B.readFile (inbox folder)
    accepted <- publish relay next
    pure (refused, length during, after == before, accepted)
  ids <- idsIn (inbox folder)
  pure
    [ equal "if the cleanup fails, the relay refuses the event" refused [Answer next.eventId False "error: the relay could not save this event"]
    , equal "nothing else changes" (during, unchanged) (18, True)
    , equal "the relay takes the event when the cleanup works again" accepted [Answer next.eventId True ""]
    , equal "then the event is in the file" (length ids, last ids) (18, idText next)
    ]
  where
    next = smallReply 21

-- | The author hears that the request failed, so it must not have an effect later.
forgetsRefusedRequest :: FilePath -> IO [Test]
forgetsRefusedRequest folder = do
  (refused, _) <- sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (take 20 smallReplies)
    cannotReplace (inbox folder) (publish relay request)
  (later, _) <- sessionWith small folder $ \relay _ -> everything relay
  pure
    [ equal "if the cleanup fails, the relay also refuses a deletion request" refused [Answer request.eventId False "error: the relay could not save this event"]
    , check "the event of a refused request is still there after a restart" (idText target `elem` later)
    ]
  where
    target = smallReply 20
    request = event bob 5 1 [deletes target] ""

-- | If the relay cannot save the IDs of deleted events, their requests must stay in the inbox.
savesDeletedIdsFirst :: FilePath -> IO [Test]
savesDeletedIdsFirst folder = do
  (unchanged, _) <- cannotReplace (folder </> "deleted.jsonl") . sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (bad : event bob 5 2 [deletes bad] "" : take 17 smallReplies)
    before <- B.readFile (inbox folder)
    mapM_ (publish relay) (drop 17 smallReplies)
    after <- B.readFile (inbox folder)
    pure (before `B.isPrefixOf` after)
  pure [check "the relay removes no request before it saved the IDs of the deleted events" unchanged]
  where
    bad = event bob 1 1 [to alice] "a bad reply"

-- | For example, the output of the relay goes to a program that does not run any more.
cleansWithoutTerminal :: FilePath -> IO [Test]
cleansWithoutTerminal folder = do
  answers <- withFiles (\_ -> ioError (userError "a test, not a real problem")) folder small $ \files store -> do
    relay <- newRelay small (append files) store
    concat <$> mapM (publish relay) (take 25 smallReplies)
  pure [equal "the relay takes the event after a cleanup, also if it cannot tell its owner" [accepted | Answer _ accepted _ <- answers] (replicate 25 True)]

-- * Helpers

config :: Config
config = newConfig (key alice)

-- | The inbox has room for 20 of the 'smallReplies'.
small :: Config
small = config {maxInbox = 20 * lineSize}

-- | They all have the same size. The later a reply arrives, the older is its time.
smallReplies :: [Event]
smallReplies = map smallReply [1 .. 60]

smallReply :: Int -> Event
smallReply n = event bob 1 (9000 - fromIntegral n) [to alice] "reply"

lineSize :: Int
lineSize = jsonSize (smallReply 1) + 1

mine, inbox :: FilePath -> FilePath
mine folder = folder </> "mine.jsonl"
inbox folder = folder </> "inbox.jsonl"

-- | To replace a file, the relay writes a new one first. Here, a folder has the name of that new file.
cannotReplace :: FilePath -> IO a -> IO a
cannotReplace path = bracket_ (createDirectory new) (removeDirectory new)
  where
    new = path ++ ".new"

modeOf :: FilePath -> IO FileMode
modeOf path = (.&. 0o777) . fileMode <$> getFileStatus path

-- | The IDs of all stored events, newest first.
everything :: Relay -> IO [Text]
everything relay = do
  reader <- connect relay
  messages <- ask relay reader (toJSON [String "REQ", "a", object []])
  pure [idText e | Found _ e <- messages]

withFolder :: (FilePath -> IO a) -> IO a
withFolder = bracket (getTemporaryDirectory >>= \folder -> mkdtemp (folder </> "lazy-pair-")) removeDirectoryRecursive

-- | From one start to the next stop. Also returns what the relay told its owner.
session :: FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
session = sessionWith config

sessionWith :: Config -> FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
sessionWith settings folder use = do
  said <- newIORef []
  result <- withFiles (\line -> modifyIORef said (line :)) folder settings $ \files store -> do
    relay <- newRelay settings (append files) store
    use relay store
  (,) result <$> readIORef said

problemOf :: IO a -> IO String
problemOf action = either (\(Problem text) -> text) (const "no problem") <$> try action

ask :: Relay -> Client -> Value -> IO [RelayMessage]
ask relay client message = receive relay client (Lazy.toStrict (encode message)) >> hear client

-- | The next messages. It never waits for more than five seconds.
hear :: Client -> IO [RelayMessage]
hear client = fromMaybe [Notice "no message came"] <$> timeout 5000000 (nextMessages client)

publish :: Relay -> Event -> IO [RelayMessage]
publish relay e = connect relay >>= \client -> ask relay client (toJSON [String "EVENT", toJSON e])

-- | After these two events, the next start has something to remove.
mistakeAndRequest :: [Event]
mistakeAndRequest = [mistake, event alice 5 2 [deletes mistake] "request"]
  where
    mistake = event alice 1 1 [] "a mistake"

-- | The content of all events, newest first.
contents :: Store -> [Text]
contents = map (.content) . query (const True) [wants []]

eventsIn :: FilePath -> IO [Event]
eventsIn path = mapMaybe decodeStrict . B8.lines <$> B.readFile path

idsIn :: FilePath -> IO [Text]
idsIn path = map idText <$> eventsIn path
