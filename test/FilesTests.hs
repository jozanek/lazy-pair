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
import Relay.Files
import Relay.Hub
import Relay.Store
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix (fileMode, getFileStatus)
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
  _ <- session folder $ \relay _ -> publish relay (event alice 1 1 [] "note")
  problem <- problemOf (withFiles (const (pure ())) folder (key bob) (\_ _ -> pure ()))
  pure
    [ equal "the relay does not start with the files of another owner" problem $
        mine folder ++ " belongs to another key. Check the key and the folder."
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
  withFiles (const (pure ())) folder (key alice) $ \files _ -> do
    append files Mine one
    before <- B.readFile (mine folder)
    limits <- getResourceLimit ResourceFileSize
    let limited = limits {softLimit = ResourceLimit (fromIntegral (B.length before) + 100)}
    failed <- bracket_ (setResourceLimit ResourceFileSize limited) (setResourceLimit ResourceFileSize limits) $
      try @IOException (append files Mine two)
    after <- B.readFile (mine folder)
    append files Mine three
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
  relay <- newRelay config (\_ _ -> putMVar saving () >> uninterruptibleMask_ (threadDelay 50000)) emptyStore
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
  let keep _ _ = readIORef isFull >>= \full -> when full (ioError (userError "a test, not a real problem"))
  relay <- newRelay config keep emptyStore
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
  let modes = mapM (fmap ((.&. 0o777) . fileMode) . getFileStatus) [mine folder, inbox folder]
  _ <- session folder $ \relay _ -> mapM_ (publish relay) mistakeAndRequest
  new <- modes
  (_, said) <- session folder (\_ _ -> pure ())
  cleaned <- modes
  pure
    [ equal "only the user can read the files" new [0o600, 0o600]
    , equal "also after a cleanup" (cleaned, length said) ([0o600, 0o600], 1)
    ]

-- * Helpers

config :: Config
config = Config {owner = key alice}

mine, inbox :: FilePath -> FilePath
mine folder = folder </> "mine.jsonl"
inbox folder = folder </> "inbox.jsonl"

withFolder :: (FilePath -> IO a) -> IO a
withFolder = bracket (getTemporaryDirectory >>= \folder -> mkdtemp (folder </> "lazy-pair-")) removeDirectoryRecursive

-- | From one start to the next stop. Also returns what the relay told its owner.
session :: FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
session folder use = do
  said <- newIORef []
  result <- withFiles (\line -> modifyIORef said (line :)) folder (key alice) $ \files store -> do
    relay <- newRelay config (append files) store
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
