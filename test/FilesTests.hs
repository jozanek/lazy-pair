-- | Starts and stops the relay with real files, but without a network.
module FilesTests (filesTests) where

import Check
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (cancel, mapConcurrently, withAsync)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (IOException, bracket, bracket_, try, uninterruptibleMask_)
import Control.Monad (forM, forM_, replicateM, when)
import Data.Aeson
import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (fromRight, isLeft)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf)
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
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory, removeDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Error (ioeGetFileName)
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
  alone <- mapM withFolder [undoesHalfWrite, namesFullFile, usesFolderOnce]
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
      , saysProblemOnce
      , answersWithoutTerminal
      , hidesFiles
      , cleansFullInbox
      , keepsDeletedAway
      , forgetsFirstDeleted
      , survivesFailedCleanup
      , deletesOldNewFiles
      , tellsFirstDrop
      , forgetsRefusedRequest
      , savesDeletedIdsFirst
      , cleansWithoutTerminal
      ]
  pure [("Files", concat (alone ++ together))]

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
      reader <- join relay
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

-- | The system lets the relay write only a part of the line.
undoesHalfWrite :: FilePath -> IO [Test]
undoesHalfWrite folder =
  withFiles (const (pure ())) folder config $ \files store -> do
    let add e = append files Mine e store
    add one
    before <- B.readFile (mine folder)
    failed <- withMaxFileSize (B.length before + 100) (try @IOException (add two))
    after <- B.readFile (mine folder)
    add three
    ids <- idsIn (mine folder)
    pure
      [ check "a write that fails in the middle of a line is an error" (isLeft failed)
      , equal "the error has the name of the file" (either ioeGetFileName (const Nothing) failed) (Just (mine folder))
      , equal "the file is the same as before" after before
      , equal "the next event gets its own line after that" ids (map idText [one, three])
      ]
  where
    one = event alice 1 1 [] "one"
    two = event alice 1 2 [] "two"
    three = event alice 1 3 [] "three"

-- | A cleanup writes two files. Here, the first one has enough space, but the second one has not.
namesFullFile :: FilePath -> IO [Test]
namesFullFile folder = do
  _ <- session folder $ \relay _ -> mapM_ (publish relay) [bobsMistake, bobsDeletion]
  B.writeFile (deletedFile folder) (B8.unlines (map (Lazy.toStrict . encode . idText) smallReplies))
  (_, said) <- withMaxFileSize 2000 (session folder (\_ _ -> pure ()))
  pure [equal "the relay says which file has no space" (map ("deleted.jsonl.new: " `isInfixOf`) said) [True]]

-- | The connection of a client ends while the relay saves its event.
finishesForLeavingClient :: FilePath -> IO [Test]
finishesForLeavingClient _ = do
  saving <- newEmptyMVar
  relay <- newRelay config (\_ _ _ -> putMVar saving () >> uninterruptibleMask_ (threadDelay 50000)) (emptyStore config)
  withAsync (publish relay note) $ \client -> takeMVar saving >> cancel client
  reader <- join relay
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
  reader <- join relay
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

-- | Strangers can cause the same problem again and again. If the relay always said it, a log file could fill the disk.
saysProblemOnce :: FilePath -> IO [Test]
saysProblemOnce _ = do
  time <- newIORef 0
  problem <- newIORef ""
  said <- newIORef []
  let keep _ _ _ = readIORef problem >>= ioError . userError
  relay <- newRelayWith (readIORef time) (\text -> modifyIORef said (text :)) config keep (emptyStore config)
  -- For each problem, the relay refuses one event. The result is what it says about them.
  let linesAt now problems = do
        writeIORef time now
        writeIORef said []
        forM_ problems $ \text -> writeIORef problem text >> publish relay (event alice 1 1 [] "note")
        reverse <$> readIORef said
      twoProblems = concat (replicate 10 ["a", "b"])
  first <- linesAt 1000 twoProblems
  tooEarly <- linesAt 1059 twoProblems
  later <- linesAt 1060 twoProblems
  many <- linesAt 2000 numbers
  again <- linesAt 2000 (take 1 numbers)
  pure
    [ equal "20 refused events with two problems give two lines" first (map line ["a", "b"])
    , equal "in the next minute, the relay does not say them again" tooEarly []
    , equal "after the minute, it says each one once more" later (map line ["a", "b"])
    , equal "it says every new problem at once" many (map line numbers)
    , equal "it does not remember 100 lines, so strangers cannot fill the memory" again (map line (take 1 numbers))
    ]
  where
    line text = "Problem: user error (" ++ text ++ ")"
    numbers = map show [1 .. 100 :: Int]

-- | For example, the log file is on the same full disk.
answersWithoutTerminal :: FilePath -> IO [Test]
answersWithoutTerminal _ = do
  works <- newIORef False
  said <- newIORef []
  let failing = ioError (userError "a test, not a real problem")
      say line = readIORef works >>= \ok -> if ok then modifyIORef said (line :) else failing
  relay <- newRelayWith (pure 0) say config (\_ _ _ -> failing) (emptyStore config)
  answer <- try @IOException (publish relay note)
  writeIORef works True
  _ <- publish relay note
  later <- readIORef said
  pure
    [ equal "a client gets its answer, also if the relay cannot print the problem" (fromRight [] answer) $
        [Answer note.eventId False "error: the relay could not save this event"]
    , equal "the relay prints the problem when this works again, without waiting for a minute" (length later) 1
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
    , equal "the relay says so each time" (length (filter ("was full" `isInfixOf`) said)) 10
    , equal "the newest arrivals stay in memory, no matter which time they have" live (map idText (drop 32 replies))
    , equal "the file has them in the order of arrival" (drop 2 ids) (map idText (drop 32 replies))
    , equal "only the user can read the new file" mode 0o600
    , equal "a restart changes nothing" later live
    ]
  where
    replies = take 50 smallReplies

-- | Bob deletes his reply. Later, neither the reply nor his request is in the file.
keepsDeletedAway :: FilePath -> IO [Test]
keepsDeletedAway folder = do
  (first, _) <- sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (bobsMistake : bobsDeletion : smallReplies)
    publish relay bobsMistake
  ids <- idsIn (inbox folder)
  mode <- modeOf (deletedFile folder)
  (later, _) <- sessionWith small folder $ \relay _ -> publish relay bobsMistake
  (last', _) <- sessionWith small folder $ \relay _ -> publish relay bobsMistake
  pure
    [ check "the deleted reply and its request are not in the file any more" (all ((`notElem` ids) . idText) [bobsMistake, bobsDeletion])
    , equal "the relay still refuses the reply, also after two restarts" [first, later, last'] (replicate 3 [blocked])
    , equal "only the user can read the file with the deleted IDs" mode 0o600
    ]
  where
    blocked = Answer bobsMistake.eventId False "blocked: this event was deleted"

-- | The relay remembers only two deleted IDs here. After each start, Bob deletes one more reply, and then the start
-- of the next session writes the file.
forgetsFirstDeleted :: FilePath -> IO [Test]
forgetsFirstDeleted folder = do
  files <- forM (take 4 smallReplies) $ \target -> do
    _ <- sessionWith two folder $ \relay _ -> mapM_ (publish relay) [target, event bob 5 1 [deletes target] ""]
    _ <- sessionWith two folder $ \_ _ -> pure ()
    length . B8.lines <$> B.readFile (deletedFile folder)
  (answers, _) <- sessionWith two folder $ \relay _ -> concat <$> mapM (publish relay) (take 4 smallReplies)
  pure
    [ equal "the file with the deleted IDs never has more lines than its limit" files [1, 2, 2, 2]
    , equal "the relay forgets the first deletions first, also after restarts" [accepted | Answer _ accepted _ <- answers] [True, True, False, False]
    ]
  where
    two = small {maxDeleted = 2}

-- | With a full disk, a try to clean the file can take long, and the owner's notes wait for it.
-- So the relay must not try again for each new event.
survivesFailedCleanup :: FilePath -> IO [Test]
survivesFailedCleanup folder = do
  time <- newIORef 1000
  ((refused, during, tooEarly, own, unchanged, accepted), said) <- sessionWithClock (readIORef time) small folder $ \relay _ -> do
    mapM_ (publish relay) (take 20 smallReplies)
    before <- B.readFile (inbox folder)
    (refused, during) <- cannotReplace (inbox folder) ((,) <$> publish relay next <*> everything relay)
    -- From here on, a cleanup would work.
    tooEarly <- forM [1000, 1059] $ \now -> writeIORef time now >> publish relay next
    own <- publish relay note
    after <- B.readFile (inbox folder)
    writeIORef time 1060
    accepted <- publish relay next
    pure (refused, length during, tooEarly, own, after == before, accepted)
  ids <- idsIn (inbox folder)
  pure
    [ equal "if the cleanup fails, the relay refuses the event" refused (answer "error: the relay could not save this event")
    , equal "in the next minute, it does not try the cleanup again" tooEarly $
        replicate 2 (answer "error: the relay has no room for this event now, try again later")
    , equal "but it takes the owner's note" own [Answer note.eventId True ""]
    , equal "nothing else changes" (during, unchanged) (18, True)
    , equal "after the minute, the relay takes the event" accepted [Answer next.eventId True ""]
    , equal "then the event is in the file" (length ids, last ids) (18, idText next)
    , equal "the relay says one line about the cleanup, and one about the events after it" (length (filter ("Problem: " `isPrefixOf`) said)) 2
    ]
  where
    next = smallReply 21
    note = event alice 1 1 [] "note"
    answer reason = [Answer next.eventId False reason]

-- | A hard stop during a cleanup leaves the new files, and they can fill the disk. The start can need this space
-- to repair a last line. So the relay must delete them before it reads the files. Here, it stops at a damaged line.
deletesOldNewFiles :: FilePath -> IO [Test]
deletesOldNewFiles folder = do
  forM_ newFiles $ \path -> B.writeFile path "from a crash"
  B.writeFile (mine folder) "damaged\n"
  problem <- problemOf (session folder (\_ _ -> pure ()))
  left <- mapM doesFileExist newFiles
  pure
    [ equal "the relay deletes the new files of a crash before it reads the old ones" ("Line 1 of " `isInfixOf` problem, left) (True, [False, False, False])
    ]
  where
    newFiles = map (++ ".new") [mine folder, inbox folder, deletedFile folder]

-- | The memory has room for 18 replies.
tellsFirstDrop :: FilePath -> IO [Test]
tellsFirstDrop folder = do
  told <- forM [bobsMistake : bobsDeletion : take 17 smallReplies, take 2 (drop 17 smallReplies), take 1 (drop 19 smallReplies)] $ \events -> do
    (_, said) <- sessionWith small folder $ \relay _ -> mapM_ (publish relay) events
    pure (length (filter ("no more room" `isInfixOf`) said))
  pure [equal "after each start, the relay says once that it drops events, but not for a deleted event" told [0, 1, 1]]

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
  (unchanged, _) <- cannotReplace (deletedFile folder) . sessionWith small folder $ \relay _ -> do
    mapM_ (publish relay) (bobsMistake : bobsDeletion : take 17 smallReplies)
    before <- B.readFile (inbox folder)
    mapM_ (publish relay) (drop 17 smallReplies)
    after <- B.readFile (inbox folder)
    pure (before `B.isPrefixOf` after)
  pure [check "the relay removes no request before it saved the IDs of the deleted events" unchanged]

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

-- | A reply to Alice, and Bob's request to delete it.
bobsMistake, bobsDeletion :: Event
bobsMistake = event bob 1 1 [to alice] "a bad reply"
bobsDeletion = event bob 5 2 [deletes bobsMistake] ""

mine, inbox, deletedFile :: FilePath -> FilePath
mine folder = folder </> "mine.jsonl"
inbox folder = folder </> "inbox.jsonl"
deletedFile folder = folder </> "deleted.jsonl"

-- | The system lets the relay write only files up to this size, as with a full disk.
-- The limit counts for the whole program, so no other scenario may run at the same time.
withMaxFileSize :: Int -> IO a -> IO a
withMaxFileSize bytes use = do
  _ <- installHandler fileSizeLimitExceeded Ignore Nothing
  limits <- getResourceLimit ResourceFileSize
  let limited = limits {softLimit = ResourceLimit (fromIntegral bytes)}
  bracket_ (setResourceLimit ResourceFileSize limited) (setResourceLimit ResourceFileSize limits) use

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
  reader <- join relay
  messages <- ask relay reader (toJSON [String "REQ", "a", object []])
  pure [idText e | Found _ e <- messages]

withFolder :: (FilePath -> IO a) -> IO a
withFolder = bracket (getTemporaryDirectory >>= \folder -> mkdtemp (folder </> "lazy-pair-")) removeDirectoryRecursive

-- | From one start to the next stop. Also returns what the relay told its owner.
session :: FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
session = sessionWith config

sessionWith :: Config -> FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
sessionWith = sessionWithClock (pure 0)

-- | The clock gives the time in seconds, for the files and for the relay.
sessionWithClock :: IO Double -> Config -> FilePath -> (Relay -> Store -> IO a) -> IO (a, [String])
sessionWithClock clock settings folder use = do
  said <- newIORef []
  let say line = modifyIORef said (line :)
  result <- withFilesAndClock clock say folder settings $ \files store -> do
    relay <- newRelayWith clock say settings (append files) store
    use relay store
  (,) result <$> readIORef said

problemOf :: IO a -> IO String
problemOf action = either (\(Problem text) -> text) (const "no problem") <$> try action

-- | Returns the whole answer. A long one comes in pieces, and only the last piece does not end with an event.
ask :: Relay -> Client -> Value -> IO [RelayMessage]
ask relay client message = receive relay client (Lazy.toStrict (encode message)) >> pieces
  where
    pieces = do
      piece <- hear client
      case reverse piece of
        Found _ _ : _ -> (piece ++) <$> pieces
        _ -> pure piece

-- | The next messages. It never waits for more than five seconds.
hear :: Client -> IO [RelayMessage]
hear client = fromMaybe [Notice "no message came"] <$> timeout 5000000 (nextMessages client)

-- | A new client that has already read the challenge for the login. Each one has its own source.
join :: Relay -> IO Client
join relay = newTVarIO [] >>= connect relay >>= \client -> client <$ nextMessages client

publish :: Relay -> Event -> IO [RelayMessage]
publish relay e = join relay >>= \client -> ask relay client (toJSON [String "EVENT", toJSON e])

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
