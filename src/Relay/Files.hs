-- | Keeps the events in two files, one JSON event per line, in the order of arrival.
-- A third file has the IDs of events that others sent and deleted.
module Relay.Files
  ( Files
  , withFiles
  , append
  , Problem (..)
  ) where

import Control.Exception (Exception (..), IOException, bracket, bracketOnError, catch, onException, throwIO, try)
import Control.Monad (foldM, unless, when, (>=>))
import Data.Aeson (FromJSON, ToJSON (..), eitherDecodeStrict)
import Data.Aeson.Encoding (fromEncoding)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef
import Foreign.C (CInt (..), throwErrnoIfMinus1Retry_)
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import Nostr.Event
import Relay.Access (File (..))
import Relay.Config
import Relay.Store
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode (..), hClose, openFile)
import System.Posix (Fd (..))
import System.Posix qualified as Posix
import System.Posix.IO.ByteString (fdWrite)

-- | Both files, open for writing.
data Files = Files
  { mine :: !Fd
  , inbox :: !(IORef Fd) -- a new file takes its place when it is full
  , inboxRoom :: !(IORef Int) -- of all lines in the file, also of events that are not in the store any more
  , inboxPath :: !FilePath
  , config :: !Config
  , say :: !(String -> IO ())
  }

-- | The relay cannot start with this folder. The text is for its owner.
newtype Problem = Problem String deriving (Show)

instance Exception Problem where displayException (Problem text) = text

foreign import ccall safe "lazy_pair_sync" c_sync :: CInt -> IO CInt

-- | @withFiles say folder config use@ reads the files, and keeps them open while @use@ runs.
-- It repairs the end of a file after a crash. It removes deleted events, and events from others that have no room.
-- @say@ gets a line of text for each change.
withFiles :: (String -> IO ()) -> FilePath -> Config -> (Files -> Store -> IO a) -> IO a
withFiles say folder config use = bracket (lockFolder folder) hClose $ \_ -> do
  mineEvents <- reverse <$> load say minePath addMine []
  deleted <- load say (deletedPath folder) (\ids eventId -> pure (eventId : ids)) []
  let withMine = foldl' (flip save) (rememberDeleted deleted (emptyStore config)) mineEvents
  -- The file can have more events than the store keeps, and all of them together could need too much memory.
  -- So each event goes to the store before the relay reads the next one.
  (count, store) <- load say inboxPath addOther (0, withMine)
  clean say "deleted events or older versions of them" minePath (length mineEvents) (filter (staysIn store) mineEvents) store
  clean say "old or deleted events" inboxPath count (inboxEvents store) store
  bracket (openAppending minePath) Posix.closeFd $ \mine ->
    bracket (openAppending inboxPath >>= newIORef) (readIORef >=> Posix.closeFd) $ \inbox -> do
      -- If the relay crashed before it synced an event, the event is here, but maybe not on the disk.
      -- When its client sends it again, the answer is only "duplicate", so this is the last chance.
      sync mine
      syncFolder folder -- because the files can be new
      inboxRoom <- newIORef (usedRoom store) -- too low if the cleanup failed, but the limit in bytes still counts then
      use Files {mine, inbox, inboxRoom, inboxPath, config, say} store
  where
    minePath = folder </> "mine.jsonl"
    inboxPath = folder </> "inbox.jsonl"
    isOwner event = event.author == config.owner
    addMine events event
      | isOwner event = pure (event : events)
      | otherwise = wrongKey minePath
    addOther (!count, !store) event
      | isOwner event = wrongKey inboxPath
      | otherwise = pure (count + 1, save event store)
    -- For example, a relay for a test key must not write into the owner's real files.
    -- An empty file does not say whose it is, so this cannot find every mistake.
    wrongKey path = throwIO (Problem (path ++ " belongs to another key. Check the key and the folder."))
    -- Old versions of the owner's events stay in the file, because an app can overwrite a follow list by mistake.
    -- But if the newest version is deleted, the older ones go too. If they stayed, one of them would be the newest
    -- at the next start.
    staysIn store event = obstacle event store `elem` [Just AlreadyStored, Just Outdated]

deletedPath :: FilePath -> FilePath
deletedPath folder = folder </> "deleted.jsonl"

-- | Makes the folder if it is missing. Two relays must not use the same files, so this also takes a lock.
-- The system ends the lock when the program ends, also after a crash.
lockFolder :: FilePath -> IO Handle
lockFolder folder = do
  handle <- (createDirectoryIfMissing True folder >> openFile (folder </> "lock") AppendMode) `catch` explain
  free <- hTryLock handle ExclusiveLock `onException` hClose handle
  if free then pure handle else hClose handle >> throwIO (Problem ("Another relay already uses the folder " ++ folder ++ "."))
  where
    explain problem = throwIO (Problem ("Cannot use this folder: " ++ displayException (problem :: IOException)))

-- | @load say path step start@ gives one line after the other to @step@, together with the result so far.
-- It trusts the events, because the relay checked each one before it wrote it.
load :: FromJSON a => (String -> IO ()) -> FilePath -> (b -> a -> IO b) -> b -> IO b
load say path step start = do
  exists <- doesFileExist path
  bytes <- if exists then B.readFile path else pure ""
  let (complete, end) = B8.breakEnd (== '\n') bytes
  result <- foldM readLine start (filter (not . B.null . snd) (zip [1 ..] (B8.lines complete)))
  case eitherDecodeStrict end of
    _ | B.null end -> pure result
    -- Somebody edited the file, and only the end of the line is missing.
    Right item -> do
      B.appendFile path "\n"
      step result item
    -- A crash left a part of a line.
    Left _ -> do
      Posix.setFileSize path (fromIntegral (B.length complete))
      say ("Removed an incomplete last line (" ++ show (B.length end) ++ " bytes) from " ++ path)
      pure result
  where
    readLine result (number, line) = case eitherDecodeStrict line of
      Right item -> step result item
      Left reason ->
        throwIO . Problem $
          "Line " ++ show (number :: Int) ++ " of " ++ path ++ " is damaged: " ++ reason ++ "\nRepair or remove this line, then start again."

-- | @clean say what path count kept store@ writes the file again, if fewer events are kept than it has now.
-- @what@ tells the owner which events go. The relay can also start when this fails, for example
-- because the disk is full.
clean :: (String -> IO ()) -> String -> FilePath -> Int -> [Event] -> Store -> IO ()
clean say what path count kept store = when (removed > 0) $ do
  done <- try (replaceEvents path kept store >>= Posix.closeFd)
  case done of
    Right () -> say ("Removed " ++ description)
    Left problem -> say ("Could not remove " ++ description ++ ": " ++ displayException (problem :: IOException))
  where
    description = show removed ++ " " ++ what ++ " from " ++ path
    removed = count - length kept

-- | Writes the file again with only these events, and returns it open for writing.
--
-- The next start learns from the old lines which events their authors deleted. The new file does not
-- have these lines, so their IDs must be on the disk first. If not, a deleted event could come back.
-- But the big file is complete before that. If there is no space for it, the relay refuses the newest event,
-- and a refused request must not delete anything at the next start.
replaceEvents :: FilePath -> [Event] -> Store -> IO Fd
replaceEvents path events store = replaceFile path events $ unless (null deleted) $ do
  replaceFile (deletedPath folder) deleted (pure ()) >>= Posix.closeFd
  syncFolder folder
  where
    deleted = deletedByAuthors store
    folder = takeDirectory path

-- | @replaceFile path items finish@ runs @finish@ when the new file is complete, but does not have its place yet.
-- After a crash or an error, also in @finish@, the path has the complete old file or the complete new one.
-- Nothing can fail after the new file has its place. So after an error, the old file is still the right one.
replaceFile :: ToJSON a => FilePath -> [a] -> IO () -> IO Fd
replaceFile path items finish = do
  exists <- doesFileExist path
  -- The owner can change the mode, for example to let a backup user read the file.
  mode <- if exists then Posix.fileMode <$> Posix.getFileStatus path else pure onlyUser
  bracketOnError (Posix.openFd new Posix.WriteOnly appending {Posix.trunc = True}) giveUp $ \fd -> do
    Posix.setFdMode fd mode
    -- Writes blocks of many lines. One write for each event takes three times as long.
    mapM_ (writeAll fd) (Lazy.toChunks (toLazyByteString (foldMap toLine items)))
    sync fd
    finish
    renameFile new path
    pure fd
  where
    new = path ++ ".new"
    giveUp fd = Posix.closeFd fd >> ignoreErrors (removeFile new)

ignoreErrors :: IO () -> IO ()
ignoreErrors action = action `catch` \(_ :: IOException) -> pure ()

toLine :: ToJSON a => a -> Builder
toLine item = fromEncoding (toEncoding item) <> "\n"

openAppending :: FilePath -> IO Fd
openAppending path = Posix.openFd path Posix.WriteOnly appending

appending :: Posix.OpenFileFlags
appending = Posix.defaultFileFlags {Posix.append = True, Posix.creat = Just onlyUser, Posix.cloexec = True}

-- | Only the user who runs the relay can read a new file. It can hold direct messages.
onlyUser :: Posix.FileMode
onlyUser = 0o600

-- | Writes the event to the end of its file. Only one thread at a time may do this.
-- If it fails, for example because the disk is full, the file is the same as before.
-- The store has this event already. If the file for others is full, the relay writes it again from the store.
--
-- An event of the owner is safe from a power loss when this returns. For the events of others,
-- the system decides when it writes them to the disk. So a stranger cannot keep the disk busy.
append :: Files -> File -> Event -> Store -> IO ()
append files file event store = case file of
  Mine -> appendLine files.mine line (sync files.mine)
  Inbox -> appendToInbox files line (roomFor event store) store
  where
    line = Lazy.toStrict (toLazyByteString (toLine event))

-- | The file has two limits: its size, and the room of all its lines together. Events with many short tags are small
-- in the file, but need much room in the store. So the store drops them soon, and the file could keep thousands of them.
-- The next start would read them all, and need about 4 seconds. With the limit for the room, it needs less than 1.
-- This limit is twice the one of the store. If both were the same, strangers could make the relay write the file
-- again for each 150 of these small events.
appendToInbox :: Files -> ByteString -> Int -> Store -> IO ()
appendToInbox files line room store = do
  old <- readIORef files.inbox
  before <- Posix.fileSize <$> Posix.getFdStatus old
  newRoom <- (+ room) <$> readIORef files.inboxRoom
  if fromIntegral before + B.length line <= files.config.maxInbox && newRoom <= 2 * files.config.maxInbox
    then do
      appendLine old line (pure ())
      writeIORef files.inboxRoom newRoom
    else do
      new <- replaceEvents files.inboxPath (inboxEvents store) store
      writeIORef files.inbox new
      writeIORef files.inboxRoom (usedRoom store)
      -- The event is in the file now. An error here must not tell the client something else.
      ignoreErrors $ do
        Posix.closeFd old
        files.say (files.inboxPath ++ " was full. The relay removed deleted events and the oldest events from it.")

appendLine :: Fd -> ByteString -> IO () -> IO ()
appendLine fd line finish = do
  before <- Posix.fileSize <$> Posix.getFdStatus fd
  (writeAll fd line >> finish) `onException` Posix.setFdSize fd before

-- | The system can write less than it gets, so this repeats until everything is written.
writeAll :: Fd -> ByteString -> IO ()
writeAll fd bytes = unless (B.null bytes) $ do
  written <- fdWrite fd bytes
  writeAll fd (B.drop (fromIntegral written) bytes)

-- | Returns when the data is on the disk.
sync :: Fd -> IO ()
sync (Fd fd) = throwErrnoIfMinus1Retry_ "sync" (c_sync fd)

-- | A power loss can lose the name of a new file, if only the file itself is on the disk.
syncFolder :: FilePath -> IO ()
syncFolder folder = bracket (Posix.openFd folder Posix.ReadOnly Posix.defaultFileFlags) Posix.closeFd sync
