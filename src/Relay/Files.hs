-- | Keeps the events in two files, one JSON event per line, in the order of arrival.
module Relay.Files
  ( Files
  , withFiles
  , append
  , Problem (..)
  ) where

import Control.Exception (Exception (..), IOException, bracket, catch, onException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (eitherDecodeStrict, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as Lazy
import Foreign.C (CInt (..), throwErrnoIfMinus1Retry_)
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import Nostr.Event
import Relay.Access (File (..))
import Relay.Store
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, openFile)
import System.Posix (Fd (..))
import System.Posix qualified as Posix
import System.Posix.IO.ByteString (fdWrite)

-- | Both files, open for writing.
data Files = Files
  { mine :: !Fd
  , inbox :: !Fd
  }

-- | The relay cannot start with this folder. The text is for its owner.
newtype Problem = Problem String deriving (Show)

instance Exception Problem where displayException (Problem text) = text

foreign import ccall safe "lazy_pair_sync" c_sync :: CInt -> IO CInt

-- | @withFiles say folder owner use@ reads both files, and keeps them open while @use@ runs.
-- It repairs the end of a file after a crash, and it removes deleted events.
-- @say@ gets a line of text for each change.
withFiles :: (String -> IO ()) -> FilePath -> PubKey -> (Files -> Store -> IO a) -> IO a
withFiles say folder owner use = bracket (lockFolder folder) hClose $ \_ -> do
  mineEvents <- load say minePath
  -- For example, a relay for a test key must not write into the owner's real files.
  -- An empty file does not say whose it is, so this cannot find every mistake.
  when (any ((/= owner) . (.author)) mineEvents) $
    throwIO (Problem (minePath ++ " belongs to another key. Check the key and the folder."))
  inboxEvents <- load say inboxPath
  let store = foldl' (flip save) emptyStore (mineEvents ++ inboxEvents)
  clean say minePath mineEvents store
  clean say inboxPath inboxEvents store
  withAppending minePath $ \mine -> withAppending inboxPath $ \inbox -> do
    -- If the relay crashed before it synced an event, the event is here, but maybe not on the disk.
    -- When its client sends it again, the answer is only "duplicate", so this is the last chance.
    sync mine
    syncFolder folder -- because the files can be new
    use (Files mine inbox) store
  where
    minePath = folder </> "mine.jsonl"
    inboxPath = folder </> "inbox.jsonl"

-- | Makes the folder if it is missing. Two relays must not use the same files, so this also takes a lock.
-- The system ends the lock when the program ends, also after a crash.
lockFolder :: FilePath -> IO Handle
lockFolder folder = do
  handle <- (createDirectoryIfMissing True folder >> openFile (folder </> "lock") AppendMode) `catch` explain
  free <- hTryLock handle ExclusiveLock `onException` hClose handle
  if free then pure handle else hClose handle >> throwIO (Problem ("Another relay already uses the folder " ++ folder ++ "."))
  where
    explain problem = throwIO (Problem ("Cannot use this folder: " ++ displayException (problem :: IOException)))

-- | The events of a file. It trusts them, because the relay checked each one before it wrote it.
load :: (String -> IO ()) -> FilePath -> IO [Event]
load say path = do
  exists <- doesFileExist path
  bytes <- if exists then B.readFile path else pure ""
  let (complete, end) = B8.breakEnd (== '\n') bytes
  events <- traverse readLine (filter (not . B.null . snd) (zip [1 ..] (B8.lines complete)))
  case eitherDecodeStrict end of
    _ | B.null end -> pure events
    -- Somebody edited the file, and only the end of the line is missing.
    Right event -> do
      B.appendFile path "\n"
      pure (events ++ [event])
    -- A crash left a part of a line.
    Left _ -> do
      Posix.setFileSize path (fromIntegral (B.length complete))
      say ("Removed an incomplete last line (" ++ show (B.length end) ++ " bytes) from " ++ path)
      pure events
  where
    readLine :: (Int, ByteString) -> IO Event
    readLine (number, line) = case eitherDecodeStrict line of
      Right event -> pure event
      Left reason ->
        throwIO . Problem $
          "Line " ++ show number ++ " of " ++ path ++ " is damaged: " ++ reason ++ "\nRepair or remove this line, then start again."

-- | Removes deleted events. The others keep their order. Old versions stay, because an app can overwrite
-- a follow list by mistake. But if the newest version is deleted, the older ones go too.
-- If they stayed, one of them would be the newest at the next start.
--
-- After a crash or an error, the path has the complete old file or the complete new one.
-- So the relay can also start when this fails, for example because the disk is full.
clean :: (String -> IO ()) -> FilePath -> [Event] -> Store -> IO ()
clean say path events store = when (removed > 0) $ do
  done <- try replace
  case done of
    Right () -> say ("Removed " ++ description)
    Left problem -> do
      _ <- try (removeFile new) :: IO (Either IOException ()) -- it can be incomplete, or missing
      say ("Could not remove " ++ description ++ ": " ++ displayException (problem :: IOException))
  where
    replace = do
      -- The owner can change the mode, for example to let a backup user read the file.
      mode <- Posix.fileMode <$> Posix.getFileStatus path
      bracket (Posix.createFile new 0o600) Posix.closeFd $ \fd -> do
        Posix.setFdMode fd mode
        forM_ kept (writeAll fd . toLine)
        sync fd
      renameFile new path
    description = show removed ++ " deleted events or older versions of them from " ++ path
    new = path ++ ".new"
    kept = filter (\event -> obstacle event store `elem` [Just AlreadyStored, Just Outdated]) events
    removed = length events - length kept

toLine :: Event -> ByteString
toLine event = Lazy.toStrict (encode event) <> "\n"

-- | Only the user who runs the relay can read a new file. It can hold direct messages.
withAppending :: FilePath -> (Fd -> IO a) -> IO a
withAppending path = bracket (Posix.openFd path Posix.WriteOnly flags) Posix.closeFd
  where
    flags = Posix.defaultFileFlags {Posix.append = True, Posix.creat = Just 0o600, Posix.cloexec = True}

-- | Writes the event to the end of its file. Only one thread at a time may do this.
-- If it fails, for example because the disk is full, the file is the same as before.
--
-- An event of the owner is safe from a power loss when this returns. For the events of others,
-- the system decides when it writes them to the disk. So a stranger cannot keep the disk busy.
append :: Files -> File -> Event -> IO ()
append files file event = do
  before <- Posix.fileSize <$> Posix.getFdStatus fd
  (writeAll fd (toLine event) >> when (file == Mine) (sync fd)) `onException` Posix.setFdSize fd before
  where
    fd = case file of
      Mine -> files.mine
      Inbox -> files.inbox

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
