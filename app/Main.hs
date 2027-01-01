module Main (main) where

import Control.Exception (bracket, catch, handle, throwIO)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket qualified as Socket
import Network.WebSockets (makeListenSocket)
import Nostr.Event (PubKey, readPubKey)
import Nostr.Login (RelayUrl, readRelayUrl)
import Nostr.Signature (selfTest)
import Relay.Config (Config (..), newConfig)
import Relay.Files (Problem (..), append, withFiles)
import Relay.Hub (Relay, newRelay)
import Relay.Server (serve)
import Relay.Store (emptyStore, size)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.IO.Error (isAlreadyInUseError)
import Text.Read (readMaybe)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case readArguments args of
    Just (key, port, folder, url) -> withKey key $ \owner -> withUrls port url $ \urls ->
      run (newConfig owner) {urls} port folder
    Nothing ->
      die . init . unlines $
        [ "Usage: lazy-pair OWNER_KEY [PORT] [--data FOLDER] [--url URL]"
        , ""
        , "OWNER_KEY is your public key, 64 hex characters. PORT is 8080 if you leave it out."
        , "The relay saves the events in FOLDER. Without it, all events are gone when the relay stops."
        , "URL is the address that your apps use for this relay, if it is not ws://localhost:PORT."
        ]

-- | The key, the port, the folder and the URL.
readArguments :: [String] -> Maybe (String, Int, Maybe FilePath, Maybe String)
readArguments args = do
  (folder, withoutFolder) <- takeOption "--data" args
  (url, rest) <- takeOption "--url" withoutFolder
  case rest of
    [key] -> Just (key, 8080, folder, url)
    [key, port] | Just number <- readMaybe port, number > 0, number < 65536 -> Just (key, number, folder, url)
    _ -> Nothing

-- | The value of this option, if it is there, and all other arguments. 'Nothing' for a mistake.
takeOption :: String -> [String] -> Maybe (Maybe String, [String])
takeOption name args = case break (== name) args of
  (before, _ : value : after)
    | not (null value), not ("--" `isPrefixOf` value), name `notElem` after -> Just (Just value, before ++ after)
  (_, []) -> Just (Nothing, args)
  _ -> Nothing

-- | A login must name the URL of this relay. Without the option, only the local ones are right.
withUrls :: Int -> Maybe String -> ([RelayUrl] -> IO ()) -> IO ()
withUrls port url continue = case traverse (readRelayUrl . T.pack) (maybe local pure url) of
  Just urls -> continue urls
  Nothing -> die "The URL must start with wss:// or ws://, for example wss://relay.example.com."
  where
    local = ["ws://" ++ host ++ ":" ++ show port | host <- ["localhost", "127.0.0.1"]]

withKey :: String -> (PubKey -> IO ()) -> IO ()
withKey key continue = case readPubKey (T.pack key) of
  Just owner -> continue owner
  Nothing
    | "nsec" `T.isPrefixOf` text -> die "This is your secret key. Never give it to a relay."
    | "npub" `T.isPrefixOf` text -> die "Give your public key as 64 lowercase hex characters, not as npub."
    | otherwise -> die "The public key must have 64 lowercase hex characters."
  where
    text = T.pack key :: Text

-- | Listens only on this computer. Other computers cannot connect.
run :: Config -> Int -> Maybe FilePath -> IO ()
run config port folder = do
  selfTest
  case folder of
    Nothing -> do
      putStrLn "All events are gone when the relay stops. To save them, add --data FOLDER."
      newRelay config (\_ _ _ -> pure ()) (emptyStore config) >>= start
    Just path -> handle (\(Problem text) -> die text) . withFiles putStrLn path config $ \files store -> do
      putStrLn ("The relay saves the events in " ++ path ++ ". Events from before: " ++ show (size store))
      newRelay config (append files) store >>= start
  where
    start :: Relay -> IO ()
    start relay = bracket listen Socket.close $ \listening -> do
      putStrLn ("The relay listens on ws://127.0.0.1:" ++ show port ++ ". Stop it with Ctrl+C.")
      serve relay listening
    listen = makeListenSocket "127.0.0.1" port `catch` explain
    explain problem
      | isAlreadyInUseError problem = die ("Port " ++ show port ++ " is already in use. Give another one after the key.")
      | otherwise = throwIO problem
