module Main (main) where

import Control.Exception (bracket, catch, throwIO)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket qualified as Socket
import Network.WebSockets (makeListenSocket)
import Nostr.Event (PubKey, readPubKey)
import Nostr.Signature (selfTest)
import Relay.Access (Config (..))
import Relay.Hub (newRelay)
import Relay.Server (serve)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.IO.Error (isAlreadyInUseError)
import Text.Read (readMaybe)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [key] -> withKey key (`run` 8080)
    [key, port] | Just number <- readMaybe port, number > 0, number < 65536 -> withKey key (`run` number)
    _ -> die "Usage: lazy-faire OWNER_KEY [PORT]\n\nOWNER_KEY is your public key, 64 hex characters. PORT is 8080 if you leave it out."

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
run :: PubKey -> Int -> IO ()
run owner port = do
  selfTest
  relay <- newRelay (Config {owner = owner})
  bracket listen Socket.close $ \listening -> do
    putStrLn ("The relay listens on ws://127.0.0.1:" ++ show port)
    putStrLn "It keeps all events only in memory. They are gone when it stops. Stop it with Ctrl+C."
    serve relay listening
  where
    listen = makeListenSocket "127.0.0.1" port `catch` explain
    explain problem
      | isAlreadyInUseError problem = die ("Port " ++ show port ++ " is already in use. Give another one after the key.")
      | otherwise = throwIO problem
