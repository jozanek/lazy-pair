-- | The login (NIP-42). The relay sends a random text, the challenge. The client signs it together with the URL
-- of the relay, and so it proves its key.
module Nostr.Login
  ( loginKind
  , newChallenge
  , checkLogin

    -- * The URL of a relay
  , RelayUrl
  , readRelayUrl
  ) where

import Control.Monad (guard, unless, when)
import Data.ByteString.Internal (create)
import Data.ByteString.Short (toShort)
import Data.Char (isAlphaNum, isAscii)
import Data.Int (Int64)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read (decimal)
import Data.Word (Word8)
import Foreign.C (CInt (..), CSize (..), throwErrnoIfMinus1_)
import Foreign.Ptr (Ptr)
import Nostr.Event
import Nostr.Hex (toHex)

-- | A client proves its key with this kind. No other client may ever see it.
loginKind :: Int
loginKind = 22242

foreign import ccall unsafe "getentropy"
  c_getEntropy :: Ptr Word8 -> CSize -> IO CInt

-- | 16 random bytes from the system, as hex text. Nobody can guess it, so nobody can prepare a login for it.
newChallenge :: IO Text
newChallenge = toHex . toShort <$> create 16 (\out -> throwErrnoIfMinus1_ "getentropy" (c_getEntropy out 16))

-- | @checkLogin urls challenge now event@. The URLs are the ones of this relay.
-- The checks go from cheap to expensive, so the signature comes last.
--
-- The URL is important: another relay can send our challenge to its own client. The client signs it for the URL
-- of the other relay. Without this check, the other relay could log in here with that event.
checkLogin :: [RelayUrl] -> Text -> Int64 -> Event -> Either Text ()
checkLogin urls challenge now event = do
  when (event.kind /= loginKind) $
    Left "invalid: a login event needs the kind 22242"
  when (tagValues "challenge" event /= [challenge]) $
    Left "invalid: this login has the wrong challenge"
  unless (any (`elem` urls) named) $
    Left "invalid: this login is for the URL of another relay"
  when (event.createdAt < now - 10 * 60 || event.createdAt > now + 10 * 60) $
    Left "invalid: the time of this login is more than 10 minutes wrong"
  checkEvent event
  where
    named = case tagValues "relay" event of
      [url] -> mapMaybe readRelayUrl [url]
      _ -> []

-- | The scheme, the host, the port and the path. Two texts for the same place give the same value,
-- for example @wss://relay.example.com@ and @WSS://Relay.Example.com:443/@.
--
-- The scheme is important, also when the port is the same: with @ws@, everybody in the network of the client
-- can answer in the name of this host.
data RelayUrl = RelayUrl !Text !Text !Int !Text deriving (Eq, Show)

readRelayUrl :: Text -> Maybe RelayUrl
readRelayUrl text = do
  let (start, rest) = T.breakOn "://" text
      scheme = T.toLower start
      (place, path) = T.break (== '/') (T.drop 3 rest)
  normalPort <- lookup scheme [("wss", 443), ("ws", 80)]
  (host, port) <- case T.breakOnEnd ":" place of
    -- The colons in an IPv6 address such as [::1] do not start a port.
    (before, digits) | not (T.null before || "]" `T.isSuffixOf` place) -> (T.dropEnd 1 before,) <$> readPort digits
    _ -> Just (place, normalPort)
  guard (not (T.null host) && T.all isHostChar host)
  pure (RelayUrl scheme (T.toLower host) port (T.dropWhileEnd (== '/') path))
  where
    -- Many clients write a host such as bücher.example as xn--bcher-kva.example, so only this form is right.
    isHostChar c = isAscii c && isAlphaNum c || c `elem` ("-._[]:" :: String)
    readPort digits = case decimal digits of
      Right (port, "") | T.length digits <= 5, port > 0, port < 65536 -> Just port
      _ -> Nothing
