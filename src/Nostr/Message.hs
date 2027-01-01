-- | The messages between a client and the relay (NIP-01). Each one is a JSON array.
module Nostr.Message
  ( SubId
  , maxSubIdLength
  , ClientMessage (..)
  , RelayMessage (..)
  , readMessage
  , writeMessage
  ) where

import Data.Aeson
import Data.Aeson.Types (parseEither, parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import Nostr.Filter

-- | The client chooses this name for a subscription.
type SubId = Text

-- | In characters, not in bytes.
maxSubIdLength :: Int
maxSubIdLength = 64

data ClientMessage
  = Publish Event
  | Subscribe SubId [Filter]
  | Unsubscribe SubId
  | LogIn Event
  deriving (Eq, Show)

data RelayMessage
  = Found SubId Event
  | EndOfStored SubId -- from here on, 'Found' brings only new events
  | Answer EventId Bool Text -- was the published event or the login accepted?
  | Closed SubId Text -- the relay refused or ended the subscription
  | Notice Text
  | Challenge Text -- the client signs this text to log in
  deriving (Eq, Show)

writeMessage :: RelayMessage -> Lazy.ByteString
writeMessage message = case message of
  Found subId event -> encode (text "EVENT", subId, event)
  EndOfStored subId -> encode (text "EOSE", subId)
  Answer eventId accepted reason -> encode (text "OK", eventId, accepted, reason)
  Closed subId reason -> encode (text "CLOSED", subId, reason)
  Notice reason -> encode (text "NOTICE", reason)
  Challenge challenge -> encode (text "AUTH", challenge)
  where
    text = id :: Text -> Text

-- | 'Left' is the answer to a message that the relay cannot use.
readMessage :: ByteString -> Either RelayMessage ClientMessage
readMessage bytes = case decodeStrict bytes of
  Just [String "EVENT", value] ->
    first (refuseEvent value) (Publish <$> parseEither parseJSON value)
  Just [String "AUTH", value] ->
    first (refuseEvent value) (LogIn <$> parseEither parseJSON value)
  Just (String "REQ" : String subId : filters)
    | T.null subId || T.length subId > maxSubIdLength -> Left (Notice "invalid: a subscription ID needs 1 to 64 characters")
    | null filters -> Left (Closed subId "invalid: a request needs at least one filter")
    | otherwise -> first (Closed subId . invalid) (Subscribe subId <$> traverse (parseEither parseJSON) filters)
  Just [String "CLOSE", String subId] -> Right (Unsubscribe subId)
  -- NIP-45 needs this answer to a refused COUNT. After a NOTICE, a client can wait forever.
  Just (String "COUNT" : String queryId : _) -> Left (Closed queryId "unsupported: this relay does not count events")
  _ -> Left (Notice "invalid: this relay understands only EVENT, REQ, CLOSE and AUTH")
  where
    invalid problem = "invalid: " <> T.pack problem
    -- A client waits for the answer to its event, so answer with the ID if there is one.
    refuseEvent value problem = case parseMaybe (withObject "event" (.: "id")) value of
      Just eventId -> Answer eventId False (invalid problem)
      Nothing -> Notice (invalid problem)
