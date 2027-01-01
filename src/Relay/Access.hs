-- | Who may write to this relay, and who may read from it.
module Relay.Access
  ( File (..)
  , Decision (..)
  , accept
  , maxFuture
  , isLimited
  , countEvent
  , canRead
  , refuseRequest
  ) where

import Control.Monad (when)
import Data.Aeson (decodeStrictText, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Nostr.Event
import Nostr.Filter
import Nostr.Hex (toHex)
import Nostr.Login (loginKind)
import Relay.Config
import Relay.Store

-- | The owner's events and the events from others are in two files.
data File = Mine | Inbox
  deriving (Eq, Show)

-- | What the relay does with a new event. The text is for the client.
data Decision
  = SaveTo File -- store it, and send it to live readers
  | ForwardOnly -- send it to live readers, but do not store it
  | Skip Text -- there is nothing to do, and the answer is still "accepted"
  | Refuse Text
  deriving (Eq, Show)

-- | @accept config logins now store event@. The logins are the keys that this client has proved
-- (NIP-42). The checks go from cheap to expensive, so the signature comes late. Only the check of a repost
-- comes after it: to read 500 KB of JSON takes longer than the signature, and strangers can use the owner's key.
accept :: Config -> Set PubKey -> Int64 -> Store -> Event -> Decision
accept config logins now store event = either id id $ do
  file <- chooseFile config store event
  when (file == Inbox && jsonSize event > maxFromOthers) $
    Left (Refuse "invalid: this relay takes at most 64 KiB for an event from others")
  -- Without this limit, one event of 64 KiB with many short tags could push 1 MB of older events out of the inbox.
  when (file == Inbox && tagRoom event > maxFromOthers) $
    Left (Refuse "invalid: this relay takes at most 1024 strings in the tags of an event from others")
  when (event.kind == loginKind) $
    Left (Refuse "invalid: send a login event with AUTH")
  when (isProtected event.tags && Set.notMember event.author logins) $
    Left . Refuse $
      if Set.null logins
        then "auth-required: only its author may publish this event"
        else "restricted: only its author may publish this event"
  when (event.createdAt > now + maxFuture) $
    Left (Refuse "invalid: the time of this event is too far in the future")
  case obstacle event store of
    Just AlreadyStored -> Left (Skip "duplicate: this event is already stored")
    Just Deleted -> Left (Refuse "blocked: this event was deleted")
    Just Outdated -> Left (Refuse "blocked: a newer version is already stored")
    Nothing -> pure ()
  first Refuse (checkEvent event)
  when (event.kind `elem` [6, 16] && containsProtected event.content) $
    Left (Refuse "blocked: this repost contains a protected event")
  pure (if kindClass event.kind == Ephemeral then ForwardOnly else SaveTo file)

-- | NIP-70: nobody else may copy an event with the tag @["-"]@ to a relay.
isProtected :: [[Text]] -> Bool
isProtected = any ((== ["-"]) . take 1)

-- | A repost can have the other event as JSON in its text. This looks only at the tags,
-- so the event can have a mistake in another place. It stops normal apps, but not a person who wants to hide
-- the event: they can write strange JSON, or put the event into a note.
containsProtected :: Text -> Bool
containsProtected text = maybe False isProtected (decodeStrictText text >>= parseMaybe (withObject "event" (.: "tags")))

chooseFile :: Config -> Store -> Event -> Either Decision File
chooseFile config store event
  | event.author == config.owner = Right Mine
  | event.kind == 5 && deletesOwnEvent = Right Inbox
  | event.kind `elem` inboxKinds && isForOwner = Right Inbox
  | otherwise = Left (Refuse "blocked: this relay takes only replies and messages to its owner")
  where
    PubKey ownerKey = config.owner
    isForOwner =
      toHex ownerKey `elem` tagValues "p" event
        -- A comment names the author of the first post in a "P" tag (NIP-22).
        || event.kind == 1111 && toHex ownerKey `elem` tagValues "P" event
    deletesOwnEvent =
      any ((== event.author) . (.author)) $
        mapMaybe (\target -> readEventId target >>= (`find` store)) (tagValues "e" event)

-- | The time of an event can be this many seconds in the future, because clocks are not exact.
maxFuture :: Int64
maxFuture = 15 * 60

-- | The owner can send bigger events, because real follow lists can have 300 KiB.
maxFromOthers :: Int
maxFromOthers = 64 * 1024

-- | Does this event count for the limit of its connection? The owner can write as fast as they want.
-- After the login, they can also bring many events from others, for example from another relay.
-- Everybody can write the owner's key into an event, so without a login only a correct signature helps.
isLimited :: Config -> Set PubKey -> Event -> Bool
isLimited config logins event =
  Set.notMember config.owner logins && (event.author /= config.owner || isLeft (checkEvent event))

-- | @countEvent now earlier@ adds one event to the times of the earlier ones (in seconds, newest first).
-- 'Nothing' if there are already 30 in the last minute.
countEvent :: Double -> [Double] -> Maybe [Double]
countEvent now earlier
  | length lastMinute >= 30 = Nothing
  | otherwise = Just (now : lastMinute)
  where
    lastMinute = takeWhile (> now - 60) earlier

-- | What other people may send to the owner. Follow lists (kind 3) are not here on purpose:
-- they also name the owner in a @p@ tag, and each follower would store one.
inboxKinds :: [Int]
inboxKinds =
  [ 1 -- notes and replies
  , 6 -- reposts of a note
  , 7 -- reactions
  , 16 -- reposts of something else
  , envelopeKind
  , 1111 -- comments
  , 9735 -- receipts for zaps (payments)
  ]

-- | The envelope of a direct message (NIP-59).
envelopeKind :: Int
envelopeKind = 1059

-- | Everyone may read everything, except the envelopes. Use this for stored and for live events.
canRead :: Config -> Set PubKey -> Event -> Bool
canRead config logins event = event.kind /= envelopeKind || Set.member config.owner logins

-- | A request that asks only for envelopes gets this answer when the owner is not logged in.
-- Any other request gets its events without the envelopes.
--
-- Some clients ask for the short-lived envelopes (kind 21059) in the same filter. This relay never has any,
-- so the answer would be empty, and the client would not know that it must log in.
refuseRequest :: Config -> Set PubKey -> [Filter] -> Maybe Text
refuseRequest config logins filters
  | Set.member config.owner logins || null filters || not (all onlyEnvelopes filters) = Nothing
  | Set.null logins = Just "auth-required: only the owner can read direct messages"
  | otherwise = Just "restricted: only the owner can read direct messages"
  where
    onlyEnvelopes wanted = fmap (Set.delete 21059) wanted.kinds == Just (Set.singleton envelopeKind)
