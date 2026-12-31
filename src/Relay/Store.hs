{-# LANGUAGE DisambiguateRecordFields #-}

-- | All events in memory, with the rules for replacing (NIP-01) and deleting (NIP-09, NIP-59),
-- and with the size limit for the events from others.
module Relay.Store
  ( Store
  , emptyStore
  , size
  , save
  , query
  , find
  , Obstacle (..)
  , obstacle
  , tagRoom

    -- * For the files
  , inboxEvents
  , arrivalCount
  , deletedByAuthors
  , rememberDeleted
  ) where

import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Nostr.Event
import Nostr.Filter
import Relay.Config

-- | The first three maps hold the same events, each for another kind of search.
data Store = Store
  { config :: !Config
  , byId :: !(Map EventId Event)
  , byPosition :: !(Map Position Event)
  , newest :: !(Map Address Event)
  , arrivals :: !(Seq EventId) -- the events from others, oldest arrival first. Some can be deleted already.
  , usedRoom :: !Int -- by the events from others, see 'roomFor'
  , deletedIds :: !(Set EventId) -- the owner asked for the deletion
  , deletedAddresses :: !(Map Address Int64) -- the owner deleted them up to this time
  , deletedByAuthors :: !(Set EventId) -- events from others that were here, until their authors deleted them
  , deletedInOrder :: !(Seq EventId) -- the same IDs, first deletion first
  }

-- | The order of NIP-01: newest first, and for the same time the lowest ID first.
type Position = (Down Int64, EventId)

position :: Event -> Position
position event = (Down event.createdAt, event.eventId)

emptyStore :: Config -> Store
emptyStore config = Store config Map.empty Map.empty Map.empty Seq.empty 0 Set.empty Map.empty Set.empty Seq.empty

-- | The number of events.
size :: Store -> Int
size store = Map.size store.byId

find :: EventId -> Store -> Maybe Event
find eventId store = Map.lookup eventId store.byId

-- | The stored events that match one of the filters, newest first and each one only once.
-- The first argument says which events this reader may see. It runs before the limit:
-- a hidden event must not take the place of a visible one.
query :: (Event -> Bool) -> [Filter] -> Store -> [Event]
query mayRead filters store = Map.elems (Map.unions (map answer filters))
  where
    answer wanted =
      Map.fromDistinctAscList . maybe id take wanted.limit $
        filter (\(_, event) -> matches wanted event && mayRead event) (Map.toAscList (candidates wanted store))

-- | All stored events that can match the filter, and maybe others too. If the filter names IDs or a few addresses,
-- the store looks these events up. If not, these are all events.
candidates :: Filter -> Store -> Map Position Event
candidates wanted store
  -- Also for thousands of IDs: to read them from the JSON message takes longer than to look them up.
  | Just ids <- wanted.ids =
      inOrder (mapMaybe (`find` store) (toList ids))
  -- The address of an addressable event also has a "d" tag, so author and kind are not enough to look it up.
  | Just authors <- wanted.authors
  , Just kinds <- wanted.kinds
  , all ((== Replaceable) . kindClass) kinds
  , areFew (Set.size authors * Set.size kinds) =
      inOrder (mapMaybe (`Map.lookup` store.newest) [Address kind author "" | kind <- toList kinds, author <- toList authors])
  | otherwise = store.byPosition
  where
    inOrder events = Map.fromList [(position event, event) | event <- events]
    -- One message can name millions of addresses, because each author counts with each kind.
    -- To look up one event takes less time than to read 20 events in order (measured with 100,000 events).
    areFew count = 20 * count <= eventsToRead count
    -- If the filter names more addresses than its limit, reading in order can end early.
    eventsToRead count = case wanted.limit of
      Just most | most < count -> size store * most `div` count
      _ -> size store

-- If GHC copies this function into 'query', a search that reads all events needs 29 % more instructions.
{-# NOINLINE candidates #-}

-- | Why the store does not take an event.
data Obstacle = AlreadyStored | Deleted | Outdated
  deriving (Eq, Show)

obstacle :: Event -> Store -> Maybe Obstacle
obstacle event store
  | Map.member event.eventId store.byId = Just AlreadyStored
  | isDeleted event store = Just Deleted
  | Just current <- otherVersion event store, position current < position event = Just Outdated
  | otherwise = Nothing

-- | Stores the event, if there is no obstacle. It does not check who may write, nor the signature:
-- 'Relay.Access.accept' does that. So the relay can also use 'save' to load its own files.
save :: Event -> Store -> Store
save event store
  | kindClass event.kind == Ephemeral || isJust (obstacle event store) = store
  -- The deletion comes before the insert. If the request needs room, its target can be the oldest event,
  -- and the store must know that this event is deleted, not only gone.
  | event.kind == 5 = insert event (applyDeletion event store)
  | otherwise = insert event (maybe store (`remove` store) (otherVersion event store))

-- | The stored event with the same address. The store never has more than one.
otherVersion :: Event -> Store -> Maybe Event
otherVersion event store = address event >>= \a -> Map.lookup a store.newest

insert :: Event -> Store -> Store
insert event store =
  makeRoom
    store
      { byId = Map.insert event.eventId event store.byId
      , byPosition = Map.insert (position event) event store.byPosition
      , newest = maybe id (`Map.insert` event) (address event) store.newest
      , arrivals = if isFromOwner event store then store.arrivals else store.arrivals |> event.eventId
      , usedRoom = store.usedRoom + roomFor event store
      }

remove :: Event -> Store -> Store
remove event store
  -- A request can name the same event twice, but its room is free only once.
  | Map.notMember event.eventId store.byId = store
  | otherwise =
      store
        { byId = Map.delete event.eventId store.byId
        , byPosition = Map.delete (position event) store.byPosition
        , newest = maybe id Map.delete (address event) store.newest
        , usedRoom = store.usedRoom - roomFor event store
        }

isFromOwner :: Event -> Store -> Bool
isFromOwner event store = event.author == store.config.owner

-- | How much room the event takes from the limit for others: the size of its line in the file,
-- or 'tagRoom' if that is more.
roomFor :: Event -> Store -> Int
roomFor event store
  | isFromOwner event store = 0
  | otherwise = max (jsonSize event + 1) (tagRoom event)

-- | A string in a tag needs about 100 bytes of memory, also when it has only one letter. So each string counts
-- as 64 bytes. If not, a full inbox of events with many short tags could need 2 GB of memory.
tagRoom :: Event -> Int
tagRoom event = 64 * sum (map length event.tags)

-- | Removes the oldest arrivals of others, until the rest needs at most 90 % of the space in the file.
-- The other 10 % are for new lines. Without them, the relay would write the file again for each event.
-- The time inside an event does not count here, because its author can choose it.
makeRoom :: Store -> Store
makeRoom store = case viewl store.arrivals of
  oldest :< later
    | store.usedRoom > store.config.maxInbox `div` 10 * 9 ->
        makeRoom (maybe id remove (find oldest store) store) {arrivals = later}
  _ -> store

-- | The events from others in the order of arrival.
inboxEvents :: Store -> [Event]
inboxEvents store = mapMaybe (`find` store) (toList store.arrivals)

-- | How many events from others arrived and still have their place. A deleted one counts until it would be the oldest.
-- So a new event adds one, except when older ones must go for it.
arrivalCount :: Store -> Int
arrivalCount store = Seq.length store.arrivals

-- | The events from others that their authors deleted, first deletion first. The store also knows them when the request
-- is gone. If not, somebody could send such an event again. Only the newest ones have room, see 'maxDeleted'.
deletedByAuthors :: Store -> [EventId]
deletedByAuthors store = toList store.deletedInOrder

rememberDeleted :: [EventId] -> Store -> Store
rememberDeleted ids store = foldl' remember store ids
  where
    remember known eventId
      | Set.member eventId known.deletedByAuthors = known
      | otherwise =
          forgetFirst
            known
              { deletedByAuthors = Set.insert eventId known.deletedByAuthors
              , deletedInOrder = known.deletedInOrder |> eventId
              }
    forgetFirst known = case viewl known.deletedInOrder of
      first :< later
        | Seq.length known.deletedInOrder > known.config.maxDeleted ->
            known {deletedByAuthors = Set.delete first known.deletedByAuthors, deletedInOrder = later}
      _ -> known

-- | Remembers what the request deletes, and removes the events that are here.
applyDeletion :: Event -> Store -> Store
applyDeletion request store
  | isFromOwner request store = removeAll (filter (`isDeleted` remembered) targets) remembered
  | otherwise = removeAll own (rememberDeleted (map (.eventId) own) store)
  where
    removeAll events from = foldl' (flip remove) from events
    targetIds = mapMaybe readEventId (tagValues "e" request)
    here = mapMaybe (`find` store) targetIds

    -- Others delete only what they signed and what is here. If the store remembered every ID that they name,
    -- they could fill the memory with IDs that do not exist. They never have an event with an address here.
    own = filter (\event -> event.author == request.author && event.kind /= 5) here

    -- An event that the owner deleted can still arrive later, for example from another relay.
    remembered =
      store
        { deletedIds = Set.union (Set.fromList targetIds) store.deletedIds
        , deletedAddresses =
            Map.unionWith max store.deletedAddresses (Map.fromList [(target, request.createdAt) | target <- targetAddresses])
        }
    targets = here ++ mapMaybe (`Map.lookup` store.newest) targetAddresses
    -- Only the author can delete an address, and the address contains the author.
    targetAddresses =
      [a | Just a@(Address _ author _) <- map readAddress (tagValues "a" request), author == request.author]

-- | A deletion request itself cannot be deleted.
isDeleted :: Event -> Store -> Bool
isDeleted event store = event.kind /= 5 && (byOwner || byAuthor || byAddress)
  where
    byOwner = Set.member event.eventId store.deletedIds && (isFromOwner event store || isEnvelopeForOwner)
    byAuthor = Set.member event.eventId store.deletedByAuthors
    byAddress = maybe False (event.createdAt <=) (address event >>= (`Map.lookup` store.deletedAddresses))
    -- A one-time key signs an envelope for a direct message, so its receiver may delete it.
    isEnvelopeForOwner = event.kind == 1059 && store.config.owner `elem` mapMaybe readPubKey (tagValues "p" event)
