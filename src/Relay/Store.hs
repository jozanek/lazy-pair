-- | All events in memory, with the rules for replacing (NIP-01) and deleting (NIP-09, NIP-59).
module Relay.Store
  ( Store
  , emptyStore
  , size
  , save
  , query
  , find
  , Obstacle (..)
  , obstacle
  ) where

import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Nostr.Event
import Nostr.Filter

-- | The first three maps hold the same events, each for another kind of search.
data Store = Store
  { byId :: !(Map EventId Event)
  , byPosition :: !(Map Position Event)
  , newest :: !(Map Address Event)
  , deletedIds :: !(Map EventId (Set PubKey)) -- who asked for the deletion
  , deletedAddresses :: !(Map Address Int64) -- deleted up to this time
  }

-- | The order of NIP-01: newest first, and for the same time the lowest ID first.
type Position = (Down Int64, EventId)

position :: Event -> Position
position event = (Down event.createdAt, event.eventId)

emptyStore :: Store
emptyStore = Store Map.empty Map.empty Map.empty Map.empty Map.empty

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
        filter (\(_, event) -> matches wanted event && mayRead event) (Map.toAscList store.byPosition)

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
  | event.kind == 5 = applyDeletion event (insert event store)
  | otherwise = insert event (maybe store (`remove` store) (otherVersion event store))

-- | The stored event with the same address. The store never has more than one.
otherVersion :: Event -> Store -> Maybe Event
otherVersion event store = address event >>= \a -> Map.lookup a store.newest

insert :: Event -> Store -> Store
insert event store =
  store
    { byId = Map.insert event.eventId event store.byId
    , byPosition = Map.insert (position event) event store.byPosition
    , newest = maybe id (`Map.insert` event) (address event) store.newest
    }

remove :: Event -> Store -> Store
remove event store =
  store
    { byId = Map.delete event.eventId store.byId
    , byPosition = Map.delete (position event) store.byPosition
    , newest = maybe id Map.delete (address event) store.newest
    }

-- | Remembers what the request deletes, and removes the events that are already here.
-- A deleted event can still arrive later, for example from another relay.
applyDeletion :: Event -> Store -> Store
applyDeletion request store = foldl' (flip remove) remembered (filter (`isDeleted` remembered) targets)
  where
    targetIds = mapMaybe readEventId (tagValues "e" request)
    -- Only the author can delete an address, and the address contains the author.
    targetAddresses =
      [a | Just a@(Address _ owner _) <- map readAddress (tagValues "a" request), owner == request.author]
    targets =
      mapMaybe (`Map.lookup` store.byId) targetIds
        ++ mapMaybe (`Map.lookup` store.newest) targetAddresses
    remembered =
      store
        { deletedIds =
            Map.unionWith
              Set.union
              store.deletedIds
              (Map.fromList [(target, Set.singleton request.author) | target <- targetIds])
        , deletedAddresses =
            Map.unionWith
              max
              store.deletedAddresses
              (Map.fromList [(target, request.createdAt) | target <- targetAddresses])
        }

-- | A deletion request itself cannot be deleted.
isDeleted :: Event -> Store -> Bool
isDeleted event store = event.kind /= 5 && (deletedById || deletedByAddress)
  where
    deletedById = any (any (`elem` mayDelete) . Set.toList) (Map.lookup event.eventId store.deletedIds)
    deletedByAddress = maybe False (event.createdAt <=) (address event >>= (`Map.lookup` store.deletedAddresses))
    -- A one-time key signs an envelope for a direct message, so its receiver may delete it.
    mayDelete
      | event.kind == 1059 = event.author : mapMaybe readPubKey (tagValues "p" event)
      | otherwise = [event.author]
