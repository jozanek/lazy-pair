-- | The Nostr filter (NIP-01): a client says with it which events it wants.
module Nostr.Filter (Filter (..), matches) where

import Control.Monad (when)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import Nostr.Hex (fromHex)

-- | 'Nothing' means that the client did not ask for this condition.
-- An empty set is different: no event can match it.
data Filter = Filter
  { ids :: !(Maybe (Set EventId))
  , authors :: !(Maybe (Set PubKey))
  , kinds :: !(Maybe (Set Int))
  , tagLists :: !(Map Text (Set Text)) -- the key is the tag name, for example "e" for "#e"
  , since :: !(Maybe Int64)
  , until :: !(Maybe Int64)
  , limit :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | An event must meet all conditions. The limit is not a condition:
-- it only counts for the stored events, so 'Relay.Store.query' uses it.
matches :: Filter -> Event -> Bool
matches wanted event =
  event.eventId `isIn` wanted.ids
    && event.author `isIn` wanted.authors
    && event.kind `isIn` wanted.kinds
    && all hasOneOf (Map.toList wanted.tagLists)
    && maybe True (event.createdAt >=) wanted.since
    && maybe True (event.createdAt <=) wanted.until
  where
    isIn value = maybe True (Set.member value)
    hasOneOf (name, values) = any (`Set.member` values) (tagValues name event)

instance FromJSON Filter where
  parseJSON = withObject "filter" $ \o ->
    Filter
      <$> o .:? "ids"
      <*> o .:? "authors"
      <*> o .:? "kinds"
      <*> readTagLists o
      <*> o .:? "since"
      <*> o .:? "until"
      <*> (o .:? "limit" >>= checkLimit)
    where
      checkLimit n = do
        when (maybe False (< 0) n) $ fail "the limit must not be negative"
        pure n

-- | Reads all elements like @#e@. An element that this relay does not know is an error:
-- without it the filter would match too many events.
readTagLists :: Object -> Parser (Map Text (Set Text))
readTagLists o = Map.fromList . concat <$> traverse readElement (KeyMap.keys o)
  where
    readElement key
      | key `elem` ["ids", "authors", "kinds", "since", "until", "limit"] = pure []
      | Just name <- tagName key = do
          values <- o .: key
          when (name `elem` ["e", "p"] && any (isNothing . fromHex 32) values) $
            fail ("#" ++ T.unpack name ++ " needs 64 lowercase hex characters")
          pure [(name, values)]
      | otherwise = fail ("the filter has an unknown element: " ++ Key.toString key)

tagName :: Key -> Maybe Text
tagName key = case T.unpack (Key.toText key) of
  ['#', letter] | isAsciiLower letter || isAsciiUpper letter -> Just (T.singleton letter)
  _ -> Nothing
