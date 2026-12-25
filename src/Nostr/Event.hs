-- | The Nostr event (NIP-01): its JSON form, its ID, and the check of both ID and signature.
module Nostr.Event
  ( Event (..)
  , EventId (..)
  , PubKey (..)
  , Signature (..)
  , checkEvent
  , computeId
  , serialize
  , jsonSize

    -- * Kinds
  , KindClass (..)
  , kindClass

    -- * Tags
  , Address (..)
  , address
  , tagValues
  , readAddress
  , readEventId
  , readPubKey
  ) where

import Control.Monad (when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Builder.Prim (char7, eitherB, liftFixedToBounded, word8, (>$<), (>*<))
import Data.ByteString.Internal (w2c)
import Data.ByteString.Lazy qualified as Lazy
import Data.ByteString.Short (ShortByteString, fromShort, toShort)
import Data.Int (Int64)
import Data.List (intersperse)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Read (decimal)
import Nostr.Hex (fromHex, toHex)
import Nostr.Signature (verify)

-- | 32 bytes. Each of the three types holds raw bytes, not hex text.
-- A normal 'ByteString' cannot move in memory, so 32 bytes can keep a whole block of 4 KB alive.
newtype EventId = EventId ShortByteString deriving (Eq, Ord, Show)

-- | 32 bytes.
newtype PubKey = PubKey ShortByteString deriving (Eq, Ord, Show)

-- | 64 bytes.
newtype Signature = Signature ShortByteString deriving (Eq, Ord, Show)

data Event = Event
  { eventId :: !EventId
  , author :: !PubKey
  , createdAt :: !Int64 -- seconds since 1970, chosen by the author
  , kind :: !Int
  , tags :: ![[Text]]
  , content :: !Text
  , signature :: !Signature
  }
  deriving (Eq, Show)

-- | The ID must fit the event, and the author must have signed the ID.
-- 'Left' holds the text for the client.
checkEvent :: Event -> Either Text ()
checkEvent event
  | computeId event /= event.eventId = Left "invalid: the event ID is wrong"
  | not (verify (fromShort key) (fromShort message) (fromShort sig)) = Left "invalid: the signature is wrong"
  | otherwise = Right ()
  where
    PubKey key = event.author
    EventId message = event.eventId
    Signature sig = event.signature

computeId :: Event -> EventId
computeId = EventId . toShort . SHA256.hash . serialize

-- | The exact text that NIP-01 hashes: @[0,pubkey,created_at,kind,tags,content]@.
-- It ignores the ID and the signature of the event.
serialize :: Event -> ByteString
serialize event =
  Lazy.toStrict . Builder.toLazyByteString . list $
    [ "0"
    , string (toHex key)
    , Builder.int64Dec event.createdAt
    , Builder.intDec event.kind
    , list (map (list . map string) event.tags)
    , string event.content
    ]
  where
    PubKey key = event.author
    list items = "[" <> mconcat (intersperse "," items) <> "]"

-- | NIP-01 escapes only these seven characters. The JSON library escapes more of them,
-- and then the ID would be wrong.
--
-- This must be fast, because strangers can send big events with a wrong signature.
-- For a text of 400 KB, it needs less than 1 ms. A version with @T.concatMap@ needed 25 ms.
string :: Text -> Builder
string text = "\"" <> T.encodeUtf8BuilderEscaped (escape >$< eitherB unchanged afterBackslash) text <> "\""
  where
    unchanged = liftFixedToBounded word8
    afterBackslash = liftFixedToBounded (('\\',) >$< char7 >*< char7)
    escape byte = case w2c byte of
      '\n' -> Right 'n'
      '"' -> Right '"'
      '\\' -> Right '\\'
      '\r' -> Right 'r'
      '\t' -> Right 't'
      '\b' -> Right 'b'
      '\f' -> Right 'f'
      _ -> Left byte

-- | The number of the kind says how a relay stores the event.
data KindClass
  = Regular -- keep each one
  | Replaceable -- keep the newest for each author and kind
  | Ephemeral -- never store
  | Addressable -- keep the newest for each author, kind and @d@ tag
  deriving (Eq, Show)

kindClass :: Int -> KindClass
kindClass kind
  | kind == 0 || kind == 3 = Replaceable
  | kind >= 10000 && kind < 20000 = Replaceable
  | kind >= 20000 && kind < 30000 = Ephemeral
  | kind >= 30000 && kind < 40000 = Addressable
  | otherwise = Regular

-- | Kind, author and @d@ tag. All versions of one replaceable event have the same address.
data Address = Address !Int !PubKey !Text deriving (Eq, Ord, Show)

-- | 'Nothing' for an event that has no newer versions.
address :: Event -> Maybe Address
address event = case kindClass event.kind of
  Replaceable -> Just (Address event.kind event.author "")
  Addressable -> Just (Address event.kind event.author (T.concat (take 1 (tagValues "d" event))))
  _ -> Nothing

-- | The first value of each tag with this name. Nostr filters look only at the first value.
tagValues :: Text -> Event -> [Text]
tagValues name event = [value | tag : value : _ <- event.tags, tag == name]

readEventId :: Text -> Maybe EventId
readEventId = fmap EventId . fromHex 32

readPubKey :: Text -> Maybe PubKey
readPubKey = fmap PubKey . fromHex 32

-- | Reads the value of an @a@ tag: @kind:author:d@. The last part can hold more colons.
readAddress :: Text -> Maybe Address
readAddress text = case T.splitOn ":" text of
  kind : key : rest@(_ : _) -> Address <$> readKind kind <*> readPubKey key <*> pure (T.intercalate ":" rest)
  _ -> Nothing
  where
    readKind digits = case decimal digits of
      Right (n, "") | T.length digits <= 5 -> Just n
      _ -> Nothing

instance FromJSON Event where
  parseJSON = withObject "event" $ \o ->
    Event
      <$> o .: "id"
      <*> o .: "pubkey"
      <*> o .: "created_at"
      <*> (o .: "kind" >>= checkKind)
      <*> (o .: "tags" >>= checkTags)
      <*> o .: "content"
      <*> o .: "sig"
    where
      checkKind n = do
        when (n < 0 || n > 65535) $ fail "the kind must be between 0 and 65535"
        pure n
      checkTags ts = do
        when (any null ts) $ fail "a tag must have at least one string"
        pure ts

instance ToJSON Event where
  toJSON = object . fields
  toEncoding = pairs . mconcat . fields

fields :: KeyValue e kv => Event -> [kv]
fields event =
  [ "id" .= event.eventId
  , "pubkey" .= event.author
  , "created_at" .= event.createdAt
  , "kind" .= event.kind
  , "tags" .= event.tags
  , "content" .= event.content
  , "sig" .= event.signature
  ]

-- | The number of bytes of the event as JSON.
jsonSize :: Event -> Int
jsonSize = fromIntegral . Lazy.length . encode

instance FromJSON EventId where parseJSON = parseHex 32 EventId
instance FromJSON PubKey where parseJSON = parseHex 32 PubKey
instance FromJSON Signature where parseJSON = parseHex 64 Signature

instance ToJSON EventId where toJSON (EventId bytes) = toJSON (toHex bytes)
instance ToJSON PubKey where toJSON (PubKey bytes) = toJSON (toHex bytes)
instance ToJSON Signature where toJSON (Signature bytes) = toJSON (toHex bytes)

parseHex :: Int -> (ShortByteString -> a) -> Value -> Parser a
parseHex size wrap = withText "hex text" $ \text ->
  case fromHex size text of
    Just bytes -> pure (wrap bytes)
    Nothing -> fail ("expected " ++ show (2 * size) ++ " lowercase hex characters")
