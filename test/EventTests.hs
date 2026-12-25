module EventTests (eventTests, exampleTests) where

import Check
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Short qualified as B
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import People

-- | One of the signed examples from the NIPs, and changed copies of it.
exampleTests :: Event -> (String, [Test])
exampleTests example =
  ( "Signed example " ++ T.unpack (T.take 8 (idText example))
  , [ equal "is correct" (checkEvent example) (Right ())
    , check "survives writing and reading" (decode (encode example) == Just example)
    , equal "with other content is refused" (checkEvent changed) wrongId
    , equal "with other content and a new ID is refused" (checkEvent (withNewId changed)) wrongSignature
    , equal "with another time is refused" (checkEvent example {createdAt = example.createdAt + 1}) wrongId
    , equal "with another author is refused" (checkEvent (withNewId example {author = key bob})) wrongSignature
    , equal "with a changed signature is refused" (checkEvent example {signature = changeFirstByte example.signature}) wrongSignature
    , check "with an uppercase ID is not read" (notRead "id" (String (T.toUpper (idText example))))
    , check "with a short ID is not read" (notRead "id" (String (T.drop 2 (idText example))))
    , check "with a letter that is not hex is not read" (notRead "id" (String ("g" <> T.drop 1 (idText example))))
    , check "with kind 65535 is read" (not (notRead "kind" (Number 65535)))
    , check "with a kind above 65535 is not read" (notRead "kind" (Number 65536))
    , check "with a kind below 0 is not read" (notRead "kind" (Number (-1)))
    , check "with half a second is not read" (notRead "created_at" (Number 0.5))
    , check "with an empty tag is not read" (notRead "tags" (toJSON [[] :: [Text]]))
    , check "with null in a tag is not read" (notRead "tags" (toJSON [[String "e", Null]]))
    ]
  )
  where
    changed = example {content = example.content <> " "}
    wrongId = Left "invalid: the event ID is wrong"
    wrongSignature = Left "invalid: the signature is wrong"
    withNewId e = e {eventId = computeId e}
    changeFirstByte (Signature bytes) = Signature (B.map (255 -) (B.take 1 bytes) <> B.drop 1 bytes)
    notRead field value = case toJSON example of
      Object o -> case fromJSON (Object (KeyMap.insert field value o)) of
        Error _ -> True
        Success e -> const False (e :: Event)
      _ -> False

eventTests :: (String, [Test])
eventTests =
  ( "Events"
  , [ -- A Python script computed this ID, with the rules of NIP-01.
      check "special characters give the right ID" $
        Just (computeId special) == readEventId "23d8d4fbc8a854b861a338a9e1bf12bce95babd1ad988ad5b9618e16ad9b26da"
    , equal "the ranges of kinds" (map kindClass [0, 1, 2, 3, 4, 9999, 10000, 19999]) $
        [Replaceable, Regular, Regular, Replaceable, Regular, Regular, Replaceable, Replaceable]
    , equal "the higher ranges of kinds" (map kindClass [20000, 29999, 30000, 39999, 40000]) $
        [Ephemeral, Ephemeral, Addressable, Addressable, Regular]
    , equal "an address can have colons in its last part" (readAddress ("30023:" <> keyText bob <> ":a:b")) $
        Just (Address 30023 (key bob) "a:b")
    , equal "an address without its last colon is not read" (readAddress ("10002:" <> keyText bob)) Nothing
    , equal "an address with a wrong kind is not read" (readAddress ("1x:" <> keyText bob <> ":")) Nothing
    ]
  )
  where
    special =
      Event
        { eventId = EventId ""
        , author = PubKey (B.replicate 31 0 <> "\n")
        , createdAt = 1700000000
        , kind = 1
        , tags = [["t", "a\"b\\c"], ["alt", "line\nbreak", ""]]
        , content = "\n\"\\\r\t\b\f / < > & ' \x7f \xe9 \x2028 \x1f600"
        , signature = Signature ""
        }
