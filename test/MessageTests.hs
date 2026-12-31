module MessageTests (messageTests) where

import Check
import Data.Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Nostr.Event
import Nostr.Message
import People

messageTests :: (String, [Test])
messageTests =
  ( "Messages"
  , [ equal "EVENT is read" (readMessage (array ["EVENT", toJSON note])) (Right (Publish note))
    , equal "REQ with two filters is read" (readMessage "[\"REQ\",\"a\",{},{\"limit\":3}]") $
        Right (Subscribe "a" [wants [], wants ["limit" .= (3 :: Int)]])
    , equal "CLOSE is read" (readMessage "[\"CLOSE\",\"a\"]") (Right (Unsubscribe "a"))
    , equal "AUTH is read" (readMessage (array ["AUTH", toJSON note])) (Right (LogIn note))
    , check "a login with an ID and an error gets its answer" $
        case readMessage (array ["AUTH", object ["id" .= note.eventId]]) of
          Left (Answer eventId False _) -> eventId == note.eventId
          _ -> False
    , notice "a login that is only a text" "[\"AUTH\",\"abc\"]"
    , equal "a subscription ID can have 64 characters" (readMessage (request (T.replicate 64 "é"))) $
        Right (Subscribe (T.replicate 64 "é") [wants []])
    , notice "a subscription ID with 65 characters" (request (T.replicate 65 "a"))
    , notice "an empty subscription ID" (request "")
    , notice "text that is not JSON" "hello"
    , notice "an object" "{}"
    , notice "an empty array" "[]"
    , notice "an unknown message" "[\"HELLO\",\"a\",{}]"
    , equal "COUNT gets a CLOSED" (readMessage "[\"COUNT\",\"a\",{}]") $
        Left (Closed "a" "unsupported: this relay does not count events")
    , notice "bytes that are not UTF-8" "[\"CLOSE\",\"\xff\"]"
    , notice "an event without an ID" "[\"EVENT\",{\"kind\":1}]"
    , check "an event with an ID and an error gets its answer" $
        case readMessage (array ["EVENT", object ["id" .= note.eventId]]) of
          Left (Answer eventId False reason) -> eventId == note.eventId && "invalid: " `T.isPrefixOf` reason
          _ -> False
    , closed "a request without filters" "[\"REQ\",\"a\"]"
    , closed "a request with a wrong filter" "[\"REQ\",\"a\",{},{\"kinds\":1}]"
    , equal "EVENT is written" (writeMessage (Found "a" note)) $
        "[\"EVENT\",\"a\"," <> encode note <> "]"
    , equal "EOSE is written" (writeMessage (EndOfStored "a")) "[\"EOSE\",\"a\"]"
    , equal "OK is written" (writeMessage (Answer note.eventId True "")) $
        "[\"OK\",\"" <> Lazy.fromStrict (T.encodeUtf8 (idText note)) <> "\",true,\"\"]"
    , equal "CLOSED is written" (writeMessage (Closed "a" "error: x")) "[\"CLOSED\",\"a\",\"error: x\"]"
    , equal "NOTICE is written" (writeMessage (Notice "x")) "[\"NOTICE\",\"x\"]"
    , equal "AUTH is written" (writeMessage (Challenge "x")) "[\"AUTH\",\"x\"]"
    ]
  )
  where
    note = event alice 1 1000 [["t", "nostr"]] "hello"
    array = Lazy.toStrict . encode :: [Value] -> ByteString
    request :: Text -> ByteString
    request subId = array ["REQ", String subId, object []]
    notice name bytes = check ("gets a NOTICE: " ++ name) $ case readMessage bytes of
      Left (Notice _) -> True
      _ -> False
    closed name bytes = check ("gets a CLOSED: " ++ name) $ case readMessage bytes of
      Left (Closed "a" reason) -> "invalid: " `T.isPrefixOf` reason
      _ -> False
