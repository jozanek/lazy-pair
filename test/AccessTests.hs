module AccessTests (accessTests) where

import Check
import Data.Aeson
import Data.ByteString.Lazy qualified as Lazy
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Nostr.Event
import People
import Relay.Access
import Relay.Config
import Relay.Store

-- | Alice owns the relay. The argument is a real envelope from NIP-17.
accessTests :: Event -> [(String, [Test])]
accessTests example = [writeTests example, limitTests, readTests]

now :: Num a => a
now = 1700000000

relay :: Config
relay = newConfig (key alice)

nobody :: Set PubKey
nobody = Set.empty

writeTests :: Event -> (String, [Test])
writeTests example =
  ( "Who may write"
  , [ equal "the owner writes every kind" (map (decide . by alice) [0, 1, 3, 1059, 10002, 30023]) (replicate 6 (SaveTo Mine))
    , equal "others send replies and messages" (map (decide . toAlice) [1, 6, 7, 16, 1059, 1111, 9735]) (replicate 7 (SaveTo Inbox))
    , equal "a comment can name the owner in a P tag" (decide (event bob 1111 now [["P", keyText alice]] "")) (SaveTo Inbox)
    , refused "blocked" "a note with only a P tag" (event bob 1 now [["P", keyText alice]] "")
    , refused "blocked" "a note that is not for the owner" (by bob 1)
    , refused "blocked" "a note for somebody else" (event bob 1 now [to carol] "")
    , refused "blocked" "the owner's key as a second value" (event bob 1 now [["p", keyText carol, keyText alice]] "")
    , refused "blocked" "a follow list that names the owner" (toAlice 3)
    , refused "blocked" "a relay list that names the owner" (toAlice 10002)
    , refused "blocked" "a short-lived event from others" (toAlice 20001)
    , equal "the owner's short-lived event is only forwarded" (decide (by alice 20001)) ForwardOnly
    , equal "a real envelope from NIP-17 goes to the inbox" (accept forExample nobody example.createdAt (emptyStore forExample) example) (SaveTo Inbox)
    , equal "others delete their own reply" (decideWith [reply] (event bob 5 now [deletes reply] "")) (SaveTo Inbox)
    , refusedWith [reply] "blocked" "others delete the reply of somebody else" (event carol 5 now [deletes reply] "")
    , refusedWith [note] "blocked" "others delete the owner's note" (event bob 5 now [deletes note] "")
    , refused "blocked" "others delete an event that is not here" (event bob 5 now [deletes reply] "")
    , equal "a second copy is a duplicate" (decideWith [note] note) (Skip "duplicate: this event is already stored")
    , refusedWith [event alice 5 now [deletes note] ""] "blocked" "an event that was deleted" note
    , refusedWith [event alice 0 now [] "new"] "blocked" "an old version" (event alice 0 (now - 1) [] "old")
    , equal "15 minutes in the future is fine" (decide (event alice 1 (now + 900) [] "")) (SaveTo Mine)
    , refused "invalid" "more than 15 minutes in the future" (event alice 1 (now + 901) [] "")
    , equal "an envelope can be old" (decide (event bob 1059 (now - 172800) [to alice] "")) (SaveTo Inbox)
    , refused "invalid" "a wrong ID" note {content = "changed"}
    , refused "invalid" "a false author" (withNewId (by bob 1) {author = key alice})
    , refused "invalid" "a login event" (by alice 22242)
    , refused "auth-required" "a protected event without a login" protected
    , equal "a protected event from its author" (accept relay (Set.singleton (key alice)) now (emptyStore relay) protected) (SaveTo Mine)
    , check "refused: a protected event from somebody else" $
        "restricted" `startsRefusal` accept relay (Set.singleton (key bob)) now (emptyStore relay) protected
    , refused "blocked" "a repost with a protected event" (repost 6 (jsonText protected))
    , refused "blocked" "a repost of another kind with a protected event" (repost 16 (jsonText protected))
    , refused "blocked" "also if the protected event is not complete" (repost 6 "{\"tags\":[[\"t\",\"a\"],[\"-\"]]}")
    , refused "blocked" "also if the owner reposts it" (event alice 6 now [] (jsonText protected))
    , refused "invalid" "a repost with a wrong ID, before the relay reads the event in it" (repost 6 "") {content = jsonText protected}
    , equal "a repost with a normal event, without one, and with other text" (map (decide . repost 6) [jsonText note, "", "[1", "[[\"-\"]]"]) $
        replicate 4 (SaveTo Inbox)
    , equal "a note can have a protected event in its text" (decide (event bob 1 now [to alice] (jsonText protected))) (SaveTo Inbox)
    ]
  )
  where
    by person kind = event person kind now [] ""
    toAlice kind = event bob kind now [to alice] ""
    note = by alice 1
    reply = toAlice 1
    protected = event alice 1 now [["-"]] ""
    repost kind = event bob kind now [to alice]
    jsonText = T.decodeUtf8 . Lazy.toStrict . encode
    withNewId e = e {eventId = computeId e}
    decide = decideWith []
    decideWith stored = accept relay nobody now (foldl (flip save) (emptyStore relay) stored)
    refused = refusedWith []
    refusedWith stored prefix name e = check ("refused: " ++ name) (prefix `startsRefusal` decideWith stored e)
    startsRefusal prefix decision = case decision of
      Refuse text -> (prefix <> ": ") `T.isPrefixOf` text
      _ -> False
    forExample = newConfig (fromMaybe (error "no receiver") (readPubKey (T.concat (tagValues "p" example))))

limitTests :: (String, [Test])
limitTests =
  ( "Limits for others"
  , [ equal "an event of 64 KiB is fine" (decide (reply 65536)) (SaveTo Inbox)
    , equal "one byte more is refused" (decide (reply 65537)) (Refuse "invalid: this relay takes at most 64 KiB for an event from others")
    , equal "1024 strings in the tags are fine" (decide (withStrings bob 1024)) (SaveTo Inbox)
    , equal "one string more is refused, also in a small event" (decide (withStrings bob 1025)) $
        Refuse "invalid: this relay takes at most 1024 strings in the tags of an event from others"
    , equal "a reply can name 500 people" (decide (event bob 1 now (replicate 500 (to alice)) "")) (SaveTo Inbox)
    , equal "the owner can send more" (map decide [event alice 3 now [] (T.replicate 300000 "a"), withStrings alice 5000]) $
        replicate 2 (SaveTo Mine)
    , equal "events from others have a limit in time" (isLimited relay nobody (reply 1000)) True
    , equal "the owner's events have none" (isLimited relay nobody note) False
    , equal "the owner's key without the owner's signature does not help" (isLimited relay nobody note {content = "changed"}) True
    , equal "after the login, the owner can bring events from others" (isLimited relay (Set.singleton (key alice)) (reply 1000)) False
    , equal "another login does not help" (isLimited relay (Set.singleton (key bob)) (reply 1000)) True
    , equal "30 events at once are fine, one more is not" (inTime (replicate 31 0)) (replicate 30 True ++ [False])
    , equal "an event stops counting after a minute" (inTime ([0 .. 29] ++ [59.9, 60, 60.5, 61])) (replicate 30 True ++ [False, True, False, True])
    , equal "a refused event does not count" (inTime (replicate 30 0 ++ [1 .. 59] ++ replicate 30 60)) (replicate 30 True ++ replicate 59 False ++ replicate 30 True)
    ]
  )
  where
    decide = accept relay nobody now (emptyStore relay)
    inTime = snd . mapAccumL (\earlier time -> maybe (earlier, False) (,True) (countEvent time earlier)) []
    note = event alice 1 now [] ""
    -- A reply that has exactly this many bytes as JSON.
    reply bytes = event bob 1 now [to alice] (T.replicate (bytes - jsonSize (event bob 1 now [to alice] "")) "a")
    -- The first tag has two strings, and the second one has all the others.
    withStrings person count = event person 1 now [to alice, replicate (count - 2) "a"] ""

readTests :: (String, [Test])
readTests =
  ( "Who may read"
  , [ equal "everyone reads notes and replies" (search nobody [["kinds" .= [int 1]]]) ["reply", "note"]
    , equal "no envelope in a request for everything" (search nobody [[]]) ["reply", "note"]
    , equal "no envelope in a request by ID" (search nobody [["ids" .= [idText envelope]]]) []
    , equal "no envelope in a request for the owner's p tag" (search nobody [["#p" .= [keyText alice]]]) ["reply"]
    , equal "no envelope for its sender" (search (Set.singleton (key bob)) [[]]) ["reply", "note"]
    , equal "the owner reads everything after the login" (search (Set.singleton (key alice)) [[]]) ["envelope", "reply", "note"]
    , equal "a request for only envelopes needs a login" (answer nobody [["kinds" .= [int 1059]]]) (Just "auth-required")
    , equal "also together with short-lived envelopes" (answer nobody [["kinds" .= [int 1059, int 21059]]]) (Just "auth-required")
    , equal "another login is not enough" (answer (Set.singleton (key bob)) [["kinds" .= [int 1059]]]) (Just "restricted")
    , equal "the owner's login is enough" (answer (Set.singleton (key alice)) [["kinds" .= [int 1059]]]) Nothing
    , equal "a wider request needs no login" (answer nobody [["kinds" .= [int 1059, int 1]]]) Nothing
    , equal "a second wider filter needs no login" (answer nobody [["kinds" .= [int 1059]], []]) Nothing
    ]
  )
  where
    int = id :: Int -> Int
    envelope = event bob 1059 3 [to alice] "envelope"
    store = foldr save (emptyStore relay) [event alice 1 1 [] "note", event bob 1 2 [to alice] "reply", envelope]
    search logins filters = map (.content) (query (canRead relay logins) (map wants filters) store)
    answer logins = fmap (T.takeWhile (/= ':')) . refuseRequest relay logins . map wants
