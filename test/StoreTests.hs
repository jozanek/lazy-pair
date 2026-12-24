module StoreTests (storeTests) where

import Check
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.List (nub, permutations, sort)
import Data.Text (Text)
import Nostr.Event
import People
import Relay.Store

storeTests :: [(String, [Test])]
storeTests = [searchTests, replaceTests, deleteTests]

-- | Saves the events in this order. The answer is the content of all stored events, newest first.
contents :: [Event] -> [Text]
contents = search [[]]

search :: [[Pair]] -> [Event] -> [Text]
search filters events = map (.content) (query (const True) (map wants filters) (saveAll events))

saveAll :: [Event] -> Store
saveAll = foldl (flip save) emptyStore

number :: Int -> Int
number = id

searchTests :: (String, [Test])
searchTests =
  ( "Search in the store"
  , [ equal "newest first" (contents [first, third, second]) ["3", "2", "1"]
    , equal "same time: lowest ID first" (map (.eventId) sameTime) (sort (map (.eventId) twins))
    , equal "the limit keeps the newest" (search [["limit" .= number 2]] numbers) ["3", "2"]
    , equal "limit 0 gives nothing" (search [["limit" .= number 0]] numbers) []
    , equal "each filter has its own limit" (search [["limit" .= number 1], ["until" .= number 1]] numbers) ["3", "1"]
    , equal "two filters give an event only once" (search [[], ["kinds" .= [number 1]]] numbers) ["3", "2", "1"]
    , equal "no filters give nothing" (search [] numbers) []
    , equal "a hidden event does not use the limit" (map (.content) visible) ["2"]
    , equal "an event is stored only once" (contents [first, first]) ["1"]
    ]
  )
  where
    first = event alice 1 1 [] "1"
    second = event alice 1 2 [] "2"
    third = event alice 1 3 [] "3"
    numbers = [first, second, third]
    twins = [event alice 1 5 [] text | text <- ["a", "b", "c", "d", "e"]]
    sameTime = query (const True) [wants []] (saveAll twins)
    visible = query (\e -> e.content /= "3") [wants ["limit" .= number 1]] (saveAll numbers)

replaceTests :: (String, [Test])
replaceTests =
  ( "Newer versions"
  , [ everyOrder "a newer profile (0) replaces the old one" [event alice 0 1 [] "old", event alice 0 2 [] "new"] ["new"]
    , everyOrder "a newer follow list (3) replaces the old one" [event alice 3 1 [] "old", event alice 3 2 [] "new"] ["new"]
    , everyOrder "a newer relay list (10002) replaces the old one" [event alice 10002 1 [] "old", event alice 10002 2 [] "new"] ["new"]
    , everyOrder "a newer article (30023) with the same d tag replaces the old one" [article 1 "x" "old", article 2 "x" "new"] ["new"]
    , everyOrder "an article with another d tag stays" [article 1 "x" "one", article 2 "y" "two"] ["two", "one"]
    , everyOrder "no d tag is the same as an empty one" [event alice 30023 1 [] "old", article 2 "" "new"] ["new"]
    , everyOrder "same time: the lowest ID wins" [twin1, twin2] [lowest.content]
    , everyOrder "another author does not replace it" [event alice 0 1 [] "Alice", event bob 0 2 [] "Bob"] ["Bob", "Alice"]
    , everyOrder "another kind does not replace it" [event alice 0 1 [] "profile", event alice 3 2 [] "list"] ["list", "profile"]
    , everyOrder "a note (1) never replaces a note" [event alice 1 1 [] "one", event alice 1 2 [] "two"] ["two", "one"]
    , equal "an old version has an obstacle" (obstacle (article 1 "x" "old") (saveAll [article 2 "x" "new"])) (Just Outdated)
    , equal "a short-lived event (20000) is not stored" (contents [event alice 20000 1 [] "typing"]) []
    ]
  )
  where
    article time name = event alice 30023 time [["d", name]]
    twin1 = event alice 0 1 [] "a"
    twin2 = event alice 0 1 [] "b"
    lowest = if twin1.eventId < twin2.eventId then twin1 else twin2

-- | The result must not depend on which event arrives first.
everyOrder :: String -> [Event] -> [Text] -> Test
everyOrder name events expected = equal name (nub (map contents (permutations events))) [expected]

deleteTests :: (String, [Test])
deleteTests =
  ( "Deleted events"
  , [ everyOrder "the author deletes a note, and the request stays" [note, event alice 5 9 [deletes note] "request"] ["request"]
    , everyOrder "another person cannot delete it" [note, event bob 5 9 [deletes note] "request"] ["request", "note"]
    , equal "it does not come back" (contents [note, event alice 5 9 [deletes note] "request", note]) ["request"]
    , equal "it has an obstacle" (obstacle note (saveAll [event alice 5 9 [deletes note] "request"])) (Just Deleted)
    , everyOrder
        "a false request does not stop the real one"
        [note, event bob 5 8 [deletes note] "false", event alice 5 9 [deletes note] "real"]
        ["real", "false"]
    , everyOrder "a request cannot be deleted" [request, event alice 5 9 [deletes request] "second"] ["second", "request"]
    , everyOrder "one request deletes two notes" [note, note2, event alice 5 9 [deletes note, deletes note2] "request"] ["request"]
    , everyOrder "a request with a time before the note still works" [note, event alice 5 1 [deletes note] "request"] ["request"]
    , everyOrder "an address deletes the article of the same second" [article 9 "old", byAddress alice] ["request"]
    , everyOrder "an address keeps a later version" [article 5 "old", byAddress alice, article 10 "new"] ["new", "request"]
    , everyOrder
        "the later of two address requests counts"
        [article 6 "old", event alice 5 3 [articleTag] "early", event alice 5 9 [articleTag] "late"]
        ["late", "early"]
    , everyOrder "another person cannot delete an address" [article 5 "old", byAddress bob] ["request", "old"]
    , everyOrder "the receiver deletes an envelope" [envelope, event alice 5 9 [deletes envelope] "request"] ["request"]
    , everyOrder "another person cannot delete an envelope" [envelope, event carol 5 9 [deletes envelope] "request"] ["request", "envelope"]
    , everyOrder "the receiver cannot delete a normal reply" [reply, event alice 5 9 [deletes reply] "request"] ["request", "reply"]
    , everyOrder
        "every order of six events gives the same result"
        [note, event alice 5 8 [deletes note] "request 1", envelope, event alice 5 9 [deletes envelope] "request 2", reply, article 10 "new"]
        ["new", "request 2", "request 1", "reply"]
    ]
  )
  where
    note = event alice 1 5 [] "note"
    note2 = event alice 1 6 [] "note 2"
    request = event alice 5 6 [] "request"
    envelope = event bob 1059 5 [to alice] "envelope"
    reply = event bob 1 5 [to alice] "reply"
    article time = event alice 30023 time [["d", "a:b"]]
    articleTag = ["a", "30023:" <> keyText alice <> ":a:b"]
    byAddress person = event person 5 9 [articleTag] "request"
