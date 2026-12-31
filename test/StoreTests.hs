module StoreTests (storeTests) where

import Check
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.List (nub, permutations, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import Nostr.Filter
import People
import Relay.Config
import Relay.Store

-- | Alice owns the relay.
storeTests :: [(String, [Test])]
storeTests = [searchTests, compareTests, replaceTests, deleteTests, limitTests]

-- | Saves the events in this order. The answer is the content of all stored events, newest first.
contents :: [Event] -> [Text]
contents = search [[]]

search :: [[Pair]] -> [Event] -> [Text]
search filters = searchIn filters . saveAll

searchIn :: [[Pair]] -> Store -> [Text]
searchIn filters store = map (.content) (query (const True) (map wants filters) store)

saveAll :: [Event] -> Store
saveAll = foldl (flip save) (emptyStore (newConfig (key alice)))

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

-- | The store looks up some events by their ID or address. Its answers must be the same as the answers
-- of a simple search that reads all events. This compares them for each combination of the conditions below.
compareTests :: (String, [Test])
compareTests =
  ( "The same answers as a simple search"
  , [equal name (take 1 (differences (foldl (flip save) (emptyStore config) events))) [] | (name, config, events) <- stores]
  )
  where
    differences store =
      [ (reader, filters)
      | let everything = query (const True) [wants []] store
      , (reader, mayRead) <- readers
      , filters <- requests
      , query mayRead filters store /= simpleSearch mayRead filters everything
      ]
    simpleSearch mayRead filters everything = [e | e <- everything, any (elem e) answers]
      where
        answers = [maybe id take wanted.limit [e | e <- everything, matches wanted e, mayRead e] | wanted <- filters]

    readers :: [(String, Event -> Bool)]
    readers = [("the owner", const True), ("a stranger", \e -> e.kind /= 1059)]
    -- Each filter alone, and each one together with the next one. These two are similar, so they often find the same events.
    requests = map pure oneFilter ++ zipWith (\one next -> [one, next]) oneFilter (drop 1 oneFilter)
    oneFilter =
      [ wants (concat [ids, authors, kinds, tag, time, limit])
      | ids <- [] : map (\events -> ["ids" .= map idText events]) [[], [note], [profile], [article, envelope, note, sameTime, unknown], take 40 many]
      , authors <- [] : map (\people -> ["authors" .= map keyText people]) [[], [alice], [carol, bob]]
      , kinds <- [] : map (\numbers -> ["kinds" .= map number numbers]) [[], [0], [0, 3, 10002], [30023], [0, 30023], [0, 1], [0, 20000]]
      , tag <- [[], ["#d" .= ["5" :: Text]]]
      , time <- [[], ["since" .= number 28], ["until" .= number 28]]
      , limit <- [[], ["limit" .= number 0], ["limit" .= number 1], ["limit" .= number 3]]
      ]
    note = new alice 1 28
    sameTime = new bob 1 28
    profile = new bob 0 30
    article = new carol 30023 25
    envelope = new bob 1059 28
    unknown = new carol 1 99

    normal = newConfig (key alice)
    stores =
      [ ("an empty store", normal, [])
      , ("a few events", normal, [note, profile, article, envelope])
      , ("many events, oldest first", normal, many)
      , ("many events, newest first", normal, reverse many)
      , ("many events and deletions", normal, many ++ deletions)
      , ("a full inbox", normal {maxInbox = 30000}, many ++ deletions)
      ]
    -- At each time, there are 18 events. With fewer than 120 events, the store would never look up six addresses
    -- (two authors with three kinds), because it is faster to read all events then.
    many = [new person kind time | time <- [1 .. 30], person <- [alice, bob, carol], kind <- [0, 1, 3, 1059, 10002, 30023]]
    new person kind time = event person kind time [["d", T.pack (show (time `mod` 10))]] (T.pack (show time))
    deletions = [event person 5 31 [deletes (new person kind time) | kind <- [0, 1, 30023], time <- [25, 30]] "" | person <- [alice, bob]]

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

-- | The events in these tests all have the same size. The later an event arrives, the older is its time.
limitTests :: (String, [Test])
limitTests =
  ( "The limit for events from others"
  , [ equal "the first arrivals go first, no matter which time they have" (keep 3 (map letter [1 .. 5])) ["3", "4", "5"]
    , equal "the owner's events never go" (keep 3 (note : map letter [1 .. 5])) ["note", "3", "4", "5"]
    , equal "the owner's events need no room" (keep 3 (map letter [1 .. 3] ++ [note])) ["note", "1", "2", "3"]
    , equal "a deleted event makes room" (keep 3 (map letter [1 .. 3] ++ [ownerDeletes [1, 2], letter 4, letter 5])) ["request", "3", "4", "5"]
    , equal "but only once" (keep 3 (map letter [1 .. 3] ++ [ownerDeletes [1, 1], letter 4, letter 5])) ["request", "3", "4", "5"]
    , equal "a deletion request can go too" (keep 3 (letter 1 : bobDeletes [1] : map letter [2 .. 4])) ["2", "3", "4"]
    , equal "but its event does not come back" (obstacle (letter 1) (store 3 (letter 1 : bobDeletes [1] : map letter [2 .. 4]))) (Just Deleted)
    , equal "also not when the request itself needs the room" (obstacle (letter 1) (store 1 [letter 1, bobDeletes [1]])) (Just Deleted)
    , equal "an event that went for room can come back" (obstacle (letter 1) (store 3 (map letter [1 .. 5]))) Nothing
    , equal "the store does not remember an unknown ID from others" (obstacle (letter 2) (store 3 [letter 1, bobDeletes [1, 2]])) Nothing
    , equal "it remembers only the newest deletions of others" (map ((`obstacle` twoDeletions) . letter) [1 .. 3]) [Nothing, Just Deleted, Just Deleted]
    , equal "it remembers an unknown ID from the owner" (obstacle (letter 2) (store 3 [ownerDeletes [2]])) (Just Deleted)
    , equal "many short tags count more than their size, because they need more memory" (contentsOf (big [manyTags "1", manyTags "2"])) ["2"]
    , equal "a long text of the same size counts only with its size" (contentsOf (big [longText 1, longText 2])) (map (.content) [longText 2, longText 1])
    , equal "removing such an event makes the same room again" (contentsOf (big (manyTags "1" : deletesMany "1" : map longText [1 .. 9]))) ("request" : map ((.content) . longText) [9, 8 .. 1])
    , equal
        "one request deletes only the own events of its author"
        (keep 9 [letter 1, carols, event carol 5 1000 [deletes (letter 1), deletes carols] "r"])
        ["1", "r"]
    , equal
        "the receiver of a copy cannot delete the owner's copy"
        (keep 9 [shared, event carol 5 1000 [deletes shared] "r"])
        ["shared", "r"]
    ]
  )
  where
    letter n = event bob 1059 (9000 - fromIntegral n) [to alice] (T.pack (show (number n)))
    carols = event carol 1059 5000 [to alice] "c"
    shared = event bob 1059 9000 [to alice, to carol] "shared"
    note = event alice 1 9500 [] "note"
    ownerDeletes targets = event alice 5 9400 (map (deletes . letter) targets) "request"
    -- With "pad" and this kind, one request for one event has the size of a letter.
    bobDeletes targets = event bob 5 1000 (map (deletes . letter) targets) "pad1"
    twoDeletions =
      foldl (flip save) (emptyStore (newConfig (key alice)) {maxDeleted = 2}) $
        concat [[letter n, bobDeletes [n]] | n <- [1 .. 3]]
    -- Both have about 6.5 KB as JSON. With 1000 strings, the first one counts as 64 KB.
    manyTags = event bob 1059 1000 (to alice : replicate 1000 ["a"])
    longText n = event bob 1059 (2000 + n) [to alice] (T.pack (show n) <> T.replicate 6000 "a")
    deletesMany text = event alice 5 9400 [deletes (manyTags text)] "request"
    -- Has 90 KB for events from others.
    big = foldl (flip save) (emptyStore (newConfig (key alice)) {maxInbox = 100000})
    keep count = contentsOf . store count
    contentsOf = searchIn [[]]
    -- Has room for exactly this many letters.
    store count = foldl (flip save) (emptyStore (newConfig (key alice)) {maxInbox = 10 * ((count * (jsonSize (letter 1) + 1) + 8) `div` 9)})
