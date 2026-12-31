module LoginTests (loginTests) where

import Check
import Data.Int (Int64)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Event
import Nostr.Login
import People

loginTests :: [(String, [Test])]
loginTests = [checkTests, urlTests]

checkTests :: (String, [Test])
checkTests =
  ( "The check of a login"
  , [ equal "a right login" (decide right) (Right ())
    , equal "the URL can have another form" (decide (login [["relay", "WSS://Relay.Example.com:443/"], challenge])) (Right ())
    , equal "a second URL of the relay is fine too" (decide (login [["relay", "ws://localhost:8080"], challenge])) (Right ())
    , refused "another kind" (event alice 1 now [relay, challenge] "")
    , refused "the challenge of another connection" (login [relay, ["challenge", "other"]])
    , refused "no challenge" (login [relay])
    , refused "two challenges" (login [relay, challenge, ["challenge", "other"]])
    , refused "the URL of another relay" (login [["relay", "wss://evil.example.com"], challenge])
    , refused "the same host without encryption" (login [["relay", "ws://relay.example.com:443"], challenge])
    , refused "no URL" (login [challenge])
    , refused "two URLs" (login [relay, ["relay", "wss://evil.example.com"], challenge])
    , equal "10 minutes early or late is fine" (map (decide . at) [now - 600, now + 600]) [Right (), Right ()]
    , refused "more than 10 minutes late" (at (now - 601))
    , refused "more than 10 minutes early" (at (now + 601))
    , refused "a false author" (withNewId right {author = key bob})
    , refused "a wrong ID" right {content = "changed"}
    , check "a relay without a URL refuses every login" (isRefused (checkLogin [] "abc" now right))
    ]
  )
  where
    now = 1700000000 :: Int64
    urls = mapMaybe readRelayUrl ["wss://relay.example.com", "ws://localhost:8080"]
    relay = ["relay", "wss://relay.example.com"]
    challenge = ["challenge", "abc"]
    login tags = event alice 22242 now tags ""
    right = login [relay, challenge]
    at time = event alice 22242 time [relay, challenge] ""
    withNewId e = e {eventId = computeId e}
    decide = checkLogin urls "abc" now
    refused name e = check ("refused: " ++ name) (isRefused (decide e))
    isRefused = either ("invalid: " `T.isPrefixOf`) (const False)

urlTests :: (String, [Test])
urlTests =
  ( "The URL of a relay"
  , [ same "wss://a.com" "wss://a.com/"
    , same "wss://a.com" "wss://a.com:443"
    , same "ws://a.com" "ws://a.com:80"
    , same "wss://a.com/x" "WSS://A.com/x/"
    , same "ws://[::1]" "ws://[::1]:80"
    , different "wss://a.com" "ws://a.com"
    , different "wss://a.com" "ws://a.com:443"
    , different "wss://a.com" "wss://b.com"
    , different "wss://a.com" "wss://a.com:8443"
    , different "wss://a.com" "wss://a.com/x"
    , different "wss://a.com/x" "wss://a.com/X"
    , different "ws://localhost:8080" "ws://127.0.0.1:8080"
    ]
      ++ map
        wrong
        [ ""
        , "a.com"
        , "https://a.com"
        , "wss://"
        , "wss:///x"
        , "wss://a.com:"
        , "wss://a.com:0"
        , "wss://a.com:65536"
        , "wss://a.com:x"
        , "wss://a.com:443@evil.com"
        , "wss://a.com@evil.com"
        , "wss://a.com?evil.com"
        , "wss://a.com#evil.com"
        , "wss://a com"
        , "wss://b\252cher.example"
        ]
  )
  where
    same, different :: Text -> Text -> Test
    same a b = check (T.unpack (a <> " is " <> b)) (isRight a && readRelayUrl a == readRelayUrl b)
    different a b = check (T.unpack (a <> " is not " <> b)) (isRight a && isRight b && readRelayUrl a /= readRelayUrl b)
    wrong text = check ("not a URL of a relay: " ++ show text) (isNothing (readRelayUrl text))
    isRight = not . isNothing . readRelayUrl
