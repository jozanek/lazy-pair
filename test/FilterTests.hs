module FilterTests (filterTests) where

import Check
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.Text (Text)
import Data.Text qualified as T
import Nostr.Filter
import People

filterTests :: (String, [Test])
filterTests =
  ( "Filters"
  , [ yes "a filter without conditions" []
    , yes "the right ID" ["ids" .= [idText note]]
    , no "another ID" ["ids" .= [idText other]]
    , yes "one of two authors" ["authors" .= [keyText alice, keyText bob]]
    , no "another author" ["authors" .= [keyText alice]]
    , yes "one of two kinds" ["kinds" .= [1, 7 :: Int]]
    , no "another kind" ["kinds" .= [7 :: Int]]
    , no "an empty list of IDs" ["ids" .= noTexts]
    , no "an empty list of authors" ["authors" .= noTexts]
    , no "an empty list of kinds" ["kinds" .= noTexts]
    , no "an empty list of tag values" ["#t" .= noTexts]
    , yes "one of two tag values" ["#t" .= texts ["nostr", "cats"]]
    , yes "the value of a later tag with this name" ["#t" .= texts ["haskell"]]
    , no "another tag value" ["#t" .= texts ["cats"]]
    , no "the second value inside a tag" ["#t" .= texts ["second"]]
    , no "a tag name in uppercase" ["#T" .= texts ["nostr"]]
    , yes "since the same second" ["since" .= time 1000]
    , no "since one second later" ["since" .= time 1001]
    , yes "until the same second" ["until" .= time 1000]
    , no "until one second earlier" ["until" .= time 999]
    , yes "two conditions that are true" ["authors" .= [keyText bob], "kinds" .= [1 :: Int]]
    , no "two conditions, one is false" ["authors" .= [keyText bob], "kinds" .= [7 :: Int]]
    , yes "limit 0, because live events must still arrive" ["limit" .= time 0]
    , refused "a short ID" ["ids" .= [T.drop 1 (idText note)]]
    , refused "an uppercase author" ["authors" .= [T.replicate 64 "A"]]
    , refused "a short ID in #e" ["#e" .= texts ["abc"]]
    , refused "a short key in #p" ["#p" .= texts ["abc"]]
    , refused "a negative limit" ["limit" .= time (-1)]
    , refused "a kind as text" ["kinds" .= texts ["1"]]
    , refused "an unknown element" ["search" .= T.pack "cats"]
    , refused "a tag name with two letters" ["#tt" .= texts ["cats"]]
    , refused "a tag name that is a digit" ["#1" .= texts ["cats"]]
    ]
  )
  where
    note = event bob 1 1000 [["t", "nostr", "second"], ["t", "haskell"], to alice] "hello"
    other = event bob 1 1000 [] "another note"
    noTexts = [] :: [Text]
    texts = id :: [Text] -> [Text]
    time = id :: Int -> Int
    yes name fields = equal ("matches: " ++ name) (matching fields) (Success True)
    no name fields = equal ("does not match: " ++ name) (matching fields) (Success False)
    refused name fields = check ("is not read: " ++ name) (isError (matching fields))
    isError result = case result of Error _ -> True; Success _ -> False

    matching :: [Pair] -> Result Bool
    matching fields = (`matches` note) <$> fromJSON (object fields)
