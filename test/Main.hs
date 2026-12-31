module Main (main) where

import AccessTests (accessTests)
import Check
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import EventTests (eventTests, exampleTests)
import FilesTests (filesTests)
import FilterTests (filterTests)
import LoginTests (loginTests)
import MessageTests (messageTests)
import Nostr.Signature (selfTest)
import ServerTests (memoryTests, serverTests)
import StoreTests (storeTests)
import VisitorsTests (visitorsTests)

main :: IO ()
main = do
  selfTest
  text <- B.readFile "test/signed-events.jsonl"
  -- One seal (NIP-59) and two envelopes (NIP-17).
  examples@[_, envelope, _] <- either fail pure (traverse eitherDecodeStrict (B8.lines text))
  files <- filesTests
  visitors <- visitorsTests
  live <- serverTests
  memory <- memoryTests
  runTests $
    map exampleTests examples
      ++ [eventTests, filterTests, messageTests]
      ++ loginTests
      ++ storeTests
      ++ accessTests envelope
      ++ files
      ++ [visitors]
      ++ live
      ++ [memory]
