module Main (main) where

import Check
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as B8
import EventTests (eventTests, exampleTests)
import Nostr.Signature (selfTest)

main :: IO ()
main = do
  selfTest
  text <- B.readFile "test/signed-events.jsonl"
  -- One seal (NIP-59) and two envelopes (NIP-17).
  examples <- either fail pure (traverse eitherDecodeStrict (B8.lines text))
  runTests (map exampleTests examples ++ [eventTests])
