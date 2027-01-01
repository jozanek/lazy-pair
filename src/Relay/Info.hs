{-# LANGUAGE CPP #-}

-- | The info page: what a client can know about the relay before it connects (NIP-11).
module Relay.Info (infoPage) where

import Data.Aeson
import Data.ByteString.Lazy qualified as Lazy
import Nostr.Message (maxSubIdLength)
import Relay.Access (maxFuture)
import Relay.Config
import Relay.Hub (maxStored, maxSubscriptions)

-- | @infoPage config maxMessage@ is the page as JSON. Only the network knows the biggest size of a message.
infoPage :: Config -> Int -> Lazy.ByteString
infoPage config maxMessage =
  encode . object $
    [ "name" .= String "lazy-pair"
    , "description" .= String "A personal relay. It takes everything from its owner, and replies and direct messages to its owner."
    , "pubkey" .= config.owner
    , -- Only what a relay must do. Add a number here when the relay follows the whole NIP.
      "supported_nips" .= [1, 9, 11, 42, 70 :: Int]
    , "software" .= String "https://github.com/jozanek/lazy-pair"
    , "version" .= String CURRENT_PACKAGE_VERSION -- cabal defines this name
    , "limitation"
        .= object
          [ "max_message_length" .= maxMessage
          , "max_subscriptions" .= maxSubscriptions
          , "max_subid_length" .= maxSubIdLength
          , "max_limit" .= maxStored
          , "default_limit" .= maxStored
          , "created_at_upper_limit" .= maxFuture
          , "restricted_writes" .= True
          ]
    ]
