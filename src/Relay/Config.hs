-- | What can be different for each relay.
module Relay.Config
  ( Config (..)
  , newConfig
  ) where

import Nostr.Event (PubKey)
import Nostr.Login (RelayUrl)

data Config = Config
  { owner :: !PubKey -- the one person who may write everything
  , urls :: ![RelayUrl] -- the URLs of this relay. A login must name one of them.
  , maxInbox :: !Int -- the file with the events from others never has more bytes
  , maxDeleted :: !Int -- the relay remembers this many IDs of events that others sent and deleted
  }

-- | The normal limits, and no URL, so nobody can log in. Only the tests use other limits.
newConfig :: PubKey -> Config
newConfig owner = Config {owner, urls = [], maxInbox = 100000000, maxDeleted = 100000}
