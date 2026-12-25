-- | What can be different for each relay.
module Relay.Config
  ( Config (..)
  , newConfig
  ) where

import Nostr.Event (PubKey)

data Config = Config
  { owner :: !PubKey -- the one person who may write everything
  , maxInbox :: !Int -- the file with the events from others never has more bytes
  }

-- | The normal limits. Only the tests use others.
newConfig :: PubKey -> Config
newConfig owner = Config {owner, maxInbox = 100000000}
