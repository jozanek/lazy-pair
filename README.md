# lazy-faire

> *Laissez faire, laissez passer.*

A small personal Nostr relay in Haskell, a lazy language. Your relay, your rules:

- **Let do:** you write what you want.
- **Let pass:** other people can send you replies and direct messages.

It does not run yet: there is no network and no file. Done so far: steps 1 and 2 of 7 (the event, the rules).

## Code

| Module | What it does |
| --- | --- |
| `Nostr.Event` | The event: JSON, ID, check, kinds, tags |
| `Nostr.Filter` | The filter: which events a client asks for |
| `Nostr.Signature` | The signature check, done by the C library libsecp256k1 |
| `Nostr.Hex` | Lowercase hex text |
| `Relay.Store` | All events in memory: search, newer versions, deletions |
| `Relay.Access` | Who may write, and who may read |

All rules are pure functions.

## Test

```sh
cabal test --test-show-details=direct
```

You need GHC 9.14.1. `test/signed-events.jsonl` has three signed example events from NIP-59 and NIP-17. For all other tests, `test/People.hs` signs events with three fixed test keys. Only the tests can sign.

## Known difference to other programs

NIP-01 says which seven characters to escape in the text for the event ID. All others stay as they are, and this relay follows that. `nostr-tools` (JavaScript) also escapes the other 27 control characters. An event from such a program with such a character gets the answer `invalid: the event ID is wrong`. These characters are very rare in normal text.

## Sources

`cbits/secp256k1/` is bitcoin-core/secp256k1 0.7.1 (MIT license, see its `COPYING`), copied from bitchat's `localPackages/BitSecp256k1`.
