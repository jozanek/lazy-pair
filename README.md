# lazy-pair

> *Laissez faire, laissez passer.*

A small personal Nostr relay in Haskell. The name sounds like *laissez-faire* and joins two ideas: the lazy pair of Haskell and the key pair of Nostr.

Your relay, your rules:

- **Let do:** you write what you want.
- **Let pass:** other people can send you replies and direct messages.

It runs, but only on your own computer. It keeps your events in files. The [issues](https://github.com/jozanek/lazy-pair/issues) show what comes next.

It is a hobby project to learn Nostr. Do not put it on the internet yet: it has no login and no limits for strangers.

## Run

```sh
cabal run exe:lazy-pair -- OWNER_KEY [PORT] [--data FOLDER]
```

`OWNER_KEY` is your public key, 64 hex characters. `PORT` is 8080 if you leave it out. The relay listens only on `127.0.0.1`, so other computers cannot connect.

The relay saves the events in `FOLDER`. Without `--data`, all events are gone when it stops.

## Files

| File | What is in it |
| --- | --- |
| `mine.jsonl` | Your events |
| `inbox.jsonl` | Replies and messages from others |
| `lock` | Empty. It stops a second relay from using the same folder |

Each line is one event in JSON, in the order of arrival. For a backup, copy the folder.

- **Your events:** when a client gets `OK`, the event is on the disk. A power loss does not lose it.
- **Events from others:** the system writes them to the disk a bit later. A power loss can lose the last ones, a crash of the relay cannot.
- **At the start**, the relay removes old versions and deleted events from the files for good. An old version is, for example, your profile before the last change. If the disk is full, the relay leaves them there and starts anyway.
- **After a crash**, the last line can be incomplete. The relay removes it at the next start.
- **If another line is damaged**, the relay does not start. It tells you the number of the line and does not change this file.

## Try it

You need [nak](https://github.com/fiatjaf/nak). These commands use two well-known test keys: `01` is the owner, `02` is a stranger. Never use them for real events.

```sh
cabal run exe:lazy-pair -- 79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798
```

In a second terminal, wait for events:

```sh
nak req --stream ws://localhost:8080
```

In a third terminal, write as the owner, and then as the stranger:

```sh
nak event --sec 01 -c 'hello' ws://localhost:8080
nak event --sec 02 -c 'spam' ws://localhost:8080
```

The first note appears in the second terminal. The relay refuses the second one.

## Code

| Module | What it does |
| --- | --- |
| `Nostr.Event` | The event: JSON, ID, check, kinds, tags |
| `Nostr.Filter` | The filter: which events a client asks for |
| `Nostr.Message` | The messages between client and relay |
| `Nostr.Signature` | The signature check, done by the C library libsecp256k1 |
| `Nostr.Hex` | Lowercase hex text |
| `Relay.Store` | All events in memory: search, newer versions, deletions |
| `Relay.Access` | Who may write, and who may read |
| `Relay.Files` | The files: save, load, repair, clean |
| `Relay.Hub` | The running relay without its network: clients, subscriptions, live events |
| `Relay.Server` | The network: WebSocket connections |

The rules in `Nostr.*`, `Relay.Store` and `Relay.Access` are pure functions. `Relay.Hub` keeps the state in STM.

## Limits

| What | Limit |
| --- | --- |
| Size of one message | 512 KiB, a bigger one ends the connection |
| Subscriptions for each connection | 200 |
| Filters in one request | 100 |
| Stored events for each filter | 500 |
| Waiting messages for a slow client | 1000, then its connection ends |

## Test

```sh
cabal test --test-show-details=direct
```

You need GHC 9.14.1 and cabal. `test/signed-events.jsonl` has three signed example events from NIP-59 and NIP-17. For all other tests, `test/People.hs` signs events with three fixed test keys. Only the tests can sign. `test/FilesTests.hs` starts and stops the relay with files in a temporary folder. `test/ServerTests.hs` starts the relay on a free port and uses real connections.

## Known difference to other programs

NIP-01 says which seven characters to escape in the text for the event ID. All others stay as they are, and this relay follows that. `nostr-tools` (JavaScript) also escapes the other 27 control characters. An event from such a program with such a character gets the answer `invalid: the event ID is wrong`. These characters are very rare in normal text.

## License and sources

This project has the 0BSD license, see [LICENSE](LICENSE).

`cbits/secp256k1/` is bitcoin-core/secp256k1 0.7.1 (MIT license, see its `COPYING`), copied from bitchat's `localPackages/BitSecp256k1`.
