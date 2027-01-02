# lazy-pair

> *Laissez faire, laissez passer.*

A small personal Nostr relay in Haskell. The name sounds like *laissez-faire* and joins two ideas: the lazy pair of Haskell and the key pair of Nostr.

Your relay, your rules:

- **Let do:** you write what you want.
- **Let pass:** other people can send you replies and direct messages.

It runs, but only on your own computer. With `--data FOLDER`, it keeps your events in files. The [issues](https://github.com/jozanek/lazy-pair/issues) show what comes next.

It is a hobby project to learn Nostr. Do not put it on the internet yet: one request can keep it busy for a long time ([#29](https://github.com/jozanek/lazy-pair/issues/29)).

## Run

```sh
cabal run exe:lazy-pair -- OWNER_KEY [PORT] [--data FOLDER] [--url URL]
```

`OWNER_KEY` is your public key, 64 hex characters. `PORT` is 8080 if you leave it out. The relay listens only on `127.0.0.1`, so other computers cannot connect.

The relay saves the events in `FOLDER`. Without `--data`, all events are gone when it stops. For example:

```sh
cabal run exe:lazy-pair -- OWNER_KEY --data ~/lazy-pair-data
```

Use a folder outside of this repository. The files have messages from other people, and these must not get into a commit.

## Login

Everyone can read everything, except the direct messages (kind 1059). To read them, your app must log in with your key (NIP-42). The relay sends a random text to each new connection, and the app signs it. The login counts until the connection ends.

- **`--url URL`:** the app also signs the URL of the relay, and the relay accepts only its own. Without this check, another relay could use your login here. Without `--url`, only `ws://localhost:PORT` and `ws://127.0.0.1:PORT` are right. If your apps use another URL, give that one, for example `--url wss://relay.example.com`. Then the local ones do not work any more for a login.
- **Without a login**, a request that asks only for direct messages gets an error. A wider request, for example for everything, gets no error, only an answer without the direct messages.
- **After the login**, new direct messages also come to subscriptions from before. For the stored ones, the app must ask again.
- **Other people** can log in too, but they do not see the direct messages. They need it only to publish their own protected events.
- **Protected events** have the tag `["-"]` (NIP-70). The relay takes them only from their author, after a login. It refuses a repost that contains one, also from you.

## Files

| File | What is in it |
| --- | --- |
| `mine.jsonl` | Your events |
| `inbox.jsonl` | Replies and messages from others |
| `deleted.jsonl` | The IDs of events that others sent and deleted later |
| `lock` | Empty. It stops a second relay from using the same folder |

In the first two files, each line is one event in JSON, in the order of arrival. For a backup, copy the folder.

- **Your events:** when a client gets `OK`, the event is on the disk. A power loss does not lose it.
- **Events from others:** the system writes them to the disk a bit later. A power loss can lose the last ones, a crash of the relay cannot. This is also true for your own copies of the direct messages that you send. A one-time key signs each copy, so the relay cannot see that it is from you, and puts it into `inbox.jsonl`. The relay can also refuse these copies when the disk is almost full, as it does with events from others (see below).
- **At the start**, the relay removes deleted events from the files for good. If the disk is full, it leaves them there and starts anyway.
- **Old versions** stay in `mine.jsonl`, for example your follow list before the last change. Clients get only the newest version.
  - To use an old version again, sign it with a new time, for example with `nak event --ts NEW_TIME`.
  - An old version with private data also stays, until you delete it by its ID. If you delete the address, all versions go.
  - If you delete the newest version by its ID, publish a new one before you start the relay again. If not, the older versions go too.
- **`inbox.jsonl` never has more than 100 MB.** The relay keeps the newest 90 MB of events from others, and the oldest arrivals go first. If it refused new events instead, one flood could block all new messages. When the file has 100 MB, or at the next start, the relay writes it again without the events that are gone. The relay does not look at the time inside an event, because its author can choose that time. An event with very many short tags counts more than its size, because it needs more memory.
  - After each start, the terminal shows one line when the first of the oldest events goes.
  - To write the file again, the relay needs space for a second file: up to 90 MB for `inbox.jsonl.new`, and the size of `deleted.jsonl` for `deleted.jsonl.new`. A crash can leave these files there. The next start deletes them.
  - If the disk has no space for this, the relay refuses each event from others that does not fit, and tries again after one minute. Your own events in `mine.jsonl` do not need this second file. After you make space, it can take one more minute until the relay takes events from others again. No restart is necessary.
  - The terminal shows why the relay refuses these events, but the same line at most once in a minute.
- **The limit does not count for `mine.jsonl`.** But it counts for your own copies of the direct messages that you send, because they are in `inbox.jsonl`. If the inbox is full, the oldest of them go too.
- **An event that was here when its author deleted it does not come back**, also when the request is gone from `inbox.jsonl`. But if the event was already gone because the inbox was full, somebody can send it again. When an author deletes an event that is here, the relay keeps its ID in `deleted.jsonl` and in memory. It keeps the newest 100,000 IDs (7 MB in the file), and the oldest deletions go first. After that, somebody can send such an old event again.
- **After a crash**, the last line can be incomplete. The relay removes it at the next start. A full disk can refuse this. Then the relay does not start, and it tells you to make some space.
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

Now send a direct message as the stranger. It is not encrypted here, it only has the right kind. Then read it as the owner:

```sh
nak event --sec 02 -k 1059 -p 79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798 -c 'secret' ws://localhost:8080
nak req --sec 01 --auth -k 1059 ws://localhost:8080
```

With `--sec 02`, the last command gets no message.

The info page (NIP-11) shows the owner's public key, the supported NIPs and the limits:

```sh
nak relay ws://localhost:8080
```

NIP-11 has no field for the smaller limits for others, so they are only in this file (see below).

## Code

| Module | What it does |
| --- | --- |
| `Nostr.Event` | The event: JSON, ID, check, kinds, tags |
| `Nostr.Filter` | The filter: which events a client asks for |
| `Nostr.Login` | The login: the random text, its check, the URL of the relay |
| `Nostr.Message` | The messages between client and relay |
| `Nostr.Signature` | The signature check, done by the C library libsecp256k1 |
| `Nostr.Hex` | Lowercase hex text |
| `Relay.Config` | The owner's key, the URLs of the relay, the size of the inbox, and the number of deleted IDs |
| `Relay.Store` | All events in memory: search, newer versions, deletions, the limit of the inbox |
| `Relay.Access` | Who may write, how much, and who may read |
| `Relay.Files` | The files: save, load, repair, clean |
| `Relay.Hub` | The running relay without its network: clients, subscriptions, live events |
| `Relay.Info` | The info page |
| `Relay.Server` | The network: WebSocket connections, and the answer with the info page |
| `Relay.Stream` | The bytes from a client: limits for the time, the first request, and the parts of a message |
| `Relay.Visitors` | The source of each connection, and the limits for one source |

The rules in `Nostr.*`, `Relay.Store` and `Relay.Access` are pure functions. Only the random text of the login is not. `Relay.Hub` keeps the state in STM.

## Limits

| What | Limit |
| --- | --- |
| Size of one message | 512 KiB, a bigger one ends the connection |
| Subscriptions for each connection | 200 |
| Keys that log in on one connection | 20 |
| Filters in one request | 100 |
| All filters of one connection together | 4 MB of memory. An ID or a key counts as 100 bytes, so 40,000 of them fit |
| Stored events for each filter | 500 |
| Answers with stored events that wait for a slow client | 2. For the next request, the relay waits until the client has read enough. Until then, it reads nothing else from this client, so its events wait too |
| Waiting messages for a slow client | 1000, then its connection ends |
| Connections from one source | 20 at the same time. One more gets the HTTP answer 429 |
| Size of the first request | 16 KiB |
| Parts of one message | 1000, and the last one |

A **source** is one IPv4 address, or one IPv6 network (/64). If the relay runs behind a proxy on the same computer, the proxy must write the address of the client at the end of the header `X-Forwarded-For`. If the proxy does not do this, strangers can avoid the limits: they send the header themselves, with a new address for each connection. Without any header, all clients of the proxy count as one source.

The relay ends a connection when it waits too long for the client:

| The client does not | Time |
| --- | --- |
| Send its complete first request | 10 seconds |
| Send anything or take a message. The relay sends a ping every 50 seconds, and client programs answer it | 5 minutes |
| Take one big message, or up to 10 small ones | 2 minutes |
| Take a whole answer with stored events | 10 minutes |

These limits are only for events from others:

| What | Limit |
| --- | --- |
| Size of one event | 64 KiB |
| Strings in the tags of one event | 1024. A reply can name about 500 people, or fewer if its tags have more than two strings |
| Events from one source | 30 in a minute, also with new connections |
| All stored events together | 90 MB, then the oldest arrivals go |
| Deletion requests | They count only for events of the same author that are here |

If you copy replies from another relay to this one, log in first. Then the limit of 30 in a minute does not count for your connection.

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
