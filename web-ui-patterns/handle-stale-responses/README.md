# Handle stale responses

**A late network answer overwrites a newer state.** The same small page, a
searchable list of users with a "New user" dialog, written four times: Elm,
Angular, plain React, then React + Relay. All four talk to one server that can
make answers come back out of order.

Each front end has a naive version, which shows the bug, and one file per
technique that fixes it, so that the approaches can be read and compared side
by side. Plain React comes before Relay, to tell what belongs to React from
what Relay adds (its store, its network layer).

This started from a real bug met in a Relay app: scenario 2 below.

## The two scenarios

Five seed users, chosen so that each keystroke shows a different list:

| Search | List             |
| ------ | ---------------- |
| (empty) | ABC, ABD, Bob, Jane, John |
| `a`    | ABC, ABD, Jane   |
| `ab`   | ABC, ABD         |
| `abc`  | ABC              |

1. **The search.** Type `a`, `b`, `c`: three requests leave, in that order.
   The answers come back in another order, say `a`, `c`, then `b`. The list
   now shows ABC and ABD (the answer for `ab`) while the field says `abc`.
2. **The dialog.** Type a search, then open "New user" while the search is
   still on its way, and save. The creation answers the list re-read under
   the page's search (only the server knows what the filtered list now
   holds), so the new user shows up. Then the old search answer lands, and the
   new user disappears.

No debounce: it would hide the problem, not solve it.

## Running it

```sh
nvm use         # Node 24, from .nvmrc
make install
make dev        # foreman: the server and the four front ends
```

Then open <http://127.0.0.1:4400/>, which links to every page. To open the
editor: `code handle-stale-responses.code-workspace`.

| Process | URL                   | Pages                                   |
| ------- | --------------------- | --------------------------------------- |
| server  | http://127.0.0.1:4400 | REST, GraphQL, the list of pages        |
| elm     | http://127.0.0.1:4401 | one `.html` page per technique          |
| angular | http://127.0.0.1:4402 | `?v=<technique>`                        |
| react   | http://127.0.0.1:4403 | `?v=<technique>`                        |
| relay   | http://127.0.0.1:4404 | `?v=<technique>`                        |

## The server

`server/`: Node 24 + TypeScript, no build and no framework. The data lives in
memory and goes back to the seed on restart, or on `make reset`.

- `GET /api/users?search=…` and `POST /api/users {name, search}`, for Elm,
  Angular and React. The `POST` answers `{users}`: the list re-read under the
  page's search.
- `POST /graphql`, for Relay. `createUser` does the same through its payload:
  `createUser { query { users(search: …) } }`. The schema is
  `server/src/schema.graphql`, which Relay's compiler reads directly.

**Latency.** Each request makes two trips, drawn at random: the way in to the
store, then the way back. The store is read or written in between. A request
sent first can therefore reach the store last, and answer first or last. The
log shows the three moments:

```
21:01:34.025  #1   → GET  /api/users search="ab"  (reaches the store in 346ms)
21:01:34.372  #1     handled          (answer lands in 239ms)
21:01:34.614  #1   ← answered [ABC, ABD]
```

A request cancelled by the client is still handled by the server; the log
says so (`✗ cancelled by the client before its answer`).

The latency can be changed while the server runs:

| Command                   | Effect                                                         |
| ------------------------- | -------------------------------------------------------------- |
| `make scenario-1`         | a 2-character search answers 1 s late: type `abc`              |
| `make scenario-2`         | a 2-character search answers 10 s late: type `ab`, then create |
| `make scenario-2-inbound` | the same delay, but on the way in: the search reads after the write |
| `make random`             | every leg drawn at random (up to 1.5 s)                        |
| `make fixed`              | every answer 400 ms after the request: slow but in order       |
| `make none`               | no delay                                                       |
| `make reset`              | back to the five seed users                                    |

Or directly: `curl -s -XPOST localhost:4400/_latency -d '{"mode":"random","readMaxMs":6000,"writeMaxMs":200}'`.
`docs/scenario-2.html` draws scenario 2 for the three orders (normal, slow
way back, slow way in).

## The techniques

### Elm (`elm/src/`)

| Page               | Technique |
| ------------------ | --------- |
| `naive`            | Every answer is applied as it lands. |
| `sequence-by-hand` | A version number in the model, advanced in `update` at each departure, carried by the message (`GotUsers version`), compared at arrival: an answer older than the latest request sent is ignored. |
| `sequence-by-type` | The same number as an opaque type (`Version.elm`): only `Version.track` advances it, and it hands the new version to the request at the same time. `model.version + 1` no longer compiles. |
| `cancel-request`   | `Http.request` with a `tracker` name per request (`users-N`), and `Http.cancel` on the previous one at each departure. A cancelled request produces no message. |

### Angular (`angular/src/app/`)

| Page         | Technique |
| ------------ | --------- |
| `naive`      | Signals, every answer applied as it lands. |
| `switch-all` | All RxJS: the searches and the creations are merged into one stream of requests, and `switchAll()` drops the one in flight when the next one starts. This settles both scenarios, because the creation is in the same stream. |

### React (`react/src/variants/`)

| Page              | Technique |
| ----------------- | --------- |
| `naive`           | Every answer is applied as it lands. |
| `sequence`        | Two numbers: the live one in a `useRef` (`latest`), and a copy frozen at departure (`curr`). The creation's `fetch` moved up to `App`, to share the same `latest` as the search. |
| `abort`           | The `AbortController` of the last request in a `useRef`; each departure aborts the previous one. |
| `cleanup`         | The effect's cleanup aborts the search. For the creation, a `counter` dependency re-runs the effect. Known flaw: that re-run also sends the search again. |
| `tagged-sequence` | Each `fetch` stays in its component, through a shared `fetchLatest(tag, …)` that keeps a version per tag. The search and the creation share the tag `users`. A stale answer's promise never settles. |
| `tagged-abort`    | The same `fetchLatest(tag, …)`, with the browser's API: one `AbortController` per tag, aborted when the next request of the tag leaves. |

### Relay (`relay/src/variants/`)

| Page              | Technique |
| ----------------- | --------- |
| `naive`           | Relay writes every answer into its store as it lands. |
| `mutation-aborts` | The query and the mutation carry a tag in `cacheConfig.metadata`. The network layer keeps a set of controllers per tag, and only a mutation aborts the queries in flight. An `updater` copies the mutation's list into the root, where the screen reads it. |

## What the experiments showed

- **The client only needs the departure order.** It cannot tell a slow way in
  from a slow way back, and does not have to: an answer to a request older
  than the latest one sent is stale.
- **Not every overlap is a bug.** With the delay on the way in, the old search
  reads the store after the creation, so its late answer already holds the new
  user: nothing disappears.
- **False starts:** advancing the counter at arrival (all answers look alike
  when they land); counting requests in flight (says how many, not which one);
  computing `version + 1` without storing it (concurrent requests then share a
  number); letting an error move the version back.
- **React:** a `useState` value read in a `.then` is the one of the render
  that sent the request (a stale closure), and a `useRef` alone gives the same
  live value to every answer: it takes both. The counter belongs with the
  state it protects (`users`), not necessarily at the top.
- **Cancelling on the client does not cancel the server.** The server still
  handles an aborted request: aborting only stops the listening. An aborted
  creation may well have created the user.
- **A fix can create bugs that did not exist without it:**
  - the first `fetchLatest` swallowed real network errors, and the dialog
    stayed on "Saving…";
  - in `cleanup`, the search sent again by the re-run is useless, and can
    read the store before the creation writes;
  - in Relay, aborting at every query broke scenario 1: Relay dedupes queries
    and waited forever for one that would never answer;
  - in Relay, a query for another search, aborted by the mutation, is filled
    by no one: back to that search, Relay waits for the dead query forever.
    A query may only be aborted if someone else fills the store entry it was
    meant to fill.
- **Relay's store settles scenario 1 for free.** It keeps one entry per field
  and arguments: the late answer for `ab` lands in `users(search:"ab")`, not in
  the entry on screen. Scenario 2 is worse than with the other front ends: the
  mutation stores its list under its own payload, not under the root, so the
  new user does not even show up. Relay has nothing built in for "this
  mutation makes that query in flight stale".
- **Sequence or abort:** both settle the two scenarios. Aborting shows the
  dropped request as `(canceled)` in the browser's Network tab. A sequence
  number keeps every request running to its end.

## Open questions

- In the abort variants (and Angular's), a request that leaves during a
  creation would abort the creation. Only the modal dialog prevents it here.
  Should the creation be made non-abortable?
- Is the answer that lands last always wrong? "More recent" in the sense of
  what: the departure, the arrival, or the server's read of the data?
- The idiomatic Relay route: the mutation returns the created user, and the
  list is a connection updated with `@appendNode`, instead of re-reading the
  list in the mutation. Not explored.

## The automated test

`tools/race.mjs` drives a headless Chrome: it types random bursts towards
`abc` in the search field, waits for every answer (not a fixed delay, since
the browser may queue requests), then compares the list with the field. It
only covers scenario 1. Check that it finds bugs on a naive page before
trusting a "0 bug".

```sh
google-chrome --headless=new --remote-debugging-port=9333 --user-data-dir=/tmp/race-profile &
make reset random
node tools/race.mjs 'http://127.0.0.1:4403/?v=naive' 30
node tools/race.mjs 'http://127.0.0.1:4403/?v=sequence' 30
```
