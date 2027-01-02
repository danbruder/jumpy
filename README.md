# Jump!

![Jump! in play: a hopper crossing roads with burger cars, rivers and trees](docs/screenshot.png)

Play it at https://jumpy.lh.danbruder.com

An endless hopping game. Hop your little round hopper across roads, rivers
and railway lines for as long as you can, and don't let the fog catch up.
Play alone (it works offline, too) or make a room and share its six-digit code or link: up to
four hoppers race up the same road at the same time.

Rust (axum, rusqlite) + an Elm app, built like `cheese`: one binary that
serves a small JSON RPC API, a websocket per party room, and the embedded
Elm app. Deployed on litehouse.

## How it works

- **The world is a seed.** `World.elm` builds an endless stack of rows
  (grass with trees, roads, rivers with logs or lily pads, rails) from a
  32-bit seed with its own hash, so every browser that has the seed builds
  the same rows. Everything that moves is a function of the round's clock,
  so there's nothing to sync but the clock.
- **Solo** runs entirely in the page. A service worker keeps the app on the
  device, so it opens and plays with no connection. Scores queue in the
  browser and go up to the leaderboard when you're back online.
- **Party rooms** (`/r/{id}`, up to four players) are a websocket each
  (`src/rooms.rs`). Start gives the room a seed and a start time three
  seconds out; each page learns its offset from the server clock in every
  snapshot, plays its own hopper and reports where it is and when it's out.
  The room relays positions, keeps seats, rounds and results, and saves
  each run's score. Rooms live in memory; an old link opens a fresh room.
- **Video calls.** The hoppers in a party room can see each other while they
  play, and so can someone on a solo run and the friends watching: any of
  them can start a call, and the player gets a button to join. It's a bubble
  beside the road, a strip above it on a phone, or half or all of the screen.
  [Piper](https://github.com/danbruder/piper) carries the call; the server
  only signs a ticket for each person allowed in (`src/piper.rs`). It carries
  on from round to round and ends for you when you leave the room, stop
  playing or stop watching. Without Piper, everything else works as ever.
- **Look.** Plain SVG: things with height have a lit top and a darker
  front face, drawn back to front. Sounds are made on the fly with Web Audio.

## Controls

Arrow keys or WASD. On a phone: tap to hop forward, swipe to hop that way.

## Development

Needs Rust (stable) and Elm 0.19.1 (`npm i -g elm elm-test`).

```sh
scripts/dev.sh        # http://localhost:8080, rebuilds Elm and Rust on change
cargo clippy --all-targets -- -D warnings
cargo test            # scores, rooms, and two players over real sockets
(cd frontend && elm-test)
```

Debug builds read `frontend/dist/main.js` and `static/*` from disk per
request (no Rust rebuild for frontend edits); release builds embed them
(`build.rs`).

## Deploying

Pushes to `main` build the image in GitHub Actions and deploy it on
litehouse (`.github/workflows/litehouse-deploy.yml`). Scores live in
`/data/app.db`, backed up nightly. Pages poll `/version` and reload after a
deploy, but never in the middle of a run.

| Variable | What it's for |
| --- | --- |
| `DATABASE_PATH` | Defaults to `/data/app.db` in the image |
| `PORT` | 8080 |
| `PIPER_URL`, `PIPER_KEY` | Where Piper is, and our key there (its `EMBED_JUMPY`). Without both there are no video calls |
