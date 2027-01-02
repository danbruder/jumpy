# Jumpy

An endless hopping game: solo (offline-capable) or party rooms of up to
four. See README.md. Rust server + Elm app, built like `cheese`.

## Code map

Backend (`src/`):
- `main.rs`: routes (`/rpc/{method}`, `/ws/{id}`, `/r/{id}`, assets), the
  room socket loop, embedded/dev static files.
- `api.rs`: RPC methods (rooms, scores, accounts, friends, room invites, knocks).
- `accounts.rs`: claimed names (argon2 passwords; no email and no
  recovery), sessions, wallets, friends. Only claimed names make the
  leaderboards. `presence.rs`: which tabs/accounts are online.
- `rooms.rs`: party rooms in memory: seats (max 4), rounds (seed + start
  time), relaying `pos`, recording `out`, friends knocking to be let in
  (the host answers). The server never simulates.
- `piper.rs`: signs tickets for a party room's video call. Piper
  (github.com/danbruder/piper, its `docs/embedding.md`) does the rest. The
  room only knows whose page says they're in it (`Action::Call`), so the
  others hear about it. Jumpy must play the same without Piper.
  A solo run has a call too, for the player and the friends watching: any
  watcher can start it, and the player gets a Join button. `solo.rs` knows
  who's in (`soloCall` on the live socket, `call` on the watch socket), and
  `soloCallTicket` lets in the player and their friends.
- `limits.rs`: rate limits per IP (login, claims, room codes, RPC),
  socket caps and per-socket message budgets. Behind Cloudflare, set env
  `CLIENT_IP_HEADER=cf-connecting-ip`.
- `moderation.rs`: shadow/hard bans (names and networks), salted IP
  tags and countries (DB-IP file baked into the image; never raw IPs),
  how players arrived. `/admin` (frontend `Admin.elm`) uses the admin RPCs;
  admins are `ADMIN_NAMES` (default "cargo shorts").
- `levels.rs`: levels a claimed name built (code + name), RPCs `levels` and
  `friendLevels`. A room made with a level code races to that level's flag.
- `feedback.rs`: ideas, bug reports and other notes players send from the
  home page (RPC `sendFeedback`, guests too, rate limited per IP); admins
  read them on `/admin`'s Feedback tab (`adminFeedback` marks done/deletes).
  Claimed names see them on `/ideas` (frontend `Ideas.elm`, RPCs `ideas` and
  `voteIdea`): one up/down vote each, sorted by ups minus downs. Notes
  `names::not_for_kids` flags (links, contact details, rude words) stay
  admin-only.
- `scores.rs`: the leaderboard (SQLite). `db.rs` + `src/migrations/`.

Frontend (`frontend/src/`):
- `World.elm`: seeded rows, mover/train positions at time t, collisions.
  Must stay deterministic: every page builds the same world from a seed.
- `Draw.elm`: all the SVG (rows, trees, cars, logs, trains, hoppers, fog).
- `Daily.elm`: each day's seed for the daily challenge, and back from a
  seed to its day (how a starred daily gets its date in Favorites).
- `Level.elm`: built levels' short codes (rows, each with its own world; base 32) and their
  worlds (`World.initPlan`: start, the rows, a finish flag, a hedge).
- `Builder.elm`: the level builder (`/build`, `/build/{code}`); built levels
  play at `/level/{code}` (no fog, no scores, no coins, reach the flag).
- `Admin.elm`: the admin page (`/admin`), its own model/update/view.
- `Main.elm`: routes (home, `/play`, `/r/{id}`, `/admin`), the run (hops, logs, fog,
  death), party snapshots and clock offset, HUD and cards.
- `static/index.html`: ports (socket, swipes, sounds, score queue, version
  polling); `static/sw.js` keeps the app offline; `static/app.css` is the
  whole design system. Its last section makes room for a call: `<body>`
  becomes a smaller window, and the `gameArea` port tells Elm its size. A
  call must never cover the road (`Main.playLane`).

## Rules

- Keep clippy clean (`cargo clippy --all-targets -- -D warnings`), run
  `cargo test` and `elm-test` (in `frontend/`) before pushing.
- Changing a room message: update `Main.elm`'s decoders in the same change.
- Changing `World.elm`'s generation changes every seed's world; that's fine
  between deploys, but all players in a room must run the same build.
- Schema changes are new files in `src/migrations/`; never edit a shipped one.
