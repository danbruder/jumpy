//! Jump!: an endless hopping game. Hop across roads, rivers and rails, alone
//! (it works offline) or with up to three friends in a shared room. One
//! Rust binary serves the JSON RPC API, a websocket per room, and the Elm
//! app (embedded in release builds, read from disk in debug).

mod accounts;
mod api;
mod app;
mod db;
mod favorites;
mod feedback;
mod levels;
mod limits;
mod moderation;
mod names;
mod piper;
mod presence;
mod rooms;
mod scores;
mod solo;
mod util;

use axum::{
    body::Bytes,
    extract::{
        ws::{Message, WebSocket, WebSocketUpgrade},
        Path, State,
    },
    http::{header, HeaderMap, HeaderValue, StatusCode},
    response::{IntoResponse, Response},
    routing::{get, post},
    Json, Router,
};
use futures_util::{SinkExt, StreamExt};
use serde_json::{json, Value};

use crate::app::App;
use crate::rooms::{Action, Event};
use crate::util::UserError;

fn env(key: &str) -> Option<String> {
    std::env::var(key).ok().map(|v| v.trim().to_string()).filter(|v| !v.is_empty())
}

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(tracing_subscriber::EnvFilter::try_from_default_env().unwrap_or_else(|_| "info".into()))
        .with_ansi(std::io::IsTerminal::is_terminal(&std::io::stdout()))
        .init();
    let path = env("DATABASE_PATH").unwrap_or_else(|| "data/jumpy.db".into());
    let db = db::Db::open(&path)?;
    let piper = match (env("PIPER_URL"), env("PIPER_KEY")) {
        (Some(url), Some(key)) => Some(piper::Piper { url: url.trim_end_matches('/').into(), key }),
        _ => {
            tracing::info!("PIPER_URL and PIPER_KEY aren't both set: no video calls");
            None
        }
    };
    let app = App::new(db, piper);
    let sweeper = app.clone();
    tokio::spawn(async move {
        let mut every = tokio::time::interval(std::time::Duration::from_secs(60));
        let mut minutes = 0u64;
        loop {
            every.tick().await;
            sweeper.hub.sweep();
            sweeper.limits.sweep();
            if minutes.is_multiple_of(60) {
                if let Err(e) = accounts::sweep_sessions(&sweeper.db.write()) {
                    tracing::error!(error = %format!("{e:#}"), "session sweep failed");
                }
            }
            minutes += 1;
        }
    });
    let port = env("PORT").unwrap_or_else(|| "8080".into());
    let addr = format!("0.0.0.0:{port}");
    let listener = tokio::net::TcpListener::bind(&addr).await?;
    tracing::info!(%addr, db = %path, build = BUILD, "jumpy is listening");
    axum::serve(listener, router(app))
        .with_graceful_shutdown(async {
            let _ = tokio::signal::ctrl_c().await;
        })
        .await?;
    Ok(())
}

fn router(app: App) -> Router {
    Router::new()
        .route("/healthz", get(|| async { "ok" }))
        .route("/version", get(version))
        .route("/rpc/{method}", post(rpc))
        .route("/ws/{id}", get(ws))
        .route("/live", get(live))
        .route("/ws/watch/{name}", get(watch))
        .route("/assets/{*file}", get(asset))
        .route("/favicon.ico", get(|h: HeaderMap| async move { serve("icon.svg", &h) }))
        .route("/apple-touch-icon.png", get(|h: HeaderMap| async move { serve("icon-180.png", &h) }))
        .route("/r/{id}", get(room_page))
        .route("/admin", get(admin_page))
        // At the root so it can keep every page offline.
        .route("/sw.js", get(|h: HeaderMap| async move { serve("sw.js", &h) }))
        .fallback(get(index))
        .with_state(app)
}

// ------------------------------------------------------------------ RPC

fn error_response(e: anyhow::Error) -> Response {
    if e.downcast_ref::<UserError>().is_some() {
        return (StatusCode::BAD_REQUEST, Json(json!({"error": e.to_string()}))).into_response();
    }
    tracing::error!(error = %format!("{e:#}"), "request failed");
    (StatusCode::INTERNAL_SERVER_ERROR, Json(json!({"error": "Something went wrong on our end. Try again in a minute."}))).into_response()
}

/// Only same-site scripts can send `application/json` without a preflight,
/// so requiring it keeps other sites from posting here.
fn is_json(headers: &HeaderMap) -> bool {
    headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).is_some_and(|v| v.starts_with("application/json"))
}

async fn rpc(State(app): State<App>, Path(method): Path<String>, headers: HeaderMap, body: Bytes) -> Response {
    let ip = limits::client_ip(&headers);
    if !app.limits.take("rpc", &ip, limits::RPC) {
        return (StatusCode::TOO_MANY_REQUESTS, Json(json!({"error": "Slow down a little and try again in a minute."}))).into_response();
    }
    if app.moderation.net_ban(&app.moderation.net(&ip)) == moderation::HARD {
        return (StatusCode::FORBIDDEN, Json(json!({"error": "Online play is turned off for this connection."}))).into_response();
    }
    if !is_json(&headers) {
        return (StatusCode::UNSUPPORTED_MEDIA_TYPE, Json(json!({"error": "expected application/json"}))).into_response();
    }
    let body: Value = if body.is_empty() {
        json!({})
    } else {
        match serde_json::from_slice(&body) {
            Ok(v) => v,
            Err(_) => return (StatusCode::BAD_REQUEST, Json(json!({"error": "bad json"}))).into_response(),
        }
    };
    let mut res = match api::dispatch(&app, &method, &body, &ip).await {
        Ok(v) => Json(v).into_response(),
        Err(e) => error_response(e),
    };
    res.headers_mut().insert(header::CACHE_CONTROL, HeaderValue::from_static("no-store"));
    res
}

// ------------------------------------------------------------ websocket

/// One socket per room page. The page's first message is `join` (its
/// browser id and name); the server sends `room` snapshots, `pos` updates
/// and `error`s.
/// Whether a websocket comes from one of our own pages.
fn same_origin(headers: &HeaderMap) -> bool {
    if let (Some(origin), Some(host)) = (headers.get(header::ORIGIN), headers.get(header::HOST)) {
        let origin = origin.to_str().unwrap_or("");
        let host = host.to_str().unwrap_or("");
        return origin.strip_prefix("https://").or_else(|| origin.strip_prefix("http://")) == Some(host);
    }
    true
}

/// Checks every websocket before it opens: from one of our pages, and not
/// too many from one IP. Gives the upgrade (with a size cap on messages)
/// and a guard that counts the socket while it's open.
fn open_socket(app: &App, headers: &HeaderMap, upgrade: WebSocketUpgrade) -> Result<(WebSocketUpgrade, limits::SocketGuard, String), Response> {
    if !same_origin(headers) {
        return Err(StatusCode::FORBIDDEN.into_response());
    }
    let ip = limits::client_ip(headers);
    if app.moderation.net_ban(&app.moderation.net(&ip)) == moderation::HARD {
        return Err(StatusCode::FORBIDDEN.into_response());
    }
    let Some(guard) = app.limits.open_socket(&ip) else {
        return Err(StatusCode::TOO_MANY_REQUESTS.into_response());
    };
    Ok((upgrade.max_message_size(limits::MAX_MESSAGE).max_frame_size(limits::MAX_MESSAGE), guard, ip))
}

/// Every open page keeps one of these. It counts the tab as online and
/// pushes the home screen's live view (players, rooms, friends, online
/// names) whenever something changes. The page may send `{"token": ...}`
/// to say who's signed in, at the start and whenever that changes.
async fn live(State(app): State<App>, headers: HeaderMap, upgrade: WebSocketUpgrade) -> Response {
    let (upgrade, guard, ip) = match open_socket(&app, &headers, upgrade) {
        Ok(ok) => ok,
        Err(res) => return res,
    };
    let origin = app.moderation.origin(&ip);
    upgrade.on_upgrade(move |socket| async move {
        live_loop(app, socket, origin).await;
        drop(guard);
    })
}

/// Keeps a socket honest: a ping every 10 seconds, and the socket counts as
/// gone once nothing (not even a pong) has come back for 30. A laptop that
/// goes to sleep never closes its sockets, so without this its player would
/// look online for a long time.
struct Heartbeat {
    ping: tokio::time::Interval,
    seen: tokio::time::Instant,
}

impl Heartbeat {
    const EVERY: std::time::Duration = std::time::Duration::from_secs(10);
    const SILENCE: std::time::Duration = std::time::Duration::from_secs(30);

    fn new() -> Self {
        let now = tokio::time::Instant::now();
        Heartbeat { ping: tokio::time::interval_at(now + Self::EVERY, Self::EVERY), seen: now }
    }

    fn saw(&mut self) {
        self.seen = tokio::time::Instant::now();
    }

    async fn tick(&mut self) {
        self.ping.tick().await;
    }

    fn alive(&self) -> bool {
        self.seen.elapsed() < Self::SILENCE
    }
}

/// Send a ping, giving up if the socket can't take it within a few seconds.
async fn send_ping(tx: &mut futures_util::stream::SplitSink<WebSocket, Message>) -> bool {
    matches!(tokio::time::timeout(std::time::Duration::from_secs(5), tx.send(Message::Ping(Bytes::new()))).await, Ok(Ok(())))
}

async fn live_loop(app: App, socket: WebSocket, origin: moderation::Origin) {
    let (mut tx, mut rx) = socket.split();
    let mut pulse = app.presence.pulse.subscribe();
    let mut cheers = app.solos.cheers.subscribe();
    let tab = app.presence.arrive();
    let socket_id = app.solos.socket_id();
    let mut me: Option<accounts::Account> = None;
    let mut last = String::new();
    let mut beat = Heartbeat::new();
    let mut budget = limits::SocketBudget::new();
    loop {
        // Send the view if it changed since the last one.
        match api::live_view(&app, me.as_ref()) {
            Ok(v) => {
                let v = v.to_string();
                if v != last {
                    if tx.send(Message::Text(v.clone().into())).await.is_err() {
                        break;
                    }
                    last = v;
                }
            }
            Err(e) => tracing::error!(error = %format!("{e:#}"), "live view failed"),
        }
        tokio::select! {
            msg = rx.next() => {
                let Some(Ok(msg)) = msg else { break };
                beat.saw();
                let Message::Text(text) = msg else { continue };
                if !budget.take() {
                    continue;
                }
                let Ok(v) = serde_json::from_str::<Value>(&text) else { continue };
                match (v["type"].as_str(), &me) {
                    // A signed-in player's solo run, for friends to watch.
                    (Some("soloPos"), Some(a)) => {
                        let hop = solo::Hop {
                            seed: v["seed"].as_i64().unwrap_or(0),
                            t: v["t"].as_f64().unwrap_or(0.0),
                            x: v["x"].as_f64().unwrap_or(5.0),
                            y: v["y"].as_i64().unwrap_or(0),
                            best: v["best"].as_i64().unwrap_or(0),
                            skin: v["skin"].as_str().unwrap_or("pip"),
                            zones: rooms::clean_zones(&v["zones"]),
                            level: levels::clean_code(&v["level"]),
                        };
                        if app.solos.hop(&a.key, &a.name, hop) {
                            app.presence.pulse.bump();
                        }
                    }
                    (Some("soloOut"), Some(a)) => app.solos.out(&a.key, v["how"].as_str().unwrap_or(""), v["best"].as_i64().unwrap_or(0)),
                    (Some("soloEnd"), Some(a)) => {
                        if app.solos.end(&a.key) {
                            app.presence.pulse.bump();
                        }
                    }
                    // In the video call with whoever's watching, or out of it.
                    (Some("soloCall"), Some(a)) => {
                        let caller = (v["on"] == true).then(|| solo::Caller { them: a.key.clone(), key: a.key.clone(), name: a.name.clone() });
                        if app.solos.call(socket_id, caller) {
                            app.presence.pulse.bump();
                        }
                    }
                    // The level they're building, for friends to watch.
                    (Some("buildState"), Some(a)) => {
                        let Some(code) = levels::clean_code(&v["code"]) else { continue };
                        let name = names::message(v["name"].as_str().unwrap_or("")).unwrap_or_else(|_| "A level".into());
                        if app.solos.build(&a.key, code, name) {
                            app.presence.pulse.bump();
                        }
                    }
                    (Some("buildEnd"), Some(a)) => {
                        if app.solos.end_build(&a.key) {
                            app.presence.pulse.bump();
                        }
                    }
                    (None, _) => {
                        // Who's signed in on this tab.
                        let token = v["token"].as_str().unwrap_or("");
                        let now = accounts::by_token(&app.db.read(), token).ok().flatten();
                        if let Some(old) = me.as_ref().filter(|o| now.as_ref().map(|n| &n.key) != Some(&o.key)) {
                            app.solos.end(&old.key);
                            app.solos.end_build(&old.key);
                            app.solos.call(socket_id, None);
                        }
                        if let Some(a) = &now {
                            let arrival = moderation::clean_arrival(&v["arrival"]);
                            if let Err(e) = moderation::seen(&app.db.write(), &a.key, &origin, arrival.as_deref()) {
                                tracing::error!(error = %format!("{e:#}"), "noting a visit failed");
                            }
                        }
                        me = now;
                        app.presence.sign_in(tab, me.as_ref().map(|a| a.key.clone()));
                    }
                    _ => {}
                }
            }
            cheer = cheers.recv() => {
                match cheer {
                    Ok((key, msg)) => {
                        if me.as_ref().is_some_and(|a| a.key == key) && tx.send(Message::Text(msg.into())).await.is_err() {
                            break;
                        }
                    }
                    Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => {}
                    Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                }
            }
            changed = pulse.changed() => {
                if changed.is_err() {
                    break;
                }
                // Let a burst of changes settle into one update.
                tokio::time::sleep(std::time::Duration::from_millis(250)).await;
                pulse.borrow_and_update();
            }
            _ = beat.tick() => {
                if !beat.alive() || !send_ping(&mut tx).await {
                    break;
                }
            }
        }
    }
    app.solos.call(socket_id, None);
    if let Some(a) = me {
        app.solos.end(&a.key);
        if app.solos.end_build(&a.key) {
            app.presence.pulse.bump();
        }
    }
    app.presence.leave(tab);
}

/// What a watcher's page shows: the run, and the video call around it.
fn watch_view(app: &App, them: &str, id: &str, me: &str) -> String {
    let mut v = app.solos.view(them, id);
    v["call"] = api::solo_call(app, them, me);
    v.to_string()
}

/// Watching a friend's solo run. The page talks to it like a room socket:
/// it sends `join` (with its token), then gets one-hopper `room` snapshots
/// and `pos` updates for as long as it watches.
async fn watch(State(app): State<App>, Path(name): Path<String>, headers: HeaderMap, upgrade: WebSocketUpgrade) -> Response {
    let (upgrade, guard, _) = match open_socket(&app, &headers, upgrade) {
        Ok(ok) => ok,
        Err(res) => return res,
    };
    upgrade.on_upgrade(move |socket| async move {
        watch_loop(app, accounts::key_of(&name), socket).await;
        drop(guard);
    })
}

async fn watch_loop(app: App, them: String, socket: WebSocket) {
    let (mut tx, mut rx) = socket.split();
    let mut events = app.solos.tx.subscribe();
    let id = format!("watch/{them}");
    let mut allowed = false;
    let mut who = String::new();
    let mut my_key = String::new();
    let mut note = None;
    let mut last_cheer = 0;
    let mut last_say = 0;
    let mut beat = Heartbeat::new();
    let mut budget = limits::SocketBudget::new();
    loop {
        let out = tokio::select! {
            msg = rx.next() => {
                let Some(Ok(msg)) = msg else { break };
                beat.saw();
                let Message::Text(text) = msg else { continue };
                if !budget.take() {
                    continue;
                }
                let Ok(v) = serde_json::from_str::<Value>(&text) else { continue };
                if v["type"] == "emote" && allowed {
                    // Cheering them on, at most twice a second.
                    let now = db::now_ms();
                    if now - last_cheer >= 500 {
                        last_cheer = now;
                        app.solos.cheer(&them, &who, v["e"].as_u64().unwrap_or(99).min(99) as u8);
                    }
                    continue;
                }
                if let (true, Some(note)) = (v["type"] == "call", note) {
                    // In the video call with the player, or out of it.
                    let caller = (v["on"] == true).then(|| solo::Caller { them: them.clone(), key: my_key.clone(), name: who.clone() });
                    if app.solos.call(note, caller) {
                        app.presence.pulse.bump();
                    }
                    continue;
                }
                if v["type"] == "say" && allowed {
                    // A short message, one every 3 seconds, checked here.
                    let now = db::now_ms();
                    if now - last_say < 3000 {
                        json!({"type": "sayError", "message": "Slow down a little, then send again."}).to_string()
                    } else {
                        match names::message(v["text"].as_str().unwrap_or("")) {
                            Ok(text) => {
                                last_say = now;
                                app.solos.say(&them, &who, &text);
                                json!({"type": "said", "text": text}).to_string()
                            }
                            Err(why) => json!({"type": "sayError", "message": why}).to_string(),
                        }
                    }
                } else {
                if v["type"] != "join" || allowed {
                    continue;
                }
                let me = accounts::by_token(&app.db.read(), v["token"].as_str().unwrap_or("")).ok().flatten();
                who = me.as_ref().map(|a| a.name.clone()).unwrap_or_default();
                my_key = me.as_ref().map(|a| a.key.clone()).unwrap_or_default();
                allowed = match &me {
                    Some(a) => a.key == them || accounts::are_friends(&app.db.read(), &a.key, &them).unwrap_or(false),
                    None => false,
                };
                if allowed {
                    note = Some(app.solos.note(&who, &them));
                    app.solos.watch(&them);
                    app.presence.pulse.bump();
                    watch_view(&app, &them, &id, &my_key)
                } else {
                    json!({"type": "error", "message": "You can only watch your friends. Claim a name and add them first."}).to_string()
                }
                }
            }
            event = events.recv() => {
                match event {
                    Ok((key, _)) if key != them || !allowed => continue,
                    Ok((_, Event::Pos(m))) => m.to_string(),
                    Ok((_, Event::Changed)) | Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => {
                        if !allowed {
                            continue;
                        }
                        watch_view(&app, &them, &id, &my_key)
                    }
                    Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                }
            }
            _ = beat.tick() => {
                if !beat.alive() || !send_ping(&mut tx).await {
                    break;
                }
                continue;
            }
        };
        if tx.send(Message::Text(out.into())).await.is_err() {
            break;
        }
    }
    if let Some(id) = note {
        app.solos.unnote(id);
        app.solos.call(id, None);
    }
    if allowed {
        app.solos.unwatch(&them);
        app.presence.pulse.bump();
    }
}

async fn ws(State(app): State<App>, Path(id): Path<String>, headers: HeaderMap, upgrade: WebSocketUpgrade) -> Response {
    let (upgrade, guard, ip) = match open_socket(&app, &headers, upgrade) {
        Ok(ok) => ok,
        Err(res) => return res,
    };
    // A link to a room that isn't open (say, after a deploy) opens it
    // again, but that counts as making a room.
    if rooms::valid_id(&id) && !app.hub.exists(&id) && !app.limits.take("newroom", &ip, limits::NEW_ROOM) {
        return StatusCode::TOO_MANY_REQUESTS.into_response();
    }
    let Some(room) = app.hub.room(&id) else { return StatusCode::NOT_FOUND.into_response() };
    let origin = app.moderation.origin(&ip);
    upgrade.on_upgrade(move |socket| async move {
        play(app, room, socket, origin).await;
        drop(guard);
    })
}

/// What a hidden (shadow-banned) player hears when they try to join.
const ROOM_FULL: &str = "This room is full (four hoppers). You can watch.";

async fn play(app: App, room: std::sync::Arc<rooms::Room>, socket: WebSocket, origin: moderation::Origin) {
    let (mut tx, mut rx) = socket.split();
    let mut events = room.tx.subscribe();
    let mut kicks = app.hub.kicks.subscribe();
    // Who this socket is, once it has said (`join`).
    let mut pid: Option<String> = None;
    let mut account: Option<String> = None;
    let mut beat = Heartbeat::new();
    let mut budget = limits::SocketBudget::new();
    let snapshot = |pid: &Option<String>| app.hub.view(&room, pid.as_deref()).to_string();
    // A hidden player sees nothing of the room: it's "full", and stays so.
    let mut blind = app.moderation.hidden(None, &origin.net);
    // The first snapshot waits a moment for the page's `join`, so a hidden
    // player's page never gets one.
    let mut greeted = false;
    let greet_at = tokio::time::Instant::now() + std::time::Duration::from_millis(400);
    if blind {
        let err = json!({"type": "error", "message": ROOM_FULL}).to_string();
        if tx.send(Message::Text(err.into())).await.is_err() {
            return;
        }
    }
    loop {
        tokio::select! {
            msg = rx.next() => {
                let Some(Ok(msg)) = msg else { break };
                beat.saw();
                let Message::Text(text) = msg else { continue };
                if blind || !budget.take() {
                    continue;
                }
                let action = match serde_json::from_str::<Action>(&text) {
                    Ok(a) => a,
                    Err(_) => continue,
                };
                if let Action::Join { pid: p, token, .. } = &action {
                    if pid.is_some() || p.is_empty() || p.len() > 64 {
                        continue;
                    }
                    let acc = accounts::by_token(&app.db.read(), token.as_deref().unwrap_or("")).ok().flatten();
                    if app.moderation.hidden(acc.as_ref().map(|a| a.key.as_str()), &origin.net) {
                        blind = true;
                        greeted = true;
                        let err = json!({"type": "error", "message": ROOM_FULL}).to_string();
                        if tx.send(Message::Text(err.into())).await.is_err() {
                            break;
                        }
                        continue;
                    }
                    account = acc.map(|a| a.key);
                    pid = Some(p.clone());
                }
                let Some(me) = pid.clone() else { continue };
                if let Action::Say { text } = &action {
                    let reply = match app.hub.say(&room, &me, text) {
                        Ok(text) => json!({"type": "said", "text": text}),
                        Err(why) => json!({"type": "sayError", "message": why}),
                    };
                    if tx.send(Message::Text(reply.to_string().into())).await.is_err() {
                        break;
                    }
                    continue;
                }
                let joining = matches!(action, Action::Join { .. });
                match app.hub.act(&room, &me, action) {
                    Ok(()) => {
                        if joining {
                            app.hub.set_origin(&room, &me, &origin);
                        }
                    }
                    Err(e) => {
                        let message = if e.downcast_ref::<UserError>().is_some() {
                            e.to_string()
                        } else {
                            tracing::error!(error = %format!("{e:#}"), "room action failed");
                            "Something went wrong on our end.".to_string()
                        };
                        if message.contains("full") || message.contains("is claimed") {
                            // Not seated (a watcher, or a guest picking another
                            // name), so nothing to leave and free to join again.
                            pid = None;
                        }
                        let err = json!({"type": "error", "message": message}).to_string();
                        if tx.send(Message::Text(err.into())).await.is_err() {
                            break;
                        }
                    }
                }
            }
            event = events.recv() => {
                if blind {
                    continue;
                }
                greeted = true;
                let out = match event {
                    Ok(Event::Changed) | Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => snapshot(&pid),
                    Ok(Event::Pos(m)) => m.to_string(),
                    Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                };
                if tx.send(Message::Text(out.into())).await.is_err() {
                    break;
                }
            }
            _ = tokio::time::sleep_until(greet_at), if !greeted => {
                greeted = true;
                if tx.send(Message::Text(snapshot(&pid).into())).await.is_err() {
                    break;
                }
            }
            kicked = kicks.recv() => {
                if let Ok(tag) = kicked {
                    if account.as_deref() == Some(&*tag) || *tag == *origin.net {
                        // Already out of the seats; don't leave twice.
                        pid = None;
                        break;
                    }
                }
            }
            _ = beat.tick() => {
                if !beat.alive() || !send_ping(&mut tx).await {
                    break;
                }
            }
        }
    }
    if let Some(p) = pid {
        app.hub.leave(&room, &p);
    }
}

// ------------------------------------------------------------- frontend

#[cfg(embed_frontend)]
mod files {
    pub fn get(name: &str) -> Option<std::borrow::Cow<'static, [u8]>> {
        let bytes: &'static [u8] = match name {
            "index.html" => include_bytes!("../static/index.html"),
            "app.css" => include_bytes!("../static/app.css"),
            "icon.svg" => include_bytes!("../static/icon.svg"),
            "icon-180.png" => include_bytes!("../static/icon-180.png"),
            "icon-192.png" => include_bytes!("../static/icon-192.png"),
            "icon-512.png" => include_bytes!("../static/icon-512.png"),
            "icon-maskable-512.png" => include_bytes!("../static/icon-maskable-512.png"),
            "manifest.webmanifest" => include_bytes!("../static/manifest.webmanifest"),
            "sw.js" => include_bytes!("../static/sw.js"),
            "main.js" => include_bytes!(concat!(env!("OUT_DIR"), "/main.js")),
            _ => return None,
        };
        Some(bytes.into())
    }

    pub fn get_gz(name: &str) -> Option<&'static [u8]> {
        match name {
            "main.js" => Some(include_bytes!(concat!(env!("OUT_DIR"), "/main.js.gz"))),
            "app.css" => Some(include_bytes!(concat!(env!("OUT_DIR"), "/app.css.gz"))),
            _ => None,
        }
    }

    pub const ETAG: Option<&str> = Some(concat!("\"", env!("JUMPY_BUILD_ID"), "\""));
}

#[cfg(not(embed_frontend))]
mod files {
    /// Dev: read from disk so frontend edits never need a Rust rebuild.
    pub fn get(name: &str) -> Option<std::borrow::Cow<'static, [u8]>> {
        let root = env!("CARGO_MANIFEST_DIR");
        let path = match name {
            "main.js" => format!("{root}/frontend/dist/main.js"),
            "index.html" | "app.css" | "icon.svg" | "icon-180.png" | "icon-192.png" | "icon-512.png" | "icon-maskable-512.png"
            | "manifest.webmanifest" | "sw.js" => format!("{root}/static/{name}"),
            _ => return None,
        };
        std::fs::read(path).ok().map(Into::into)
    }

    pub fn get_gz(_: &str) -> Option<&'static [u8]> {
        None
    }

    pub const ETAG: Option<&str> = None;
}

fn content_type(name: &str) -> &'static str {
    match name.rsplit('.').next() {
        Some("html") => "text/html; charset=utf-8",
        Some("css") => "text/css; charset=utf-8",
        Some("js") => "text/javascript; charset=utf-8",
        Some("svg") => "image/svg+xml",
        Some("png") => "image/png",
        Some("webmanifest") => "application/manifest+json",
        _ => "application/octet-stream",
    }
}

fn serve(name: &str, req: &HeaderMap) -> Response {
    if let Some(etag) = files::ETAG {
        if req.get(header::IF_NONE_MATCH).and_then(|v| v.to_str().ok()) == Some(etag) {
            return StatusCode::NOT_MODIFIED.into_response();
        }
    }
    let gzip_ok = req.get(header::ACCEPT_ENCODING).and_then(|v| v.to_str().ok()).is_some_and(|v| v.contains("gzip"));
    let (body, gzipped): (Vec<u8>, bool) = match files::get_gz(name).filter(|_| gzip_ok) {
        Some(gz) => (gz.to_vec(), true),
        None => match files::get(name) {
            Some(b) => (b.into_owned(), false),
            None => return StatusCode::NOT_FOUND.into_response(),
        },
    };
    let mut res = body.into_response();
    let h = res.headers_mut();
    h.insert(header::CONTENT_TYPE, HeaderValue::from_static(content_type(name)));
    h.insert(header::CACHE_CONTROL, HeaderValue::from_static("no-cache"));
    h.insert(header::VARY, HeaderValue::from_static("accept-encoding"));
    if gzipped {
        h.insert(header::CONTENT_ENCODING, HeaderValue::from_static("gzip"));
    }
    if let Some(etag) = files::ETAG {
        h.insert(header::ETAG, HeaderValue::from_static(etag));
    }
    res
}

async fn asset(Path(file): Path<String>, headers: HeaderMap) -> Response {
    serve(&file, &headers)
}

/// Build id: set by build.rs for release builds, "dev" otherwise. Pages
/// poll `/version` and reload themselves after a deploy (not mid-run).
const BUILD: &str = match option_env!("JUMPY_BUILD_ID") {
    Some(b) => b,
    None => "dev",
};

async fn version() -> Response {
    ([(header::CACHE_CONTROL, "no-store")], BUILD).into_response()
}

fn escape(s: &str) -> String {
    s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('"', "&quot;")
}

fn page(app: &App, title: &str, description: &str) -> Response {
    let Some(html) = files::get("index.html") else {
        return StatusCode::NOT_FOUND.into_response();
    };
    let html = String::from_utf8_lossy(&html)
        .replace("__BUILD__", BUILD)
        .replace("__PIPER__", &escape(app.piper.as_ref().map(|p| p.url.as_str()).unwrap_or_default()))
        .replace("__TITLE__", &escape(title))
        .replace("__DESCRIPTION__", &escape(description));
    let mut res = html.into_response();
    res.headers_mut().insert(header::CONTENT_TYPE, HeaderValue::from_static("text/html; charset=utf-8"));
    res.headers_mut().insert(header::CACHE_CONTROL, HeaderValue::from_static("no-cache"));
    res
}

const TAGLINE: &str = "Hop across roads, rivers and rails. Play alone, even offline, or with up to three friends.";

async fn index(State(app): State<App>) -> Response {
    page(&app, "Jump! · hop across everything", TAGLINE)
}

/// The admin page: the Elm app's `/admin` route. Everything on it comes
/// from admin RPCs, which check the signed-in name.
async fn admin_page(State(app): State<App>) -> Response {
    let mut res = page(&app, "Admin · Jump!", "Jump! admin");
    let h = res.headers_mut();
    h.insert(header::CACHE_CONTROL, HeaderValue::from_static("no-store"));
    h.insert(header::X_FRAME_OPTIONS, HeaderValue::from_static("DENY"));
    h.insert(header::REFERRER_POLICY, HeaderValue::from_static("no-referrer"));
    h.insert("x-robots-tag", HeaderValue::from_static("noindex"));
    res
}

async fn room_page(State(app): State<App>) -> Response {
    page(&app, "Hop with me · Jump!", "Tap to join the room. Up to four hoppers, one road.")
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::body::Body;
    use axum::http::Request;
    use tower::ServiceExt;

    fn app() -> App {
        App::new(db::Db::temp(), Some(piper::Piper { url: "https://piper.example".into(), key: "a-key".into() }))
    }

    async fn send(app: &App, req: Request<Body>) -> (StatusCode, Value) {
        let res = router(app.clone()).oneshot(req).await.unwrap();
        let status = res.status();
        let body = axum::body::to_bytes(res.into_body(), usize::MAX).await.unwrap();
        (status, serde_json::from_slice(&body).unwrap_or(Value::Null))
    }

    fn rpc_req(method: &str, body: Value) -> Request<Body> {
        Request::post(format!("/rpc/{method}")).header("content-type", "application/json").body(Body::from(body.to_string())).unwrap()
    }

    #[tokio::test]
    async fn rooms_and_scores_over_rpc() {
        let app = app();
        let (s, v) = send(&app, rpc_req("createRoom", json!({}))).await;
        assert_eq!(s, StatusCode::OK);
        let code = v["id"].as_str().unwrap().to_string();
        assert!(rooms::valid_id(&code));
        assert!(code.len() == 6 && code.bytes().all(|b| b.is_ascii_digit()));
        let spaced = format!("{} {}", &code[..3], &code[3..]);
        let (s, v) = send(&app, rpc_req("findRoom", json!({"code": spaced}))).await;
        assert_eq!(s, StatusCode::OK);
        assert_eq!(v["id"], code.as_str());
        let (s, _) = send(&app, rpc_req("findRoom", json!({"code": format!("https://x.test/r/{code}")}))).await;
        assert_eq!(s, StatusCode::OK);
        let other = if code == "123456" { "654321" } else { "123456" };
        let (s, _) = send(&app, rpc_req("findRoom", json!({"code": other}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        app.presence.arrive();
        let v = api::live_view(&app, None).unwrap();
        assert_eq!(v["players"], 1);
        assert_eq!(v["rooms"], 0);
        // Guests' runs don't make the board; claimed names do.
        let (s, _) = send(&app, rpc_req("submitScore", json!({"score": 31}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, v) = send(&app, rpc_req("claim", json!({"name": "Pip", "password": "hopper123", "coins": 12, "owned": ["frog", "yeti"], "skin": "frog"}))).await;
        assert_eq!(s, StatusCode::OK);
        assert_eq!(v["account"]["coins"], 12);
        assert_eq!(v["account"]["owned"], json!(["frog"]));
        let token = v["token"].as_str().unwrap().to_string();
        let (_, v) = send(&app, rpc_req("cleanName", json!({"name": "pip"}))).await;
        assert_eq!(v["claimed"], true);
        let (s, v) = send(&app, rpc_req("submitScore", json!({"token": token, "score": 31}))).await;
        assert_eq!(s, StatusCode::OK);
        assert_eq!(v["top"][0]["score"], 31);
        let (_, v) = send(&app, rpc_req("scores", json!({}))).await;
        assert_eq!(v["top"][0]["name"], "Pip");
        assert_eq!(v["top"][0]["online"], false);
        let pip_tab = app.presence.arrive();
        app.presence.sign_in(pip_tab, Some("pip".into()));
        let (_, v) = send(&app, rpc_req("scores", json!({}))).await;
        assert_eq!(v["top"][0]["online"], true);
        let today = crate::scores::daily_today().to_string();
        let (s, _) = send(&app, rpc_req("submitScore", json!({"token": token, "score": 5, "daily": today}))).await;
        assert_eq!(s, StatusCode::OK);
        let (_, v) = send(&app, rpc_req("scores", json!({"daily": today}))).await;
        assert_eq!(v["top"].as_array().unwrap().len(), 1);
        assert_eq!(v["top"][0]["name"], "Pip");
        // Wallet and friends.
        let (s, _) = send(&app, rpc_req("saveWallet", json!({"token": token, "coins": 99, "owned": ["frog", "duck"], "skin": "duck"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (_, v) = send(&app, rpc_req("me", json!({"token": token}))).await;
        assert_eq!(v["account"]["skin"], "duck");
        let (_, v) = send(&app, rpc_req("claim", json!({"name": "Bo", "password": "hopper123"}))).await;
        let bo = v["token"].as_str().unwrap().to_string();
        send(&app, rpc_req("addFriend", json!({"token": token, "name": "bo"}))).await;
        let (s, _) = send(&app, rpc_req("friendRoom", json!({"token": token, "name": "bo"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not friends yet");
        send(&app, rpc_req("acceptFriend", json!({"token": bo, "name": "Pip"}))).await;
        let bo_tab = app.presence.arrive();
        app.presence.sign_in(bo_tab, Some("bo".into()));
        let (_, v) = send(&app, rpc_req("friends", json!({"token": token}))).await;
        assert_eq!(v["friends"][0]["name"], "Bo");
        assert_eq!(v["friends"][0]["status"], "friend");
        assert_eq!(v["friends"][0]["online"], true);
        assert_eq!(v["friends"][0]["inRoom"], false);
        let pip = accounts::by_token(&app.db.read(), &token).unwrap();
        let v = api::live_view(&app, pip.as_ref()).unwrap();
        assert_eq!(v["online"], json!(["bo", "pip"]));
        assert_eq!(v["friends"][0]["online"], true);
        assert_eq!(v["scores"], 2);
        let (s, v) = send(&app, rpc_req("friendRoom", json!({"token": token, "name": "bo"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        assert!(v["error"].as_str().unwrap().contains("not in a room"));
        // Invites: only from a room you're in, only to friends.
        let (s, v) = send(&app, rpc_req("invite", json!({"token": token, "name": "bo"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        assert!(v["error"].as_str().unwrap().contains("Join a room first"));
        let (s, _) = send(&app, rpc_req("invite", json!({"token": token, "name": "nobody"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not a friend");
        let mut notes = app.solos.cheers.subscribe();
        app.solos.invite("bo", "Pip", "123456");
        let (to, msg) = notes.try_recv().unwrap();
        assert_eq!(to, "bo");
        assert_eq!(serde_json::from_str::<Value>(&msg).unwrap(), json!({"type": "invite", "from": "Pip", "room": "123456"}));
        let (s, _) = send(&app, rpc_req("logout", json!({"token": token}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("me", json!({"token": token}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, _) = send(&app, rpc_req("submitScore", json!({"score": 5, "daily": "2001-01-01"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        assert_eq!(send(&app, rpc_req("nope", json!({}))).await.0, StatusCode::BAD_REQUEST);
        let form = Request::post("/rpc/scores").header("content-type", "text/plain").body(Body::empty()).unwrap();
        assert_eq!(send(&app, form).await.0, StatusCode::UNSUPPORTED_MEDIA_TYPE);
        let res = router(app).oneshot(Request::get("/healthz").body(Body::empty()).unwrap()).await.unwrap();
        assert_eq!(res.status(), StatusCode::OK);
    }

    /// Two browsers in one room over real sockets.
    #[tokio::test]
    async fn password_guessing_is_slowed_down() {
        let app = app();
        let (s, _) = send(&app, rpc_req("claim", json!({"name": "Pip", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::OK);
        for _ in 0..limits::LOGIN_NAME.burst as usize {
            let (s, v) = send(&app, rpc_req("login", json!({"name": "pip", "password": "guess123"}))).await;
            assert_eq!(s, StatusCode::BAD_REQUEST);
            assert_eq!(v["error"], accounts::WRONG);
        }
        // Even the right password waits now.
        let (s, v) = send(&app, rpc_req("login", json!({"name": "pip", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        assert!(v["error"].as_str().unwrap().contains("Wait"));
        // Other names are fine.
        send(&app, rpc_req("claim", json!({"name": "Bo", "password": "hopper123"}))).await;
        let (s, _) = send(&app, rpc_req("login", json!({"name": "bo", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::OK);
    }

    #[tokio::test]
    async fn admins_only_and_shadow_bans_hide_people() {
        let app = app();
        let claim = |name: &str| rpc_req("claim", json!({"name": name, "password": "hopper123"}));
        // dan's name has a space, from before names had to be one word.
        let (_, v) = send(&app, claim("CargoShorts")).await;
        let admin = v["token"].as_str().unwrap().to_string();
        moderation::move_account(&app.db.write(), "cargoshorts", "cargo shorts", "cargo shorts").unwrap();
        let (s, _) = send(&app, claim("Two Words")).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "new names are one word");
        let (_, v) = send(&app, claim("Ann")).await;
        let ann = v["token"].as_str().unwrap().to_string();
        let (_, v) = send(&app, claim("Troll")).await;
        let troll = v["token"].as_str().unwrap().to_string();

        // Only the admin gets the overview.
        let (s, _) = send(&app, rpc_req("adminOverview", json!({"token": ann}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, v) = send(&app, rpc_req("adminOverview", json!({"token": admin}))).await;
        assert_eq!(s, StatusCode::OK);
        assert_eq!(v["signups"].as_array().unwrap().len(), 3);
        let (s, _) = send(&app, rpc_req("adminBan", json!({"token": ann, "name": "troll", "ban": 1}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not for players");

        // Troll scores, then gets shadow-banned.
        send(&app, rpc_req("submitScore", json!({"token": troll, "score": 99}))).await;
        let (s, _) = send(&app, rpc_req("adminBan", json!({"token": admin, "name": "Troll", "ban": 1}))).await;
        assert_eq!(s, StatusCode::OK);
        let (_, v) = send(&app, rpc_req("scores", json!({}))).await;
        assert!(v["top"].as_array().unwrap().is_empty(), "off the leaderboard");

        // Their request "goes through" for them, but Ann never sees it.
        let (s, _) = send(&app, rpc_req("addFriend", json!({"token": troll, "name": "ann"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (_, v) = send(&app, rpc_req("friends", json!({"token": troll}))).await;
        assert_eq!(v["friends"][0]["status"], "outgoing");
        let (_, v) = send(&app, rpc_req("friends", json!({"token": ann}))).await;
        assert!(v["friends"].as_array().unwrap().is_empty());
        let (_, v) = send(&app, rpc_req("searchNames", json!({"token": ann, "name": "tro"}))).await;
        assert!(v["names"].as_array().unwrap().is_empty());
        // Even if Ann asks them, they can't be friends.
        send(&app, rpc_req("addFriend", json!({"token": ann, "name": "troll"}))).await;
        assert!(!accounts::are_friends(&app.db.read(), "ann", "troll").unwrap());

        // Rooms are always full for them, and they see nobody in it.
        use tokio_tungstenite::tungstenite::Message as M;
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(std::future::IntoFuture::into_future(axum::serve(listener, router(app.clone()))));
        let (_, v) = send(&app, rpc_req("createRoom", json!({}))).await;
        let code = v["id"].as_str().unwrap().to_string();
        let (mut a, _) = tokio_tungstenite::connect_async(format!("ws://{addr}/ws/{code}")).await.unwrap();
        a.send(M::Text(json!({"type": "join", "pid": "ann1", "name": "Ann", "token": ann}).to_string().into())).await.unwrap();
        let (mut t, _) = tokio_tungstenite::connect_async(format!("ws://{addr}/ws/{code}")).await.unwrap();
        t.send(M::Text(json!({"type": "join", "pid": "troll1", "name": "Troll", "token": troll}).to_string().into())).await.unwrap();
        let first = loop {
            if let Some(Ok(M::Text(m))) = t.next().await {
                break serde_json::from_str::<Value>(&m).unwrap();
            }
        };
        assert_eq!(first["type"], "error");
        assert!(first["message"].as_str().unwrap().contains("full"));
        let more = tokio::time::timeout(std::time::Duration::from_millis(800), async {
            loop {
                if let Some(Ok(M::Text(m))) = t.next().await {
                    return m.to_string();
                }
            }
        })
        .await;
        assert!(more.is_err(), "no snapshot for them: {more:?}");
        let (_, v) = send(&app, rpc_req("adminOverview", json!({"token": admin}))).await;
        let seats = &v["rooms"][0]["seats"];
        assert_eq!(seats.as_array().unwrap().len(), 1);
        assert_eq!(seats[0]["name"], "Ann");

        // A hard ban signs them out.
        send(&app, rpc_req("adminBan", json!({"token": admin, "name": "troll", "ban": 2}))).await;
        let (s, _) = send(&app, rpc_req("me", json!({"token": troll}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, v) = send(&app, rpc_req("login", json!({"name": "troll", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        assert_eq!(v["error"], accounts::TURNED_OFF);
        // And lifting it lets them back.
        send(&app, rpc_req("adminBan", json!({"token": admin, "name": "troll", "ban": 0}))).await;
        let (s, _) = send(&app, rpc_req("login", json!({"name": "troll", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::OK);

        // Only the admin's own account says so (for the home page link).
        let (_, v) = send(&app, rpc_req("me", json!({"token": admin}))).await;
        assert_eq!(v["account"]["admin"], true);
        let (_, v) = send(&app, rpc_req("me", json!({"token": ann}))).await;
        assert_eq!(v["account"]["admin"], false);

        // Renaming carries friends, scores and sign-ins along.
        send(&app, rpc_req("addFriend", json!({"token": ann, "name": "troll"}))).await;
        let (_, v) = send(&app, rpc_req("login", json!({"name": "troll", "password": "hopper123"}))).await;
        let troll2 = v["token"].as_str().unwrap().to_string();
        send(&app, rpc_req("acceptFriend", json!({"token": troll2, "name": "ann"}))).await;
        send(&app, rpc_req("submitScore", json!({"token": troll2, "score": 77}))).await;
        let (s, _) = send(&app, rpc_req("adminRename", json!({"token": ann, "name": "troll", "to": "Nice"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not for players");
        let (s, v) = send(&app, rpc_req("adminRename", json!({"token": admin, "name": "troll", "to": "Ann"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "taken: {v}");
        let (s, _) = send(&app, rpc_req("adminRename", json!({"token": admin, "name": "troll", "to": "Nice One"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "no spaces in new names");
        let (s, v) = send(&app, rpc_req("adminRename", json!({"token": admin, "name": "troll", "to": "NiceOne"}))).await;
        assert_eq!(s, StatusCode::OK, "{v}");
        assert_eq!(v["name"], "NiceOne");
        let (_, v) = send(&app, rpc_req("me", json!({"token": troll2}))).await;
        assert_eq!(v["account"]["name"], "NiceOne", "still signed in");
        assert!(accounts::are_friends(&app.db.read(), "ann", "niceone").unwrap());
        let (_, v) = send(&app, rpc_req("scores", json!({}))).await;
        assert_eq!(v["top"][0]["name"], "NiceOne");
        let (_, v) = send(&app, rpc_req("cleanName", json!({"name": "troll"}))).await;
        assert_eq!(v["claimed"], false, "the old name is free");
        let (s, _) = send(&app, rpc_req("login", json!({"name": "niceone", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("adminRename", json!({"token": admin, "name": "niceone", "to": "NICEONE"}))).await;
        assert_eq!(s, StatusCode::OK, "case-only change");
        send(&app, rpc_req("adminRename", json!({"token": admin, "name": "niceone", "to": "Troll"}))).await;

        // Deleting a name takes everything with it, and frees the name.
        let (s, _) = send(&app, rpc_req("adminDelete", json!({"token": ann, "name": "troll"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not for players");
        let (s, _) = send(&app, rpc_req("adminDelete", json!({"token": admin, "name": "cargo shorts"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "not yourself");
        let (s, _) = send(&app, rpc_req("adminDelete", json!({"token": admin, "name": "Troll"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("login", json!({"name": "troll", "password": "hopper123"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (_, v) = send(&app, rpc_req("friends", json!({"token": ann}))).await;
        assert!(v["friends"].as_array().unwrap().is_empty());
        let (_, v) = send(&app, rpc_req("cleanName", json!({"name": "troll"}))).await;
        assert_eq!(v["claimed"], false);
        let (_, v) = send(&app, rpc_req("adminOverview", json!({"token": admin}))).await;
        assert_eq!(v["signups"].as_array().unwrap().len(), 2);
    }

    #[tokio::test]
    async fn feedback_reaches_the_admin() {
        let app = app();
        let claim = |name: &str| rpc_req("claim", json!({"name": name, "password": "hopper123"}));
        let (_, v) = send(&app, claim("CargoShorts")).await;
        let admin = v["token"].as_str().unwrap().to_string();
        moderation::move_account(&app.db.write(), "cargoshorts", "cargo shorts", "cargo shorts").unwrap();
        let (_, v) = send(&app, claim("Ann")).await;
        let ann = v["token"].as_str().unwrap().to_string();

        let (s, _) = send(&app, rpc_req("sendFeedback", json!({"kind": "idea", "message": "  a pirate zone!  ", "name": "Bo"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("sendFeedback", json!({"token": ann, "kind": "bug", "message": "logs vanish"}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("sendFeedback", json!({"message": " "}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);

        let (_, v) = send(&app, rpc_req("adminOverview", json!({"token": admin}))).await;
        let fb = v["feedback"].as_array().unwrap();
        assert_eq!(fb.len(), 2);
        assert_eq!(fb[0]["name"], "Ann");
        assert_eq!(fb[0]["kind"], "bug");
        assert_eq!(fb[0]["claimed"], true);
        assert_eq!(fb[1]["name"], "Bo");
        assert_eq!(fb[1]["message"], "a pirate zone!");
        assert_eq!(fb[1]["claimed"], false);
        let id = fb[1]["id"].as_i64().unwrap();

        let (s, _) = send(&app, rpc_req("adminFeedback", json!({"token": ann, "id": id, "delete": true}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST, "admins only");
        let (s, _) = send(&app, rpc_req("adminFeedback", json!({"token": admin, "id": id, "done": true}))).await;
        assert_eq!(s, StatusCode::OK);
        let (s, _) = send(&app, rpc_req("adminFeedback", json!({"token": admin, "id": fb[0]["id"], "delete": true}))).await;
        assert_eq!(s, StatusCode::OK);
        let (_, v) = send(&app, rpc_req("adminOverview", json!({"token": admin}))).await;
        assert_eq!(v["feedback"].as_array().unwrap().len(), 1);
        assert_eq!(v["feedback"][0]["done"], true);

        // A handful an hour from one network, then "slow down".
        for _ in 0..4 {
            send(&app, rpc_req("sendFeedback", json!({"message": "more hats"}))).await;
        }
        let (s, _) = send(&app, rpc_req("sendFeedback", json!({"message": "more hats"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
    }

    #[tokio::test]
    async fn signed_in_players_vote_on_ideas() {
        let app = app();
        let claim = |name: &str| rpc_req("claim", json!({"name": name, "password": "hopper123"}));
        let (_, v) = send(&app, claim("Ann")).await;
        let ann = v["token"].as_str().unwrap().to_string();
        let (_, v) = send(&app, claim("Bo")).await;
        let bo = v["token"].as_str().unwrap().to_string();
        for m in ["a pirate zone", "more hats", "see www.example.com", "a moon zone"] {
            send(&app, rpc_req("sendFeedback", json!({"message": m, "name": "Cy"}))).await;
        }

        // Guests can't see the list or vote.
        let (s, _) = send(&app, rpc_req("ideas", json!({}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, _) = send(&app, rpc_req("voteIdea", json!({"id": 1, "vote": 1}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);

        // Signed in: newest first while nobody has voted; links stay hidden.
        let (_, v) = send(&app, rpc_req("ideas", json!({"token": ann}))).await;
        let msgs = |v: &serde_json::Value| v["ideas"].as_array().unwrap().iter().map(|n| n["message"].as_str().unwrap().to_string()).collect::<Vec<_>>();
        assert_eq!(msgs(&v), ["a moon zone", "more hats", "a pirate zone"]);
        assert!(v["ideas"][0].get("net").is_none());
        let id_of = |v: &serde_json::Value, m: &str| v["ideas"].as_array().unwrap().iter().find(|n| n["message"] == m).unwrap()["id"].as_i64().unwrap();
        let (pirate, hats, moon) = (id_of(&v, "a pirate zone"), id_of(&v, "more hats"), id_of(&v, "a moon zone"));

        // Two ups beat one up; a down sinks below no votes.
        send(&app, rpc_req("voteIdea", json!({"token": ann, "id": pirate, "vote": 1}))).await;
        send(&app, rpc_req("voteIdea", json!({"token": bo, "id": pirate, "vote": 1}))).await;
        send(&app, rpc_req("voteIdea", json!({"token": bo, "id": hats, "vote": 1}))).await;
        let (s, v) = send(&app, rpc_req("voteIdea", json!({"token": ann, "id": moon, "vote": -1}))).await;
        assert_eq!(s, StatusCode::OK);
        assert_eq!(msgs(&v), ["a pirate zone", "more hats", "a moon zone"]);
        assert_eq!(v["ideas"][0]["up"], 2);
        assert_eq!(v["ideas"][0]["mine"], 1);
        assert_eq!(v["ideas"][2]["down"], 1);

        // Voting again changes your vote rather than adding one; 0 takes it back.
        send(&app, rpc_req("voteIdea", json!({"token": ann, "id": pirate, "vote": -1}))).await;
        let (_, v) = send(&app, rpc_req("voteIdea", json!({"token": ann, "id": moon, "vote": 0}))).await;
        // A tie on score goes to the one more people wanted.
        assert_eq!(msgs(&v), ["more hats", "a pirate zone", "a moon zone"]);
        let pirate_row = &v["ideas"][1];
        assert_eq!((pirate_row["up"].as_i64(), pirate_row["down"].as_i64(), pirate_row["mine"].as_i64()), (Some(1), Some(1), Some(-1)));
        let (_, v) = send(&app, rpc_req("ideas", json!({"token": bo}))).await;
        assert_eq!(v["ideas"][1]["mine"], 1, "Bo sees their own vote");

        // The hidden one can't be voted on, and neither can one that's gone.
        let (s, _) = send(&app, rpc_req("voteIdea", json!({"token": ann, "id": 3, "vote": 1}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, _) = send(&app, rpc_req("voteIdea", json!({"token": ann, "id": 99, "vote": 1}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
    }

    #[tokio::test]
    async fn admin_page_is_locked_down() {
        let res = router(app()).oneshot(Request::get("/admin").body(Body::empty()).unwrap()).await.unwrap();
        assert_eq!(res.status(), StatusCode::OK);
        assert_eq!(res.headers()[header::X_FRAME_OPTIONS], "DENY");
        assert_eq!(res.headers()["x-robots-tag"], "noindex");
    }

    #[tokio::test]
    async fn sockets_drop_huge_messages() {
        use tokio_tungstenite::tungstenite::Message as M;
        let app = app();
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(std::future::IntoFuture::into_future(axum::serve(listener, router(app.clone()))));
        let (mut ws, _) = tokio_tungstenite::connect_async(format!("ws://{addr}/live")).await.unwrap();
        let _ = ws.send(M::Text("x".repeat(limits::MAX_MESSAGE * 4).into())).await;
        let closed = tokio::time::timeout(std::time::Duration::from_secs(5), async {
            loop {
                match ws.next().await {
                    None | Some(Err(_)) | Some(Ok(M::Close(_))) => return true,
                    _ => continue,
                }
            }
        })
        .await;
        assert_eq!(closed, Ok(true));
    }

    #[tokio::test]
    async fn two_hoppers_over_websockets() {
        use tokio_tungstenite::tungstenite::Message as M;
        type Ws = tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>>;
        let app = app();
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(std::future::IntoFuture::into_future(axum::serve(listener, router(app.clone()))));

        let connect = || async move { tokio_tungstenite::connect_async(format!("ws://{addr}/ws/party1")).await.unwrap().0 };
        async fn next(ws: &mut Ws, kind: &str, ok: impl Fn(&Value) -> bool) -> Value {
            loop {
                let Some(Ok(M::Text(t))) = ws.next().await else { continue };
                let v: Value = serde_json::from_str(&t).unwrap();
                if v["type"] == kind && ok(&v) {
                    return v;
                }
            }
        }
        let mut a = connect().await;
        a.send(M::Text(r#"{"type":"join","pid":"aaa","name":"Ann"}"#.into())).await.unwrap();
        next(&mut a, "room", |v| v["you"] == 0).await;
        let mut b = connect().await;
        b.send(M::Text(r#"{"type":"join","pid":"bbb","name":"Bo"}"#.into())).await.unwrap();
        next(&mut b, "room", |v| v["you"] == 1).await;

        // The room's video call: everyone hears who's in it, and a ticket
        // needs a seat.
        a.send(M::Text(r#"{"type":"call","on":true}"#.into())).await.unwrap();
        let r = next(&mut b, "room", |v| v["seats"][0]["calling"] == true).await;
        assert_eq!(r["seats"][1]["calling"], false);
        let (s, v) = send(&app, rpc_req("callTicket", json!({"room": "party1", "pid": "bbb"}))).await;
        assert_eq!(s, StatusCode::OK, "{v}");
        let ticket = v["ticket"].as_str().unwrap();
        let claims = base64::Engine::decode(&base64::engine::general_purpose::URL_SAFE_NO_PAD, ticket.split('.').nth(1).unwrap()).unwrap();
        let claims: Value = serde_json::from_slice(&claims).unwrap();
        assert_eq!((claims["iss"].as_str(), claims["room"].as_str(), claims["name"].as_str()), (Some("jumpy"), Some("party1"), Some("Bo")));
        assert!(!claims["sub"].as_str().unwrap().contains("bbb"), "the pid holds a seat: nobody else may see it");
        for (room, pid) in [("party1", "ccc"), ("party2", "bbb")] {
            let (s, _) = send(&app, rpc_req("callTicket", json!({"room": room, "pid": pid}))).await;
            assert_eq!(s, StatusCode::BAD_REQUEST);
        }

        b.send(M::Text(r#"{"type":"start"}"#.into())).await.unwrap();
        let ra = next(&mut a, "room", |v| v["phase"] == "playing").await;
        let rb = next(&mut b, "room", |v| v["phase"] == "playing").await;
        assert_eq!(ra["seed"], rb["seed"], "one world for everyone");

        a.send(M::Text(r#"{"type":"pos","x":5,"y":2,"best":2}"#.into())).await.unwrap();
        let p = next(&mut b, "pos", |_| true).await;
        assert_eq!(p["slot"], 0);
        assert_eq!(p["y"], 2);

        a.send(M::Text(r#"{"type":"out","best":2,"how":"splash"}"#.into())).await.unwrap();
        drop(b);
        let over = next(&mut a, "room", |v| v["phase"] == "over").await;
        assert_eq!(over["seats"][0]["how"], "splash");
    }

    /// A friend watching a solo run calls, and the player hears about it.
    #[tokio::test]
    async fn a_watcher_starts_a_video_call() {
        use tokio_tungstenite::tungstenite::Message as M;
        type Ws = tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>>;
        let app = app();
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(std::future::IntoFuture::into_future(axum::serve(listener, router(app.clone()))));
        let mut tokens = vec![];
        for name in ["Pip", "Bo", "Zed"] {
            let (_, v) = send(&app, rpc_req("claim", json!({"name": name, "password": "hopper123"}))).await;
            tokens.push(v["token"].as_str().unwrap().to_string());
        }
        for (who, whom) in [(0, "bo"), (1, "pip")] {
            let (s, _) = send(&app, rpc_req("addFriend", json!({"token": tokens[who], "name": whom}))).await;
            assert_eq!(s, StatusCode::OK);
        }
        async fn until(ws: &mut Ws, ok: impl Fn(&Value) -> bool) -> Value {
            let look = async {
                loop {
                    let Some(Ok(M::Text(t))) = ws.next().await else { continue };
                    let v: Value = serde_json::from_str(&t).unwrap();
                    if ok(&v) {
                        return v;
                    }
                }
            };
            tokio::time::timeout(std::time::Duration::from_secs(5), look).await.expect("heard in time")
        }
        let mut pip = tokio_tungstenite::connect_async(format!("ws://{addr}/live")).await.unwrap().0;
        pip.send(M::Text(json!({"token": tokens[0]}).to_string().into())).await.unwrap();
        let v = until(&mut pip, |v| v["signedIn"] == true).await;
        assert_eq!((&v["call"]["names"], &v["call"]["in"]), (&json!([]), &json!(false)));
        pip.send(M::Text(r#"{"type":"soloPos","seed":1,"t":0,"x":5,"y":1,"best":1}"#.into())).await.unwrap();

        // A stranger can't watch, call, or get a ticket.
        let mut zed = tokio_tungstenite::connect_async(format!("ws://{addr}/ws/watch/pip")).await.unwrap().0;
        zed.send(M::Text(json!({"type": "join", "token": tokens[2]}).to_string().into())).await.unwrap();
        until(&mut zed, |v| v["type"] == "error").await;
        zed.send(M::Text(r#"{"type":"call","on":true}"#.into())).await.unwrap();
        let (s, _) = send(&app, rpc_req("soloCallTicket", json!({"token": tokens[2], "name": "pip"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);
        let (s, _) = send(&app, rpc_req("soloCallTicket", json!({"token": "", "name": "pip"}))).await;
        assert_eq!(s, StatusCode::BAD_REQUEST);

        let mut bo = tokio_tungstenite::connect_async(format!("ws://{addr}/ws/watch/pip")).await.unwrap().0;
        bo.send(M::Text(json!({"type": "join", "token": tokens[1]}).to_string().into())).await.unwrap();
        let v = until(&mut bo, |v| v["type"] == "room").await;
        let id = v["call"]["id"].as_str().unwrap().to_string();
        assert!(id.len() <= 64 && id.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_'), "an id Piper takes: {id}");
        bo.send(M::Text(r#"{"type":"call","on":true}"#.into())).await.unwrap();
        let v = until(&mut pip, |v| v["call"]["names"][0].is_string()).await;
        assert_eq!(v["call"], json!({"id": id, "who": "pip", "names": ["Bo"], "in": false}));

        // Tickets to the same call for both, as different people.
        let mut subs = vec![];
        for token in &tokens[..2] {
            let (s, v) = send(&app, rpc_req("soloCallTicket", json!({"token": token, "name": "pip"}))).await;
            assert_eq!(s, StatusCode::OK, "{v}");
            let claims = v["ticket"].as_str().unwrap().split('.').nth(1).unwrap();
            let claims = base64::Engine::decode(&base64::engine::general_purpose::URL_SAFE_NO_PAD, claims).unwrap();
            let claims: Value = serde_json::from_slice(&claims).unwrap();
            assert_eq!(claims["room"], id.as_str());
            subs.push(claims["sub"].clone());
        }
        assert_ne!(subs[0], subs[1]);

        pip.send(M::Text(r#"{"type":"soloCall","on":true}"#.into())).await.unwrap();
        until(&mut bo, |v| v["call"]["names"] == json!(["Pip"])).await;
        // Closing the page is leaving the call.
        drop(bo);
        let v = until(&mut pip, |v| v["call"]["names"] == json!([])).await;
        assert_eq!(v["call"]["in"], true);
    }
}
