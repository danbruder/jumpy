//! The JSON RPC methods (`POST /rpc/{method}`). There are no accounts: a
//! name lives in the browser, and rooms are a link or a six-digit code.

use anyhow::Result;
use serde::Deserialize;
use serde_json::{json, Value};

use crate::accounts;
use crate::favorites;
use crate::feedback;
use crate::levels;
use crate::app::App;
use crate::limits;
use crate::moderation;
use crate::scores;
use crate::util::{clean_name, oops};

#[derive(Deserialize)]
struct NameIn {
    name: String,
}

#[derive(Deserialize)]
struct TokenIn {
    #[serde(default)]
    token: String,
}

#[derive(Deserialize)]
struct WalletIn {
    #[serde(default)]
    coins: i64,
    #[serde(default)]
    owned: Vec<String>,
    #[serde(default)]
    skin: String,
}

#[derive(Deserialize)]
struct ClaimIn {
    name: String,
    password: String,
    #[serde(flatten)]
    wallet: WalletIn,
}

#[derive(Deserialize)]
struct LoginIn {
    name: String,
    password: String,
}

#[derive(Deserialize)]
struct SaveWalletIn {
    #[serde(default)]
    token: String,
    #[serde(flatten)]
    wallet: WalletIn,
}

#[derive(Deserialize)]
struct FriendIn {
    #[serde(default)]
    token: String,
    name: String,
}

/// The signed-in account, or a "sign in" error.
fn signed_in(app: &App, token: &str) -> Result<accounts::Account> {
    accounts::by_token(&app.db.read(), token)?.ok_or_else(|| oops("Please sign in again."))
}

/// Mark the leaderboard names that have the game open right now.
fn with_online(app: &App, mut top: Vec<Value>) -> Vec<Value> {
    let wins = scores::daily_wins(&app.db.read(), scores::daily_today()).unwrap_or_default();
    for row in top.iter_mut() {
        let key = accounts::key_of(row["name"].as_str().unwrap_or(""));
        row["online"] = json!(app.presence.online(&key));
        row["wins"] = json!(wins.get(&key).copied().unwrap_or(0));
    }
    top
}

/// How many daily challenges this claimed name has won.
fn wins_of(app: &App, key: &str) -> i64 {
    let wins = scores::daily_wins(&app.db.read(), scores::daily_today());
    wins.ok().and_then(|w| w.get(key).copied()).unwrap_or(0)
}

/// A player's friends and requests, with who's online and in a room.
fn friends_json(app: &App, me: &str) -> Result<Vec<Value>> {
    let list = accounts::friends(&app.db.read(), me)?;
    Ok(list
        .iter()
        .map(|f| {
            let friend = f.status == "friend";
            let room = if friend { app.hub.where_is(&f.key) } else { None };
            json!({
                "name": f.name,
                "status": f.status,
                "online": friend && app.presence.online(&f.key),
                "inRoom": room.is_some(),
                "roomFull": room.as_ref().is_some_and(|r| app.hub.is_full(r)),
                "solo": friend && room.is_none() && app.solos.playing(&f.key),
                "roomMode": room.as_ref().map(|r| app.hub.mode(r)),
                "building": if friend { app.solos.building(&f.key).map(|(code, name)| json!({"code": code, "name": name})) } else { None },
            })
        })
        .collect())
}

/// The video call around a player's solo runs, as `me` (the player, or a
/// friend watching) sees it. Null when there are no video calls here.
pub fn solo_call(app: &App, them: &str, me: &str) -> Value {
    let Some(piper) = &app.piper else { return Value::Null };
    let (names, inside) = app.solos.in_call(them, me);
    json!({"id": piper.solo_call(them), "who": them, "names": names, "in": inside})
}

/// What a home screen shows live: how many are playing, which claimed
/// names are online, your friends, and the scores' version.
pub fn live_view(app: &App, me: Option<&accounts::Account>) -> Result<Value> {
    let mut online: Vec<String> = app.presence.online_keys().into_iter().filter(|k| app.moderation.account_ban(k) == moderation::NONE).collect();
    online.sort();
    Ok(json!({
        "type": "live",
        "players": app.presence.count(),
        "rooms": app.hub.live(),
        "online": online,
        "friends": match me { Some(a) => friends_json(app, &a.key)?, None => vec![] },
        "signedIn": me.is_some(),
        "watchers": me.map_or(0, |a| app.solos.watching(&a.key)),
        "watcherNames": me.map_or_else(Vec::new, |a| app.solos.watcher_names(&a.key)),
        "call": me.map(|a| solo_call(app, &a.key, &a.key)),
        "scores": app.scores.load(std::sync::atomic::Ordering::Relaxed),
    }))
}

fn wallet(w: &WalletIn) -> accounts::Wallet<'_> {
    accounts::Wallet { coins: w.coins, owned: &w.owned, skin: &w.skin }
}

#[derive(Deserialize)]
struct CodeIn {
    code: String,
}

#[derive(Deserialize)]
struct CallIn {
    room: String,
    /// The browser's id: what holds its seat.
    pid: String,
}

#[derive(Deserialize)]
struct ScoreIn {
    #[serde(default)]
    token: String,
    score: i64,
    /// The daily challenge's date (YYYY-MM-DD), for a daily run.
    #[serde(default)]
    daily: Option<String>,
    /// Set when the run was a built level: those never count.
    #[serde(default)]
    level: Option<String>,
}

#[derive(Deserialize, Default)]
struct ScoresIn {
    #[serde(default)]
    daily: Option<String>,
    /// For the full board: where to start, and how many (at most 100).
    #[serde(default)]
    offset: Option<i64>,
    #[serde(default)]
    limit: Option<i64>,
}

/// A daily challenge date: YYYY-MM-DD. Everyone's day is US Eastern
/// (`scores::daily_today`); a day back is still fine for a run that
/// finished just after midnight or was sent late from offline.
fn daily_mode(date: &str) -> Result<String> {
    let d = chrono::NaiveDate::parse_from_str(date, "%Y-%m-%d").map_err(|_| oops("That's not a day."))?;
    let today = scores::daily_today();
    if (d - today).num_days().abs() > 1 {
        return Err(oops("That daily challenge is over."));
    }
    Ok(format!("daily:{d}"))
}

fn parse<T: serde::de::DeserializeOwned>(body: &Value) -> Result<T> {
    serde_json::from_value(body.clone()).map_err(|_| oops("That request didn't make sense."))
}

/// Spend one of `rule` for this caller, or say to slow down.
fn limit(app: &App, what: &'static str, key: &str, rule: limits::Rule, msg: &str) -> Result<()> {
    if app.limits.take(what, key, rule) {
        Ok(())
    } else {
        Err(oops(msg))
    }
}

/// The signed-in admin, or the same answer as for a method that isn't there.
fn admin(app: &App, body: &Value) -> Result<accounts::Account> {
    accounts::by_token(&app.db.read(), body["token"].as_str().unwrap_or(""))?
        .filter(|a| moderation::is_admin(&a.key))
        .ok_or_else(|| oops("No such method."))
}

const SLOW_DOWN: &str = "That's a lot of tries. Wait a few minutes and try again.";

pub async fn dispatch(app: &App, method: &str, body: &Value, ip: &str) -> Result<Value> {
    match method {
        // A new room, classic or race, through the maker's zones. Both are
        // fixed for the room.
        "createRoom" => {
            limit(app, "newroom", ip, limits::NEW_ROOM, "You've made a lot of rooms. Wait a few minutes and try again.")?;
            let race = body["mode"].as_str() == Some("race");
            let level = levels::clean_code(&body["level"]);
            let id = app.hub.open_new(race, crate::rooms::clean_zones(&body["zones"]), level).ok_or_else(|| oops(crate::rooms::TOO_MANY))?;
            Ok(json!({"id": id}))
        }

        // ---- Claimed names.
        "claim" => {
            let b: ClaimIn = parse(body)?;
            accounts::check_claim(&app.db.read(), &b.name, &b.password)?;
            limit(app, "claim", ip, limits::CLAIM, SLOW_DOWN)?;
            let pass_hash = accounts::hash_async(b.password.clone()).await?;
            let (acc, token) = accounts::claim_hashed(&app.db.write(), &b.name, &pass_hash, wallet(&b.wallet))?;
            moderation::claimed_from(&app.db.write(), &acc.key, &app.moderation.origin(ip))?;
            Ok(json!({"token": token, "account": acc.json()}))
        }
        "login" => {
            let b: LoginIn = parse(body)?;
            let key = accounts::key_of(&b.name);
            // Per IP, and per name from anywhere: guessing someone's
            // password takes years, not minutes.
            if !app.limits.has("loginname", &key, limits::LOGIN_NAME) {
                return Err(oops(SLOW_DOWN));
            }
            limit(app, "login", ip, limits::LOGIN_IP, SLOW_DOWN)?;
            let stored = accounts::pass_hash(&app.db.read(), &b.name)?;
            let ok = match stored {
                Some(h) if b.password.len() <= 256 => accounts::verify_async(b.password.clone(), h).await,
                _ => false,
            };
            if !ok {
                app.limits.take("loginname", &key, limits::LOGIN_NAME);
                return Err(oops(accounts::WRONG));
            }
            let (acc, token) = accounts::start(&app.db.write(), &b.name)?;
            Ok(json!({"token": token, "account": acc.json()}))
        }
        "logout" => {
            let b: TokenIn = parse(body)?;
            accounts::logout(&app.db.write(), &b.token)?;
            Ok(json!({}))
        }
        "me" => {
            let b: TokenIn = parse(body)?;
            Ok(json!({"account": signed_in(app, &b.token)?.json()}))
        }
        "saveZones" => {
            let acc = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            let zones = crate::rooms::clean_zones(&body["zones"]);
            accounts::save_zones(&app.db.write(), &acc.key, &zones)?;
            Ok(json!({"zones": zones}))
        }
        "saveWallet" => {
            let b: SaveWalletIn = parse(body)?;
            let acc = signed_in(app, &b.token)?;
            accounts::save_wallet(&app.db.write(), &acc.key, wallet(&b.wallet))?;
            Ok(json!({}))
        }

        // ---- Friends.
        "friends" => {
            let b: TokenIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            Ok(json!({"friends": friends_json(app, &me.key)?}))
        }
        "addFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            // From a shadow-banned connection, the request goes nowhere.
            if app.moderation.net_ban(&app.moderation.net(ip)) != moderation::NONE {
                return Ok(json!({"name": clean_name(&b.name)}));
            }
            let name = accounts::befriend(&app.db.write(), &me.key, &b.name)?;
            app.presence.pulse.bump();
            Ok(json!({"name": name}))
        }
        // Names to add as you type one.
        "searchNames" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            Ok(json!({"names": accounts::search(&app.db.read(), &me.key, &b.name, 8)?}))
        }
        "acceptFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            accounts::accept(&app.db.write(), &me.key, &b.name)?;
            app.presence.pulse.bump();
            Ok(json!({}))
        }
        "removeFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            accounts::unfriend(&app.db.write(), &me.key, &b.name)?;
            app.presence.pulse.bump();
            Ok(json!({}))
        }
        // Invite a friend to the room you're in: a little note pops up in the
        // corner of their screen with a Join button.
        "invite" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            limit(app, "invite", &me.key, limits::INVITE, "That's a lot of invites! Give your friends a moment.")?;
            let them = accounts::key_of(&b.name);
            if !accounts::are_friends(&app.db.read(), &me.key, &them)? {
                return Err(oops("You can only invite friends."));
            }
            let room = app.hub.where_is(&me.key).ok_or_else(|| oops("Join a room first, then invite friends to it."))?;
            if !app.presence.online(&them) {
                return Err(oops("They're not online right now."));
            }
            // From a shadow-banned connection, the invite goes nowhere.
            if app.moderation.net_ban(&app.moderation.net(ip)) == moderation::NONE {
                app.solos.invite(&them, &me.name, &room);
            }
            Ok(json!({}))
        }
        // The room a friend is playing in, to go straight in if there's space.
        "friendRoom" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let them = accounts::key_of(&b.name);
            if !accounts::are_friends(&app.db.read(), &me.key, &them)? {
                return Err(oops("You can only join friends."));
            }
            let room = app.hub.where_is(&them).ok_or_else(|| oops("They're not in a room right now."))?;
            if app.hub.is_full(&room) {
                return Err(oops("Their room is full (four hoppers). Try again when someone leaves."));
            }
            Ok(json!({"room": room}))
        }
        // Into the video call with the others in your room.
        "callTicket" => {
            let b: CallIn = parse(body)?;
            let piper = app.piper.as_ref().ok_or_else(|| oops("Video calls aren't set up here."))?;
            let name = app.hub.seated(&b.room, &b.pid).ok_or_else(|| oops("Only hoppers in the room can join its video call."))?;
            Ok(json!({"ticket": piper.ticket(&b.room, &b.pid, &name)}))
        }
        // Into the video call around a player's solo runs: theirs, and for
        // the friends who may watch them.
        "soloCallTicket" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let piper = app.piper.as_ref().ok_or_else(|| oops("Video calls aren't set up here."))?;
            let them = accounts::key_of(&b.name);
            if me.key != them && !accounts::are_friends(&app.db.read(), &me.key, &them)? {
                return Err(oops("You can only video call your friends."));
            }
            Ok(json!({"ticket": piper.ticket(&piper.solo_call(&them), &me.key, &me.name)}))
        }
        // A typed join code: the room's id, if it's open.
        "findRoom" => {
            let b: CodeIn = parse(body)?;
            limit(app, "findroom", ip, limits::FIND_ROOM, "That's a lot of codes. Wait a few minutes and try again.")?;
            let hidden = app.moderation.net_ban(&app.moderation.net(ip)) != moderation::NONE;
            match app.hub.find(&b.code).filter(|_| !hidden) {
                Some(id) => Ok(json!({"id": id})),
                None => Err(oops("No room with that code. Check the numbers?")),
            }
        }
        // What a name will show as, so the page can say so straight away.
        "cleanName" => {
            let b: NameIn = parse(body)?;
            let name = clean_name(&b.name);
            Ok(json!({"name": name, "claimed": accounts::claimed(&app.db.read(), &name)?}))
        }
        // Favorite levels. `favorites` adds any it's sent (the ones starred on
        // this device before signing in) and returns them all.
        "favorites" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            if let Some(add) = body["add"].as_array() {
                let w = app.db.write();
                for f in add.iter().take(favorites::MAX as usize) {
                    if let Some(seed) = favorites::clean_seed(&f["seed"]) {
                        let at = f["at"].as_i64().unwrap_or_else(crate::db::now_ms);
                        favorites::add(&w, &me.key, seed, &crate::rooms::clean_zones(&f["zones"]), at)?;
                    }
                }
            }
            Ok(json!({"favorites": favorites::list(&app.db.read(), &me.key)?}))
        }
        "unfavorite" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            let seed = favorites::clean_seed(&body["seed"]).ok_or_else(|| oops("That isn't a level."))?;
            favorites::remove(&app.db.write(), &me.key, seed, &crate::rooms::clean_zones(&body["zones"]))?;
            Ok(json!({"favorites": favorites::list(&app.db.read(), &me.key)?}))
        }
        // Levels you built. `levels` saves any it's sent (ones built on this
        // device before signing in, or just saved), takes out any in
        // `remove`, and returns them all.
        "levels" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            {
                let w = app.db.write();
                if let Some(gone) = body["remove"].as_array() {
                    for c in gone.iter().take(levels::MAX as usize).filter_map(levels::clean_code) {
                        levels::remove(&w, &me.key, &c)?;
                    }
                }
                if let Some(add) = body["add"].as_array() {
                    for l in add.iter().take(levels::MAX as usize) {
                        if let Some(code) = levels::clean_code(&l["code"]) {
                            let at = l["at"].as_i64().unwrap_or_else(crate::db::now_ms);
                            levels::add(&w, &me.key, &code, &levels::clean_name(&l["name"]), at)?;
                        }
                    }
                }
            }
            Ok(json!({"levels": levels::list(&app.db.read(), &me.key)?}))
        }
        // The latest levels your friends built.
        "friendLevels" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            Ok(json!({"levels": levels::friends(&app.db.read(), &me.key, 50)?}))
        }
        // A built level's fastest finishes.
        "levelTimes" => {
            let Some(code) = levels::clean_code(&body["code"]) else { return Err(oops("That isn't a level.")) };
            Ok(json!({"times": levels::times(&app.db.read(), &code, 10)?}))
        }
        // You reached a built level's flag: your time goes on its board if
        // the server saw you playing that level and the time fits.
        "levelFinish" => {
            let acc = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            let Some(code) = levels::clean_code(&body["code"]) else { return Err(oops("That isn't a level.")) };
            let ms = body["ms"].as_i64().unwrap_or(0);
            let rows = levels::rows(&code).unwrap_or(1) as i64;
            let counted = match app.solos.level_run(&acc.key) {
                // At least ~a hop per row, and no faster than the server's
                // own clock says the run has been going (plus a little slack).
                Some((playing, start_at)) => playing == code && ms >= rows * 100 && ms <= db_now() - start_at + 3000,
                None => false,
            };
            if counted && !app.moderation.hidden(Some(&acc.key), &app.moderation.net(ip)) {
                levels::record_time(&app.db.write(), &code, &acc.key, ms)?;
            }
            Ok(json!({"counted": counted, "times": levels::times(&app.db.read(), &code, 10)?}))
        }
        // A friend's page: their hopper, best, average, recent runs and
        // the levels they built. Friends only (accepted, neither banned).
        "friendPage" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            let them = accounts::key_of(body["name"].as_str().unwrap_or(""));
            let db = app.db.read();
            if them.is_empty() || !accounts::are_friends(&db, &me.key, &them)? {
                return Err(oops("Only your friends' pages open."));
            }
            let (name, skin): (String, String) =
                db.query_row("SELECT name, skin FROM accounts WHERE key = ?1", [&them], |r| Ok((r.get(0)?, r.get(1)?)))?;
            let (best, runs, total) = scores::stats(&db, &them)?;
            let recent = scores::recent(&db, &them, 40)?;
            let wins = scores::daily_wins(&db, scores::daily_today())?.get(&them).copied().unwrap_or(0);
            Ok(json!({
                "name": name, "skin": skin, "best": best, "runs": runs, "total": total, "recent": recent, "wins": wins,
                "levels": levels::of_friend(&db, &them, 50)?,
            }))
        }
        // Your best (as the leaderboard shows it) and your average.
        "myStats" => {
            let b: TokenIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let (best, runs, total) = scores::stats(&app.db.read(), &me.key)?;
            let recent = scores::recent(&app.db.read(), &me.key, 40)?;
            Ok(json!({"best": best, "runs": runs, "total": total, "recent": recent, "wins": wins_of(app, &me.key)}))
        }
        "scores" => {
            let b: ScoresIn = parse(body).unwrap_or_default();
            let mode = b.daily.as_deref().map(daily_mode).transpose()?;
            let (offset, limit) = (b.offset.unwrap_or(0).clamp(0, 1_000_000), b.limit.unwrap_or(10).clamp(1, 100));
            let mut rows = scores::page(&app.db.read(), limit + 1, offset, mode.as_deref())?;
            let more = rows.len() as i64 > limit;
            rows.truncate(limit as usize);
            Ok(json!({"top": with_online(app, rows), "more": more}))
        }
        // A solo run (played on the page, maybe offline, sent when online).
        "submitScore" => {
            let b: ScoreIn = parse(body)?;
            let mode = match b.daily.as_deref().filter(|d| !d.is_empty()) {
                Some(d) => daily_mode(d)?,
                None => "solo".into(),
            };
            // Guests' runs don't count: the leaderboards are for claimed names.
            let Some(acc) = accounts::by_token(&app.db.read(), &b.token)? else {
                return Err(oops("Claim your name to get on the leaderboard."));
            };
            // Built levels never count (the page doesn't send them; this
            // catches one that does while the level is still on screen).
            if b.level.is_some() || app.solos.on_level(&acc.key) {
                return Ok(json!({"top": with_online(app, scores::top(&app.db.read(), 10, None)?)}));
            }
            if !app.moderation.hidden(Some(&acc.key), &app.moderation.net(ip)) {
                scores::record(&app.db.write(), &acc.name, b.score, &mode, None, Some(&acc.key))?;
            }
            app.scores.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            app.presence.pulse.bump();
            Ok(json!({"top": with_online(app, scores::top(&app.db.read(), 10, None)?)}))
        }
        // An idea, a bug or other feedback, from anyone (guests too). From a
        // banned player it goes nowhere, quietly.
        "sendFeedback" => {
            let message = feedback::clean(body["message"].as_str().unwrap_or(""))?;
            let kind = feedback::clean_kind(&body["kind"]);
            limit(app, "feedback", ip, limits::FEEDBACK, "Thanks! That's plenty for now. Send more in a little while.")?;
            let acc = accounts::by_token(&app.db.read(), body["token"].as_str().unwrap_or(""))?;
            let origin = app.moderation.origin(ip);
            if !app.moderation.hidden(acc.as_ref().map(|a| a.key.as_str()), &origin.net) {
                let name = match &acc {
                    Some(a) => a.name.clone(),
                    None => clean_name(body["name"].as_str().unwrap_or("")),
                };
                feedback::add(
                    &app.db.write(),
                    &feedback::Note { kind, message: &message, name: &name, account: acc.as_ref().map(|a| a.key.as_str()), country: &origin.country, net: &origin.net },
                )?;
            }
            Ok(json!({}))
        }
        // Everyone's ideas and bugs, most wanted first, for claimed names only.
        "ideas" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            Ok(json!({"ideas": feedback::public(&app.db.read(), &me.key)?}))
        }
        // Vote an idea up (1), down (-1) or take the vote back (0). One vote
        // per claimed name per idea.
        "voteIdea" => {
            let me = signed_in(app, body["token"].as_str().unwrap_or(""))?;
            limit(app, "vote", &me.key, limits::VOTE, "Whoa, lots of votes! Take a breather.")?;
            let id = body["id"].as_i64().ok_or_else(|| oops("That idea is gone."))?;
            let vote = body["vote"].as_i64().unwrap_or(0).signum();
            // Done ideas are settled: no more voting on them.
            if feedback::is_done(&app.db.read(), id)? == Some(true) {
                return Err(oops("That one's already done!"));
            }
            if !feedback::vote(&app.db.write(), id, &me.key, vote)? {
                return Err(oops("That idea is gone."));
            }
            Ok(json!({"ideas": feedback::public(&app.db.read(), &me.key)?}))
        }
        // ---- The admin page (admins' claimed names only).
        "adminOverview" => {
            admin(app, body)?;
            let conn = app.db.read();
            let names: std::collections::HashMap<String, String> = {
                let mut st = conn.prepare("SELECT key, name FROM accounts")?;
                let rows = st.query_map([], |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?)))?;
                rows.collect::<rusqlite::Result<_>>()?
            };
            let name_of = |k: &str| names.get(k).cloned().unwrap_or_else(|| k.to_string());
            let mut online: Vec<String> = app.presence.online_keys().iter().map(|k| name_of(k)).collect();
            online.sort();
            let banned: Vec<Value> = {
                let mut st = conn.prepare("SELECT name, ban FROM accounts WHERE ban != 0 ORDER BY name")?;
                let rows = st.query_map([], |r| Ok(json!({"name": r.get::<_, String>(0)?, "ban": r.get::<_, i64>(1)?})))?;
                rows.collect::<rusqlite::Result<_>>()?
            };
            Ok(json!({
                "players": app.presence.count(),
                "online": online,
                "rooms": app.hub.admin_view(),
                "watching": app.solos.pairs().into_iter().map(|(who, k)| json!({"watcher": who, "player": name_of(&k)})).collect::<Vec<_>>(),
                "signups": moderation::signups(&conn, 200)?,
                "requests": moderation::friend_requests(&conn, 100)?,
                "banned": banned,
                "netBans": moderation::net_bans(&conn)?,
                "feedback": feedback::list(&conn, 500)?,
            }))
        }
        "adminBan" => {
            let me = admin(app, body)?;
            let key = accounts::key_of(body["name"].as_str().unwrap_or(""));
            let level = body["ban"].as_i64().unwrap_or(0);
            if key == me.key {
                return Err(oops("That's you!"));
            }
            if !app.moderation.ban_account(&app.db.write(), &key, level)? {
                return Err(oops("Nobody has that name."));
            }
            if level != moderation::NONE {
                app.hub.kick(&key);
                app.solos.end(&key);
            }
            app.presence.pulse.bump();
            Ok(json!({}))
        }
        "adminDelete" => {
            let me = admin(app, body)?;
            let key = accounts::key_of(body["name"].as_str().unwrap_or(""));
            if key == me.key {
                return Err(oops("That's you!"));
            }
            if !moderation::delete_account(&app.db.write(), &key)? {
                return Err(oops("Nobody has that name."));
            }
            app.moderation.reload(&app.db.read())?;
            app.hub.kick(&key);
            app.solos.end(&key);
            app.scores.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            app.presence.pulse.bump();
            Ok(json!({}))
        }
        "adminRename" => {
            let me = admin(app, body)?;
            let old = accounts::key_of(body["name"].as_str().unwrap_or(""));
            if old == me.key {
                return Err(oops("Renaming yourself would take away your admin access."));
            }
            let name = moderation::rename(&app.db.write(), &old, body["to"].as_str().unwrap_or(""))?;
            app.moderation.reload(&app.db.read())?;
            // Their room and solo pages reconnect under the new name.
            app.hub.kick(&old);
            app.solos.end(&old);
            app.scores.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            app.presence.pulse.bump();
            Ok(json!({"name": name}))
        }
        // Mark feedback read (or not), or delete it.
        "adminFeedback" => {
            admin(app, body)?;
            let id = body["id"].as_i64().unwrap_or(-1);
            let w = app.db.write();
            let found = if body["delete"].as_bool() == Some(true) { feedback::delete(&w, id)? } else { feedback::set_done(&w, id, body["done"].as_bool().unwrap_or(true))? };
            if !found {
                return Err(oops("That note is already gone."));
            }
            Ok(json!({}))
        }
        "adminBanNet" => {
            admin(app, body)?;
            let net = body["net"].as_str().unwrap_or("");
            if net.len() != 8 || !net.bytes().all(|b| b.is_ascii_hexdigit()) {
                return Err(oops("That's not a network tag."));
            }
            if net == app.moderation.net(ip) {
                return Err(oops("That's your own connection!"));
            }
            let level = body["ban"].as_i64().unwrap_or(0);
            app.moderation.ban_net(&app.db.write(), net, level, body["note"].as_str().unwrap_or(""))?;
            if level != moderation::NONE {
                app.hub.kick(net);
            }
            app.presence.pulse.bump();
            Ok(json!({}))
        }
        _ => Err(oops(format!("No such method: {method}"))),
    }
}

fn db_now() -> i64 {
    crate::db::now_ms()
}
