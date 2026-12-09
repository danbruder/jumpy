//! Party rooms: up to four hoppers share one seeded world in real time.
//!
//! The server never simulates the world. Every page builds the same lanes
//! from the round's `seed` and moves the traffic by the shared clock
//! (`startAt`, in server milliseconds; each page learns its offset from the
//! `now` in every snapshot). Each page plays its own hopper and reports
//! where it is (`pos`) and when it's out (`out`); the room relays positions
//! to everyone and keeps the seats, the rounds and the results.
//!
//! Rooms live in memory. A link to a room that isn't open (say, after a
//! deploy) simply opens a fresh, empty room with that id.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use serde::Deserialize;
use serde_json::{json, Value};
use tokio::sync::broadcast;

use crate::db::{now_ms, Db};
use crate::scores;
use crate::util::{clean_name, oops, random_u32};

pub const MAX_PLAYERS: usize = 4;
/// Time between pressing Start and the first hop: the countdown.
pub const COUNTDOWN_MS: i64 = 3000;
/// The world is this many columns wide (0..=10); keep in step with World.elm.
const MAX_X: f64 = 10.5;
/// In a race, the first hopper to this row wins.
pub const RACE_GOAL: i64 = 100;
/// An empty room is dropped after this long.
const IDLE_MS: i64 = 10 * 60 * 1000;

#[derive(Clone, Debug)]
pub enum Event {
    /// Seats or phase changed: every socket sends its viewer a snapshot.
    Changed,
    /// One hopper moved, or sent an emoji: relayed as is.
    Pos(Arc<str>),
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Phase {
    Lobby,
    Playing,
    Over,
}

impl Phase {
    fn name(self) -> &'static str {
        match self {
            Phase::Lobby => "lobby",
            Phase::Playing => "playing",
            Phase::Over => "over",
        }
    }
}

#[derive(Debug)]
struct Seat {
    pid: String,
    /// 0..4: the hopper's colour, and its place on the start line.
    slot: u8,
    name: String,
    conns: u32,
    /// In this round (people who join mid-round wait for the next).
    playing: bool,
    alive: bool,
    best: i64,
    how: Option<String>,
    /// Which hopper they play as (see `SKINS`).
    skin: String,
    /// Rounds won in this room.
    wins: u32,
    last_emote: i64,
    /// The claimed name's key, when they're signed in.
    account: Option<String>,
}

/// Someone asking to be let into the room (a friend pressed Join).
#[derive(Debug)]
struct Knock {
    key: String,
    name: String,
    at: i64,
    /// The host's answer, once there is one.
    answer: Option<bool>,
}

/// How long a knock waits for an answer.
const KNOCK_MS: i64 = 90_000;

/// Hoppers a page may play as; anything else shows as the default.
pub const SKINS: &[&str] = &["pip", "frog", "duck", "robot", "cat", "bunny", "pig", "panda", "penguin", "fox", "giraffe", "dragon", "lion", "dog", "parrot", "ninja", "unicorn"];
/// How many emoji there are to send (the page has the pictures).
const EMOTES: u8 = 4;

fn skin_or_default(skin: Option<String>) -> String {
    skin.filter(|s| SKINS.contains(&s.as_str())).unwrap_or_else(|| "pip".into())
}

#[derive(Debug)]
pub struct State {
    seats: Vec<Seat>,
    phase: Phase,
    round: u32,
    seed: u32,
    start_at: i64,
    /// Last time someone left and nobody was connected.
    empty_since: Option<i64>,
    knocks: Vec<Knock>,
    /// Race mode: first to `RACE_GOAL` wins, and hoppers respawn instead of
    /// going out. Otherwise the round runs until everyone is out.
    race: bool,
}

impl State {
    /// The seat that answers knocks: the first one that's here.
    fn host(&self) -> Option<&Seat> {
        self.seats.iter().filter(|x| x.conns > 0).min_by_key(|x| x.slot)
    }
}

pub struct Room {
    pub id: String,
    state: Mutex<State>,
    pub tx: broadcast::Sender<Event>,
}

/// What a page sends over the room socket.
#[derive(Deserialize, Debug)]
#[serde(tag = "type", rename_all = "camelCase")]
pub enum Action {
    Join { pid: String, name: String, skin: Option<String>, #[serde(default)] token: Option<String> },
    Start,
    Pos { x: f64, y: i64, best: i64 },
    Out { best: i64, how: String },
    Emote { e: u8 },
    /// The host picks the mode for the next round.
    Mode { race: bool },
    /// The host lets someone in, or doesn't.
    Admit { name: String, ok: bool },
}

pub fn valid_id(id: &str) -> bool {
    (4..=12).contains(&id.len()) && id.bytes().all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
}

#[derive(Clone)]
pub struct Hub {
    rooms: Arc<Mutex<HashMap<String, Arc<Room>>>>,
    db: Db,
}

impl Hub {
    pub fn new(db: Db) -> Hub {
        Hub { rooms: Arc::default(), db }
    }

    /// The open room with this id, opening an empty one if there isn't.
    pub fn room(&self, id: &str) -> Option<Arc<Room>> {
        if !valid_id(id) {
            return None;
        }
        let mut rooms = self.rooms.lock().unwrap();
        let room = rooms.entry(id.to_string()).or_insert_with(|| {
            Arc::new(Room {
                id: id.to_string(),
                state: Mutex::new(State { seats: vec![], phase: Phase::Lobby, round: 0, seed: 0, start_at: 0, empty_since: Some(now_ms()), knocks: vec![], race: false }),
                tx: broadcast::channel(256).0,
            })
        });
        Some(room.clone())
    }

    /// Open a new room under a fresh six-digit join code, one that no open
    /// room is using.
    pub fn open_new(&self) -> String {
        loop {
            let code = (100_000 + crate::util::random_u32() % 900_000).to_string();
            if !self.rooms.lock().unwrap().contains_key(&code) {
                self.room(&code);
                return code;
            }
        }
    }

    /// The id of the open room a typed join code names, if there is one.
    /// Spaces and dashes are fine ("482 913"), and so is a pasted link.
    pub fn find(&self, typed: &str) -> Option<String> {
        let tail = typed.trim().trim_end_matches('/').rsplit('/').next().unwrap_or("");
        let id: String = tail.chars().filter(|c| !matches!(c, ' ' | '-')).collect::<String>().to_lowercase();
        (valid_id(&id) && self.rooms.lock().unwrap().contains_key(&id)).then_some(id)
    }

    /// How many rooms have someone in them right now.
    pub fn live(&self) -> usize {
        let rooms: Vec<Arc<Room>> = self.rooms.lock().unwrap().values().cloned().collect();
        rooms.iter().filter(|r| r.state.lock().unwrap().seats.iter().any(|s| s.conns > 0)).count()
    }

    /// The room a signed-in player is in right now, if any.
    pub fn where_is(&self, key: &str) -> Option<String> {
        let rooms: Vec<Arc<Room>> = self.rooms.lock().unwrap().values().cloned().collect();
        rooms.into_iter().find(|r| r.state.lock().unwrap().seats.iter().any(|s| s.conns > 0 && s.account.as_deref() == Some(key))).map(|r| r.id.clone())
    }

    /// A friend asks to be let in. The host sees it with the room snapshot.
    pub fn knock(&self, id: &str, key: &str, name: &str) -> anyhow::Result<()> {
        let room = self.rooms.lock().unwrap().get(id).cloned().ok_or_else(|| oops("That room has closed."))?;
        let mut s = room.state.lock().unwrap();
        if s.host().is_none() {
            return Err(oops("Nobody's in that room any more."));
        }
        let now = now_ms();
        s.knocks.retain(|k| now - k.at < KNOCK_MS && k.key != key);
        s.knocks.push(Knock { key: key.into(), name: name.into(), at: now, answer: None });
        drop(s);
        let _ = room.tx.send(Event::Changed);
        Ok(())
    }

    /// The host's answer to a knock: "waiting", "yes" or "no".
    pub fn knock_status(&self, id: &str, key: &str) -> &'static str {
        let Some(room) = self.rooms.lock().unwrap().get(id).cloned() else { return "no" };
        let s = room.state.lock().unwrap();
        match s.knocks.iter().find(|k| k.key == key) {
            Some(k) if now_ms() - k.at < KNOCK_MS => match k.answer {
                Some(true) => "yes",
                Some(false) => "no",
                None if s.host().is_some() => "waiting",
                None => "no",
            },
            _ => "no",
        }
    }

    /// Drop rooms nobody has been in for a while.
    pub fn sweep(&self) {
        let cutoff = now_ms() - IDLE_MS;
        self.rooms.lock().unwrap().retain(|_, r| r.state.lock().unwrap().empty_since.is_none_or(|t| t > cutoff));
    }

    /// This viewer's snapshot of the room.
    pub fn view(&self, room: &Room, pid: Option<&str>) -> Value {
        let s = room.state.lock().unwrap();
        let you = pid.and_then(|p| s.seats.iter().find(|x| x.pid == p)).map(|x| x.slot);
        let hosting = you.is_some() && s.host().map(|h| h.slot) == you;
        let now = now_ms();
        let knocks: Vec<&str> =
            if hosting { s.knocks.iter().filter(|k| k.answer.is_none() && now - k.at < KNOCK_MS).map(|k| k.name.as_str()).collect() } else { vec![] };
        let mut seats: Vec<&Seat> = s.seats.iter().collect();
        seats.sort_by_key(|x| x.slot);
        json!({
            "type": "room",
            "id": room.id,
            "phase": s.phase.name(),
            "round": s.round,
            "seed": s.seed,
            "startAt": s.start_at,
            "now": now_ms(),
            "you": you,
            "full": you.is_none() && s.seats.len() >= MAX_PLAYERS,
            "knocks": knocks,
            "mode": if s.race { "race" } else { "normal" },
            "goal": RACE_GOAL,
            "seats": seats.iter().map(|x| json!({
                "slot": x.slot, "name": x.name, "online": x.conns > 0,
                "playing": x.playing, "alive": x.alive, "best": x.best, "how": x.how,
                "skin": x.skin, "wins": x.wins,
            })).collect::<Vec<_>>(),
        })
    }

    pub fn act(&self, room: &Room, pid: &str, action: Action) -> anyhow::Result<()> {
        let mut s = room.state.lock().unwrap();
        match action {
            Action::Join { name, skin, token, .. } => {
                // Signed in: you're your claimed name. A guest can't wear
                // someone else's.
                drop(s);
                let account = crate::accounts::by_token(&self.db.read(), token.as_deref().unwrap_or(""))?;
                let name = match &account {
                    Some(a) => a.name.clone(),
                    None => {
                        let n = clean_name(&name);
                        if crate::accounts::claimed(&self.db.read(), &n)? {
                            return Err(oops(claimed_msg(&n)));
                        }
                        n
                    }
                };
                let account = account.map(|a| a.key);
                let mut s = room.state.lock().unwrap();
                let skin = skin_or_default(skin);
                if let Some(seat) = s.seats.iter_mut().find(|x| x.pid == pid) {
                    seat.conns += 1;
                    seat.name = name;
                    seat.skin = skin;
                    seat.account = account;
                } else if s.seats.len() >= MAX_PLAYERS {
                    s.empty_since = None;
                    drop(s);
                    let _ = room.tx.send(Event::Changed);
                    return Err(oops("This room is full (four hoppers). You can watch."));
                } else {
                    let slot = (0..MAX_PLAYERS as u8).find(|i| s.seats.iter().all(|x| x.slot != *i)).unwrap_or(0);
                    s.seats.push(Seat { pid: pid.to_string(), slot, name, conns: 1, playing: false, alive: false, best: 0, how: None, skin, wins: 0, last_emote: 0, account });
                }
                s.empty_since = None;
                drop(s);
                let _ = room.tx.send(Event::Changed);
                return Ok(());
            }
            Action::Mode { race } => {
                let me = s.seats.iter().find(|x| x.pid == pid).map(|x| x.slot);
                if me.is_none() || s.host().map(|h| h.slot) != me || s.phase == Phase::Playing {
                    return Ok(());
                }
                s.race = race;
            }
            Action::Admit { name, ok } => {
                let me = s.seats.iter().find(|x| x.pid == pid).map(|x| x.slot);
                if me.is_none() || s.host().map(|h| h.slot) != me {
                    return Ok(());
                }
                for k in s.knocks.iter_mut().filter(|k| k.name == name && k.answer.is_none()) {
                    k.answer = Some(ok);
                }
            }
            Action::Start => {
                if !s.seats.iter().any(|x| x.pid == pid) {
                    return Err(oops("Join the room to start a round."));
                }
                if s.phase == Phase::Playing {
                    return Ok(());
                }
                s.phase = Phase::Playing;
                s.round += 1;
                s.seed = random_u32();
                s.start_at = now_ms() + COUNTDOWN_MS;
                for seat in s.seats.iter_mut() {
                    let here = seat.conns > 0;
                    seat.playing = here;
                    seat.alive = here;
                    seat.best = 0;
                    seat.how = None;
                }
            }
            Action::Pos { x, y, best } => {
                let playing = s.phase == Phase::Playing;
                let race = s.race;
                let (slot, won) = match s.seats.iter_mut().find(|x| x.pid == pid) {
                    Some(seat) if playing && seat.alive => {
                        seat.best = seat.best.max(best.clamp(0, scores::MAX_SCORE));
                        // First to the goal takes the race.
                        let won = race && seat.best >= RACE_GOAL;
                        if won {
                            seat.wins += 1;
                        }
                        (seat.slot, won)
                    }
                    _ => return Ok(()),
                };
                if won {
                    s.phase = Phase::Over;
                    s.seats.retain(|x| x.conns > 0);
                    drop(s);
                    let _ = room.tx.send(Event::Changed);
                    return Ok(());
                }
                let x = if x.is_finite() { x.clamp(-1.0, MAX_X) } else { 5.0 };
                let msg = json!({"type": "pos", "slot": slot, "x": (x * 100.0).round() / 100.0, "y": y.clamp(-10, scores::MAX_SCORE), "best": best});
                drop(s);
                let _ = room.tx.send(Event::Pos(msg.to_string().into()));
                return Ok(());
            }
            Action::Emote { e } => {
                let now = now_ms();
                let Some(seat) = s.seats.iter_mut().find(|x| x.pid == pid) else { return Ok(()) };
                // One every half second is plenty.
                if e >= EMOTES || now - seat.last_emote < 500 {
                    return Ok(());
                }
                seat.last_emote = now;
                let msg = json!({"type": "emote", "slot": seat.slot, "e": e});
                drop(s);
                let _ = room.tx.send(Event::Pos(msg.to_string().into()));
                return Ok(());
            }
            Action::Out { best, how } => {
                // Racers respawn on their own page; nobody goes out.
                if s.race {
                    return Ok(());
                }
                let Some(seat) = s.seats.iter_mut().find(|x| x.pid == pid) else { return Ok(()) };
                if !seat.alive {
                    return Ok(());
                }
                seat.alive = false;
                seat.best = seat.best.max(best.clamp(0, scores::MAX_SCORE));
                seat.how = Some(how.chars().take(24).collect());
                let (name, score, account) = (seat.name.clone(), seat.best, seat.account.clone());
                scores::record(&self.db.write(), &name, score, "party", Some(&room.id), account.as_deref())?;
                end_if_done(&mut s);
            }
        }
        drop(s);
        let _ = room.tx.send(Event::Changed);
        Ok(())
    }

    /// A socket closed. In the lobby the seat goes; mid-round its hopper is out.
    pub fn leave(&self, room: &Room, pid: &str) {
        let mut s = room.state.lock().unwrap();
        let phase = s.phase;
        let Some(i) = s.seats.iter().position(|x| x.pid == pid) else { return };
        let seat = &mut s.seats[i];
        seat.conns = seat.conns.saturating_sub(1);
        if seat.conns == 0 {
            let race = s.race;
            let seat = &mut s.seats[i];
            if phase == Phase::Playing && seat.playing {
                if seat.alive {
                    seat.alive = false;
                    seat.how = Some("left".into());
                    if !race {
                        let _ = scores::record(&self.db.write(), &seat.name, seat.best, "party", Some(&room.id), seat.account.as_deref());
                    }
                }
            } else {
                s.seats.remove(i);
            }
            end_if_done(&mut s);
            if s.seats.iter().all(|x| x.conns == 0) {
                s.empty_since = Some(now_ms());
                if s.phase != Phase::Playing {
                    s.seats.clear();
                }
            }
        }
        drop(s);
        let _ = room.tx.send(Event::Changed);
    }
}

/// What a guest hears when their name belongs to someone. The page looks
/// for "is claimed" to ask for another name.
pub fn claimed_msg(name: &str) -> String {
    format!("“{name}” is claimed. Pick another name, or log in if it's yours.")
}

fn end_if_done(s: &mut State) {
    if s.phase == Phase::Playing && !s.seats.iter().any(|x| x.playing && x.alive) {
        s.phase = Phase::Over;
        if s.race {
            // A race nobody finished (everyone left): no winner.
            s.seats.retain(|x| x.conns > 0);
            return;
        }
        // The round goes to whoever got farthest (nobody, on a tie at the top).
        let top = s.seats.iter().filter(|x| x.playing).map(|x| x.best).max().unwrap_or(0);
        let leaders = s.seats.iter().filter(|x| x.playing && x.best == top).count();
        if top > 0 && leaders == 1 {
            if let Some(w) = s.seats.iter_mut().find(|x| x.playing && x.best == top) {
                w.wins += 1;
            }
        }
        // Seats left mid-round go now that the results are in.
        s.seats.retain(|x| x.conns > 0);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn join(hub: &Hub, room: &Room, pid: &str) -> anyhow::Result<()> {
        hub.act(room, pid, Action::Join { pid: pid.into(), name: format!("  {pid}  "), skin: Some("frog".into()), token: None })
    }

    #[test]
    fn four_seats_then_watchers() {
        let hub = Hub::new(Db::temp());
        let room = hub.room("abcd").unwrap();
        for p in ["a", "b", "c", "d"] {
            join(&hub, &room, p).unwrap();
        }
        assert!(join(&hub, &room, "e").is_err());
        let v = hub.view(&room, Some("e"));
        assert_eq!(v["full"], true);
        assert_eq!(v["you"], Value::Null);
        let v = hub.view(&room, Some("c"));
        assert_eq!(v["you"], 2);
        assert_eq!(v["seats"][0]["name"], "a");
        // A seat frees up when someone leaves the lobby, and is reused.
        hub.leave(&room, "b");
        join(&hub, &room, "e").unwrap();
        assert_eq!(hub.view(&room, Some("e"))["you"], 1);
        assert!(hub.room("NOPE!").is_none());
    }

    #[test]
    fn a_round_ends_when_everyone_is_out() {
        let hub = Hub::new(Db::temp());
        let room = hub.room("round1").unwrap();
        join(&hub, &room, "a").unwrap();
        join(&hub, &room, "b").unwrap();
        hub.act(&room, "a", Action::Start).unwrap();
        let v = hub.view(&room, Some("a"));
        assert_eq!(v["phase"], "playing");
        assert!(v["startAt"].as_i64().unwrap() > v["now"].as_i64().unwrap());
        // Someone arriving mid-round waits.
        join(&hub, &room, "c").unwrap();
        assert_eq!(hub.view(&room, None)["seats"][2]["playing"], false);

        let mut rx = room.tx.subscribe();
        hub.act(&room, "a", Action::Pos { x: 4.0, y: 3, best: 3 }).unwrap();
        match rx.try_recv().unwrap() {
            Event::Pos(m) => assert!(m.contains("\"slot\":0")),
            e => panic!("{e:?}"),
        }
        hub.act(&room, "a", Action::Emote { e: 2 }).unwrap();
        match rx.try_recv().unwrap() {
            Event::Pos(m) => assert!(m.contains("\"emote\"")),
            e => panic!("{e:?}"),
        }
        hub.act(&room, "a", Action::Emote { e: 1 }).unwrap();
        assert!(rx.try_recv().is_err(), "too soon for another");
        hub.act(&room, "a", Action::Out { best: 7, how: "splash".into() }).unwrap();
        assert_eq!(hub.view(&room, None)["phase"], "playing");
        // Leaving mid-round counts as out, and ends the round.
        hub.leave(&room, "b");
        let v = hub.view(&room, None);
        assert_eq!(v["phase"], "over");
        assert_eq!(v["seats"].as_array().unwrap().len(), 2, "b's seat goes once the round is over");
        assert_eq!(v["seats"][0]["best"], 7);
        assert_eq!(v["seats"][0]["wins"], 1, "a wins the round");
        assert_eq!(v["seats"][0]["skin"], "frog");
        assert!(scores::top(&hub.db.read(), 5, None).unwrap().is_empty(), "guests aren't on the board");
    }

    #[test]
    fn race_to_the_goal() {
        let hub = Hub::new(Db::temp());
        let room = hub.room("race1").unwrap();
        join(&hub, &room, "a").unwrap();
        join(&hub, &room, "b").unwrap();
        hub.act(&room, "b", Action::Mode { race: true }).unwrap();
        assert_eq!(hub.view(&room, None)["mode"], "normal", "only the host picks");
        hub.act(&room, "a", Action::Mode { race: true }).unwrap();
        assert_eq!(hub.view(&room, None)["mode"], "race");
        hub.act(&room, "a", Action::Start).unwrap();
        hub.act(&room, "a", Action::Mode { race: false }).unwrap();
        assert_eq!(hub.view(&room, None)["mode"], "race", "not mid-round");
        hub.act(&room, "b", Action::Out { best: 30, how: "splash".into() }).unwrap();
        assert_eq!(hub.view(&room, None)["seats"][1]["alive"], true, "racers respawn");
        hub.act(&room, "b", Action::Pos { x: 4.0, y: 60, best: 60 }).unwrap();
        hub.act(&room, "a", Action::Pos { x: 4.0, y: 100, best: 100 }).unwrap();
        let v = hub.view(&room, None);
        assert_eq!(v["phase"], "over");
        assert_eq!(v["seats"][0]["wins"], 1);
        assert_eq!(v["seats"][1]["wins"], 0);
    }

    #[test]
    fn signed_in_names_knocks_and_guests() {
        let hub = Hub::new(Db::temp());
        let w = crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" };
        let (_, token) = crate::accounts::claim(&hub.db.write(), "Ann", "hopper123", w).unwrap();
        let room = hub.room("knock1").unwrap();
        hub.act(&room, "a", Action::Join { pid: "a".into(), name: "whatever".into(), skin: None, token: Some(token) }).unwrap();
        let e = hub.act(&room, "g", Action::Join { pid: "g".into(), name: "ann".into(), skin: None, token: None }).unwrap_err();
        assert!(e.to_string().contains("is claimed"), "guests can't play as a claimed name");
        hub.act(&room, "g", Action::Join { pid: "g".into(), name: "Gus".into(), skin: None, token: None }).unwrap();
        let v = hub.view(&room, Some("a"));
        assert_eq!(v["seats"][0]["name"], "Ann");
        assert_eq!(v["seats"][1]["name"], "Gus");
        assert_eq!(hub.where_is("ann").as_deref(), Some("knock1"));
        hub.knock("knock1", "bo", "Bo").unwrap();
        assert_eq!(hub.knock_status("knock1", "bo"), "waiting");
        assert_eq!(hub.view(&room, Some("a"))["knocks"][0], "Bo");
        assert_eq!(hub.view(&room, Some("g"))["knocks"].as_array().unwrap().len(), 0, "only the host is asked");
        hub.act(&room, "g", Action::Admit { name: "Bo".into(), ok: true }).unwrap();
        assert_eq!(hub.knock_status("knock1", "bo"), "waiting", "only the host can answer");
        hub.act(&room, "a", Action::Admit { name: "Bo".into(), ok: true }).unwrap();
        assert_eq!(hub.knock_status("knock1", "bo"), "yes");
        hub.act(&room, "a", Action::Start).unwrap();
        hub.act(&room, "a", Action::Out { best: 9, how: "splash".into() }).unwrap();
        assert_eq!(scores::top(&hub.db.read(), 5, None).unwrap()[0]["name"], "Ann");
    }
}
