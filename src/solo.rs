//! Solo runs that friends can watch. A signed-in player's page reports its
//! run over the live socket (the seed, then each hop); the server keeps the
//! latest state and relays it to anyone watching, shaped like a party room
//! with one hopper so the page can show it the same way.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use serde_json::{json, Value};
use tokio::sync::broadcast;

use crate::db::now_ms;
use crate::rooms::{Event, SKINS};
use crate::scores::MAX_SCORE;

struct Run {
    name: String,
    skin: String,
    seed: i64,
    /// Server time the run's clock started, for watchers' traffic.
    start_at: i64,
    round: u32,
    x: f64,
    y: i64,
    best: i64,
    dead: Option<String>,
    zones: Vec<u8>,
    /// A built level's code, when that's what they're playing.
    level: Option<String>,
}

#[derive(Clone)]
pub struct Solos {
    runs: Arc<Mutex<HashMap<String, Run>>>,
    /// How many friends are watching each player.
    watchers: Arc<Mutex<HashMap<String, usize>>>,
    /// Who is watching whom right now (watcher's name, player's key), by
    /// socket, for the admin page.
    pairs: Arc<Mutex<HashMap<u64, (String, String)>>>,
    next_pair: Arc<std::sync::atomic::AtomicU64>,
    /// (whose run, what happened)
    pub tx: broadcast::Sender<(String, Event)>,
    /// Cheers for a player from their watchers: (whose run, message).
    pub cheers: broadcast::Sender<(String, String)>,
    /// Levels being built right now, for friends to watch: key -> (code, name).
    builds: Arc<Mutex<HashMap<String, (String, String)>>>,
    /// Whose pages say they're in the video call around a player's runs, by
    /// socket (`socket_id`).
    callers: Arc<Mutex<HashMap<u64, Caller>>>,
}

#[derive(Clone, PartialEq)]
pub struct Caller {
    /// The player whose runs the call is around.
    pub them: String,
    pub key: String,
    pub name: String,
}

impl Default for Solos {
    fn default() -> Solos {
        Solos { runs: Arc::default(), watchers: Arc::default(), pairs: Arc::default(), next_pair: Arc::default(), tx: broadcast::channel(512).0, cheers: broadcast::channel(128).0, builds: Arc::default(), callers: Arc::default() }
    }
}

/// A hop in someone's solo run, as their page reports it.
pub struct Hop<'a> {
    pub seed: i64,
    /// Seconds since the run started, on the player's clock.
    pub t: f64,
    pub x: f64,
    pub y: i64,
    pub best: i64,
    pub skin: &'a str,
    /// The zones their world goes through.
    pub zones: Vec<u8>,
    /// A built level's code (cleaned), when that's what they're playing.
    pub level: Option<String>,
}

impl Solos {
    /// A hop. Returns true when it starts a new run (a new seed, or after a
    /// death), so friends' lists can show the Watch button.
    pub fn hop(&self, key: &str, name: &str, h: Hop) -> bool {
        let x = if h.x.is_finite() { h.x.clamp(-1.0, 10.5) } else { 5.0 };
        let y = h.y.clamp(-10, MAX_SCORE);
        let best = h.best.clamp(0, MAX_SCORE);
        let mut runs = self.runs.lock().unwrap();
        let fresh = runs.get(key).is_none_or(|r| r.seed != h.seed || r.level != h.level || r.dead.is_some());
        if fresh {
            let round = runs.get(key).map_or(1, |r| r.round + 1);
            let t = if h.t.is_finite() { h.t.clamp(0.0, 86_400.0) } else { 0.0 };
            let skin = if SKINS.contains(&h.skin) { h.skin } else { "pip" };
            runs.insert(
                key.to_string(),
                Run { name: name.into(), skin: skin.into(), seed: h.seed, start_at: now_ms() - (t * 1000.0) as i64, round, x, y, best, dead: None, zones: h.zones, level: h.level },
            );
            drop(runs);
            let _ = self.tx.send((key.into(), Event::Changed));
            return true;
        }
        if let Some(r) = runs.get_mut(key) {
            r.x = x;
            r.y = y;
            r.best = r.best.max(best);
            let msg = json!({"type": "pos", "slot": 0, "x": (x * 100.0).round() / 100.0, "y": y, "best": r.best});
            let _ = self.tx.send((key.into(), Event::Pos(msg.to_string().into())));
        }
        false
    }

    /// The run ended (hit, splashed, fogged).
    pub fn out(&self, key: &str, how: &str, best: i64) {
        if let Some(r) = self.runs.lock().unwrap().get_mut(key) {
            r.dead = Some(how.chars().take(16).collect());
            r.best = r.best.max(best.clamp(0, MAX_SCORE));
        } else {
            return;
        }
        let _ = self.tx.send((key.into(), Event::Changed));
    }

    /// They left the solo page (or closed it). Returns whether they were on it.
    pub fn end(&self, key: &str) -> bool {
        let had = self.runs.lock().unwrap().remove(key).is_some();
        if had {
            let _ = self.tx.send((key.into(), Event::Changed));
        }
        had
    }

    /// A watcher cheers: the emoji floats over the hopper for every watcher,
    /// and across the player's own screen with the watcher's name.
    pub fn cheer(&self, key: &str, from: &str, e: u8) {
        if e >= crate::rooms::EMOTES {
            return;
        }
        let bubble = json!({"type": "emote", "slot": 0, "e": e});
        let _ = self.tx.send((key.into(), Event::Pos(bubble.to_string().into())));
        let cheer = json!({"type": "cheer", "e": e, "from": from});
        let _ = self.cheers.send((key.into(), cheer.to_string()));
    }

    /// A friend invites this player to their room (a note in the corner).
    pub fn invite(&self, key: &str, from: &str, room: &str) {
        let msg = json!({"type": "invite", "from": from, "room": room});
        let _ = self.cheers.send((key.into(), msg.to_string()));
    }

    /// A watcher's (already checked) message, for the player's screen.
    pub fn say(&self, key: &str, from: &str, text: &str) {
        let msg = json!({"type": "say", "from": from, "text": text});
        let _ = self.cheers.send((key.into(), msg.to_string()));
    }

    /// Someone started watching this player.
    pub fn watch(&self, key: &str) {
        *self.watchers.lock().unwrap().entry(key.into()).or_default() += 1;
    }

    /// An id for a socket, its own among players' and watchers'.
    pub fn socket_id(&self) -> u64 {
        self.next_pair.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }

    /// This socket's page is in a player's video call now, or in none.
    /// Returns whether that's news.
    pub fn call(&self, socket: u64, caller: Option<Caller>) -> bool {
        let mut callers = self.callers.lock().unwrap();
        let before = match &caller {
            Some(c) => callers.insert(socket, c.clone()),
            None => callers.remove(&socket),
        };
        drop(callers);
        if before == caller {
            return false;
        }
        for c in before.iter().chain(&caller) {
            let _ = self.tx.send((c.them.clone(), Event::Changed));
        }
        true
    }

    /// Who's in this player's video call as `me` sees it: the others' names,
    /// and whether `me` is in it.
    pub fn in_call(&self, them: &str, me: &str) -> (Vec<String>, bool) {
        let callers = self.callers.lock().unwrap();
        let (mine, others): (Vec<&Caller>, Vec<&Caller>) = callers.values().filter(|c| c.them == them).partition(|c| c.key == me);
        let mut names: Vec<String> = others.into_iter().map(|c| c.name.clone()).collect();
        names.sort_by_key(|n| n.to_lowercase());
        names.dedup();
        (names, !mine.is_empty())
    }

    /// Note that `who` is watching `key`; returns the note's id for `unnote`.
    pub fn note(&self, who: &str, key: &str) -> u64 {
        let id = self.socket_id();
        self.pairs.lock().unwrap().insert(id, (who.to_string(), key.to_string()));
        id
    }

    pub fn unnote(&self, id: u64) {
        self.pairs.lock().unwrap().remove(&id);
    }

    /// (watcher's name, player's key) for every open watch page.
    pub fn pairs(&self) -> Vec<(String, String)> {
        let mut v: Vec<_> = self.pairs.lock().unwrap().values().cloned().collect();
        v.sort();
        v
    }

    /// The names of the friends watching this player, each once.
    pub fn watcher_names(&self, key: &str) -> Vec<String> {
        let mut v: Vec<String> = self.pairs.lock().unwrap().values().filter(|(_, k)| k == key).map(|(who, _)| who.clone()).filter(|w| !w.is_empty()).collect();
        v.sort_by_key(|n| n.to_lowercase());
        v.dedup();
        v
    }

    /// Someone stopped watching.
    pub fn unwatch(&self, key: &str) {
        let mut w = self.watchers.lock().unwrap();
        if let Some(n) = w.get_mut(key) {
            *n = n.saturating_sub(1);
            if *n == 0 {
                w.remove(key);
            }
        }
    }

    /// How many are watching this player.
    pub fn watching(&self, key: &str) -> usize {
        self.watchers.lock().unwrap().get(key).copied().unwrap_or(0)
    }

    /// They're in the builder with this level (code already cleaned, name
    /// already checked). Returns whether anything changed.
    pub fn build(&self, key: &str, code: String, name: String) -> bool {
        let mut b = self.builds.lock().unwrap();
        let now = (code, name);
        if b.get(key) == Some(&now) {
            return false;
        }
        b.insert(key.into(), now);
        true
    }

    /// They left the builder. Returns whether they were in it.
    pub fn end_build(&self, key: &str) -> bool {
        self.builds.lock().unwrap().remove(key).is_some()
    }

    /// The level they're building right now: (code, name).
    pub fn building(&self, key: &str) -> Option<(String, String)> {
        self.builds.lock().unwrap().get(key).cloned()
    }

    /// The built level they're playing now (its code) and when, by the
    /// server's clock, that run started.
    pub fn level_run(&self, key: &str) -> Option<(String, i64)> {
        self.runs.lock().unwrap().get(key).and_then(|r| r.level.clone().map(|l| (l, r.start_at)))
    }

    /// Whether their latest run (still on screen) is a built level. Those
    /// never count, so a score sent from one is dropped.
    pub fn on_level(&self, key: &str) -> bool {
        self.runs.lock().unwrap().get(key).is_some_and(|r| r.level.is_some())
    }

    /// Whether they're on the solo page right now.
    pub fn playing(&self, key: &str) -> bool {
        self.runs.lock().unwrap().contains_key(key)
    }

    /// A watcher's view: a one-hopper "room".
    pub fn view(&self, key: &str, id: &str) -> Value {
        let runs = self.runs.lock().unwrap();
        let Some(r) = runs.get(key) else {
            return json!({"type": "room", "id": id, "phase": "lobby", "round": 0, "seed": 0, "startAt": 0, "now": now_ms(),
                "you": null, "full": false, "mode": "normal", "goal": crate::rooms::RACE_GOAL, "seats": []});
        };
        json!({
            "type": "room",
            "id": id,
            "phase": if r.dead.is_some() { "over" } else { "playing" },
            "round": r.round,
            "seed": r.seed,
            "startAt": r.start_at,
            "now": now_ms(),
            "you": null,
            "full": false,
            "mode": "normal",
            "zones": r.zones,
            "level": r.level,
            "goal": r.level.as_deref().and_then(crate::levels::rows).map_or(crate::rooms::RACE_GOAL, |n| n as i64 + 1),
            "seats": [{
                "slot": 0, "name": r.name, "online": true, "playing": true, "alive": r.dead.is_none(),
                "best": r.best, "how": r.dead, "skin": r.skin, "wins": 0,
                "x": r.x, "y": r.y,
            }],
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runs_start_move_and_end() {
        let s = Solos::default();
        let mut rx = s.tx.subscribe();
        let hop = |y| Hop { seed: 42, t: 3.0, x: 5.0, y, best: y, skin: "frog", zones: vec![0, 10], level: None };
        assert!(s.hop("dan", "Dan", hop(1)));
        assert!(!s.hop("dan", "Dan", hop(2)));
        assert!(s.playing("dan"));
        let v = s.view("dan", "watch/dan");
        assert_eq!(v["phase"], "playing");
        assert_eq!(v["seats"][0]["best"], 2);
        assert_eq!(v["seats"][0]["skin"], "frog");
        s.out("dan", "splash", 2);
        assert_eq!(s.view("dan", "x")["phase"], "over");
        assert!(s.hop("dan", "Dan", hop(1)), "a hop after dying is a new run");
        assert_eq!(s.view("dan", "x")["round"], 2);
        s.watch("dan");
        s.watch("dan");
        s.unwatch("dan");
        assert_eq!(s.watching("dan"), 1);
        s.unwatch("dan");
        assert_eq!(s.watching("dan"), 0);
        assert!(s.end("dan"));
        assert_eq!(s.view("dan", "x")["phase"], "lobby");
        assert!(matches!(rx.try_recv().unwrap(), (k, Event::Changed) if k == "dan"));
    }

    #[test]
    fn calls_around_a_run() {
        let s = Solos::default();
        let caller = |key: &str, name: &str| Some(Caller { them: "dan".into(), key: key.into(), name: name.into() });
        let (ann, dan) = (s.socket_id(), s.socket_id());
        assert!(s.call(ann, caller("ann", "Ann")));
        assert!(!s.call(ann, caller("ann", "Ann")), "no news");
        assert_eq!(s.in_call("dan", "dan"), (vec!["Ann".to_string()], false));
        assert_eq!(s.in_call("dan", "ann"), (vec![], true));
        assert_eq!(s.in_call("bo", "ann"), (vec![], false));
        assert!(s.call(dan, caller("dan", "Dan")));
        assert!(s.call(ann, None));
        assert!(!s.call(ann, None));
        assert_eq!(s.in_call("dan", "ann"), (vec!["Dan".to_string()], false));
    }
}
