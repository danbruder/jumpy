//! Keeping an eye out: where new players come from (coarsely), and bans.
//!
//! Kids play this, so we keep as little as we can: never an IP address,
//! only a salted hash of it (`net`, to spot several names on one
//! connection) and a two-letter country from an offline database
//! (DB-IP's free country file, baked into the image).
//!
//! Bans come in two strengths. A shadow ban leaves solo play alone but
//! hides the player from everyone else: their friend requests never show
//! up, rooms are always "full" for them, they can't watch or be watched,
//! and they're off the leaderboards and online lists. A hard ban turns the
//! name off (no sign-in) or, for a network, every online feature.

use std::collections::HashMap;
use std::net::IpAddr;
use std::sync::{Arc, OnceLock, RwLock};

use anyhow::Result;
use rusqlite::{params, Connection, OptionalExtension};
use serde_json::{json, Value};
use sha2::{Digest, Sha256};

use crate::db::now;
use crate::util::oops;

pub const NONE: i64 = 0;
#[allow(dead_code)] // The admin page sends it as a number.
pub const SHADOW: i64 = 1;
pub const HARD: i64 = 2;

/// Names that may open the admin page (claimed names, any case). Set
/// `ADMIN_NAMES` (comma separated) to change it.
fn admins() -> &'static Vec<String> {
    static ADMINS: OnceLock<Vec<String>> = OnceLock::new();
    ADMINS.get_or_init(|| {
        let raw = std::env::var("ADMIN_NAMES").unwrap_or_else(|_| "cargo shorts".into());
        raw.split(',').map(crate::accounts::key_of).filter(|k| !k.is_empty()).collect()
    })
}

pub fn is_admin(key: &str) -> bool {
    admins().iter().any(|a| a == key)
}

/// The two-letter country of an address, or "" when we can't tell.
pub fn country(ip: &str) -> String {
    static GEO: OnceLock<Option<maxminddb::Reader<Vec<u8>>>> = OnceLock::new();
    let geo = GEO.get_or_init(|| {
        let path = std::env::var("GEO_DB").unwrap_or_else(|_| "/usr/share/jumpy/geo.mmdb".into());
        match maxminddb::Reader::open_readfile(&path) {
            Ok(r) => Some(r),
            Err(e) => {
                tracing::warn!(%path, error = %e, "no country lookups");
                None
            }
        }
    });
    let (Some(geo), Ok(addr)) = (geo, ip.parse::<IpAddr>()) else { return String::new() };
    geo.lookup(addr)
        .ok()
        .and_then(|r| r.decode::<maxminddb::geoip2::Country>().ok().flatten())
        .and_then(|c| c.country.iso_code.map(|s| s.to_string()))
        .unwrap_or_default()
}

/// Where a request comes from: a tag for its connection, and its country.
#[derive(Clone, Debug, Default)]
pub struct Origin {
    pub net: String,
    pub country: String,
}

#[derive(Default)]
struct Bans {
    accounts: HashMap<String, i64>,
    nets: HashMap<String, i64>,
}

#[derive(Clone)]
pub struct Moderation {
    salt: Arc<String>,
    bans: Arc<RwLock<Bans>>,
}

impl Moderation {
    /// Load the salt (made once, kept in the database) and the bans.
    pub fn load(conn: &Connection) -> Result<Moderation> {
        let salt: Option<String> = conn.query_row("SELECT value FROM settings WHERE key = 'net_salt'", [], |r| r.get(0)).optional()?;
        let salt = match salt {
            Some(s) => s,
            None => {
                let s = crate::util::token(32);
                conn.execute("INSERT INTO settings (key, value) VALUES ('net_salt', ?1)", [&s])?;
                s
            }
        };
        let m = Moderation { salt: Arc::new(salt), bans: Arc::default() };
        m.reload(conn)?;
        Ok(m)
    }

    pub fn reload(&self, conn: &Connection) -> Result<()> {
        let mut b = Bans::default();
        let mut st = conn.prepare("SELECT key, ban FROM accounts WHERE ban != 0")?;
        for row in st.query_map([], |r| Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?)))? {
            let (k, v) = row?;
            b.accounts.insert(k, v);
        }
        let mut st = conn.prepare("SELECT net, ban FROM net_bans WHERE ban != 0")?;
        for row in st.query_map([], |r| Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?)))? {
            let (k, v) = row?;
            b.nets.insert(k, v);
        }
        *self.bans.write().unwrap() = b;
        Ok(())
    }

    /// A short tag for an IP: the same connection gets the same tag, and
    /// the IP can't be read back from it. IPv6 counts by its /64 (one home).
    pub fn net(&self, ip: &str) -> String {
        let base = match ip.parse::<IpAddr>() {
            Ok(IpAddr::V6(v6)) => {
                let s = v6.segments();
                format!("{:x}:{:x}:{:x}:{:x}::/64", s[0], s[1], s[2], s[3])
            }
            Ok(IpAddr::V4(v4)) => v4.to_string(),
            Err(_) => ip.to_string(),
        };
        let mut h = Sha256::new();
        h.update(self.salt.as_bytes());
        h.update(base.as_bytes());
        h.finalize().iter().take(4).map(|b| format!("{b:02x}")).collect()
    }

    pub fn origin(&self, ip: &str) -> Origin {
        Origin { net: self.net(ip), country: country(ip) }
    }

    pub fn account_ban(&self, key: &str) -> i64 {
        self.bans.read().unwrap().accounts.get(key).copied().unwrap_or(NONE)
    }

    pub fn net_ban(&self, net: &str) -> i64 {
        self.bans.read().unwrap().nets.get(net).copied().unwrap_or(NONE)
    }

    /// Whether this player (signed in or not) should be kept away from
    /// everyone else.
    pub fn hidden(&self, account: Option<&str>, net: &str) -> bool {
        account.is_some_and(|k| self.account_ban(k) != NONE) || self.net_ban(net) != NONE
    }

    /// Set a claimed name's ban. A hard ban signs them out everywhere.
    pub fn ban_account(&self, conn: &Connection, key: &str, level: i64) -> Result<bool> {
        let level = level.clamp(NONE, HARD);
        let n = conn.execute("UPDATE accounts SET ban = ?2 WHERE key = ?1", params![key, level])?;
        if level == HARD {
            conn.execute("DELETE FROM sessions WHERE key = ?1", [key])?;
        }
        self.reload(conn)?;
        Ok(n > 0)
    }

    /// Set a network's ban (by its tag).
    pub fn ban_net(&self, conn: &Connection, net: &str, level: i64, note: &str) -> Result<()> {
        let level = level.clamp(NONE, HARD);
        if level == NONE {
            conn.execute("DELETE FROM net_bans WHERE net = ?1", [net])?;
        } else {
            let note: String = note.chars().take(80).collect();
            conn.execute(
                "INSERT INTO net_bans (net, ban, note, created_at) VALUES (?1, ?2, ?3, ?4)
                 ON CONFLICT(net) DO UPDATE SET ban = excluded.ban, note = excluded.note",
                params![net, level, note, now()],
            )?;
        }
        self.reload(conn)
    }
}

/// Delete a claimed name for good: the account, its sign-ins, friends
/// and scores. The name can be claimed again afterwards. Returns whether
/// there was one.
pub fn delete_account(conn: &Connection, key: &str) -> Result<bool> {
    conn.execute("DELETE FROM scores WHERE account = ?1", [key])?;
    conn.execute("DELETE FROM sessions WHERE key = ?1", [key])?;
    conn.execute("DELETE FROM friends WHERE a = ?1 OR b = ?1", [key])?;
    Ok(conn.execute("DELETE FROM accounts WHERE key = ?1", [key])? > 0)
}

/// Rename a claimed name. Its sign-ins, friends, scores, bans and Jumpbux
/// all move to the new name. Returns the new name as it shows.
pub fn rename(conn: &Connection, old: &str, to: &str) -> Result<String> {
    use crate::accounts::key_of;
    crate::accounts::no_spaces(to)?;
    let shown = crate::util::clean_name(to);
    if shown.is_empty() || key_of(&shown) != key_of(to) {
        return Err(oops("That name isn't allowed. Try another."));
    }
    let new = key_of(&shown);
    if new != old && crate::accounts::claimed(conn, &shown)? {
        return Err(oops(format!("“{shown}” is already taken.")));
    }
    move_account(conn, old, &new, &shown)?;
    Ok(shown)
}

/// Move an account to a new key and name, with everything that points at
/// it. No checks: `rename` does those.
pub(crate) fn move_account(conn: &Connection, old: &str, new: &str, shown: &str) -> Result<()> {
    let tx = conn.unchecked_transaction()?;
    tx.execute_batch("PRAGMA defer_foreign_keys = ON")?;
    if tx.execute("UPDATE accounts SET key = ?2, name = ?3 WHERE key = ?1", params![old, new, shown])? == 0 {
        return Err(oops("Nobody has that name."));
    }
    if new != old {
        tx.execute("UPDATE sessions SET key = ?2 WHERE key = ?1", params![old, new])?;
        tx.execute("UPDATE friends SET a = ?2 WHERE a = ?1", params![old, new])?;
        tx.execute("UPDATE friends SET b = ?2 WHERE b = ?1", params![old, new])?;
    }
    tx.execute("UPDATE scores SET account = ?2, name = ?3 WHERE account = ?1", params![old, new, shown])?;
    tx.commit()?;
    Ok(())
}

/// How someone first came, as their page remembers it: a room link or
/// not, the site that sent them, the room and who was in it. Cleaned and
/// kept small.
pub fn clean_arrival(v: &Value) -> Option<String> {
    let kind = match v["kind"].as_str()? {
        "room" => "room",
        "watch" => "watch",
        // Played here before we started keeping track.
        "before" => "before",
        _ => "direct",
    };
    let text = |k: &str, n: usize| -> String {
        v[k].as_str().unwrap_or("").chars().filter(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | ' ' | '_')).take(n).collect()
    };
    let with: Vec<String> = v["with"]
        .as_array()
        .map(|a| a.iter().filter_map(|n| n.as_str()).map(crate::util::clean_name).filter(|n| !n.is_empty()).take(4).collect())
        .unwrap_or_default();
    Some(json!({"kind": kind, "from": text("from", 64), "room": text("room", 12), "with": with}).to_string())
}

/// Note what a signed-in page told us: when we saw them and from where,
/// and, the first time, how they arrived.
pub fn seen(conn: &Connection, key: &str, origin: &Origin, arrival: Option<&str>) -> Result<()> {
    conn.execute(
        "UPDATE accounts SET seen_at = ?2, seen_net = ?3, seen_country = ?4,
           net = CASE WHEN net = '' THEN ?3 ELSE net END,
           country = CASE WHEN country = '' THEN ?4 ELSE country END,
           arrival = CASE WHEN arrival = '' THEN coalesce(?5, '') ELSE arrival END
         WHERE key = ?1",
        params![key, now(), origin.net, origin.country, arrival],
    )?;
    Ok(())
}

/// Note where a new name was claimed from.
pub fn claimed_from(conn: &Connection, key: &str, origin: &Origin) -> Result<()> {
    conn.execute("UPDATE accounts SET net = ?2, country = ?3 WHERE key = ?1", params![key, origin.net, origin.country])?;
    Ok(())
}

/// Recent sign-ups, newest first, with what we know about each.
pub fn signups(conn: &Connection, limit: i64) -> Result<Vec<Value>> {
    let mut st = conn.prepare(
        "SELECT a.key, a.name, a.created_at, a.country, a.net, a.arrival, a.seen_at, a.seen_country, a.seen_net, a.ban,
                (SELECT count(*) FROM friends f WHERE f.accepted = 1 AND (f.a = a.key OR f.b = a.key)),
                (SELECT max(score) FROM scores s WHERE s.account = a.key)
         FROM accounts a ORDER BY a.created_at DESC LIMIT ?1",
    )?;
    let rows = st.query_map([limit], |r| {
        let arrival: String = r.get(5)?;
        Ok(json!({
            "key": r.get::<_, String>(0)?,
            "name": r.get::<_, String>(1)?,
            "created": r.get::<_, String>(2)?,
            "country": r.get::<_, String>(3)?,
            "net": r.get::<_, String>(4)?,
            "arrival": serde_json::from_str::<Value>(&arrival).unwrap_or(Value::Null),
            "seen": r.get::<_, Option<String>>(6)?,
            "seenCountry": r.get::<_, String>(7)?,
            "seenNet": r.get::<_, String>(8)?,
            "ban": r.get::<_, i64>(9)?,
            "friends": r.get::<_, i64>(10)?,
            "best": r.get::<_, Option<i64>>(11)?,
        }))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Recent friend requests, newest first.
pub fn friend_requests(conn: &Connection, limit: i64) -> Result<Vec<Value>> {
    let mut st = conn.prepare(
        "SELECT x.name, y.name, f.accepted, f.created_at FROM friends f
         JOIN accounts x ON x.key = f.a JOIN accounts y ON y.key = f.b
         ORDER BY f.created_at DESC LIMIT ?1",
    )?;
    let rows = st.query_map([limit], |r| {
        Ok(json!({"from": r.get::<_, String>(0)?, "to": r.get::<_, String>(1)?, "accepted": r.get::<_, bool>(2)?, "at": r.get::<_, String>(3)?}))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

pub fn net_bans(conn: &Connection) -> Result<Vec<Value>> {
    let mut st = conn.prepare("SELECT net, ban, note, created_at FROM net_bans ORDER BY created_at DESC")?;
    let rows = st.query_map([], |r| {
        Ok(json!({"net": r.get::<_, String>(0)?, "ban": r.get::<_, i64>(1)?, "note": r.get::<_, String>(2)?, "at": r.get::<_, String>(3)?}))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nets_hide_the_address_and_bans_stick() {
        let db = crate::db::Db::temp();
        let w = db.write();
        let m = Moderation::load(&w).unwrap();
        let a = m.net("1.2.3.4");
        assert_eq!(a.len(), 8);
        assert!(!a.contains("1.2"));
        assert_eq!(a, m.net("1.2.3.4"));
        assert_ne!(a, m.net("1.2.3.5"));
        assert_eq!(m.net("2001:db8:1:2:aaaa::1"), m.net("2001:db8:1:2:bbbb::9"), "one home on IPv6");
        assert_eq!(Moderation::load(&w).unwrap().net("1.2.3.4"), a, "the salt is kept");

        crate::accounts::claim(&w, "Ann", "hopper123", crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" }).unwrap();
        assert!(!m.hidden(Some("ann"), &a));
        m.ban_account(&w, "ann", SHADOW).unwrap();
        assert!(m.hidden(Some("ann"), "other"));
        m.ban_account(&w, "ann", NONE).unwrap();
        m.ban_net(&w, &a, SHADOW, "spam").unwrap();
        assert!(m.hidden(None, &a));
        assert_eq!(Moderation::load(&w).unwrap().net_ban(&a), SHADOW, "kept in the database");
        m.ban_net(&w, &a, NONE, "").unwrap();
        assert!(!m.hidden(None, &a));

        let arr = clean_arrival(&json!({"kind": "room", "from": "tiktok.com<script>", "room": "123456", "with": ["Ann", "x".repeat(40)]})).unwrap();
        let v: Value = serde_json::from_str(&arr).unwrap();
        assert_eq!(v["from"], "tiktok.comscript");
        assert_eq!(v["with"][1].as_str().unwrap().chars().count(), 16);
    }
}
