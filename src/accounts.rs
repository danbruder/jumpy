//! Claimed names and friends.
//!
//! Anyone can play as a guest under any name that isn't claimed. Claiming a
//! name takes a password. There's no email and no recovery: the page tells
//! people to remember it. A claimed name is the only kind that
//! goes on the leaderboards, and it carries the player's coins and hoppers
//! from device to device.
//!
//! Friends ask by name and the other side accepts.

use anyhow::Result;
use argon2::password_hash::{PasswordHash, PasswordHasher, PasswordVerifier, SaltString};
use argon2::Argon2;
use rusqlite::{params, Connection, OptionalExtension};
use serde_json::{json, Value};

use crate::db::now;
use crate::rooms::SKINS;
use crate::util::{clean_name, oops, token};

pub const MIN_PASSWORD: usize = 6;
const MAX_PASSWORD: usize = 128;
/// Most coins an account can hold (a run gives a handful).
const MAX_COINS: i64 = 1_000_000;

#[derive(Debug, Clone)]
pub struct Account {
    pub key: String,
    pub name: String,
    pub coins: i64,
    pub owned: Vec<String>,
    pub skin: String,
    /// The worlds they've picked, once they have.
    pub zones: Option<Vec<u8>>,
    /// See `moderation`: 0 none, 1 shadow, 2 hard.
    pub ban: i64,
    /// Coins ever grabbed, by kind: gold, purple, rainbow.
    pub found: Found,
}

/// How many of each coin someone has ever grabbed.
#[derive(Debug, Clone, Copy, Default, serde::Deserialize)]
pub struct Found {
    #[serde(default)]
    pub gold: i64,
    #[serde(default)]
    pub purple: i64,
    #[serde(default)]
    pub rainbow: i64,
}

impl Account {
    pub fn json(&self) -> Value {
        json!({"name": self.name, "coins": self.coins, "owned": self.owned, "skin": self.skin, "zones": self.zones, "found": {"gold": self.found.gold, "purple": self.found.purple, "rainbow": self.found.rainbow}, "admin": crate::moderation::is_admin(&self.key)})
    }
}

/// A name folded for comparing: "Dan", "dan" and " DAN " are one name.
pub fn key_of(name: &str) -> String {
    name.split_whitespace().collect::<Vec<_>>().join(" ").to_lowercase()
}

/// Argon2 takes ~19 MB and a good fraction of a core per check, so only a
/// couple run at once, and never on the threads that serve sockets.
static HASHING: tokio::sync::Semaphore = tokio::sync::Semaphore::const_new(2);

/// `hash`, off the async threads.
pub async fn hash_async(secret: String) -> Result<String> {
    let _permit = HASHING.acquire().await?;
    tokio::task::spawn_blocking(move || hash(&secret)).await?
}

/// `verify`, off the async threads.
pub async fn verify_async(secret: String, stored: String) -> bool {
    let Ok(_permit) = HASHING.acquire().await else { return false };
    tokio::task::spawn_blocking(move || verify(&secret, &stored)).await.unwrap_or(false)
}

fn hash(secret: &str) -> Result<String> {
    let mut bytes = [0u8; 16];
    getrandom::fill(&mut bytes).map_err(|e| anyhow::anyhow!("random: {e}"))?;
    let salt = SaltString::encode_b64(&bytes).map_err(|e| anyhow::anyhow!("salt: {e}"))?;
    Argon2::default().hash_password(secret.as_bytes(), &salt).map(|h| h.to_string()).map_err(|e| anyhow::anyhow!("hashing: {e}"))
}

fn verify(secret: &str, stored: &str) -> bool {
    PasswordHash::new(stored).is_ok_and(|h| Argon2::default().verify_password(secret.as_bytes(), &h).is_ok())
}

pub fn check_password(p: &str) -> Result<()> {
    let n = p.chars().count();
    if n < MIN_PASSWORD {
        return Err(oops(format!("Passwords need at least {MIN_PASSWORD} characters.")));
    }
    if n > MAX_PASSWORD {
        return Err(oops("That password is too long."));
    }
    Ok(())
}

fn clean_owned(owned: &[String]) -> Vec<String> {
    let mut v: Vec<String> = SKINS.iter().filter(|s| owned.iter().any(|o| o == *s)).map(|s| s.to_string()).collect();
    v.dedup();
    // Worlds bought with Jumpbux ride along as "z<zone>".
    v.extend(crate::rooms::ZONES.iter().map(|z| format!("z{z}")).filter(|z| owned.contains(z)));
    v
}

/// Sign-ins last this long, then you log in again.
const SESSION_DAYS: i64 = 180;
/// Devices one account may stay signed in on; the oldest go first.
const MAX_SESSIONS: i64 = 20;

fn session_cutoff() -> String {
    (chrono::Utc::now() - chrono::Duration::days(SESSION_DAYS)).to_rfc3339_opts(chrono::SecondsFormat::Secs, true)
}

fn start_session(conn: &Connection, key: &str) -> Result<String> {
    let t = token(32);
    conn.execute("INSERT INTO sessions (token, key, created_at) VALUES (?1, ?2, ?3)", params![t, key, now()])?;
    conn.execute(
        "DELETE FROM sessions WHERE key = ?1 AND token NOT IN
         (SELECT token FROM sessions WHERE key = ?1 ORDER BY created_at DESC, rowid DESC LIMIT ?2)",
        params![key, MAX_SESSIONS],
    )?;
    Ok(t)
}

/// Drop sign-ins that have run out.
pub fn sweep_sessions(conn: &Connection) -> Result<usize> {
    Ok(conn.execute("DELETE FROM sessions WHERE created_at <= ?1", [session_cutoff()])?)
}

/// New names are one word (dan, 2026-12-09); names claimed before that
/// keep their spaces.
pub fn no_spaces(name: &str) -> Result<()> {
    if name.trim().contains(char::is_whitespace) {
        return Err(oops("Names can't have spaces. Try one word, like PipTheFrog."));
    }
    Ok(())
}

/// Whether someone has claimed this name.
pub fn claimed(conn: &Connection, name: &str) -> Result<bool> {
    Ok(conn.query_row("SELECT count(*) FROM accounts WHERE key = ?1", [key_of(name)], |r| r.get::<_, i64>(0))? > 0)
}

pub struct Wallet<'a> {
    pub coins: i64,
    pub owned: &'a [String],
    pub skin: &'a str,
}

/// Claim a name. Returns the account and a session token.
#[cfg(test)]
pub fn claim(conn: &Connection, name: &str, password: &str, wallet: Wallet) -> Result<(Account, String)> {
    check_claim(conn, name, password)?;
    claim_hashed(conn, name, &hash(password)?, wallet)
}

/// Whether this name and password could be claimed, before the (slow)
/// hashing. Returns the name as it will show.
pub fn check_claim(conn: &Connection, name: &str, password: &str) -> Result<String> {
    no_spaces(name)?;
    let shown = clean_name(name);
    if shown.is_empty() || key_of(&shown) != key_of(name) {
        return Err(oops("Pick another name to claim."));
    }
    check_password(password)?;
    if claimed(conn, &shown)? {
        return Err(oops(format!("“{shown}” is already claimed.")));
    }
    Ok(shown)
}

/// Claim a name with an already hashed password.
pub fn claim_hashed(conn: &Connection, name: &str, pass_hash: &str, wallet: Wallet) -> Result<(Account, String)> {
    no_spaces(name)?;
    let shown = clean_name(name);
    if shown.is_empty() || key_of(&shown) != key_of(name) {
        return Err(oops("Pick another name to claim."));
    }
    if claimed(conn, &shown)? {
        return Err(oops(format!("“{shown}” is already claimed.")));
    }
    let key = key_of(&shown);
    let owned = clean_owned(wallet.owned);
    let skin = if owned.iter().any(|o| o == wallet.skin) || wallet.skin == "pip" { wallet.skin } else { "pip" };
    conn.execute(
        "INSERT INTO accounts (key, name, pass_hash, recovery_hash, coins, owned, skin, created_at) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
        params![key, shown, pass_hash, "", wallet.coins.clamp(0, MAX_COINS), serde_json::to_string(&owned)?, skin, now()],
    )?;
    // Runs played under this name before anyone claimed it come along.
    conn.execute("UPDATE scores SET account = ?1 WHERE account IS NULL AND lower(trim(name)) = ?1", [&key])?;
    let token = start_session(conn, &key)?;
    let account = by_key(conn, &key)?.ok_or_else(|| anyhow::anyhow!("account vanished"))?;
    Ok((account, token))
}

pub const TURNED_OFF: &str = "This name has been turned off.";
pub const WRONG: &str = "That name and password don't match.";

/// The stored password hash for a name, if it's claimed.
pub fn pass_hash(conn: &Connection, name: &str) -> Result<Option<String>> {
    Ok(conn.query_row("SELECT pass_hash FROM accounts WHERE key = ?1", [key_of(name)], |r| r.get(0)).optional()?)
}

/// Sign in a name whose password has been checked.
pub fn start(conn: &Connection, name: &str) -> Result<(Account, String)> {
    let key = key_of(name);
    let account = by_key(conn, &key)?.ok_or_else(|| oops(WRONG))?;
    if account.ban == crate::moderation::HARD {
        return Err(oops(TURNED_OFF));
    }
    Ok((account, start_session(conn, &key)?))
}

#[cfg(test)]
pub fn login(conn: &Connection, name: &str, password: &str) -> Result<(Account, String)> {
    let key = key_of(name);
    let stored: Option<String> = conn.query_row("SELECT pass_hash FROM accounts WHERE key = ?1", [&key], |r| r.get(0)).optional()?;
    match stored {
        Some(h) if verify(password, &h) => {
            let token = start_session(conn, &key)?;
            Ok((by_key(conn, &key)?.ok_or_else(|| oops(WRONG))?, token))
        }
        _ => Err(oops(WRONG)),
    }
}

pub fn logout(conn: &Connection, token: &str) -> Result<()> {
    conn.execute("DELETE FROM sessions WHERE token = ?1", [token])?;
    Ok(())
}

fn by_key(conn: &Connection, key: &str) -> Result<Option<Account>> {
    Ok(conn
        .query_row("SELECT key, name, coins, owned, skin, zones, ban, found_gold, found_purple, found_rainbow FROM accounts WHERE key = ?1", [key], |r| {
            Ok(Account {
                key: r.get(0)?,
                name: r.get(1)?,
                coins: r.get(2)?,
                owned: serde_json::from_str(&r.get::<_, String>(3)?).unwrap_or_default(),
                skin: r.get(4)?,
                zones: serde_json::from_str(&r.get::<_, String>(5)?).ok(),
                ban: r.get(6)?,
                found: Found { gold: r.get(7)?, purple: r.get(8)?, rainbow: r.get(9)? },
            })
        })
        .optional()?)
}

/// The account a session token belongs to.
pub fn by_token(conn: &Connection, token: &str) -> Result<Option<Account>> {
    if token.is_empty() {
        return Ok(None);
    }
    let key: Option<String> =
        conn.query_row("SELECT key FROM sessions WHERE token = ?1 AND created_at > ?2", params![token, session_cutoff()], |r| r.get(0)).optional()?;
    match key {
        Some(k) => Ok(by_key(conn, &k)?.filter(|a| a.ban != crate::moderation::HARD)),
        None => Ok(None),
    }
}

/// Coin counts only go up: a device that's behind never lowers them.
pub fn save_found(conn: &Connection, key: &str, found: Found) -> Result<()> {
    let c = |n: i64| n.clamp(0, MAX_COINS);
    conn.execute(
        "UPDATE accounts SET found_gold = max(found_gold, ?2), found_purple = max(found_purple, ?3), found_rainbow = max(found_rainbow, ?4) WHERE key = ?1",
        params![key, c(found.gold), c(found.purple), c(found.rainbow)],
    )?;
    Ok(())
}

pub fn save_wallet(conn: &Connection, key: &str, wallet: Wallet) -> Result<()> {
    let owned = clean_owned(wallet.owned);
    let skin = if owned.iter().any(|o| o == wallet.skin) { wallet.skin } else { "pip" };
    conn.execute(
        "UPDATE accounts SET coins = ?2, owned = ?3, skin = ?4 WHERE key = ?1",
        params![key, wallet.coins.clamp(0, MAX_COINS), serde_json::to_string(&owned)?, skin],
    )?;
    Ok(())
}

/// Save the worlds they've picked (already cleaned).
pub fn save_zones(conn: &Connection, key: &str, zones: &[u8]) -> Result<()> {
    conn.execute("UPDATE accounts SET zones = ?2 WHERE key = ?1", params![key, serde_json::to_string(zones)?])?;
    Ok(())
}

// ---------------------------------------------------------------- friends

/// Ask someone to be friends (or accept, if they already asked you).
pub fn befriend(conn: &Connection, me: &str, name: &str) -> Result<String> {
    let them = key_of(name);
    let shown: Option<String> = conn.query_row("SELECT name FROM accounts WHERE key = ?1", [&them], |r| r.get(0)).optional()?;
    let Some(shown) = shown else { return Err(oops(format!("Nobody has claimed “{}” yet.", clean_name(name)))) };
    if them == me {
        return Err(oops("That's you!"));
    }
    let asked_me = conn.execute("UPDATE friends SET accepted = 1 WHERE a = ?1 AND b = ?2", params![them, me])? > 0;
    if !asked_me {
        conn.execute("INSERT OR IGNORE INTO friends (a, b, accepted, created_at) VALUES (?1, ?2, 0, ?3)", params![me, them, now()])?;
    }
    Ok(shown)
}

/// Accept a request someone sent you.
pub fn accept(conn: &Connection, me: &str, name: &str) -> Result<()> {
    if conn.execute("UPDATE friends SET accepted = 1 WHERE a = ?1 AND b = ?2", params![key_of(name), me])? == 0 {
        return Err(oops("That request isn't there any more."));
    }
    Ok(())
}

/// Unfriend, turn down a request, or take one back.
pub fn unfriend(conn: &Connection, me: &str, name: &str) -> Result<()> {
    let them = key_of(name);
    conn.execute("DELETE FROM friends WHERE (a = ?1 AND b = ?2) OR (a = ?2 AND b = ?1)", params![me, them])?;
    Ok(())
}

pub struct Friend {
    pub key: String,
    pub name: String,
    /// "friend", "incoming" (they asked you) or "outgoing" (you asked them).
    pub status: &'static str,
}

pub fn friends(conn: &Connection, me: &str) -> Result<Vec<Friend>> {
    let mut st = conn.prepare(
        "SELECT f.a, f.b, f.accepted, acc.key, acc.name FROM friends f
         JOIN accounts acc ON acc.key = CASE WHEN f.a = ?1 THEN f.b ELSE f.a END
         WHERE (f.a = ?1 OR f.b = ?1)
           -- Shadow-banned players are invisible to everyone but themselves.
           AND (acc.ban = 0 OR (SELECT ban FROM accounts WHERE key = ?1) != 0)
         ORDER BY acc.key",
    )?;
    let rows = st.query_map([me], |r| {
        let a: String = r.get(0)?;
        let accepted: bool = r.get(2)?;
        let status = if accepted {
            "friend"
        } else if a == me {
            "outgoing"
        } else {
            "incoming"
        };
        Ok(Friend { key: r.get(3)?, name: r.get(4)?, status })
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Claimed names matching what someone's typed: names starting with it
/// first, then names containing it. Never you.
pub fn search(conn: &Connection, me: &str, typed: &str, limit: i64) -> Result<Vec<String>> {
    let q = key_of(typed);
    if q.is_empty() {
        return Ok(vec![]);
    }
    let esc = q.replace('\\', "\\\\").replace('%', "\\%").replace('_', "\\_");
    let mut st = conn.prepare(
        "SELECT name FROM accounts WHERE key != ?1 AND key LIKE ?2 ESCAPE '\\' AND ban = 0
         ORDER BY (key LIKE ?3 ESCAPE '\\') DESC, length(key), key LIMIT ?4",
    )?;
    let rows = st.query_map(params![me, format!("%{esc}%"), format!("{esc}%"), limit], |r| r.get(0))?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Whether two accounts are friends.
pub fn are_friends(conn: &Connection, a: &str, b: &str) -> Result<bool> {
    Ok(conn.query_row(
        "SELECT count(*) FROM friends WHERE accepted = 1 AND ((a = ?1 AND b = ?2) OR (a = ?2 AND b = ?1))
         AND NOT EXISTS (SELECT 1 FROM accounts WHERE key IN (?1, ?2) AND ban != 0)",
        params![a, b],
        |r| r.get::<_, i64>(0),
    )? > 0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bought_worlds_are_kept() {
        let owned: Vec<String> = ["fox", "z9", "z99", "zap", "z12"].iter().map(|s| s.to_string()).collect();
        assert_eq!(clean_owned(&owned), vec!["fox", "z9", "z12"]);
    }

    fn wallet() -> Wallet<'static> {
        Wallet { coins: 50, owned: &[], skin: "pip" }
    }

    #[test]
    fn claim_and_login() {
        let db = crate::db::Db::temp();
        let w = db.write();
        assert!(claim(&w, "Dan", "short", wallet()).is_err(), "password too short");
        assert!(claim(&w, "Dan The Man", "hopper123", wallet()).is_err(), "no spaces");
        let (acc, token) = claim(&w, "  Dan ", "hopper123", wallet()).unwrap();
        assert_eq!(acc.zones, None, "no worlds picked yet");
        save_zones(&w, &acc.key, &[0, 3]).unwrap();
        assert_eq!(by_token(&w, &token).unwrap().unwrap().zones, Some(vec![0, 3]));
        assert_eq!(acc.name, "Dan");
        assert_eq!(acc.coins, 50);
        assert!(claimed(&w, "DAN").unwrap());
        assert!(claim(&w, "dan", "another1", wallet()).is_err(), "taken");
        assert_eq!(by_token(&w, &token).unwrap().unwrap().key, "dan");
        assert!(login(&w, "dan", "wrongpass").is_err());
        let (_, t2) = login(&w, "DAN", "hopper123").unwrap();
        assert!(by_token(&w, &t2).unwrap().is_some());
        // Rude names can't be claimed.
        assert!(claim(&w, "poopface shit", "hopper123", wallet()).is_err());
    }

    #[test]
    fn friends_ask_and_accept() {
        let db = crate::db::Db::temp();
        let w = db.write();
        claim(&w, "Ann", "hopper123", wallet()).unwrap();
        claim(&w, "Bo", "hopper123", wallet()).unwrap();
        assert!(befriend(&w, "ann", "nobody").is_err());
        assert!(befriend(&w, "ann", "ann").is_err());
        befriend(&w, "ann", "bo").unwrap();
        assert_eq!(friends(&w, "ann").unwrap()[0].status, "outgoing");
        assert_eq!(friends(&w, "bo").unwrap()[0].status, "incoming");
        assert!(!are_friends(&w, "ann", "bo").unwrap());
        accept(&w, "bo", "Ann").unwrap();
        assert!(are_friends(&w, "bo", "ann").unwrap());
        assert_eq!(friends(&w, "ann").unwrap()[0].status, "friend");
        claim(&w, "Annabel", "hopper123", wallet()).unwrap();
        claim(&w, "Joanna", "hopper123", wallet()).unwrap();
        assert_eq!(search(&w, "bo", "an", 10).unwrap(), vec!["Ann", "Annabel", "Joanna"]);
        assert_eq!(search(&w, "ann", "an", 10).unwrap(), vec!["Annabel", "Joanna"], "not yourself");
        assert!(search(&w, "ann", "%", 10).unwrap().is_empty());
        unfriend(&w, "ann", "bo").unwrap();
        assert!(friends(&w, "bo").unwrap().is_empty());
        // Asking someone who already asked you makes you friends.
        befriend(&w, "bo", "ann").unwrap();
        befriend(&w, "ann", "bo").unwrap();
        assert!(are_friends(&w, "ann", "bo").unwrap());
    }
}
