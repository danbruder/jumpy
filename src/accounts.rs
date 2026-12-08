//! Claimed names and friends.
//!
//! Anyone can play as a guest under any name that isn't claimed. Claiming a
//! name takes a password (no email); the page is shown a recovery code once,
//! which can set a new password later. A claimed name is the only kind that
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
}

impl Account {
    pub fn json(&self) -> Value {
        json!({"name": self.name, "coins": self.coins, "owned": self.owned, "skin": self.skin})
    }
}

/// A name folded for comparing: "Dan", "dan" and " DAN " are one name.
pub fn key_of(name: &str) -> String {
    name.split_whitespace().collect::<Vec<_>>().join(" ").to_lowercase()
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

/// A recovery code as people type it: dashes and spaces don't matter.
fn fold_code(code: &str) -> String {
    code.chars().filter(|c| c.is_ascii_alphanumeric()).collect::<String>().to_lowercase()
}

fn new_recovery() -> String {
    let t = token(12);
    format!("{}-{}-{}", &t[..4], &t[4..8], &t[8..])
}

fn check_password(p: &str) -> Result<()> {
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
    v
}

fn start_session(conn: &Connection, key: &str) -> Result<String> {
    let t = token(32);
    conn.execute("INSERT INTO sessions (token, key, created_at) VALUES (?1, ?2, ?3)", params![t, key, now()])?;
    Ok(t)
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

/// Claim a name. Returns the session token and the recovery code (shown
/// once, never again).
pub fn claim(conn: &Connection, name: &str, password: &str, wallet: Wallet) -> Result<(Account, String, String)> {
    let shown = clean_name(name);
    if shown.is_empty() || key_of(&shown) != key_of(name) {
        return Err(oops("Pick another name to claim."));
    }
    check_password(password)?;
    if claimed(conn, &shown)? {
        return Err(oops(format!("“{shown}” is already claimed.")));
    }
    let key = key_of(&shown);
    let recovery = new_recovery();
    let owned = clean_owned(wallet.owned);
    let skin = if owned.iter().any(|o| o == wallet.skin) || wallet.skin == "pip" { wallet.skin } else { "pip" };
    conn.execute(
        "INSERT INTO accounts (key, name, pass_hash, recovery_hash, coins, owned, skin, created_at) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
        params![key, shown, hash(password)?, hash(&fold_code(&recovery))?, wallet.coins.clamp(0, MAX_COINS), serde_json::to_string(&owned)?, skin, now()],
    )?;
    // Runs played under this name before anyone claimed it come along.
    conn.execute("UPDATE scores SET account = ?1 WHERE account IS NULL AND lower(trim(name)) = ?1", [&key])?;
    let token = start_session(conn, &key)?;
    let account = by_key(conn, &key)?.ok_or_else(|| anyhow::anyhow!("account vanished"))?;
    Ok((account, token, recovery))
}

const WRONG: &str = "That name and password don't match.";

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

/// Set a new password with the recovery code. Signs out everywhere else, and
/// gives a fresh recovery code (the old one is used up).
pub fn recover(conn: &Connection, name: &str, code: &str, password: &str) -> Result<(Account, String, String)> {
    check_password(password)?;
    let key = key_of(name);
    let stored: Option<String> = conn.query_row("SELECT recovery_hash FROM accounts WHERE key = ?1", [&key], |r| r.get(0)).optional()?;
    match stored {
        Some(h) if verify(&fold_code(code), &h) => {
            let recovery = new_recovery();
            conn.execute("UPDATE accounts SET pass_hash = ?2, recovery_hash = ?3 WHERE key = ?1", params![key, hash(password)?, hash(&fold_code(&recovery))?])?;
            conn.execute("DELETE FROM sessions WHERE key = ?1", [&key])?;
            let token = start_session(conn, &key)?;
            Ok((by_key(conn, &key)?.ok_or_else(|| oops(WRONG))?, token, recovery))
        }
        _ => Err(oops("That name and recovery code don't match.")),
    }
}

pub fn logout(conn: &Connection, token: &str) -> Result<()> {
    conn.execute("DELETE FROM sessions WHERE token = ?1", [token])?;
    Ok(())
}

fn by_key(conn: &Connection, key: &str) -> Result<Option<Account>> {
    Ok(conn
        .query_row("SELECT key, name, coins, owned, skin FROM accounts WHERE key = ?1", [key], |r| {
            Ok(Account {
                key: r.get(0)?,
                name: r.get(1)?,
                coins: r.get(2)?,
                owned: serde_json::from_str(&r.get::<_, String>(3)?).unwrap_or_default(),
                skin: r.get(4)?,
            })
        })
        .optional()?)
}

/// The account a session token belongs to.
pub fn by_token(conn: &Connection, token: &str) -> Result<Option<Account>> {
    if token.is_empty() {
        return Ok(None);
    }
    let key: Option<String> = conn.query_row("SELECT key FROM sessions WHERE token = ?1", [token], |r| r.get(0)).optional()?;
    match key {
        Some(k) => by_key(conn, &k),
        None => Ok(None),
    }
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
         WHERE f.a = ?1 OR f.b = ?1 ORDER BY acc.key",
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

/// Whether two accounts are friends.
pub fn are_friends(conn: &Connection, a: &str, b: &str) -> Result<bool> {
    Ok(conn.query_row(
        "SELECT count(*) FROM friends WHERE accepted = 1 AND ((a = ?1 AND b = ?2) OR (a = ?2 AND b = ?1))",
        params![a, b],
        |r| r.get::<_, i64>(0),
    )? > 0)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn wallet() -> Wallet<'static> {
        Wallet { coins: 50, owned: &[], skin: "pip" }
    }

    #[test]
    fn claim_login_recover() {
        let db = crate::db::Db::temp();
        let w = db.write();
        assert!(claim(&w, "Dan", "short", wallet()).is_err(), "password too short");
        let (acc, token, code) = claim(&w, "  Dan ", "hopper123", wallet()).unwrap();
        assert_eq!(acc.name, "Dan");
        assert_eq!(acc.coins, 50);
        assert!(claimed(&w, "DAN").unwrap());
        assert!(claim(&w, "dan", "another1", wallet()).is_err(), "taken");
        assert_eq!(by_token(&w, &token).unwrap().unwrap().key, "dan");
        assert!(login(&w, "dan", "wrongpass").is_err());
        let (_, t2) = login(&w, "DAN", "hopper123").unwrap();
        assert!(by_token(&w, &t2).unwrap().is_some());
        assert!(recover(&w, "dan", "nope-nope-nope", "newpass1").is_err());
        let (_, t3, code2) = recover(&w, "dan", &code.to_uppercase().replace('-', " "), "newpass1").unwrap();
        assert!(by_token(&w, &token).unwrap().is_none(), "old sessions end");
        assert!(by_token(&w, &t3).unwrap().is_some());
        assert!(recover(&w, "dan", &code, "again123").is_err(), "codes are single use");
        assert!(recover(&w, "dan", &code2, "again123").is_ok());
        assert!(login(&w, "dan", "again123").is_ok());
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
        unfriend(&w, "ann", "bo").unwrap();
        assert!(friends(&w, "bo").unwrap().is_empty());
        // Asking someone who already asked you makes you friends.
        befriend(&w, "bo", "ann").unwrap();
        befriend(&w, "ann", "bo").unwrap();
        assert!(are_friends(&w, "ann", "bo").unwrap());
    }
}
