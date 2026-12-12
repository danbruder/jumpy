//! Feedback players send from the home page: an idea, a bug, or anything
//! else. Admins read it all on `/admin`. Signed-in players see the rest of
//! it on `/ideas` and vote it up or down, so the most wanted rises.

use anyhow::Result;
use rusqlite::{params, Connection, OptionalExtension};
use serde_json::{json, Value};

use crate::util::oops;

/// The longest note we keep, in characters.
pub const MAX_LEN: usize = 1000;

/// The kinds a note can be.
pub const KINDS: &[&str] = &["idea", "bug", "other"];

/// A note as we'd keep it: trimmed, no control characters (newlines stay),
/// at most three blank lines in a row, and not empty or too long.
pub fn clean(raw: &str) -> Result<String> {
    let mut out = String::new();
    let mut newlines = 0;
    for c in raw.trim().chars() {
        if c == '\n' {
            newlines += 1;
            if newlines > 3 {
                continue;
            }
            out.push(c);
        } else if c.is_control() {
            if c == '\t' {
                out.push(' ');
            }
        } else {
            newlines = 0;
            out.push(c);
        }
    }
    let out = out.trim().to_string();
    if out.chars().count() < 3 {
        return Err(oops("Write a little more first."));
    }
    if out.chars().count() > MAX_LEN {
        return Err(oops(format!("That's a lot! Keep it under {MAX_LEN} characters.")));
    }
    Ok(out)
}

pub fn clean_kind(v: &Value) -> &'static str {
    let k = v.as_str().unwrap_or("");
    KINDS.iter().find(|x| **x == k).copied().unwrap_or("other")
}

pub struct Note<'a> {
    pub kind: &'a str,
    pub message: &'a str,
    pub name: &'a str,
    pub account: Option<&'a str>,
    pub country: &'a str,
    pub net: &'a str,
}

pub fn add(conn: &Connection, n: &Note) -> Result<()> {
    conn.execute(
        "INSERT INTO feedback (kind, message, name, account, country, net, created_at) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)",
        params![n.kind, n.message, n.name, n.account, n.country, n.net, crate::db::now()],
    )?;
    Ok(())
}

/// Ups and downs on note `f`, counting only claimed names that still
/// exist and aren't banned (a shadow-banned player's votes count for nothing).
const TALLY: &str = "(SELECT COUNT(*) FROM feedback_votes v JOIN accounts a ON a.key = v.account AND a.ban = 0 WHERE v.feedback = f.id AND v.vote > 0),
                (SELECT COUNT(*) FROM feedback_votes v JOIN accounts a ON a.key = v.account AND a.ban = 0 WHERE v.feedback = f.id AND v.vote < 0)";

/// The latest notes, newest first, for admins.
pub fn list(conn: &Connection, limit: i64) -> Result<Vec<Value>> {
    let mut st = conn.prepare(&format!(
        "SELECT f.id, f.kind, f.message, f.name, f.account IS NOT NULL, f.country, f.net, f.created_at, f.done,
                f.account IS NOT NULL AND NOT EXISTS (SELECT 1 FROM accounts a WHERE a.key = f.account),
                {TALLY}
         FROM feedback f ORDER BY f.id DESC LIMIT ?1",
    ))?;
    let rows = st.query_map([limit], |r| {
        let message = r.get::<_, String>(2)?;
        Ok(json!({
            "id": r.get::<_, i64>(0)?,
            "kind": r.get::<_, String>(1)?,
            "public": crate::names::not_for_kids(&message).is_none(),
            "message": message,
            "name": r.get::<_, String>(3)?,
            "claimed": r.get::<_, bool>(4)?,
            "country": r.get::<_, String>(5)?,
            "net": r.get::<_, String>(6)?,
            "at": r.get::<_, String>(7)?,
            "done": r.get::<_, bool>(8)?,
            "gone": r.get::<_, bool>(9)?,
            "up": r.get::<_, i64>(10)?,
            "down": r.get::<_, i64>(11)?,
        }))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Mark a note read (done) or not. False when there's no such note.
pub fn set_done(conn: &Connection, id: i64, done: bool) -> Result<bool> {
    Ok(conn.execute("UPDATE feedback SET done = ?2 WHERE id = ?1", params![id, done])? > 0)
}

pub fn delete(conn: &Connection, id: i64) -> Result<bool> {
    Ok(conn.execute("DELETE FROM feedback WHERE id = ?1", [id])? > 0)
}

/// The notes signed-in players see, most wanted first: score (ups minus
/// downs), then most ups, then newest. Done ones go last. Notes with a
/// link, contact details or a rude word stay for admins only. Each says
/// how `me` voted (1, -1 or 0) but never who sent it from where.
pub fn public(conn: &Connection, me: &str) -> Result<Vec<Value>> {
    let mut st = conn.prepare(&format!(
        "SELECT f.id, f.kind, f.message, f.name, f.created_at, f.done,
                COALESCE((SELECT vote FROM feedback_votes WHERE feedback = f.id AND account = ?1), 0),
                {TALLY}
         FROM feedback f ORDER BY f.id DESC LIMIT 2000",
    ))?;
    let rows = st.query_map([me], |r| {
        Ok(json!({
            "id": r.get::<_, i64>(0)?,
            "kind": r.get::<_, String>(1)?,
            "message": r.get::<_, String>(2)?,
            "name": r.get::<_, String>(3)?,
            "at": r.get::<_, String>(4)?,
            "done": r.get::<_, bool>(5)?,
            "mine": r.get::<_, i64>(6)?,
            "up": r.get::<_, i64>(7)?,
            "down": r.get::<_, i64>(8)?,
        }))
    })?;
    let mut notes: Vec<Value> = rows
        .collect::<rusqlite::Result<Vec<_>>>()?
        .into_iter()
        .filter(|n| crate::names::not_for_kids(n["message"].as_str().unwrap_or("")).is_none())
        .collect();
    let key = |n: &Value| {
        let (up, down) = (n["up"].as_i64().unwrap_or(0), n["down"].as_i64().unwrap_or(0));
        (n["done"].as_bool().unwrap_or(false), -(up - down), -up)
    };
    // Stable, so ties stay newest first.
    notes.sort_by_key(key);
    Ok(notes)
}

/// `account` votes note `id` up (1), down (-1) or takes its vote back (0).
/// False when there's no such note, or it isn't one players can see.
/// Whether a note is marked done (None when there's no such note).
pub fn is_done(conn: &Connection, id: i64) -> Result<Option<bool>> {
    Ok(conn.query_row("SELECT done FROM feedback WHERE id = ?1", [id], |r| r.get(0)).optional()?)
}

pub fn vote(conn: &Connection, id: i64, account: &str, vote: i64) -> Result<bool> {
    let message: Option<String> =
        conn.query_row("SELECT message FROM feedback WHERE id = ?1", [id], |r| r.get(0)).optional()?;
    if message.is_none_or(|m| crate::names::not_for_kids(&m).is_some()) {
        return Ok(false);
    }
    if vote == 0 {
        conn.execute("DELETE FROM feedback_votes WHERE feedback = ?1 AND account = ?2", params![id, account])?;
    } else {
        conn.execute(
            "INSERT INTO feedback_votes (feedback, account, vote, created_at) VALUES (?1, ?2, ?3, ?4)
             ON CONFLICT (feedback, account) DO UPDATE SET vote = excluded.vote, created_at = excluded.created_at",
            params![id, account, vote.signum(), crate::db::now()],
        )?;
    }
    Ok(true)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cleaning() {
        assert_eq!(clean("  more  hats\u{7}\n\n\n\n\nplease ").unwrap(), "more  hats\n\n\nplease");
        assert!(clean(" hi ").is_err());
        assert!(clean(&"a".repeat(MAX_LEN + 1)).is_err());
        assert!(clean(&"é".repeat(MAX_LEN)).is_ok());
        assert_eq!(clean_kind(&json!("bug")), "bug");
        assert_eq!(clean_kind(&json!("<script>")), "other");
    }

    #[test]
    fn add_list_done_delete() {
        let db = crate::db::Db::temp();
        let w = db.write();
        let note = |m| Note { kind: "idea", message: m, name: "Bo", account: None, country: "US", net: "abcd1234" };
        add(&w, &note("more hats")).unwrap();
        add(&w, &note("a moon zone")).unwrap();
        let l = list(&w, 10).unwrap();
        assert_eq!(l.len(), 2);
        assert_eq!(l[0]["message"], "a moon zone");
        assert_eq!(l[0]["claimed"], false);
        let id = l[0]["id"].as_i64().unwrap();
        assert!(set_done(&w, id, true).unwrap());
        assert_eq!(list(&w, 10).unwrap()[0]["done"], true);
        assert!(delete(&w, id).unwrap());
        assert!(!delete(&w, id).unwrap());
        assert_eq!(list(&w, 10).unwrap().len(), 1);
    }
}
