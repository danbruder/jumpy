//! Feedback players send from the home page: an idea, a bug, or anything
//! else. Admins read it all on `/admin`.

use anyhow::Result;
use rusqlite::{params, Connection};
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

/// The latest notes, newest first.
pub fn list(conn: &Connection, limit: i64) -> Result<Vec<Value>> {
    let mut st = conn.prepare(
        "SELECT f.id, f.kind, f.message, f.name, f.account IS NOT NULL, f.country, f.net, f.created_at, f.done,
                f.account IS NOT NULL AND NOT EXISTS (SELECT 1 FROM accounts a WHERE a.key = f.account)
         FROM feedback f ORDER BY f.id DESC LIMIT ?1",
    )?;
    let rows = st.query_map([limit], |r| {
        Ok(json!({
            "id": r.get::<_, i64>(0)?,
            "kind": r.get::<_, String>(1)?,
            "message": r.get::<_, String>(2)?,
            "name": r.get::<_, String>(3)?,
            "claimed": r.get::<_, bool>(4)?,
            "country": r.get::<_, String>(5)?,
            "net": r.get::<_, String>(6)?,
            "at": r.get::<_, String>(7)?,
            "done": r.get::<_, bool>(8)?,
            "gone": r.get::<_, bool>(9)?,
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
