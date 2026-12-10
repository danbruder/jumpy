//! Levels people build: a claimed name's list of level codes (a world and
//! its rows, like `beach-rrwwpl`) with the names they gave them, newest first.

use anyhow::Result;
use rusqlite::{params, Connection};
use serde_json::{json, Value};

/// Most built levels one name keeps.
pub const MAX: i64 = 200;

/// Rows a level can have (the builder's limit too).
const MAX_ROWS: usize = 200;

/// Crockford's base 32, as the page writes codes.
const ALPHABET: &[u8; 32] = b"0123456789ABCDEFGHJKMNPQRSTVWXYZ";

/// A level code from a page, if it is one, in its one true spelling (see
/// `Level.elm`): bits five to a character, `1` + 4 bits switches world (one
/// of 12), `0` + 3 bits is a row, `11111` ends it. Codes from the first
/// builder (first character 0 to B: one world, rows three bits each, then a
/// 1) still count.
pub fn clean_code(v: &Value) -> Option<String> {
    let s: Vec<u8> = v.as_str()?.bytes().filter(u8::is_ascii_alphanumeric).map(|c| c.to_ascii_uppercase()).collect();
    let mut bits = Vec::with_capacity(s.len() * 5);
    for c in &s {
        let d = ALPHABET.iter().position(|a| a == c)?;
        bits.extend((0..5).rev().map(|i| (d >> i) & 1));
    }
    let num = |b: &[usize]| b.iter().fold(0, |acc, x| acc * 2 + x);
    let ok = if num(bits.get(..5)?) < 12 {
        legacy(&bits[5..])
    } else {
        let (mut i, mut rows, mut world) = (0, 0, None);
        loop {
            match bits.get(i) {
                Some(1) => {
                    let w = num(bits.get(i + 1..i + 5)?);
                    i += 5;
                    if w == 15 {
                        break;
                    }
                    if w >= 12 || world == Some(w) {
                        return None;
                    }
                    world = Some(w);
                }
                Some(0) => {
                    bits.get(i + 1..i + 4)?;
                    world?;
                    i += 4;
                    rows += 1;
                }
                _ => return None,
            }
        }
        (1..=MAX_ROWS).contains(&rows) && bits.len() - i < 5 && bits[i..].iter().all(|b| *b == 0)
    };
    ok.then(|| String::from_utf8(s).unwrap_or_default())
}

/// The first builder's rows: three bits each, then a 1, then under 5 zeros.
fn legacy(bits: &[usize]) -> bool {
    let Some(end) = bits.iter().rposition(|b| *b == 1) else { return false };
    end % 3 == 0 && (1..=MAX_ROWS).contains(&(end / 3)) && bits.len() - end <= 5
}

/// A level's name: trimmed, no control characters, at most 30 characters.
/// Only its builder sees it, but keep it tidy anyway.
pub fn clean_name(v: &Value) -> String {
    let s: String = v.as_str().unwrap_or("").chars().filter(|c| !c.is_control()).take(30).collect();
    let s = s.trim();
    if s.is_empty() {
        "My level".into()
    } else {
        s.into()
    }
}

/// Save a level (again renames it). `at` is when, in ms.
pub fn add(conn: &Connection, account: &str, code: &str, name: &str, at: i64) -> Result<()> {
    let have: i64 = conn.query_row("SELECT count(*) FROM built_levels WHERE account = ?1", [account], |r| r.get(0))?;
    let exists: i64 = conn.query_row("SELECT count(*) FROM built_levels WHERE account = ?1 AND code = ?2", params![account, code], |r| r.get(0))?;
    if have >= MAX && exists == 0 {
        return Ok(());
    }
    conn.execute(
        "INSERT INTO built_levels (account, code, name, created_at) VALUES (?1, ?2, ?3, ?4)
         ON CONFLICT (account, code) DO UPDATE SET name = excluded.name, created_at = max(created_at, excluded.created_at)",
        params![account, code, name, at],
    )?;
    Ok(())
}

pub fn remove(conn: &Connection, account: &str, code: &str) -> Result<()> {
    conn.execute("DELETE FROM built_levels WHERE account = ?1 AND code = ?2", params![account, code])?;
    Ok(())
}

/// Every level, newest first.
pub fn list(conn: &Connection, account: &str) -> Result<Vec<Value>> {
    let mut st = conn.prepare("SELECT code, name, created_at FROM built_levels WHERE account = ?1 ORDER BY created_at DESC, code")?;
    let rows = st.query_map([account], |r| {
        Ok(json!({"code": r.get::<_, String>(0)?, "name": r.get::<_, String>(1)?, "at": r.get::<_, i64>(2)?}))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn save_list_remove() {
        let db = crate::db::Db::temp();
        let w = db.write();
        crate::accounts::claim(&w, "Ada", "hopper123", crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" }).unwrap();
        add(&w, "ada", "19BEY", "Splashy", 1).unwrap();
        add(&w, "ada", "19BEY", "Splashier", 5).unwrap();
        add(&w, "ada", "08B8G", "Trains", 3).unwrap();
        let l = list(&w, "ada").unwrap();
        assert_eq!(l.len(), 2);
        assert_eq!(l[0]["name"], "Splashier");
        remove(&w, "ada", "08B8G").unwrap();
        assert_eq!(list(&w, "ada").unwrap().len(), 1);
    }

    #[test]
    fn codes_and_names() {
        // Codes the page makes: meadow rgwwg; meadow rg, volcano wwp, city
        // lrfx; beach x. And the first builder's beach rrwwpl.
        assert_eq!(clean_code(&json!(" g41a-gz ")), Some("G41AGZ".into()));
        assert_eq!(clean_code(&json!("G42HAPJE8TFG")), Some("G42HAPJE8TFG".into()));
        assert_eq!(clean_code(&json!("H9Y")), Some("H9Y".into()));
        assert_eq!(clean_code(&json!("19BEY")), Some("19BEY".into()));
        assert_eq!(clean_code(&json!("GZ")), None, "no rows");
        assert_eq!(clean_code(&json!("G41AG")), None, "no end");
        assert_eq!(clean_code(&json!("ZZZZ")), None);
        assert_eq!(clean_code(&json!("1")), None);
        assert_eq!(clean_code(&json!("Z9BEY")), None, "no such world");
        assert_eq!(clean_code(&json!("10000")), None, "no end mark");
        assert_eq!(clean_code(&json!("1IOU")), None);
        assert_eq!(clean_code(&json!(format!("0{}", "2".repeat(130)))), None, "too many rows");
        assert_eq!(clean_name(&json!("  ")), "My level");
        assert_eq!(clean_name(&json!("a\u{7}b")), "ab");
    }
}
