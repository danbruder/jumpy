//! Favorite levels: a claimed name's starred worlds (seed + the worlds it
//! goes through), newest first.

use anyhow::Result;
use rusqlite::{params, Connection};
use serde_json::{json, Value};

/// Most favorites one name keeps.
pub const MAX: i64 = 200;

/// A seed from a page: a whole number of up to 32 bits (a daily's
/// often needs all of them).
pub fn clean_seed(v: &Value) -> Option<i64> {
    v.as_i64().filter(|s| (0..=i64::from(u32::MAX)).contains(s))
}

/// Star a level (again is fine). `at` is when it was starred, in ms.
pub fn add(conn: &Connection, account: &str, seed: i64, zones: &[u8], at: i64) -> Result<()> {
    let have: i64 = conn.query_row("SELECT count(*) FROM favorites WHERE account = ?1", [account], |r| r.get(0))?;
    if have >= MAX {
        return Ok(());
    }
    conn.execute(
        "INSERT OR IGNORE INTO favorites (account, seed, zones, created_at) VALUES (?1, ?2, ?3, ?4)",
        params![account, seed, serde_json::to_string(zones)?, at],
    )?;
    Ok(())
}

pub fn remove(conn: &Connection, account: &str, seed: i64, zones: &[u8]) -> Result<()> {
    conn.execute(
        "DELETE FROM favorites WHERE account = ?1 AND seed = ?2 AND zones = ?3",
        params![account, seed, serde_json::to_string(zones)?],
    )?;
    Ok(())
}

/// Every favorite, newest first.
pub fn list(conn: &Connection, account: &str) -> Result<Vec<Value>> {
    let mut st = conn.prepare("SELECT seed, zones, created_at FROM favorites WHERE account = ?1 ORDER BY created_at DESC, seed")?;
    let rows = st.query_map([account], |r| {
        let zones: String = r.get(1)?;
        Ok(json!({"seed": r.get::<_, i64>(0)?, "zones": serde_json::from_str::<Value>(&zones).unwrap_or(json!([])), "at": r.get::<_, i64>(2)?}))
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn star_list_unstar() {
        let db = crate::db::Db::temp();
        let w = db.write();
        crate::accounts::claim(&w, "Ada", "hopper123", crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" }).unwrap();
        add(&w, "ada", 42, &[0, 9], 1).unwrap();
        add(&w, "ada", 42, &[0, 9], 5).unwrap();
        add(&w, "ada", 7, &[1], 3).unwrap();
        let l = list(&w, "ada").unwrap();
        assert_eq!(l.len(), 2);
        assert_eq!(l[0]["seed"], 7);
        assert_eq!(l[1]["zones"], json!([0, 9]));
        remove(&w, "ada", 7, &[1]).unwrap();
        assert_eq!(list(&w, "ada").unwrap().len(), 1);
        assert_eq!(clean_seed(&json!(-1)), None);
        assert_eq!(clean_seed(&json!(12)), Some(12));
        // 2 January 2027's daily.
        assert_eq!(clean_seed(&json!(3_003_944_041_i64)), Some(3_003_944_041));
        assert_eq!(clean_seed(&json!(4_294_967_296_i64)), None);
    }
}
