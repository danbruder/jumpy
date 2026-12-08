//! The high score board.

use anyhow::Result;
use rusqlite::{params, Connection};
use serde_json::{json, Value};

use crate::db::now;
use crate::util::clean_name;

/// Scores above this are not believable (rows crossed in one run).
pub const MAX_SCORE: i64 = 5000;

pub fn record(conn: &Connection, name: &str, score: i64, mode: &str, room: Option<&str>) -> Result<()> {
    if score <= 0 || score > MAX_SCORE {
        return Ok(());
    }
    conn.execute(
        "INSERT INTO scores (name, score, mode, room, created_at) VALUES (?1, ?2, ?3, ?4, ?5)",
        params![clean_name(name), score, mode, room, now()],
    )?;
    Ok(())
}

/// The best runs: each name's best once, highest first. With `mode`, only
/// runs of that mode (a day's challenge is mode `daily:YYYY-MM-DD`).
pub fn top(conn: &Connection, limit: i64, mode: Option<&str>) -> Result<Vec<Value>> {
    let mut st = conn.prepare(
        "SELECT name, max(score) AS best, mode FROM scores WHERE ?2 IS NULL OR mode = ?2 GROUP BY name ORDER BY best DESC, min(id) LIMIT ?1",
    )?;
    let rows = st.query_map(params![limit, mode], |r| Ok(json!({"name": clean_name(&r.get::<_, String>(0)?), "score": r.get::<_, i64>(1)?, "mode": r.get::<_, String>(2)?})))?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn best_per_name_and_no_silly_scores() {
        let db = crate::db::Db::temp();
        let w = db.write();
        record(&w, "Ada", 12, "solo", None).unwrap();
        record(&w, "Ada", 40, "party", Some("abc")).unwrap();
        record(&w, "Bo", 20, "solo", None).unwrap();
        record(&w, "Cy", 0, "solo", None).unwrap();
        record(&w, "Dee", 999_999, "solo", None).unwrap();
        let t = top(&db.read(), 10, None).unwrap();
        assert_eq!(t.len(), 2);
        assert_eq!(t[0]["name"], "Ada");
        assert_eq!(t[0]["score"], 40);
        assert_eq!(t[1]["name"], "Bo");
        record(&w, "Eve", 9, "daily:2026-12-08", None).unwrap();
        let d = top(&db.read(), 10, Some("daily:2026-12-08")).unwrap();
        assert_eq!(d.len(), 1);
        assert_eq!(d[0]["name"], "Eve");
    }
}
