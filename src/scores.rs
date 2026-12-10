//! The high score board.

use anyhow::Result;
use rusqlite::{params, Connection};
use serde_json::{json, Value};

use crate::db::now;
use crate::util::clean_name;

/// Scores above this are not believable (rows crossed in one run).
pub const MAX_SCORE: i64 = 5000;

/// Keep a run. Only runs with an `account` (a claimed name's key) make the
/// leaderboards; guests' runs are kept but not shown.
pub fn record(conn: &Connection, name: &str, score: i64, mode: &str, room: Option<&str>, account: Option<&str>) -> Result<()> {
    if score <= 0 || score > MAX_SCORE {
        return Ok(());
    }
    conn.execute(
        "INSERT INTO scores (name, score, mode, room, created_at, account) VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
        params![clean_name(name), score, mode, room, now(), account],
    )?;
    Ok(())
}

/// The best runs: each claimed name's best once, highest first. With
/// `mode`, only runs of that mode (a day's challenge is `daily:YYYY-MM-DD`).
pub fn top(conn: &Connection, limit: i64, mode: Option<&str>) -> Result<Vec<Value>> {
    page(conn, limit, 0, mode)
}

/// A page of the full board: `limit` names starting `offset` from the top.
pub fn page(conn: &Connection, limit: i64, offset: i64, mode: Option<&str>) -> Result<Vec<Value>> {
    let mut st = conn.prepare(
        "SELECT acc.name, max(s.score) AS best, s.mode FROM scores s JOIN accounts acc ON acc.key = s.account
         WHERE (?2 IS NULL OR s.mode = ?2) AND acc.ban = 0 GROUP BY s.account ORDER BY best DESC, min(s.id) LIMIT ?1 OFFSET ?3",
    )?;
    let rows = st.query_map(params![limit, mode, offset], |r| Ok(json!({"name": r.get::<_, String>(0)?, "score": r.get::<_, i64>(1)?, "mode": r.get::<_, String>(2)?})))?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// A claimed name's last `n` counted runs, oldest first, for the graph.
pub fn recent(conn: &Connection, account: &str, n: i64) -> Result<Vec<i64>> {
    let mut st = conn.prepare("SELECT score FROM (SELECT id, score FROM scores WHERE account = ?1 ORDER BY id DESC LIMIT ?2) ORDER BY id")?;
    let rows = st.query_map(params![account, n], |r| r.get(0))?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// A claimed name's record across every counted run: (best, runs, total).
/// The best matches what the leaderboard shows for them.
pub fn stats(conn: &Connection, account: &str) -> Result<(i64, i64, i64)> {
    Ok(conn.query_row(
        "SELECT coalesce(max(score), 0), count(*), coalesce(sum(score), 0) FROM scores WHERE account = ?1",
        [account],
        |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
    )?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn best_per_name_and_no_silly_scores() {
        let db = crate::db::Db::temp();
        let w = db.write();
        let wallet = || crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" };
        for n in ["Ada", "Bo", "Cy", "Dee", "Eve"] {
            crate::accounts::claim(&w, n, "hopper123", wallet()).unwrap();
        }
        record(&w, "Ada", 12, "solo", None, Some("ada")).unwrap();
        record(&w, "Ada", 40, "party", Some("abc"), Some("ada")).unwrap();
        record(&w, "Bo", 20, "solo", None, Some("bo")).unwrap();
        record(&w, "Cy", 0, "solo", None, Some("cy")).unwrap();
        record(&w, "Dee", 999_999, "solo", None, Some("dee")).unwrap();
        record(&w, "Guest", 99, "solo", None, None).unwrap();
        record(&w, "Fay", 3, "solo", None, None).unwrap();
        assert!(top(&w, 10, None).unwrap().iter().all(|r| r["name"] != "Fay"));
        crate::accounts::claim(&w, "fay", "hopper123", wallet()).unwrap();
        assert!(top(&w, 10, None).unwrap().iter().any(|r| r["name"] == "fay"), "old runs come with the claim");
        let t = top(&db.read(), 10, None).unwrap();
        assert_eq!(t.len(), 3);
        assert_eq!(t[0]["name"], "Ada");
        assert_eq!(t[0]["score"], 40);
        assert_eq!(t[1]["name"], "Bo");
        assert_eq!(page(&w, 1, 1, None).unwrap()[0]["name"], "Bo");
        assert!(page(&w, 10, 3, None).unwrap().is_empty());
        assert_eq!(stats(&w, "ada").unwrap(), (40, 2, 52));
        assert_eq!(stats(&w, "nobody").unwrap(), (0, 0, 0));
        assert_eq!(recent(&w, "ada", 1).unwrap(), vec![40]);
        assert_eq!(recent(&w, "ada", 9).unwrap(), vec![12, 40]);
        record(&w, "Eve", 9, "daily:2026-12-08", None, Some("eve")).unwrap();
        let d = top(&db.read(), 10, Some("daily:2026-12-08")).unwrap();
        assert_eq!(d.len(), 1);
        assert_eq!(d[0]["name"], "Eve");
    }
}
