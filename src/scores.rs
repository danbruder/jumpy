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

/// The daily challenge's day: the date in US Eastern time, so the whole
/// world rolls over together at midnight Eastern (EST in winter, EDT in
/// summer: daylight time runs from 2am on the second Sunday of March to
/// 2am on the first Sunday of November).
pub fn daily_today() -> chrono::NaiveDate {
    eastern_date(chrono::Utc::now().naive_utc())
}

/// The US Eastern date at this UTC time.
pub fn eastern_date(utc: chrono::NaiveDateTime) -> chrono::NaiveDate {
    use chrono::{Datelike, Duration, NaiveDate, Weekday};
    let year = utc.date().year();
    let sunday = |month: u32, nth: u8| NaiveDate::from_weekday_of_month_opt(year, month, Weekday::Sun, nth).expect("a Sunday");
    // 2am EST = 7:00 UTC; 2am EDT = 6:00 UTC.
    let dst_start = sunday(3, 2).and_hms_opt(7, 0, 0).expect("a time");
    let dst_end = sunday(11, 1).and_hms_opt(6, 0, 0).expect("a time");
    let offset = if utc >= dst_start && utc < dst_end { 4 } else { 5 };
    (utc - Duration::hours(offset)).date()
}

/// How many daily challenges each claimed name has won: a day's winner is
/// whoever topped that day's board (best run, earliest on a tie, the same
/// order the board shows) once the day is over. Days before `today` only.
pub fn daily_wins(conn: &Connection, today: chrono::NaiveDate) -> Result<std::collections::HashMap<String, i64>> {
    let mut st = conn.prepare(
        "WITH best AS (
           SELECT s.mode, s.account, max(s.score) AS b, min(s.id) AS first FROM scores s JOIN accounts acc ON acc.key = s.account
           WHERE s.mode LIKE 'daily:%' AND s.mode < ?1 AND acc.ban = 0 GROUP BY s.mode, s.account),
         ranked AS (SELECT account, row_number() OVER (PARTITION BY mode ORDER BY b DESC, first) AS rn FROM best)
         SELECT account, count(*) FROM ranked WHERE rn = 1 GROUP BY account",
    )?;
    let rows = st.query_map([format!("daily:{today}")], |r| Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?)))?;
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

    #[test]
    fn daily_wins_go_to_the_top_of_each_finished_day() {
        let db = crate::db::Db::temp();
        let w = db.write();
        let wallet = || crate::accounts::Wallet { coins: 0, owned: &[], skin: "pip" };
        for n in ["Ada", "Bo"] {
            crate::accounts::claim(&w, n, "hopper123", wallet()).unwrap();
        }
        record(&w, "Ada", 30, "daily:2026-12-01", None, Some("ada")).unwrap();
        record(&w, "Bo", 20, "daily:2026-12-01", None, Some("bo")).unwrap();
        record(&w, "Bo", 50, "daily:2026-12-02", None, Some("bo")).unwrap();
        record(&w, "Ada", 50, "daily:2026-12-02", None, Some("ada")).unwrap();
        record(&w, "Ada", 10, "daily:2026-12-03", None, Some("ada")).unwrap();
        record(&w, "Bo", 99, "solo", None, Some("bo")).unwrap();
        let day = |d: &str| chrono::NaiveDate::parse_from_str(d, "%Y-%m-%d").unwrap();
        let wins = daily_wins(&w, day("2026-12-03")).unwrap();
        // Day 1 Ada; day 2 a tie, Bo got there first; day 3 isn't over.
        assert_eq!(wins.get("ada"), Some(&1));
        assert_eq!(wins.get("bo"), Some(&1));
        assert_eq!(daily_wins(&w, day("2026-12-04")).unwrap().get("ada"), Some(&2));
    }

    #[test]
    fn the_daily_day_is_us_eastern() {
        let at = |s: &str| chrono::NaiveDateTime::parse_from_str(s, "%Y-%m-%d %H:%M").unwrap();
        let day = |s: &str| eastern_date(at(s)).to_string();
        // Winter (EST, UTC-5): midnight Eastern is 5:00 UTC.
        assert_eq!(day("2026-12-16 04:59"), "2026-12-15");
        assert_eq!(day("2026-12-16 05:00"), "2026-12-16");
        // Summer (EDT, UTC-4): midnight Eastern is 4:00 UTC.
        assert_eq!(day("2026-07-04 03:59"), "2026-07-03");
        assert_eq!(day("2026-07-04 04:00"), "2026-07-04");
        // Around the switches (2026: Mar 8 and Nov 1).
        assert_eq!(day("2026-03-08 04:59"), "2026-03-07");
        assert_eq!(day("2026-03-09 04:00"), "2026-03-09");
        assert_eq!(day("2026-11-01 03:59"), "2026-10-31");
        assert_eq!(day("2026-11-02 04:59"), "2026-11-01");
        assert_eq!(day("2026-11-02 05:00"), "2026-11-02");
    }
}
