//! The JSON RPC methods (`POST /rpc/{method}`). There are no accounts: a
//! name lives in the browser, and rooms are a link or a six-digit code.

use anyhow::Result;
use serde::Deserialize;
use serde_json::{json, Value};

use crate::app::App;
use crate::scores;
use crate::util::{clean_name, oops};

#[derive(Deserialize)]
struct NameIn {
    name: String,
}

#[derive(Deserialize)]
struct HereIn {
    sid: String,
}

#[derive(Deserialize)]
struct CodeIn {
    code: String,
}

#[derive(Deserialize)]
struct ScoreIn {
    name: String,
    score: i64,
    /// The daily challenge's date (YYYY-MM-DD), for a daily run.
    #[serde(default)]
    daily: Option<String>,
}

#[derive(Deserialize, Default)]
struct ScoresIn {
    #[serde(default)]
    daily: Option<String>,
}

/// A daily challenge date: YYYY-MM-DD, within a couple of days of ours
/// (people are in every time zone).
fn daily_mode(date: &str) -> Result<String> {
    let d = chrono::NaiveDate::parse_from_str(date, "%Y-%m-%d").map_err(|_| oops("That's not a day."))?;
    let today = chrono::Utc::now().date_naive();
    if (d - today).num_days().abs() > 2 {
        return Err(oops("That daily challenge is over."));
    }
    Ok(format!("daily:{d}"))
}

fn parse<T: serde::de::DeserializeOwned>(body: &Value) -> Result<T> {
    serde_json::from_value(body.clone()).map_err(|_| oops("That request didn't make sense."))
}

pub async fn dispatch(app: &App, method: &str, body: &Value) -> Result<Value> {
    match method {
        "createRoom" => Ok(json!({"id": app.hub.open_new()})),
        // A page checking in: how many hoppers and rooms are live.
        "here" => {
            let b: HereIn = parse(body)?;
            Ok(json!({"players": app.presence.here(&b.sid), "rooms": app.hub.live()}))
        }
        // A typed join code: the room's id, if it's open.
        "findRoom" => {
            let b: CodeIn = parse(body)?;
            match app.hub.find(&b.code) {
                Some(id) => Ok(json!({"id": id})),
                None => Err(oops("No room with that code. Check the numbers?")),
            }
        }
        // What a name will show as, so the page can say so straight away.
        "cleanName" => {
            let b: NameIn = parse(body)?;
            Ok(json!({"name": clean_name(&b.name)}))
        }
        "scores" => {
            let b: ScoresIn = parse(body).unwrap_or_default();
            let mode = b.daily.as_deref().map(daily_mode).transpose()?;
            Ok(json!({"top": scores::top(&app.db.read(), 10, mode.as_deref())?}))
        }
        // A solo run (played on the page, maybe offline, sent when online).
        "submitScore" => {
            let b: ScoreIn = parse(body)?;
            let mode = match b.daily.as_deref().filter(|d| !d.is_empty()) {
                Some(d) => daily_mode(d)?,
                None => "solo".into(),
            };
            scores::record(&app.db.write(), &b.name, b.score, &mode, None)?;
            Ok(json!({"top": scores::top(&app.db.read(), 10, None)?}))
        }
        _ => Err(oops(format!("No such method: {method}"))),
    }
}
