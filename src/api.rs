//! The JSON RPC methods (`POST /rpc/{method}`). There are no accounts: a
//! name lives in the browser, and rooms are just links.

use anyhow::Result;
use serde::Deserialize;
use serde_json::{json, Value};

use crate::app::App;
use crate::scores;
use crate::util::{clean_name, oops, token};

#[derive(Deserialize)]
struct NameIn {
    name: String,
}

#[derive(Deserialize)]
struct ScoreIn {
    name: String,
    score: i64,
}

fn parse<T: serde::de::DeserializeOwned>(body: &Value) -> Result<T> {
    serde_json::from_value(body.clone()).map_err(|_| oops("That request didn't make sense."))
}

pub async fn dispatch(app: &App, method: &str, body: &Value) -> Result<Value> {
    match method {
        "createRoom" => Ok(json!({"id": token(6)})),
        // What a name will show as, so the page can say so straight away.
        "cleanName" => {
            let b: NameIn = parse(body)?;
            Ok(json!({"name": clean_name(&b.name)}))
        }
        "scores" => Ok(json!({"top": scores::top(&app.db.read(), 10)?})),
        // A solo run (played on the page, maybe offline, sent when online).
        "submitScore" => {
            let b: ScoreIn = parse(body)?;
            scores::record(&app.db.write(), &b.name, b.score, "solo", None)?;
            Ok(json!({"top": scores::top(&app.db.read(), 10)?}))
        }
        _ => Err(oops(format!("No such method: {method}"))),
    }
}
