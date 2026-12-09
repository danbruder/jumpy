//! The JSON RPC methods (`POST /rpc/{method}`). There are no accounts: a
//! name lives in the browser, and rooms are a link or a six-digit code.

use anyhow::Result;
use serde::Deserialize;
use serde_json::{json, Value};

use crate::accounts;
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
    #[serde(default)]
    token: String,
}

#[derive(Deserialize)]
struct TokenIn {
    #[serde(default)]
    token: String,
}

#[derive(Deserialize)]
struct WalletIn {
    #[serde(default)]
    coins: i64,
    #[serde(default)]
    owned: Vec<String>,
    #[serde(default)]
    skin: String,
}

#[derive(Deserialize)]
struct ClaimIn {
    name: String,
    password: String,
    #[serde(flatten)]
    wallet: WalletIn,
}

#[derive(Deserialize)]
struct LoginIn {
    name: String,
    password: String,
}

#[derive(Deserialize)]
struct SaveWalletIn {
    #[serde(default)]
    token: String,
    #[serde(flatten)]
    wallet: WalletIn,
}

#[derive(Deserialize)]
struct FriendIn {
    #[serde(default)]
    token: String,
    name: String,
}

#[derive(Deserialize)]
struct KnockStatusIn {
    #[serde(default)]
    token: String,
    room: String,
}

/// The signed-in account, or a "sign in" error.
fn signed_in(app: &App, token: &str) -> Result<accounts::Account> {
    accounts::by_token(&app.db.read(), token)?.ok_or_else(|| oops("Please sign in again."))
}

/// Mark the leaderboard names that have the game open right now.
fn with_online(app: &App, mut top: Vec<Value>) -> Vec<Value> {
    for row in top.iter_mut() {
        let key = accounts::key_of(row["name"].as_str().unwrap_or(""));
        row["online"] = json!(app.presence.online(&key));
    }
    top
}

fn wallet(w: &WalletIn) -> accounts::Wallet<'_> {
    accounts::Wallet { coins: w.coins, owned: &w.owned, skin: &w.skin }
}

#[derive(Deserialize)]
struct CodeIn {
    code: String,
}

#[derive(Deserialize)]
struct ScoreIn {
    #[serde(default)]
    token: String,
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
            let account = accounts::by_token(&app.db.read(), &b.token)?.map(|a| a.key);
            Ok(json!({"players": app.presence.here(&b.sid, account), "rooms": app.hub.live()}))
        }

        // ---- Claimed names.
        "claim" => {
            let b: ClaimIn = parse(body)?;
            let (acc, token) = accounts::claim(&app.db.write(), &b.name, &b.password, wallet(&b.wallet))?;
            Ok(json!({"token": token, "account": acc.json()}))
        }
        "login" => {
            let b: LoginIn = parse(body)?;
            let (acc, token) = accounts::login(&app.db.write(), &b.name, &b.password)?;
            Ok(json!({"token": token, "account": acc.json()}))
        }
        "logout" => {
            let b: TokenIn = parse(body)?;
            accounts::logout(&app.db.write(), &b.token)?;
            Ok(json!({}))
        }
        "me" => {
            let b: TokenIn = parse(body)?;
            Ok(json!({"account": signed_in(app, &b.token)?.json()}))
        }
        "saveWallet" => {
            let b: SaveWalletIn = parse(body)?;
            let acc = signed_in(app, &b.token)?;
            accounts::save_wallet(&app.db.write(), &acc.key, wallet(&b.wallet))?;
            Ok(json!({}))
        }

        // ---- Friends.
        "friends" => {
            let b: TokenIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let list = accounts::friends(&app.db.read(), &me.key)?;
            Ok(json!({"friends": list.iter().map(|f| {
                let friend = f.status == "friend";
                json!({
                    "name": f.name,
                    "status": f.status,
                    "online": friend && app.presence.online(&f.key),
                    "inRoom": friend && app.hub.where_is(&f.key).is_some(),
                })
            }).collect::<Vec<_>>()}))
        }
        "addFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let name = accounts::befriend(&app.db.write(), &me.key, &b.name)?;
            Ok(json!({"name": name}))
        }
        // Names to add as you type one.
        "searchNames" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            Ok(json!({"names": accounts::search(&app.db.read(), &me.key, &b.name, 8)?}))
        }
        "acceptFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            accounts::accept(&app.db.write(), &me.key, &b.name)?;
            Ok(json!({}))
        }
        "removeFriend" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            accounts::unfriend(&app.db.write(), &me.key, &b.name)?;
            Ok(json!({}))
        }
        // Ask a friend's room to let you in. The host says yes or no.
        "knock" => {
            let b: FriendIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            let them = accounts::key_of(&b.name);
            if !accounts::are_friends(&app.db.read(), &me.key, &them)? {
                return Err(oops("You can only join friends."));
            }
            let room = app.hub.where_is(&them).ok_or_else(|| oops("They're not in a room right now."))?;
            app.hub.knock(&room, &me.key, &me.name)?;
            Ok(json!({"room": room}))
        }
        "knockStatus" => {
            let b: KnockStatusIn = parse(body)?;
            let me = signed_in(app, &b.token)?;
            Ok(json!({"status": app.hub.knock_status(&b.room, &me.key)}))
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
            let name = clean_name(&b.name);
            Ok(json!({"name": name, "claimed": accounts::claimed(&app.db.read(), &name)?}))
        }
        "scores" => {
            let b: ScoresIn = parse(body).unwrap_or_default();
            let mode = b.daily.as_deref().map(daily_mode).transpose()?;
            Ok(json!({"top": with_online(app, scores::top(&app.db.read(), 10, mode.as_deref())?)}))
        }
        // A solo run (played on the page, maybe offline, sent when online).
        "submitScore" => {
            let b: ScoreIn = parse(body)?;
            let mode = match b.daily.as_deref().filter(|d| !d.is_empty()) {
                Some(d) => daily_mode(d)?,
                None => "solo".into(),
            };
            // Guests' runs don't count: the leaderboards are for claimed names.
            let Some(acc) = accounts::by_token(&app.db.read(), &b.token)? else {
                return Err(oops("Claim your name to get on the leaderboard."));
            };
            scores::record(&app.db.write(), &acc.name, b.score, &mode, None, Some(&acc.key))?;
            Ok(json!({"top": with_online(app, scores::top(&app.db.read(), 10, None)?)}))
        }
        _ => Err(oops(format!("No such method: {method}"))),
    }
}
