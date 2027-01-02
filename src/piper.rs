//! Video calls between a party room's hoppers, or between someone on a solo
//! run and the friends watching, by Piper
//! (github.com/danbruder/piper, docs/embedding.md). The page shows the call
//! with Piper's `embed.js`; all we do is sign a ticket for each person we'd
//! let in who wants in. Piper has the same key, so the servers never talk.

use base64::{engine::general_purpose::URL_SAFE_NO_PAD, Engine};
use hmac::{Hmac, Mac};
use serde_json::json;
use sha2::Sha256;

/// What Piper calls us: its setting for us is `EMBED_JUMPY`.
const APP: &str = "jumpy";
/// Tickets are used at once.
const TTL_SECS: i64 = 60;

#[derive(Clone)]
pub struct Piper {
    /// Where Piper is, like `https://piper.example`.
    pub url: String,
    pub key: String,
}

impl Piper {
    fn sign(&self, text: &str) -> Vec<u8> {
        let mut mac = Hmac::<Sha256>::new_from_slice(self.key.as_bytes()).expect("hmac takes any key");
        mac.update(text.as_bytes());
        mac.finalize().into_bytes().to_vec()
    }

    /// The call around this player's solo runs. Made from their key, which may
    /// have letters Piper doesn't take in an id.
    pub fn solo_call(&self, key: &str) -> String {
        format!("solo-{}", URL_SAFE_NO_PAD.encode(&self.sign(&format!("solo {key}"))[..12]))
    }

    /// `pid` is what holds a browser's seat, so the others in the call, who
    /// see each other's ids, get something made from it instead.
    pub fn ticket(&self, room: &str, pid: &str, name: &str) -> String {
        let b64 = |b: &[u8]| URL_SAFE_NO_PAD.encode(b);
        let exp = crate::db::now_ms() / 1000 + TTL_SECS;
        let sub = b64(&self.sign(&format!("hopper {room} {pid}"))[..12]);
        let claims = json!({ "iss": APP, "room": room, "sub": sub, "name": name, "exp": exp });
        let body = format!("{}.{}", b64(br#"{"alg":"HS256","typ":"JWT"}"#), b64(claims.to_string().as_bytes()));
        format!("{body}.{}", b64(&self.sign(&body)))
    }
}
