//! Who's around right now: every open page checks in every so often with a
//! random per-tab id, and anyone heard from lately counts as online.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::db::now_ms;

/// How long after its last check-in a tab still counts.
const FRESH_MS: i64 = 45_000;

/// When a tab last checked in, and the account it's signed into.
type Seen = (i64, Option<String>);

#[derive(Clone, Default)]
pub struct Presence {
    /// Tab id: when it last checked in, and whose account it's signed into.
    seen: Arc<Mutex<HashMap<String, Seen>>>,
}

impl Presence {
    /// Note this tab as here, and say how many tabs are.
    pub fn here(&self, sid: &str, account: Option<String>) -> usize {
        let now = now_ms();
        let mut seen = self.seen.lock().unwrap();
        seen.retain(|_, (t, _)| now - *t < FRESH_MS);
        if (8..=40).contains(&sid.len()) && sid.bytes().all(|b| b.is_ascii_alphanumeric()) {
            seen.insert(sid.to_string(), (now, account));
        }
        seen.len()
    }

    /// Whether an account has a tab open right now.
    pub fn online(&self, key: &str) -> bool {
        let now = now_ms();
        self.seen.lock().unwrap().values().any(|(t, a)| now - *t < FRESH_MS && a.as_deref() == Some(key))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_each_tab_once() {
        let p = Presence::default();
        assert_eq!(p.here("aaaaaaaaaa", None), 1);
        assert_eq!(p.here("aaaaaaaaaa", None), 1);
        assert_eq!(p.here("bbbbbbbbbb", Some("dan".into())), 2);
        assert_eq!(p.here("bad id!", None), 2);
        assert!(p.online("dan"));
        assert!(!p.online("ann"));
    }
}
