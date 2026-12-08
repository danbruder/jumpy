//! Who's around right now: every open page checks in every so often with a
//! random per-tab id, and anyone heard from lately counts as online.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::db::now_ms;

/// How long after its last check-in a tab still counts.
const FRESH_MS: i64 = 45_000;

#[derive(Clone, Default)]
pub struct Presence {
    seen: Arc<Mutex<HashMap<String, i64>>>,
}

impl Presence {
    /// Note this tab as here, and say how many tabs are.
    pub fn here(&self, sid: &str) -> usize {
        let now = now_ms();
        let mut seen = self.seen.lock().unwrap();
        seen.retain(|_, t| now - *t < FRESH_MS);
        if (8..=40).contains(&sid.len()) && sid.bytes().all(|b| b.is_ascii_alphanumeric()) {
            seen.insert(sid.to_string(), now);
        }
        seen.len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_each_tab_once() {
        let p = Presence::default();
        assert_eq!(p.here("aaaaaaaaaa"), 1);
        assert_eq!(p.here("aaaaaaaaaa"), 1);
        assert_eq!(p.here("bbbbbbbbbb"), 2);
        assert_eq!(p.here("bad id!"), 2);
    }
}
