//! Who's around right now. Every open page keeps a "live" socket; while it's
//! open, that tab counts as online (signed into an account, or a guest).
//!
//! The pulse ticks whenever something the home screen shows may have
//! changed: someone came or went, a room filled or emptied, a friend request,
//! a new score. Each live socket wakes on it and sends its page a fresh view.

use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex};

use tokio::sync::watch;

/// Ticks when anything live might have changed.
#[derive(Clone)]
pub struct Pulse(Arc<watch::Sender<u64>>);

impl Default for Pulse {
    fn default() -> Pulse {
        Pulse(Arc::new(watch::channel(0).0))
    }
}

impl Pulse {
    pub fn bump(&self) {
        self.0.send_modify(|n| *n = n.wrapping_add(1));
    }

    pub fn subscribe(&self) -> watch::Receiver<u64> {
        self.0.subscribe()
    }
}

#[derive(Default)]
struct Tabs {
    next: u64,
    /// Open tab: the account it's signed into, if any.
    open: HashMap<u64, Option<String>>,
}

#[derive(Clone, Default)]
pub struct Presence {
    tabs: Arc<Mutex<Tabs>>,
    pub pulse: Pulse,
}

impl Presence {
    /// A tab opened its live socket. Returns its id, for `sign_in`/`leave`.
    pub fn arrive(&self) -> u64 {
        let mut t = self.tabs.lock().unwrap();
        t.next += 1;
        let id = t.next;
        t.open.insert(id, None);
        drop(t);
        self.pulse.bump();
        id
    }

    /// The tab is now signed into this account (or none).
    pub fn sign_in(&self, id: u64, account: Option<String>) {
        let mut t = self.tabs.lock().unwrap();
        if let Some(a) = t.open.get_mut(&id) {
            if *a != account {
                *a = account;
                drop(t);
                self.pulse.bump();
            }
        }
    }

    pub fn leave(&self, id: u64) {
        self.tabs.lock().unwrap().open.remove(&id);
        self.pulse.bump();
    }

    /// How many tabs have the game open.
    pub fn count(&self) -> usize {
        self.tabs.lock().unwrap().open.len()
    }

    /// Whether an account has a tab open right now.
    pub fn online(&self, key: &str) -> bool {
        self.tabs.lock().unwrap().open.values().any(|a| a.as_deref() == Some(key))
    }

    /// Every account with a tab open.
    pub fn online_keys(&self) -> HashSet<String> {
        self.tabs.lock().unwrap().open.values().flatten().cloned().collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tabs_come_and_go() {
        let p = Presence::default();
        let mut rx = p.pulse.subscribe();
        let a = p.arrive();
        let b = p.arrive();
        assert_eq!(p.count(), 2);
        p.sign_in(b, Some("dan".into()));
        assert!(p.online("dan"));
        assert!(!p.online("ann"));
        assert!(rx.has_changed().unwrap());
        rx.borrow_and_update();
        p.leave(b);
        assert!(rx.has_changed().unwrap(), "leaving wakes the live sockets");
        assert!(!p.online("dan"));
        p.leave(a);
        assert_eq!(p.count(), 0);
    }
}
