//! Keeping one person (or one script) from overrunning the game: how fast
//! each IP may do things, how many sockets it may hold, and how fast a
//! socket may talk. Everything lives in memory and resets on deploy.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use axum::http::HeaderMap;

/// A rule: up to `burst` at once, refilling to `burst` over `per`.
#[derive(Clone, Copy, Debug)]
pub struct Rule {
    pub burst: f64,
    pub per: Duration,
}

impl Rule {
    pub const fn new(burst: u32, per_secs: u64) -> Rule {
        Rule { burst: burst as f64, per: Duration::from_secs(per_secs) }
    }
}

/// Logging in, per IP.
pub const LOGIN_IP: Rule = Rule::new(20, 600);
/// Wrong passwords for one name, from anywhere.
pub const LOGIN_NAME: Rule = Rule::new(10, 900);
/// Claiming names, per IP.
pub const CLAIM: Rule = Rule::new(10, 3600);
/// Looking up typed room codes, per IP.
pub const FIND_ROOM: Rule = Rule::new(20, 300);
/// Making rooms (or opening a room link nobody is in), per IP.
pub const NEW_ROOM: Rule = Rule::new(30, 600);
/// Sending feedback, per IP.
pub const FEEDBACK: Rule = Rule::new(6, 3600);
/// Voting on ideas, per claimed name.
/// Inviting friends to your room: plenty for a party, not enough to spam.
pub const INVITE: Rule = Rule::new(20, 300);
pub const VOTE: Rule = Rule::new(60, 60);
/// Every RPC call, per IP. Search-as-you-type and an offline score queue
/// are the busiest honest callers.
pub const RPC: Rule = Rule::new(300, 60);
/// Opening websockets, per IP.
pub const SOCKETS: Rule = Rule::new(120, 60);
/// Most sockets one IP may hold open at once (a school shares one IP).
pub const SOCKETS_OPEN: usize = 80;
/// Messages one socket may send: hops come a few a second.
pub const SOCKET_MSGS: Rule = Rule::new(40, 2);
/// The largest websocket message we accept. Ours are well under 1 KB.
pub const MAX_MESSAGE: usize = 8 * 1024;

#[derive(Clone, Copy)]
struct Bucket {
    tokens: f64,
    at: Instant,
}

impl Bucket {
    fn full(rule: Rule) -> Bucket {
        Bucket { tokens: rule.burst, at: Instant::now() }
    }

    fn take(&mut self, rule: Rule) -> bool {
        let now = Instant::now();
        let refill = now.duration_since(self.at).as_secs_f64() / rule.per.as_secs_f64() * rule.burst;
        self.tokens = (self.tokens + refill).min(rule.burst);
        self.at = now;
        if self.tokens >= 1.0 {
            self.tokens -= 1.0;
            true
        } else {
            false
        }
    }

    fn is_full(&self, rule: Rule) -> bool {
        self.tokens + self.at.elapsed().as_secs_f64() / rule.per.as_secs_f64() * rule.burst >= rule.burst
    }
}

/// One socket's own allowance (no locking: the socket's task owns it).
pub struct SocketBudget(Bucket);

impl Default for SocketBudget {
    fn default() -> SocketBudget {
        SocketBudget::new()
    }
}

impl SocketBudget {
    pub fn new() -> SocketBudget {
        SocketBudget(Bucket::full(SOCKET_MSGS))
    }

    /// Whether this message may be handled (otherwise it's dropped).
    pub fn take(&mut self) -> bool {
        self.0.take(SOCKET_MSGS)
    }
}

/// (what, who) to that rule's bucket.
type Buckets = HashMap<(&'static str, String), (Rule, Bucket)>;

#[derive(Clone, Default)]
pub struct Limits {
    buckets: Arc<Mutex<Buckets>>,
    open: Arc<Mutex<HashMap<String, usize>>>,
}

impl Limits {
    /// Spend one of `rule` for `key` under `what`. False means slow down.
    pub fn take(&self, what: &'static str, key: &str, rule: Rule) -> bool {
        let mut b = self.buckets.lock().unwrap();
        let (_, bucket) = b.entry((what, key.to_string())).or_insert((rule, Bucket::full(rule)));
        bucket.take(rule)
    }

    /// Whether `key` still has any of `rule` left, without spending it.
    pub fn has(&self, what: &'static str, key: &str, rule: Rule) -> bool {
        let mut b = self.buckets.lock().unwrap();
        match b.get_mut(&(what, key.to_string())) {
            None => true,
            Some((_, bucket)) => {
                let mut probe = *bucket;
                probe.take(rule)
            }
        }
    }

    /// A socket opened from `ip`. None when that IP has too many open or
    /// is opening them too fast; otherwise a guard that counts it until
    /// dropped.
    pub fn open_socket(&self, ip: &str) -> Option<SocketGuard> {
        if !self.take("socket", ip, SOCKETS) {
            return None;
        }
        let mut open = self.open.lock().unwrap();
        let n = open.entry(ip.to_string()).or_default();
        if *n >= SOCKETS_OPEN {
            return None;
        }
        *n += 1;
        Some(SocketGuard { limits: self.clone(), ip: ip.to_string() })
    }

    /// Forget buckets that have refilled: they'd act the same as new ones.
    pub fn sweep(&self) {
        self.buckets.lock().unwrap().retain(|_, (rule, bucket)| !bucket.is_full(*rule));
    }
}

pub struct SocketGuard {
    limits: Limits,
    ip: String,
}

impl Drop for SocketGuard {
    fn drop(&mut self) {
        let mut open = self.limits.open.lock().unwrap();
        if let Some(n) = open.get_mut(&self.ip) {
            *n -= 1;
            if *n == 0 {
                open.remove(&self.ip);
            }
        }
    }
}

/// Who's asking. Caddy (litehouse's proxy) puts the address it saw last in
/// `X-Forwarded-For`, and only that last one can't be made up by the
/// caller. Behind Cloudflare, set `CLIENT_IP_HEADER=cf-connecting-ip` so
/// every visitor isn't counted as one of Cloudflare's few addresses.
pub fn client_ip(headers: &HeaderMap) -> String {
    static HEADER: std::sync::OnceLock<Option<String>> = std::sync::OnceLock::new();
    let custom = HEADER.get_or_init(|| std::env::var("CLIENT_IP_HEADER").ok().map(|h| h.trim().to_lowercase()).filter(|h| !h.is_empty()));
    if let Some(h) = custom {
        if let Some(v) = headers.get(h.as_str()).and_then(|v| v.to_str().ok()) {
            return v.trim().to_string();
        }
    }
    headers
        .get("x-forwarded-for")
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.rsplit(',').next())
        .map(|v| v.trim().to_string())
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "direct".into())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn buckets_run_out_and_sockets_are_counted() {
        let l = Limits::default();
        let rule = Rule::new(3, 3600);
        assert!((0..3).all(|_| l.take("t", "a", rule)));
        assert!(!l.take("t", "a", rule));
        assert!(!l.has("t", "a", rule));
        assert!(l.take("t", "b", rule), "other keys are separate");
        let guards: Vec<_> = (0..SOCKETS_OPEN).map(|_| l.open_socket("ip").unwrap()).collect();
        assert!(l.open.lock().unwrap()["ip"] == SOCKETS_OPEN);
        drop(guards);
        assert!(l.open.lock().unwrap().get("ip").is_none());
    }

    #[test]
    fn the_last_forwarded_address_counts() {
        let mut h = HeaderMap::new();
        assert_eq!(client_ip(&h), "direct");
        h.insert("x-forwarded-for", "6.6.6.6, 1.2.3.4".parse().unwrap());
        assert_eq!(client_ip(&h), "1.2.3.4");
    }
}
