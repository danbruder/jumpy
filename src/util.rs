/// An error meant for the person: sent back as a 400 with this text.
#[derive(Debug)]
pub struct UserError(pub String);

impl std::fmt::Display for UserError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for UserError {}

pub fn oops(msg: impl Into<String>) -> anyhow::Error {
    UserError(msg.into()).into()
}

/// Letters and digits that can't be misread (no 0/O, 1/l/I).
const ALPHABET: &[u8] = b"23456789abcdefghjkmnpqrstuvwxyz";

/// A random string of `n` characters from `ALPHABET`.
pub fn token(n: usize) -> String {
    let mut bytes = vec![0u8; n];
    getrandom::fill(&mut bytes).expect("random bytes");
    bytes.iter().map(|b| ALPHABET[*b as usize % ALPHABET.len()] as char).collect()
}

pub fn random_u32() -> u32 {
    let mut b = [0u8; 4];
    getrandom::fill(&mut b).expect("random bytes");
    u32::from_le_bytes(b)
}

/// A display name: trimmed, single-spaced, at most 16 characters.
pub fn clean_name(raw: &str) -> String {
    let name: String = raw.split_whitespace().collect::<Vec<_>>().join(" ").chars().filter(|c| !c.is_control()).take(16).collect();
    if name.is_empty() {
        "Hopper".into()
    } else {
        name
    }
}
