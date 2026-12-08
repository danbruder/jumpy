-- Claimed names. `key` is the name folded for comparing (lowercase, single
-- spaces); `name` is how it shows. No email: a password, and a one-time
-- recovery code shown when the name is claimed.
CREATE TABLE accounts (
  key TEXT PRIMARY KEY,
  name TEXT NOT NULL,
  pass_hash TEXT NOT NULL,
  recovery_hash TEXT NOT NULL,
  coins INTEGER NOT NULL DEFAULT 0,
  owned TEXT NOT NULL DEFAULT '[]',
  skin TEXT NOT NULL DEFAULT 'pip',
  created_at TEXT NOT NULL
);

-- A signed-in browser.
CREATE TABLE sessions (
  token TEXT PRIMARY KEY,
  key TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
  created_at TEXT NOT NULL
);
CREATE INDEX sessions_key ON sessions(key);

-- Friends: `a` asked `b`; they're friends once `b` accepts.
CREATE TABLE friends (
  a TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
  b TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
  accepted INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL,
  PRIMARY KEY (a, b)
);
CREATE INDEX friends_b ON friends(b);

-- Leaderboards only count claimed names: the account behind a score.
ALTER TABLE scores ADD COLUMN account TEXT;
CREATE INDEX scores_account ON scores(account);
