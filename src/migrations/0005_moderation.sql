-- Moderation: who's new and where from (coarsely), and bans.
-- ban: 0 none, 1 shadow (plays alone; nobody else sees them), 2 hard (off).
-- net: a salted hash of the IP (its /64 for IPv6), never the IP itself.
-- country: a two-letter code. arrival: how they first came (JSON).
ALTER TABLE accounts ADD COLUMN ban INTEGER NOT NULL DEFAULT 0;
ALTER TABLE accounts ADD COLUMN country TEXT NOT NULL DEFAULT '';
ALTER TABLE accounts ADD COLUMN net TEXT NOT NULL DEFAULT '';
ALTER TABLE accounts ADD COLUMN arrival TEXT NOT NULL DEFAULT '';
ALTER TABLE accounts ADD COLUMN seen_at TEXT;
ALTER TABLE accounts ADD COLUMN seen_country TEXT NOT NULL DEFAULT '';
ALTER TABLE accounts ADD COLUMN seen_net TEXT NOT NULL DEFAULT '';
CREATE INDEX accounts_created ON accounts(created_at);
CREATE INDEX friends_created ON friends(created_at);

CREATE TABLE net_bans (
  net TEXT PRIMARY KEY,
  ban INTEGER NOT NULL,
  note TEXT NOT NULL DEFAULT '',
  created_at TEXT NOT NULL
);

CREATE TABLE settings (
  key TEXT PRIMARY KEY,
  value TEXT NOT NULL
);
