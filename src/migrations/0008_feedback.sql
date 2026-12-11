-- Ideas, bug reports and other notes players send from the home page.
-- `account` is the claimed name's key (NULL for a guest; kept as text so a
-- deleted account's notes stay readable). Like everywhere else: a salted
-- network tag and a country, never an IP.
CREATE TABLE feedback (
    id INTEGER PRIMARY KEY,
    kind TEXT NOT NULL,
    message TEXT NOT NULL,
    name TEXT NOT NULL,
    account TEXT,
    country TEXT NOT NULL DEFAULT '',
    net TEXT NOT NULL DEFAULT '',
    created_at TEXT NOT NULL,
    done INTEGER NOT NULL DEFAULT 0
);
CREATE INDEX feedback_created ON feedback (created_at);
