-- Levels a claimed name has built: the level's code (its world and rows,
-- which is all it takes to play it) and the name they gave it.
CREATE TABLE built_levels (
    account TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
    code TEXT NOT NULL,
    name TEXT NOT NULL,
    created_at INTEGER NOT NULL,
    PRIMARY KEY (account, code)
);
