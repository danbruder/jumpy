-- Levels a claimed name has starred: a world seed and the worlds it went
-- through, so it plays the same again.
CREATE TABLE favorites (
    account TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
    seed INTEGER NOT NULL,
    zones TEXT NOT NULL,
    created_at INTEGER NOT NULL,
    PRIMARY KEY (account, seed, zones)
);
