-- Fastest finishes on built levels, one per claimed name per level (their
-- best). A level is its code, so the same rows share one board.
CREATE TABLE level_times (
    code TEXT NOT NULL,
    account TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
    ms INTEGER NOT NULL,
    at INTEGER NOT NULL,
    PRIMARY KEY (code, account)
);
CREATE INDEX level_times_board ON level_times (code, ms);
