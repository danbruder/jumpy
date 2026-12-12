-- Up and down votes on feedback, one per claimed name per note. vote is 1
-- (up) or -1 (down); taking a vote back deletes the row.
CREATE TABLE feedback_votes (
    feedback INTEGER NOT NULL REFERENCES feedback(id) ON DELETE CASCADE,
    account TEXT NOT NULL REFERENCES accounts(key) ON DELETE CASCADE,
    vote INTEGER NOT NULL,
    created_at TEXT NOT NULL,
    PRIMARY KEY (feedback, account)
);
