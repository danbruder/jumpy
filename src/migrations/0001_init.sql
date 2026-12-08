-- Every finished run worth keeping: solo runs sent by the page, and party
-- runs recorded by the room when a player is out.
CREATE TABLE scores (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  score INTEGER NOT NULL,
  -- "solo" or "party"
  mode TEXT NOT NULL,
  room TEXT,
  created_at TEXT NOT NULL
);
CREATE INDEX scores_best ON scores(score DESC);
