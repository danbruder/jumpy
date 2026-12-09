-- The worlds a player has picked (a JSON list of zone ids); '' until they pick.
ALTER TABLE accounts ADD COLUMN zones TEXT NOT NULL DEFAULT '';
