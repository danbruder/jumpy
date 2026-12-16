-- Daily challenge boards and daily wins look runs up by mode.
CREATE INDEX IF NOT EXISTS scores_mode ON scores(mode, account, score);
