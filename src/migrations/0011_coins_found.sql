-- How many of each coin a claimed name has ever grabbed: gold (1),
-- purple (5) and rainbow diamond (20). Only ever goes up.
ALTER TABLE accounts ADD COLUMN found_gold INTEGER NOT NULL DEFAULT 0;
ALTER TABLE accounts ADD COLUMN found_purple INTEGER NOT NULL DEFAULT 0;
ALTER TABLE accounts ADD COLUMN found_rainbow INTEGER NOT NULL DEFAULT 0;
