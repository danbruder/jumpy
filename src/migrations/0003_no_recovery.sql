-- Recovery codes are gone (people are told to remember their password);
-- clear any that were stored.
UPDATE accounts SET recovery_hash = '';
