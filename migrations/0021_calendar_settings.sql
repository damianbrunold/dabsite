-- Calendar settings (single user): what the views show besides the
-- user's own entries. Keys used by (dabsite calendar):
--   church   '1' to show the church year (Sundays, feasts, weeks)
--   psalter  '1' to show the week of the psalter (Psalterwoche)
--   saints   '0'..'3': none, general Roman calendar, plus the German-
--            speaking region, plus Switzerland and the diocese of Chur
-- Missing keys take the defaults in the code.
CREATE TABLE calendar_settings (
    key   text PRIMARY KEY,
    value text NOT NULL
);
