-- Diary: one entry per calendar day. The day is the key; the body is
-- plain text (quick additions append a "HH:MM" line and the text).
-- Imported from and exported to text files of the form
--
--     DD.MM.YYYY
--
--     body ...
--
-- See (dabsite diary).
CREATE TABLE diary_entries (
    day        date PRIMARY KEY,
    body       text NOT NULL DEFAULT '',
    created_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now()
);

CREATE OR REPLACE FUNCTION diary_touch_updated()
RETURNS trigger AS $$
BEGIN
    NEW.updated_at = now();
    RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER diary_touch_updated_trg
BEFORE UPDATE ON diary_entries
FOR EACH ROW EXECUTE FUNCTION diary_touch_updated();
