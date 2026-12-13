-- Login sessions carry the generation they were issued in; "Überall
-- abmelden" increments it, which ends every session issued before
-- (on all devices). One row.
CREATE TABLE auth_state (
    id          integer PRIMARY KEY CHECK (id = 1),
    generation  integer NOT NULL DEFAULT 0
);
INSERT INTO auth_state (id, generation) VALUES (1, 0);
