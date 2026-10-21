-- EXPERIMENTAL (Dijkstra): index for the provisional leios_cert table; see the note at the
-- top of doc/schema.md.

CREATE INDEX IF NOT EXISTS idx_leios_cert_block_id ON leios_cert(block_id) ;
