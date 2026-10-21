-- EXPERIMENTAL (Dijkstra): indexes for the provisional tx_guard and tx_required_guard
-- tables; see the note at the top of doc/schema.md.

CREATE INDEX IF NOT EXISTS idx_tx_guard_tx_id ON tx_guard(tx_id) ;
CREATE INDEX IF NOT EXISTS idx_tx_guard_credential ON tx_guard(credential) ;
CREATE INDEX IF NOT EXISTS idx_tx_required_guard_tx_id ON tx_required_guard(tx_id) ;
CREATE INDEX IF NOT EXISTS idx_tx_required_guard_credential ON tx_required_guard(credential) ;
