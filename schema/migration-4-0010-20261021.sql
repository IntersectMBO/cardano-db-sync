-- EXPERIMENTAL (Dijkstra): indexes for the provisional direct_deposit table; see the note
-- at the top of doc/schema.md.

CREATE INDEX IF NOT EXISTS idx_direct_deposit_tx_id ON direct_deposit(tx_id) ;
CREATE INDEX IF NOT EXISTS idx_direct_deposit_addr_id ON direct_deposit(addr_id) ;
