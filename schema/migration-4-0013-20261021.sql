-- EXPERIMENTAL (Dijkstra): indexes for the provisional tx_account_balance_interval
-- table; see the note at the top of doc/schema.md.

CREATE INDEX IF NOT EXISTS idx_tx_account_balance_interval_tx_id ON tx_account_balance_interval(tx_id) ;
CREATE INDEX IF NOT EXISTS idx_tx_account_balance_interval_addr_id ON tx_account_balance_interval(addr_id) ;
