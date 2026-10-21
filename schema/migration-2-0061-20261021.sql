-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose transaction
-- body is still changing; see the note at the top of doc/schema.md. This table may be
-- amended or dropped by a later migration.

-- Dijkstra account balance assertions. A transaction body can require that an account's
-- balance fall in an interval, and is only valid if it does. The `starting` column tells
-- the two assertion sets apart: a body's 'accountBalanceIntervals' (starting = false) are
-- checked against the account as that body is applied, while a top-level body's
-- 'startingAccountBalanceIntervals' (starting = true) are checked against the account as
-- it stood before the whole transaction. A nested sub-transaction carries the first set
-- only, attributed to its own tx row. Empty on every network that has not forked to
-- Dijkstra.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 61 THEN
    EXECUTE 'CREATE TABLE "tx_account_balance_interval"("id" SERIAL8 PRIMARY KEY UNIQUE,"tx_id" INT8 NOT NULL,"addr_id" INT8 NOT NULL,"starting" BOOLEAN NOT NULL,"lower_bound" lovelace NULL,"upper_bound" lovelace NULL,"exact_value" lovelace NULL)' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
