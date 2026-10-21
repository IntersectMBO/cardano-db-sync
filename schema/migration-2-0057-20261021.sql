-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose transaction
-- body is still changing; see the note at the top of doc/schema.md. This table may be
-- amended or dropped by a later migration.

-- Dijkstra direct deposits. A Dijkstra transaction body can pay lovelace straight into
-- an account (a staking credential) without producing an output, which is the mirror of
-- a withdrawal. Both top-level transactions and nested sub-transactions can carry them,
-- and because a sub-transaction is stored as its own tx row, its deposits are attributed
-- to that row rather than to the enclosing transaction. Empty on every network that has
-- not forked to Dijkstra.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 57 THEN
    EXECUTE 'CREATE TABLE "direct_deposit"("id" SERIAL8 PRIMARY KEY UNIQUE,"addr_id" INT8 NOT NULL,"amount" lovelace NOT NULL,"tx_id" INT8 NOT NULL)' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
