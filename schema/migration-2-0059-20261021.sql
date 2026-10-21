-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era; see the note at the
-- top of doc/schema.md. This column may be amended or dropped by a later migration.

-- The Leios BLS verification key a stake pool registration declares. Dijkstra adds an
-- optional BLS key to the pool registration certificate, together with a proof of
-- possession that the ledger validates; the key is what seats the pool on the Leios
-- voting committee, so it is the half worth keeping. NULL for every registration that
-- declares no key, which is all of them before the Dijkstra era.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 59 THEN
    EXECUTE 'ALTER TABLE "pool_update" ADD COLUMN "bls_key" BYTEA NULL' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
