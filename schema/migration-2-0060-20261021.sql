-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose transaction
-- body is still changing; see the note at the top of doc/schema.md. These tables may be
-- amended or dropped by a later migration.

-- Dijkstra transaction guards. A Dijkstra transaction body gates itself behind a set of
-- credentials: tx_guard holds the ones the body supplies ('guards'), in the order they
-- appear, and tx_required_guard holds the ones the body requires of its enclosing
-- top-level transaction ('requiredTopLevelGuards'), with the datum supplied for each.
-- Both top-level transactions and nested sub-transactions carry both sets, and because a
-- sub-transaction is stored as its own tx row, its guards are attributed to that row
-- rather than to the enclosing transaction. Empty on every network that has not forked
-- to Dijkstra.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 60 THEN
    EXECUTE 'CREATE TABLE "tx_guard"("id" SERIAL8 PRIMARY KEY UNIQUE,"tx_id" INT8 NOT NULL,"index" word31type NOT NULL,"credential" hash28type NOT NULL,"has_script" BOOLEAN NOT NULL)' ;
    EXECUTE 'CREATE TABLE "tx_required_guard"("id" SERIAL8 PRIMARY KEY UNIQUE,"tx_id" INT8 NOT NULL,"credential" hash28type NOT NULL,"has_script" BOOLEAN NOT NULL,"data_id" INT8 NULL)' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
