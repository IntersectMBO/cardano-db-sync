-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose protocol
-- parameters are still changing; see the note at the top of doc/schema.md. These columns
-- may be amended or dropped by a later migration.

-- Leios visibility on the block table. has_leios_cert is true for a Dijkstra block whose
-- body carries a Leios certificate, which is what makes it a certifying block. False for
-- every pre-Dijkstra block, and for a Dijkstra block that certifies nothing.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 55 THEN
    EXECUTE 'ALTER TABLE "block" ADD COLUMN "has_leios_cert" BOOLEAN NOT NULL DEFAULT FALSE' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
