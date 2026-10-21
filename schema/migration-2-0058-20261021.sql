-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era; see the note at the
-- top of doc/schema.md. This table may be amended or dropped by a later migration.

-- The Leios certificate carried by a Dijkstra block body. A block that carries one is a
-- certifying block, which is the same fact that block.has_leios_cert records as a flag.
-- The certificate itself is an aggregate BLS signature plus the bitfield naming which
-- committee seats contributed to it: ceil(leios_committee_size / 8) bytes, MSB-first,
-- with bit i set iff seat i signed. signer_count is that bitfield's population count.
-- Empty on every network that has not forked to Dijkstra.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 58 THEN
    EXECUTE 'CREATE TABLE "leios_cert"("id" SERIAL8 PRIMARY KEY UNIQUE,"block_id" INT8 NOT NULL,"signer_count" word31type NOT NULL,"signers" BYTEA NOT NULL,"signature" BYTEA NOT NULL)' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
