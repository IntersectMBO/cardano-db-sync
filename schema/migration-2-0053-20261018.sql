-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose protocol
-- parameters are still changing; see the note at the top of doc/schema.md. These columns
-- may be amended or dropped by a later migration.

-- The Leios (Dijkstra) protocol parameters, recorded per epoch on epoch_param. The
-- committee size and quorum threshold govern endorser-block certification; the three
-- period lengths are in milliseconds; the rest are the endorser-block limits, namely
-- max references size, max tx size, max execution units (memory and steps) and max
-- reference-script size per endorser block. All NULL before the Dijkstra era.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 53 THEN
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_committee_size" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_quorum_stake_threshold" DOUBLE PRECISION NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_announcement_period_length" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_vote_period_length" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_diffusion_period_length" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_max_eb_references_size" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_max_eb_txs_size" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_max_eb_ex_mem" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_max_eb_ex_steps" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "leios_max_ref_script_size_per_eb" word64type NULL' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
