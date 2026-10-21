-- EXPERIMENTAL (Dijkstra): provisional schema for an unreleased era, whose protocol
-- parameters are still changing; see the note at the top of doc/schema.md. These columns
-- may be amended or dropped by a later migration.

-- The remaining Dijkstra-only protocol parameters, which until now were dropped on the
-- floor: the reference-script size limits and cost curve promoted from Conway constants
-- to real parameters, the reference-input cost parameters, the CIP-50 pool bounds
-- (max_pledge_leverage, min_pool_margin) and the six Peras parameters. Recorded on both
-- param_proposal and epoch_param, as the other protocol parameters are. NULL for every
-- pre-Dijkstra epoch, and on param_proposal also for a proposal that does not touch the
-- field. Two of them are optional in the ledger as well as here, so NULL is ambiguous:
-- max_pledge_leverage is NULL both when no cap is proposed and when the proposal removes
-- the cap, and peras_bootstrap_round likewise.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 56 THEN
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "max_ref_script_size_per_block" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "max_ref_script_size_per_tx" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "ref_script_cost_stride" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "ref_script_cost_multiplier" double precision NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "max_pledge_leverage" double precision NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "min_pool_margin" double precision NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "ref_inputs_cost_per_multi_asset_policy" lovelace NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "ref_inputs_cost_per_datum_byte" lovelace NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_min_candidate_block_age" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_healing_factor" double precision NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_cert_boost" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_target_committee_size" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_bootstrap_round" word64type NULL' ;
    EXECUTE 'ALTER TABLE "param_proposal" ADD COLUMN "peras_quorum_threshold_safety_margin" double precision NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "max_ref_script_size_per_block" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "max_ref_script_size_per_tx" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "ref_script_cost_stride" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "ref_script_cost_multiplier" double precision NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "max_pledge_leverage" double precision NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "min_pool_margin" double precision NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "ref_inputs_cost_per_multi_asset_policy" lovelace NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "ref_inputs_cost_per_datum_byte" lovelace NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_min_candidate_block_age" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_healing_factor" double precision NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_cert_boost" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_target_committee_size" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_bootstrap_round" word64type NULL' ;
    EXECUTE 'ALTER TABLE "epoch_param" ADD COLUMN "peras_quorum_threshold_safety_margin" double precision NULL' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
