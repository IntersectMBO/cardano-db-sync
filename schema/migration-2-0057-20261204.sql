-- Persistent shared Leios state, the parts the certificate itself does not carry.
--
-- eb_announcement_hash/size: the endorser-block references announcement a Leios header
--   makes. The announcement names an EB for a later block to certify, so it never sits
--   on the certifying block; NULL on every header that announces nothing.
-- eb_closure_size: on a certifying block only, the ledger's txs-size measure of the
--   certified EB's transaction closure -- the body the node spliced in. The quantity
--   bounded by leios_max_eb_txs_size. The closure's tx count is block.tx_count.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 57 THEN
    EXECUTE 'ALTER TABLE "block" ADD COLUMN "eb_announcement_hash" hash32type NULL' ;
    EXECUTE 'ALTER TABLE "block" ADD COLUMN "eb_announcement_size" word31type NULL' ;
    EXECUTE 'ALTER TABLE "block" ADD COLUMN "eb_closure_size" word63type NULL' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
