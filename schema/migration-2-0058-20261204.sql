-- The Leios voting committee and the resolved certificate signers (Dijkstra).
--
-- leios_committee: one row per committee seat per epoch. The ledger seats the pools with
--   the most stake and a certificate's signer bitfield is indexed by seat, so without this
--   the bitfield cannot be attributed to anyone. provisional=false is the authoritative
--   committee of the epoch, taken from the matured snapshot at the boundary;
--   provisional=true is the one-epoch look-ahead from the mark snapshot, an estimate that
--   the authoritative row replaces when the chain enters that epoch. bls_key is NULL for a
--   seat whose pool registered no voting key or whose key has aged out (CIP-0164).
-- leios_cert_signer: leios_cert.signers resolved against that committee, one row per seat
--   that signed. Derived data, kept as a table so per-pool queries need no bit arithmetic.
--
-- Both are keyed to a block_id so rollbacks take them with the block: the certifying block
-- for the signers, the epoch-boundary block for the committee.

CREATE FUNCTION migrate() RETURNS void AS $$
DECLARE
  next_version int ;
BEGIN
  SELECT stage_two + 1 INTO next_version FROM schema_version ;
  IF next_version = 58 THEN
    EXECUTE 'CREATE TABLE "leios_cert_signer"("id" SERIAL8 PRIMARY KEY UNIQUE,"block_id" INT8 NOT NULL,"seat_index" word31type NOT NULL,"pool_hash_id" INT8 NOT NULL)' ;
    EXECUTE 'CREATE INDEX "idx_leios_cert_signer_block_id" ON "leios_cert_signer" ("block_id")' ;
    EXECUTE 'CREATE INDEX "idx_leios_cert_signer_pool_hash_id" ON "leios_cert_signer" ("pool_hash_id")' ;
    EXECUTE 'CREATE TABLE "leios_committee"("id" SERIAL8 PRIMARY KEY UNIQUE,"block_id" INT8 NOT NULL,"epoch_no" word31type NOT NULL,"seat_index" word31type NOT NULL,"pool_hash_id" INT8 NOT NULL,"weight" DOUBLE PRECISION NOT NULL,"bls_key" BYTEA NULL,"provisional" BOOLEAN NOT NULL)' ;
    EXECUTE 'CREATE INDEX "idx_leios_committee_block_id" ON "leios_committee" ("block_id")' ;
    EXECUTE 'CREATE INDEX "idx_leios_committee_epoch_no" ON "leios_committee" ("epoch_no")' ;
    EXECUTE 'CREATE INDEX "idx_leios_committee_pool_hash_id" ON "leios_committee" ("pool_hash_id")' ;
    UPDATE schema_version SET stage_two = next_version ;
    RAISE NOTICE 'DB has been migrated to stage_two version %', next_version ;
  END IF ;
END ;
$$ LANGUAGE plpgsql ;

SELECT migrate() ;

DROP FUNCTION migrate() ;
