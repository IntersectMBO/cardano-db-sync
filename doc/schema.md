# Schema Documentation for cardano-db-sync

**Note:** This file is maintained manually and should be updated on the release branch whenever the database schema changes. (It was previously auto-generated, but the generator was removed during the Persistent->Hasql migration.)

### `schema_version`

The version of the database schema. Schema versioning is split into three stages as detailed below. This table should only ever have a single row.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `stage_one` | integer (64) | Set up PostgreSQL data types (using SQL 'DOMAIN' statements). |
| `stage_two` | integer (64) | Persistent generated migrations. |
| `stage_three` | integer (64) | Set up database views, indices etc. |

### `pool_hash`

A table for every unique pool key hash. The existance of an entry doesn't mean the pool is registered or in fact that is was ever registered.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_raw` | hash28type | The raw bytes of the pool hash. |
| `view` | string | The Bech32 encoding of the pool hash. |

### `slot_leader`

Every unique slot leader (ie an entity that mines a block). It could be a pool or a leader defined in genesis.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash28type | The hash of of the block producer identifier. |
| `pool_hash_id` | integer (64) | If the slot leader is a pool, an index into the `PoolHash` table. |
| `description` | string | An auto-generated description of the slot leader. |

### `block`

A table for blocks on the chain.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash32type | The hash identifier of the block. |
| `epoch_no` | word31type | The epoch number. |
| `slot_no` | word63type | The slot number. |
| `epoch_slot_no` | word31type | The slot number within an epoch (resets to zero at the start of each epoch). |
| `block_no` | word31type | The block number. |
| `previous_id` | integer (64) | The Block table index of the previous block. |
| `slot_leader_id` | integer (64) | The SlotLeader table index of the creator of this block. |
| `size` | word31type | The block size (in bytes). Note, this size value is not expected to be the same as the sum of the tx sizes due to the fact that txs being stored in segwit format and oddities in the CBOR encoding. |
| `time` | timestamp | The block time (UTCTime). |
| `tx_count` | integer (64) | The number of transactions in this block. |
| `proto_major` | word63type | The block's major protocol number. From Dijkstra on this is not a protocol version: the Leios header carries the highest major version the producer could hard fork into instead, in the same wire format, and the node validates neither field. |
| `proto_minor` | word63type | The block's minor protocol number. Carries a CIP-0203 software tag when the producer sets one. From Dijkstra on it is only that tag, self-reported; see `proto_major`. |
| `vrf_key` | string | The VRF key of the creator of this block. |
| `op_cert` | hash32type | The hash of the operational certificate of the block producer. |
| `op_cert_counter` | word63type | The value of the counter used to produce the operational certificate. |
| `has_leios_cert` | boolean | True if the block body carries a Leios certificate, ie if this block certifies an endorser block; the certificate itself is in `leios_cert`. False on every block before the Dijkstra era. New in 13.8-Dijkstra (experimental). |
| `eb_announcement_hash` | hash32type | The hash of the endorser-block references announcement made by this block's header. The announcement names an endorser block for a *later* block to certify, so it is never set on the certifying block itself; NULL on every header that announces nothing. New in 13.8-Dijkstra (experimental). |
| `eb_announcement_size` | word31type | The size the header declares for the announced endorser-block references. NULL whenever `eb_announcement_hash` is. New in 13.8-Dijkstra (experimental). |
| `eb_closure_size` | word63type | On a certifying block (`has_leios_cert`), the size of the certified endorser block's transaction closure, which is the body the node delivered for this block. Measured as the ledger measures it, so it is directly comparable to `epoch_param.leios_max_eb_txs_size`; the closure's transaction count is `tx_count`. NULL on every other block. New in 13.8-Dijkstra (experimental). |

### `tx`

A table for transactions within a block on the chain.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash32type | The hash identifier of the transaction. |
| `block_id` | integer (64) | The Block table index of the block that contains this transaction. |
| `block_index` | word31type | The index of this transaction with the block (zero based). |
| `out_sum` | lovelace | The sum of the transaction outputs (in Lovelace). |
| `fee` | lovelace | The fees paid for this transaction. |
| `deposit` | integer (64) | Deposit (or deposit refund) in this transaction. Deposits are positive, refunds negative. |
| `size` | word31type | The size of the transaction in bytes. |
| `invalid_before` | word64type | Transaction in invalid before this slot number. |
| `invalid_hereafter` | word64type | Transaction in invalid at or after this slot number. |
| `valid_contract` | boolean | False if the contract is invalid. True if the contract is valid or there is no contract. |
| `script_size` | word31type | The sum of the script sizes (in bytes) of scripts in the transaction. |
| `treasury_donation` | lovelace |  |
| `parent_tx_id` | integer (64) | The Tx table index of the enclosing top-level transaction, for a Dijkstra sub-transaction. NULL for a top-level transaction. New in 13.8-Dijkstra (experimental). |

### `tx_cbor`

A table holding raw CBOR encoded transactions.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the transaction encoded in this table. |
| `bytes` | bytea | CBOR encoded transaction. |

### `reverse_index`

A table for reverse indexes for the minimum input output and multi asset output related with this block. New in v13.1

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `block_id` | integer (64) | The Block table index related with these indexes |
| `min_ids` | string | The Reverse indexes associated with this block, as Text separated by : |

### `stake_address`

A table of unique stake addresses. Can be an actual address or a script hash.  The existance of an entry doesn't mean the address is registered or in fact that is was ever registered.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_raw` | addr29type | The raw bytes of the stake address hash. |
| `view` | string | The Bech32 encoded version of the stake address. |
| `script_hash` | hash28type | The script hash, in case this address is locked by a script. |

### `tx_guard`

The guard credentials a Dijkstra transaction body supplies (`guards`). A Dijkstra transaction gates itself behind a set of credentials: each one's key must sign, or its script must run, for the body to be valid. Both top-level transactions and nested sub-transactions carry a guard set of their own; because a sub-transaction is stored as its own `tx` row, its guards are attributed to that row rather than to the enclosing transaction. The redeemer that runs a guard script is the `redeemer` row with `purpose = 'guard'` and the same `tx_id` and `index`. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index for the transaction whose body supplies this guard. New in 13.8-Dijkstra (experimental). |
| `index` | word31type | The credential's position in the body's ordered guard set, which is the index of the matching `redeemer` row with `purpose = 'guard'`. New in 13.8-Dijkstra (experimental). |
| `credential` | hash28type | The guard credential: a script hash when `has_script` is true, otherwise a key hash. New in 13.8-Dijkstra (experimental). |
| `has_script` | boolean | True when the credential is a script hash rather than a key hash. New in 13.8-Dijkstra (experimental). |

### `tx_required_guard`

The guard credentials a Dijkstra transaction body requires of its enclosing top-level transaction (`requiredTopLevelGuards`), with the datum the body supplies for each. The ledger checks that every credential required here, by the top-level transaction or by any of its sub-transactions, also appears in the top-level transaction's `tx_guard` rows. Unlike `tx_guard` this is an unordered set, so it carries no index. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index for the transaction whose body requires this guard. New in 13.8-Dijkstra (experimental). |
| `credential` | hash28type | The guard credential: a script hash when `has_script` is true, otherwise a key hash. New in 13.8-Dijkstra (experimental). |
| `has_script` | boolean | True when the credential is a script hash rather than a key hash. New in 13.8-Dijkstra (experimental). |
| `data_id` | integer (64) | The Datum table index for the datum supplied for this guard. The ledger requires a datum exactly for a Plutus script credential and forbids one for a key hash or a native script, so this is NULL for those. It is also NULL when db-sync runs without `plutus` extra, which is what populates the `datum` table. New in 13.8-Dijkstra (experimental). |

### `tx_account_balance_interval`

A balance assertion a Dijkstra transaction body makes about an account: the body is only valid if that account's balance falls in the interval. `starting` tells the two assertion sets apart: a body's `accountBalanceIntervals` (`starting = false`) are checked against the account as that body is applied, while a top-level body's `startingAccountBalanceIntervals` (`starting = true`) are checked against the account as it stood before the whole transaction. A nested sub-transaction carries the first set only; because it is stored as its own `tx` row, its assertions are attributed to that row rather than to the enclosing transaction. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index for the transaction whose body makes this assertion. New in 13.8-Dijkstra (experimental). |
| `addr_id` | integer (64) | The StakeAddress table index for the account the assertion is about. New in 13.8-Dijkstra (experimental). |
| `starting` | boolean | True when the assertion is checked against the account as it stood before the whole transaction (`startingAccountBalanceIntervals`), false when it is checked against the account as the body is applied (`accountBalanceIntervals`). New in 13.8-Dijkstra (experimental). |
| `lower_bound` | lovelace | The inclusive lower bound on the balance, or NULL when the interval has none. New in 13.8-Dijkstra (experimental). |
| `upper_bound` | lovelace | The exclusive upper bound on the balance, or NULL when the interval has none. New in 13.8-Dijkstra (experimental). |
| `exact_value` | lovelace | The exact balance required, for an interval given as a single value. NULL whenever the interval is given as bounds, and the bounds are NULL whenever this is set. New in 13.8-Dijkstra (experimental). |

### `tx_in`

A table for transaction inputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_in_id` | integer (64) | The Tx table index of the transaction that contains this transaction input. |
| `tx_out_id` | integer (64) | The Tx table index of the transaction that contains the referenced transaction output. |
| `tx_out_index` | txindex | The index within the transaction outputs. |
| `redeemer_id` | integer (64) | The Redeemer table index which is used to validate this input. |

### `collateral_tx_in`

A table for transaction collateral inputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_in_id` | integer (64) | The Tx table index of the transaction that contains this transaction input |
| `tx_out_id` | integer (64) | The Tx table index of the transaction that contains the referenced transaction output. |
| `tx_out_index` | txindex | The index within the transaction outputs. |

### `reference_tx_in`

A table for reference transaction inputs. New in v13.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_in_id` | integer (64) | The Tx table index of the transaction that contains this transaction input |
| `tx_out_id` | integer (64) | The Tx table index of the transaction that contains the referenced output. |
| `tx_out_index` | txindex | The index within the transaction outputs. |

### `meta`

A table containing metadata about the chain. There will probably only ever be one row in this table.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `start_time` | timestamp | The start time of the network. |
| `network_name` | string | The network name. |
| `version` | string |  |

### `epoch`

A view aggregating data within an epoch. As of schema stage-two v49 (migration-2-0049) `epoch` is a view, not a table: the `UNION ALL` of `epoch_finalized` (materialised past epochs) and `epoch_current` (the live, in-progress epoch). It returns rows only when epoch sync is enabled (see `epoch_sync_enabled`); otherwise it is empty.

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `out_sum` | numeric | The sum of the transaction output values (in Lovelace) in this epoch. |
| `fees` | numeric | The sum of the fees (in Lovelace) in this epoch. |
| `tx_count` | integer (64) | The number of transactions in this epoch. |
| `blk_count` | integer (64) | The number of blocks in this epoch. |
| `no` | integer (64) | The epoch number. |
| `start_time` | timestamp | The epoch start time. |
| `end_time` | timestamp | The epoch end time. |

### `epoch_current`

A view computing aggregates for the current (not-yet-finalized) epoch live from `block` and `tx`. Excludes any epoch already present in `epoch_finalized`, and returns rows only when epoch sync is enabled (see `epoch_sync_enabled`).

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) | Synthetic id (epoch number + 1). |
| `out_sum` | numeric | The sum of the transaction output values (in Lovelace) in this epoch. |
| `fees` | numeric | The sum of the fees (in Lovelace) in this epoch. |
| `tx_count` | integer (64) | The number of transactions in this epoch. |
| `blk_count` | integer (64) | The number of blocks in this epoch. |
| `no` | integer (64) | The epoch number. |
| `start_time` | timestamp | The epoch start time. |
| `end_time` | timestamp | The epoch end time. |

### `epoch_finalized`

Materialised aggregates for finalized (completed) epochs. Together with `epoch_current` it backs the `epoch` view.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `out_sum` | word128type | The sum of the transaction output values (in Lovelace) in this epoch. |
| `fees` | lovelace | The sum of the fees (in Lovelace) in this epoch. |
| `tx_count` | word31type | The number of transactions in this epoch. |
| `blk_count` | word31type | The number of blocks in this epoch. |
| `no` | word31type | The epoch number (unique). |
| `start_time` | timestamp | The epoch start time. |
| `end_time` | timestamp | The epoch end time. |

### `epoch_sync_enabled`

A single-row toggle controlling whether the `epoch` and `epoch_current` views return data.

* Primary Id: `singleton`

| Column name | Type | Description |
|-|-|-|
| `singleton` | boolean | Always `TRUE`; enforces a single row. |
| `enabled` | boolean | Whether epoch aggregation (the `epoch` / `epoch_current` views) is enabled. |

### `ada_pots`

A table with all the different types of total balances (Shelley only).
The treasury and rewards fields will be correct for the whole epoch, but all other fields change block by block.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `slot_no` | word63type | The slot number where this AdaPots snapshot was taken. |
| `epoch_no` | word31type | The epoch number where this AdaPots snapshot was taken. |
| `treasury` | lovelace | The amount (in Lovelace) in the treasury pot. |
| `reserves` | lovelace | The amount (in Lovelace) in the reserves pot. |
| `rewards` | lovelace | The amount (in Lovelace) in the rewards pot. |
| `utxo` | lovelace | The amount (in Lovelace) in the UTxO set. |
| `deposits_stake` | lovelace | The amount (in Lovelace) in the obligation pot coming from stake key and pool deposits. Renamed from deposits in 13.3. |
| `deposits_drep` | lovelace | The amount (in Lovelace) in the obligation pot coming from drep registrations deposits. New in 13.3. |
| `deposits_proposal` | lovelace | The amount (in Lovelace) in the obligation pot coming from governance proposal deposits. New in 13.3. |
| `fees` | lovelace | The amount (in Lovelace) in the fee pot. |
| `block_id` | integer (64) | The Block table index of the block for which this snapshot was taken. |

### `leios_cert`

The Leios certificate carried by a Dijkstra block body. A block that carries one is a certifying block, which is the same fact that `block.has_leios_cert` records as a flag; this table holds the certificate itself. One row per certifying block, and empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `block_id` | integer (64) | The Block table index of the block whose body carries this certificate. New in 13.8-Dijkstra (experimental). |
| `signer_count` | word31type | How many committee seats contributed to the certificate, ie the population count of `signers`. New in 13.8-Dijkstra (experimental). |
| `signers` | bytea | Which committee seats signed, as a bitfield of `ceil(leios_committee_size / 8)` bytes, MSB-first, with bit `i` set iff seat `i` signed. New in 13.8-Dijkstra (experimental). |
| `signature` | bytea | The aggregate BLS signature over the certified endorser block. New in 13.8-Dijkstra (experimental). |

### `leios_cert_signer`

Which pools signed a block's Leios certificate: `leios_cert.signers` resolved against the committee seated for the epoch. Derived data — the same rows follow from `leios_cert.signers` and `leios_committee` — and kept as a table so per-pool queries need no bit arithmetic. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `block_id` | integer (64) | The Block table index of the certifying block. New in 13.8-Dijkstra (experimental). |
| `seat_index` | word31type | The committee seat that signed, ie the bit index in `leios_cert.signers`. New in 13.8-Dijkstra (experimental). |
| `pool_hash_id` | integer (64) | The PoolHash table index of the pool holding that seat. New in 13.8-Dijkstra (experimental). |

### `leios_committee`

The Leios voting committee of an epoch, one row per seat. The ledger seats the pools with the most stake, largest first, and a certificate's signer bitfield is indexed by seat, so this table is what makes the bitfield attributable. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `block_id` | integer (64) | The Block table index of the epoch-boundary block that recorded this committee. Rollbacks key on it. New in 13.8-Dijkstra (experimental). |
| `epoch_no` | word31type | The epoch this committee votes in. New in 13.8-Dijkstra (experimental). |
| `seat_index` | word31type | The seat's position in the committee, which is the bit index used by `leios_cert.signers`. New in 13.8-Dijkstra (experimental). |
| `pool_hash_id` | integer (64) | The PoolHash table index of the pool holding the seat. New in 13.8-Dijkstra (experimental). |
| `weight` | double precision | The seat's voting weight: the pool's share of the active stake, as fixed when the snapshot the committee was selected from was taken. New in 13.8-Dijkstra (experimental). |
| `bls_key` | bytea | The voting key the seat votes with. NULL for a keyless seat: the pool registered no BLS key, or the key it registered has aged out (CIP-0164 honours a key for `leios_max_key_age` epochs). A keyless pool keeps its seat but cannot vote. New in 13.8-Dijkstra (experimental). |
| `provisional` | boolean | False for the authoritative committee of `epoch_no`, taken from the matured snapshot at that epoch's boundary. True for the one-epoch look-ahead taken from the mark snapshot one boundary earlier: the stake behind it is still moving, so it is an estimate, and the authoritative row replaces it when the chain reaches the epoch. New in 13.8-Dijkstra (experimental). |

### `pool_metadata_ref`

An on-chain reference to off-chain pool metadata.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `pool_id` | integer (64) | The PoolHash table index of the pool for this reference. |
| `url` | varchar | The URL for the location of the off-chain data. |
| `hash` | hash32type | The expected hash for the off-chain data. |
| `registered_tx_id` | integer (64) | The Tx table index of the transaction in which provided this metadata reference. |

### `pool_update`

An on-chain pool update.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_id` | integer (64) | The PoolHash table index of the pool this update refers to. |
| `cert_index` | integer (32) | The index of this pool update within the certificates of this transaction. |
| `vrf_key_hash` | hash32type | The hash of the pool's VRF key. |
| `pledge` | lovelace | The amount (in Lovelace) the pool owner pledges to the pool. |
| `reward_addr_id` | integer (64) | The StakeAddress table index of this pool's rewards address. New in v13: Replaced reward_addr. |
| `active_epoch_no` | integer (64) | The epoch number where this update becomes active. |
| `meta_id` | integer (64) | The PoolMetadataRef table index this pool update refers to. |
| `margin` | double | The margin (as a percentage) this pool charges. |
| `fixed_cost` | lovelace | The fixed per epoch fee (in ADA) this pool charges. |
| `deposit` | lovelace | The deposit payed for this pool update. Null for reregistrations. |
| `bls_key` | bytea | The BLS verification key this registration declares, used for Leios and Peras certificates. The key rides the pool registration certificate and there is no separate certificate to add or update it, so it is NULL for every registration that does not declare one. New in 13.8-Dijkstra (experimental). |
| `bls_key_pop` | bytea | The proof of possession accompanying `bls_key`, which the ledger has already verified. NULL whenever `bls_key` is. New in 13.8-Dijkstra (experimental). |
| `registered_tx_id` | integer (64) | The Tx table index of the transaction in which provided this pool update. |

### `pool_owner`

A table containing pool owners.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the pool owner's stake address. |
| `pool_update_id` | integer (64) | The PoolUpdate table index for the pool. New in v13. |

### `pool_retire`

A table containing information about pools retiring.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_id` | integer (64) | The PoolHash table index of the pool this retirement refers to. |
| `cert_index` | integer (32) | The index of this pool retirement within the certificates of this transaction. |
| `announced_tx_id` | integer (64) | The Tx table index of the transaction where this pool retirement was announced. |
| `retiring_epoch` | word31type | The epoch where this pool retires. |

### `pool_relay`



* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `update_id` | integer (64) | The PoolUpdate table index this PoolRelay entry refers to. |
| `ipv4` | string | The IPv4 address of the relay (NULLable). |
| `ipv6` | string | The IPv6 address of the relay (NULLable). |
| `dns_name` | string | The DNS name of the relay (NULLable). |
| `dns_srv_name` | string | The DNS service name of the relay (NULLable). |
| `port` | integer (32) | The port number of relay (NULLable). |

### `stake_registration`

A table containing stake address registrations.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address. |
| `cert_index` | integer (32) | The index of this stake registration within the certificates of this transaction. |
| `epoch_no` | word31type | The epoch in which the registration took place. |
| `deposit` | lovelace |  |
| `tx_id` | integer (64) | The Tx table index of the transaction where this stake address was registered. |

### `stake_deregistration`

A table containing stake address deregistrations.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address. |
| `cert_index` | integer (32) | The index of this stake deregistration within the certificates of this transaction. |
| `epoch_no` | word31type | The epoch in which the deregistration took place. |
| `tx_id` | integer (64) | The Tx table index of the transaction where this stake address was deregistered. |
| `redeemer_id` | integer (64) | The Redeemer table index that is related with this certificate. |

### `delegation`

A table containing delegations from a stake address to a stake pool.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address. |
| `cert_index` | integer (32) | The index of this delegation within the certificates of this transaction. |
| `pool_hash_id` | integer (64) | The PoolHash table index for the pool being delegated to. |
| `active_epoch_no` | integer (64) | The epoch number where this delegation becomes active. |
| `tx_id` | integer (64) | The Tx table index of the transaction that contained this delegation. |
| `slot_no` | word63type | The slot number of the block that contained this delegation. |
| `redeemer_id` | integer (64) | The Redeemer table index that is related with this certificate. |

### `tx_metadata`

A table for metadata attached to a transaction.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `key` | word64type | The metadata key (a Word64/unsigned 64 bit number). |
| `json` | jsonb | The JSON payload if it can be decoded as JSON. |
| `bytes` | bytea | The raw bytes of the payload. |
| `tx_id` | integer (64) | The Tx table index of the transaction where this metadata was included. |

### `reward`

A table for earned staking rewards. After 13.2 release it includes only 3 types of rewards: member, leader and refund,  since the other 2 types have moved to a separate table instant_reward. The rewards are inserted incrementally and this procedure is finalised when the spendable epoch comes. Before the epoch comes, some entries may be missing. The `reward.id` field has been removed and it only appears on docs due to a bug.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address that earned the reward. |
| `type` | rewardtype | The type of the rewards |
| `amount` | lovelace | The reward amount (in Lovelace). |
| `earned_epoch` | integer (64) | The epoch in which the reward was earned. For `pool` and `leader` rewards spendable in epoch `N`, this will be `N - 2`, `refund` N. |
| `spendable_epoch` | integer (64) | The epoch in which the reward is actually distributed and can be spent. |
| `pool_id` | integer (64) | The PoolHash table index for the pool the stake address was delegated to when the reward is earned or for the pool that there is a deposit refund. |

### `reward_rest`

A table for rewards which are not correlated to a pool. It includes 3 types of rewards: reserves, treasury and proposal_refund. Instant rewards are depredated after Conway. The `reward.id` field has been removed and it only appears on docs due to a bug. New in 13.2

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address that earned the reward. |
| `type` | rewardtype | The type of the rewards. |
| `amount` | lovelace | The reward amount (in Lovelace). |
| `earned_epoch` | integer (64) | The epoch in which the reward was earned. For rewards spendable in epoch `N`, this will be `N - 1`. |
| `spendable_epoch` | integer (64) | The epoch in which the reward is actually distributed and can be spent. |

### `withdrawal`

A table for withdrawals from a reward account.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address for which the withdrawal is for. |
| `amount` | lovelace | The withdrawal amount (in Lovelace). |
| `redeemer_id` | integer (64) | The Redeemer table index that is related with this withdrawal. |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this withdrawal. |

### `direct_deposit`

A table for Dijkstra direct deposits: lovelace paid straight into an account (a staking credential) by a transaction, with no corresponding output. The mirror of `withdrawal`, and unlike a withdrawal it carries no redeemer. Both top-level transactions and nested sub-transactions can carry direct deposits; because a sub-transaction is stored as its own `tx` row, its deposits are attributed to that row rather than to the enclosing transaction. Empty on every network that has not forked to Dijkstra. New in 13.8-Dijkstra (experimental).

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the account the deposit is paid into. New in 13.8-Dijkstra (experimental). |
| `amount` | lovelace | The deposit amount (in Lovelace). New in 13.8-Dijkstra (experimental). |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this deposit. New in 13.8-Dijkstra (experimental). |

### `epoch_stake`

A table containing the epoch stake distribution for each epoch. This is inserted incrementally in the first blocks of the previous epoch. The stake distribution is extracted from the `set` snapshot of the ledger. See Shelley specs Sec. 11.2 for more details.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address for this EpochStake entry. |
| `pool_id` | integer (64) | The PoolHash table index for the pool this entry is delegated to. |
| `amount` | lovelace | The amount (in Lovelace) being staked. |
| `epoch_no` | word31type | The epoch number. |

### `epoch_stake_progress`

A table which shows when the epoch_stake for an epoch is complete

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `epoch_no` | word31type | The related epoch |
| `completed` | boolean | True if completed. If not completed the entry won't exist or more rarely be False. |

### `treasury`

A table for payments from the treasury to a StakeAddress. Note: Before protocol version 5.0 (Alonzo) if more than one payment was made to a stake address in a single epoch, only the last payment was kept and earlier ones removed. For protocol version 5.0 and later, they are summed and produce a single reward with type `treasury`.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address for this Treasury entry. |
| `cert_index` | integer (32) | The index of this payment certificate within the certificates of this transaction. |
| `amount` | int65type | The payment amount (in Lovelace). |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this payment. |

### `reserve`

A table for payments from the reserves to a StakeAddress. Note: Before protocol version 5.0 (Alonzo) if more than one payment was made to a stake address in a single epoch, only the last payment was kept and earlier ones removed. For protocol version 5.0 and later, they are summed and produce a single reward with type `reserves`

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address for this Treasury entry. |
| `cert_index` | integer (32) | The index of this payment certificate within the certificates of this transaction. |
| `amount` | int65type | The payment amount (in Lovelace). |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this payment. |

### `pot_transfer`

A table containing transfers between the reserves pot and the treasury pot.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `cert_index` | integer (32) | The index of this transfer certificate within the certificates of this transaction. |
| `treasury` | int65type | The amount (in Lovelace) the treasury balance changes by. |
| `reserves` | int65type | The amount (in Lovelace) the reserves balance changes by. |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this transfer. |

### `epoch_sync_time`

A table containing the time required to fully sync an epoch.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `no` | integer (64) | The epoch number for this sync time. |
| `seconds` | word63type | The time (in seconds) required to sync this epoch (may be NULL for an epoch that was already partially synced when `db-sync` was started). |
| `state` | syncstatetype | The sync state when the sync time is recorded (either 'lagging' or 'following'). |

### `multi_asset`

A table containing all the unique policy/name pairs along with a CIP14 asset fingerprint

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `policy` | hash28type | The MultiAsset policy hash. |
| `name` | asset32type | The MultiAsset name. |
| `fingerprint` | string | The CIP14 fingerprint for the MultiAsset. |

### `ma_tx_mint`

A table containing Multi-Asset mint events.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `ident` | integer (64) | The MultiAsset table index specifying the asset. |
| `quantity` | int65type | The amount of the Multi Asset to mint (can be negative to "burn" assets). |
| `tx_id` | integer (64) | The Tx table index for the transaction that contains this minting event. |

### `redeemer`

A table containing redeemers. A redeemer is provided for all items that are validated by a script.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index that contains this redeemer. |
| `unit_mem` | word63type | The budget in Memory to run a script. |
| `unit_steps` | word63type | The budget in Cpu steps to run a script. |
| `fee` | lovelace | The budget in fees to run a script. The fees depend on the ExUnits and the current prices. Is null when --disable-ledger is enabled. New in v13: became nullable. |
| `purpose` | scriptpurposetype | What kind of validation this redeemer is used for. It can be one of 'spend', 'mint', 'cert', 'reward', 'vote', 'propose', 'guard'. 'guard' is new in the Dijkstra era. |
| `index` | word31type | The index of the redeemer pointer in the transaction. |
| `script_hash` | hash28type | The script hash this redeemer is used for. |
| `redeemer_data_id` | integer (64) | The data related to this redeemer. New in v13: renamed from datum_id. |

### `script`

A table containing scripts available, found in witnesses, inlined in outputs (reference outputs) or auxdata of transactions.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index for the transaction where this script first became available. |
| `hash` | hash28type | The Hash of the Script. |
| `type` | scripttype | The type of the script. This is currenttly either 'timelock' or 'plutus'. |
| `json` | jsonb | JSON representation of the timelock script, null for other script types. A Dijkstra native script is a timelock extended with a guard requirement, which appears as `{"type": "guard", "keyHash": ...}`, or `scriptHash` when the guarded credential is a script. The guard type is new in 13.8-Dijkstra (experimental); the rest of the shape is unchanged. |
| `bytes` | bytea | CBOR encoded plutus script data, null for other script types |
| `serialised_size` | word31type | The size of the CBOR serialised script, if it is a Plutus script. |

### `datum`

A table containing Plutus Datum, found in witnesses or inlined in outputs

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash32type | The Hash of the Datum |
| `tx_id` | integer (64) | The Tx table index for the transaction where this script first became available. |
| `value` | jsonb | The actual data in JSON format (detailed schema) |
| `bytes` | bytea | The actual data in CBOR format |

### `redeemer_data`

A table containing Plutus Redeemer Data. These are always referenced by at least one redeemer. New in v13: split from datum table.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash32type | The Hash of the Plutus Data |
| `tx_id` | integer (64) | The Tx table index for the transaction where this script first became available. |
| `value` | jsonb | The actual data in JSON format (detailed schema) |
| `bytes` | bytea | The actual data in CBOR format |

### `extra_key_witness`

A table containing transaction extra key witness hashes.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash28type | The hash of the witness. |
| `tx_id` | integer (64) | The id of the tx this witness belongs to. |

### `param_proposal`

A table containing block chain parameter change proposals.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `epoch_no` | word31type | The epoch for which this parameter proposal in intended to become active. Changed in 13.2-Conway to nullable is always null in Conway era. |
| `key` | hash28type | The hash of the crypto key used to sign this proposal. Changed in 13.2-Conway to nullable is always null in Conway era. |
| `min_fee_a` | word64type | The 'a' parameter to calculate the minimum transaction fee. |
| `min_fee_b` | word64type | The 'b' parameter to calculate the minimum transaction fee. |
| `max_block_size` | word64type | The maximum block size (in bytes). |
| `max_tx_size` | word64type | The maximum transaction size (in bytes). |
| `max_bh_size` | word64type | The maximum block header size (in bytes). |
| `key_deposit` | lovelace | The amount (in Lovelace) require for a deposit to register a StakeAddress. |
| `pool_deposit` | lovelace | The amount (in Lovelace) require for a deposit to register a stake pool. |
| `max_epoch` | word64type | The maximum number of epochs in the future that a pool retirement is allowed to be scheduled for. |
| `optimal_pool_count` | word64type | The optimal number of stake pools. |
| `influence` | double | The influence of the pledge on a stake pool's probability on minting a block. |
| `monetary_expand_rate` | double | The monetary expansion rate. |
| `treasury_growth_rate` | double | The treasury growth rate. |
| `decentralisation` | double | The decentralisation parameter (1 fully centralised, 0 fully decentralised). |
| `entropy` | hash32type | The 32 byte string of extra random-ness to be added into the protocol's entropy pool. |
| `protocol_major` | word31type | The protocol major number. |
| `protocol_minor` | word63type | The protocol minor number. |
| `min_utxo_value` | lovelace | The minimum value of a UTxO entry. |
| `min_pool_cost` | lovelace | The minimum pool cost. |
| `coins_per_utxo_size` | lovelace | For Alonzo this is the cost per UTxO word. For Babbage and later per UTxO byte. New in v13: Renamed from coins_per_utxo_word. |
| `cost_model_id` | integer (64) | The CostModel table index for the proposal. |
| `price_mem` | double | The per word cost of script memory usage. |
| `price_step` | double | The cost of script execution step usage. |
| `max_tx_ex_mem` | word64type | The maximum number of execution memory allowed to be used in a single transaction. |
| `max_tx_ex_steps` | word64type | The maximum number of execution steps allowed to be used in a single transaction. |
| `max_block_ex_mem` | word64type | The maximum number of execution memory allowed to be used in a single block. |
| `max_block_ex_steps` | word64type | The maximum number of execution steps allowed to be used in a single block. |
| `max_val_size` | word64type | The maximum Val size. |
| `collateral_percent` | word31type | The percentage of the txfee which must be provided as collateral when including non-native scripts. |
| `max_collateral_inputs` | word31type | The maximum number of collateral inputs allowed in a transaction. |
| `pvt_motion_no_confidence` | double | Pool Voting threshold for motion of no-confidence. New in 13.2-Conway. |
| `pvt_committee_normal` | double | Pool Voting threshold for new committee/threshold (normal state). New in 13.2-Conway. |
| `pvt_committee_no_confidence` | double | Pool Voting threshold for new committee/threshold (state of no-confidence). New in 13.2-Conway. |
| `pvt_hard_fork_initiation` | double | Pool Voting threshold for hard-fork initiation. New in 13.2-Conway. |
| `pvtpp_security_group` | double |  |
| `dvt_motion_no_confidence` | double | DRep Vote threshold for motion of no-confidence. New in 13.2-Conway. |
| `dvt_committee_normal` | double | DRep Vote threshold for new committee/threshold (normal state). New in 13.2-Conway. |
| `dvt_committee_no_confidence` | double | DRep Vote threshold for new committee/threshold (state of no-confidence). New in 13.2-Conway. |
| `dvt_update_to_constitution` | double | DRep Vote threshold for update to the Constitution. New in 13.2-Conway. |
| `dvt_hard_fork_initiation` | double | DRep Vote threshold for hard-fork initiation. New in 13.2-Conway. |
| `dvt_p_p_network_group` | double | DRep Vote threshold for protocol parameter changes, network group. New in 13.2-Conway. |
| `dvt_p_p_economic_group` | double | DRep Vote threshold for protocol parameter changes, economic group. New in 13.2-Conway. |
| `dvt_p_p_technical_group` | double | DRep Vote threshold for protocol parameter changes, technical group. New in 13.2-Conway. |
| `dvt_p_p_gov_group` | double | DRep Vote threshold for protocol parameter changes, governance group. New in 13.2-Conway. |
| `dvt_treasury_withdrawal` | double | DRep Vote threshold for treasury withdrawal. New in 13.2-Conway. |
| `committee_min_size` | word64type | Minimal constitutional committee size. New in 13.2-Conway. |
| `committee_max_term_length` | word64type | Constitutional committee term limits. New in 13.2-Conway. |
| `gov_action_lifetime` | word64type | Governance action expiration. New in 13.2-Conway. |
| `gov_action_deposit` | word64type | Governance action deposit. New in 13.2-Conway. |
| `drep_deposit` | word64type | DRep deposit amount. New in 13.2-Conway. |
| `drep_activity` | word64type | DRep activity period. New in 13.2-Conway. |
| `min_fee_ref_script_cost_per_byte` | double |  |
| `leios_committee_size` | word64type | The number of seats on the Leios voting committee. New in 13.8-Dijkstra (experimental). |
| `leios_quorum_stake_threshold` | double | The fraction of committee stake that must vote for an endorser block before it counts as certified. New in 13.8-Dijkstra (experimental). |
| `leios_announcement_period_length` | word64type | The length of the Leios announcement period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_vote_period_length` | word64type | The length of the Leios voting period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_diffusion_period_length` | word64type | The length of the Leios diffusion period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_references_size` | word64type | The maximum total size (in bytes) of the transaction references an endorser block may carry. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_txs_size` | word64type | The maximum total size (in bytes) of the transactions an endorser block may carry. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_ex_mem` | word64type | The maximum script execution memory an endorser block may use; the memory half of the ledger's endorser-block ExUnits. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_ex_steps` | word64type | The maximum script execution steps an endorser block may use; the steps half of the same ExUnits pair. New in 13.8-Dijkstra (experimental). |
| `leios_max_ref_script_size_per_eb` | word64type | The maximum total reference-script size (in bytes) per endorser block. New in 13.8-Dijkstra (experimental). |
| `max_ref_script_size_per_block` | word64type | The maximum total size (in bytes) of all reference scripts used by the transactions in a block. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `max_ref_script_size_per_tx` | word64type | The maximum total size (in bytes) of the reference scripts a single transaction may use. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `ref_script_cost_stride` | word64type | The size increment, in bytes, within which the tiered reference-script price grows linearly; the price is multiplied by `ref_script_cost_multiplier` at each increment. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `ref_script_cost_multiplier` | double | The growth factor the reference-script price is multiplied by at each `ref_script_cost_stride` of size. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `max_pledge_leverage` | double | The maximum ratio of a pool's reward-eligible stake to its pledge (CIP-50). NULL both when the proposal does not touch this parameter and when the proposal explicitly removes the cap, so NULL does not tell the two apart. New in 13.8-Dijkstra (experimental). |
| `min_pool_margin` | double | The smallest margin a stake pool is allowed to declare (CIP-50). New in 13.8-Dijkstra (experimental). |
| `ref_inputs_cost_per_multi_asset_byte` | lovelace | The fee charged per byte of binary overhead of the multi-assets present in the values of a transaction's reference inputs, as a deterrent against pulling large amounts of data off disk. New in 13.8-Dijkstra (experimental). |
| `ref_inputs_cost_per_datum_byte` | lovelace | The fee charged per byte of datum attached to a transaction's reference inputs, on the same rationale as `ref_inputs_cost_per_multi_asset_byte`. New in 13.8-Dijkstra (experimental). |
| `peras_min_candidate_block_age` | word64type | The minimum age, in slots, a block must reach to be eligible for voting in a Peras round. New in 13.8-Dijkstra (experimental). |
| `peras_healing_factor` | double | The healing-time coefficient from which the length of a Peras cooldown period is derived. New in 13.8-Dijkstra (experimental). |
| `peras_cert_boost` | word64type | The extra chain weight a Peras certificate gives the block it boosts. New in 13.8-Dijkstra (experimental). |
| `peras_target_committee_size` | word64type | The target number of seats on the Peras voting committee. New in 13.8-Dijkstra (experimental). |
| `peras_bootstrap_round` | word64type | The round number used to bootstrap Peras voting at a chosen time. NULL both when the proposal does not touch this parameter and when the proposal explicitly clears the round, so NULL does not tell the two apart. New in 13.8-Dijkstra (experimental). |
| `peras_quorum_threshold_safety_margin` | double | The extra safety margin added on top of the 75% Peras quorum threshold baseline; between 0 and 0.25 inclusive. New in 13.8-Dijkstra (experimental). |
| `registered_tx_id` | integer (64) | The Tx table index for the transaction that contains this parameter proposal. |

### `epoch_param`

The accepted protocol parameters for an epoch.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `epoch_no` | word31type | The first epoch for which these parameters are valid. |
| `min_fee_a` | word64type | The 'a' parameter to calculate the minimum transaction fee. |
| `min_fee_b` | word64type | The 'b' parameter to calculate the minimum transaction fee. |
| `max_block_size` | word64type | The maximum block size (in bytes). |
| `max_tx_size` | word64type | The maximum transaction size (in bytes). |
| `max_bh_size` | word64type | The maximum block header size (in bytes). |
| `key_deposit` | lovelace | The amount (in Lovelace) require for a deposit to register a StakeAddress. |
| `pool_deposit` | lovelace | The amount (in Lovelace) require for a deposit to register a stake pool. |
| `max_epoch` | word64type | The maximum number of epochs in the future that a pool retirement is allowed to be scheduled for. |
| `optimal_pool_count` | word64type | The optimal number of stake pools. |
| `influence` | double | The influence of the pledge on a stake pool's probability on minting a block. |
| `monetary_expand_rate` | double | The monetary expansion rate. |
| `treasury_growth_rate` | double | The treasury growth rate. |
| `decentralisation` | double | The decentralisation parameter (1 fully centralised, 0 fully decentralised). |
| `extra_entropy` | hash32type | The 32 byte string of extra random-ness to be added into the protocol's entropy pool. New in v13: renamed from entopy. |
| `protocol_major` | word31type | The protocol major number. |
| `protocol_minor` | word63type | The protocol minor number. |
| `min_utxo_value` | lovelace | The minimum value of a UTxO entry. |
| `min_pool_cost` | lovelace | The minimum pool cost. |
| `nonce` | hash32type | The nonce value for this epoch. |
| `coins_per_utxo_size` | lovelace | For Alonzo this is the cost per UTxO word. For Babbage and later per UTxO byte. New in v13: Renamed from coins_per_utxo_word. |
| `cost_model_id` | integer (64) | The CostModel table index for the params. |
| `price_mem` | double | The per word cost of script memory usage. |
| `price_step` | double | The cost of script execution step usage. |
| `max_tx_ex_mem` | word64type | The maximum number of execution memory allowed to be used in a single transaction. |
| `max_tx_ex_steps` | word64type | The maximum number of execution steps allowed to be used in a single transaction. |
| `max_block_ex_mem` | word64type | The maximum number of execution memory allowed to be used in a single block. |
| `max_block_ex_steps` | word64type | The maximum number of execution steps allowed to be used in a single block. |
| `max_val_size` | word64type | The maximum Val size. |
| `collateral_percent` | word31type | The percentage of the txfee which must be provided as collateral when including non-native scripts. |
| `max_collateral_inputs` | word31type | The maximum number of collateral inputs allowed in a transaction. |
| `pvt_motion_no_confidence` | double | Pool Voting threshold for motion of no-confidence. New in 13.2-Conway. |
| `pvt_committee_normal` | double | Pool Voting threshold for new committee/threshold (normal state). New in 13.2-Conway. |
| `pvt_committee_no_confidence` | double | Pool Voting threshold for new committee/threshold (state of no-confidence). New in 13.2-Conway. |
| `pvt_hard_fork_initiation` | double | Pool Voting threshold for hard-fork initiation. New in 13.2-Conway. |
| `pvtpp_security_group` | double |  |
| `dvt_motion_no_confidence` | double | DRep Vote threshold for motion of no-confidence. New in 13.2-Conway. |
| `dvt_committee_normal` | double | DRep Vote threshold for new committee/threshold (normal state). New in 13.2-Conway. |
| `dvt_committee_no_confidence` | double | DRep Vote threshold for new committee/threshold (state of no-confidence). New in 13.2-Conway. |
| `dvt_update_to_constitution` | double | DRep Vote threshold for update to the Constitution. New in 13.2-Conway. |
| `dvt_hard_fork_initiation` | double | DRep Vote threshold for hard-fork initiation. New in 13.2-Conway. |
| `dvt_p_p_network_group` | double | DRep Vote threshold for protocol parameter changes, network group. New in 13.2-Conway. |
| `dvt_p_p_economic_group` | double | DRep Vote threshold for protocol parameter changes, economic group. New in 13.2-Conway. |
| `dvt_p_p_technical_group` | double | DRep Vote threshold for protocol parameter changes, technical group. New in 13.2-Conway. |
| `dvt_p_p_gov_group` | double | DRep Vote threshold for protocol parameter changes, governance group. New in 13.2-Conway. |
| `dvt_treasury_withdrawal` | double | DRep Vote threshold for treasury withdrawal. New in 13.2-Conway. |
| `committee_min_size` | word64type | Minimal constitutional committee size. New in 13.2-Conway. |
| `committee_max_term_length` | word64type | Constitutional committee term limits. New in 13.2-Conway. |
| `gov_action_lifetime` | word64type | Governance action expiration. New in 13.2-Conway. |
| `gov_action_deposit` | word64type | Governance action deposit. New in 13.2-Conway. |
| `drep_deposit` | word64type | DRep deposit amount. New in 13.2-Conway. |
| `drep_activity` | word64type | DRep activity period. New in 13.2-Conway. |
| `min_fee_ref_script_cost_per_byte` | double |  |
| `leios_committee_size` | word64type | The number of seats on the Leios voting committee. New in 13.8-Dijkstra (experimental). |
| `leios_quorum_stake_threshold` | double | The fraction of committee stake that must vote for an endorser block before it counts as certified. New in 13.8-Dijkstra (experimental). |
| `leios_announcement_period_length` | word64type | The length of the Leios announcement period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_vote_period_length` | word64type | The length of the Leios voting period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_diffusion_period_length` | word64type | The length of the Leios diffusion period, in milliseconds. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_references_size` | word64type | The maximum total size (in bytes) of the transaction references an endorser block may carry. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_txs_size` | word64type | The maximum total size (in bytes) of the transactions an endorser block may carry. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_ex_mem` | word64type | The maximum script execution memory an endorser block may use; the memory half of the ledger's endorser-block ExUnits. New in 13.8-Dijkstra (experimental). |
| `leios_max_eb_ex_steps` | word64type | The maximum script execution steps an endorser block may use; the steps half of the same ExUnits pair. New in 13.8-Dijkstra (experimental). |
| `leios_max_ref_script_size_per_eb` | word64type | The maximum total reference-script size (in bytes) per endorser block. New in 13.8-Dijkstra (experimental). |
| `max_ref_script_size_per_block` | word64type | The maximum total size (in bytes) of all reference scripts used by the transactions in a block. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `max_ref_script_size_per_tx` | word64type | The maximum total size (in bytes) of the reference scripts a single transaction may use. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `ref_script_cost_stride` | word64type | The size increment, in bytes, within which the tiered reference-script price grows linearly; the price is multiplied by `ref_script_cost_multiplier` at each increment. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `ref_script_cost_multiplier` | double | The growth factor the reference-script price is multiplied by at each `ref_script_cost_stride` of size. A fixed constant in Conway, a real protocol parameter from Dijkstra on. New in 13.8-Dijkstra (experimental). |
| `max_pledge_leverage` | double | The maximum ratio of a pool's reward-eligible stake to its pledge (CIP-50). NULL both before Dijkstra and when Dijkstra has no leverage cap in force, so NULL does not tell the two apart; the ledger itself treats an era without the parameter as equivalent to the parameter being unset. New in 13.8-Dijkstra (experimental). |
| `min_pool_margin` | double | The smallest margin a stake pool is allowed to declare (CIP-50). New in 13.8-Dijkstra (experimental). |
| `ref_inputs_cost_per_multi_asset_byte` | lovelace | The fee charged per byte of binary overhead of the multi-assets present in the values of a transaction's reference inputs, as a deterrent against pulling large amounts of data off disk. New in 13.8-Dijkstra (experimental). |
| `ref_inputs_cost_per_datum_byte` | lovelace | The fee charged per byte of datum attached to a transaction's reference inputs, on the same rationale as `ref_inputs_cost_per_multi_asset_byte`. New in 13.8-Dijkstra (experimental). |
| `peras_min_candidate_block_age` | word64type | The minimum age, in slots, a block must reach to be eligible for voting in a Peras round. New in 13.8-Dijkstra (experimental). |
| `peras_healing_factor` | double | The healing-time coefficient from which the length of a Peras cooldown period is derived. New in 13.8-Dijkstra (experimental). |
| `peras_cert_boost` | word64type | The extra chain weight a Peras certificate gives the block it boosts. New in 13.8-Dijkstra (experimental). |
| `peras_target_committee_size` | word64type | The target number of seats on the Peras voting committee. New in 13.8-Dijkstra (experimental). |
| `peras_bootstrap_round` | word64type | The round number used to bootstrap Peras voting at a chosen time. NULL both before Dijkstra and when no bootstrap round is set, so NULL does not tell the two apart. New in 13.8-Dijkstra (experimental). |
| `peras_quorum_threshold_safety_margin` | double | The extra safety margin added on top of the 75% Peras quorum threshold baseline; between 0 and 0.25 inclusive. New in 13.8-Dijkstra (experimental). |
| `block_id` | integer (64) | The Block table index for the first block where these parameters are valid. |

### `cost_model`

CostModel for EpochParam and ParamProposal.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash` | hash32type | The hash of cost model. It ensures uniqueness of entries. New in v13. |
| `costs` | jsonb | The actual costs formatted as json. |

### `pool_stat`

Stats per pool and per epoch.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `pool_hash_id` | integer (64) | The pool_hash_id reference. |
| `epoch_no` | word31type | The epoch number. |
| `number_of_blocks` | word64type | Number of blocks created on the previous epoch. |
| `number_of_delegators` | word64type | Number of delegators in the mark snapshot. |
| `stake` | word64type | Total stake in the mark snapshot. |
| `voting_power` | word64type | Voting power of the SPO. |

### `extra_migrations`

Extra optional migrations. New in 13.2.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `token` | string |  |
| `description` | string | A description of the migration |

### `drep_hash`

A table for every unique drep key hash. The existance of an entry doesn't mean the DRep is registered. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `raw` | hash28type | The raw bytes of the DRep. |
| `view` | string | The human readable encoding of the Drep. |
| `has_script` | boolean | Flag which shows if this DRep credentials are a script hash |

### `committee_hash`

A table for all committee credentials hot or cold

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `raw` | hash28type | The key or script hash |
| `has_script` | boolean | Flag which shows if this credential is a script hash |

### `delegation_vote`

A table containing delegations from a stake address to a drep. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `addr_id` | integer (64) | The StakeAddress table index for the stake address. |
| `cert_index` | integer (32) | The index of this delegation within the certificates of this transaction. |
| `drep_hash_id` | integer (64) | The DrepHash table index for the drep being delegated to. |
| `tx_id` | integer (64) | The Tx table index of the transaction that contained this delegation. |
| `redeemer_id` | integer (64) | The Redeemer table index that is related with this certificate. TODO: can vote redeemers index these delegations? |

### `committee_registration`

A table for every committee hot key registration. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the tx that includes this certificate. |
| `cert_index` | integer (32) | The index of this registration within the certificates of this transaction. |
| `cold_key_id` | integer (64) | The reference to the registered cold key hash id |
| `hot_key_id` | integer (64) | The reference to the registered hot key hash id |

### `committee_de_registration`

A table for every committee key de-registration. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the tx that includes this certificate. |
| `cert_index` | integer (32) | The index of this deregistration within the certificates of this transaction. |
| `cold_key_id` | integer (64) | The reference to the the deregistered cold key hash id |
| `voting_anchor_id` | integer (64) | The Voting anchor reference id |

### `drep_registration`

A table for DRep registrations, deregistrations or updates. Registration have positive deposit values, deregistrations have negative and updates have null. Based on this distinction, for a specific DRep, getting the latest entry gives its registration state. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the tx that includes this certificate. |
| `cert_index` | integer (32) | The index of this registration within the certificates of this transaction. |
| `deposit` | integer (64) | The deposits payed if this is an initial registration. |
| `voting_anchor_id` | integer (64) |  |
| `drep_hash_id` | integer (64) | The Drep hash index of this registration. |

### `voting_anchor`

A table for every Anchor that appears on Governance Actions. These are pointers to offchain metadata.  The tuple of url and hash is unique. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `block_id` | integer (64) | The Block table index of the tx that includes this anchor. This only exists to facilitate rollbacks |
| `data_hash` | blob | A hash of the contents of the metadata URL |
| `url` | varchar | A URL to a JSON payload of metadata |
| `type` | anchorType | The type of the anchor. It can be gov_action, drep, other, vote, committee_dereg, constitution |

### `gov_action_proposal`

A table for proposed GovActionProposal, aka ProposalProcedure, GovAction or GovProposal. This table may be referenced by TreasuryWithdrawal or NewCommittee. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the tx that includes this certificate. |
| `index` | integer (64) | The index of this proposal procedure within its transaction. |
| `prev_gov_action_proposal` | integer (64) | The previous related GovActionProposal. This is null for |
| `deposit` | lovelace | The deposit amount payed for this proposal. |
| `return_address` | integer (64) | The StakeAddress index of the reward address to receive the deposit when it is repaid. |
| `expiration` | word31type | Shows the epoch at which this governance action will expire. |
| `voting_anchor_id` | integer (64) | The Anchor table index related to this proposal. |
| `type` | govactiontype | Can be one of ParameterChange, HardForkInitiation, TreasuryWithdrawals, NoConfidence, NewCommittee, NewConstitution, InfoAction |
| `description` | jsonb | A Text describing the content of this GovActionProposal in a readable way. |
| `param_proposal` | integer (64) | If this is a param proposal action, this has the index of the param_proposal table. |
| `ratified_epoch` | word31type | If not null, then this proposal has been ratified at the specfied epoch. |
| `enacted_epoch` | word31type | If not null, then this proposal has been enacted at the specfied epoch. |
| `dropped_epoch` | word31type | If not null, then this proposal has been dropped at the specfied epoch. A proposal is dropped when it's expired or enacted or when one of its dependencies is expired. |
| `expired_epoch` | word31type | If not null, then this proposal has been expired at the specfied epoch. |

### `treasury_withdrawal`

A table for all treasury withdrawals proposed on a GovActionProposal. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `gov_action_proposal_id` | integer (64) | The GovActionProposal table index for this withdrawal.Multiple TreasuryWithdrawal may reference the same GovActionProposal. |
| `stake_address_id` | integer (64) | The address that benefits from this withdrawal. |
| `amount` | lovelace | The amount for this withdrawl. |

### `committee`

A table for new committee proposed on a GovActionProposal. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `gov_action_proposal_id` | integer (64) | The GovActionProposal table index for this new committee. This can be null for genesis committees. |
| `quorum_numerator` | word64type | The proposed quorum numerator. |
| `quorum_denominator` | word64type | The proposed quorum denominator. |

### `committee_member`

A table for members of the committee. A committee can have multiple members. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `committee_id` | integer (64) | The reference to the committee |
| `committee_hash_id` | integer (64) | The reference to the committee hash |
| `expiration_epoch` | word64type | The epoch this member expires |

### `constitution`

A table for constitution attached to a GovActionProposal. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `gov_action_proposal_id` | integer (64) | The GovActionProposal table index for this constitution. |
| `voting_anchor_id` | integer (64) | The ConstitutionVotingAnchor table index for this constitution. |
| `script_hash` | hash28type | The Script Hash. It's associated script may not be already inserted in the script table. |

### `voting_procedure`

A table for voting procedures, aka GovVote. A Vote can be Yes No or Abstain. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the tx that includes this VotingProcedure. |
| `index` | integer (32) | The index of this VotingProcedure within this transaction. |
| `gov_action_proposal_id` | integer (64) | The index of the GovActionProposal that this vote targets. |
| `voter_role` | voterrole | The role of the voter. Can be one of ConstitutionalCommittee, DRep, SPO. |
| `committee_voter` | integer (64) | A reference to the hot key committee hash entry that voted |
| `drep_voter` | integer (64) | A reference to the drep hash entry that voted |
| `pool_voter` | integer (64) | A reference to the pool hash entry that voted |
| `vote` | vote | The Vote. Can be one of Yes, No, Abstain. |
| `voting_anchor_id` | integer (64) | The VotingAnchor table index associated with this VotingProcedure. |
| `invalid` | integer (64) | TODO: This is currently not implemented and always stays null. Not null if the vote is invalid. |

### `drep_distr`

The table for the distribution of voting power per DRep per. Currently this has a single entry per DRep and doesn't show every delegator. This may change. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_id` | integer (64) | The DrepHash table index that this distribution entry has information about. |
| `amount` | integer (64) | The total amount of voting power this DRep is delegated. |
| `epoch_no` | word31type | The epoch no this distribution is about. |
| `active_until` | word31type | The epoch until which this drep is active. |

### `epoch_state`

Table with governance (and in the future other) stats per epoch.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `committee_id` | integer (64) | The reference to the current committee. |
| `no_confidence_id` | integer (64) | The reference to the current gov_action_proposal of no confidence. TODO: This remains NULL. |
| `constitution_id` | integer (64) | The reference to the current constitution. Should never be null. |
| `epoch_no` | word31type | The epoch in question (unique). |

### `event_info`

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) |  |
| `epoch` | word31type |  |
| `type` | string |  |
| `explanation` | string |  |

### `off_chain_pool_data`

The pool offchain (ie not on chain) for a stake pool.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `pool_id` | integer (64) | The PoolHash table index for the pool this offchain data refers. |
| `ticker_name` | string | The pool's ticker name (as many as 5 characters). |
| `hash` | hash32type | The hash of the offchain data. |
| `json` | jsonb | The payload as JSON. |
| `bytes` | bytea | The raw bytes of the payload. |
| `pmr_id` | integer (64) | The PoolMetadataRef table index for this offchain data. |

### `off_chain_pool_fetch_error`

A table containing pool offchain data fetch errors.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `pool_id` | integer (64) | The PoolHash table index for the pool this offchain fetch error refers. |
| `fetch_time` | timestamp | The UTC time stamp of the error. |
| `pmr_id` | integer (64) | The PoolMetadataRef table index for this offchain data. |
| `fetch_error` | string | The text of the error. |
| `retry_count` | word31type | The number of retries. |

### `off_chain_vote_data`

Stores off-chain voting anchor data with validation status. The table accepts metadata in a more lenient way than what's described in CIP-100. Only data with hash matches are stored here; hash mismatches are stored in off_chain_vote_fetch_error for retry.

The is_valid column indicates the parsing status:
  • TRUE: Content is valid JSON AND conforms to CIP-100 schema. All related fields (language, comment) and related tables (off_chain_vote_gov_action_data, off_chain_vote_drep_data, off_chain_vote_author, off_chain_vote_reference, off_chain_vote_external_update) are populated.
  • FALSE: Hash matches and content is valid JSON BUT does not conform to CIP-100 schema. The json column contains the actual JSON, but language/comment fields and related tables remain empty.
  • NULL: Hash matches but content is not valid JSON at all. The json column contains an error message, bytes column has raw data. Language/comment fields and related tables remain empty.

New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `voting_anchor_id` | integer (64) | The VotingAnchor table index this offchain data refers. |
| `hash` | blob | The hash of the offchain data. |
| `language` | string | The langauge described in the context of the metadata. Described in CIP-100. New in 13.3-Conway. |
| `comment` | string |  |
| `json` | jsonb | The payload as JSON. |
| `bytes` | bytea | The raw bytes of the payload. |
| `warning` | string | A warning that occured while validating the metadata. |
| `is_valid` | boolean | Indicates validation status: TRUE for valid JSON conforming to CIP-100 schema, FALSE for valid JSON not conforming to CIP-100 schema, NULL for content that is not valid JSON at all. |

### `off_chain_vote_gov_action_data`

The table with offchain metadata for Governance Actions. Implementes CIP-108. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `off_chain_vote_data_id` | integer (64) | The vote metadata table index this offchain data belongs to. |
| `title` | string | The title |
| `abstract` | string | The abstract |
| `motivation` | string | The motivation |
| `rationale` | string | The rationale |

### `off_chain_vote_drep_data`

The table with offchain metadata for Drep Registrations. Implementes CIP-119. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `off_chain_vote_data_id` | integer (64) | The vote metadata table index this offchain data belongs to. |
| `payment_address` | string | The payment address |
| `given_name` | string | The name. This is the only mandatory field |
| `objectives` | string | The objectives |
| `motivations` | string | The motivations |
| `qualifications` | string | The qualifications |
| `image_url` | string |  |
| `image_hash` | string |  |

### `off_chain_vote_author`

The table with offchain metadata authors, as decribed in CIP-100. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `off_chain_vote_data_id` | integer (64) | The OffChainVoteData table index this offchain data refers. |
| `name` | string | The name of the author. |
| `witness_algorithm` | string | The witness algorithm used by the author. |
| `public_key` | string | The public key used by the author. |
| `signature` | string | The signature of the author. |
| `warning` | string | A warning related to verifying this metadata. |

### `off_chain_vote_reference`

The table with offchain metadata references, as decribed in CIP-100. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `off_chain_vote_data_id` | integer (64) | The OffChainVoteData table index this entry refers. |
| `label` | string | The label of this vote reference. |
| `uri` | string | The uri of this vote reference. |
| `hash_digest` | string | The hash digest of this vote reference, as described in CIP-108. This only appears for governance action metadata. |
| `hash_algorithm` | string | The hash algorithm of this vote reference, as described in CIP-108. This only appears for governance action metadata. |

### `off_chain_vote_external_update`

The table with offchain metadata external updates, as decribed in CIP-100. New in 13.3-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `off_chain_vote_data_id` | integer (64) | The OffChainVoteData table index this entry refers. |
| `title` | string | The title of this external update. |
| `uri` | string | The uri of this external update. |

### `off_chain_vote_fetch_error`

Errors while fetching or validating offchain Voting Anchor metadata. New in 13.2-Conway.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `voting_anchor_id` | integer (64) | The VotingAnchor table index this offchain fetch error refers. |
| `fetch_error` | string | The text of the error. |
| `fetch_time` | timestamp |  |
| `retry_count` | word31type | The number of retries. |

### `reserved_pool_ticker`

A table containing a managed list of reserved ticker names.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `name` | string | The ticker name. |
| `pool_hash` | hash28type | The hash of the pool that owns this ticker. |

### `delisted_pool`

A table containing pools that have been delisted.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `hash_raw` | hash28type | The pool hash |

### `tx_out`

A table for transaction outputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `address` | string | The human readable encoding of the output address. Will be Base58 for Byron era addresses and Bech32 for Shelley era. |
| `address_has_script` | boolean | Flag which shows if this address is locked by a script. |
| `data_hash` | hash32type | The hash of the transaction output datum. (NULL for Txs without scripts). |
| `consumed_by_tx_id` | integer (64) | The Tx table index of the transaction that consumes this transaction output. Not populated by default, can be activated via tx-out configs. |
| `index` | txindex | The index of this transaction output with the transaction. |
| `inline_datum_id` | integer (64) | The inline datum of the output, if it has one. New in v13. |
| `payment_cred` | hash28type | The payment credential part of the Shelley address. (NULL for Byron addresses). For a script-locked address, this is the script hash. |
| `reference_script_id` | integer (64) | The reference script of the output, if it has one. New in v13. |
| `stake_address_id` | integer (64) | The StakeAddress table index for the stake address part of the Shelley address. (NULL for Byron addresses). |
| `tx_id` | integer (64) | The Tx table index of the transaction that contains this transaction output. |
| `value` | lovelace | The output value (in Lovelace) of the transaction output. |

### `collateral_tx_out`

A table for transaction collateral outputs. New in v13.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the transaction that contains this transaction output. |
| `index` | txindex | The index of this transaction output with the transaction. |
| `address` | string | The human readable encoding of the output address. Will be Base58 for Byron era addresses and Bech32 for Shelley era. |
| `address_has_script` | boolean | Flag which shows if this address is locked by a script. |
| `payment_cred` | hash28type | The payment credential part of the Shelley address. (NULL for Byron addresses). For a script-locked address, this is the script hash. |
| `stake_address_id` | integer (64) | The StakeAddress table index for the stake address part of the Shelley address. (NULL for Byron addresses). |
| `value` | lovelace | The output value (in Lovelace) of the transaction output. |
| `data_hash` | hash32type | The hash of the transaction output datum. (NULL for Txs without scripts). |
| `multi_assets_descr` | string | This is a description of the multiassets in collateral output. Since the output is not really created, we don't need to add them in separate tables. |
| `inline_datum_id` | integer (64) | The inline datum of the output, if it has one. New in v13. |
| `reference_script_id` | integer (64) | The reference script of the output, if it has one. New in v13. |

### `ma_tx_out`

A table containing Multi-Asset transaction outputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `ident` | integer (64) | The MultiAsset table index specifying the asset. |
| `quantity` | word64type | The Multi Asset transaction output amount (denominated in the Multi Asset). |
| `tx_out_id` | integer (64) | The TxOut table index for the transaction that this Multi Asset transaction output. |

# Variant Schema

When using the `use_address_table` [configuration](https://github.com/IntersectMBO/cardano-db-sync/blob/master/doc/configuration.md#tx-out), the `tx_out` table is split into two tables: `tx_out` and `address`.
Bellow are the table documentation for this variaton. 

### `tx_out`

A table for transaction outputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `address_id` | integer (64) | The Address table index for the output address. |
| `consumed_by_tx_id` | integer (64) | The Tx table index of the transaction that consumes this transaction output. Not populated by default, can be activated via tx-out configs. |
| `data_hash` | hash32type | The hash of the transaction output datum. (NULL for Txs without scripts). |
| `index` | txindex | The index of this transaction output with the transaction. |
| `inline_datum_id` | integer (64) | The inline datum of the output, if it has one. New in v13. |
| `reference_script_id` | integer (64) | The reference script of the output, if it has one. New in v13. |
| `stake_address_id` | integer (64) |  |
| `tx_id` | integer (64) | The Tx table index of the transaction that contains this transaction output. |
| `value` | lovelace | The output value (in Lovelace) of the transaction output. |

### `collateral_tx_out`

A table for transaction collateral outputs. New in v13.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `tx_id` | integer (64) | The Address table index for the output address. |
| `index` | txindex | The index of this transaction output with the transaction. |
| `address_id` | integer (64) | The human readable encoding of the output address. Will be Base58 for Byron era addresses and Bech32 for Shelley era. |
| `stake_address_id` | integer (64) | The StakeAddress table index for the stake address part of the Shelley address. (NULL for Byron addresses). |
| `value` | lovelace | The output value (in Lovelace) of the transaction output. |
| `data_hash` | hash32type | The hash of the transaction output datum. (NULL for Txs without scripts). |
| `multi_assets_descr` | string | This is a description of the multiassets in collateral output. Since the output is not really created, we don't need to add them in separate tables. |
| `inline_datum_id` | integer (64) | The inline datum of the output, if it has one. New in v13. |
| `reference_script_id` | integer (64) | The reference script of the output, if it has one. New in v13. |

### `address`

A table for addresses that appear in outputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `address` | string | The human readable encoding of the output address. Will be Base58 for Byron era addresses and Bech32 for Shelley era. |
| `raw` | blob | The raw binary address. |
| `has_script` | boolean | Flag which shows if this address is locked by a script. |
| `payment_cred` | hash28type | The payment credential part of the Shelley address. (NULL for Byron addresses). For a script-locked address, this is the script hash. |
| `stake_address_id` | integer (64) | The StakeAddress table index for the stake address part of the Shelley address. (NULL for Byron addresses). |

### `ma_tx_out`

A table containing Multi-Asset transaction outputs.

* Primary Id: `id`

| Column name | Type | Description |
|-|-|-|
| `id` | integer (64) |  |
| `ident` | integer (64) | The MultiAsset table index specifying the asset. |
| `quantity` | word64type | The Multi Asset transaction output amount (denominated in the Multi Asset). |
| `tx_out_id` | integer (64) | The TxOut table index for the transaction that this Multi Asset transaction output. |


