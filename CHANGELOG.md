# Revision history for cardano-db-sync

## Unreleased
- Update Docker configuration to allow PostgreSQL connection details to be provided via Docker secrets or a `.pgpass` file using the `PGPASSFILE` environment variable.
- Add static binaries and docker images for aarch64-linux
- Fix duplicate off-chain vote metadata child rows re-inserted when an anchor's metadata was re-processed; insertion is now idempotent (#1966).
- Document the `http-get-json-metadata` and `test-http-get-json-metadata` tools and fix the former's usage output [#1729](https://github.com/IntersectMBO/cardano-db-sync/issues/1729).
- Add `scripts/test-value-domains.sql` to the schema-check suite (`scripts/run-schema-checks.sh`): value-range, non-negativity, recomputed-total, and duplicate/missing-row checks over a populated database ([#2135](https://github.com/IntersectMBO/cardano-db-sync/issues/2135), [#2118](https://github.com/IntersectMBO/cardano-db-sync/issues/2118), [#2155](https://github.com/IntersectMBO/cardano-db-sync/issues/2155)).
- Fix duplicate `epoch_state` rows left by a rollback across an epoch boundary; a startup migration removes duplicates, adds a `UNIQUE (epoch_no)` constraint, and the insert now upserts [#2155](https://github.com/IntersectMBO/cardano-db-sync/issues/2155).
- `cardano-db-tool` fixes: `utxo-set`/`validate` no longer crash on enterprise-address outputs; `validate` runs every check and exits non-zero on failure with clean error messages [#2163](https://github.com/IntersectMBO/cardano-db-sync/issues/2163); `report` aligns columns and formats timestamps [#2164](https://github.com/IntersectMBO/cardano-db-sync/issues/2164); and two `validate` check bugs are fixed [#2170](https://github.com/IntersectMBO/cardano-db-sync/issues/2170).
- Support the node's nested (v2) configuration format, alongside the flat (v1) one. The `Protocol` and `LastKnownBlockVersion-*` keys, which v2 drops, are now optional.
- Fix metadata being dropped as if it contained a Unicode NUL: the check matched `\\u000`, which also matches the escapes `\\u0001` through `\\u000F` that Postgres stores without complaint.
- Sanitize or drop jsonb valuues before inserting.
- Fix the per-epoch statistics attributing dropped `datum.value` rows to `redeemer_data` and vice versa.
- Roll back the database transaction when a block insert reports failure by returning `Left` rather than by throwing. Previously the runner committed it, leaving a partially written batch of blocks behind while db-sync reported the error.
- Name the migrations that actually ran at startup and summarise the rest, replacing the per-script `Migration N/M` progress lines. Restarting on an up to date database now logs six lines rather than seventy-four ([#2128](https://github.com/IntersectMBO/cardano-db-sync/issues/2128)).
- Pin dependencies to node 11.2: `ouroboros-consensus` 5.1.0.1, `cardano-ledger-dijkstra` 0.4.0.0 and the new `cardano-protocol` 0.2.0.0. db-sync still negotiates NodeToClient 23 and so stays compatible with 11.1.x nodes.
- Experimental Dijkstra era support. The schema it adds is provisional: the era is unreleased and its protocol parameters are still changing, so these columns and enum values may be renamed, re-typed or dropped in a later release without the deprecation period the rest of the schema gets, and Postgres cannot take an enum value back once added. They are NULL, or false, on every network that has not forked to Dijkstra, which today means all of them; see the note at the top of [`doc/schema.md`](doc/schema.md). What is captured: nested (sub-)transactions are stored as ordinary `tx` rows with `tx.parent_tx_id` pointing at the enclosing top-level transaction; Dijkstra certificates, script purposes (including the new `guard` purpose, for a redeemer running the script of a credential that gates a transaction, which is added to the `scriptpurposetype` enum) and Plutus V4 are recorded; governance proposals, deposits and protocol parameters are read from the Dijkstra ledger state; the Dijkstra genesis file is read from the node configuration rather than being a placeholder; and `TestDijkstraHardForkAtEpoch` is honoured when the experimental eras are enabled.
- Read the node's `ExperimentalHardForksEnabled` (or its former name `TestEnableDevelopmentHardForkEras`, defaulting to `False`) and mirror it, rather than hardcoding the maximum supported protocol version. db-sync now claims Dijkstra's protocol version only when the experimental eras are enabled and Conway's otherwise, so it will not follow a chain that the node feeding it refuses as too new; and, as in the node, `TestDijkstraHardForkAtEpoch` is only read when they are enabled. A configuration that sets both key names to different values is rejected.
- Experimental Leios support, provisional on the same terms as the Dijkstra schema above: the Leios protocol parameters are recorded per epoch on `epoch_param` and per proposal on `param_proposal` (committee size, quorum stake threshold, the announcement/vote/diffusion periods, and the endorser-block limits), and `block.has_leios_cert` marks a block whose body carries a Leios certificate. All of these are NULL or false before the Dijkstra era.
- Capture the Dijkstra protocol parameters that were previously dropped on the floor: the reference-script size limits and tiered cost curve (`max_ref_script_size_per_block`, `max_ref_script_size_per_tx`, `ref_script_cost_stride`, `ref_script_cost_multiplier`), the reference-input costs (`ref_inputs_cost_per_multi_asset_policy`, `ref_inputs_cost_per_datum_byte`), the CIP-50 pool bounds (`max_pledge_leverage`, `min_pool_margin`) and the six Peras parameters. Each is recorded on both `epoch_param` and `param_proposal`, as the other protocol parameters are, and is NULL before Dijkstra; `epoch_param` now covers every field of the Dijkstra ledger's parameter record. Experimental on the same terms as the rest of the Dijkstra schema. Two of them are optional in the ledger as well as in the database, so NULL does not distinguish "the parameter is not set" from "it is set to no value": `max_pledge_leverage` when no leverage cap is in force, and `peras_bootstrap_round` when no bootstrap round is set.
- Capture Dijkstra sub-transaction governance, which was being dropped. A nested sub-transaction body carries its own voting procedures, proposal procedures and treasury donation, but db-sync hardcoded all three empty with a comment claiming governance was top-level only in Dijkstra; it is not. Votes and proposals made inside a sub-transaction are now recorded against that sub-transaction's own `tx` row, and a proposal made there is identified by the sub-transaction's own `TxId`, which is what the ledger uses.
- Record the contents of a Dijkstra Leios certificate in a new `leios_cert` table, rather than only the `block.has_leios_cert` flag saying one was present. A certificate is an aggregate BLS signature plus a bitfield naming the committee seats that contributed to it; the table stores both, along with the number of signing seats. Experimental on the same terms as the rest of the Dijkstra schema. Peras certificates are still not captured, because in `cardano-ledger-dijkstra` 0.4.0.0 the Peras certificate in the block body is explicitly a placeholder with mocked validation, so there is nothing real to record yet.
- Capture the Leios BLS verification key a Dijkstra stake pool registration declares, as `pool_update.bls_key`. The registration certificate carries an optional BLS key plus a proof of possession that the ledger validates; the key is what seats the pool on the Leios voting committee, so it is the half kept, and the proof is not retained. NULL before Dijkstra and for any registration declaring no key. Experimental on the same terms as the rest of the Dijkstra schema.
- Add the `direct_deposit` table for Dijkstra direct deposits: lovelace paid straight into an account (a staking credential) by a transaction, with no corresponding output. It is the mirror of `withdrawal` and carries no redeemer. Captured on both top-level transactions and sub-transactions, and empty before Dijkstra. Experimental on the same terms as the rest of the Dijkstra schema.
- Capture Dijkstra transaction guards, in two new tables. A Dijkstra transaction body gates itself behind a set of credentials, each of which must either sign the transaction or have its script run: `tx_guard` holds the ones a body supplies (`guards`), in order, and `tx_required_guard` holds the ones a body requires of its enclosing top-level transaction (`requiredTopLevelGuards`), with the datum supplied for each. Both sets are captured for top-level transactions and for sub-transactions, attributed to the `tx` row of the body that carries them. A guard's script redeemer was already recorded, under the `guard` script purpose, but nothing said which credential it belonged to; `tx_guard.index` is the index that redeemer points at. Empty before Dijkstra, and experimental on the same terms as the rest of the Dijkstra schema.
- Store the JSON of a Dijkstra native script, which was being left NULL. A Dijkstra native script is a timelock script extended with a `guard` requirement naming a credential that the transaction must guard, and `cardano-ledger-dijkstra` 0.4.0.0 can serialise it; db-sync was still storing only its CBOR, so `script.json` was NULL for every native script in the era while it is populated in every earlier one. The JSON uses the same shape as the other eras, with one added script type: `{"type": "guard", "keyHash": ...}`, or `scriptHash` when the guarded credential is a script. `script.bytes` is now NULL for a Dijkstra native script, as it is in the earlier eras, since the JSON is the lossless form.
- Capture the Dijkstra account balance assertions that were being dropped, in a new `tx_account_balance_interval` table. A transaction body can require that an account's balance fall in an interval, and is only valid if it does; `starting` distinguishes a body's `accountBalanceIntervals`, checked against the account as that body is applied, from a top-level body's `startingAccountBalanceIntervals`, checked against the account as it stood before the whole transaction. Captured for top-level transactions and for sub-transactions (which carry the first set only), attributed to the `tx` row of the body that makes the assertion. This was the last Dijkstra transaction body field db-sync did not record, other than `currentTreasuryValue`, which Conway also carries and db-sync has never stored. Empty before Dijkstra, and experimental on the same terms as the rest of the Dijkstra schema.
- Fix `param_proposal`'s `pvtpp_security_group` being declared ahead of the `dvt_*` columns in the Haskell record while the migration that adds it puts it after them. Reading a `param_proposal` row with `SELECT *` therefore decoded the seventeen columns from `pvtpp_security_group` to `drep_activity` one position out, yielding wrong values for the eleven `double precision` ones and failing outright on the first non-NULL `word64type` one. Only the `cardano-chain-gen` test helper reads the table that way, and inserts were unaffected because they name their columns, so no database holds wrong data.

## 13.7.2.1
- The `epoch` table is redesigned and replaced by a view; the in-memory cache that caused [#2118](https://github.com/IntersectMBO/cardano-db-sync/issues/2118) is removed. Reads are unchanged.
- Fix `pool_relay.port` overflow [#2135](https://github.com/IntersectMBO/cardano-db-sync/issues/2135); a startup migration repairs existing rows.
- Add `--allow-private-offchain-urls` CLI flag enabling off-chain metadata fetches against private/loopback addresses. Intended for local-cluster testing only; off by default.
- Fix off-chain DRep metadata image handling: when `body.image.contentUrl` is an inline base64 data URI (`data:<mime>;base64,...`), store it verbatim in `off_chain_vote_drep_data.image_url` instead of stripping the `data:<mime>;base64,` prefix (#1966).

## 13.7.1.0
- Auto-repair `epoch.out_sum` / `epoch.fees` / `epoch.tx_count` / `epoch.blk_count` corruption introduced by issue [#2118](https://github.com/IntersectMBO/cardano-db-sync/issues/2118) in 13.7.0.0 - 13.7.0.4. A startup migration recomputes every epoch row from the underlying `tx` / `block` tables and rewrites only the rows whose stored values disagree. Adds a one-time 5-15 minute delay on the first startup after upgrade on a mainnet-sized database; subsequent restarts and fresh syncs are unaffected. Operators on older release lines who do not upgrade can apply the same fix manually via [`scripts/fix-epoch-table.sql`](scripts/fix-epoch-table.sql).

## 13.7.0.5
- Update to cardano-node 11.0.1
- Fix `epoch.out_sum` / `epoch.fees` corruption caused by numeric decoders truncating values [#2118]

## 13.7.0.4
- Restore static (musl) Linux binary; 13.7.0.3 shipped a dynamically linked binary that broke on non-NixOS systems
- Fix macOS builds
- Fix LSM path doubling when the state-dir is a relative path

## 13.7.0.3
- Migration deletes legacy zero-amount `epoch_stake` rows
- SMASH: validate `PoolMetadataHash` inputs, return 400 instead of 500
- Ledger snapshots now use the consensus directory format (`<slot>/state`, `meta`, `utxoSize`). Old snapshots are not compatible.
- Experimental: LSM-backed on-disk UTxO (opt-in via `ledger_backend` config, see [doc/configuration.md](doc/configuration.md#ledger-backend))
- Snapshots can be converted between InMemory and LSM formats (see [doc/state-snapshot.md](doc/state-snapshot.md))
- Off-chain metadata fetching (`offchain_pool_data`, `offchain_vote_data`) is now disabled by default; enable explicitly in `insert_options` if you need it
- New helper scripts under `scripts/`: `validate-epoch-table.sql`, `fix-epoch-table.sql`, and `check-and-fix-epoch-table.sh` to diagnose and repair stale rows in the `epoch` table
- Schema integrity scripts `test-uniqueness.sql` and `test-referential-integrity.sql` moved from `schema/` to `scripts/`; run all checks via `scripts/run-schema-checks.sh <dbname>`

## 13.7.0.2
- Fix slow rollbacks caused by suboptimal query plans on large tables [#2083]
- Update to cardano-node 10.7.0

## 13.7.0.1
- Complete migration from Persistent ORM to Hasql for direct PostgreSQL access.
- Improved syncing speed performance and cache efficiency
- Speed up no ledger migration pr[#1964]
- Fix duplicate pool_stat entries [#1987]. Any existing duplicate entries will be deleted by the migration
- Added insert_options "stop_at_block", which stops db-sync at a specified block.
- DBSync takes less frequent snapshots during syncing (one every 10 epochs).
- The epoch limit where the above holds can be configured with "snapshot_interval": {"near_tip_epoch": <Int>}
- Fixed `epoch_stake` missing entries for not dense epoch - affected testnets [#2044]
- Fixed pointer addresses existing on Conway [#2053]
- Improved postgres scripts and fixed snapshot restoration [#1935]
- `off_chain_vote_data` now accepts data as long as the hash matches, even if they don't parse properly [#2005]
- Fixed `off_chain_vote_data.is_valid` to not be null always. Existing nulls turned to true through a migration.

## 13.6.0.5
- Fix offchain data so it supports files up to 3MB [#1928]
- Upgrade to PostgreSQL 17
- Stop creating views and deleting them on every restart [#1950]
- Maintain less snapshots
- No longer crash if stage 1 or 2 migration have been altered
- Improvements for Address variant
- Fixes an issue where stopping the docker container results in non graceful shutdown

## 13.6.0.4
- Fixes an issue from ledger where DRep delegations could be removed under some conditions
- Fix an issue with migration from 13.5.x when consumed_tx_out config is enabled

## 13.6.0.2
- Fix rollbacks speed

## 13.6.0.1
- A new config `use_address_table` addition makes it possible to use a separate table for addresses [#1697]
- Support application/ld+json http mime type for vote metadata [#1842]
- Support fetching from ipfs, using a new config `ipfs_gateway` [#1792]
- Fix an issue with drep metadata images [#1857]
- Fix an issue with pool_stat [#1833]
- Expect pool_stat instead of pool_stats in config [#1880]
- Enacted gov_action_proposal are no longer marked as dropped
- Fix issue with `use_address_table` crashing on some networks.

## 13.5.0.2
- Fix an issue with restarts
- Fix an issue with --disable-cache not working properly [#1838]

## 13.5.0.0
- Fix a crtitical bug with committee foreign key, that could cause crashes

## 13.4.1.0
- Fix consumed_by option for Byron inputs. A migration fixes old wrong values in place. [#1821]
- Fix only-utxo preset populating the metadata instead of the multiassets

## 13.4.0.0

- Voting metadata parsing falls back to CIP-100 when CIP-108 or CIP-119 is not followed [#1779]
- Extended the voting_anchor.type anchorType with vote, committee_dereg and constitution
- Fixed `only-utxo` missing multi-assets [#1788]
- Config can now override presets [pr #1775]
- Fixed Script bytes mismatch false negative check [#1646]
- Fixed an issue where some pool metadata were missing [#1805]
- Fix: docker snapshot restoration [pr #1776]
- only_gov config preset renamed to only_governance
- only_governance now enables pool_stat

## 13.3.0.0
* Support for Conway (see schema docs)
* Fixed epoch_param missing for the first Shelley era [#1715]
* Moved command line options that filter data to the config file
* Added epoch_state table
* Added an optional feature to store CBOR serialized transactions in `tx_cbor` table [#1723]
* Added an optional feature to store pool stats per epoch transactions in `pool_stat` table
* EnableFutureGenesis is now true by default
* Added `tx.treasury_donation`

## 13.2.0.2
* Support node 8.9.x
* Add a new db-sync config field `EnableFutureGenesis`. When false or missing, the conway genesis file is ignored

## 13.2.0.1
* Added a new table `epoch_stake_progress` which indicates when `epoch_stake` is completed
* Uses the cache for the computation of `epoch` table when following
* Renamed table `instant_reward` to `reward_rest`.
* `epoch_stake` is now computed earlier, before the epoch is reached
* Exception handling and concurrency improved.
* When `--disable-ledger` is used, db-sync won't populate the `tx.deposit` field as it's too expensive
* Support for Conway (see schema docs)
* Added a `--bootstrap-tx-out` flag. Read more at `doc/configuration.md`.
* When `--consumed-tx-out` is enabled, db-sync won't populate the `tx_in` table
* Added flags `--force-tx-in` which bypasses the default behaviour mentioned above
* Migrations from consume to prune are now much faster
* References to `offline` for pool metadata are replaced by `offchain`
* Added a new table `extra_migrations`
* DBSync no longer does any query to the `tx_out` table during syncing
* Added flags `--disable-in-out`, `--disable-shelley`, `--disable-gov`, `--only-gov`, `--keep-tx-metadata`
* Move MIR from reward to instant_reward. Done with a migration.
* Remove redundant field `address_raw` of `tx_out` and `collateral_tx_out`
* Partial Conway integration. You can read more in `doc/schema.md` (tagged as Conway). Also in files
`schema/cardano-chain-gen/schema/migration-2-0032-20230815.sql` and `schema/cardano-chain-gen/schema/migration-2-0032-20230815.sql`
for the raw sql migrations.
* Removed `reward.id` field. `instant_reward` table also doesn't have an id field.

## 13.1.1.3
* Adds compatibility with node-8.0.0 [#1403] and node-8.1.1 [#1455]
* Adds compatibility with the new format of the CostModel in Alonzo genesis file [#1403]
* Adds a procedure which fixes scripts with wrong cbor [Issue #1348]
* Fixes an issue where the `ada_pots` didn't match exactly the epoch boundary [Issue #1258]
* Adds Developmental ghc-9.2 compatibility [#1404]
* Provided experimental options which turn off parts of the schema [#1379]
* Fixed an issue where `epoch` table didn't rollback [#1370]
* Fixed an issue with smash returning `InvalidUrlException` [#1353]
* Takes less snapshots, since big rollbacks are now faster
* When `--disable-ledger` is enabled a `--state-dir` is no longer required
* Added experimental extra migrations, controlled by `consumed-tx-out` and `prune-tx-out`

## 13.1.0.2
* Upgrade dependencies and integrates a fix in ledger internal data structures.
* Integrates Cardano Haskell Packages (CHaP)

## 13.1.0.0
* Avoids rollbacks on restarts, making them way faster [#1190]
* Syncing speed is increased
* Allows to migrate from previous 13.x releases without resync [#1172]
* Creates a procedure that fixes old values related to plutus data [#1214] as the first step of migration [#1278]
* Removes many unique keys that were never used [#1087]
* Delays the creation of most indexes while syncing. They are created when syncing is almost complete [#1293]
* Removed all foreign keys [#1082]
* Reworked the way that rollback works, using reverse indexes.
* Aded a new `reverse_index` table to speed up rollbacks
* Added experimental flags `skip-plutus-data-fix`, `only-plutus-data-fix`, `force-indexes` to `cardano-db-sync`
* Added experimental flags `force-indexes`, `mock-fix` for `cardano-db-tool run-migrations` command
* Fixed Stake Pool metadata fetch error exceeded 512 bytes [#1270]
* Snapshot creation no longer rollbacks to the ledger snapshot file, so it's faster
* Columns `stake_address.tx_id`, `cost_model.block_id` are removed
* Bump iohk-nix to fetch the correct config for preview and preprod respin
* Added new flag `POSTGRES_ARGS` (wih reccomended default values) to `docker-compose.yml` for customization of database settings

## 13.0.5
* Fixed an issue where `StakeAdress` cache was not cleaned up properly and could cause crashes [#1222]
* Fixed an issue where fees for txs with phase 2 failure which din't include the total_collateral fields appeared to be 0 [#1242]
* Fixed an issue where `Datum` were reserialised and could be inserted in a different CBOR format [#1214]
* Improved docker documentation
* Made disable options like `disable-ledger` easily available through docker
* Supported new networks, preview, preprod

## 13.0.4
* Bump to the latest node release.

## 13.0.3
* Integrated the fix for the missused minfee function in ledger (https://github.com/IntersectMBO/cardano-ledger/pull/2938)

## 13.0.2
* Integrated the fix of the obsolete check in the new 'Praos' protocol (https://github.com/IntersectMBO/ouroboros-network/pull/3891)

## 13.0.1
* Ensure Babbage TxOut decoder can't fail due to malformed Ptr. This bug manifests itself if db-sync is running in the Babbage era and shuts down, it has to re-sync from an Alonzo snapshot, or from Genesis if it doesn't exist. (#1181)

## 13.0.0
* Added `--disable-ledger` flag, which significantly reduces memory usage. Read more at `doc/configuration.md`.
* Reduction in memory usage.
* Reduction in sync-time.
* Added `--disable-cache` flag, which slightly reduces memory usage. Read more at `doc/configuration.md`.
* Renamed `--no-epoch-table` flag to `disable-epoch`. Read more at `doc/configuration.md`.
* Handle `PlutusV1` and `PlutusV2` scripts as seperate script types, removing old `Plutus` type
* Store CBOR serialized `Datum` and `Redeemer` via `bytes` field
* HF integration. Schema changes for new Babbage fields. (#1081).
* Improved logging. It includes some performance statistics.
* Used pulsing rewards coming from new ledger events. Also incremental stake slices.
* Extended the caches.
* `BulkOperations` which affected memory usage and rollbacks are removed.
* Removed "no-store" from metadata caching for smash (#1075)
* Added connection pools for smash, instead of opening a connection for each request. Configurable with `--pool` for admins.
* Reduced the blocks it takes for prometheus block height to be updated.
* Add docker healthchecks for postgres and cardano-node.
* Fix unique keys of `reserves`, `treasury`, `pool_update`, `pool_retire`, `stake_registration`, `stake_deregistration`, `delegation` (#1051).
* Allow to add additional migrations (indexes and views) (#1044).
* Fix smash server error "Pool is retired" for pools that don't exist. (#997)
* Fix duplicate instant rewards (#981).
* Add multiple unit tests.
* `pool_owner` now references `pool_update` instead of `pool_hash` and `tx` (#986).
* Fix handling of StakeRefPtr (#1024).
* Store `requiredSigners` (transaction extra key witnesses).
* outputs, inputs and multi asset outputs are stored in batched grouped by blocks, instead of one by one.
* Fix parameter_proposal.max_block_size (#965).
* Remove plugin System, merges 3 packages `cardano-db-sync-extended`, `cardano-sync` and `cardano-db-sync` into the last.
* Fixes on testnets that fork directly to Shelley (#953).
* Log cabal version, git hash and command line options on startuo (#1166).

## 12.0.2
* Fix PoolOfflineFetchError URL entry (#697).

## 12.0.1
* No changes.

## 12.0.0
* Note that this release requires the database to be dropped and recreated.
* Update `rewardtype` enum (used in `reward` table) to include a pool deposit refund type.
* Include `json` and (raw) `bytes` fields to `script` table.
* Add `cost_model`, `datum` and `redeemer` tables.
* Update `cost_model*` fields of `param_proposal` and `epoch_param` tables to reference `cost_model`
  table.
* Unify SQL types of epoch_stake.epoch_no and epoch.no (#811).
* Fix missing and inconsistent rewards issues (#791, #796, #805. #882, #826, #918, #921, #923, #939,
  #947).
* Handle the empty list case in insertManyUncheckedUnique (#869).
* Add a `multi_asset` table with `policy`, `name` and asset `fingerprint` columns (#868).
* Drop the `policy` and `name` columns of `ma_tx_mint` and `ma_tx_out` tables, replacing those
  columns with a reference to the `multi_asset` table.
* Stop supporting test configs which don't initiate Shelley properly.
* Fix handling of transactions which have contracts which fail second stage validation (#883).
* Update system requirements (#951).

## 11.0.4
* Fix race condition on insertion of pool offline data or error response (#806, #823, #858).

## 11.0.3
* Use same dependencies as 1.30.1 of `cardano-node`.
* Fix race condition on insertion of pool offline data or error response (#806, #823, #831).

## 11.0.2
* Fix schema documentation typo (#799).
* Fix race condition on insertion of pool offline data or error response (#806, #823).
* Fix docker issue (#810).

## 11.0.0
* Note that this release requires the database to be dropped and recreated.
* Alonzo support.
* Database changes as per cardano-db changelog.
* Add run time validation that the on-disk schema matches what the app expects (#472).
* Add partial validation of `Reward` table.

## 10.0.1
* Fix docker issue (#686).

## 10.0.0
* Note that this release requires the database to be dropped and recreated. Restoring the `db-sync`
  state can take a long time so it is possible to restore it from a snapsot file.
  See `doc/state-snapshot.md`.
* Ability to create and restore state snapshots (#613).
* Documentation updates.
* Fix network id for reward_addr in pool_update table (#546).
* Update utxo_view query (#543).
* Minor update of database schema.
* Remove `merkle_root` field from `block` table.
* Refactor/improve rollbacks (#570).
* Interleave bulk insertion (`epoch_stake`, `reward` and `orphaned_reward`) with regular insertions.
* Fetch and insert pool offline metadata.
* Update a couple of uniqueness constraints.
* Fix PoolUpdate activeEpochNo field (#610)
* Add EpochSyncTime table (#621).
* Update system requirements in Readme.hd.

## 9.0.0
* Note that this release requires the database to be dropped and recreated.
* Requires ghc-8.10.x tp build.
* Documentation updates.
* Improve DbSync API.
* Add `delegation_slot_no` column to `delegation` table to simplify a query used when populating the
  database.
* Improve the way database inserts are done.
* Fix `blk_count` column in `epoch` table for epochs without transactions (#296).
* Extract new package `cardano-sync` (which contains only the functionality require to sync the
  chain, and avoids all PostgreSQL dependencies) from `cardano-db-sync`.
* Add static (musl64) linux builds.
* Add and populate `ada_pots` table.
* Fix network id for `reward_addr` in `pool_update` table (#546).

## 8.0.0
* Note that this release requires the database to be dropped and recreated.
* Requires version 1.25.0 or later of the node.
* Documentation updates.
* Update dependencies.
* Vastly improve database rollback performance (#256, #397).
* Split the ledger state rewards into valid and invalid sets (#415, #467).
* Fix tx_count for genesis blocks (#471).
* Fix typo in database column name (Merkel -> Merkle) (#446).
* Improve logging.
* Handle case where latest ledger state file cannot be parsed (#483).
* Improve handling/naming of ledger state files.
* Fix Prometheus metrics server (#154).
* Make the port that the Prometheus metrics server listens on configurable (#488).

## 7.1.0
* Upgrading from 7.0.x will not require the database to be dropped and recreated but upgrading from
  6.0.x and earlier will require it.
* Update dependencies.
* Support for the Mary era (ie multi-asset support).
* Fix issues with transactions invalidBefore/invalidHereafter fields.

## 7.0.0
* Note that this release requires the database to be dropped and recreated.
* Update dependencies.
* Support for the Allegra era (ie support for time locking of transactions).
* Log an error if excessive rollback is required on startup. It is up to the operator to drop the
  database and restart.
* Add hash checking when maintaining ledger state and fix race condition (#398).

## 6.0.0

* Note that this release requires the database to be dropped and recreated.
* Update dependencies.
* Maintain a copy of the ledger state which contains data that is not on chain.
* Add Reward table (populated from ledger state).
* Rejig how configuration is handled (it now reads the node's config file).
* Read node config from a path relative to db-sync config (#321).
* Rename ParamUpdate table to ParamProposal.
* Fix uniqueness constraint for PoolRetire table (#306).
* Add and populate EpochParam table (for Shelley not Byron).
* Add and populate EpochStake table (#319).
* Fix handling of PersistRational DbWord64 values (#334).
* Store Bech32 encodings of two more fields (#295).
* Fix bad registeredTxId uniqueness constraint on StakeAddress (#326, #327) (this was never
  included in a release).
* Robustify handling of the Word64 types in database (#334, #351).
* Add version number CLI commands for standard and extended db-sync
* Fix incorrect hash for SlotLeader (#349).
* Fix pool_id column in reward table (#361).
* Add a stake_address_id column to the tx_out table
* Documentation updates.
* Improve the way ProtVer is stored in the database (#368).
* Fix EpochNo column of EpochStake table (#379).
* Add the epoch nonce field to the EpochParam table (#332).

## 5.0.2

* Fix handling of unsigned 64bit integer fields (#334, #335).

## 5.0.1

* Update dependencies.
* Temporary workaround for Unicode NUL character issue (#297).

## 5.0.0

* Note that this release requires the database to be dropped and recreated.
* Correct uniqueness constraint on PoolOwner (#251).
* Resurrect the 'cardano-db-tool validate' functionality.
* Rename (correct and clarify) column names in ParamUpdate table.
* Fix calculation of 'deposit' field of Tx table (#249).
* Add a 'registeredTxId' column to PoolOwner table (#281)

## 4.0.0

* Note that this release requires the database to be dropped and recreated.
* Add and populate 'tx_metadata' table.
* Insert stake deregistrations into correct table. Previously deregistrations were
  inserted into the registration table.
* For all transaction certificates, add index within the transaction (#230).
* Fix certificate ordering issues that resulted in an abort if a MIR certificate was
  found whose output was a stake address that was inserted later in the same tx (#237).
* Make sure stake_address registrations are correctly handled on rollbacks (#238).
* In 'tx_out' table, store the raw as well as rendered version of 'address' (#223).
* In 'stake_address' table, store the raw as well as rendered version (#224).
* Fix epoch start and end times in epoch table (#242).
* Make 'delegation' and 'pool_retire' tables reference 'pool_hash' table instead of 'pool_update.

## 3.1.0 -- July 2020

* * Updates to support the schema additions, see cardano-db 2.0.0 CHANGELOG.md

## 3.0.0 -- July 2020

* Note that this release requires the database to be dropped and recreated.
  It requires cardano-node 1.16 or later.
* Add support for the cardano-node in Cardano mode (#186, #188, #196)

## 2.1.0 -- July 2020

* Note that this release requires the database to be dropped and recreated
* Schema changes, see cardano-db 2.1.0 CHANGELOG.md
* Add handling of Shelley era blocks to the existing handling of Byron era blocks
* Shelley is still not fully supported
* Fix/improve the rollback handling logic

## 2.0.0 -- May 2020

* Note that this release requires the database to be dropped and recreated
* Schema changes, see cardano-db 2.0.0 CHANGELOG.md

## 1.5.0 -- April 2020

* Fix a bug related to block rollback (#61)
* Fix handling of OBFT epochs without transactions (#40)
* Add a block count column to the "epoch" cache table (#42, #46, #51)
* Add validation test for the epoch cache table (#42, #46, #51)
* Add an "Epoch" convenience VIEW to the DB schema (#31)
* Add index to the TransactionInput view (#67)
* Add support for multiple chains in a single database (#76, #77)
* Update dependencies to latest versions (#39, #55, #78)
* Improve README (#32, #38, #57, #58)
* Improve example docker config (#59)

## 1.4.0 -- March 2020

* Renamed from cardano-explorer-node to cardano-db-sync.
* Source repository renamed to cardano-db-sync.
* Improve chain sync behavior when database chain is ahead of node.
* New plugin system to allow application-specific variations (e.g. caching)
* Improve exception handling and reporting.
* Improved documentation.
* Update dependencies to latest versions.
* Use threaded RTS to avoid potential IPC problems on OSX.
* Better default logging verbosity configuration.

## 1.3.0 -- January 2020

* Update dependencies to latest versions.
* Docker image: log all runit services to stdout
* Initial documentation on how to use build and run the components in docker

## 1.2.2 -- January 2020

* Update dependencies to latest versions.

## 1.2.1 -- January 2020

* Update dependencies to latest versions.

## 1.2.0 -- December 2019

* Update to latest version of cardano-ledger, ouroboros-network,
  ouroboros-consensus, iohk-monitoring-framework, and cardano-shell libs.

## 1.1.0 -- December 2019

* Updated to latest network library version and simpler API

## 1.0.0 -- November 2019

* First release of new explorer based on new Cardano node.
* Syncs chain data from a local node into a PostgreSQL DB.
* Compatible with new Cardano node for Byron era.
