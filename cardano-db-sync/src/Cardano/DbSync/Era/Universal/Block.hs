{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Universal.Block (
  insertBlockUniversal,
)
where

import Data.Bits (testBit)
import qualified Data.ByteString as BS
import Data.Either.Extra (eitherToMaybe)
import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Data.Vector as V
import qualified Data.Vector.Strict as VS
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (DijkstraEra, LedgerState (..))
import Ouroboros.Consensus.Ledger.Extended (ledgerState)
import qualified Ouroboros.Consensus.Shelley.Ledger.Ledger as Consensus

import Cardano.Binary.FixedSizeCodec (rawEncodeFixedSized)
import qualified Cardano.Crypto.Hash as Crypto
import Cardano.Crypto.Leios (LeiosCommittee, LeiosSeat (..), leiosCommitteeSeats)
import Cardano.Db.Log (LogMessage, logDebug, logInfo, logWarning)
import Cardano.Ledger.BaseTypes
import qualified Cardano.Ledger.BaseTypes as Ledger
import qualified Cardano.Ledger.Block as LedgerBlock
import Cardano.Ledger.Hashes (extractHash)
import Cardano.Ledger.Keys
import qualified Cardano.Ledger.Shelley.LedgerState as Shelley
import qualified Cardano.Ledger.State as LState
import Cardano.Logging (Trace)
import Cardano.Prelude

import qualified Cardano.Db as DB
import Cardano.DbSync.Api
import Cardano.DbSync.Api.Types (InsertOptions (..), SyncEnv (..))
import Cardano.DbSync.Cache (
  cleanCachesForTip,
  insertBlockAndCache,
  optimiseCaches,
  queryPoolKeyWithCache,
  queryPrevBlockWithCache,
 )
import Cardano.DbSync.Cache.Types (CacheAction (..), CacheStatus (..))
import Cardano.DbSync.DbEvent (liftDbLookup)
import qualified Cardano.DbSync.Era.Shelley.Generic as Generic
import Cardano.DbSync.Era.Universal.Epoch
import Cardano.DbSync.Era.Universal.Insert.Grouped
import Cardano.DbSync.Era.Universal.Insert.Pool (IsPoolMember)
import Cardano.DbSync.Era.Universal.Insert.Tx (insertTx)
import Cardano.DbSync.Error (SyncNodeError, mkSyncNodeCallStack)
import Cardano.DbSync.Ledger.Types (ApplyResult (..), CardanoLedgerState (..))
import Cardano.DbSync.OffChain
import Cardano.DbSync.Types
import Cardano.DbSync.Util

--------------------------------------------------------------------------------------------
-- Insert a universal Block.
-- This is the entry point for inserting a block into the database, used for all eras appart from Byron.
--------------------------------------------------------------------------------------------
insertBlockUniversal ::
  SyncEnv ->
  -- | Should log
  Bool ->
  -- | Within two minutes
  Bool ->
  -- | Within half hour
  Bool ->
  Generic.Block ->
  SlotDetails ->
  IsPoolMember ->
  ApplyResult ->
  ExceptT SyncNodeError DB.DbM ()
insertBlockUniversal syncEnv shouldLog withinTwoMins withinHalfHour blk details isMember applyResult = do
  -- if we're syncing within 2 mins of the tip, we clean certain caches for tip following.
  when (isSyncedWithintwoMinutes details) $ cleanCachesForTip cache
  -- Optimise caches every 100k blocks to prevent unbounded growth
  when (unBlockNo (Generic.blkBlockNo blk) `mod` 100000 == 0) $ optimiseCaches cache
  do
    pbid <- case Generic.blkPreviousHash blk of
      Nothing -> liftDbLookup mkSyncNodeCallStack $ DB.queryGenesis $ renderErrorMessage (Generic.blkEra blk) -- this is for networks that fork from Byron on epoch 0.
      Just pHash -> queryPrevBlockWithCache syncEnv pHash (renderErrorMessage (Generic.blkEra blk))
    mPhid <- queryPoolKeyWithCache syncEnv UpdateCache $ coerceKeyRole $ Generic.blkSlotLeader blk
    let epochNo = sdEpochNo details

    slid <- lift $ DB.insertSlotLeader $ Generic.mkSlotLeader (ioShelley iopts) (Generic.unKeyHashRaw $ Generic.blkSlotLeader blk) (eitherToMaybe mPhid)
    blkId <-
      insertBlockAndCache syncEnv $
        DB.Block
          { DB.blockHash = Generic.blkHash blk
          , DB.blockEpochNo = Just $ unEpochNo epochNo
          , DB.blockSlotNo = Just $ unSlotNo (Generic.blkSlotNo blk)
          , DB.blockEpochSlotNo = Just $ unEpochSlot (sdEpochSlot details)
          , DB.blockBlockNo = Just $ unBlockNo (Generic.blkBlockNo blk)
          , DB.blockPreviousId = Just pbid
          , DB.blockSlotLeaderId = slid
          , DB.blockSize = Generic.blkSize blk
          , DB.blockTime = sdSlotTime details
          , DB.blockTxCount = fromIntegral $ length (Generic.blkTxs blk)
          , DB.blockProtoMajor = protoMajor
          , DB.blockProtoMinor = protoMinor
          , -- Shelley specific
            DB.blockVrfKey = Just $ Generic.blkVrfKey blk
          , DB.blockOpCert = Just $ Generic.blkOpCert blk
          , DB.blockOpCertCounter = Just $ Generic.blkOpCertCounter blk
          , DB.blockHasLeiosCert = isJust (Generic.blkLeiosCert blk)
          , DB.blockEbAnnouncementHash = ebAnnouncementHash
          , DB.blockEbAnnouncementSize = ebAnnouncementSize
          , DB.blockEbClosureSize = ebClosureSize
          }

    -- The certificate's contents, when the body carries one. 'block.has_leios_cert'
    -- above is the same fact as a flag, for cheap filtering.
    forM_ (Generic.blkLeiosCert blk) $ \cert ->
      void . lift $
        DB.insertLeiosCert $
          DB.LeiosCert
            { DB.leiosCertBlockId = blkId
            , DB.leiosCertSignerCount = Generic.lcSignerCount cert
            , DB.leiosCertSigners = Generic.lcSigners cert
            , DB.leiosCertSignature = Generic.lcSignature cert
            }

    -- The same bitfield resolved to pools. It must be read against the committee the node
    -- validated the certificate with, which the ledger takes after the tick: on the first
    -- block of an epoch the tick has already rotated the snapshots, so the committee is
    -- the new epoch's. 'apNewLedger' is the only state that holds it; the pre-block state
    -- would still seat the previous epoch's committee. The snapshots do not move within an
    -- epoch, so for every other block the two agree.
    forM_ (Generic.blkLeiosCert blk) $ \cert ->
      whenStrictJust (apNewLedger applyResult) $
        insertLeiosCertSigners syncEnv blkId cert

    let zippedTx = zip [0 ..] (Generic.blkTxs blk)
    let insertTx' idx tx gp =
          insertTx syncEnv isMember blkId (sdEpochNo details) (Generic.blkSlotNo blk) applyResult idx tx gp (Generic.blkEra blk)
        -- Insert the top-level tx, then its Dijkstra sub-transactions, each a tx row of
        -- its own linked back by parent_tx_id. A batch that failed phase 2 applied none
        -- of them, and their hashes may clash with txs that did apply, so they are
        -- skipped; the top-level tx records the failure.
        txInserter gp (idx, tx) = do
          (topTxId, gp') <- insertTx' idx tx gp Nothing
          if not (Generic.txValidContract tx)
            then pure gp'
            else foldM (\g subTx -> snd <$> insertTx' idx subTx g (Just topTxId)) gp' (Generic.txSubTransactions tx)
    blockGroupedData <- foldM txInserter mempty zippedTx

    minIds <- insertBlockGroupedData syncEnv blockGroupedData

    when withinHalfHour $
      insertReverseIndex blkId minIds

    liftIO $ do
      let epoch = unEpochNo epochNo
          slotWithinEpoch = unEpochSlot (sdEpochSlot details)

      when (withinTwoMins && slotWithinEpoch /= 0 && unBlockNo (Generic.blkBlockNo blk) `mod` 20 == 0) $ do
        logInfo tracer $
          mconcat
            [ renderInsertName (Generic.blkEra blk)
            , ": continuing epoch "
            , textShow epoch
            , " (slot "
            , textShow slotWithinEpoch
            , "/"
            , textShow (unEpochSize $ sdEpochSize details)
            , ")"
            ]
      logger tracer $
        mconcat
          [ renderInsertName (Generic.blkEra blk)
          , ": epoch "
          , textShow (unEpochNo epochNo)
          , ", slot "
          , textShow (unSlotNo $ Generic.blkSlotNo blk)
          , ", block "
          , textShow (unBlockNo $ Generic.blkBlockNo blk)
          , ", hash "
          , renderByteArray (Generic.blkHash blk)
          ]

    whenStrictJust (apNewEpoch applyResult) $ \newEpoch -> do
      insertOnNewEpoch syncEnv blkId (Generic.blkSlotNo blk) epochNo newEpoch
      -- The committee of the epoch being entered is only in the post-tick state.
      whenStrictJust (apNewLedger applyResult) $
        insertLeiosCommittee syncEnv blkId epochNo

    insertStakeSlice syncEnv $ apStakeSlice applyResult

    when (ioGov iopts && (withinHalfHour || unBlockNo (Generic.blkBlockNo blk) `mod` 10000 == 0)) $
      lift $
        insertOffChainVoteResults tracer (envOffChainVoteResultQueue syncEnv)

    when (ioOffChainPoolData iopts && (withinHalfHour || unBlockNo (Generic.blkBlockNo blk) `mod` 10000 == 0)) $
      lift $
        insertOffChainPoolResults tracer (envOffChainPoolResultQueue syncEnv)
  where
    iopts = getInsertOptions syncEnv

    -- The endorser-block references announcement the header makes. It names an EB for a
    -- later block to certify, so it never sits on a certifying block.
    (ebAnnouncementHash, ebAnnouncementSize) = case Generic.blkEbAnnouncement blk of
      Nothing -> (Nothing, Nothing)
      Just ann ->
        ( Just . Crypto.hashToBytes . extractHash $ LedgerBlock.ebReferencesAnnouncementHash ann
        , Just $ LedgerBlock.ebReferencesAnnouncementSize ann
        )

    -- A certifying block's body is the certified EB's transaction closure, spliced in by
    -- the node's ChainSync server, so the sum over the body is that closure's size. It is
    -- the ledger's own measure -- each tx's sizeTxF plus the per-tx overhead consensus
    -- charges -- and so is directly comparable to leios_max_eb_txs_size.
    ebClosureSize
      | isJust (Generic.blkLeiosCert blk) =
          Just $ sum ((+ leiosPerTxOverhead) . Generic.txSize <$> Generic.blkTxs blk)
      | otherwise = Nothing

    -- From Dijkstra the header reports the highest major it could hard fork into and a
    -- self-reported software tag, not a protocol version. Both are stored as they came.
    (protoMajor, protoMinor) = case Generic.blkProto blk of
      Generic.BlockProtoVer pv ->
        (getVersion (Ledger.pvMajor pv), fromIntegral (Ledger.pvMinor pv))
      Generic.BlockVersionInfo vi ->
        ( fromIntegral (LedgerBlock.bhviHighestSupportedMajorVersion vi)
        , fromIntegral (LedgerBlock.bhviSelfReportedSoftwareTag vi)
        )

    logger :: Trace IO LogMessage -> Text -> IO ()
    logger
      | shouldLog = logInfo
      | withinTwoMins = logInfo
      | unBlockNo (Generic.blkBlockNo blk) `mod` 5000 == 0 = logInfo
      | otherwise = logDebug

    renderInsertName :: Generic.BlockEra -> Text
    renderInsertName eraText =
      mconcat ["Insert ", textShow eraText, " Block"]

    renderErrorMessage :: Generic.BlockEra -> Text
    renderErrorMessage eraText =
      case eraText of
        Generic.Shelley -> "insertBlockForEra"
        other -> mconcat ["insertBlockForEra(", textShow other, ")"]

    tracer :: Trace IO LogMessage
    tracer = getTrace syncEnv

    cache :: CacheStatus
    cache = envCache syncEnv

-- | Resolve a certificate's signer bitfield to the signing pools, one row per seat that
-- signed. Seat @i@ of the committee is bit @i@ of the bitfield, MSB-first within each byte
-- (the ledger's own numbering), and the committee is ordered, so seat @i@ belongs to the
-- @i@-th pool of 'committeeOrder'. The state passed in must be the one after the block was
-- applied; see the call site.
insertLeiosCertSigners ::
  SyncEnv ->
  DB.BlockId ->
  Generic.LeiosCertificate ->
  CardanoLedgerState ->
  ExceptT SyncNodeError DB.DbM ()
insertLeiosCertSigners syncEnv blkId cert newLedger =
  case committeeOrder newLedger of
    Nothing ->
      liftIO $ logWarning trce "Leios: a certificate was certified against no committee"
    Just ordered -> do
      let seated = V.fromList ordered
      forM_ (setBitsMsbFirst (Generic.lcSigners cert) (V.length seated)) $ \seat -> do
        let (poolId, _) = seated V.! seat
        ePhid <- queryPoolKeyWithCache syncEnv UpdateCache poolId
        case ePhid of
          -- A seated pool db-sync has no row for cannot be linked; the raw bitfield in
          -- leios_cert still records that the seat signed.
          Left _ ->
            liftIO $
              logWarning trce $
                "Leios: certificate signer seat " <> textShow seat <> " is a pool not in the database"
          Right phid ->
            void . lift $
              DB.insertLeiosCertSigner $
                DB.LeiosCertSigner
                  { DB.leiosCertSignerBlockId = blkId
                  , DB.leiosCertSignerSeatIndex = fromIntegral seat
                  , DB.leiosCertSignerPoolHashId = phid
                  }
  where
    trce = getTrace syncEnv

-- | Record the Leios committee at an epoch boundary: the authoritative one for the epoch
-- being entered, plus a provisional look-ahead for the next.
insertLeiosCommittee ::
  SyncEnv ->
  DB.BlockId ->
  EpochNo ->
  CardanoLedgerState ->
  ExceptT SyncNodeError DB.DbM ()
insertLeiosCommittee syncEnv blkId epochNo newLedger = do
  -- The matured set snapshot: the committee the node will validate this epoch's
  -- certificates against. It supersedes the provisional rows written for this epoch at the
  -- previous boundary.
  insertSeats (unEpochNo epochNo) False (committeeOrder newLedger)
  -- The mark snapshot gives a one-epoch look-ahead. The ledger precomputes it when the
  -- snapshot is made, but mark stake keeps moving until the boundary, so it is an estimate
  -- and is flagged as one.
  insertSeats (unEpochNo epochNo + 1) True (committeeOrderNext newLedger)
  where
    trce = getTrace syncEnv

    insertSeats _ _ Nothing = pure ()
    insertSeats _ _ (Just []) = pure ()
    insertSeats ep provisional (Just ordered) = do
      unless provisional $ lift $ DB.deleteLeiosCommitteeForEpoch ep
      forM_ (zip [0 :: Int ..] ordered) $ \(seatIx, (poolId, seat)) -> do
        ePhid <- queryPoolKeyWithCache syncEnv UpdateCache poolId
        case ePhid of
          Left _ ->
            liftIO $
              logWarning trce $
                "Leios: committee seat " <> textShow seatIx <> " is a pool not in the database"
          Right phid ->
            void . lift $
              DB.insertLeiosCommittee $
                DB.LeiosCommittee
                  { DB.leiosCommitteeBlockId = blkId
                  , DB.leiosCommitteeEpochNo = ep
                  , DB.leiosCommitteeSeatIndex = fromIntegral seatIx
                  , DB.leiosCommitteePoolHashId = phid
                  , DB.leiosCommitteeWeight = fromRational (seatWeight seat)
                  , -- Nothing when the seat is keyless: the pool registered no voting key,
                    -- or the key it registered has aged out (CIP-0164).
                    DB.leiosCommitteeBlsKey = rawEncodeFixedSized <$> strictMaybeToMaybe (seatVKey seat)
                  , DB.leiosCommitteeProvisional = provisional
                  }

-- | The committee that governs the epoch the given state is in: the matured set snapshot,
-- which is what the node validates a certificate against.
committeeOrder :: CardanoLedgerState -> Maybe [(PoolKeyHash, LeiosSeat)]
committeeOrder =
  committeeOrderFrom $ \ss ->
    let setSnap = ss ^. LState.ssStakeSetL
     in (setSnap ^. LState.ssLeiosCommitteeL, setSnap ^. LState.ssSnapShotL)

-- | The next epoch's committee, from the mark snapshot. An early estimate, stored
-- provisional; see 'insertLeiosCommittee'.
committeeOrderNext :: CardanoLedgerState -> Maybe [(PoolKeyHash, LeiosSeat)]
committeeOrderNext =
  committeeOrderFrom $ \ss ->
    let markSnap = ss ^. LState.ssStakeMarkL
     in (markSnap ^. LState.msLeiosCommitteeG, markSnap ^. LState.msSnapShotL)

-- | Pair each committee seat with the pool holding it, in seat order. A 'LeiosSeat' carries
-- the weight and the voting key but not the pool, so the pool is recovered by re-running
-- the ledger's own seating over the same snapshot: descending stake, ties by ascending pool
-- id, truncated to the committee size. Seat @i@ then lines up with pool @i@ by construction.
--
-- The extractor pulls the (committee, snapshot) pair out of the snapshots record. It cannot
-- be one lens: the set and mark snapshots are distinct types with distinct accessors.
committeeOrderFrom ::
  (LState.SnapShots DijkstraEra -> (LeiosCommittee, LState.SnapShot)) ->
  CardanoLedgerState ->
  Maybe [(PoolKeyHash, LeiosSeat)]
committeeOrderFrom extract cls =
  case ledgerState (clsState cls) of
    LedgerStateDijkstra dls ->
      let nes = Consensus.shelleyLedgerState dls
          (committee, snapShot) = extract (Shelley.esSnapshots (Shelley.nesEs nes))
          seats = VS.toList $ leiosCommitteeSeats committee
          pools =
            map LState.lcPoolId
              . take (length seats)
              . sortOn (\c -> (Down (LState.lcStake c), LState.lcPoolId c))
              . V.toList
              $ LState.leiosCandidates (LState.ssStakePoolsSnapShot snapShot)
       in Just (zip pools seats)
    _ -> Nothing

-- | Indices of the set bits of a Leios signer bitfield over @n@ seats. Mirrors the ledger's
-- own numbering: seat @i@ is byte @i `div` 8@, bit @7 - (i `mod` 8)@.
setBitsMsbFirst :: ByteString -> Int -> [Int]
setBitsMsbFirst raw n =
  [ i
  | i <- [0 .. n - 1]
  , let byteIx = i `div` 8
  , byteIx < BS.length raw
  , testBit (BS.index raw byteIx) (7 - (i `mod` 8))
  ]

-- | The per-tx overhead consensus adds on top of 'sizeTxF' when measuring a transaction
-- against block and endorser-block byte capacities (mirrors consensus' 'perTxOverhead').
leiosPerTxOverhead :: Word64
leiosPerTxOverhead = 4
