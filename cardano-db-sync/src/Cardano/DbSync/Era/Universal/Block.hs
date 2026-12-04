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
import Data.Either.Extra (eitherToMaybe)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Array.Byte (ByteArray (..))
import qualified Data.ByteString as BS
import Data.ByteString.Short (ShortByteString (SBS))
import qualified Data.ByteString.Short as SBS
import qualified Data.Vector as V
import qualified Data.Vector.Strict as VS

import Cardano.BM.Trace (Trace, logDebug, logInfo)
import Cardano.Binary (serialize')
import Cardano.Binary.FixedSizeCodec (rawEncodeFixedSized)
import Cardano.Crypto.Leios (BitField (..), LeiosCert (..), LeiosSeat (..), leiosCommitteeSeats, leiosSignatureToBytes)
import Cardano.Ledger.BaseTypes
import qualified Cardano.Ledger.BaseTypes as Ledger
import Cardano.Ledger.Keys
import qualified Cardano.Ledger.Shelley.LedgerState as Shelley
import qualified Cardano.Ledger.State as LState
import Cardano.Prelude
import qualified Cardano.Crypto.Hash as Crypto
import Cardano.Ledger.Block (ebReferencesAnnouncementHash, ebReferencesAnnouncementSize)
import Cardano.Ledger.Hashes (extractHash)
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (LedgerState (..))
import Ouroboros.Consensus.Ledger.Extended (ledgerState)
import qualified Ouroboros.Consensus.Shelley.Ledger.Ledger as Consensus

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
          , DB.blockProtoMajor = getVersion $ Ledger.pvMajor (Generic.blkProto blk)
          , DB.blockProtoMinor = fromIntegral $ Ledger.pvMinor (Generic.blkProto blk)
          , -- Shelley specific
            DB.blockVrfKey = Just $ Generic.blkVrfKey blk
          , DB.blockOpCert = Just $ Generic.blkOpCert blk
          , DB.blockOpCertCounter = Just $ Generic.blkOpCertCounter blk
          , -- Leios (Dijkstra)
            DB.blockHasLeiosCert = Generic.blkHasLeiosCert blk
          , DB.blockEbAnnouncementHash = Crypto.hashToBytes . extractHash . ebReferencesAnnouncementHash <$> Generic.blkLeiosEbAnnouncement blk
          , DB.blockEbAnnouncementSize = ebReferencesAnnouncementSize <$> Generic.blkLeiosEbAnnouncement blk
          , DB.blockLeiosCertSigners = serialize' . bitFieldToBytes . leiosCertSigners <$> Generic.blkLeiosCert blk
          , DB.blockLeiosCertSignature = leiosSignatureToBytes . leiosCertSignature <$> Generic.blkLeiosCert blk
          , -- A certifying block's body is the certified EB's tx closure (spliced in
            -- by the ChainSync server). This is the ledger's txs-size measure of it,
            -- directly comparable to maxEndorserBlockTxsSize: per-tx sizeTxF plus the
            -- 4-byte perTxOverhead the consensus DijkstraMeasure adds to each tx.
            DB.blockEbClosureSize =
              if Generic.blkHasLeiosCert blk
                then Just $ sum ((+ leiosPerTxOverhead) . Generic.txSize <$> Generic.blkTxs blk)
                else Nothing
          }

    -- Leios: resolve the cert's signer bitfield against the committee (the stake-ordered pool
    -- distribution of the parent ledger state — apOldLedger, which is exactly the committee
    -- consensus verified the cert against) and record one row per signing pool.
    forM_ (Generic.blkLeiosCert blk) $ \cert ->
      whenStrictJust (apOldLedger applyResult) $
        insertLeiosCertSigners syncEnv blkId cert

    let zippedTx = zip [0 ..] (Generic.blkTxs blk)
    let insertTx' idx tx gp parent =
          insertTx syncEnv isMember blkId (sdEpochNo details) (Generic.blkSlotNo blk) applyResult idx tx gp (Generic.blkEra blk) parent
        -- Insert the top-level tx, then its Dijkstra nested sub-transactions (each a tx row
        -- of its own, linked back via parent_tx_id).
        txInserter gp (idx, tx) = do
          (topTxId, gp') <- insertTx' idx tx gp Nothing
          foldM (\g subTx -> snd <$> insertTx' idx subTx g (Just topTxId)) gp' (Generic.txSubTransactions tx)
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
      -- Leios: at the epoch boundary, record the full committee (every seat) governing the
      -- epoch we are entering, from the matured set snapshot of the post-tick ledger state
      -- (apNewLedger) — the same snapshot the node validates this epoch's certs against.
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

    logger :: Trace IO a -> a -> IO ()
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

    tracer :: Trace IO Text
    tracer = getTrace syncEnv

    cache :: CacheStatus
    cache = envCache syncEnv

-- | Resolve a block's LeiosCert signer bitfield to the signing pools and insert one
-- 'DB.LeiosCertSigner' row per signer. The committee is read from the parent ledger
-- state's set snapshot ('ssStakeSet.ssLeiosCommittee') — exactly what the node validates
-- the cert against (ouroboros-consensus 'HasLeiosVoting DijkstraEra') — and each seat is
-- attributed to its pool via the ledger's own ranking. Seat @i@ (bit @i@, MSB-first) is
-- the @i@-th pool of that committee.
insertLeiosCertSigners ::
  SyncEnv ->
  DB.BlockId ->
  LeiosCert ->
  CardanoLedgerState ->
  ExceptT SyncNodeError DB.DbM ()
insertLeiosCertSigners syncEnv blkId cert oldLedger =
  case committeeOrder oldLedger of
    Nothing ->
      liftIO $ logInfo trce "leios-resolve: no Dijkstra committee in parent ledger state"
    Just ordered -> do
      let seats = bitFieldSetBits (leiosCertSigners cert) (length ordered)
      liftIO $
        logInfo trce $
          "leios-resolve: committee=" <> textShow (length ordered) <> " signer-seats=" <> textShow seats
      forM_ seats $ \seat ->
        case drop seat ordered of
          [] -> liftIO $ logInfo trce $ "leios-resolve: seat " <> textShow seat <> " beyond committee"
          ((poolId, _) : _) -> do
            ePhid <- queryPoolKeyWithCache syncEnv UpdateCache poolId
            case ePhid of
              Left _ ->
                liftIO $ logInfo trce $ "leios-resolve: seat " <> textShow seat <> " pool not in db"
              Right phid ->
                void $
                  lift $
                    DB.insertLeiosCertSigner $
                      DB.LeiosCertSigner
                        { DB.leiosCertSignerBlockId = blkId
                        , DB.leiosCertSignerPoolHashId = phid
                        , DB.leiosCertSignerSeatIndex = fromIntegral seat
                        }
  where
    trce = getTrace syncEnv

insertLeiosCommittee ::
  SyncEnv ->
  DB.BlockId ->
  EpochNo ->
  CardanoLedgerState ->
  ExceptT SyncNodeError DB.DbM ()
insertLeiosCommittee syncEnv blkId epochNo newLedger = do
  -- Authoritative committee for the epoch we are entering, from the matured set snapshot.
  -- Delete any provisional rows written for this epoch during the previous boundary so the
  -- final committee supersedes them.
  insertSeats (unEpochNo epochNo) False (committeeOrder newLedger)
  -- Provisional one-epoch look-ahead from the mark snapshot, labeled epoch+1. Replaced by the
  -- authoritative row above when the chain enters that epoch.
  insertSeats (unEpochNo epochNo + 1) True (committeeOrderNext newLedger)
  where
    trce = getTrace syncEnv

    insertSeats _ _ Nothing = pure ()
    insertSeats _ _ (Just []) = pure ()
    insertSeats ep prov (Just ordered) = do
      unless prov $ lift $ DB.deleteLeiosCommitteeForEpoch ep
      liftIO $
        logInfo trce $
          "leios-committee: epoch "
            <> textShow ep
            <> (if prov then " (provisional)" else "")
            <> " committee="
            <> textShow (length ordered)
            <> " sum(weight)="
            <> textShow (sum (fromRational . seatWeight . snd <$> ordered) :: Double)
      forM_ (zip [0 ..] ordered) $ \(seatIx, (poolId, lseat)) -> do
        ePhid <- queryPoolKeyWithCache syncEnv UpdateCache poolId
        case ePhid of
          Left _ ->
            liftIO $ logInfo trce $ "leios-committee: seat " <> textShow (seatIx :: Int) <> " pool not in db"
          Right phid ->
            void $
              lift $
                DB.insertLeiosCommittee $
                  DB.LeiosCommittee
                    { DB.leiosCommitteeBlockId = blkId
                    , DB.leiosCommitteeEpochNo = fromIntegral ep
                    , DB.leiosCommitteeSeatIndex = fromIntegral (seatIx :: Int)
                    , DB.leiosCommitteePoolHashId = phid
                    , DB.leiosCommitteeWeight = fromRational (seatWeight lseat)
                    , -- The honoured voting key of the seat (Nothing when the pool is seated
                      -- keyless: no key, aged-out key, or a proof of possession that failed).
                      DB.leiosCommitteeBlsVkey = rawEncodeFixedSized <$> strictMaybeToMaybe (seatVKey lseat)
                    , DB.leiosCommitteeProvisional = prov
                    }

-- | The Leios committee the ledger seated on the given stake snapshot, each seat paired
-- with its pool, in seat order. w36 selects the committee at the epoch boundary and stores
-- it in the snapshot ('ssLeiosCommittee'); a 'LeiosSeat' carries the weight and the honoured
-- voting key but not the pool id, so we recover the pool by re-running the ledger's own
-- candidate ranking ('leiosCandidates' + 'seatedLeiosCandidates') over the same snapshot —
-- seat @i@ of 'ssLeiosCommittee' then lines up with candidate @i@ by construction.
-- The @extract@ callback pulls the (committee, snapshot) pair from the SnapShots record.
-- It differs between the set and mark snapshots, which are distinct ledger types with
-- distinct accessors (SetSnapShot has the ss* lenses; MarkSnapShot has ms* fields and no
-- ssLeiosCommittee lens), so it cannot be a single lens applied uniformly.
committeeOrderFrom extract cls =
  case ledgerState (clsState cls) of
    LedgerStateDijkstra dls ->
      let nes = Consensus.shelleyLedgerState dls
          (committee, snapShot) = extract (Shelley.esSnapshots (Shelley.nesEs nes))
          seats = VS.toList $ leiosCommitteeSeats committee
          -- w42 dropped the ledger's exported 'seatedLeiosCandidates'; its seating is now
          -- inlined inside 'selectLeiosCommittee' (private). We replicate that exact order
          -- here — descending stake, ties broken by ascending pool id — over the same
          -- candidates, then take one pool per committee seat. Seat @i@ of the committee
          -- lines up with the @i@-th pool by construction.
          pools =
            map LState.lcPoolId
              . take (length seats)
              . sortOn (\c -> (Down (LState.lcStake c), LState.lcPoolId c))
              . V.toList
              $ LState.leiosCandidates (LState.ssStakePoolsSnapShot snapShot)
       in Just (zip pools seats)
    _ -> Nothing

-- The committee that governs an epoch — the matured set snapshot the node validates a
-- block's Leios cert against ('HasLeiosVoting DijkstraEra' reads ssStakeSet). Its seat
-- weights (pool share of total active stake) are fixed when the snapshot is created, so
-- reading them here matches the node exactly. This is the authoritative committee and the
-- one 'insertLeiosCertSigners' must resolve against.
committeeOrder cls =
  committeeOrderFrom
    (\ss -> let s = ss ^. LState.ssStakeSetL in (s ^. LState.ssLeiosCommitteeL, s ^. LState.ssSnapShotL))
    cls

-- The next epoch's committee, read from the mark snapshot — a one-epoch look-ahead. The
-- mark committee is precomputed once by the ledger when the snapshot is created (for the
-- epoch following), but the mark stake keeps evolving in-epoch, so this is an early
-- estimate: it is stored flagged provisional and superseded by the authoritative set-snapshot
-- row when the chain enters that epoch.
committeeOrderNext cls =
  committeeOrderFrom
    (\ss -> let m = ss ^. LState.ssStakeMarkL in (LState.msLeiosCommittee m, LState.msSnapShot m))
    cls

-- | Set-bit indices of a LeiosCert signer bitfield, MSB-first, over @n@ committee seats.
-- Mirrors the ledger's private @bitFieldMembers@: seat @i@ is byte @i \`div\` 8@, bit @7 - (i \`mod\` 8)@.
bitFieldSetBits :: BitField -> Int -> [Int]
bitFieldSetBits bf n =
  [ i
  | i <- [0 .. n - 1]
  , let byteIx = i `div` 8
  , byteIx < BS.length raw
  , testBit (BS.index raw byteIx) (7 - (i `mod` 8))
  ]
  where
    raw = bitFieldToBytes bf

-- | Raw bytes of a Leios cert signer 'BitField'. In w32+ 'BitField' is a thin
-- 'ByteArray' wrapper (the old 'encodeBitField' was dropped), so the bytes come
-- straight off the accessor.
bitFieldToBytes :: BitField -> ByteString
bitFieldToBytes (BitField (ByteArray ba)) = SBS.fromShort (SBS ba)

-- | The per-tx overhead consensus' 'txInBlockSize' adds on top of 'sizeTxF' when
-- measuring a tx against block/EB byte capacities (mirrors consensus 'perTxOverhead').
leiosPerTxOverhead :: Word64
leiosPerTxOverhead = 4
