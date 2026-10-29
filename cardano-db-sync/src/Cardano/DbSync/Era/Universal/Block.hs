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

import Data.Either.Extra (eitherToMaybe)

import Cardano.Db.Log (LogMessage, logDebug, logInfo)
import Cardano.Ledger.BaseTypes
import qualified Cardano.Ledger.BaseTypes as Ledger
import qualified Cardano.Ledger.Block as LedgerBlock
import Cardano.Ledger.Keys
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
import Cardano.DbSync.Ledger.Types (ApplyResult (..))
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

    insertStakeSlice syncEnv $ apStakeSlice applyResult

    when (ioGov iopts && (withinHalfHour || unBlockNo (Generic.blkBlockNo blk) `mod` 10000 == 0)) $
      lift $
        insertOffChainVoteResults tracer (envOffChainVoteResultQueue syncEnv)

    when (ioOffChainPoolData iopts && (withinHalfHour || unBlockNo (Generic.blkBlockNo blk) `mod` 10000 == 0)) $
      lift $
        insertOffChainPoolResults tracer (envOffChainPoolResultQueue syncEnv)
  where
    iopts = getInsertOptions syncEnv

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
