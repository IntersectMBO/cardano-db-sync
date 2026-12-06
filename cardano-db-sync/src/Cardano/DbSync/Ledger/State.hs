{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Ledger.State (
  applyBlock,
  defaultApplyResult,
  readCurrentStateUnsafe,
  getGovExpiresAt,
  mkHasLedgerEnv,
  applyBlockAndSnapshot,
  initCardanoLedgerState,
  loadLedgerAtPoint,
  hashToAnnotation,
  getHeaderHash,
  getStakeSlice,
  findProposedCommittee,
  writeLedgerState,
  ledgerDbCurrent,

  -- * Re-exports from Snapshot
  module Cardano.DbSync.Ledger.Snapshot,
) where

import Cardano.Db.Log (LogMessage, logInfo)
import Cardano.DbSync.Api.Types (InsertOptions (..), SyncOptions (..))
import Cardano.DbSync.Config.Types
import qualified Cardano.DbSync.Era.Cardano.Util as Cardano
import qualified Cardano.DbSync.Era.Shelley.Generic as Generic
import Cardano.DbSync.Error (SyncNodeError (..), fromEitherSTM)
import Cardano.DbSync.Ledger.Event
import Cardano.DbSync.Ledger.Snapshot
import Cardano.DbSync.Ledger.Types
import Cardano.DbSync.StateQuery
import Cardano.DbSync.Types
import Cardano.DbSync.Util
import qualified Cardano.Ledger.Alonzo.PParams as Alonzo
import Cardano.Ledger.Alonzo.Scripts
import Cardano.Ledger.BaseTypes (StrictMaybe)
import qualified Cardano.Ledger.BaseTypes as Ledger
import Cardano.Ledger.Binary.Encoding (serialize')
import qualified Cardano.Ledger.Block as LedgerBlock
import Cardano.Ledger.Coin
import Cardano.Ledger.Conway.Core as Shelley
import Cardano.Ledger.Conway.Governance
import qualified Cardano.Ledger.Conway.Governance as Shelley
import qualified Cardano.Ledger.Core as LedgerCore
import Cardano.Ledger.Shelley.AdaPots (AdaPots (..), sumAdaPots)
import qualified Cardano.Ledger.Shelley.LedgerState as Shelley
import Cardano.Logging (Trace)
import Cardano.Prelude hiding (atomically)
import Cardano.Slotting.EpochInfo (EpochInfo, epochInfoEpoch)
import Cardano.Slotting.Slot (
  EpochNo (..),
  SlotNo (..),
  WithOrigin (..),
  fromWithOrigin,
 )
import qualified Codec.CBOR.Write as CBOR
import Control.Concurrent.Class.MonadSTM.Strict (
  atomically,
  newTVarIO,
  readTVar,
  writeTVar,
 )
import Control.Concurrent.STM.TBQueue (newTBQueueIO)
import Control.ResourceRegistry (runWithTempRegistry)
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Short as SBS
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Sequence.Strict (StrictSeq (..))
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import qualified Data.Strict.Maybe as Strict
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import GHC.IO.Exception (userError)
import Lens.Micro ((%~), (^.))
import Ouroboros.Consensus.Block (
  WithOrigin (..),
  blockHash,
  blockIsEBB,
  blockPrevHash,
 )
import Ouroboros.Consensus.Block.SupportsLeios (
  applyEndorserBlock,
  blockLeiosCert,
  inlineEndorserBlockTxs,
  ledgerAnnouncedLeiosPoint,
 )
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (SystemStart (..))
import Ouroboros.Consensus.Cardano.Block (ConwayEra, DijkstraEra, HardForkBlock (..), LedgerState (..))
import Ouroboros.Consensus.Cardano.CanHardFork ()
import Ouroboros.Consensus.Config (TopLevelConfig (..), configCodec, configLedger)
import Ouroboros.Consensus.HardFork.Abstract
import qualified Ouroboros.Consensus.HardFork.Combinator as Consensus
import Ouroboros.Consensus.HardFork.Combinator.Basics (LedgerState (..))
import Ouroboros.Consensus.HardFork.Combinator.State (epochInfoLedger)
import qualified Ouroboros.Consensus.HardFork.History as History
import Ouroboros.Consensus.Ledger.Abstract (LedgerResult)
import qualified Ouroboros.Consensus.Ledger.Abstract as Consensus
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerCfg (..), ExtLedgerState (..))
import Ouroboros.Consensus.Ledger.Tables (DiffMK, EmptyMK, ReadLedgerTables, ValuesMK)
import Ouroboros.Consensus.Ledger.Tables.Utils (
  applyDiffs,
  calculateDifference,
  forgetLedgerTables,
  prependDiffs,
  trackingToDiffs,
 )
import Ouroboros.Consensus.Leios.Types (
  LeiosPoint (..),
  LeiosTx (..),
  SerialisedEndorserBlock (..),
  encodeEndorserBlock,
  endorserBlockFromTxBytes,
  hashSerialisedEndorserBlock,
 )
import qualified Ouroboros.Consensus.Node.ProtocolInfo as Consensus
import Ouroboros.Consensus.Shelley.Ledger.Block
import qualified Ouroboros.Consensus.Shelley.Ledger.Ledger as Consensus
import Ouroboros.Consensus.Storage.LedgerDB.Snapshots
import Ouroboros.Consensus.Storage.LedgerDB.V2.Backend hiding (Trace)
import qualified Ouroboros.Consensus.Storage.LedgerDB.V2.InMemory as InMem
import qualified Ouroboros.Consensus.Storage.LedgerDB.V2.LSM as LSM
import Ouroboros.Consensus.Storage.LedgerDB.V2.LedgerSeq hiding (StateRef)
import Ouroboros.Network.Block (HeaderHash, Serialised (..), pointSlot)
import System.FS.API (SomeHasFS (..), mkFsPath)
import System.FS.API.Types (MountPoint (..))
import System.FS.IO (ioHasFS)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Random (genWord64, newStdGen)
import qualified "contra-tracer" Control.Tracer as Tracer

-- Note: The decision on whether a ledger-state is written to disk is based on the block number
-- rather than the slot number because while the block number is fully populated (for every block
-- other then genesis with number N there exists a block with number N - 1) whereas in the Shelley
-- era, only about 1/20 slots are occupied with blocks.
-- However, rollbacks are specified using a Point (basically a tuple of SlotNo and hash) and
-- therefore ledger states are stored in files with the SlotNo and hash in the file name.

{- HLINT ignore "Reduce duplication" -}
{- HLINT ignore "Use readTVarIO" -}

pushLedgerDB :: LedgerDB -> DbSyncStateRef -> (LedgerDB, [DbSyncStateRef])
pushLedgerDB db st =
  pruneLedgerDb
    100
    db
      { ledgerDbCheckpoints = st SSeq.<| ledgerDbCheckpoints db
      }

-- | Prune snapshots until we have at most @k@ snapshots in the LedgerDB.
-- Returns the pruned DB and the dropped DbSyncStateRefs whose handles should be closed.
pruneLedgerDb :: Word64 -> LedgerDB -> (LedgerDB, [DbSyncStateRef])
pruneLedgerDb k db =
  let (!kept, !dropped) = SSeq.splitAt (fromIntegral k) (ledgerDbCheckpoints db)
   in (db {ledgerDbCheckpoints = kept}, toList dropped)
{-# INLINE pruneLedgerDb #-}

-- | The current DbSyncStateRef at the tip of the chain
ledgerDbCurrent :: LedgerDB -> DbSyncStateRef
ledgerDbCurrent db = case ledgerDbCheckpoints db of
  sr SSeq.:<| _ -> sr
  SSeq.Empty -> panic "ledgerDbCurrent: empty LedgerDB"

mkHasLedgerEnv ::
  Trace IO LogMessage ->
  Consensus.ProtocolInfo CardanoBlock ->
  LedgerStateDir ->
  Ledger.Network ->
  Word64 ->
  SystemStart ->
  SyncOptions ->
  LedgerBackend ->
  Bool ->
  IO HasLedgerEnv
mkHasLedgerEnv trce protoInfo dir nw maxLovelaceSupply systemStart syncOptions backend ledgerOnly = do
  -- Clean up any legacy .lstate files from previous versions
  migrateOldSnapshots dir trce
  svar <- newTVarIO Strict.Nothing
  intervar <- newTVarIO Strict.Nothing
  snapQueue <- newTBQueueIO 5

  let codecConfig = configCodec $ Consensus.pInfoConfig protoInfo
      someHasFS = SomeHasFS $ ioHasFS (MountPoint $ unLedgerStateDir dir)
      snapTracer = Tracer.nullTracer -- TODO: wire up snapshot tracing
  (snapMgr, initGen, loadSnap, closeBackend) <- case backend of
    LedgerBackendInMemory -> do
      res <-
        runWithTempRegistry $
          (,())
            <$> mkResources (Proxy @CardanoBlock) Tracer.nullTracer InMem.InMemArgs someHasFS
      let sm = snapshotManager (Proxy @CardanoBlock) res codecConfig snapTracer someHasFS
          ig = do
            let initState = Consensus.pInfoInitLedger protoInfo
            createAndPopulateStateRefFromGenesis Tracer.nullTracer res initState
          ld ds = do
            eResult <-
              runExceptT $
                openStateRefFromSnapshot Tracer.nullTracer codecConfig someHasFS res ds
            case eResult of
              Left err -> pure $ Left $ textShow err
              Right (cRef, _pt) -> pure $ Right cRef
      pure (sm, ig, ld, pure ())
    LedgerBackendLSM mPath -> do
      let lsmPath = fromMaybe (unLedgerStateDir dir </> "lsm") mPath
      salt <- fst . genWord64 <$> newStdGen
      -- The HasBlockIO is rooted at lsmPath, so the session's FsPath inside it
      -- must be the empty path. Passing the full lsmPath here causes the LSM
      -- session to be created at <lsmPath>/<lsmPath>, which breaks snapshot
      -- bundling in scripts/postgresql-setup.sh (it falls back to the InMemory
      -- branch and ships an incomplete tarball; on restore db-sync then can't
      -- find the snapshot and replays from genesis).
      -- 'Nothing' is the LSM export path, which db-sync does not use.
      -- 'DiskCacheAll' is the caching default.
      let args =
            LSM.LSMArgs
              (mkFsPath [])
              Nothing
              salt
              LSM.DiskCacheAll
              (LSM.stdMkBlockIOFS lsmPath)
      res <-
        runWithTempRegistry $
          (,())
            <$> mkResources (Proxy @CardanoBlock) Tracer.nullTracer args someHasFS
      let sm = snapshotManager (Proxy @CardanoBlock) res codecConfig snapTracer someHasFS
          ig = do
            let initState = Consensus.pInfoInitLedger protoInfo
            createAndPopulateStateRefFromGenesis Tracer.nullTracer res initState
          ld ds = do
            eResult <-
              runExceptT $
                openStateRefFromSnapshot Tracer.nullTracer codecConfig someHasFS res ds
            case eResult of
              Left err -> pure $ Left $ textShow err
              Right (cRef, _pt) -> pure $ Right cRef
      -- Close the LSM session on shutdown to release the file lock.
      -- mkResources allocates the session via 'allocateTemp ... impossibleToNotTransfer',
      -- which means it is intentionally NOT closed when runWithTempRegistry exits
      -- (similar to bracketOnError). We release it explicitly here so the lock
      -- is freed even when the same process restarts db-sync (test scenario).
      let releaseLsm = releaseResources (Proxy @CardanoBlock) res
      pure (sm, ig, ld, releaseLsm)

  pure
    HasLedgerEnv
      { leTrace = trce
      , leUseLedger = ioUseLedger $ soptInsertOptions syncOptions
      , leLedgerOnly = ledgerOnly
      , leHasRewards = ioRewards $ soptInsertOptions syncOptions
      , leProtocolInfo = protoInfo
      , leDir = dir
      , leNetwork = nw
      , leMaxSupply = maxLovelaceSupply
      , leSystemStart = systemStart
      , leAbortOnPanic = soptAbortOnInvalid syncOptions
      , leSnapshotNearTipEpoch = sicNearTipEpoch $ soptSnapshotInterval syncOptions
      , leInterpreter = intervar
      , leStateVar = svar
      , leSnapshotQueue = snapQueue
      , leLedgerBackend = backend
      , leSnapshotManager = snapMgr
      , leInitGenesis = initGen
      , leLoadSnapshot = loadSnap
      , leClose = closeBackend
      }

getTopLevelconfigHasLedger :: HasLedgerEnv -> TopLevelConfig CardanoBlock
getTopLevelconfigHasLedger = Consensus.pInfoConfig . leProtocolInfo

readCurrentStateUnsafe :: HasLedgerEnv -> IO (ExtLedgerState CardanoBlock EmptyMK)
readCurrentStateUnsafe hle =
  atomically
    (clsState . srState . ledgerDbCurrent <$> readStateUnsafe hle)

-- TODO make this type safe. We make the assumption here that the first message of
-- the chainsync protocol is 'RollbackTo'.
readStateUnsafe :: HasLedgerEnv -> STM LedgerDB
readStateUnsafe env = do
  mState <- readTVar $ leStateVar env
  case mState of
    Strict.Nothing -> throwSTM $ userError "LedgerState.readStateUnsafe: Ledger state is not found"
    Strict.Just st -> pure st

applyBlockAndSnapshot :: HasLedgerEnv -> CardanoBlock -> Bool -> IO (ApplyResult, Bool)
applyBlockAndSnapshot ledgerEnv blk isCons = do
  (oldRef, appResult, pruned) <- applyBlock ledgerEnv blk
  -- 864000 seconds = 10 days; consider synced "near tip" if within 10 days of current time
  tookSnapshot <- storeSnapshotAndCleanupMaybe ledgerEnv oldRef appResult isCons (isSyncedWithinSeconds (apSlotDetails appResult) 864000)
  -- Close pruned states. If a snapshot was taken, wait for the snapshot thread
  -- to finish writing before closing, since it may still need the table handles.
  forM_ pruned $ \sr -> do
    atomically $ readTVar (srCanClose sr) >>= check
    close (srTables sr)
  pure (appResult, tookSnapshot)

-- | Apply a block: delegates to tickThenReapplyCheckHash which handles
-- LedgerDB reads, handle duplication, block application, and LedgerDB update.
-- Returns the old DbSyncStateRef (for snapshotting), ApplyResult, and pruned DbSyncStateRefs (to close).
applyBlock :: HasLedgerEnv -> CardanoBlock -> IO (DbSyncStateRef, ApplyResult, [DbSyncStateRef])
applyBlock env blk = do
  time <- getCurrentTime
  !result <-
    either throwIO pure
      =<< tickThenReapplyCheckHash
        env
        (ExtLedgerCfg (getTopLevelconfigHasLedger env))
        blk
  let (oldRef, newResult, pruned) = result
      !oldCls = srState oldRef
  -- Build ApplyResult (STM for slot details and epoch detection)
  appResult <- atomically $ do
    let ledgerEventsFull = mapMaybe (convertAuxLedgerEvent (leHasRewards env)) (Consensus.lrEvents newResult)
        (ledgerEvents, deposits) = splitDeposits ledgerEventsFull
        !rawLedgerState = clsState (Consensus.lrResult newResult)
    !details <- getSlotDetails env (ledgerState rawLedgerState) time (cardanoBlockSlotNo blk)
    !newEpoch <- fromEitherSTM $ mkOnNewEpoch (clsState oldCls) rawLedgerState (findAdaPots ledgerEvents)
    let !newLedgerState = case newEpoch of
          Just _ -> finaliseDrepDistr rawLedgerState
          Nothing -> rawLedgerState
        !newState = (Consensus.lrResult newResult) {clsState = newLedgerState}
    pure $
      if leUseLedger env
        then
          ApplyResult
            { apPrices = getPrices newState
            , apGovExpiresAfter = getGovExpiration newState
            , apPoolsRegistered = getRegisteredPools oldCls
            , apNewEpoch = maybeToStrict newEpoch
            , apOldLedger = Strict.Just oldCls
            , apNewLedger = Strict.Just newState
            , apDeposits = maybeToStrict $ Generic.getDeposits newLedgerState
            , apSlotDetails = details
            , apStakeSlice = getStakeSlice env newState False
            , apEvents = ledgerEvents
            , apGovActionState = getGovState newLedgerState
            , apDepositsMap = DepositsMap deposits
            }
        else defaultApplyResult details
  pure (oldRef, appResult, pruned)
  where
    mkOnNewEpoch :: ExtLedgerState CardanoBlock mk -> ExtLedgerState CardanoBlock mk -> Maybe AdaPots -> Either SyncNodeError (Maybe Generic.NewEpoch)
    mkOnNewEpoch oldState newState mPots = do
      -- pass on error when trying to get ledgerEpochNo
      case (prevEpochE, currEpochE) of
        (Left err, _) -> Left err
        (_, Left err) -> Left err
        (Right Nothing, Right (Just (EpochNo 0))) -> Right $ Just $ mkNewEpoch (EpochNo 0)
        (Right (Just prevEpoch), Right (Just currEpoch))
          | unEpochNo currEpoch == 1 + unEpochNo prevEpoch ->
              Right $ Just $ mkNewEpoch currEpoch
        _ -> Right Nothing
      where
        prevEpochE = ledgerEpochNo env oldState
        currEpochE = ledgerEpochNo env newState

        mkNewEpoch :: EpochNo -> Generic.NewEpoch
        mkNewEpoch currEpoch =
          Generic.NewEpoch
            { Generic.neEpoch = currEpoch
            , Generic.neIsEBB = isJust $ blockIsEBB blk
            , Generic.neAdaPots = fixUTxOPots <$> maybeToStrict mPots
            , Generic.neEpochUpdate = Generic.epochUpdate newState
            , Generic.neDRepState = maybeToStrict $ getDrepState newState
            , Generic.neEnacted = maybeToStrict $ getGovState newState
            , Generic.nePoolDistr = maybeToStrict $ Generic.getPoolDistr newState
            }

        fixUTxOPots :: AdaPots -> AdaPots
        fixUTxOPots adaPots =
          adaPots
            { utxoAdaPot =
                Coin $
                  fromIntegral (leMaxSupply env) - unCoin (sumAdaPots adaPots)
            }

    getDrepState :: ExtLedgerState CardanoBlock mk -> Maybe Generic.DrepSnapW
    getDrepState ls = case ledgerState ls of
      LedgerStateConway cls ->
        Just $ Generic.DrepSnapC $ Consensus.shelleyLedgerState cls ^. Shelley.newEpochStateDRepPulsingStateL
      LedgerStateDijkstra dls ->
        Just $ Generic.DrepSnapD $ Consensus.shelleyLedgerState dls ^. Shelley.newEpochStateDRepPulsingStateL
      _ -> Nothing

    finaliseDrepDistr :: ExtLedgerState CardanoBlock mk -> ExtLedgerState CardanoBlock mk
    finaliseDrepDistr ledger =
      ledger
        & newEpochStateT @ConwayEra
        %~ forceDRepPulsingState
          & newEpochStateT @DijkstraEra
        %~ forceDRepPulsingState

getGovState :: ExtLedgerState CardanoBlock mk -> Maybe Generic.GovStateW
getGovState ls = case ledgerState ls of
  LedgerStateConway cls ->
    Just $ Generic.GovStateC $ Consensus.shelleyLedgerState cls ^. Shelley.newEpochStateGovStateL
  LedgerStateDijkstra dls ->
    Just $ Generic.GovStateD $ Consensus.shelleyLedgerState dls ^. Shelley.newEpochStateGovStateL
  _ -> Nothing

getStakeSlice :: HasLedgerEnv -> CardanoLedgerState -> Bool -> Generic.StakeSliceRes
getStakeSlice env cls isMigration =
  case clsEpochBlockNo cls of
    EpochBlockNo n ->
      Generic.getStakeSlice
        (leProtocolInfo env)
        n
        (clsState cls)
        isMigration
    ByronEpochBlockNo -> Generic.NoSlices

storeSnapshotAndCleanupMaybe ::
  HasLedgerEnv ->
  DbSyncStateRef ->
  ApplyResult ->
  Bool ->
  SyncState ->
  IO Bool
storeSnapshotAndCleanupMaybe env oldState appResult isCons syncState =
  case maybeFromStrict (apNewEpoch appResult) of
    Just newEpoch
      | newEpochNo <- unEpochNo (Generic.neEpoch newEpoch)
      , newEpochNo > 0
      , -- Snapshot every epoch when near tip, every 10 epochs when lagging, or always for epoch >= threshold
        (isCons && syncState == SyncFollowing) || (newEpochNo `mod` 10 == 0) || newEpochNo >= leSnapshotNearTipEpoch env ->
          do
            -- TODO: Instead of newEpochNo - 1, is there any way to get the epochNo from 'lssOldState'?
            liftIO $ saveCleanupState env oldState (Just $ EpochNo $ newEpochNo - 1)
            pure True
    _ -> pure False

hashToAnnotation :: ByteString -> ByteString
hashToAnnotation = Base16.encode . BS.take 5

-- -------------------------------------------------------------------------------------------------

loadLedgerAtPoint :: HasLedgerEnv -> CardanoPoint -> IO (Either [DiskSnapshot] CardanoLedgerState)
loadLedgerAtPoint hasLedgerEnv point = do
  mLedgerDB <- atomically $ readTVar $ leStateVar hasLedgerEnv
  let (mStates, dropped) = rollbackLedger mLedgerDB
  case mStates of
    Nothing -> do
      writeLedgerState hasLedgerEnv Strict.Nothing
      closeDroppedHandles dropped
      performMajorGC
      mst <- findStateFromSnapshot hasLedgerEnv point
      case mst of
        Right sr -> do
          writeLedgerState hasLedgerEnv (Strict.Just . LedgerDB $ SSeq.singleton sr)
          logInfo (leTrace hasLedgerEnv) $ mconcat ["Found snapshot for ", renderPoint point]
          pure $ Right (srState sr)
        Left dss -> pure $ Left dss
    Just states' -> do
      logInfo (leTrace hasLedgerEnv) $ mconcat ["Found in memory ledger snapshot at ", renderPoint point]
      let ledgerDB' = LedgerDB states'
      let sr = ledgerDbCurrent ledgerDB'
      deleteNewerSnapshots hasLedgerEnv point
      writeLedgerState hasLedgerEnv $ Strict.Just ledgerDB'
      closeDroppedHandles dropped
      pure $ Right (srState sr)
  where
    -- \| Returns (kept states or Nothing, dropped states to close)
    rollbackLedger ::
      Strict.Maybe LedgerDB ->
      (Maybe (StrictSeq DbSyncStateRef), [DbSyncStateRef])
    rollbackLedger mLedgerDB = case mLedgerDB of
      Strict.Nothing -> (Nothing, [])
      Strict.Just ledgerDB ->
        let allEntries = toList $ ledgerDbCheckpoints ledgerDB
            (newer, older) =
              List.span
                (\sr -> Consensus.getTipSlot (clsState (srState sr)) > pointSlot point)
                allEntries
            kept = SSeq.fromList older
         in if SSeq.null kept
              then (Nothing, allEntries)
              else (Just kept, newer)

    -- \| Close handles from dropped states.
    -- Waits for the snapshot writer to finish if any handle is still being used.
    closeDroppedHandles :: [DbSyncStateRef] -> IO ()
    closeDroppedHandles refs = forM_ refs $ \sr -> do
      atomically $ readTVar (srCanClose sr) >>= check
      close (srTables sr)

writeLedgerState :: HasLedgerEnv -> Strict.Maybe LedgerDB -> IO ()
writeLedgerState env mLedgerDb = atomically $ writeTVar (leStateVar env) mLedgerDb

getRegisteredPools :: CardanoLedgerState -> Set.Set PoolKeyHash
getRegisteredPools st =
  case ledgerState $ clsState st of
    LedgerStateByron _ -> Set.empty
    LedgerStateShelley sts -> getRegisteredPoolShelley sts
    LedgerStateAllegra sts -> getRegisteredPoolShelley sts
    LedgerStateMary sts -> getRegisteredPoolShelley sts
    LedgerStateAlonzo ats -> getRegisteredPoolShelley ats
    LedgerStateBabbage bts -> getRegisteredPoolShelley bts
    LedgerStateConway stc -> getRegisteredPoolShelley stc
    LedgerStateDijkstra stc -> getRegisteredPoolShelley stc

getRegisteredPoolShelley ::
  forall p era mk.
  Shelley.EraCertState era =>
  LedgerState (ShelleyBlock p era) mk ->
  Set.Set PoolKeyHash
getRegisteredPoolShelley lState =
  Map.keysSet $
    let certState =
          Shelley.lsCertState $
            Shelley.esLState $
              Shelley.nesEs $
                Consensus.shelleyLedgerState lState
     in certState ^. Shelley.certPStateL . Shelley.psStakePoolsL

isByronLedger :: ExtLedgerState CardanoBlock mk -> Bool
isByronLedger st = case ledgerState st of
  LedgerStateByron _ -> True
  _ -> False

applyToEpochBlockNo :: Bool -> Bool -> EpochBlockNo -> EpochBlockNo
applyToEpochBlockNo True _ _ = ByronEpochBlockNo -- Byron era
applyToEpochBlockNo _ True _ = EpochBlockNo 0 -- Shelley+ new epoch
applyToEpochBlockNo _ _ (EpochBlockNo n) = EpochBlockNo (n + 1)
applyToEpochBlockNo _ _ ByronEpochBlockNo = EpochBlockNo 0 -- first Shelley block

ledgerEpochNo :: HasLedgerEnv -> ExtLedgerState CardanoBlock mk -> Either SyncNodeError (Maybe EpochNo)
ledgerEpochNo env cls =
  case Consensus.ledgerTipSlot (ledgerState cls) of
    Origin -> Right Nothing
    NotOrigin slot ->
      case runExcept $ epochInfoEpoch epochInfo slot of
        Left err -> Left $ SNErrLedgerState $ "unable to use slot: " <> show slot <> "to get ledgerEpochNo: " <> show err
        Right en -> Right (Just en)
  where
    epochInfo :: EpochInfo (Except Consensus.PastHorizonException)
    epochInfo = epochInfoLedger (configLedger $ getTopLevelconfigHasLedger env) (hardForkLedgerStatePerEra $ ledgerState cls)

-- | Apply a block to the current LedgerDB state. Reads the current DbSyncStateRef,
-- duplicates its handle, applies the block, pushes diffs, creates a new DbSyncStateRef,
-- and updates the LedgerDB. Returns the old DbSyncStateRef (for snapshotting),
-- the new CardanoLedgerState (for ApplyResult), and pruned DbSyncStateRefs (to close).
tickThenReapplyCheckHash ::
  HasLedgerEnv ->
  ExtLedgerCfg CardanoBlock ->
  CardanoBlock ->
  IO
    ( Either
        SyncNodeError
        ( DbSyncStateRef -- old state ref (for snapshotting)
        , LedgerResult CardanoBlock CardanoLedgerState -- new state
        , [DbSyncStateRef] -- pruned refs to close
        )
    )
tickThenReapplyCheckHash env cfg block = do
  -- Read the current state from LedgerDB
  (ledgerDB, oldRef) <- atomically $ do
    !db <- readStateUnsafe env
    pure (db, ledgerDbCurrent db)
  let !oldCls = srState oldRef
  if blockPrevHash block == Consensus.ledgerTipHash (ledgerState (clsState oldCls))
    then do
      -- Create a new handle first, then read from it
      let keys = Consensus.getBlockKeySets block
      restrictedTables <- read (srTables oldRef) (clsState oldCls) keys
      -- Attach the tables to the ledger state and apply the block
      let ledgerState' = Consensus.withLedgerTables (clsState oldCls) restrictedTables
      reapplied <- reapplyWithLeiosClosure cfg (read (srTables oldRef) (clsState oldCls)) block ledgerState'
      for reapplied $ \newLedgerResult -> do
        let newLedgerState = forgetLedgerTables $ Consensus.lrResult newLedgerResult
            isNewEpoch = case (ledgerEpochNo env (clsState oldCls), ledgerEpochNo env newLedgerState) of
              (Right oldE, Right newE) -> oldE /= newE
              _ -> False
            !newEpochBlockNo = applyToEpochBlockNo (isByronLedger newLedgerState) isNewEpoch (clsEpochBlockNo oldCls)
            -- Build pure CardanoLedgerState from result
            newCls =
              fmap
                ( \stt ->
                    CardanoLedgerState
                      { clsState = forgetLedgerTables stt
                      , clsEpochBlockNo = newEpochBlockNo
                      }
                )
                newLedgerResult
        -- Push diffs to the new handle
        newHandle <- duplicateWithDiffs (srTables oldRef) (clsState oldCls) (Consensus.lrResult newLedgerResult)
        -- Create new DbSyncStateRef and push to LedgerDB
        canClose <- newTVarIO True
        let !newRef =
              DbSyncStateRef
                { srState = Consensus.lrResult newCls
                , srTables = newHandle
                , srCanClose = canClose
                }
        let (!ledgerDB', !prunedRefs) = pushLedgerDB ledgerDB newRef
        atomically $ writeTVar (leStateVar env) (Strict.Just ledgerDB')
        pure (oldRef, newCls, prunedRefs)
    else
      pure . Left $
        SNErrLedgerState $
          mconcat
            [ "Ledger state hash mismatch. Ledger head is slot "
            , show
                ( unSlotNo $
                    fromWithOrigin
                      (SlotNo 0)
                      (Consensus.ledgerTipSlot $ ledgerState (clsState oldCls))
                )
            , " hash "
            , Text.unpack $
                renderByteArray (Cardano.unChainHash (Consensus.ledgerTipHash $ ledgerState (clsState oldCls)))
            , " but block previous hash is "
            , Text.unpack $
                renderByteArray (Cardano.unChainHash $ blockPrevHash block)
            , " and block current hash is "
            , Text.unpack $
                renderByteArray (SBS.fromShort . Consensus.getOneEraHash $ blockHash block)
            , "."
            ]

-- | The ChainSync server hands out a certifying block with its EB closure
-- inlined as the body, but the node applies the closure to the /unticked/
-- parent state and then the block with its on-wire empty body. Ticking first
-- diverges from the node whenever a certifying block opens an epoch.
--
-- 'applyEndorserBlock' drops the closure's per-tx ledger events, so closure txs
-- get no 'LedgerDeposits' and 'insertTx' falls back to deriving the deposit.
reapplyWithLeiosClosure ::
  ExtLedgerCfg CardanoBlock ->
  ReadLedgerTables IO CardanoBlock ->
  CardanoBlock ->
  ExtLedgerState CardanoBlock ValuesMK ->
  IO (Either SyncNodeError (LedgerResult CardanoBlock (ExtLedgerState CardanoBlock DiffMK)))
reapplyWithLeiosClosure cfg readTables block st =
  case blockLeiosCert block of
    Nothing -> pure . Right $ tickThenReapply block st
    -- The ChainSync server falls back to the bare block when it cannot resolve
    -- the closure; applying that would silently drop the EB's txs.
    Just _ -> case (ledgerAnnouncedLeiosPoint (ledgerState st), inlinedEndorserBlock block) of
      -- Unreachable on a valid chain: BBODY rejects a certificate with no
      -- announcement pending. Kept because this is the reapply path, where that
      -- predicate is skipped, so the only state saying an endorser block was
      -- announced is our own -- and the rebuild below is checked against it.
      (Nothing, _) ->
        pure . Left . SNErrLedgerState $
          "Certifying block with no endorser block announced: " <> blockHashStr
      -- The ChainSync server falls back to the bare block when it cannot
      -- resolve the closure; applying that would silently drop the EB's txs.
      (_, Nothing) ->
        pure . Left . SNErrLedgerState $ "Certifying block without its EB closure: " <> blockHashStr
      -- The references are derived from the inlined transactions, so they agree
      -- with them by construction and cannot catch a mis-rebuild. The
      -- announcement is the only independent witness.
      (Just announced, Just closure)
        | hashSerialisedEndorserBlock (serialisedEndorsement closure) /= pointEbHash announced ->
            pure . Left . SNErrLedgerState $
              "Rebuilt endorser block does not match the announcement for certifying block "
                <> blockHashStr
      (_, Just closure) ->
        applyEndorserBlock ledgerCfg readTables closure (forgetLedgerTables (ledgerState st)) >>= \case
          Left err ->
            pure . Left . SNErrLedgerState $
              "applyEndorserBlock failed for certifying block " <> blockHashStr <> ": " <> show err
          Right closureDiff ->
            -- The block as it is on the chain: a certifying block carries no
            -- transactions of its own, so reapply it with the body emptied.
            case inlineEndorserBlockTxs emptyClosure block of
              Left err ->
                pure . Left . SNErrLedgerState $
                  "Could not empty the body of certifying block " <> blockHashStr <> ": " <> show err
              Right bareBlock ->
                let afterClosure = applyDiffs (ledgerState st) closureDiff
                    closureDiff' = trackingToDiffs $ calculateDifference (ledgerState st) afterClosure
                 in pure . Right $
                      prependDiffs closureDiff'
                        <$> tickThenReapply bareBlock st {ledgerState = afterClosure}
  where
    ledgerCfg = configLedger $ getExtLedgerCfg cfg
    blockHashStr = Text.unpack . renderByteArray . SBS.fromShort . Consensus.getOneEraHash $ blockHash block
    tickThenReapply = Consensus.tickThenReapplyLedgerResult Consensus.ComputeLedgerEvents cfg
    emptyClosure = MkSerialisedEndorserBlock (Serialised mempty) []

-- | Rebuild the endorser block whose transactions the ChainSync server inlined
-- into a certifying block's body. The server replaces the body with the EB's
-- transactions in reference order, and a reference is just a transaction's
-- Leios hash and the length of its bytes, so the references follow from the
-- body alone.
inlinedEndorserBlock :: CardanoBlock -> Maybe SerialisedEndorserBlock
inlinedEndorserBlock block = case block of
  BlockDijkstra blk -> do
    txsBytes <- NE.nonEmpty (dijkstraTxBytes blk)
    let eb = endorserBlockFromTxBytes txsBytes
    pure $
      MkSerialisedEndorserBlock
        (Serialised . CBOR.toLazyByteString $ encodeEndorserBlock eb)
        (MkLeiosTx <$> NE.toList txsBytes)
  _ -> Nothing
  where
    dijkstraTxBytes blk =
      map (serialize' (LedgerCore.eraProtVerLow @DijkstraEra))
        . toList
        $ LedgerBlock.blockBody (shelleyBlockRaw blk) ^. LedgerCore.txSeqBlockBodyL

getHeaderHash :: HeaderHash CardanoBlock -> ByteString
getHeaderHash bh = SBS.fromShort (Consensus.getOneEraHash bh)

getSlotDetails :: HasLedgerEnv -> LedgerState CardanoBlock mk -> UTCTime -> SlotNo -> STM SlotDetails
getSlotDetails env st time slot = do
  minter <- readTVar $ leInterpreter env
  details <- case minter of
    Strict.Just inter -> case queryWith inter of
      Left _ -> queryNewInterpreter
      Right sd -> pure sd
    Strict.Nothing -> queryNewInterpreter
  pure $ details {sdCurrentTime = time}
  where
    hfConfig = configLedger $ getTopLevelconfigHasLedger env

    queryNewInterpreter :: STM SlotDetails
    queryNewInterpreter =
      let !inter = History.mkInterpreter $ hardForkSummary hfConfig st
       in case queryWith inter of
            Left err -> throwSTM err
            Right sd -> do
              writeTVar (leInterpreter env) (Strict.Just inter)
              pure sd

    queryWith :: CardanoInterpreter -> Either History.PastHorizonException SlotDetails
    queryWith inter =
      History.interpretQuery inter (querySlotDetails (leSystemStart env) slot)

getPrices :: CardanoLedgerState -> Strict.Maybe Prices
getPrices st = case ledgerState $ clsState st of
  LedgerStateAlonzo als ->
    Strict.Just
      ( Shelley.nesEs (Consensus.shelleyLedgerState als)
          ^. Shelley.curPParamsEpochStateL
            . Alonzo.ppPricesL
      )
  LedgerStateBabbage bls ->
    Strict.Just
      ( Shelley.nesEs (Consensus.shelleyLedgerState bls)
          ^. Shelley.curPParamsEpochStateL
            . Alonzo.ppPricesL
      )
  LedgerStateConway bls ->
    Strict.Just
      ( Shelley.nesEs (Consensus.shelleyLedgerState bls)
          ^. Shelley.curPParamsEpochStateL
            . Alonzo.ppPricesL
      )
  _ -> Strict.Nothing

getGovExpiration :: CardanoLedgerState -> Strict.Maybe Ledger.EpochInterval
getGovExpiration st = case ledgerState $ clsState st of
  LedgerStateConway bls ->
    Strict.Just $
      Shelley.nesEs (Consensus.shelleyLedgerState bls)
        ^. (Shelley.curPParamsEpochStateL . Shelley.ppGovActionLifetimeL)
  LedgerStateDijkstra bls ->
    Strict.Just $
      Shelley.nesEs (Consensus.shelleyLedgerState bls)
        ^. (Shelley.curPParamsEpochStateL . Shelley.ppGovActionLifetimeL)
  _ -> Strict.Nothing

findAdaPots :: [LedgerEvent] -> Maybe AdaPots
findAdaPots = go
  where
    go [] = Nothing
    go (LedgerAdaPots p : _) = Just p
    go (_ : rest) = go rest

-- | Given an committee action id and the current GovState, return the proposed committee.
-- If it's not a Committee action or is not included in the proposals, return Nothing.
findProposedCommittee :: forall era. GovActionId -> ConwayGovState era -> Either Text (Maybe (Committee era))
findProposedCommittee gaId cgs = do
  (rootCommittee, updateList) <- findRoot gaId
  computeCommittee rootCommittee updateList
  where
    ps = cgsProposals cgs
    findRoot = findRootRecursively []

    findRootRecursively :: [GovAction era] -> GovActionId -> Either Text (StrictMaybe (Committee era), [GovAction era])
    findRootRecursively acc gid = do
      gas <- fromNothing ("Didn't find proposal " <> textShow gid) $ proposalsLookupId gid ps
      let ga = pProcGovAction (gasProposalProcedure gas)
      case ga of
        NoConfidence _ -> Right (Ledger.SNothing, acc)
        UpdateCommittee Ledger.SNothing _ _ _ -> Right (cgsCommittee cgs, ga : acc)
        UpdateCommittee gpid _ _ _
          | gpid == ps ^. pRootsL . grCommitteeL . prRootL ->
              Right (cgsCommittee cgs, ga : acc)
        UpdateCommittee (Ledger.SJust gpid) _ _ _ -> findRootRecursively (ga : acc) (unGovPurposeId gpid)
        _ -> Left "Found invalid gov action referenced by committee"

    computeCommittee :: StrictMaybe (Committee era) -> [GovAction era] -> Either Text (Maybe (Committee era))
    computeCommittee sCommittee actions =
      Ledger.strictMaybeToMaybe <$> foldM applyCommitteeUpdate sCommittee actions

    applyCommitteeUpdate :: StrictMaybe (Committee era) -> GovAction era -> Either Text (StrictMaybe (Committee era))
    applyCommitteeUpdate scommittee = \case
      UpdateCommittee _ toRemove toAdd q -> Right $ Ledger.SJust $ updatedCommittee toRemove toAdd q scommittee
      _ -> Left "Unexpected gov action." -- Should never happen since the accumulator only includes UpdateCommittee
    fromNothing err = maybe (Left err) Right
