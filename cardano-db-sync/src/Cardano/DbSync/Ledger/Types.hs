{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Ledger.Types where

import Cardano.BM.Trace (Trace)
import Cardano.Binary (Decoder, Encoding, FromCBOR (..), ToCBOR (..))
import Cardano.DbSync.Config.Types (LedgerBackend (..), LedgerStateDir)
import qualified Cardano.DbSync.Era.Shelley.Generic as Generic
import Cardano.DbSync.Ledger.Event (LedgerEvent)
import Cardano.DbSync.Types (
  CardanoBlock,
  CardanoInterpreter,
  CardanoPoint,
  PoolKeyHash,
  SlotDetails,
 )
import Cardano.Ledger.Alonzo.Scripts (Prices)
import qualified Cardano.Ledger.BaseTypes as Ledger
import Cardano.Ledger.Coin (Coin)
import Cardano.Ledger.Conway.Governance
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Keys (KeyRole (..))
import Cardano.Ledger.Shelley.LedgerState (NewEpochState ())
import Cardano.Prelude hiding (atomically)
import Cardano.Slotting.Slot (
  EpochNo (..),
  SlotNo (..),
 )
import Control.Concurrent.Class.MonadSTM.Strict (
  StrictTVar,
 )
import Control.Concurrent.STM.TBQueue (TBQueue)
import qualified Data.Map.Strict as Map
import Data.SOP.Functors (Flip (..))
import Data.SOP.Strict
import qualified Data.Set as Set
import Data.Sequence.Strict (StrictSeq)
import qualified Data.Strict.Maybe as Strict
import Lens.Micro (Traversal')
import Ouroboros.Consensus.BlockchainTime.WallClock.Types (SystemStart (..))
import Ouroboros.Consensus.Cardano.Block hiding (CardanoBlock, CardanoLedgerState)
import Ouroboros.Consensus.HardFork.Combinator.Basics (LedgerState (..))
import Ouroboros.Consensus.Ledger.Abstract ()
import Ouroboros.Consensus.Ledger.Basics (EmptyMK, LedgerTables, ValuesMK)
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState (..))
import Ouroboros.Consensus.Ledger.Tables (valuesMKDecoder, valuesMKEncoder)
import Ouroboros.Consensus.Storage.LedgerDB.V2.LedgerSeq (LedgerTablesHandle (..))
import qualified Ouroboros.Consensus.Node.ProtocolInfo as Consensus
import Ouroboros.Consensus.Shelley.Ledger (LedgerState (..), ShelleyBlock)
import Data.List.NonEmpty ()
import Prelude (String, fail, id)

--------------------------------------------------------------------------
-- Ledger Types
--------------------------------------------------------------------------

data HasLedgerEnv = HasLedgerEnv
  { leTrace :: !(Trace IO Text)
  , leUseLedger :: !Bool
  , leHasRewards :: !Bool
  , leProtocolInfo :: !(Consensus.ProtocolInfo CardanoBlock)
  , leDir :: !LedgerStateDir
  , leNetwork :: !Ledger.Network
  , leMaxSupply :: !Word64
  , leSystemStart :: !SystemStart
  , leAbortOnPanic :: !Bool
  , leSnapshotNearTipEpoch :: !Word64
  , leInterpreter :: !(StrictTVar IO (Strict.Maybe CardanoInterpreter))
  , leStateVar :: !(StrictTVar IO (Strict.Maybe LedgerDB))
  , leStateWriteQueue :: !(TBQueue (FilePath, StateRef))
  , leLedgerBackend :: !LedgerBackend
  , leMkLedgerHandle ::
      ExtLedgerState CardanoBlock EmptyMK ->
      LedgerTables (ExtLedgerState CardanoBlock) ValuesMK ->
      IO (LedgerTablesHandle IO (ExtLedgerState CardanoBlock))
  , leMkLedgerHandleFromSnapshot ::
      Maybe (String -> Word64 -> IO (LedgerTablesHandle IO (ExtLedgerState CardanoBlock)))
  }

-- | Pure ledger state, stored in LedgerDB checkpoints.
-- Does not hold handle or close-related resources.
data CardanoLedgerState = CardanoLedgerState
  { clsState :: !(ExtLedgerState CardanoBlock EmptyMK)
  , clsEpochBlockNo :: !EpochBlockNo
  }

-- | Full state with handle, used during block application and snapshotting.
data StateRef = StateRef
  { srState :: !CardanoLedgerState
  , srTables :: !(LedgerTablesHandle IO (ExtLedgerState CardanoBlock))
  , srCanClose :: !(StrictTVar IO Bool)
  }

-- The height of the block in the current Epoch. We maintain this
-- data next to the ledger state and store it in the same blob file.
data EpochBlockNo
  = GenesisEpochBlockNo
  | EBBEpochBlockNo
  | EpochBlockNo !Word64

instance ToCBOR EpochBlockNo where
  toCBOR GenesisEpochBlockNo = toCBOR (0 :: Word8)
  toCBOR EBBEpochBlockNo = toCBOR (1 :: Word8)
  toCBOR (EpochBlockNo n) =
    toCBOR (2 :: Word8) <> toCBOR n

instance FromCBOR EpochBlockNo where
  fromCBOR = do
    tag :: Word8 <- fromCBOR
    case tag of
      0 -> pure GenesisEpochBlockNo
      1 -> pure EBBEpochBlockNo
      2 -> EpochBlockNo <$> fromCBOR
      n -> fail $ "unexpected EpochBlockNo value " <> show n

-- | Encode for InMemory backend v1: state + epoch + tables + utxoSize.
encodeCardanoLedgerStateInMemory ::
  (ExtLedgerState CardanoBlock EmptyMK -> Encoding) ->
  ExtLedgerState CardanoBlock EmptyMK ->
  EpochBlockNo ->
  LedgerTables (ExtLedgerState CardanoBlock) ValuesMK ->
  Word64 ->
  Encoding
encodeCardanoLedgerStateInMemory encodeExt st ebn tables utxoSz =
  mconcat
    [ encodeExt st
    , toCBOR ebn
    , valuesMKEncoder st tables
    , toCBOR utxoSz
    ]

-- | Decode for InMemory backend v0 (legacy): state + epoch + tables.
decodeCardanoLedgerStateInMemoryV0 ::
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK)) ->
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK, EpochBlockNo, LedgerTables (ExtLedgerState CardanoBlock) ValuesMK, Word64))
decodeCardanoLedgerStateInMemoryV0 decodeExt = do
  lState <- decodeExt
  eBlockNo <- fromCBOR
  lTables <- valuesMKDecoder lState
  pure (lState, eBlockNo, lTables, 0)

-- | Decode for InMemory backend v1: state + epoch + tables + utxoSize.
decodeCardanoLedgerStateInMemoryV1 ::
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK)) ->
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK, EpochBlockNo, LedgerTables (ExtLedgerState CardanoBlock) ValuesMK, Word64))
decodeCardanoLedgerStateInMemoryV1 decodeExt = do
  lState <- decodeExt
  eBlockNo <- fromCBOR
  lTables <- valuesMKDecoder lState
  utxoSz <- fromCBOR
  pure (lState, eBlockNo, lTables, utxoSz)

-- | Encode for LSM backend v1: state + epoch + utxoSize (tables are on disk).
encodeCardanoLedgerStateLSM ::
  (ExtLedgerState CardanoBlock EmptyMK -> Encoding) ->
  ExtLedgerState CardanoBlock EmptyMK ->
  EpochBlockNo ->
  Word64 ->
  Encoding
encodeCardanoLedgerStateLSM encodeExt st ebn utxoSz =
  encodeExt st <> toCBOR ebn <> toCBOR utxoSz

-- | Decode for LSM backend v0 (legacy): state + epoch only.
decodeCardanoLedgerStateLSMV0 ::
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK)) ->
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK, EpochBlockNo, Word64))
decodeCardanoLedgerStateLSMV0 decodeExt = do
  lState <- decodeExt
  eBlockNo <- fromCBOR
  pure (lState, eBlockNo, 0)

-- | Decode for LSM backend v1: state + epoch + utxoSize.
decodeCardanoLedgerStateLSMV1 ::
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK)) ->
  (forall s. Decoder s (ExtLedgerState CardanoBlock EmptyMK, EpochBlockNo, Word64))
decodeCardanoLedgerStateLSMV1 decodeExt = do
  lState <- decodeExt
  eBlockNo <- fromCBOR
  utxoSz <- fromCBOR
  pure (lState, eBlockNo, utxoSz)

-- | Which backend a snapshot was created with.
data DbSyncSnapshotBackend = SnapMem | SnapLSM
  deriving (Eq, Show)

-- | Current snapshot format version.
currentSnapshotVersion :: Word
currentSnapshotVersion = 1

ledgerBackendToSnap :: LedgerBackend -> DbSyncSnapshotBackend
ledgerBackendToSnap LedgerBackendInMemory = SnapMem
ledgerBackendToSnap (LedgerBackendLSM _) = SnapLSM

data LedgerStateFile = LedgerStateFile
  { lsfSlotNo :: !SlotNo
  , lsfHash :: !ByteString
  , lsNewEpoch :: !(Strict.Maybe EpochNo)
  , lsfBackend :: !(Maybe DbSyncSnapshotBackend) -- ^ Nothing = legacy v0
  , lsfVersion :: !Word                    -- ^ 0 for legacy, 1+ for new format
  , lsfFilePath :: !FilePath
  }
  deriving (Show)

newtype DepositsMap = DepositsMap {unDepositsMap :: Map ByteString Coin}

lookupDepositsMap :: ByteString -> DepositsMap -> Maybe Coin
lookupDepositsMap bs = Map.lookup bs . unDepositsMap

emptyDepositsMap :: DepositsMap
emptyDepositsMap = DepositsMap Map.empty

-- The result of applying a new block. This includes all the data that insertions require.
data ApplyResult = ApplyResult
  { apPrices :: !(Strict.Maybe Prices) -- prices after the block application
  , apGovExpiresAfter :: !(Strict.Maybe Ledger.EpochInterval)
  , apPoolsRegistered :: !(Set.Set PoolKeyHash) -- registered before the block application
  , apNewEpoch :: !(Strict.Maybe Generic.NewEpoch) -- Only Just for a single block at the epoch boundary
  , apOldLedger :: !(Strict.Maybe CardanoLedgerState)
  , apDeposits :: !(Strict.Maybe Generic.Deposits) -- The current required deposits
  , apSlotDetails :: !SlotDetails
  , apStakeSlice :: !Generic.StakeSliceRes
  , apEvents :: ![LedgerEvent]
  , apGovActionState :: !(Maybe (ConwayGovState ConwayEra))
  , apDepositsMap :: !DepositsMap
  }

defaultApplyResult :: SlotDetails -> ApplyResult
defaultApplyResult slotDetails =
  ApplyResult
    { apPrices = Strict.Nothing
    , apGovExpiresAfter = Strict.Nothing
    , apPoolsRegistered = Set.empty
    , apNewEpoch = Strict.Nothing
    , apOldLedger = Strict.Nothing
    , apDeposits = Strict.Nothing
    , apSlotDetails = slotDetails
    , apStakeSlice = Generic.NoSlices
    , apEvents = []
    , apGovActionState = Nothing
    , apDepositsMap = emptyDepositsMap
    }

getGovExpiresAt :: ApplyResult -> EpochNo -> Maybe EpochNo
getGovExpiresAt applyResult e = case apGovExpiresAfter applyResult of
  Strict.Just ei -> Just $ Ledger.addEpochInterval e ei
  Strict.Nothing -> Nothing

-- TODO reuse this function rom ledger after it's exported.
updatedCommittee ::
  Set.Set (Credential ColdCommitteeRole) ->
  Map.Map (Credential ColdCommitteeRole) EpochNo ->
  Ledger.UnitInterval ->
  Ledger.StrictMaybe (Committee ConwayEra) ->
  Committee ConwayEra
updatedCommittee membersToRemove membersToAdd newQuorum committee =
  case committee of
    Ledger.SNothing -> Committee membersToAdd newQuorum
    Ledger.SJust (Committee currentMembers _) ->
      let newCommitteeMembers =
            Map.union
              membersToAdd
              (currentMembers `Map.withoutKeys` membersToRemove)
       in Committee
            newCommitteeMembers
            newQuorum

-- | In-memory ledger DB. Checkpoints are stored newest-first.
-- Uses StrictSeq for strict spine and elements.
data LedgerDB = LedgerDB
  { ledgerDbCheckpoints :: !(StrictSeq StateRef)
  }

data SnapshotPoint = OnDisk LedgerStateFile | InMemory CardanoPoint

-- | Per-era pure getters and setters on @NewEpochState@. Note this is a bit of an abuse
-- of the cardano-ledger/ouroboros-consensus public APIs, because ledger state is not
-- designed to be updated this way. We are only replaying the chain, so this should be
-- safe.
class HasNewEpochState era where
  getNewEpochState :: ExtLedgerState CardanoBlock mk -> Maybe (NewEpochState era)

  applyNewEpochState ::
    NewEpochState era ->
    ExtLedgerState CardanoBlock mk ->
    ExtLedgerState CardanoBlock mk

instance HasNewEpochState ShelleyEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateShelley shelley -> Just (shelleyLedgerState shelley)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn (applyNewEpochState' st)
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* Nil

instance HasNewEpochState AllegraEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateAllegra allegra -> Just (shelleyLedgerState allegra)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn id
        :* fn (applyNewEpochState' st)
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* Nil

instance HasNewEpochState MaryEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateMary mary -> Just (shelleyLedgerState mary)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn id
        :* fn id
        :* fn (applyNewEpochState' st)
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* Nil

instance HasNewEpochState AlonzoEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateAlonzo alonzo -> Just (shelleyLedgerState alonzo)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn id
        :* fn id
        :* fn id
        :* fn (applyNewEpochState' st)
        :* fn id
        :* fn id
        :* fn id
        :* Nil

instance HasNewEpochState BabbageEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateBabbage babbage -> Just (shelleyLedgerState babbage)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn (applyNewEpochState' st)
        :* fn id
        :* fn id
        :* Nil

instance HasNewEpochState ConwayEra where
  getNewEpochState st = case ledgerState st of
    LedgerStateConway conway -> Just (shelleyLedgerState conway)
    _ -> Nothing

  applyNewEpochState st =
    hApplyExtLedgerState $
      fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn id
        :* fn (applyNewEpochState' st)
        :* fn id
        :* Nil

hApplyExtLedgerState ::
  NP (Flip LedgerState mk -.-> Flip LedgerState mk) (CardanoShelleyEras StandardCrypto) ->
  ExtLedgerState CardanoBlock mk ->
  ExtLedgerState CardanoBlock mk
hApplyExtLedgerState f ledger =
  case ledgerState ledger of
    HardForkLedgerState hfState ->
      let newHfState = hap (fn id :* f) hfState
       in updateLedgerState $ HardForkLedgerState newHfState
  where
    updateLedgerState st = ledger {ledgerState = st}

applyNewEpochState' ::
  NewEpochState era ->
  Flip LedgerState mk (ShelleyBlock proto era) ->
  Flip LedgerState mk (ShelleyBlock proto era)
applyNewEpochState' newEpochState' ledger =
  Flip $ updateNewEpochState (unFlip ledger)
  where
    updateNewEpochState l = l {shelleyLedgerState = newEpochState'}

-- | A @Traversal@ that targets the @NewEpochState@ from the extended ledger state
newEpochStateT ::
  HasNewEpochState era =>
  Traversal' (ExtLedgerState CardanoBlock mk) (NewEpochState era)
newEpochStateT f ledger =
  case getNewEpochState ledger of
    Just newEpochState' -> flip applyNewEpochState ledger <$> f newEpochState'
    Nothing -> pure ledger
