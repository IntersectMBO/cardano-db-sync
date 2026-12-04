{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.ProtoParams (
  ProtoParams (..),
  Deposits (..),
  epochProtoParams,
  getDeposits,
) where

import Cardano.DbSync.Types
import Cardano.Ledger.Alonzo.Core
import qualified Cardano.Ledger.Alonzo.Scripts as Alonzo
import Cardano.Ledger.BaseTypes (EpochInterval, UnitInterval, strictMaybeToMaybe)
import qualified Cardano.Ledger.BaseTypes as Ledger
import Cardano.Ledger.Coin (Coin (..))
import qualified Cardano.Ledger.Compactible as Ledger
import Cardano.Ledger.Conway.Core
import Cardano.Ledger.Conway.PParams (ppMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Dijkstra.PParams (
  ppLeiosAnnouncementPeriodLengthL,
  ppLeiosCommitteeSizeL,
  ppLeiosDiffusionPeriodLengthL,
  ppLeiosQuorumStakeThresholdL,
  ppLeiosVotePeriodLengthL,
  ppMaxEndorserBlockExUnitsL,
  ppMaxEndorserBlockReferencesSizeL,
  ppMaxEndorserBlockTxsSizeL,
  ppMaxPledgeLeverageL,
  ppMaxRefScriptSizePerBlockL,
  ppMaxRefScriptSizePerEndorserBlockL,
  ppMaxRefScriptSizePerTxL,
  ppMinPoolMarginL,
  ppPerasBootstrapRoundL,
  ppPerasCertBoostL,
  ppPerasHealingFactorL,
  ppPerasMinCandidateBlockAgeL,
  ppPerasQuorumThresholdSafetyMarginL,
  ppPerasTargetCommitteeSizeL,
  ppRefInputsCostPerDatumByteL,
  ppRefInputsCostPerMultiAssetByteL,
  ppRefScriptCostMultiplierL,
  ppRefScriptCostStrideL,
 )
import Cardano.Ledger.Plutus.ExUnits (unOrdExUnits)
import Cardano.Ledger.Plutus.Language (Language)
import qualified Cardano.Ledger.Shelley.LedgerState as Shelley
import Cardano.Prelude
import Cardano.Slotting.Slot (unSlotInterval)
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano (Nonce (..))
import Ouroboros.Consensus.Cardano.Block hiding (CardanoBlock)
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState (..))
import Ouroboros.Consensus.Shelley.Ledger.Block (ShelleyBlock)
import qualified Ouroboros.Consensus.Shelley.Ledger.Ledger as Consensus

data ProtoParams = ProtoParams
  { ppMinfeeA :: !Natural
  , ppMinfeeB :: !Natural
  , ppMaxBBSize :: !Word32
  , ppMaxTxSize :: !Word32
  , ppMaxBHSize :: !Word16
  , ppKeyDeposit :: !Coin
  , ppPoolDeposit :: !Coin
  , ppMaxEpoch :: !EpochInterval
  , ppOptimalPoolCount :: !Word16
  , ppInfluence :: !Rational
  , ppMonetaryExpandRate :: !UnitInterval
  , ppTreasuryGrowthRate :: !UnitInterval
  , ppDecentralisation :: !UnitInterval
  , ppExtraEntropy :: !Nonce
  , ppProtocolVersion :: !Ledger.ProtVer
  , ppMinUTxOValue :: !Coin
  , ppMinPoolCost :: !Coin
  , -- New for Alonzo.
    ppCoinsPerUtxo :: !(Maybe Coin)
  , ppCostmdls :: !(Maybe (Map Language Alonzo.CostModel))
  , ppPriceMem :: !(Maybe Rational)
  , ppPriceStep :: !(Maybe Rational)
  , ppMaxTxExMem :: !(Maybe Word64)
  , ppMaxTxExSteps :: !(Maybe Word64)
  , ppMaxBlockExMem :: !(Maybe Word64)
  , ppMaxBlockExSteps :: !(Maybe Word64)
  , ppMaxValSize :: !(Maybe Natural)
  , ppCollateralPercentage :: !(Maybe Natural)
  , ppMaxCollateralInputs :: !(Maybe Natural)
  , -- New for Conway.
    ppPoolVotingThresholds :: !(Maybe PoolVotingThresholds)
  , ppDRepVotingThresholds :: !(Maybe DRepVotingThresholds)
  , ppCommitteeMinSize :: !(Maybe Natural)
  , ppCommitteeMaxTermLength :: !(Maybe EpochInterval)
  , ppGovActionLifetime :: !(Maybe EpochInterval)
  , ppGovActionDeposit :: !(Maybe Natural)
  , ppDRepDeposit :: !(Maybe Natural)
  , ppDRepActivity :: !(Maybe EpochInterval)
  , ppMinFeeRefScriptCostPerByte :: !(Maybe Rational)
  , -- New for Dijkstra (Leios). All 'Nothing' before the Dijkstra era.
    ppLeiosCommitteeSize :: !(Maybe Word16)
  , ppLeiosQuorumStakeThreshold :: !(Maybe UnitInterval)
  , ppLeiosAnnouncementPeriodLength :: !(Maybe Word32) -- milliseconds
  , ppLeiosVotePeriodLength :: !(Maybe Word32) -- milliseconds
  , ppLeiosDiffusionPeriodLength :: !(Maybe Word32) -- milliseconds
  , ppLeiosMaxEbReferencesSize :: !(Maybe Word32)
  , ppLeiosMaxEbTxsSize :: !(Maybe Word32)
  , ppLeiosMaxEbExMem :: !(Maybe Word64)
  , ppLeiosMaxEbExSteps :: !(Maybe Word64)
  , ppLeiosMaxRefScriptSizePerEb :: !(Maybe Word32)
  , -- New for Dijkstra (reference scripts, reference inputs, CIP-50 pool bounds).
    ppMaxRefScriptSizePerBlock :: !(Maybe Word32)
  , ppMaxRefScriptSizePerTx :: !(Maybe Word32)
  , ppRefScriptCostStride :: !(Maybe Word32)
  , ppRefScriptCostMultiplier :: !(Maybe Rational)
  , -- 'Nothing' before Dijkstra, and also when Dijkstra sets no leverage cap at all.
    ppMaxPledgeLeverage :: !(Maybe Rational)
  , ppMinPoolMargin :: !(Maybe UnitInterval)
  , ppRefInputsCostPerMultiAssetByte :: !(Maybe Coin)
  , ppRefInputsCostPerDatumByte :: !(Maybe Coin)
  , -- New for Dijkstra (Peras).
    ppPerasMinCandidateBlockAge :: !(Maybe Word32)
  , ppPerasHealingFactor :: !(Maybe Rational)
  , ppPerasCertBoost :: !(Maybe Word16)
  , ppPerasTargetCommitteeSize :: !(Maybe Word16)
  , -- 'Nothing' before Dijkstra, and also when Peras has no bootstrap round set.
    ppPerasBootstrapRound :: !(Maybe Word32)
  , ppPerasQuorumThresholdSafetyMargin :: !(Maybe UnitInterval)
  }

data Deposits = Deposits
  { stakeKeyDeposit :: Coin
  , poolDeposit :: Coin
  }

epochProtoParams :: ExtLedgerState CardanoBlock mk -> Maybe ProtoParams
epochProtoParams lstate =
  case ledgerState lstate of
    LedgerStateByron _ -> Nothing
    LedgerStateShelley st -> Just $ fromShelleyParams $ getProtoParams st
    LedgerStateAllegra st -> Just $ fromShelleyParams $ getProtoParams st
    LedgerStateMary st -> Just $ fromShelleyParams $ getProtoParams st
    LedgerStateAlonzo st -> Just $ fromAlonzoParams $ getProtoParams st
    LedgerStateBabbage st -> Just $ fromBabbageParams $ getProtoParams st
    LedgerStateConway st -> Just $ fromConwayParams $ getProtoParams st
    LedgerStateDijkstra st -> Just $ fromDijkstraParams $ getProtoParams st

getProtoParams ::
  EraGov era =>
  LedgerState (ShelleyBlock p era) mk ->
  PParams era
getProtoParams st = Shelley.nesEs (Consensus.shelleyLedgerState st) ^. Shelley.curPParamsEpochStateL

getDeposits :: ExtLedgerState CardanoBlock mk -> Maybe Deposits
getDeposits lstate =
  case ledgerState lstate of
    LedgerStateByron _ -> Nothing
    LedgerStateShelley st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateAllegra st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateMary st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateAlonzo st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateBabbage st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateConway st -> Just $ getDopositsShelley $ getProtoParams st
    LedgerStateDijkstra st -> Just $ getDopositsShelley $ getProtoParams st
  where
    getDopositsShelley :: EraPParams era => PParams era -> Deposits
    getDopositsShelley pp =
      Deposits
        { stakeKeyDeposit = pp ^. ppKeyDepositL
        , poolDeposit = pp ^. ppPoolDepositL
        }

-- -------------------------------------------------------------------------------------------------

fromDijkstraParams :: PParams DijkstraEra -> ProtoParams
fromDijkstraParams params =
  ProtoParams
    { ppMinfeeA = fromIntegral . unCoin . Ledger.fromCompact . unCoinPerByte $ params ^. ppTxFeePerByteL
    , ppMinfeeB = fromIntegral . unCoin $ params ^. ppTxFeeFixedL
    , ppMaxBBSize = params ^. ppMaxBBSizeL
    , ppMaxTxSize = params ^. ppMaxTxSizeL
    , ppMaxBHSize = params ^. ppMaxBHSizeL
    , ppKeyDeposit = params ^. ppKeyDepositL
    , ppPoolDeposit = params ^. ppPoolDepositL
    , ppMaxEpoch = params ^. ppEMaxL
    , ppOptimalPoolCount = params ^. ppNOptL
    , ppInfluence = Ledger.unboundRational $ params ^. ppA0L
    , ppMonetaryExpandRate = params ^. ppRhoL
    , ppTreasuryGrowthRate = params ^. ppTauL
    , ppDecentralisation = minBound -- can't change in Babbage
    , ppExtraEntropy = NeutralNonce -- no extra entropy in Babbage
    , ppProtocolVersion = params ^. ppProtocolVersionL
    , ppMinUTxOValue = Coin 0
    , ppMinPoolCost = params ^. ppMinPoolCostL
    , ppCoinsPerUtxo = Just $ Ledger.fromCompact $ unCoinPerByte (params ^. ppCoinsPerUTxOByteL)
    , ppCostmdls = Just $ Alonzo.costModelsValid $ params ^. ppCostModelsL
    , ppPriceMem = Just . Ledger.unboundRational $ Alonzo.prMem (params ^. ppPricesL)
    , ppPriceStep = Just . Ledger.unboundRational $ Alonzo.prSteps (params ^. ppPricesL)
    , ppMaxTxExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxTxExUnitsL)
    , ppMaxTxExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxTxExUnitsL)
    , ppMaxBlockExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxBlockExUnitsL)
    , ppMaxBlockExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxBlockExUnitsL)
    , ppMaxValSize = Just $ fromIntegral $ params ^. ppMaxValSizeL
    , ppCollateralPercentage = Just $ fromIntegral $ params ^. ppCollateralPercentageL
    , ppMaxCollateralInputs = Just $ fromIntegral $ params ^. ppMaxCollateralInputsL
    , ppPoolVotingThresholds = Just $ params ^. ppPoolVotingThresholdsL
    , ppDRepVotingThresholds = Just $ params ^. ppDRepVotingThresholdsL
    , ppCommitteeMinSize = Just $ fromIntegral $ params ^. ppCommitteeMinSizeL
    , ppCommitteeMaxTermLength = Just $ params ^. ppCommitteeMaxTermLengthL
    , ppGovActionLifetime = Just $ params ^. ppGovActionLifetimeL
    , ppGovActionDeposit = Just . fromIntegral . unCoin $ params ^. ppGovActionDepositL
    , ppDRepDeposit = Just . fromIntegral . unCoin $ params ^. ppDRepDepositL
    , ppDRepActivity = Just $ params ^. ppDRepActivityL
    , ppMinFeeRefScriptCostPerByte = Just $ Ledger.unboundRational $ params ^. ppMinFeeRefScriptCostPerByteL
    , ppLeiosCommitteeSize = Just $ params ^. ppLeiosCommitteeSizeL
    , ppLeiosQuorumStakeThreshold = Just $ params ^. ppLeiosQuorumStakeThresholdL
    , ppLeiosAnnouncementPeriodLength = Just $ Ledger.unMilliseconds32 $ params ^. ppLeiosAnnouncementPeriodLengthL
    , ppLeiosVotePeriodLength = Just $ Ledger.unMilliseconds32 $ params ^. ppLeiosVotePeriodLengthL
    , ppLeiosDiffusionPeriodLength = Just $ Ledger.unMilliseconds32 $ params ^. ppLeiosDiffusionPeriodLengthL
    , ppLeiosMaxEbReferencesSize = Just $ params ^. ppMaxEndorserBlockReferencesSizeL
    , ppLeiosMaxEbTxsSize = Just $ params ^. ppMaxEndorserBlockTxsSizeL
    , ppLeiosMaxEbExMem = Just . fromIntegral $ Alonzo.exUnitsMem (unOrdExUnits (params ^. ppMaxEndorserBlockExUnitsL))
    , ppLeiosMaxEbExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (unOrdExUnits (params ^. ppMaxEndorserBlockExUnitsL))
    , ppLeiosMaxRefScriptSizePerEb = Just $ params ^. ppMaxRefScriptSizePerEndorserBlockL
    , -- Reference scripts, reference inputs and the CIP-50 pool bounds.
      ppMaxRefScriptSizePerBlock = Just $ params ^. ppMaxRefScriptSizePerBlockL
    , ppMaxRefScriptSizePerTx = Just $ params ^. ppMaxRefScriptSizePerTxL
    , ppRefScriptCostStride = Just . Ledger.unNonZero $ params ^. ppRefScriptCostStrideL
    , ppRefScriptCostMultiplier = Just . Ledger.unboundRational $ params ^. ppRefScriptCostMultiplierL
    , ppMaxPledgeLeverage = Ledger.unboundRational <$> strictMaybeToMaybe (unMaxPledgeLeverage (params ^. ppMaxPledgeLeverageL))
    , ppMinPoolMargin = Just $ params ^. ppMinPoolMarginL
    , ppRefInputsCostPerMultiAssetByte = Just . Ledger.fromCompact . unCoinPerByte $ params ^. ppRefInputsCostPerMultiAssetByteL
    , ppRefInputsCostPerDatumByte = Just . Ledger.fromCompact . unCoinPerByte $ params ^. ppRefInputsCostPerDatumByteL
    , -- Peras.
      ppPerasMinCandidateBlockAge = Just . unSlotInterval $ params ^. ppPerasMinCandidateBlockAgeL
    , ppPerasHealingFactor = Just . Ledger.unboundRational $ params ^. ppPerasHealingFactorL
    , ppPerasCertBoost = Just $ params ^. ppPerasCertBoostL
    , ppPerasTargetCommitteeSize = Just $ params ^. ppPerasTargetCommitteeSizeL
    , ppPerasBootstrapRound = strictMaybeToMaybe (params ^. ppPerasBootstrapRoundL)
    , ppPerasQuorumThresholdSafetyMargin = Just $ params ^. ppPerasQuorumThresholdSafetyMarginL
    }

fromConwayParams :: PParams ConwayEra -> ProtoParams
fromConwayParams params =
  ProtoParams
    { ppMinfeeA = fromIntegral . unCoin . Ledger.fromCompact . unCoinPerByte $ params ^. ppTxFeePerByteL
    , ppMinfeeB = fromIntegral . unCoin $ params ^. ppTxFeeFixedL
    , ppMaxBBSize = params ^. ppMaxBBSizeL
    , ppMaxTxSize = params ^. ppMaxTxSizeL
    , ppMaxBHSize = params ^. ppMaxBHSizeL
    , ppKeyDeposit = params ^. ppKeyDepositL
    , ppPoolDeposit = params ^. ppPoolDepositL
    , ppMaxEpoch = params ^. ppEMaxL
    , ppOptimalPoolCount = params ^. ppNOptL
    , ppInfluence = Ledger.unboundRational $ params ^. ppA0L
    , ppMonetaryExpandRate = params ^. ppRhoL
    , ppTreasuryGrowthRate = params ^. ppTauL
    , ppDecentralisation = minBound -- can't change in Babbage
    , ppExtraEntropy = NeutralNonce -- no extra entropy in Babbage
    , ppProtocolVersion = params ^. ppProtocolVersionL
    , ppMinUTxOValue = Coin 0
    , ppMinPoolCost = params ^. ppMinPoolCostL
    , ppCoinsPerUtxo = Just $ Ledger.fromCompact $ unCoinPerByte (params ^. ppCoinsPerUTxOByteL)
    , ppCostmdls = Just $ Alonzo.costModelsValid $ params ^. ppCostModelsL
    , ppPriceMem = Just . Ledger.unboundRational $ Alonzo.prMem (params ^. ppPricesL)
    , ppPriceStep = Just . Ledger.unboundRational $ Alonzo.prSteps (params ^. ppPricesL)
    , ppMaxTxExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxTxExUnitsL)
    , ppMaxTxExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxTxExUnitsL)
    , ppMaxBlockExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxBlockExUnitsL)
    , ppMaxBlockExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxBlockExUnitsL)
    , ppMaxValSize = Just $ fromIntegral $ params ^. ppMaxValSizeL
    , ppCollateralPercentage = Just $ fromIntegral $ params ^. ppCollateralPercentageL
    , ppMaxCollateralInputs = Just $ fromIntegral $ params ^. ppMaxCollateralInputsL
    , ppPoolVotingThresholds = Just $ params ^. ppPoolVotingThresholdsL
    , ppDRepVotingThresholds = Just $ params ^. ppDRepVotingThresholdsL
    , ppCommitteeMinSize = Just $ fromIntegral $ params ^. ppCommitteeMinSizeL
    , ppCommitteeMaxTermLength = Just $ params ^. ppCommitteeMaxTermLengthL
    , ppGovActionLifetime = Just $ params ^. ppGovActionLifetimeL
    , ppGovActionDeposit = Just . fromIntegral . unCoin $ params ^. ppGovActionDepositL
    , ppDRepDeposit = Just . fromIntegral . unCoin $ params ^. ppDRepDepositL
    , ppDRepActivity = Just $ params ^. ppDRepActivityL
    , ppMinFeeRefScriptCostPerByte = Just $ Ledger.unboundRational $ params ^. ppMinFeeRefScriptCostPerByteL
    , ppLeiosCommitteeSize = Nothing
    , ppLeiosQuorumStakeThreshold = Nothing
    , ppLeiosAnnouncementPeriodLength = Nothing
    , ppLeiosVotePeriodLength = Nothing
    , ppLeiosDiffusionPeriodLength = Nothing
    , ppLeiosMaxEbReferencesSize = Nothing
    , ppLeiosMaxEbTxsSize = Nothing
    , ppLeiosMaxEbExMem = Nothing
    , ppLeiosMaxEbExSteps = Nothing
    , ppLeiosMaxRefScriptSizePerEb = Nothing
    , ppMaxRefScriptSizePerBlock = Nothing
    , ppMaxRefScriptSizePerTx = Nothing
    , ppRefScriptCostStride = Nothing
    , ppRefScriptCostMultiplier = Nothing
    , ppMaxPledgeLeverage = Nothing
    , ppMinPoolMargin = Nothing
    , ppRefInputsCostPerMultiAssetByte = Nothing
    , ppRefInputsCostPerDatumByte = Nothing
    , ppPerasMinCandidateBlockAge = Nothing
    , ppPerasHealingFactor = Nothing
    , ppPerasCertBoost = Nothing
    , ppPerasTargetCommitteeSize = Nothing
    , ppPerasBootstrapRound = Nothing
    , ppPerasQuorumThresholdSafetyMargin = Nothing
    }

fromBabbageParams :: PParams BabbageEra -> ProtoParams
fromBabbageParams params =
  ProtoParams
    { ppMinfeeA = fromIntegral . unCoin . Ledger.fromCompact . unCoinPerByte $ params ^. ppTxFeePerByteL
    , ppMinfeeB = fromIntegral . unCoin $ params ^. ppTxFeeFixedL
    , ppMaxBBSize = params ^. ppMaxBBSizeL
    , ppMaxTxSize = params ^. ppMaxTxSizeL
    , ppMaxBHSize = params ^. ppMaxBHSizeL
    , ppKeyDeposit = params ^. ppKeyDepositL
    , ppPoolDeposit = params ^. ppPoolDepositL
    , ppMaxEpoch = params ^. ppEMaxL
    , ppOptimalPoolCount = params ^. ppNOptL
    , ppInfluence = Ledger.unboundRational $ params ^. ppA0L
    , ppMonetaryExpandRate = params ^. ppRhoL
    , ppTreasuryGrowthRate = params ^. ppTauL
    , ppDecentralisation = minBound -- can't change in Babbage
    , ppExtraEntropy = NeutralNonce -- no extra entropy in Babbage
    , ppProtocolVersion = params ^. ppProtocolVersionL
    , ppMinUTxOValue = Coin 0
    , ppMinPoolCost = params ^. ppMinPoolCostL
    , ppCoinsPerUtxo = Just $ Ledger.fromCompact $ unCoinPerByte (params ^. ppCoinsPerUTxOByteL)
    , ppCostmdls = Just $ Alonzo.costModelsValid $ params ^. ppCostModelsL
    , ppPriceMem = Just . Ledger.unboundRational $ Alonzo.prMem (params ^. ppPricesL)
    , ppPriceStep = Just . Ledger.unboundRational $ Alonzo.prSteps (params ^. ppPricesL)
    , ppMaxTxExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxTxExUnitsL)
    , ppMaxTxExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxTxExUnitsL)
    , ppMaxBlockExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxBlockExUnitsL)
    , ppMaxBlockExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxBlockExUnitsL)
    , ppMaxValSize = Just $ fromIntegral $ params ^. ppMaxValSizeL
    , ppCollateralPercentage = Just $ fromIntegral $ params ^. ppCollateralPercentageL
    , ppMaxCollateralInputs = Just $ fromIntegral $ params ^. ppMaxCollateralInputsL
    , ppPoolVotingThresholds = Nothing
    , ppDRepVotingThresholds = Nothing
    , ppCommitteeMinSize = Nothing
    , ppCommitteeMaxTermLength = Nothing
    , ppGovActionLifetime = Nothing
    , ppGovActionDeposit = Nothing
    , ppDRepDeposit = Nothing
    , ppDRepActivity = Nothing
    , ppMinFeeRefScriptCostPerByte = Nothing
    , ppLeiosCommitteeSize = Nothing
    , ppLeiosQuorumStakeThreshold = Nothing
    , ppLeiosAnnouncementPeriodLength = Nothing
    , ppLeiosVotePeriodLength = Nothing
    , ppLeiosDiffusionPeriodLength = Nothing
    , ppLeiosMaxEbReferencesSize = Nothing
    , ppLeiosMaxEbTxsSize = Nothing
    , ppLeiosMaxEbExMem = Nothing
    , ppLeiosMaxEbExSteps = Nothing
    , ppLeiosMaxRefScriptSizePerEb = Nothing
    , ppMaxRefScriptSizePerBlock = Nothing
    , ppMaxRefScriptSizePerTx = Nothing
    , ppRefScriptCostStride = Nothing
    , ppRefScriptCostMultiplier = Nothing
    , ppMaxPledgeLeverage = Nothing
    , ppMinPoolMargin = Nothing
    , ppRefInputsCostPerMultiAssetByte = Nothing
    , ppRefInputsCostPerDatumByte = Nothing
    , ppPerasMinCandidateBlockAge = Nothing
    , ppPerasHealingFactor = Nothing
    , ppPerasCertBoost = Nothing
    , ppPerasTargetCommitteeSize = Nothing
    , ppPerasBootstrapRound = Nothing
    , ppPerasQuorumThresholdSafetyMargin = Nothing
    }

fromAlonzoParams :: PParams AlonzoEra -> ProtoParams
fromAlonzoParams params =
  ProtoParams
    { ppMinfeeA = fromIntegral . unCoin . Ledger.fromCompact . unCoinPerByte $ params ^. ppTxFeePerByteL
    , ppMinfeeB = fromIntegral . unCoin $ params ^. ppTxFeeFixedL
    , ppMaxBBSize = params ^. ppMaxBBSizeL
    , ppMaxTxSize = params ^. ppMaxTxSizeL
    , ppMaxBHSize = params ^. ppMaxBHSizeL
    , ppKeyDeposit = params ^. ppKeyDepositL
    , ppPoolDeposit = params ^. ppPoolDepositL
    , ppMaxEpoch = params ^. ppEMaxL
    , ppOptimalPoolCount = params ^. ppNOptL
    , ppInfluence = Ledger.unboundRational $ params ^. ppA0L
    , ppMonetaryExpandRate = params ^. ppRhoL
    , ppTreasuryGrowthRate = params ^. ppTauL
    , ppDecentralisation = params ^. ppDL
    , ppExtraEntropy = params ^. ppExtraEntropyL
    , ppProtocolVersion = params ^. ppProtocolVersionL
    , ppMinUTxOValue = Coin 0
    , ppMinPoolCost = params ^. ppMinPoolCostL
    , ppCoinsPerUtxo = Just $ unCoinPerWord (params ^. ppCoinsPerUTxOWordL)
    , ppCostmdls = Just $ Alonzo.costModelsValid $ params ^. ppCostModelsL
    , ppPriceMem = Just . Ledger.unboundRational $ Alonzo.prMem (params ^. ppPricesL)
    , ppPriceStep = Just . Ledger.unboundRational $ Alonzo.prSteps (params ^. ppPricesL)
    , ppMaxTxExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxTxExUnitsL)
    , ppMaxTxExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxTxExUnitsL)
    , ppMaxBlockExMem = Just . fromIntegral $ Alonzo.exUnitsMem (params ^. ppMaxBlockExUnitsL)
    , ppMaxBlockExSteps = Just . fromIntegral $ Alonzo.exUnitsSteps (params ^. ppMaxBlockExUnitsL)
    , ppMaxValSize = Just $ fromIntegral $ params ^. ppMaxValSizeL
    , ppCollateralPercentage = Just $ fromIntegral $ params ^. ppCollateralPercentageL
    , ppMaxCollateralInputs = Just $ fromIntegral $ params ^. ppMaxCollateralInputsL
    , ppPoolVotingThresholds = Nothing
    , ppDRepVotingThresholds = Nothing
    , ppCommitteeMinSize = Nothing
    , ppCommitteeMaxTermLength = Nothing
    , ppGovActionLifetime = Nothing
    , ppGovActionDeposit = Nothing
    , ppDRepDeposit = Nothing
    , ppDRepActivity = Nothing
    , ppMinFeeRefScriptCostPerByte = Nothing
    , ppLeiosCommitteeSize = Nothing
    , ppLeiosQuorumStakeThreshold = Nothing
    , ppLeiosAnnouncementPeriodLength = Nothing
    , ppLeiosVotePeriodLength = Nothing
    , ppLeiosDiffusionPeriodLength = Nothing
    , ppLeiosMaxEbReferencesSize = Nothing
    , ppLeiosMaxEbTxsSize = Nothing
    , ppLeiosMaxEbExMem = Nothing
    , ppLeiosMaxEbExSteps = Nothing
    , ppLeiosMaxRefScriptSizePerEb = Nothing
    , ppMaxRefScriptSizePerBlock = Nothing
    , ppMaxRefScriptSizePerTx = Nothing
    , ppRefScriptCostStride = Nothing
    , ppRefScriptCostMultiplier = Nothing
    , ppMaxPledgeLeverage = Nothing
    , ppMinPoolMargin = Nothing
    , ppRefInputsCostPerMultiAssetByte = Nothing
    , ppRefInputsCostPerDatumByte = Nothing
    , ppPerasMinCandidateBlockAge = Nothing
    , ppPerasHealingFactor = Nothing
    , ppPerasCertBoost = Nothing
    , ppPerasTargetCommitteeSize = Nothing
    , ppPerasBootstrapRound = Nothing
    , ppPerasQuorumThresholdSafetyMargin = Nothing
    }

fromShelleyParams :: (ProtVerAtMost era 6, ProtVerAtMost era 4, EraPParams era) => PParams era -> ProtoParams
fromShelleyParams params =
  ProtoParams
    { ppMinfeeA = fromIntegral . unCoin . Ledger.fromCompact . unCoinPerByte $ params ^. ppTxFeePerByteL
    , ppMinfeeB = fromIntegral . unCoin $ params ^. ppTxFeeFixedL
    , ppMaxBBSize = params ^. ppMaxBBSizeL
    , ppMaxTxSize = params ^. ppMaxTxSizeL
    , ppMaxBHSize = params ^. ppMaxBHSizeL
    , ppKeyDeposit = params ^. ppKeyDepositL
    , ppPoolDeposit = params ^. ppPoolDepositL
    , ppMaxEpoch = params ^. ppEMaxL
    , ppOptimalPoolCount = params ^. ppNOptL
    , ppInfluence = Ledger.unboundRational $ params ^. ppA0L
    , ppMonetaryExpandRate = params ^. ppRhoL
    , ppTreasuryGrowthRate = params ^. ppTauL
    , ppDecentralisation = params ^. ppDL
    , ppExtraEntropy = params ^. ppExtraEntropyL
    , ppProtocolVersion = params ^. ppProtocolVersionL
    , ppMinUTxOValue = params ^. ppMinUTxOValueL
    , ppMinPoolCost = params ^. ppMinPoolCostL
    , ppCoinsPerUtxo = Nothing
    , ppCostmdls = Nothing
    , ppPriceMem = Nothing
    , ppPriceStep = Nothing
    , ppMaxTxExMem = Nothing
    , ppMaxTxExSteps = Nothing
    , ppMaxBlockExMem = Nothing
    , ppMaxBlockExSteps = Nothing
    , ppMaxValSize = Nothing
    , ppCollateralPercentage = Nothing
    , ppMaxCollateralInputs = Nothing
    , ppPoolVotingThresholds = Nothing
    , ppDRepVotingThresholds = Nothing
    , ppCommitteeMinSize = Nothing
    , ppCommitteeMaxTermLength = Nothing
    , ppGovActionLifetime = Nothing
    , ppGovActionDeposit = Nothing
    , ppDRepDeposit = Nothing
    , ppDRepActivity = Nothing
    , ppMinFeeRefScriptCostPerByte = Nothing
    , ppLeiosCommitteeSize = Nothing
    , ppLeiosQuorumStakeThreshold = Nothing
    , ppLeiosAnnouncementPeriodLength = Nothing
    , ppLeiosVotePeriodLength = Nothing
    , ppLeiosDiffusionPeriodLength = Nothing
    , ppLeiosMaxEbReferencesSize = Nothing
    , ppLeiosMaxEbTxsSize = Nothing
    , ppLeiosMaxEbExMem = Nothing
    , ppLeiosMaxEbExSteps = Nothing
    , ppLeiosMaxRefScriptSizePerEb = Nothing
    , ppMaxRefScriptSizePerBlock = Nothing
    , ppMaxRefScriptSizePerTx = Nothing
    , ppRefScriptCostStride = Nothing
    , ppRefScriptCostMultiplier = Nothing
    , ppMaxPledgeLeverage = Nothing
    , ppMinPoolMargin = Nothing
    , ppRefInputsCostPerMultiAssetByte = Nothing
    , ppRefInputsCostPerDatumByte = Nothing
    , ppPerasMinCandidateBlockAge = Nothing
    , ppPerasHealingFactor = Nothing
    , ppPerasCertBoost = Nothing
    , ppPerasTargetCommitteeSize = Nothing
    , ppPerasBootstrapRound = Nothing
    , ppPerasQuorumThresholdSafetyMargin = Nothing
    }
