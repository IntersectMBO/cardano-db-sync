{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.ParamProposal (
  ParamProposal (..),
  convertParamProposal,
  convertConwayParamProposal,
  convertDijkstraParamProposal,
) where

import Cardano.DbSync.Era.Shelley.Generic.Util (unKeyHashRaw)
import Cardano.DbSync.Era.Shelley.Generic.Witness (Witness (..))
import Cardano.Ledger.Alonzo.Core hiding (Witness)
import qualified Cardano.Ledger.Alonzo.Scripts as Alonzo
import Cardano.Ledger.BaseTypes (EpochInterval, UnitInterval, strictMaybeToMaybe)
import qualified Cardano.Ledger.BaseTypes as Ledger
import Cardano.Ledger.Coin (Coin, unCoin)
import Cardano.Ledger.Compactible (fromCompact)
import Cardano.Ledger.Conway.Core hiding (Witness)
import Cardano.Ledger.Conway.PParams (ppuMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Dijkstra.PParams (
  ppuLeiosAnnouncementPeriodLengthL,
  ppuLeiosCommitteeSizeL,
  ppuLeiosDiffusionPeriodLengthL,
  ppuLeiosQuorumStakeThresholdL,
  ppuLeiosVotePeriodLengthL,
  ppuMaxEndorserBlockExUnitsL,
  ppuMaxEndorserBlockReferencesSizeL,
  ppuMaxEndorserBlockTxsSizeL,
  ppuMaxPledgeLeverageL,
  ppuMaxRefScriptSizePerBlockL,
  ppuMaxRefScriptSizePerEndorserBlockL,
  ppuMaxRefScriptSizePerTxL,
  ppuMinPoolMarginL,
  ppuPerasBootstrapRoundL,
  ppuPerasCertBoostL,
  ppuPerasHealingFactorL,
  ppuPerasMinCandidateBlockAgeL,
  ppuPerasQuorumThresholdSafetyMarginL,
  ppuPerasTargetCommitteeSizeL,
  ppuRefInputsCostPerDatumByteL,
  ppuRefInputsCostPerMultiAssetByteL,
  ppuRefScriptCostMultiplierL,
  ppuRefScriptCostStrideL,
 )
import qualified Cardano.Ledger.Keys as Ledger
import Cardano.Ledger.Plutus.ExUnits (unOrdExUnits)
import Cardano.Ledger.Plutus.Language (Language)
import qualified Cardano.Ledger.Shelley.PParams as Shelley
import Cardano.Prelude
import Cardano.Slotting.Slot (EpochNo (..), unSlotInterval)
import qualified Data.Map.Strict as Map
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (AlonzoEra, BabbageEra, DijkstraEra)

data ParamProposal = ParamProposal
  { pppEpochNo :: !(Maybe EpochNo)
  , pppKey :: !(Maybe ByteString)
  , pppMinFeeA :: !(Maybe Natural)
  , pppMinFeeB :: !(Maybe Natural)
  , pppMaxBlockSize :: !(Maybe Word32)
  , pppMaxTxSize :: !(Maybe Word32)
  , pppMaxBhSize :: !(Maybe Word16)
  , pppKeyDeposit :: !(Maybe Coin)
  , pppPoolDeposit :: !(Maybe Coin)
  , pppMaxEpoch :: !(Maybe EpochInterval)
  , pppOptimalPoolCount :: !(Maybe Natural)
  , pppInfluence :: !(Maybe Rational)
  , pppMonetaryExpandRate :: !(Maybe UnitInterval)
  , pppTreasuryGrowthRate :: !(Maybe UnitInterval)
  , pppDecentralisation :: !(Maybe UnitInterval)
  , pppEntropy :: !(Maybe Ledger.Nonce)
  , pppProtocolVersion :: !(Maybe Ledger.ProtVer)
  , pppMinUtxoValue :: !(Maybe Coin)
  , pppMinPoolCost :: !(Maybe Coin)
  , -- New for Alonzo.
    pppCoinsPerUtxo :: !(Maybe Coin)
  , pppCostmdls :: !(Maybe (Map Language Alonzo.CostModel))
  , pppPriceMem :: !(Maybe Rational)
  , pppPriceStep :: !(Maybe Rational)
  , pppMaxTxExMem :: !(Maybe Word64)
  , pppMaxTxExSteps :: !(Maybe Word64)
  , pppMaxBlockExMem :: !(Maybe Word64)
  , pppMaxBlockExSteps :: !(Maybe Word64)
  , pppMaxValSize :: !(Maybe Natural)
  , pppCollateralPercentage :: !(Maybe Natural)
  , pppMaxCollateralInputs :: !(Maybe Natural)
  , -- New for Conway.
    pppPoolVotingThresholds :: !(Maybe PoolVotingThresholds)
  , pppDRepVotingThresholds :: !(Maybe DRepVotingThresholds)
  , pppCommitteeMinSize :: !(Maybe Natural)
  , pppCommitteeMaxTermLength :: !(Maybe EpochInterval)
  , pppGovActionLifetime :: !(Maybe EpochInterval)
  , pppGovActionDeposit :: !(Maybe Natural)
  , pppDRepDeposit :: !(Maybe Natural)
  , pppDRepActivity :: !(Maybe EpochInterval)
  , pppMinFeeRefScriptCostPerByte :: !(Maybe Rational)
  , -- New for Dijkstra (Leios).
    pppLeiosCommitteeSize :: !(Maybe Word16)
  , pppLeiosQuorumStakeThreshold :: !(Maybe UnitInterval)
  , pppLeiosAnnouncementPeriodLength :: !(Maybe Word32) -- milliseconds
  , pppLeiosVotePeriodLength :: !(Maybe Word32) -- milliseconds
  , pppLeiosDiffusionPeriodLength :: !(Maybe Word32) -- milliseconds
  , pppLeiosMaxEbReferencesSize :: !(Maybe Word32)
  , pppLeiosMaxEbTxsSize :: !(Maybe Word32)
  , pppLeiosMaxEbExMem :: !(Maybe Word64)
  , pppLeiosMaxEbExSteps :: !(Maybe Word64)
  , pppLeiosMaxRefScriptSizePerEb :: !(Maybe Word32)
  , -- New for Dijkstra (reference scripts, reference inputs, CIP-50 pool bounds).
    pppMaxRefScriptSizePerBlock :: !(Maybe Word32)
  , pppMaxRefScriptSizePerTx :: !(Maybe Word32)
  , pppRefScriptCostStride :: !(Maybe Word32)
  , pppRefScriptCostMultiplier :: !(Maybe Rational)
  , -- 'Nothing' when the proposal leaves the cap alone, and also when it removes it.
    pppMaxPledgeLeverage :: !(Maybe Rational)
  , pppMinPoolMargin :: !(Maybe UnitInterval)
  , pppRefInputsCostPerMultiAssetByte :: !(Maybe Coin)
  , pppRefInputsCostPerDatumByte :: !(Maybe Coin)
  , -- New for Dijkstra (Peras).
    pppPerasMinCandidateBlockAge :: !(Maybe Word32)
  , pppPerasHealingFactor :: !(Maybe Rational)
  , pppPerasCertBoost :: !(Maybe Word16)
  , pppPerasTargetCommitteeSize :: !(Maybe Word16)
  , -- 'Nothing' when the proposal leaves the round alone, and also when it clears it.
    pppPerasBootstrapRound :: !(Maybe Word32)
  , pppPerasQuorumThresholdSafetyMargin :: !(Maybe UnitInterval)
  }

convertParamProposal :: Witness era -> Shelley.Update era -> [ParamProposal]
convertParamProposal witness (Shelley.Update pp epoch) =
  case witness of
    Shelley {} -> shelleyParamProposal epoch pp
    Allegra {} -> shelleyParamProposal epoch pp
    Mary {} -> shelleyParamProposal epoch pp
    Alonzo {} -> alonzoParamProposal epoch pp
    Babbage {} -> babbageParamProposal epoch pp

-- -------------------------------------------------------------------------------------------------

shelleyParamProposal :: (EraPParams era, ProtVerAtMost era 4, ProtVerAtMost era 6, ProtVerAtMost era 8) => EpochNo -> Shelley.ProposedPPUpdates era -> [ParamProposal]
shelleyParamProposal epochNo (Shelley.ProposedPPUpdates umap) =
  map (convertShelleyParamProposal epochNo) $ Map.toList umap

alonzoParamProposal :: EpochNo -> Shelley.ProposedPPUpdates AlonzoEra -> [ParamProposal]
alonzoParamProposal epochNo (Shelley.ProposedPPUpdates umap) =
  map (convertAlonzoParamProposal epochNo) $ Map.toList umap

babbageParamProposal :: EpochNo -> Shelley.ProposedPPUpdates BabbageEra -> [ParamProposal]
babbageParamProposal epochNo (Shelley.ProposedPPUpdates umap) =
  map (convertBabbageParamProposal epochNo) $ Map.toList umap

-- -------------------------------------------------------------------------------------------------

-- The Dijkstra-only pparams are captured by 'convertDijkstraParamProposal'.
convertConwayParamProposal :: ConwayEraPParams era => PParamsUpdate era -> ParamProposal
convertConwayParamProposal pmap =
  ParamProposal
    { pppEpochNo = Nothing
    , pppKey = Nothing
    , pppMinFeeA = fromIntegral . unCoin . fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuTxFeePerByteL)
    , pppMinFeeB = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuTxFeeFixedL)
    , pppMaxBlockSize = strictMaybeToMaybe (pmap ^. ppuMaxBBSizeL)
    , pppMaxTxSize = strictMaybeToMaybe (pmap ^. ppuMaxTxSizeL)
    , pppMaxBhSize = strictMaybeToMaybe (pmap ^. ppuMaxBHSizeL)
    , pppKeyDeposit = strictMaybeToMaybe (pmap ^. ppuKeyDepositL)
    , pppPoolDeposit = strictMaybeToMaybe (pmap ^. ppuPoolDepositL)
    , pppMaxEpoch = strictMaybeToMaybe (pmap ^. ppuEMaxL)
    , pppOptimalPoolCount = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuNOptL)
    , pppInfluence = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuA0L)
    , pppMonetaryExpandRate = strictMaybeToMaybe (pmap ^. ppuRhoL)
    , pppTreasuryGrowthRate = strictMaybeToMaybe (pmap ^. ppuTauL)
    , pppDecentralisation = Nothing -- Removed in Babbage
    , pppEntropy = Nothing -- Removed in Babbage
    , pppProtocolVersion = Nothing -- Removed in Conway
    , pppMinUtxoValue = Nothing -- Removed in Alonzo
    , pppMinPoolCost = strictMaybeToMaybe (pmap ^. ppuMinPoolCostL)
    , pppCoinsPerUtxo = fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuCoinsPerUTxOByteL)
    , pppCostmdls = strictMaybeToMaybe (Alonzo.costModelsValid <$> pmap ^. ppuCostModelsL)
    , pppPriceMem = Ledger.unboundRational . Alonzo.prMem <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppPriceStep = Ledger.unboundRational . Alonzo.prSteps <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppMaxTxExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxTxExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxBlockExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxBlockExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxValSize = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxValSizeL)
    , pppCollateralPercentage = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuCollateralPercentageL)
    , pppMaxCollateralInputs = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxCollateralInputsL)
    , -- New for Conway.
      pppPoolVotingThresholds = strictMaybeToMaybe (pmap ^. ppuPoolVotingThresholdsL)
    , pppDRepVotingThresholds = strictMaybeToMaybe (pmap ^. ppuDRepVotingThresholdsL)
    , pppCommitteeMinSize = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuCommitteeMinSizeL)
    , pppCommitteeMaxTermLength = strictMaybeToMaybe (pmap ^. ppuCommitteeMaxTermLengthL)
    , pppGovActionLifetime = strictMaybeToMaybe (pmap ^. ppuGovActionLifetimeL)
    , pppGovActionDeposit = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuGovActionDepositL)
    , pppDRepDeposit = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuDRepDepositL)
    , pppDRepActivity = strictMaybeToMaybe (pmap ^. ppuDRepActivityL)
    , pppMinFeeRefScriptCostPerByte = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuMinFeeRefScriptCostPerByteL)
    , pppLeiosCommitteeSize = Nothing
    , pppLeiosQuorumStakeThreshold = Nothing
    , pppLeiosAnnouncementPeriodLength = Nothing
    , pppLeiosVotePeriodLength = Nothing
    , pppLeiosDiffusionPeriodLength = Nothing
    , pppLeiosMaxEbReferencesSize = Nothing
    , pppLeiosMaxEbTxsSize = Nothing
    , pppLeiosMaxEbExMem = Nothing
    , pppLeiosMaxEbExSteps = Nothing
    , pppLeiosMaxRefScriptSizePerEb = Nothing
    , pppMaxRefScriptSizePerBlock = Nothing
    , pppMaxRefScriptSizePerTx = Nothing
    , pppRefScriptCostStride = Nothing
    , pppRefScriptCostMultiplier = Nothing
    , pppMaxPledgeLeverage = Nothing
    , pppMinPoolMargin = Nothing
    , pppRefInputsCostPerMultiAssetByte = Nothing
    , pppRefInputsCostPerDatumByte = Nothing
    , pppPerasMinCandidateBlockAge = Nothing
    , pppPerasHealingFactor = Nothing
    , pppPerasCertBoost = Nothing
    , pppPerasTargetCommitteeSize = Nothing
    , pppPerasBootstrapRound = Nothing
    , pppPerasQuorumThresholdSafetyMargin = Nothing
    }

-- | Dijkstra reuses the Conway converter and overlays the Leios pparams.
convertDijkstraParamProposal :: PParamsUpdate DijkstraEra -> ParamProposal
convertDijkstraParamProposal pmap =
  (convertConwayParamProposal pmap)
    { pppLeiosCommitteeSize = strictMaybeToMaybe (pmap ^. ppuLeiosCommitteeSizeL)
    , pppLeiosQuorumStakeThreshold = strictMaybeToMaybe (pmap ^. ppuLeiosQuorumStakeThresholdL)
    , pppLeiosAnnouncementPeriodLength = Ledger.unMilliseconds32 <$> strictMaybeToMaybe (pmap ^. ppuLeiosAnnouncementPeriodLengthL)
    , pppLeiosVotePeriodLength = Ledger.unMilliseconds32 <$> strictMaybeToMaybe (pmap ^. ppuLeiosVotePeriodLengthL)
    , pppLeiosDiffusionPeriodLength = Ledger.unMilliseconds32 <$> strictMaybeToMaybe (pmap ^. ppuLeiosDiffusionPeriodLengthL)
    , pppLeiosMaxEbReferencesSize = strictMaybeToMaybe (pmap ^. ppuMaxEndorserBlockReferencesSizeL)
    , pppLeiosMaxEbTxsSize = strictMaybeToMaybe (pmap ^. ppuMaxEndorserBlockTxsSizeL)
    , pppLeiosMaxEbExMem = fromIntegral . Alonzo.exUnitsMem . unOrdExUnits <$> strictMaybeToMaybe (pmap ^. ppuMaxEndorserBlockExUnitsL)
    , pppLeiosMaxEbExSteps = fromIntegral . Alonzo.exUnitsSteps . unOrdExUnits <$> strictMaybeToMaybe (pmap ^. ppuMaxEndorserBlockExUnitsL)
    , pppLeiosMaxRefScriptSizePerEb = strictMaybeToMaybe (pmap ^. ppuMaxRefScriptSizePerEndorserBlockL)
    , -- Reference scripts, reference inputs and the CIP-50 pool bounds.
      pppMaxRefScriptSizePerBlock = strictMaybeToMaybe (pmap ^. ppuMaxRefScriptSizePerBlockL)
    , pppMaxRefScriptSizePerTx = strictMaybeToMaybe (pmap ^. ppuMaxRefScriptSizePerTxL)
    , pppRefScriptCostStride = Ledger.unNonZero <$> strictMaybeToMaybe (pmap ^. ppuRefScriptCostStrideL)
    , pppRefScriptCostMultiplier = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuRefScriptCostMultiplierL)
    , -- Doubly optional in the ledger: the proposal may leave the cap alone, or set
      -- it to "no cap". Both arrive here as 'Nothing'.
      pppMaxPledgeLeverage =
        Ledger.unboundRational
          <$> (strictMaybeToMaybe (pmap ^. ppuMaxPledgeLeverageL) >>= strictMaybeToMaybe . unMaxPledgeLeverage)
    , pppMinPoolMargin = strictMaybeToMaybe (pmap ^. ppuMinPoolMarginL)
    , pppRefInputsCostPerMultiAssetByte = fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuRefInputsCostPerMultiAssetByteL)
    , pppRefInputsCostPerDatumByte = fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuRefInputsCostPerDatumByteL)
    , -- Peras.
      pppPerasMinCandidateBlockAge = unSlotInterval <$> strictMaybeToMaybe (pmap ^. ppuPerasMinCandidateBlockAgeL)
    , pppPerasHealingFactor = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuPerasHealingFactorL)
    , pppPerasCertBoost = strictMaybeToMaybe (pmap ^. ppuPerasCertBoostL)
    , pppPerasTargetCommitteeSize = strictMaybeToMaybe (pmap ^. ppuPerasTargetCommitteeSizeL)
    , -- Doubly optional, as 'pppMaxPledgeLeverage' above.
      pppPerasBootstrapRound = strictMaybeToMaybe (pmap ^. ppuPerasBootstrapRoundL) >>= strictMaybeToMaybe
    , pppPerasQuorumThresholdSafetyMargin = strictMaybeToMaybe (pmap ^. ppuPerasQuorumThresholdSafetyMarginL)
    }

convertBabbageParamProposal :: EpochNo -> (Ledger.KeyHash genesis, PParamsUpdate BabbageEra) -> ParamProposal
convertBabbageParamProposal epochNo (key, pmap) =
  ParamProposal
    { pppEpochNo = Just epochNo
    , pppKey = Just $ unKeyHashRaw key
    , pppMinFeeA = fromIntegral . unCoin . fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuTxFeePerByteL)
    , pppMinFeeB = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuTxFeeFixedL)
    , pppMaxBlockSize = strictMaybeToMaybe (pmap ^. ppuMaxBBSizeL)
    , pppMaxTxSize = strictMaybeToMaybe (pmap ^. ppuMaxTxSizeL)
    , pppMaxBhSize = strictMaybeToMaybe (pmap ^. ppuMaxBHSizeL)
    , pppKeyDeposit = strictMaybeToMaybe (pmap ^. ppuKeyDepositL)
    , pppPoolDeposit = strictMaybeToMaybe (pmap ^. ppuPoolDepositL)
    , pppMaxEpoch = strictMaybeToMaybe (pmap ^. ppuEMaxL)
    , pppOptimalPoolCount = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuNOptL)
    , pppInfluence = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuA0L)
    , pppMonetaryExpandRate = strictMaybeToMaybe (pmap ^. ppuRhoL)
    , pppTreasuryGrowthRate = strictMaybeToMaybe (pmap ^. ppuTauL)
    , pppDecentralisation = Nothing -- Removed in Babbage
    , pppEntropy = Nothing -- Removed in Babbage
    , pppProtocolVersion = strictMaybeToMaybe (pmap ^. ppuProtocolVersionL)
    , pppMinUtxoValue = Nothing -- Removed in Alonzo
    , pppMinPoolCost = strictMaybeToMaybe (pmap ^. ppuMinPoolCostL)
    , pppCoinsPerUtxo = fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuCoinsPerUTxOByteL)
    , pppCostmdls = strictMaybeToMaybe (Alonzo.costModelsValid <$> pmap ^. ppuCostModelsL)
    , pppPriceMem = Ledger.unboundRational . Alonzo.prMem <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppPriceStep = Ledger.unboundRational . Alonzo.prSteps <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppMaxTxExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxTxExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxBlockExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxBlockExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxValSize = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxValSizeL)
    , pppCollateralPercentage = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuCollateralPercentageL)
    , pppMaxCollateralInputs = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxCollateralInputsL)
    , pppPoolVotingThresholds = Nothing
    , pppDRepVotingThresholds = Nothing
    , pppCommitteeMinSize = Nothing
    , pppCommitteeMaxTermLength = Nothing
    , pppGovActionLifetime = Nothing
    , pppGovActionDeposit = Nothing
    , pppDRepDeposit = Nothing
    , pppDRepActivity = Nothing
    , pppMinFeeRefScriptCostPerByte = Nothing
    , pppLeiosCommitteeSize = Nothing
    , pppLeiosQuorumStakeThreshold = Nothing
    , pppLeiosAnnouncementPeriodLength = Nothing
    , pppLeiosVotePeriodLength = Nothing
    , pppLeiosDiffusionPeriodLength = Nothing
    , pppLeiosMaxEbReferencesSize = Nothing
    , pppLeiosMaxEbTxsSize = Nothing
    , pppLeiosMaxEbExMem = Nothing
    , pppLeiosMaxEbExSteps = Nothing
    , pppLeiosMaxRefScriptSizePerEb = Nothing
    , pppMaxRefScriptSizePerBlock = Nothing
    , pppMaxRefScriptSizePerTx = Nothing
    , pppRefScriptCostStride = Nothing
    , pppRefScriptCostMultiplier = Nothing
    , pppMaxPledgeLeverage = Nothing
    , pppMinPoolMargin = Nothing
    , pppRefInputsCostPerMultiAssetByte = Nothing
    , pppRefInputsCostPerDatumByte = Nothing
    , pppPerasMinCandidateBlockAge = Nothing
    , pppPerasHealingFactor = Nothing
    , pppPerasCertBoost = Nothing
    , pppPerasTargetCommitteeSize = Nothing
    , pppPerasBootstrapRound = Nothing
    , pppPerasQuorumThresholdSafetyMargin = Nothing
    }

convertAlonzoParamProposal :: EpochNo -> (Ledger.KeyHash genesis, PParamsUpdate AlonzoEra) -> ParamProposal
convertAlonzoParamProposal epochNo (key, pmap) =
  ParamProposal
    { pppEpochNo = Just epochNo
    , pppKey = Just $ unKeyHashRaw key
    , pppMinFeeA = fromIntegral . unCoin . fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuTxFeePerByteL)
    , pppMinFeeB = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuTxFeeFixedL)
    , pppMaxBlockSize = strictMaybeToMaybe (pmap ^. ppuMaxBBSizeL)
    , pppMaxTxSize = strictMaybeToMaybe (pmap ^. ppuMaxTxSizeL)
    , pppMaxBhSize = strictMaybeToMaybe (pmap ^. ppuMaxBHSizeL)
    , pppKeyDeposit = strictMaybeToMaybe (pmap ^. ppuKeyDepositL)
    , pppPoolDeposit = strictMaybeToMaybe (pmap ^. ppuPoolDepositL)
    , pppMaxEpoch = strictMaybeToMaybe (pmap ^. ppuEMaxL)
    , pppOptimalPoolCount = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuNOptL)
    , pppInfluence = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuA0L)
    , pppMonetaryExpandRate = strictMaybeToMaybe (pmap ^. ppuRhoL)
    , pppTreasuryGrowthRate = strictMaybeToMaybe (pmap ^. ppuTauL)
    , pppDecentralisation = strictMaybeToMaybe (pmap ^. ppuDL)
    , pppEntropy = strictMaybeToMaybe (pmap ^. ppuExtraEntropyL)
    , pppProtocolVersion = strictMaybeToMaybe (pmap ^. ppuProtocolVersionL)
    , pppMinUtxoValue = Nothing -- Removed in Alonzo
    , pppMinPoolCost = strictMaybeToMaybe (pmap ^. ppuMinPoolCostL)
    , -- New for Alonzo.
      pppCoinsPerUtxo = unCoinPerWord <$> strictMaybeToMaybe (pmap ^. ppuCoinsPerUTxOWordL)
    , pppCostmdls = strictMaybeToMaybe (Alonzo.costModelsValid <$> pmap ^. ppuCostModelsL)
    , pppPriceMem = Ledger.unboundRational . Alonzo.prMem <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppPriceStep = Ledger.unboundRational . Alonzo.prSteps <$> strictMaybeToMaybe (pmap ^. ppuPricesL)
    , pppMaxTxExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxTxExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxTxExUnitsL)
    , pppMaxBlockExMem = fromIntegral . Alonzo.exUnitsMem <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxBlockExSteps = fromIntegral . Alonzo.exUnitsSteps <$> strictMaybeToMaybe (pmap ^. ppuMaxBlockExUnitsL)
    , pppMaxValSize = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxValSizeL)
    , pppCollateralPercentage = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuCollateralPercentageL)
    , pppMaxCollateralInputs = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuMaxCollateralInputsL)
    , pppPoolVotingThresholds = Nothing
    , pppDRepVotingThresholds = Nothing
    , pppCommitteeMinSize = Nothing
    , pppCommitteeMaxTermLength = Nothing
    , pppGovActionLifetime = Nothing
    , pppGovActionDeposit = Nothing
    , pppDRepDeposit = Nothing
    , pppDRepActivity = Nothing
    , pppMinFeeRefScriptCostPerByte = Nothing
    , pppLeiosCommitteeSize = Nothing
    , pppLeiosQuorumStakeThreshold = Nothing
    , pppLeiosAnnouncementPeriodLength = Nothing
    , pppLeiosVotePeriodLength = Nothing
    , pppLeiosDiffusionPeriodLength = Nothing
    , pppLeiosMaxEbReferencesSize = Nothing
    , pppLeiosMaxEbTxsSize = Nothing
    , pppLeiosMaxEbExMem = Nothing
    , pppLeiosMaxEbExSteps = Nothing
    , pppLeiosMaxRefScriptSizePerEb = Nothing
    , pppMaxRefScriptSizePerBlock = Nothing
    , pppMaxRefScriptSizePerTx = Nothing
    , pppRefScriptCostStride = Nothing
    , pppRefScriptCostMultiplier = Nothing
    , pppMaxPledgeLeverage = Nothing
    , pppMinPoolMargin = Nothing
    , pppRefInputsCostPerMultiAssetByte = Nothing
    , pppRefInputsCostPerDatumByte = Nothing
    , pppPerasMinCandidateBlockAge = Nothing
    , pppPerasHealingFactor = Nothing
    , pppPerasCertBoost = Nothing
    , pppPerasTargetCommitteeSize = Nothing
    , pppPerasBootstrapRound = Nothing
    , pppPerasQuorumThresholdSafetyMargin = Nothing
    }

-- | This works fine from Shelley to Mary. Not for Alonzo since 'ppuMinUTxOValueL' was removed
convertShelleyParamProposal :: (EraPParams era, ProtVerAtMost era 4, ProtVerAtMost era 6, ProtVerAtMost era 8) => EpochNo -> (Ledger.KeyHash genesis, PParamsUpdate era) -> ParamProposal
convertShelleyParamProposal epochNo (key, pmap) =
  ParamProposal
    { pppEpochNo = Just epochNo
    , pppKey = Just $ unKeyHashRaw key
    , pppMinFeeA = fromIntegral . unCoin . fromCompact . unCoinPerByte <$> strictMaybeToMaybe (pmap ^. ppuTxFeePerByteL)
    , pppMinFeeB = fromIntegral . unCoin <$> strictMaybeToMaybe (pmap ^. ppuTxFeeFixedL)
    , pppMaxBlockSize = strictMaybeToMaybe (pmap ^. ppuMaxBBSizeL)
    , pppMaxTxSize = strictMaybeToMaybe (pmap ^. ppuMaxTxSizeL)
    , pppMaxBhSize = strictMaybeToMaybe (pmap ^. ppuMaxBHSizeL)
    , pppKeyDeposit = strictMaybeToMaybe (pmap ^. ppuKeyDepositL)
    , pppPoolDeposit = strictMaybeToMaybe (pmap ^. ppuPoolDepositL)
    , pppMaxEpoch = strictMaybeToMaybe (pmap ^. ppuEMaxL)
    , pppOptimalPoolCount = fromIntegral <$> strictMaybeToMaybe (pmap ^. ppuNOptL)
    , pppInfluence = Ledger.unboundRational <$> strictMaybeToMaybe (pmap ^. ppuA0L)
    , pppMonetaryExpandRate = strictMaybeToMaybe (pmap ^. ppuRhoL)
    , pppTreasuryGrowthRate = strictMaybeToMaybe (pmap ^. ppuTauL)
    , pppDecentralisation = strictMaybeToMaybe (pmap ^. ppuDL)
    , pppEntropy = strictMaybeToMaybe (pmap ^. ppuExtraEntropyL)
    , pppProtocolVersion = strictMaybeToMaybe (pmap ^. ppuProtocolVersionL)
    , pppMinUtxoValue = strictMaybeToMaybe (pmap ^. ppuMinUTxOValueL)
    , pppMinPoolCost = strictMaybeToMaybe (pmap ^. ppuMinPoolCostL)
    , -- The following are Alonzo related, hence Nothing.
      pppCoinsPerUtxo = Nothing
    , pppCostmdls = Nothing
    , pppPriceMem = Nothing
    , pppPriceStep = Nothing
    , pppMaxTxExMem = Nothing
    , pppMaxTxExSteps = Nothing
    , pppMaxBlockExMem = Nothing
    , pppMaxBlockExSteps = Nothing
    , pppMaxValSize = Nothing
    , pppCollateralPercentage = Nothing
    , pppMaxCollateralInputs = Nothing
    , pppPoolVotingThresholds = Nothing
    , pppDRepVotingThresholds = Nothing
    , pppCommitteeMinSize = Nothing
    , pppCommitteeMaxTermLength = Nothing
    , pppGovActionLifetime = Nothing
    , pppGovActionDeposit = Nothing
    , pppDRepDeposit = Nothing
    , pppDRepActivity = Nothing
    , pppMinFeeRefScriptCostPerByte = Nothing
    , pppLeiosCommitteeSize = Nothing
    , pppLeiosQuorumStakeThreshold = Nothing
    , pppLeiosAnnouncementPeriodLength = Nothing
    , pppLeiosVotePeriodLength = Nothing
    , pppLeiosDiffusionPeriodLength = Nothing
    , pppLeiosMaxEbReferencesSize = Nothing
    , pppLeiosMaxEbTxsSize = Nothing
    , pppLeiosMaxEbExMem = Nothing
    , pppLeiosMaxEbExSteps = Nothing
    , pppLeiosMaxRefScriptSizePerEb = Nothing
    , pppMaxRefScriptSizePerBlock = Nothing
    , pppMaxRefScriptSizePerTx = Nothing
    , pppRefScriptCostStride = Nothing
    , pppRefScriptCostMultiplier = Nothing
    , pppMaxPledgeLeverage = Nothing
    , pppMinPoolMargin = Nothing
    , pppRefInputsCostPerMultiAssetByte = Nothing
    , pppRefInputsCostPerDatumByte = Nothing
    , pppPerasMinCandidateBlockAge = Nothing
    , pppPerasHealingFactor = Nothing
    , pppPerasCertBoost = Nothing
    , pppPerasTargetCommitteeSize = Nothing
    , pppPerasBootstrapRound = Nothing
    , pppPerasQuorumThresholdSafetyMargin = Nothing
    }
