{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.Tx.Mary (
  fromMaryTx,
) where

import Cardano.DbSync.Era.Shelley.Generic.Metadata
import Cardano.DbSync.Era.Shelley.Generic.Tx.Allegra (getInterval, getScripts)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Shelley
import Cardano.DbSync.Era.Shelley.Generic.Tx.Types
import Cardano.DbSync.Era.Shelley.Generic.Witness
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Mary.TxBody
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset (..))
import Cardano.Ledger.Shelley.TxOut
import Cardano.Prelude
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (MaryEra)

fromMaryTx :: (Word64, Core.Tx Core.TopTx MaryEra) -> Tx
fromMaryTx (blkIndex, tx) =
  Tx
    { txHash = txHashId tx
    , txLedgerTxId = mkTxId tx
    , txBlockIndex = blkIndex
    , txCBOR = getTxCBOR tx
    , txSize = getTxSize tx
    , txValidContract = True
    , txInputs = mkTxIn txBody
    , txCollateralInputs = [] -- Mary does not have collateral inputs
    , txReferenceInputs = [] -- Mary does not have reference inputs
    , txOutputs = outputs
    , txCollateralOutputs = [] -- Mary does not have collateral outputs
    , txFees = Just $ txBody ^. Core.feeTxBodyL
    , txOutSum = sumTxOutCoin outputs
    , txInvalidBefore = invBefore
    , txInvalidHereafter = invAfter
    , txWithdrawalSum = calcWithdrawalSum txBody
    , txMetadata = fromMaryMetadata <$> getTxMetadata tx
    , txCertificates = mkTxCertificates txBody
    , txWithdrawals = mkTxWithdrawals txBody
    , txParamProposal = mkTxParamProposal (Mary Standard) txBody
    , txMint = txBody ^. mintTxBodyL
    , txRedeemer = [] -- Mary does not support redeemers
    , txData = []
    , txScriptSizes = [] -- Mary does not support plutus scripts
    , txScripts = getScripts tx
    , txGuards = [] -- no transaction guards before Dijkstra
    , txRequiredGuards = [] -- no transaction guards before Dijkstra
    , txAccountBalanceIntervals = [] -- no account balance intervals before Dijkstra
    , txExtraKeyWitnesses = []
    , txVotingProcedure = []
    , txProposalProcedure = []
    , txTreasuryDonation = mempty -- Mary does not support treasury donations
    , txSubTransactions = [] -- no nested transactions before Dijkstra
    , txDirectDeposits = [] -- no direct deposits before Dijkstra
    }
  where
    txBody :: Core.TxBody Core.TopTx MaryEra
    txBody = tx ^. Core.bodyTxL

    outputs :: [TxOut]
    outputs = zipWith fromTxOut [0 ..] $ toList (txBody ^. Core.outputsTxBodyL)

    fromTxOut :: Word64 -> ShelleyTxOut MaryEra -> TxOut
    fromTxOut index txOut =
      TxOut
        { txOutIndex = index
        , txOutAddress = txOut ^. Core.addrTxOutL
        , txOutAdaValue = ada
        , txOutMaValue = maMap
        , txOutScript = Nothing
        , txOutDatum = NoDatum -- Mary does not support plutus data
        }
      where
        MaryValue ada (MultiAsset maMap) = txOut ^. Core.valueTxOutL

    (invBefore, invAfter) = getInterval txBody
