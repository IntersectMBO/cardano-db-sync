{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.Tx.Allegra (
  fromAllegraTx,
  getInterval,
  getScripts,
) where

import Cardano.Db (ScriptType (..))
import Cardano.DbSync.Era.Shelley.Generic.Metadata
import Cardano.DbSync.Era.Shelley.Generic.Script (fromTimelock)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Shelley (
  calcWithdrawalSum,
  getTxCBOR,
  getTxMetadata,
  getTxSize,
  mkTxCertificates,
  mkTxId,
  mkTxIn,
  mkTxOut,
  mkTxParamProposal,
  mkTxWithdrawals,
  txHashId,
 )
import Cardano.DbSync.Era.Shelley.Generic.Tx.Types
import Cardano.DbSync.Era.Shelley.Generic.Util
import Cardano.DbSync.Era.Shelley.Generic.Witness
import Cardano.Ledger.Allegra.Core hiding (Tx, TxOut)
import Cardano.Ledger.Allegra.Scripts
import Cardano.Ledger.Allegra.TxAuxData
import Cardano.Ledger.BaseTypes (StrictMaybe, strictMaybeToMaybe)
import qualified Cardano.Ledger.Core as Core
import Cardano.Prelude
import Cardano.Slotting.Slot (SlotNo (..))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (AllegraEra)

fromAllegraTx :: (Word64, Core.Tx Core.TopTx AllegraEra) -> Tx
fromAllegraTx (blkIndex, tx) =
  Tx
    { txHash = txHashId tx
    , txLedgerTxId = mkTxId tx
    , txBlockIndex = blkIndex
    , txCBOR = getTxCBOR tx
    , txSize = getTxSize tx
    , txValidContract = True
    , txInputs = mkTxIn txBody
    , txCollateralInputs = [] -- Allegra does not have collateral inputs
    , txReferenceInputs = [] -- Allegra does not have reference inputs
    , txOutputs = outputs
    , txCollateralOutputs = [] -- Allegra does not have collateral outputs
    , txFees = Just $ txBody ^. Core.feeTxBodyL
    , txOutSum = sumTxOutCoin outputs
    , txInvalidBefore = invBefore
    , txInvalidHereafter = invAfter
    , txWithdrawalSum = calcWithdrawalSum txBody
    , txMetadata = fromAllegraMetadata <$> getTxMetadata tx
    , txCertificates = mkTxCertificates txBody
    , txWithdrawals = mkTxWithdrawals txBody
    , txParamProposal = mkTxParamProposal (Allegra Standard) txBody
    , txMint = mempty -- Allegra does not support Multi-Assets
    , txRedeemer = [] -- Allegra does not support redeemers
    , txData = []
    , txScriptSizes = [] -- Allegra does not support plutus scripts
    , txScripts = scripts
    , txGuards = [] -- no transaction guards before Dijkstra
    , txRequiredGuards = [] -- no transaction guards before Dijkstra
    , txAccountBalanceIntervals = [] -- no account balance intervals before Dijkstra
    , txExtraKeyWitnesses = []
    , txVotingProcedure = []
    , txProposalProcedure = []
    , txTreasuryDonation = mempty -- Allegra does not support treasury donations
    , txSubTransactions = [] -- no nested transactions before Dijkstra
    , txDirectDeposits = [] -- no direct deposits before Dijkstra
    }
  where
    txBody :: Core.TxBody Core.TopTx AllegraEra
    txBody = tx ^. Core.bodyTxL

    outputs :: [TxOut]
    outputs = mkTxOut txBody

    scripts :: [TxScript]
    scripts = getScripts tx

    (invBefore, invAfter) = getInterval txBody

getScripts ::
  forall l era.
  (NativeScript era ~ Timelock era, AllegraEraScript era, TxAuxData era ~ AllegraTxAuxData era, Script era ~ Timelock era, EraTx era) =>
  Core.Tx l era ->
  [TxScript]
getScripts tx =
  mkTxScript
    <$> ( Map.toList (tx ^. (Core.witsTxL . Core.scriptTxWitsL))
            ++ getAuxScripts (tx ^. Core.auxDataTxL)
        )

getAuxScripts ::
  forall era.
  (NativeScript era ~ Timelock era, EraScript era, Script era ~ Timelock era) =>
  StrictMaybe (AllegraTxAuxData era) ->
  [(ScriptHash, Timelock era)]
getAuxScripts maux =
  case strictMaybeToMaybe maux of
    Nothing -> []
    Just (AllegraTxAuxData _ scrs) ->
      map (\scr -> (Core.hashScript @era scr, scr)) $ toList scrs

mkTxScript ::
  (NativeScript era ~ Timelock era, AllegraEraScript era) =>
  (ScriptHash, Timelock era) ->
  TxScript
mkTxScript (hsh, script) =
  TxScript
    { txScriptHash = unScriptHash hsh
    , txScriptType = Timelock
    , txScriptPlutusSize = Nothing
    , txScriptJson =
        Just . LBS.toStrict . Aeson.encode $
          fromTimelock script
    , txScriptCBOR = Nothing
    }

getInterval ::
  AllegraEraTxBody era =>
  TxBody l era ->
  (Maybe SlotNo, Maybe SlotNo)
getInterval txBody =
  ( strictMaybeToMaybe $ invalidBefore interval
  , strictMaybeToMaybe $ invalidHereafter interval
  )
  where
    interval = txBody ^. vldtTxBodyL
