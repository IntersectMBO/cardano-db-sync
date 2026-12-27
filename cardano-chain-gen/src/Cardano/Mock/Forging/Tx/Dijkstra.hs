{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Cardano.Mock.Forging.Tx.Dijkstra (
  DijkstraLedgerState,
  DijkstraUTxOIndex,
  consTxBody,
  mkSimpleTx,
  mkPaymentTx,
  mkPaymentTx',
  mkDummyTxWithSlot,
  mkUTxODijkstra,
) where

import Cardano.Ledger.Address (Withdrawals (..))
import Cardano.Ledger.Allegra.Scripts (ValidityInterval (..))
import qualified Cardano.Ledger.Babbage.Core as Core
import Cardano.Ledger.Babbage.TxOut (BabbageTxOut (..))
import Cardano.Ledger.BaseTypes (Network (..), StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Mary.Value (MaryValue (..), valueFromList)
import Cardano.Ledger.Plutus.Data (Datum (..))
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Ledger.Val (coin)
import Cardano.Mock.Forging.Tx.Alonzo (mkUTxOAlonzo)
import Cardano.Mock.Forging.Tx.Generic (resolveAddress, resolveUTxOIndex)
import Cardano.Mock.Forging.Types
import Cardano.Prelude
import Cardano.Slotting.Slot (SlotNo (..))
import Data.Sequence.Strict (StrictSeq ())
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Lens.Micro
import Ouroboros.Consensus.Cardano.Block (LedgerState)
import Ouroboros.Consensus.Shelley.Eras (DijkstraEra)
import Ouroboros.Consensus.Shelley.Ledger (ShelleyBlock)
import Prelude ()

type DijkstraUTxOIndex = UTxOIndex DijkstraEra
type DijkstraLedgerState = LedgerState (ShelleyBlock Praos2Standard DijkstraEra)

consTxBody ::
  Set TxIn ->
  StrictSeq (BabbageTxOut DijkstraEra) ->
  Coin ->
  Core.Withdrawals ->
  ValidityInterval ->
  Core.TxBody Core.TopTx DijkstraEra
consTxBody ins outs fees withdrawals vldt =
  Core.mkBasicTxBody
    & Core.inputsTxBodyL
      .~ ins
    & Core.outputsTxBodyL
      .~ outs
    & Core.feeTxBodyL
      .~ fees
    & Core.withdrawalsTxBodyL
      .~ withdrawals
    & Core.vldtTxBodyL
      .~ vldt
    & Core.networkIdTxBodyL
      .~ SJust Testnet

mkSimpleTx :: Core.TxBody Core.TopTx DijkstraEra -> Core.Tx Core.TopTx DijkstraEra
mkSimpleTx = Core.mkBasicTx

mkPaymentTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  Integer ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkPaymentTx inputIndex outputIndex amount =
  mkPaymentTx' inputIndex [(outputIndex, valueFromList (Coin amount) [])]

mkPaymentTx' ::
  DijkstraUTxOIndex ->
  [(DijkstraUTxOIndex, MaryValue)] ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkPaymentTx' inputIndex outputIndices fees state' = do
  (inputPair, _) <- resolveUTxOIndex inputIndex state'
  outputs <- mapM mkOutputs outputIndices

  let inputs = Set.singleton (fst inputPair)
      outValue = sum $ map (unCoin . coin . snd) outputIndices
      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change =
        BabbageTxOut
          addr'
          (valueFromList (Coin $ unCoin inputValue - outValue - fees) [])
          NoDatum
          SNothing

  pure $
    mkSimpleTx $
      consTxBody
        inputs
        (StrictSeq.fromList $ outputs <> [change])
        (Coin fees)
        (Withdrawals mempty)
        (ValidityInterval SNothing SNothing)
  where
    mkOutputs (outIx, val) = do
      addr <- resolveAddress outIx state'
      pure $ BabbageTxOut addr val NoDatum SNothing

mkDummyTxWithSlot :: SlotNo -> Core.Tx Core.TopTx DijkstraEra
mkDummyTxWithSlot slot =
  mkSimpleTx $
    consTxBody
      mempty
      mempty
      (Coin 0)
      (Withdrawals mempty)
      (ValidityInterval SNothing (SJust slot))

mkUTxODijkstra ::
  Core.Tx Core.TopTx DijkstraEra ->
  [(TxIn, BabbageTxOut DijkstraEra)]
mkUTxODijkstra = mkUTxOAlonzo
