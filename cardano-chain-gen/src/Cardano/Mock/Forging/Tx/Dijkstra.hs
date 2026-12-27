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
  mkDepositTx,
  mkGuardTx,
  mkBalanceIntervalTx,
  mkSubTx,
  mkDCertTxPools,
  mkPoolRegTx,
  mkRequiredGuardSubTx,
  mkStartingBalanceIntervalTx,
  leiosBlsKey,
  mkLeiosCert,
  mkDummyTxWithSlot,
  mkUTxODijkstra,
) where

import Cardano.Base.Bytes (byteArrayFromByteString)
import Cardano.Crypto.DSIGN.Class (createPossessionProofDSIGN, deriveVerKeyDSIGN, genKeyDSIGN, seedSizeDSIGN, signDSIGN)
import Cardano.Crypto.Leios (BitField (..), LeiosCert (..), LeiosDSIGN, mkLeiosVerificationKey)
import Cardano.Crypto.Seed (mkSeedFromBytes)
import Cardano.Ledger.Address (AccountAddress (..), AccountId (..), DirectDeposits (..), Withdrawals (..))
import Cardano.Ledger.Allegra.Scripts (ValidityInterval (..))
import qualified Cardano.Ledger.Babbage.Core as Core
import Cardano.Ledger.Babbage.TxOut (BabbageTxOut (..))
import Cardano.Ledger.BaseTypes (Network (..), StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.TxCert (ConwayEraTxCert (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra.Scripts (AccountBalanceInterval (..), AccountBalanceIntervals (..))
import Cardano.Ledger.Dijkstra.TxBody (DijkstraEraTxBody (..))
import Cardano.Ledger.Dijkstra.TxCert (DijkstraTxCert (..))
import Cardano.Ledger.Keys (KeyHash (..), KeyRole (..), coerceKeyRole)
import Cardano.Ledger.Mary.Value (MaryValue (..), valueFromList)
import Cardano.Ledger.Plutus.Data (Datum (..))
import Cardano.Ledger.Shelley.LedgerState (certPStateL, esLState, lsCertState, nesEs, psStakePools)
import Cardano.Ledger.State (BlsKey (..), sppBlsKeyL, stakePoolStateToStakePoolParams)
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Ledger.Val (coin)
import Cardano.Mock.Forging.Tx.Alonzo (mkUTxOAlonzo)
import Cardano.Mock.Forging.Tx.Generic (consPoolParams, getPoolStakeCreds, resolveAddress, resolvePool, resolveStakeCreds, resolveUTxOIndex)
import Cardano.Mock.Forging.Types
import Cardano.Prelude
import Cardano.Slotting.Slot (SlotNo (..))
import qualified Data.ByteString as BS
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.OSet.Strict as OSet
import Data.Sequence.Strict (StrictSeq ())
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Lens.Micro
import Ouroboros.Consensus.Cardano.Block (LedgerState)
import Ouroboros.Consensus.Shelley.Eras (DijkstraEra)
import Ouroboros.Consensus.Shelley.Ledger (ShelleyBlock)
import qualified Ouroboros.Consensus.Shelley.Ledger.Ledger as Consensus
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

-- | A payment that also pays lovelace straight into an account, with no output of its
-- own. The deposit comes out of the change, so the body still balances.
mkDepositTx ::
  DijkstraUTxOIndex ->
  StakeIndex ->
  Integer ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkDepositTx inputIndex stakeIndex amount fees state' = do
  (inputPair, _) <- resolveUTxOIndex inputIndex state'
  cred <- resolveStakeCreds stakeIndex state'

  let BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change =
        BabbageTxOut
          addr'
          (valueFromList (Coin $ unCoin inputValue - amount - fees) [])
          NoDatum
          SNothing
      deposits =
        DirectDeposits $
          Map.singleton (AccountAddress Testnet (AccountId cred)) (Coin amount)

  pure $
    mkSimpleTx $
      consTxBody
        (Set.singleton (fst inputPair))
        (StrictSeq.singleton change)
        (Coin fees)
        (Withdrawals mempty)
        (ValidityInterval SNothing SNothing)
        & directDepositsTxBodyL .~ deposits

-- | A payment carrying guard credentials, the Dijkstra replacement for required signers.
mkGuardTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  [StakeIndex] ->
  Integer ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkGuardTx inputIndex outputIndex stakeIndices amount fees state' = do
  tx <- mkPaymentTx inputIndex outputIndex amount fees state'
  guards <- mapM (fmap coerceKeyRole . flip resolveStakeCreds state') stakeIndices
  pure $ tx & Core.bodyTxL . guardsTxBodyL .~ OSet.fromList guards

-- | A payment asserting what an account's balance has to be. One assertion of each shape
-- the ledger has, so the exact value and both bounds are exercised.
mkBalanceIntervalTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  [(StakeIndex, AccountBalanceInterval DijkstraEra)] ->
  Integer ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkBalanceIntervalTx inputIndex outputIndex intervals amount fees state' = do
  tx <- mkPaymentTx inputIndex outputIndex amount fees state'
  entries <- forM intervals $ \(stakeIndex, interval) -> do
    cred <- resolveStakeCreds stakeIndex state'
    pure (AccountAddress Testnet (AccountId cred), interval)
  pure $
    tx
      & Core.bodyTxL . accountBalanceIntervalsTxBodyL
        .~ AccountBalanceIntervals (Map.fromList entries)

-- | A top-level payment carrying one sub-transaction, which spends an input of its own
-- and pays it back in full. Sub-transactions carry no fee of their own.
mkSubTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkSubTx topIndex subIndex fees state' = do
  (topPair, _) <- resolveUTxOIndex topIndex state'
  (subPair, _) <- resolveUTxOIndex subIndex state'

  let BabbageTxOut topAddr (MaryValue topValue _) _ _ = snd topPair
      topChange =
        BabbageTxOut
          topAddr
          (valueFromList (Coin $ unCoin topValue - fees) [])
          NoDatum
          SNothing

      subBody :: Core.TxBody Core.SubTx DijkstraEra
      subBody =
        Core.mkBasicTxBody
          & Core.inputsTxBodyL .~ Set.singleton (fst subPair)
          & Core.outputsTxBodyL .~ StrictSeq.singleton (snd subPair)
          & Core.networkIdTxBodyL .~ SJust Testnet

      subTx :: Core.Tx Core.SubTx DijkstraEra
      subTx = Core.mkBasicTx subBody

  pure $
    mkSimpleTx $
      consTxBody
        (Set.singleton (fst topPair))
        (StrictSeq.singleton topChange)
        (Coin fees)
        (Withdrawals mempty)
        (ValidityInterval SNothing SNothing)
        & subTransactionsTxBodyL .~ OMap.fromFoldable [subTx]

-- | Register every stake credential the genesis pools use, so that the account-level
-- features below have accounts to point at. Dijkstra dropped the deposit-less
-- registration certificate, so each one carries an explicit deposit.
mkDCertTxPools :: DijkstraLedgerState mk -> Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkDCertTxPools state' =
  Right $
    mkSimpleTx $
      consTxBody
        mempty
        mempty
        (Coin 0)
        (Withdrawals mempty)
        (ValidityInterval SNothing SNothing)
        & Core.certsTxBodyL .~ StrictSeq.fromList certs
  where
    certs = map (`mkRegDepositTxCert` Coin 0) (getCreds state')

    getCreds = nub . concatMap getPoolStakeCreds . Map.elems . stakePoolParams

    stakePoolParams =
      Map.mapWithKey (stakePoolStateToStakePoolParams Testnet)
        . psStakePools
        . (^. certPStateL)
        . lsCertState
        . esLState
        . nesEs
        . Consensus.shelleyLedgerState

-- | A deterministic Leios BLS key with its proof of possession, for a pool registration
-- to declare. The proof is real, so the ledger would accept it.
leiosBlsKey :: Word8 -> BlsKey
leiosBlsKey tag =
  BlsKey
    { blsPubKey = mkLeiosVerificationKey (deriveVerKeyDSIGN sk)
    , blsPossessionProof = createPossessionProofDSIGN sk
    }
  where
    sk =
      genKeyDSIGN @LeiosDSIGN . mkSeedFromBytes $
        BS.replicate (fromIntegral (seedSizeDSIGN (Proxy @LeiosDSIGN))) tag

-- | Register a pool that declares a Leios BLS key, so that the key and its proof of
-- possession reach @pool_update@.
mkPoolRegTx ::
  DijkstraUTxOIndex ->
  PoolIndex ->
  StakeIndex ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkPoolRegTx inputIndex poolIndex stakeIndex fees state' = do
  (inputPair, _) <- resolveUTxOIndex inputIndex state'
  rwCred <- resolveStakeCreds stakeIndex state'

  let poolId = resolvePool poolIndex state'
      owner = case rwCred of
        KeyHashObj kh -> [KeyHash (unKeyHash kh) :: KeyHash Staking]
        _otherwise -> []
      params =
        consPoolParams poolId rwCred owner
          & sppBlsKeyL .~ SJust (leiosBlsKey 1)

      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change =
        BabbageTxOut
          addr'
          (valueFromList (Coin $ unCoin inputValue - fees) [])
          NoDatum
          SNothing

  pure $
    mkSimpleTx $
      consTxBody
        (Set.singleton (fst inputPair))
        (StrictSeq.singleton change)
        (Coin fees)
        (Withdrawals mempty)
        (ValidityInterval SNothing SNothing)
        & Core.certsTxBodyL .~ StrictSeq.singleton (DijkstraTxCertPool (Core.RegPool params))

-- | A sub-transaction that requires guard credentials of its enclosing transaction.
mkRequiredGuardSubTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  [StakeIndex] ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkRequiredGuardSubTx topIndex subIndex stakeIndices fees state' = do
  tx <- mkSubTx topIndex subIndex fees state'
  guards <- mapM (fmap coerceKeyRole . flip resolveStakeCreds state') stakeIndices
  let required = Map.fromList [(g, SNothing) | g <- guards]
  pure $
    tx
      & Core.bodyTxL . subTransactionsTxBodyL
        %~ OMap.fromFoldable
          . map (Core.bodyTxL . requiredTopLevelGuardsTxBodyL .~ required)
          . toList
      & Core.bodyTxL . guardsTxBodyL .~ OSet.fromList guards

-- | Balance assertions the enclosing transaction makes at its start, which land with the
-- starting flag set.
mkStartingBalanceIntervalTx ::
  DijkstraUTxOIndex ->
  DijkstraUTxOIndex ->
  [(StakeIndex, AccountBalanceInterval DijkstraEra)] ->
  Integer ->
  Integer ->
  DijkstraLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx DijkstraEra)
mkStartingBalanceIntervalTx inputIndex outputIndex intervals amount fees state' = do
  tx <- mkPaymentTx inputIndex outputIndex amount fees state'
  entries <- forM intervals $ \(stakeIndex, interval) -> do
    cred <- resolveStakeCreds stakeIndex state'
    pure (AccountAddress Testnet (AccountId cred), interval)
  pure $
    tx
      & Core.bodyTxL . startingAccountBalanceIntervalsTxBodyL
        .~ AccountBalanceIntervals (Map.fromList entries)

-- | A Leios certificate signed by one committee seat. The signature is real, over the
-- given message; the bitfield marks seat zero.
mkLeiosCert :: ByteString -> LeiosCert
mkLeiosCert msg =
  LeiosCert
    { leiosCertSigners = BitField (byteArrayFromByteString (BS.singleton 0x80))
    , leiosCertSignature = signDSIGN () msg sk
    }
  where
    sk =
      genKeyDSIGN @LeiosDSIGN . mkSeedFromBytes $
        BS.replicate (fromIntegral (seedSizeDSIGN (Proxy @LeiosDSIGN))) 1
