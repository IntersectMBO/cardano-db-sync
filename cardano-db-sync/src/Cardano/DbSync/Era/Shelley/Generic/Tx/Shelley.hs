{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.Tx.Shelley (
  fromShelleyTx,
  getTxCBOR,
  getTxSize,
  mkTxIn,
  fromTxIn,
  mkTxOut,
  mkTxWithdrawals,
  mkTxWithdrawal,
  mkTxCertificates,
  toShelleyCert,
  mkTxCertificate,
  calcWithdrawalSum,
  getTxMetadata,
  mkTxParamProposal,
  txHashId,
  mkTxId,
  txHashFromSafe,
) where

import qualified Cardano.Crypto.Hash as Crypto
import Cardano.Db (ScriptType (..))
import Cardano.DbSync.Era.Shelley.Generic.Metadata
import Cardano.DbSync.Era.Shelley.Generic.ParamProposal
import Cardano.DbSync.Era.Shelley.Generic.Script (fromMultiSig)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Types
import Cardano.DbSync.Era.Shelley.Generic.Util
import Cardano.DbSync.Era.Shelley.Generic.Witness
import Cardano.Ledger.BaseTypes (TxIx (..), strictMaybeToMaybe)
import Cardano.Ledger.Binary.Encoding (EncCBOR, serialize')
import Cardano.Ledger.Coin (Coin (..))
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Hashes (SafeHash, ScriptHash (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Shelley.Scripts (MultiSig)
import qualified Cardano.Ledger.Shelley.TxBody as Shelley
import Cardano.Ledger.Shelley.TxCert
import qualified Cardano.Ledger.TxIn as Ledger
import Cardano.Prelude
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Coerce (coerce)
import qualified Data.Map.Strict as Map
import Lens.Micro ((^.))
import Ouroboros.Consensus.Cardano.Block (ShelleyEra)

fromShelleyTx :: (Word64, Core.Tx Core.TopTx ShelleyEra) -> Tx
fromShelleyTx (blkIndex, tx) =
  Tx
    { txHash = txHashId tx
    , txLedgerTxId = mkTxId tx
    , txBlockIndex = blkIndex
    , txCBOR = getTxCBOR tx
    , txSize = getTxSize tx
    , txValidContract = True
    , txInputs = mkTxIn txBody
    , txCollateralInputs = [] -- Shelley does not have collateral inputs
    , txReferenceInputs = [] -- Shelley does not have reference inputs
    , txOutputs = outputs
    , txCollateralOutputs = [] -- Shelley does not have collateral outputs
    , txFees = Just $ txBody ^. Core.feeTxBodyL
    , txOutSum = sumTxOutCoin outputs
    , txInvalidBefore = Nothing
    , txInvalidHereafter = Just $ txBody ^. Shelley.ttlTxBodyL
    , txWithdrawalSum = calcWithdrawalSum txBody
    , txMetadata = fromShelleyMetadata <$> getTxMetadata tx
    , txCertificates = mkTxCertificates txBody
    , txWithdrawals = mkTxWithdrawals txBody
    , txParamProposal = mkTxParamProposal (Shelley Standard) txBody
    , txMint = mempty -- Shelley does not support multi-assets
    , txRedeemer = [] -- Shelley does not support redeemers
    , txData = []
    , txScriptSizes = [] -- Shelley does not support plutus scripts
    , txScripts = scripts
    , txExtraKeyWitnesses = []
    , txVotingProcedure = []
    , txProposalProcedure = []
    , txTreasuryDonation = mempty -- Shelley does not support treasury donations
    , txSubTransactions = [] -- no nested transactions before Dijkstra
    , txDirectDeposits = [] -- no direct deposits before Dijkstra
    , txGuards = [] -- no transaction guards before Dijkstra
    , txRequiredGuards = []
    , txAccountBalanceIntervals = [] -- no balance assertions before Dijkstra
    }
  where
    txBody :: Core.TxBody Core.TopTx ShelleyEra
    txBody = tx ^. Core.bodyTxL

    outputs :: [TxOut]
    outputs = mkTxOut txBody

    scripts :: [TxScript]
    scripts =
      mkTxScript <$> Map.toList (tx ^. Core.witsTxL . Core.scriptTxWitsL)

    mkTxScript :: (ScriptHash, MultiSig ShelleyEra) -> TxScript
    mkTxScript (hsh, script) =
      TxScript
        { txScriptHash = unScriptHash hsh
        , txScriptType = MultiSig
        , txScriptPlutusSize = Nothing
        , txScriptJson = Just . LBS.toStrict . Aeson.encode $ fromMultiSig script
        , txScriptCBOR = Nothing
        }

mkTxOut ::
  forall l era.
  (Core.EraTxBody era, Core.Value era ~ Coin) =>
  Core.TxBody l era ->
  [TxOut]
mkTxOut txBody = zipWith fromTxOut [0 ..] $ toList (txBody ^. Core.outputsTxBodyL)
  where
    fromTxOut index txOut =
      TxOut
        { txOutIndex = index
        , txOutAddress = txOut ^. Core.addrTxOutL
        , txOutAdaValue = txOut ^. Core.valueTxOutL
        , txOutMaValue = mempty -- Shelley does not support multi-assets
        , txOutScript = Nothing
        , txOutDatum = NoDatum -- Shelley does not support plutus data
        }

fromTxIn :: Ledger.TxIn -> TxIn
fromTxIn (Ledger.TxIn (Ledger.TxId txid) (TxIx w64)) =
  TxIn
    { txInIndex = fromIntegral w64
    , txInRedeemerIndex = Nothing
    , txInTxId = Ledger.TxId txid
    }

txHashId :: Core.EraTx era => Core.Tx l era -> ByteString
txHashId = safeHashToByteString . txSafeHash

txSafeHash :: Core.EraTx era => Core.Tx l era -> SafeHash Shelley.EraIndependentTxBody
txSafeHash tx = Core.hashAnnotated (tx ^. Core.bodyTxL)

mkTxId :: Core.EraTx era => Core.Tx l era -> Ledger.TxId
mkTxId = Ledger.TxId . txSafeHash

txHashFromSafe :: SafeHash Core.EraIndependentTxBody -> ByteString
txHashFromSafe = Crypto.hashToBytes . Core.extractHash

getTxSize :: Core.EraTx era => Core.Tx l era -> Word64
getTxSize tx = fromIntegral $ tx ^. Core.sizeTxF

-- | The ledger gives no block-format codec for a pre-Dijkstra transaction, only the mempool
-- one, and there the two encodings are the same bytes. Dijkstra's are not: it omits the
-- phase-2 validity flag from the mempool format, so it encodes its own (see Tx/Dijkstra.hs).
getTxCBOR ::
  forall era.
  (Core.Era era, EncCBOR (MempoolTx era)) =>
  Core.Tx Core.TopTx era ->
  ByteString
getTxCBOR = serialize' (Core.eraProtVerLow @era) . UnsafeMkMempoolTx

mkTxIn ::
  Core.EraTxBody era =>
  Core.TxBody l era ->
  [TxIn]
mkTxIn txBody = map fromTxIn $ toList $ txBody ^. Core.inputsTxBodyL

calcWithdrawalSum ::
  Core.EraTxBody era =>
  Core.TxBody l era ->
  Coin
calcWithdrawalSum bd =
  Coin $ sum $ map unCoin $ Map.elems $ Core.unWithdrawals $ bd ^. Core.withdrawalsTxBodyL

getTxMetadata :: Core.EraTx era => Core.Tx l era -> Maybe (Core.TxAuxData era)
getTxMetadata tx = strictMaybeToMaybe (tx ^. Core.auxDataTxL)

mkTxWithdrawals ::
  Shelley.ShelleyEraTxBody era =>
  Core.TxBody l era ->
  [TxWithdrawal]
mkTxWithdrawals bd =
  map mkTxWithdrawal $ Map.toList $ Core.unWithdrawals $ bd ^. Core.withdrawalsTxBodyL

mkTxWithdrawal :: (Core.AccountAddress, Coin) -> TxWithdrawal
mkTxWithdrawal (ra, c) =
  TxWithdrawal
    { txwRedeemerIndex = Nothing
    , txwRewardAccount = ra
    , txwAmount = c
    }

mkTxParamProposal ::
  Shelley.ShelleyEraTxBody era =>
  Witness era ->
  Core.TxBody Core.TopTx era ->
  [ParamProposal]
mkTxParamProposal witness txBody =
  maybe [] (convertParamProposal witness) $ strictMaybeToMaybe (txBody ^. Shelley.updateTxBodyL)

mkTxCertificates ::
  forall l era.
  ( Shelley.ShelleyEraTxBody era
  , TxCert era ~ ShelleyTxCert era
  ) =>
  Core.TxBody l era ->
  [TxCertificate]
mkTxCertificates bd =
  zipWith mkTxCertificate [0 ..] $ toShelleyCert <$> toList (bd ^. Core.certsTxBodyL)

{-# ANN toShelleyCert ("HLint: ignore Avoid restricted function" :: [Char]) #-}
toShelleyCert :: ShelleyTxCert era -> ShelleyCert
toShelleyCert cert = case cert of
  ShelleyTxCertDelegCert a -> ShelleyTxCertDelegCert a
  -- The pool cert is era-independent, so coerce its phantom era to ShelleyEra.
  ShelleyTxCertPool a -> ShelleyTxCertPool (coerce a)
  ShelleyTxCertGenesisDeleg a -> ShelleyTxCertGenesisDeleg a
  ShelleyTxCertMir a -> ShelleyTxCertMir a

mkTxCertificate :: Word16 -> ShelleyCert -> TxCertificate
mkTxCertificate idx dcert =
  TxCertificate
    { txcRedeemerIndex = Nothing
    , txcIndex = idx
    , txcCert = SCert dcert
    }
