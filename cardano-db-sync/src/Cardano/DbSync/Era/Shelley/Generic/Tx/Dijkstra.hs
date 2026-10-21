{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.Tx.Dijkstra (
  fromDijkstraTx,
  fromDijkstraTxOut,
) where

import qualified Cardano.Db as DB
import Cardano.DbSync.Era.Shelley.Generic.Metadata
import Cardano.DbSync.Era.Shelley.Generic.Script (fromDijkstraNativeScript)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Allegra (getInterval)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Alonzo (extraKeyWits, getPlutusSizes, mkCollTxIn, mkTxData, resolveRedeemers, rmCerts, rmInps, rmWdrl, txDataWitness)
import Cardano.DbSync.Era.Shelley.Generic.Tx.Shelley
import Cardano.DbSync.Era.Shelley.Generic.Tx.Types
import Cardano.DbSync.Era.Shelley.Generic.Util (hasCredScript, unCredentialHash, unScriptHash)
import Cardano.Ledger.Address (DirectDeposits (..))
import qualified Cardano.Ledger.Alonzo.Scripts as Alonzo
import qualified Cardano.Ledger.Alonzo.Tx as Alonzo
import Cardano.Ledger.Alonzo.TxAuxData (getAlonzoTxAuxDataScripts)
import Cardano.Ledger.Babbage.Core as Core hiding (Tx, TxOut)
import Cardano.Ledger.Babbage.TxBody (BabbageTxOut)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Conway.Governance
import qualified Cardano.Ledger.Core as Core
import qualified Cardano.Ledger.Credential as Ledger
import Cardano.Ledger.Dijkstra.Scripts (AccountBalanceInterval (..), AccountBalanceIntervals (..))
import Cardano.Ledger.Dijkstra.TxBody
import qualified Cardano.Ledger.Keys as Ledger
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset (..))
import qualified Cardano.Ledger.Plutus.Data as Alonzo
import Cardano.Ledger.TxIn
import Cardano.Prelude
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.ByteString.Short as SBS
import qualified Data.Map.Strict as Map
import Lens.Micro
import Ouroboros.Consensus.Cardano.Block (DijkstraEra)

fromDijkstraTx :: Bool -> Maybe Alonzo.Prices -> (Word64, Core.Tx Core.TopTx DijkstraEra) -> Tx
fromDijkstraTx ioExtraPlutus mprices (blkIndex, tx) =
  Tx
    { txHash = txHashId tx
    , txLedgerTxId = mkTxId tx
    , txBlockIndex = blkIndex
    , txCBOR = getTxCBOR tx
    , txSize = getTxSize tx
    , txValidContract = isValid2
    , txInputs =
        if not isValid2
          then collInputs
          else Map.elems $ rmInps finalMaps
    , txCollateralInputs = collInputs
    , txReferenceInputs = map fromTxIn . toList $ txBody ^. referenceInputsTxBodyL
    , txOutputs =
        if not isValid2
          then collOutputs
          else outputs
    , txCollateralOutputs =
        collOutputs
    , txFees =
        if not isValid2
          then strictMaybeToMaybe $ txBody ^. totalCollateralTxBodyL
          else Just $ txBody ^. feeTxBodyL
    , txOutSum =
        if not isValid2
          then sumTxOutCoin collOutputs
          else sumTxOutCoin outputs
    , txInvalidBefore = invalidBef
    , txInvalidHereafter = invalidAfter
    , txWithdrawalSum = calcWithdrawalSum txBody
    , txMetadata = fromAlonzoMetadata <$> getTxMetadata tx
    , txCertificates = snd <$> rmCerts finalMaps
    , txWithdrawals = Map.elems $ rmWdrl finalMaps
    , txParamProposal = []
    , txMint = txBody ^. mintTxBodyL
    , txRedeemer = redeemers
    , txData = txDataWitness tx
    , txScriptSizes = getPlutusSizes tx
    , txScripts = getDijkstraScripts tx
    , txGuards = mkGuards $ dtbGuards txBody
    , txRequiredGuards = mkRequiredGuards $ dtbRequiredTopLevelGuards txBody
    , txAccountBalanceIntervals =
        mkAccountBalanceIntervals False (dtbAccountBalanceIntervals txBody)
          <> mkAccountBalanceIntervals True (dtbStartingAccountBalanceIntervals txBody)
    , txExtraKeyWitnesses = extraKeyWits txBody
    , txVotingProcedure = Map.toList $ fmap (Map.toList . fmap VotingD) (unVotingProcedures $ dtbVotingProcedures txBody)
    , txProposalProcedure = zipWith mkProposalIndex [0 ..] $ map ProposalD $ toList $ dtbProposalProcedures txBody
    , txTreasuryDonation = dtbTreasuryDonation txBody
    , txSubTransactions =
        map (fromDijkstraSubTx ioExtraPlutus mprices blkIndex) $
          toList (txBody ^. subTransactionsTxBodyL)
    , txDirectDeposits = mkDirectDeposits $ dtbDirectDeposits txBody
    }
  where
    txBody :: Core.TxBody Core.TopTx DijkstraEra
    txBody = tx ^. Core.bodyTxL

    -- directDeposits, the two guard sets and the account balance intervals are captured,
    -- on both the top-level tx and sub-transactions. The one body field left is
    -- currentTreasuryValue, which Conway also carries and db-sync has never stored.
    -- Leios protocol parameters are captured on both epoch_param and param_proposal
    -- (see ProtoParams.hs and ParamProposal.hs).

    txId :: TxId
    txId = mkTxId tx

    outputs :: [TxOut]
    outputs = zipWith fromDijkstraTxOut [0 ..] $ toList (txBody ^. Core.outputsTxBodyL)

    -- TODO when collateral output is used as output, its index is not 0, but length of outputs
    -- even though it is the unique output of the tx.
    collOutputs :: [TxOut]
    collOutputs = zipWith fromDijkstraTxOut [collIndex ..] . toList $ (txBody ^. collateralReturnTxBodyL)

    collIndex :: Word64
    collIndex =
      case txIxFromIntegral (length outputs) of
        Just (TxIx i) -> fromIntegral i
        Nothing -> fromIntegral (maxBound :: Word16)

    -- This is true if second stage contract validation passes.
    isValid2 :: Bool
    isValid2 =
      case tx ^. Alonzo.isValidTxL of
        Alonzo.IsValid x -> x

    (finalMaps, redeemers) = resolveRedeemers ioExtraPlutus mprices tx DCert
    (invalidBef, invalidAfter) = getInterval txBody

    collInputs = mkCollTxIn txBody

    mkProposalIndex :: Word16 -> a -> (GovActionId, a)
    mkProposalIndex gix a = (GovActionId txId (GovActionIx gix), a)

-- | Build a 'Tx' for a Dijkstra nested sub-transaction. A sub-tx has its own TxId,
-- body and witnesses, but no collateral and no phase-2 validity flag of its own (the
-- enclosing top-level tx governs validity), and it cannot itself carry sub-transactions.
-- It inherits the top-level tx's block index; the parent link is set at insertion time.
-- It does have its own certificates, withdrawals, votes, proposals, treasury donation,
-- direct deposits and guard sets, all of which are captured. The guards it requires must
-- also appear in the top-level tx's supplied guards, which the ledger's UTXOW rule
-- enforces across the whole batch.
fromDijkstraSubTx :: Bool -> Maybe Alonzo.Prices -> Word64 -> Core.Tx Core.SubTx DijkstraEra -> Tx
fromDijkstraSubTx ioExtraPlutus mprices blkIndex tx =
  Tx
    { txHash = txHashId tx
    , txLedgerTxId = mkTxId tx
    , txBlockIndex = blkIndex
    , txCBOR = getTxCBOR tx
    , txSize = getTxSize tx
    , txValidContract = True
    , txInputs = Map.elems $ rmInps finalMaps
    , txCollateralInputs = []
    , txReferenceInputs = map fromTxIn . toList $ txBody ^. referenceInputsTxBodyL
    , txOutputs = outputs
    , txCollateralOutputs = []
    , txFees = Just mempty -- sub-transactions carry no fee of their own; the top tx pays
    , txOutSum = sumTxOutCoin outputs
    , txInvalidBefore = invalidBef
    , txInvalidHereafter = invalidAfter
    , txWithdrawalSum = calcWithdrawalSum txBody
    , txMetadata = fromAlonzoMetadata <$> getTxMetadata tx
    , txCertificates = snd <$> rmCerts finalMaps
    , txWithdrawals = Map.elems $ rmWdrl finalMaps
    , txParamProposal = []
    , txMint = txBody ^. mintTxBodyL
    , txRedeemer = redeemers
    , txData = txDataWitness tx
    , txScriptSizes = getPlutusSizes tx
    , txScripts = getDijkstraScripts tx
    , txGuards = mkGuards $ dstbGuards txBody
    , txRequiredGuards = mkRequiredGuards $ dstbRequiredTopLevelGuards txBody
    , -- A sub-transaction body asserts balances against the threaded account state only;
      -- 'startingAccountBalanceIntervals' is carried by the top-level body alone.
      txAccountBalanceIntervals = mkAccountBalanceIntervals False $ dstbAccountBalanceIntervals txBody
    , txExtraKeyWitnesses = extraKeyWits txBody
    , -- A sub-transaction body carries its own governance: votes, proposals and a
      -- treasury donation of its own. A proposal made in a sub-tx is identified by that
      -- sub-tx's own TxId, which is what 'mkProposalIndex' below uses.
      txVotingProcedure = Map.toList $ fmap (Map.toList . fmap VotingD) (unVotingProcedures $ dstbVotingProcedures txBody)
    , txProposalProcedure = zipWith mkProposalIndex [0 ..] $ map ProposalD $ toList $ dstbProposalProcedures txBody
    , txTreasuryDonation = dstbTreasuryDonation txBody
    , txSubTransactions = [] -- a sub-transaction cannot nest further
    , txDirectDeposits = mkDirectDeposits $ dstbDirectDeposits txBody
    }
  where
    txBody :: Core.TxBody Core.SubTx DijkstraEra
    txBody = tx ^. Core.bodyTxL

    txId :: TxId
    txId = mkTxId tx

    outputs :: [TxOut]
    outputs = zipWith fromDijkstraTxOut [0 ..] $ toList (txBody ^. Core.outputsTxBodyL)

    (finalMaps, redeemers) = resolveRedeemers ioExtraPlutus mprices tx DCert
    (invalidBef, invalidAfter) = getInterval txBody

    mkProposalIndex :: Word16 -> a -> (GovActionId, a)
    mkProposalIndex gix a = (GovActionId txId (GovActionIx gix), a)

-- | The guard credentials a tx body supplies, numbered by their position in the body's
-- ordered guard set. That position is the index the body's 'guard' redeemers point at.
-- Carried by both top-level and sub-transaction bodies.
mkGuards :: Foldable f => f (Ledger.Credential Ledger.Guard) -> [TxGuard]
mkGuards = zipWith mkGuard [0 ..] . toList
  where
    mkGuard idx cred =
      TxGuard
        { txgIndex = idx
        , txgCredential = unCredentialHash cred
        , txgHasScript = hasCredScript cred
        }

-- | The guard credentials a tx body requires of the enclosing top-level tx, with the
-- datum supplied for each. Carried by both top-level and sub-transaction bodies; for a
-- top-level body it is a requirement on its own 'guards'.
mkRequiredGuards ::
  Map (Ledger.Credential Ledger.Guard) (StrictMaybe (Alonzo.Data DijkstraEra)) ->
  [TxRequiredGuard]
mkRequiredGuards = map mkRequiredGuard . Map.toList
  where
    mkRequiredGuard (cred, mDatum) =
      TxRequiredGuard
        { txrgCredential = unCredentialHash cred
        , txrgHasScript = hasCredScript cred
        , txrgDatum = mkDatum <$> strictMaybeToMaybe mDatum
        }

    mkDatum dt = mkTxData (Alonzo.hashData dt, dt)

-- | A tx body's balance assertions about accounts. Both of a body's assertion sets have
-- this shape; 'starting' says which one is being converted, since the two are checked
-- against different account states (see 'TxAccountBalanceInterval').
mkAccountBalanceIntervals :: Bool -> AccountBalanceIntervals DijkstraEra -> [TxAccountBalanceInterval]
mkAccountBalanceIntervals starting =
  map mkInterval . Map.toList . unAccountBalanceIntervals
  where
    mkInterval (account, interval) =
      TxAccountBalanceInterval
        { txabiStarting = starting
        , txabiAccount = account
        , txabiLowerBound = lowerBound
        , txabiUpperBound = upperBound
        , txabiExactValue = exactValue
        }
      where
        (lowerBound, upperBound, exactValue) =
          case interval of
            AccountBalanceLowerBound l -> (Just $ unInclusive l, Nothing, Nothing)
            AccountBalanceUpperBound u -> (Nothing, Just $ unExclusive u, Nothing)
            AccountBalanceBothBounds l u -> (Just $ unInclusive l, Just $ unExclusive u, Nothing)
            AccountBalanceExact c -> (Nothing, Nothing, Just c)

-- | A tx body's direct deposits: lovelace paid straight into an account, keyed by the
-- account address. Carried by both top-level and sub-transaction bodies.
mkDirectDeposits :: DirectDeposits -> [TxDirectDeposit]
mkDirectDeposits =
  map (uncurry TxDirectDeposit)
    . Map.toList
    . unDirectDeposits

-- | Dijkstra-specific TxOut conversion. DijkstraNativeScript is not Timelock,
-- so we can't reuse Babbage.fromTxOut which requires NativeScript era ~ Timelock era.
fromDijkstraTxOut :: Word64 -> BabbageTxOut DijkstraEra -> TxOut
fromDijkstraTxOut index txOut =
  TxOut
    { txOutIndex = index
    , txOutAddress = txOut ^. Core.addrTxOutL
    , txOutAdaValue = ada
    , txOutMaValue = maMap
    , txOutScript = fromDijkstraScript <$> strictMaybeToMaybe mScript
    , txOutDatum = fromDijkstraDatum datum
    }
  where
    MaryValue ada (MultiAsset maMap) = txOut ^. Core.valueTxOutL
    datum = txOut ^. Core.datumTxOutL
    mScript = txOut ^. Core.referenceScriptTxOutL

fromDijkstraScript :: Alonzo.AlonzoScript DijkstraEra -> TxScript
fromDijkstraScript scr = mkDijkstraTxScript (Core.hashScript @DijkstraEra scr, scr)

fromDijkstraDatum :: Alonzo.Datum DijkstraEra -> TxOutDatum
fromDijkstraDatum bdat =
  case bdat of
    Alonzo.NoDatum -> NoDatum
    Alonzo.DatumHash hdh -> DatumHash hdh
    Alonzo.Datum binaryData ->
      let plutusData = Alonzo.binaryDataToData binaryData
       in InlineDatum $ mkTxData (Alonzo.hashData plutusData, plutusData)

-- | Dijkstra-specific script extraction. DijkstraNativeScript is not Timelock, so we
-- can't reuse Alonzo's 'mkTxScript'.
getDijkstraScripts :: Core.Tx l DijkstraEra -> [TxScript]
getDijkstraScripts tx =
  mkDijkstraTxScript
    <$> ( Map.toList (tx ^. (Core.witsTxL . Core.scriptTxWitsL))
            ++ getAuxScripts (tx ^. Core.auxDataTxL)
        )
  where
    getAuxScripts maux =
      case strictMaybeToMaybe maux of
        Nothing -> []
        Just auxData ->
          map (\scr -> (Core.hashScript @DijkstraEra scr, scr)) $
            toList $
              getAlonzoTxAuxDataScripts auxData

mkDijkstraTxScript :: (ScriptHash, Alonzo.AlonzoScript DijkstraEra) -> TxScript
mkDijkstraTxScript (hsh, script) =
  TxScript
    { txScriptHash = unScriptHash hsh
    , txScriptType = getScriptType
    , txScriptPlutusSize = getPlutusSize
    , txScriptJson = nativeJsonScript
    , txScriptCBOR = plutusCborScript
    }
  where
    getScriptType :: DB.ScriptType
    getScriptType =
      case script of
        Alonzo.NativeScript {} -> DB.Timelock
        Alonzo.PlutusScript ps -> getPlutusScriptType ps

    getPlutusSize :: Maybe Word64
    getPlutusSize =
      case script of
        Alonzo.NativeScript {} -> Nothing
        Alonzo.PlutusScript ps ->
          Just $ fromIntegral $ SBS.length $ Alonzo.unPlutusBinary $ Alonzo.plutusScriptBinary ps

    -- As in every earlier era, a native script is stored as JSON and a Plutus script as
    -- CBOR. A Dijkstra native script is a timelock extended with the guard requirement,
    -- which 'fromDijkstraNativeScript' renders in the same shape as a timelock.
    nativeJsonScript :: Maybe ByteString
    nativeJsonScript =
      case script of
        Alonzo.NativeScript s ->
          Just . LBS.toStrict . Aeson.encode $ fromDijkstraNativeScript s
        Alonzo.PlutusScript {} -> Nothing

    plutusCborScript :: Maybe ByteString
    plutusCborScript =
      case script of
        Alonzo.NativeScript {} -> Nothing
        plScript -> Just $ Core.originalBytes plScript
