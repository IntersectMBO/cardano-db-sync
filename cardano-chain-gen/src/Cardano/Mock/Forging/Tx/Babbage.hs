{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
#if __GLASGOW_HASKELL__ >= 908
{-# OPTIONS_GHC -Wno-x-partial #-}
#endif
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Mock.Forging.Tx.Babbage (
  BabbageUTxOIndex,
  BabbageLedgerState,
  TxOutScriptType (..),
  DatumType (..),
  ReferenceScript (..),
  consTxBody,
  addValidityInterval,
  consPaymentTxBody,
  consCertTxBody,
  mkPaymentTx,
  mkPaymentTx',
  scriptSucceeds,
  getDatum,
  getInlineScript,
  mkLockByScriptTx,
  mkOutFromType,
  mkUnlockScriptTx,
  mkUnlockScriptTxBabbage,
  mkScriptInp,
  mkMAssetsScriptTx,
  mkDCertTx,
  mkSimpleDCertTx,
  mkDummyRegisterTx,
  mkDCertPoolTx,
  mkScriptDCertTx,
  mkDepositTxPools,
  mkDCertTxPools,
  mkSimpleTx,
  consPoolParams,
  consPoolParamsTwoOwners,
  mkScriptTx,
  mkWitnesses,
  mkUTxOBabbage,
  mkUTxOCollBabbage,
  mkParamUpdateTx,
  mkFullTx,
  mkAuxDataTx,
  mkDummyTxWithSlot,
  emptyTxBody,
  emptyTx,
) where

import Cardano.Ledger.Address
import Cardano.Ledger.Allegra.Scripts
import Cardano.Ledger.Alonzo.Core
import Cardano.Ledger.Alonzo.Scripts
import qualified Cardano.Ledger.Alonzo.TxAuxData as Alonzo
import Cardano.Ledger.Babbage.Collateral (collOuts)
import Cardano.Ledger.Babbage.Tx
import Cardano.Ledger.Babbage.TxBody
import Cardano.Ledger.Babbage.TxOut
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary
import Cardano.Ledger.Coin
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Credential
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Mary.Value
import qualified Cardano.Ledger.Plutus.Data as Alonzo

-- import Cardano.Ledger.Hashes (ADDRHASH)
import Cardano.Ledger.Plutus.Language
import Cardano.Ledger.Shelley.PParams
import Cardano.Ledger.Shelley.TxAuxData
import Cardano.Ledger.Shelley.TxCert
import Cardano.Ledger.Shelley.UTxO
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Ledger.Val
import Cardano.Mock.Forging.Tx.Alonzo (addValidityInterval, mkScriptMint', mkScriptTx, mkUTxOAlonzo, mkWitnesses)
import Cardano.Mock.Forging.Tx.Alonzo.ScriptsExamples
import Cardano.Mock.Forging.Tx.Generic
import Cardano.Mock.Forging.Types
import Cardano.Prelude hiding (sum, (.))
import Data.ByteString.Short (ShortByteString)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import qualified Data.Maybe.Strict as Strict
import Data.MemPack.Buffer (byteArrayFromShortByteString)
import Data.Sequence.Strict (StrictSeq)
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Lens.Micro
import Ouroboros.Consensus.Cardano.Block (LedgerState)
import Ouroboros.Consensus.Shelley.Eras (BabbageEra)
import Ouroboros.Consensus.Shelley.Ledger (ShelleyBlock)
import Prelude hiding (map)

type BabbageUTxOIndex = UTxOIndex BabbageEra

type BabbageLedgerState = LedgerState (ShelleyBlock PraosStandard BabbageEra)

data TxOutScriptType
  = TxOutNoInline Bool -- nothing is inlined, like in Alonzo
  | TxOutInline Bool DatumType ReferenceScript -- validScript, inlineDatum, reference script

data DatumType
  = NotInlineDatum
  | InlineDatum
  | InlineDatumCBOR ShortByteString

data ReferenceScript
  = NoReferenceScript
  | ReferenceScript Bool

consTxBody ::
  Set TxIn ->
  Set TxIn ->
  Set TxIn ->
  StrictSeq (BabbageTxOut BabbageEra) ->
  StrictMaybe (BabbageTxOut BabbageEra) ->
  Coin ->
  MultiAsset ->
  [ShelleyTxCert BabbageEra] ->
  Core.Withdrawals ->
  TxBody Core.TopTx BabbageEra
consTxBody ins cols ref outs collOut fees minted certs wdrl =
  BabbageTxBody
    ins
    cols
    ref
    (fmap (`Sized` 0) outs)
    (fmap (`Sized` 0) collOut)
    Strict.SNothing
    (StrictSeq.fromList certs)
    wdrl
    fees
    (ValidityInterval SNothing SNothing)
    Strict.SNothing
    mempty
    minted
    Strict.SNothing
    Strict.SNothing
    (Strict.SJust Testnet)

consPaymentTxBody ::
  Set TxIn ->
  Set TxIn ->
  Set TxIn ->
  StrictSeq (BabbageTxOut BabbageEra) ->
  StrictMaybe (BabbageTxOut BabbageEra) ->
  Coin ->
  MultiAsset ->
  TxBody Core.TopTx BabbageEra
consPaymentTxBody ins cols ref outs colOut fees minted = consTxBody ins cols ref outs colOut fees minted mempty (Withdrawals mempty)

consCertTxBody :: Maybe TxIn -> [ShelleyTxCert BabbageEra] -> Core.Withdrawals -> TxBody Core.TopTx BabbageEra
consCertTxBody ref = consTxBody mempty mempty (toSet ref) mempty SNothing (Coin 0) mempty
  where
    toSet Nothing = mempty
    toSet (Just a) = Set.singleton a

mkPaymentTx ::
  BabbageUTxOIndex ->
  BabbageUTxOIndex ->
  Integer ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkPaymentTx inputIndex outputIndex amount fees sta = do
  (inputPair, _) <- resolveUTxOIndex inputIndex sta
  addr <- resolveAddress outputIndex sta

  let input = Set.singleton $ fst inputPair
      output = BabbageTxOut addr (valueFromList (Coin amount) []) Alonzo.NoDatum SNothing
      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change = BabbageTxOut addr' (valueFromList (Coin $ unCoin inputValue - amount - fees) []) Alonzo.NoDatum SNothing
  Right $ mkSimpleTx True $ consPaymentTxBody input mempty mempty (StrictSeq.fromList [output, change]) SNothing (Coin fees) mempty

mkPaymentTx' ::
  BabbageUTxOIndex ->
  [(BabbageUTxOIndex, MaryValue)] ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkPaymentTx' inputIndex outputIndex sta = do
  inputPair <- fst <$> resolveUTxOIndex inputIndex sta
  outps <- mapM mkOuts outputIndex

  let inps = Set.singleton $ fst inputPair
      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      outValue = sum (unCoin . coin . snd <$> outputIndex)
      change = BabbageTxOut addr' (valueFromList (Coin $ unCoin inputValue - outValue) []) Alonzo.NoDatum SNothing
  Right $ mkSimpleTx True $ consPaymentTxBody inps mempty mempty (StrictSeq.fromList $ outps ++ [change]) SNothing (Coin 0) mempty
  where
    mkOuts (outIx, vl) = do
      addr <- resolveAddress outIx sta
      Right $ BabbageTxOut addr vl Alonzo.NoDatum SNothing

scriptSucceeds :: TxOutScriptType -> Bool
scriptSucceeds st =
  case st of
    TxOutNoInline sc -> sc
    TxOutInline sc _ _ -> sc

getDatum :: TxOutScriptType -> DatumType
getDatum st =
  case st of
    TxOutNoInline {} -> NotInlineDatum
    TxOutInline _ inl _ -> inl

getInlineScript :: TxOutScriptType -> StrictMaybe Bool
getInlineScript st =
  case st of
    TxOutNoInline {} -> SNothing
    TxOutInline _ _ rs ->
      case rs of
        NoReferenceScript -> SNothing
        ReferenceScript rs' -> SJust rs'

mkLockByScriptTx ::
  BabbageUTxOIndex ->
  [TxOutScriptType] ->
  Integer ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkLockByScriptTx inputIndex txOutTypes amount fees sta = do
  (inputPair, _) <- resolveUTxOIndex inputIndex sta

  let input = Set.singleton $ fst inputPair
      outs = mkOutFromType amount <$> txOutTypes
      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change = BabbageTxOut addr' (valueFromList (Coin $ unCoin inputValue - amount - fees) []) Alonzo.NoDatum SNothing
  -- No witnesses are necessary when the outputs is a script address. Only when it's consumed.
  Right $ mkSimpleTx True $ consPaymentTxBody input mempty mempty (StrictSeq.fromList $ outs <> [change]) SNothing (Coin fees) mempty

mkOutFromType :: Integer -> TxOutScriptType -> BabbageTxOut BabbageEra
mkOutFromType amount txOutType =
  let outAddress = if scriptSucceeds txOutType then alwaysSucceedsScriptAddr else alwaysFailsScriptAddr
      datahash = hashData @BabbageEra plutusDataList
      dt = case getDatum txOutType of
        NotInlineDatum -> Alonzo.DatumHash datahash
        InlineDatum -> Alonzo.Datum (Alonzo.dataToBinaryData plutusDataList)
        InlineDatumCBOR sbs -> Alonzo.Datum $ either error id $ Alonzo.makeBinaryData $ byteArrayFromShortByteString sbs
      scpt :: StrictMaybe (AlonzoScript BabbageEra) = case getInlineScript txOutType of
        SNothing -> SNothing
        SJust True -> SJust alwaysSucceedsScript
        SJust False -> SJust alwaysFailsScript
   in BabbageTxOut outAddress (valueFromList (Coin amount) []) dt scpt

mkUnlockScriptTx ::
  [BabbageUTxOIndex] ->
  BabbageUTxOIndex ->
  BabbageUTxOIndex ->
  Bool ->
  Integer ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkUnlockScriptTx inputIndex colInputIndex outputIndex succeeds amount fees sta = do
  inputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) inputIndex
  (colInputPair, _) <- resolveUTxOIndex colInputIndex sta
  addr <- resolveAddress outputIndex sta

  let inpts = Set.fromList $ fst <$> inputPairs
      colInput = Set.singleton $ fst colInputPair
      output = BabbageTxOut addr (valueFromList (Coin amount) []) Alonzo.NoDatum SNothing
  Right
    $ MkBabbageTx
    $ mkScriptTx
      succeeds
      (mapMaybe mkScriptInp' $ zip [0 ..] inputPairs)
    $ consPaymentTxBody inpts colInput mempty (StrictSeq.fromList [output]) SNothing (Coin fees) mempty

mkUnlockScriptTxBabbage ::
  [BabbageUTxOIndex] ->
  BabbageUTxOIndex ->
  BabbageUTxOIndex ->
  [BabbageUTxOIndex] ->
  Bool ->
  Bool ->
  Integer ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkUnlockScriptTxBabbage inputIndex colInputIndex outputIndex refInput compl succeeds amount fees sta = do
  inputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) inputIndex
  refInputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) refInput
  (colInputPair, _) <- resolveUTxOIndex colInputIndex sta
  addr <- resolveAddress outputIndex sta

  let inpts = Set.fromList $ fst <$> inputPairs
      colOut = maybeToStrictMaybe $ mkOutFromType amount <$> collTxOutType
      refInpts = Set.fromList $ fst <$> refInputPairs
      colInput = Set.singleton $ fst colInputPair
      output = BabbageTxOut addr (valueFromList (Coin amount) []) Alonzo.NoDatum SNothing
  Right
    $ MkBabbageTx
    $ mkScriptTx
      succeeds
      (mapMaybe mkScriptInp' $ zip [0 ..] inputPairs)
    $ consPaymentTxBody inpts colInput refInpts (StrictSeq.fromList [output]) colOut (Coin fees) mempty
  where
    collTxOutType =
      if compl
        then Just $ TxOutInline True InlineDatum (ReferenceScript True)
        else Just $ TxOutNoInline True

mkScriptInp' ::
  BabbageEraTxOut era =>
  (Word64, (TxIn, Core.TxOut era)) ->
  Maybe (AlonzoPlutusPurpose AsIx era, Maybe (ScriptHash, Script era))
mkScriptInp' = fmap (first $ AlonzoSpending . AsIx) . mkScriptInp

mkScriptInp ::
  BabbageEraTxOut era =>
  (Word64, (TxIn, Core.TxOut era)) ->
  Maybe (Word32, Maybe (ScriptHash, Script era))
mkScriptInp (n, (_txIn, txOut)) =
  case mscr of
    SNothing
      | addr == alwaysFailsScriptAddr ->
          Just (fromIntegral n, Just (alwaysFailsScriptHash, alwaysFailsScript))
    SNothing
      | addr == alwaysSucceedsScriptAddr ->
          Just (fromIntegral n, Just (alwaysSucceedsScriptHash, alwaysSucceedsScript))
    SNothing
      | addr == alwaysMintScriptAddr ->
          Just (fromIntegral n, Just (alwaysMintScriptHash, alwaysMintScript))
    SJust _ ->
      Just (fromIntegral n, Nothing)
    _ -> Nothing
  where
    addr = txOut ^. Core.addrTxOutL
    mscr = txOut ^. referenceScriptTxOutL

mkMAssetsScriptTx ::
  [BabbageUTxOIndex] ->
  BabbageUTxOIndex ->
  [(BabbageUTxOIndex, MaryValue)] ->
  [BabbageUTxOIndex] ->
  MultiAsset ->
  Bool ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkMAssetsScriptTx inputIndex colInputIndex outputIndex refInput minted succeeds fees sta = do
  inputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) inputIndex
  refInputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) refInput
  colInput <- Set.singleton . fst . fst <$> resolveUTxOIndex colInputIndex sta
  outps <- mapM mkOuts outputIndex
  let inpts = Set.fromList $ fst <$> inputPairs
      refInpts = Set.fromList $ fst <$> refInputPairs
  Right
    $ MkBabbageTx
    $ mkScriptTx
      succeeds
      ( mapMaybe mkScriptInp' (zip [0 ..] inputPairs)
          ++ mkScriptMint' minted
      )
    $ consPaymentTxBody inpts colInput refInpts (StrictSeq.fromList outps) SNothing (Coin fees) minted
  where
    mkOuts (outIx, vl) = do
      addr <- resolveAddress outIx sta
      Right $ BabbageTxOut addr vl (Alonzo.DatumHash (hashData @BabbageEra plutusDataList)) SNothing

mkDCertTx ::
  [ShelleyTxCert BabbageEra] ->
  Core.Withdrawals ->
  Maybe TxIn ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkDCertTx certs wdrl ref = Right $ mkSimpleTx True $ consCertTxBody ref certs wdrl

mkSimpleDCertTx ::
  [(StakeIndex, Credential Core.Staking -> ShelleyTxCert BabbageEra)] ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkSimpleDCertTx consDert st = do
  dcerts <- forM consDert $ \(stakeIndex, mkDCert) -> do
    cred <- resolveStakeCreds stakeIndex st
    pure $ mkDCert cred
  mkDCertTx dcerts (Withdrawals mempty) Nothing

mkDummyRegisterTx :: Int -> Int -> Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkDummyRegisterTx n m =
  mkDCertTx
    (ShelleyTxCertDelegCert . ShelleyRegCert . KeyHashObj . KeyHash . mkDummyHash (Proxy @ADDRHASH) . fromIntegral <$> [n, m])
    (Withdrawals mempty)
    Nothing

mkDCertPoolTx ::
  [ ( [StakeIndex]
    , PoolIndex
    , [Credential Core.Staking] -> KeyHash StakePool -> ShelleyTxCert BabbageEra
    )
  ] ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkDCertPoolTx consDert st = do
  dcerts <- forM consDert $ \(stakeIxs, poolIx, mkDCert) -> do
    stakeCreds <- forM stakeIxs $ \stix -> resolveStakeCreds stix st
    let poolId = resolvePool poolIx st
    pure $ mkDCert stakeCreds poolId
  mkDCertTx dcerts (Withdrawals mempty) Nothing

mkScriptDCertTx ::
  [(StakeIndex, Bool, Credential Core.Staking -> ShelleyTxCert BabbageEra)] ->
  Bool ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkScriptDCertTx consDert valid st = do
  dcerts <- forM consDert $ \(stakeIndex, _, mkDCert) -> do
    cred <- resolveStakeCreds stakeIndex st
    pure $ mkDCert cred
  Right $
    MkBabbageTx $
      mkScriptTx valid (mapMaybe prepareRedeemer $ zip [0 ..] consDert) $
        consCertTxBody Nothing dcerts (Withdrawals mempty)
  where
    prepareRedeemer (n, (StakeIndexScript bl, addRedeemer, _)) =
      if not addRedeemer
        then Nothing
        else
          Just $
            if bl
              then (AlonzoCertifying (AsIx n), Just (alwaysFailsScriptHash, alwaysFailsScript))
              else (AlonzoCertifying (AsIx n), Just (alwaysSucceedsScriptHash, alwaysSucceedsScript))
    prepareRedeemer _ = Nothing

mkDepositTxPools ::
  BabbageUTxOIndex ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkDepositTxPools inputIndex deposit sta = do
  (inputPair, _) <- resolveUTxOIndex inputIndex sta

  let input = Set.singleton $ fst inputPair
      BabbageTxOut addr' (MaryValue inputValue _) _ _ = snd inputPair
      change = BabbageTxOut addr' (valueFromList (Coin $ unCoin inputValue - deposit) []) Alonzo.NoDatum SNothing
  Right $ mkSimpleTx True $ consTxBody input mempty mempty (StrictSeq.fromList [change]) SNothing (Coin 0) mempty (allPoolStakeCert sta) (Withdrawals mempty)

mkDCertTxPools ::
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkDCertTxPools sta = Right $ mkSimpleTx True $ consCertTxBody Nothing (allPoolStakeCert sta) (Withdrawals mempty)

mkSimpleTx :: Bool -> TxBody Core.TopTx BabbageEra -> Core.Tx Core.TopTx BabbageEra
mkSimpleTx valid txBody =
  MkBabbageTx $
    AlonzoTx
      { atBody = txBody
      , atWits = mempty
      , atIsPhase2Valid = if valid then Phase2Valid else Phase2Invalid
      , atAuxData = maybeToStrictMaybe Nothing
      }

consPoolParamsTwoOwners ::
  [Credential Core.Staking] ->
  KeyHash StakePool ->
  ShelleyTxCert BabbageEra
consPoolParamsTwoOwners [rwCred, KeyHashObj owner0, KeyHashObj owner1] poolId =
  ShelleyTxCertPool $ RegPool $ consPoolParams poolId rwCred [owner0, owner1]
consPoolParamsTwoOwners _ _ = panic "expected 2 pool owners"

mkUTxOBabbage :: Core.Tx Core.TopTx BabbageEra -> [(TxIn, BabbageTxOut BabbageEra)]
mkUTxOBabbage = mkUTxOAlonzo

mkUTxOCollBabbage ::
  (BabbageEraTxBody era, EraTx era) =>
  Core.Tx Core.TopTx era ->
  [(TxIn, TxOut era)]
mkUTxOCollBabbage tx = Map.toList $ unUTxO $ collOuts (tx ^. bodyTxL)

emptyTxBody :: TxBody Core.TopTx BabbageEra
emptyTxBody =
  BabbageTxBody
    mempty
    mempty
    mempty
    mempty
    Strict.SNothing
    Strict.SNothing
    mempty
    (Withdrawals mempty)
    (Coin 0)
    (ValidityInterval Strict.SNothing Strict.SNothing)
    Strict.SNothing
    mempty
    mempty
    Strict.SNothing
    Strict.SNothing
    (Strict.SJust Testnet)

emptyTx :: Core.Tx Core.TopTx BabbageEra
emptyTx =
  MkBabbageTx $
    AlonzoTx
      { atBody = emptyTxBody
      , atWits = mempty
      , atIsPhase2Valid = Phase2Valid
      , atAuxData = maybeToStrictMaybe Nothing
      }

mkDummyTxWithSlot :: SlotNo -> Core.Tx Core.TopTx BabbageEra
mkDummyTxWithSlot slot =
  MkBabbageTx $
    AlonzoTx
      { atBody =
          BabbageTxBody
            mempty
            mempty
            mempty
            mempty
            Strict.SNothing
            Strict.SNothing
            mempty
            (Withdrawals mempty)
            (Coin 0)
            (ValidityInterval Strict.SNothing (Strict.SJust slot))
            Strict.SNothing
            mempty
            mempty
            Strict.SNothing
            Strict.SNothing
            (Strict.SJust Testnet)
      , atWits = mempty
      , atIsPhase2Valid = Phase2Valid
      , atAuxData = Strict.SNothing
      }

mkAuxDataTx ::
  Bool ->
  TxBody Core.TopTx BabbageEra ->
  Map Word64 Metadatum ->
  Core.Tx Core.TopTx BabbageEra
mkAuxDataTx isValid' txBody auxData =
  MkBabbageTx $
    AlonzoTx
      { atBody = txBody
      , atWits = mempty
      , atIsPhase2Valid = if isValid' then Phase2Valid else Phase2Invalid
      , atAuxData = Strict.SJust (Alonzo.mkAlonzoTxAuxData auxData [])
      }

mkParamUpdateTx :: Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkParamUpdateTx = Right (mkSimpleTx True txBody)
  where
    txBody =
      BabbageTxBody
        { btbInputs = mempty
        , btbCollateral = mempty
        , btbReferenceInputs = mempty
        , btbOutputs = mempty
        , btbCollateralReturn = SNothing
        , btbTotalCollateral = SNothing
        , btbCerts = mempty
        , btbWithdrawals = Withdrawals mempty
        , btbTxFee = Coin 0
        , btbValidityInterval = ValidityInterval SNothing SNothing
        , btbUpdate = SJust $ Update update (EpochNo 1)
        , btbReqSignerHashes = mempty
        , btbMint = mempty
        , btbScriptIntegrityHash = SNothing
        , btbAuxDataHash = SNothing
        , btbTxNetworkId = SJust Testnet
        }
    update =
      ProposedPPUpdates $
        Map.fromList $
          map (,paramsUpdate) registeredShelleyGenesisKeys
    paramsUpdate =
      Core.emptyPParamsUpdate
        & ppuProtocolVersionL
          .~ SJust (ProtVer (natVersion @9) 0)

mkFullTx ::
  Int ->
  Integer ->
  BabbageLedgerState mk ->
  Either ForgingError (Core.Tx Core.TopTx BabbageEra)
mkFullTx n m sta = do
  inputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) inps
  let rdmrs = mapMaybe mkScriptInp' $ zip [0 ..] inputPairs
  let witnesses = mkWitnesses rdmrs [(hashData @BabbageEra plutusDataList, plutusDataList)]
  refInputPairs <- fmap fst <$> mapM (`resolveUTxOIndex` sta) refInps
  colInput <- Set.singleton . fst . fst <$> resolveUTxOIndex colInps sta
  Right $
    MkBabbageTx $
      AlonzoTx
        { atBody = txBody (mkInps inputPairs) (mkInps refInputPairs) colInput
        , atWits = witnesses
        , atIsPhase2Valid = Phase2Valid
        , atAuxData = Strict.SJust auxiliaryData'
        }
  where
    mkInps ins = Set.fromList $ fst <$> ins
    txBody ins cols ref =
      BabbageTxBody
        ins
        cols
        ref
        (fmap (`Sized` 0) outs)
        (fmap (`Sized` 0) collOut)
        Strict.SNothing
        (StrictSeq.fromList certs)
        wthdr
        (Coin m)
        (ValidityInterval Strict.SNothing Strict.SNothing)
        (Strict.SJust updates)
        witKeys
        minted
        Strict.SNothing
        Strict.SNothing
        (Strict.SJust Testnet)
    inps = [UTxOIndex $ n * 3 + 0]
    refInps = [UTxOIndex $ n * 3 + 1]
    colInps = UTxOIndex $ n * 3 + 2
    policy0 = PolicyID alwaysMintScriptHash
    policy1 = PolicyID alwaysSucceedsScriptHash
    assets0 = Map.fromList [(Prelude.head assetNames, 5), (assetNames !! 1, 2)]
    outValue0 = MaryValue (Coin 20) $ MultiAsset $ Map.fromList [(policy0, assets0), (policy1, assets0)]
    addr0 = Addr Testnet (Prelude.head unregisteredAddresses) (StakeRefBase $ Prelude.head unregisteredStakeCredentials)
    addr2 = Addr Testnet (ScriptHashObj alwaysFailsScriptHash) (StakeRefBase $ unregisteredStakeCredentials !! 2)
    out0, out1, out2 :: BabbageTxOut BabbageEra
    out0 = BabbageTxOut addr0 outValue0 (Alonzo.DatumHash (hashData @BabbageEra plutusDataList)) (Strict.SJust alwaysFailsScript)
    out1 = BabbageTxOut alwaysSucceedsScriptAddr outValue0 (Alonzo.DatumHash (hashData @BabbageEra plutusDataList)) Strict.SNothing
    out2 = BabbageTxOut addr2 outValue0 (Alonzo.DatumHash (hashData @BabbageEra plutusDataList)) (Strict.SJust alwaysFailsScript)
    outs = StrictSeq.fromList [out0, out1]
    collOut = Strict.SJust out2
    assetsMinted0 = Map.fromList [(Prelude.head assetNames, 10), (assetNames !! 1, 4)]
    minted = MultiAsset $ Map.fromList [(policy0, assetsMinted0), (policy1, assetsMinted0)]
    poolParams0 =
      consPoolParams
        (Prelude.head unregisteredPools)
        (unregisteredStakeCredentials !! 2)
        [unregisteredKeyHash !! 1, unregisteredKeyHash !! 2]
    poolParams1 =
      consPoolParams
        (unregisteredPools !! 2)
        (unregisteredStakeCredentials !! 2)
        [unregisteredKeyHash !! 1, unregisteredKeyHash !! 2]

    certs =
      [ ShelleyTxCertDelegCert $ ShelleyRegCert $ Prelude.head unregisteredStakeCredentials
      , ShelleyTxCertPool $ RegPool poolParams0
      , ShelleyTxCertPool $ RegPool poolParams1
      , ShelleyTxCertPool $ RetirePool (Prelude.head unregisteredPools) (EpochNo 0)
      , ShelleyTxCertDelegCert $ ShelleyUnRegCert $ unregisteredStakeCredentials !! 2
      , ShelleyTxCertDelegCert $ ShelleyDelegCert (unregisteredStakeCredentials !! 1) (unregisteredPools !! 2)
      , ShelleyTxCertMir $
          MIRCert
            ReservesMIR
            ( StakeAddressesMIR $
                Map.fromList
                  [ (Prelude.head unregisteredStakeCredentials, DeltaCoin 100)
                  , (unregisteredStakeCredentials !! 2, DeltaCoin 200)
                  ]
            )
      , ShelleyTxCertMir $
          MIRCert
            TreasuryMIR
            ( StakeAddressesMIR $
                Map.fromList
                  [ (Prelude.head unregisteredStakeCredentials, DeltaCoin 100)
                  , (unregisteredStakeCredentials !! 2, DeltaCoin 200)
                  ]
            )
      , ShelleyTxCertMir $ MIRCert ReservesMIR (SendToOppositePotMIR $ Coin 300)
      ]

    wthdr =
      Withdrawals $
        Map.fromList
          [ (AccountAddress Testnet (AccountId (unregisteredStakeCredentials !! 1)), Coin 100)
          , (AccountAddress Testnet (AccountId (unregisteredStakeCredentials !! 1)), Coin 100)
          ]

    witKeys =
      Set.map coerceKeyRole $
        Set.fromList
          [ unregisteredWitnessKey !! 1
          , unregisteredWitnessKey !! 2
          ]

    auxiliaryDataMap = Map.fromList [(1, List []), (2, List [])]
    auxiliaryDataScripts = NonEmpty.fromList [alwaysFailsPlutusBinary]
    auxiliaryData' = Alonzo.AlonzoTxAuxData auxiliaryDataMap mempty (Map.singleton PlutusV2 auxiliaryDataScripts)

    costModels = mkCostModels (Map.fromList [(PlutusV2, testingCostModelV2)])
    paramsUpdate = Core.emptyPParamsUpdate & ppuCostModelsL .~ Strict.SJust costModels -- {_costmdls = Strict.SJust costModels}
    proposed :: ProposedPPUpdates BabbageEra
    proposed =
      ProposedPPUpdates $
        Map.fromList
          [ (unregisteredGenesisKeys !! 1, paramsUpdate)
          , (unregisteredGenesisKeys !! 2, paramsUpdate)
          ]
    updates :: Update BabbageEra
    updates = Update proposed (EpochNo 0)

testingCostModelV2 :: CostModel
testingCostModelV2 =
  fromRight (error "testingCostModelV2 is not well-formed") $
    mkCostModel PlutusV2 (replicate 175 0)
