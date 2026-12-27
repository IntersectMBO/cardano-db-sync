{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Mock.Forging.Interpreter (
  InterpreterState (..),
  Interpreter,
  initInterpreter,
  withInterpreter,
  forgeNextFindLeader,
  forgeNextFindLeaderWithEb,
  forgeNextFindLeaderWithCert,
  forgeNext,
  forgeNextAfter,
  rollbackInterpreter,
  getCurrentInterpreterState,
  getCurrentLedgerState,
  getCurrentEpoch,
  getNextBlockNo,
  getCurrentSlot,
  forgeWithStakeCreds,
  forgeWithMetadata,
  withBabbageLedgerState,
  withConwayLedgerState,
  withDijkstraLedgerState,
  withAlonzoLedgerState,
  withShelleyLedgerState,
  mkTxId,
) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.Core (txIdTx)
import qualified Cardano.Ledger.Core as Core
import qualified Cardano.Ledger.Shelley.API.Mempool as Ledger
import Cardano.Ledger.Shelley.LedgerState (NewEpochState (..))
import qualified Cardano.Ledger.TxIn as Ledger
import Cardano.Mock.ChainDB
import qualified Cardano.Mock.Forging.Tx.Alonzo as Alonzo
import qualified Cardano.Mock.Forging.Tx.Babbage as Babbage
import qualified Cardano.Mock.Forging.Tx.Conway as Conway
import qualified Cardano.Mock.Forging.Tx.Dijkstra as Dijkstra
import qualified Cardano.Mock.Forging.Tx.Shelley as Shelley
import Cardano.Mock.Forging.Types
import Cardano.Prelude (bimap, panic, textShow, throwIO)
import Control.Concurrent.Class.MonadSTM.Strict (
  StrictTVar,
  atomically,
  modifyTVar,
  newTVarIO,
  readTVarIO,
  swapTVar,
 )
import Control.Monad (forM, void, when)
import Control.Monad.Except (runExcept)
import Control.Tracer (Tracer)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict, encodeFile)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.SOP.Strict (NS (S, Z), hd, tl)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Word (Word64)
import GHC.Generics (Generic)
import NoThunks.Class (OnlyCheckWhnfNamed (..))
import Ouroboros.Consensus.Block (
  BlockForging,
  BlockProtocol,
  EpochNo,
  ForgeStateInfo,
  ShouldForge (..),
  checkShouldForge,
 )
import qualified Ouroboros.Consensus.Block as Block
import Ouroboros.Consensus.Cardano.Block (
  AlonzoEra,
  BabbageEra,
  ConwayEra,
  DijkstraEra,
  LedgerState (..),
  ShelleyEra,
 )
import Ouroboros.Consensus.Cardano.CanHardFork ()
import Ouroboros.Consensus.Cardano.Ledger ()
import Ouroboros.Consensus.Config (
  TopLevelConfig,
  configConsensus,
  configLedger,
  topLevelConfigLedger,
 )
import Ouroboros.Consensus.Shelley.Ledger.Ledger

import Ouroboros.Consensus.Forecast (Forecast (..))
import qualified Ouroboros.Consensus.HardFork.Combinator.AcrossEras as Consensus
import Ouroboros.Consensus.HardFork.Combinator.Basics (
  distribTopLevelConfig,
  hardForkLedgerStatePerEra,
 )
import Ouroboros.Consensus.HardFork.Combinator.Ledger ()
import qualified Ouroboros.Consensus.HardFork.Combinator.Mempool as Consensus
import qualified Ouroboros.Consensus.HardFork.Combinator.State as State
import Ouroboros.Consensus.HeaderValidation (headerStateChainDep)
import Ouroboros.Consensus.Ledger.Abstract (TickedLedgerState, applyChainTick, projectLedgerTables, stowLedgerTables, withLedgerTables)
import Ouroboros.Consensus.Ledger.Basics (ComputeLedgerEvents (..))
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState, headerState, ledgerState)
import Ouroboros.Consensus.Ledger.SupportsMempool (
  ApplyTxErr,
  GenTx,
  Validated,
  WhetherToIntervene (..),
  applyTx,
 )
import Ouroboros.Consensus.Ledger.SupportsProtocol (ledgerViewForecastAt)
import Ouroboros.Consensus.Ledger.Tables (EmptyMK, ValuesMK)
import Ouroboros.Consensus.Ledger.Tables.Utils (forgetLedgerTables)
import Ouroboros.Consensus.Node.ProtocolInfo (
  ProtocolInfo,
  pInfoConfig,
  pInfoInitLedger,
 )
import Ouroboros.Consensus.Protocol.Abstract (
  ChainDepState,
  IsLeader,
  LedgerView,
  tickChainDepState,
 )
import Ouroboros.Consensus.Protocol.Praos ()
import Ouroboros.Consensus.Protocol.TPraos ()
import Ouroboros.Consensus.Shelley.HFEras ()
import Ouroboros.Consensus.Shelley.Ledger (ShelleyBlock)
import qualified Ouroboros.Consensus.Shelley.Ledger.Mempool as Consensus
import Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()
import qualified Ouroboros.Consensus.TypeFamilyWrappers as Consensus
import Ouroboros.Consensus.Util.IOLike (
  Exception,
  NoThunks,
 )
import Ouroboros.Consensus.Util.Orphans ()
import Ouroboros.Network.Block
import System.Directory (doesPathExist)

data Interpreter = Interpreter
  { interpForging :: !(Map Int (BlockForging IO CardanoBlock))
  , interpState :: !(StrictTVar IO InterpreterState)
  , interpTracerForge :: !(Tracer IO (ForgeStateInfo CardanoBlock))
  , interpTopLeverConfig :: !(TopLevelConfig CardanoBlock)
  , interpFingerMode :: !FingerprintMode
  , interpFingerFile :: !(Maybe FilePath)
  }

data InterpreterState = InterpreterState
  { istChain :: !(ChainDB CardanoBlock)
  , istForecast :: !(Forecast (LedgerView (BlockProtocol CardanoBlock)))
  , istSlot :: !SlotNo
  -- ^ The first slot to try the next block
  , istNextBlockNo :: !BlockNo
  -- ^ the block number of the block to be forged
  , istFingerprint :: Maybe Fingerprint
  -- ^ newest first list of slots where blocks were succesfully produced.
  }
  deriving (Generic)
  deriving (NoThunks) via OnlyCheckWhnfNamed "InterpreterState" InterpreterState

-- | Vrf and leader election is pseudo-random.
-- Running a simulation multiple times, will always give the same result.
-- So after the first simulation, we can reuse the slots, stored in some file
-- to avoid costly executions.
-- 'SearchSlots' mode starts from an empty list of slots and progressively
-- fills the list. Eventually the list is dumbed to the 'FilePath'.
-- 'ValidateSlots' mode starts from the list of slots and validates that the given
-- leader can indeed forge the next slot every time.
data FingerprintMode
  = SearchSlots !FilePath
  | ValidateSlots
  | NoFingerprintMode

newtype Fingerprint
  = Fingerprint [Word64]
  deriving (Generic, FromJSON, ToJSON)

deriving instance Generic (ChainDB CardanoBlock)

deriving instance NoThunks (Forecast a)

deriving instance Generic (Forecast a)

mkFingerprint :: Maybe FilePath -> IO (FingerprintMode, Maybe Fingerprint)
mkFingerprint Nothing = pure (NoFingerprintMode, Nothing)
mkFingerprint (Just path) = do
  fileExists <- doesPathExist path
  if fileExists
    then do
      mfingerPrint <- eitherDecodeFileStrict path
      (ValidateSlots,) <$> either (throwIO . FingerprintDecodeError) (pure . Just) mfingerPrint
    else pure (SearchSlots path, Just emptyFingerprint)

isNotValidatingMode :: FingerprintMode -> Bool
isNotValidatingMode fm =
  case fm of
    ValidateSlots -> False
    _ -> True

-- | Given the current slot, return the slot to test and the next 'Fingerprint'
getFingerTipSlot :: Interpreter -> Maybe Fingerprint -> SlotNo -> Either ForgingError SlotNo
getFingerTipSlot interpreter mFingerprint currentSlotNo =
  case interpFingerMode interpreter of
    ValidateSlots | Just fingerprint <- mFingerprint ->
      case fst <$> unconsFingerprint fingerprint of
        Nothing -> Left $ EmptyFingerprint currentSlotNo (interpFingerFile interpreter)
        Just slotNo -> Right slotNo
    _ -> Right currentSlotNo

addSlot :: Fingerprint -> SlotNo -> Fingerprint
addSlot (Fingerprint slots) slot = Fingerprint (unSlotNo slot : slots)

unconsFingerprint :: Fingerprint -> Maybe (SlotNo, Fingerprint)
unconsFingerprint (Fingerprint slots) = bimap SlotNo Fingerprint <$> List.uncons slots

lengthSlots :: Fingerprint -> Int
lengthSlots (Fingerprint slots) = length slots

emptyFingerprint :: Fingerprint
emptyFingerprint = Fingerprint []

reverseFingerprint :: Fingerprint -> Fingerprint
reverseFingerprint (Fingerprint slots) = Fingerprint $ reverse slots

finalizeFingerprint :: Interpreter -> IO ()
finalizeFingerprint inter = do
  interState <- getCurrentInterpreterState inter
  case interpFingerMode inter of
    SearchSlots fp | Just fingerprint <- istFingerprint interState -> encodeFile fp $ reverseFingerprint fingerprint
    _ -> pure ()

initInterpreter ::
  ProtocolInfo CardanoBlock ->
  [BlockForging IO CardanoBlock] ->
  Tracer IO (ForgeStateInfo CardanoBlock) ->
  Maybe FilePath ->
  IO Interpreter
initInterpreter pinfo forging traceForge mFingerprintFile = do
  let topLeverCfg = pInfoConfig pinfo
  let initSt = pInfoInitLedger pinfo
  let st = forgetLedgerTables initSt
  let tables = projectLedgerTables initSt
  let ledgerView' = mkForecast topLeverCfg st
  (mode, fingerprint) <- mkFingerprint mFingerprintFile
  stvar <-
    newTVarIO $
      InterpreterState
        { istChain = initChainDB topLeverCfg (st, tables)
        , istForecast = ledgerView'
        , istSlot = SlotNo 0
        , -- The first real Byron block (ie block that can contain txs) is number 1.
          istNextBlockNo = BlockNo 1
        , istFingerprint = fingerprint
        }
  pure $
    Interpreter
      { interpForging = Map.fromList $ zip [0 ..] forging
      , interpState = stvar
      , interpTracerForge = traceForge
      , interpTopLeverConfig = topLeverCfg
      , interpFingerMode = mode
      , interpFingerFile = mFingerprintFile
      }

withInterpreter ::
  ProtocolInfo CardanoBlock ->
  [BlockForging IO CardanoBlock] ->
  Tracer IO (ForgeStateInfo CardanoBlock) ->
  Maybe FilePath ->
  (Interpreter -> IO a) ->
  IO a
withInterpreter p f t mf action = do
  interp <- initInterpreter p f t mf
  a <- action interp
  finalizeFingerprint interp
  pure a

addOrValidateSlot ::
  Interpreter ->
  Maybe Fingerprint ->
  CardanoBlock ->
  Either ForgingError (Maybe Fingerprint)
addOrValidateSlot interp mFingerprint blk =
  case interpFingerMode interp of
    SearchSlots _
      | Just fingerprint <- mFingerprint ->
          Right $ Just $ addSlot fingerprint (blockSlot blk)
    ValidateSlots | Just fingerprint <- mFingerprint ->
      case unconsFingerprint fingerprint of
        Nothing -> Left $ EmptyFingerprint (blockSlot blk) (interpFingerFile interp)
        Just (slotNo, fingerPrint') ->
          if slotNo == blockSlot blk
            then Right (Just fingerPrint')
            else -- The validation here is unecessary, since we have used the slot to
            -- forge the block. But we do it nontheless as a sanity check.
              Left $ NotExpectedSlotNo (blockSlot blk) slotNo (lengthSlots fingerPrint')
    _ -> Right Nothing

forgeWithStakeCreds :: Interpreter -> IO CardanoBlock
forgeWithStakeCreds inter = do
  st <- getCurrentLedgerState inter
  tx <- case ledgerState st of
    LedgerStateShelley sts -> either throwIO (pure . TxShelley) $ Shelley.mkDCertTxPools sts
    LedgerStateAlonzo sta -> either throwIO (pure . TxAlonzo) $ Alonzo.mkDCertTxPools sta
    LedgerStateBabbage stb -> either throwIO (pure . TxBabbage) $ Babbage.mkDCertTxPools stb
    LedgerStateConway stc -> either throwIO (pure . TxConway) $ Conway.mkDCertTxPools stc
    LedgerStateDijkstra std -> either throwIO (pure . TxDijkstra) $ Dijkstra.mkDCertTxPools std
    _ -> throwIO UnexpectedEra
  forgeNextFindLeader inter [tx]

-- | Forge a block with a dummy metadata-only tx for the current era.
-- The metadata makes the block hash differ from any empty block at the same slot.
forgeWithMetadata :: Interpreter -> IO CardanoBlock
forgeWithMetadata inter = do
  st <- getCurrentLedgerState inter
  SlotNo slot <- getCurrentSlot inter
  -- Use the slot in the validity interval to ensure each tx body has a unique hash.
  -- Metadata alone doesn't change the tx hash (it's not in the body).
  let slotNo = SlotNo slot
      tx = case ledgerState st of
        LedgerStateShelley _ ->
          TxShelley $
            Shelley.mkDummyTxWithSlot slotNo
        LedgerStateAlonzo _ ->
          TxAlonzo $
            Alonzo.mkDummyTxWithSlot slotNo
        LedgerStateBabbage _ ->
          TxBabbage $
            Babbage.mkDummyTxWithSlot slotNo
        LedgerStateConway _ ->
          TxConway $
            Conway.mkDummyTxWithSlot slotNo
        LedgerStateDijkstra _ ->
          TxDijkstra $
            Dijkstra.mkDummyTxWithSlot slotNo
        _ -> panic "forgeWithMetadata: unexpected era"
  forgeNextFindLeader inter [tx]

forgeNextAfter :: Interpreter -> Word64 -> [TxEra] -> IO CardanoBlock
forgeNextAfter interpreter skipSlots txes = do
  atomically $ modifyTVar (interpState interpreter) $ \st ->
    (st {istSlot = istSlot st + SlotNo skipSlots})
  forgeNextFindLeader interpreter txes

forgeNextFindLeader :: Interpreter -> [TxEra] -> IO CardanoBlock
forgeNextFindLeader interpreter txes =
  forgeNextLeaders interpreter txes $ Map.elems (interpForging interpreter)

-- | Forge a block that announces an endorser block built from the given transactions.
forgeNextFindLeaderWithEb :: Interpreter -> [TxEra] -> [TxEra] -> IO CardanoBlock
forgeNextFindLeaderWithEb interpreter txes ebTxes =
  forgeNextLeadersWith interpreter (LeiosExtras ebTxes Nothing) txes $
    Map.elems (interpForging interpreter)

-- | Forge a block that certifies the endorser block its predecessor announced. Such a
-- block carries no transactions of its own.
forgeNextFindLeaderWithCert :: Interpreter -> LeiosCert -> IO CardanoBlock
forgeNextFindLeaderWithCert interpreter cert =
  forgeNextLeadersWith interpreter (LeiosExtras [] (Just cert)) [] $
    Map.elems (interpForging interpreter)

-- | What a forged block carries beyond its own transactions.
data LeiosExtras = LeiosExtras
  { leEbTxs :: ![TxEra]
  , leCert :: !(Maybe LeiosCert)
  }

noLeiosExtras :: LeiosExtras
noLeiosExtras = LeiosExtras [] Nothing

forgeNext :: Interpreter -> MockBlock -> IO CardanoBlock
forgeNext interpreter testBlock =
  case Map.lookup (unNodeId $ node testBlock) (interpForging interpreter) of
    Nothing -> throwIO $ NonExistantNode (node testBlock)
    Just forging -> forgeNextLeaders interpreter (txs testBlock) [forging]

forgeNextLeaders :: Interpreter -> [TxEra] -> [BlockForging IO CardanoBlock] -> IO CardanoBlock
forgeNextLeaders interpreter = forgeNextLeadersWith interpreter noLeiosExtras

forgeNextLeadersWith ::
  Interpreter -> LeiosExtras -> [TxEra] -> [BlockForging IO CardanoBlock] -> IO CardanoBlock
forgeNextLeadersWith interpreter extras txes possibleLeaders = do
  interState <- getCurrentInterpreterState interpreter
  (blk, fingerprint) <- tryOrValidateSlot interState possibleLeaders
  let !chain' = extendChainDB (istChain interState) blk
  let (newSt, _) = currentState chain'
  let newInterState =
        InterpreterState
          { istChain = chain'
          , istForecast = mkForecast cfg newSt
          , istSlot = blockSlot blk + 1
          , istNextBlockNo = blockNo blk + 1
          , istFingerprint = fingerprint
          }
  void $ atomically $ swapTVar (interpState interpreter) newInterState
  pure blk
  where
    cfg :: TopLevelConfig CardanoBlock
    cfg = interpTopLeverConfig interpreter

    tryOrValidateSlot ::
      InterpreterState -> [BlockForging IO CardanoBlock] -> IO (CardanoBlock, Maybe Fingerprint)
    tryOrValidateSlot interState blockForgings = do
      currentSlot <-
        throwLeftIO $
          getFingerTipSlot interpreter (istFingerprint interState) (istSlot interState)
      trySlots interState blockForgings 0 currentSlot (isNotValidatingMode $ interpFingerMode interpreter)

    trySlots ::
      InterpreterState ->
      [BlockForging IO CardanoBlock] ->
      Int ->
      SlotNo ->
      Bool ->
      IO (CardanoBlock, Maybe Fingerprint)
    trySlots interState blockForgings numberOfTries currentSlot searching = do
      when (numberOfTries > 140) (throwIO $ WentTooFar currentSlot)
      mproof <- tryAllForging interpreter interState currentSlot blockForgings
      case mproof of
        Nothing ->
          if searching
            then trySlots interState blockForgings (numberOfTries + 1) (currentSlot + 1) searching
            else throwIO $ FailedToValidateSlot currentSlot (lengthSlots <$> istFingerprint interState) (interpFingerFile interpreter)
        Just (proof, blockForging) -> do
          -- Tick the ledger state for the 'SlotNo' we're producing a block for
          let (extLedgerSt, tables) = currentState (istChain interState)
              ledgerState' = ledgerState extLedgerSt

              -- 'mkValidated' annotates against the UTxO, so it needs the tables.
              stowedSt = stowLedgerTables $ extLedgerSt `withLedgerTables` tables

              tickedLedgerSt =
                applyChainTick
                  ComputeLedgerEvents
                  (configLedger cfg)
                  currentSlot
                  (forgetLedgerTables ledgerState')

          validatedTxs <- throwLeftIO $ traverse (mkValidated cfg stowedSt currentSlot) txes
          validatedEbTxs <-
            throwLeftIO $ traverse (mkValidated cfg stowedSt currentSlot) (leEbTxs extras)

          !blk <-
            Block.rankingBlock
              <$> Block.forgeBlock
                blockForging
                Block.ForgeBlockArgs
                  { Block.fbConfig = cfg
                  , Block.fbCurrentBlockNo = istNextBlockNo interState
                  , Block.fbCurrentSlotNo = currentSlot
                  , -- db-sync's mock chain never produces Peras certificates.
                    Block.fbPerasCert = Nothing
                  , Block.fbCurrentTickedLedgerState = forgetLedgerTables tickedLedgerSt
                  , Block.fbTxs = validatedTxs
                  , Block.fbEbTxs = validatedEbTxs
                  , Block.fbIsLeader = proof
                  , Block.fbLeiosCert = leCert extras
                  }

          (blk,) <$> throwLeftIO (addOrValidateSlot interpreter (istFingerprint interState) blk)

    -- We will probably not use it and wait for ledger to provide a way to construct
    -- Validated Tx in an unsafe way.
    _applyTxs ::
      [Consensus.GenTx CardanoBlock] ->
      SlotNo ->
      TickedLedgerState CardanoBlock ValuesMK ->
      Either (ApplyTxErr CardanoBlock) [Validated (GenTx CardanoBlock)]
    _applyTxs genTxs slotNo st =
      runExcept
        . forM genTxs
        $ \tx ->
          snd <$> applyTx (topLevelConfigLedger cfg) Intervene slotNo tx st

tryAllForging ::
  Interpreter ->
  InterpreterState ->
  SlotNo ->
  [BlockForging IO CardanoBlock] ->
  IO (Maybe (IsLeader (BlockProtocol CardanoBlock), BlockForging IO CardanoBlock))
tryAllForging interpreter interState currentSlot xs = do
  case xs of
    [] -> throwIO $ userError "tryAllForging: found empty forgers"
    (forging : rest) -> do
      let cfg = interpTopLeverConfig interpreter

      -- We require the ticked ledger view in order to construct the ticked 'ChainDepState'.
      ledgerView' <- case runExcept (forecastFor (istForecast interState) currentSlot) of
        Right lv -> pure (lv :: (LedgerView (BlockProtocol CardanoBlock)))
        -- Left can only happen if we cross an epoch boundary
        Left err -> throwIO $ ForecastError currentSlot err

      -- Tick the 'ChainDepState' for the 'SlotNo' we're producing a block for. We only need the
      -- ticked 'ChainDepState' to check the whether we're a leader. This is much cheaper than
      -- ticking the entire 'ExtLedgerState'.
      let tickedChainDepState :: Ticked (ChainDepState (BlockProtocol CardanoBlock))
          !tickedChainDepState =
            tickChainDepState
              (configConsensus cfg)
              ledgerView'
              currentSlot
              (headerStateChainDep (headerState $ fst $ currentState $ istChain interState))

      !shouldForge <-
        checkShouldForge
          forging
          (interpTracerForge interpreter)
          cfg
          currentSlot
          tickedChainDepState
      case shouldForge of
        ShouldForge proof -> pure $ Just (proof, forging)
        _ | not (null rest) -> tryAllForging interpreter interState currentSlot rest
        ForgeStateUpdateError err -> do
          Text.putStrLn $
            Text.unwords
              ["TraceForgeStateUpdateError", textShow currentSlot, textShow err]
          pure Nothing
        CannotForge cannotForge -> do
          Text.putStrLn $
            Text.unwords
              ["TraceNodeCannotForge", textShow currentSlot, textShow cannotForge]
          pure Nothing
        NotLeader -> do
          pure Nothing

rollbackInterpreter :: Interpreter -> CardanoPoint -> IO ()
rollbackInterpreter interpreter pnt = do
  interState <- getCurrentInterpreterState interpreter
  !chain' <- case rollbackChainDB (istChain interState) pnt of
    Just c -> pure c
    Nothing -> throwIO RollbackFailed
  let (newSt, _) = currentState chain'
  let tip = headTip chain'
  let (nextSlot, nextBlock) = case tip of
        TipGenesis -> (SlotNo 0, BlockNo 1)
        Tip slt _ blkNo -> (slt + 1, blkNo + 1)
  let !newInterState =
        InterpreterState
          { istChain = chain'
          , istForecast = mkForecast cfg $ forgetLedgerTables newSt
          , istSlot = nextSlot
          , istNextBlockNo = nextBlock
          , istFingerprint = istFingerprint interState
          }
  void $ atomically $ swapTVar (interpState interpreter) newInterState
  where
    cfg :: TopLevelConfig CardanoBlock
    cfg = interpTopLeverConfig interpreter

getCurrentInterpreterState :: Interpreter -> IO InterpreterState
getCurrentInterpreterState = readTVarIO . interpState

getCurrentLedgerState :: Interpreter -> IO (ExtLedgerState CardanoBlock EmptyMK)
getCurrentLedgerState = fmap (stow . currentState . istChain) . getCurrentInterpreterState
  where
    stow (st, tables) = stowLedgerTables $ st `withLedgerTables` tables

getNextBlockNo :: Interpreter -> IO BlockNo
getNextBlockNo inter =
  istNextBlockNo <$> getCurrentInterpreterState inter

getCurrentEpoch :: Interpreter -> IO EpochNo
getCurrentEpoch inter = do
  est <- getCurrentLedgerState inter
  case ledgerState est of
    LedgerStateShelley st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateAllegra st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateMary st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateAlonzo st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateBabbage st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateConway st -> pure $ nesEL $ shelleyLedgerState st
    LedgerStateDijkstra st -> pure $ nesEL $ shelleyLedgerState st
    _ -> throwIO UnexpectedEra

getCurrentSlot :: Interpreter -> IO SlotNo
getCurrentSlot interp = istSlot <$> readTVarIO (interpState interp)

withBabbageLedgerState ::
  Interpreter ->
  (LedgerState (ShelleyBlock PraosStandard BabbageEra) EmptyMK -> Either ForgingError a) ->
  IO a
withBabbageLedgerState inter mk = do
  st <- getCurrentLedgerState inter
  case ledgerState st of
    LedgerStateBabbage sta -> case mk sta of
      Right a -> pure a
      Left err -> throwIO err
    _ -> throwIO ExpectedBabbageState

withConwayLedgerState ::
  Interpreter ->
  (LedgerState (ShelleyBlock PraosStandard ConwayEra) EmptyMK -> Either ForgingError a) ->
  IO a
withConwayLedgerState inter mk = do
  st <- getCurrentLedgerState inter
  case ledgerState st of
    LedgerStateConway sta -> case mk sta of
      Right a -> pure a
      Left err -> throwIO err
    _ -> throwIO ExpectedConwayState

withDijkstraLedgerState ::
  Interpreter ->
  (LedgerState (ShelleyBlock Praos2Standard DijkstraEra) EmptyMK -> Either ForgingError a) ->
  IO a
withDijkstraLedgerState inter mk = do
  st <- getCurrentLedgerState inter
  case ledgerState st of
    LedgerStateDijkstra sta -> case mk sta of
      Right a -> pure a
      Left err -> throwIO err
    _ -> throwIO ExpectedDijkstraState

withAlonzoLedgerState ::
  Interpreter ->
  (LedgerState (ShelleyBlock TPraosStandard AlonzoEra) EmptyMK -> Either ForgingError a) ->
  IO a
withAlonzoLedgerState inter mk = do
  st <- getCurrentLedgerState inter
  case ledgerState st of
    LedgerStateAlonzo sta -> case mk sta of
      Right a -> pure a
      Left err -> throwIO err
    _ -> throwIO ExpectedAlonzoState

withShelleyLedgerState ::
  Interpreter ->
  (LedgerState (ShelleyBlock TPraosStandard ShelleyEra) EmptyMK -> Either ForgingError a) ->
  IO a
withShelleyLedgerState inter mk = do
  st <- getCurrentLedgerState inter
  case ledgerState st of
    LedgerStateShelley sts -> case mk sts of
      Right a -> pure a
      Left err -> throwIO err
    _ -> throwIO ExpectedShelleyState

mkTxId :: TxEra -> Ledger.TxId
mkTxId txe =
  case txe of
    TxAlonzo tx -> txIdTx @AlonzoEra tx
    TxBabbage tx -> txIdTx @BabbageEra tx
    TxConway tx -> txIdTx @ConwayEra tx
    TxDijkstra tx -> txIdTx @DijkstraEra tx
    TxShelley tx -> txIdTx @ShelleyEra tx

-- | Build a 'Validated' transaction for the forger without running the LEDGER rule.
--
-- The mock transactions carry no witnesses, so real validation would reject every
-- one of them. Forging only reads the transaction back out of the annotation
-- 'Ledger.unsafeMakeValidatedTx' builds, so the state need not be ticked to @slot@
-- and the UTxO-derived parts are never consulted.
mkValidated ::
  TopLevelConfig CardanoBlock ->
  ExtLedgerState CardanoBlock EmptyMK ->
  SlotNo ->
  TxEra ->
  Either ForgingError (Validated (Consensus.GenTx CardanoBlock))
mkValidated cfg st slot txe =
  case (txe, ledgerState st) of
    (TxShelley tx, LedgerStateShelley sta) ->
      Right $
        wrap $
          S $
            Z $
              Consensus.WrapValidatedGenTx $
                validated cfgShelley sta tx
    (TxAlonzo tx, LedgerStateAlonzo sta) ->
      Right $
        wrap $
          S $
            S $
              S $
                S $
                  Z $
                    Consensus.WrapValidatedGenTx $
                      validated cfgAlonzo sta tx
    (TxBabbage tx, LedgerStateBabbage sta) ->
      Right $
        wrap $
          S $
            S $
              S $
                S $
                  S $
                    Z $
                      Consensus.WrapValidatedGenTx $
                        validated cfgBabbage sta tx
    (TxConway tx, LedgerStateConway sta) ->
      Right $
        wrap $
          S $
            S $
              S $
                S $
                  S $
                    S $
                      Z $
                        Consensus.WrapValidatedGenTx $
                          validated cfgConway sta tx
    (TxDijkstra tx, LedgerStateDijkstra sta) ->
      Right $
        wrap $
          S $
            S $
              S $
                S $
                  S $
                    S $
                      S $
                        Z $
                          Consensus.WrapValidatedGenTx $
                            validated cfgDijkstra sta tx
    -- A transaction can only be annotated against a ledger state of its own era.
    _otherwise -> Left UnexpectedEra
  where
    wrap = Consensus.HardForkValidatedGenTx . Consensus.OneEraValidatedGenTx

    -- The 'EpochInfo' cached in the hard-fork config is a dummy that errors on
    -- every method, so reconstruct one from the current state.
    eraCfgs =
      distribTopLevelConfig
        (State.epochInfoLedger (configLedger cfg) (hardForkLedgerStatePerEra (ledgerState st)))
        cfg

    -- By position in 'CardanoEras': 0 Byron, 1 Shelley, 2 Allegra, 3 Mary,
    -- 4 Alonzo, 5 Babbage, 6 Conway, 7 Dijkstra. 'hd'/'tl' rather than an NP
    -- pattern bind, which would need MonoLocalBinds for the whole module.
    cfgShelley = hd (tl eraCfgs)
    cfgAlonzo = hd (tl (tl (tl (tl eraCfgs))))
    cfgBabbage = hd (tl (tl (tl (tl (tl eraCfgs)))))
    cfgConway = hd (tl (tl (tl (tl (tl (tl eraCfgs))))))
    cfgDijkstra = hd (tl (tl (tl (tl (tl (tl (tl eraCfgs)))))))

    validated ::
      ShelleyBasedEra era =>
      TopLevelConfig (ShelleyBlock proto era) ->
      LedgerState (ShelleyBlock proto era) EmptyMK ->
      Core.Tx Core.TopTx era ->
      Validated (GenTx (ShelleyBlock proto era))
    validated eraCfg sta tx =
      Consensus.mkShelleyValidatedTx $
        Ledger.unsafeMakeValidatedTx
          (shelleyLedgerGlobals (configLedger eraCfg))
          (Ledger.mkMempoolEnv nes slot)
          (Ledger.mkMempoolState nes)
          tx
      where
        nes = shelleyLedgerState sta

mkForecast ::
  TopLevelConfig CardanoBlock ->
  ExtLedgerState CardanoBlock mk ->
  Forecast (LedgerView (BlockProtocol CardanoBlock))
mkForecast cfg st = ledgerViewForecastAt (configLedger cfg) (ledgerState st)

throwLeftIO :: Exception e => Either e a -> IO a
throwLeftIO = either throwIO pure
