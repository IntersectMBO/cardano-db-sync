{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Cardano.Db.Mock.Unit.Dijkstra (unitTests) where

import qualified Cardano.Db as DB
import Cardano.Ledger.BaseTypes (Exclusive (..), Inclusive (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Dijkstra.Scripts (AccountBalanceInterval (..))
import Cardano.Mock.ChainSync.Server (IOManager (), addBlock)
import qualified Cardano.Mock.Forging.Tx.Conway as Conway
import qualified Cardano.Mock.Forging.Tx.Dijkstra as Dijkstra
import Cardano.Mock.Forging.Types (PoolIndex (..), StakeIndex (..), UTxOIndex (..))
import Cardano.Prelude
import Data.List (last)
import Ouroboros.Network.Block (blockPoint)
import Test.Cardano.Db.Mock.Config
import qualified Test.Cardano.Db.Mock.UnifiedApi as Api
import Test.Cardano.Db.Mock.Validate
import Test.Tasty (TestTree (), testGroup)
import Test.Tasty.HUnit (Assertion (), testCase)
import Prelude (String ())

unitTests :: IOManager -> [(Text, Text)] -> TestTree
unitTests iom knownMigrations =
  testGroup
    "Dijkstra unit tests"
    [ testGroup
        "hard fork"
        [ test "fork at the fixed epoch" forkFixedEpoch
        , test "rollback over the fork" rollbackFork
        , test "Dijkstra protocol params" forkParams
        , test "Leios committee seats" leiosCommittee
        ]
    , testGroup
        "from genesis"
        [ test "simple payment" simplePayment
        , test "direct deposit" directDeposit
        , test "transaction guards" guards
        , test "account balance intervals" balanceIntervals
        , test "sub-transactions" subTransactions
        , test "all Dijkstra parameters" allParams
        , test "provisional committee for the next epoch" provisionalCommittee
        , test "rollback clears the Dijkstra tables" rollbackDijkstraTables
        , test "required guards on a sub-transaction" requiredGuards
        , test "starting balance intervals" startingIntervals
        , test "pool registration with a Leios BLS key" poolBlsKey
        ]
    , testGroup
        "Leios"
        [ test "endorser block announcement" ebAnnouncement
        , test "rollback clears the announcement" ebAnnouncementRollback
        ]
    ]
  where
    test :: String -> (IOManager -> [(Text, Text)] -> Assertion) -> TestTree
    test str action = testCase str (action iom knownMigrations)

hfConfigDir :: FilePath
hfConfigDir = "config-dijkstra-hf"

genesisConfigDir :: FilePath
genesisConfigDir = "config-dijkstra"

-- | The chain starts in Conway and forks to Dijkstra at epoch 2. A transaction on
-- either side of the boundary has to reach the database.
forkFixedEpoch :: IOManager -> [(Text, Text)] -> Assertion
forkFixedEpoch =
  withFullConfigDropDB hfConfigDir "dijkstraForkFixedEpoch" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $
      Api.withConwayFindLeaderAndSubmitTx interpreter mockServer $
        Conway.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500 0

    epochs0 <- Api.fillEpochs interpreter mockServer 2

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500

    epochs1 <- Api.fillUntilNextEpoch interpreter mockServer

    assertBlockNoBackoff dbSync $ 2 + length (epochs0 <> epochs1)

-- | Rolling back to a point before the fork and replaying has to leave the same chain.
rollbackFork :: IOManager -> [(Text, Text)] -> Assertion
rollbackFork =
  withFullConfig hfConfigDir "dijkstraRollbackFork" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $
      Api.withConwayFindLeaderAndSubmitTx interpreter mockServer $
        Conway.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500 0

    epoch0 <- Api.fillUntilNextEpoch interpreter mockServer
    epoch1 <- Api.fillEpochPercentage interpreter mockServer 85
    epoch1' <- Api.fillUntilNextEpoch interpreter mockServer

    blk <-
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500

    assertBlockNoBackoff dbSync $ 1 + length (epoch0 <> epoch1 <> epoch1' <> [blk])

    rollbackBlocks <- Api.rollbackTo interpreter mockServer (blockPoint $ last epoch1)
    forM_ (epoch1' <> [blk]) (atomically . addBlock mockServer)

    assertBlockNoBackoff dbSync $ length (epoch0 <> epoch1 <> rollbackBlocks <> epoch1' <> [blk])

-- | The Dijkstra genesis parameters have to reach @epoch_param@, and only from the
-- epoch the fork happens in. @min_pool_margin@ is Dijkstra-only, so a Conway epoch
-- leaves it null.
forkParams :: IOManager -> [(Text, Text)] -> Assertion
forkParams =
  withFullConfig hfConfigDir "dijkstraForkParams" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    epochs <- Api.fillEpochs interpreter mockServer 3
    assertBlockNoBackoff dbSync (length epochs)

    assertEqQuery
      dbSync
      (queryMinPoolMargin 1)
      Nothing
      "Conway epoch carries a Dijkstra parameter"

    assertEqQuery
      dbSync
      (queryMinPoolMargin 2)
      (Just 0)
      "Unexpected min_pool_margin in the first Dijkstra epoch"

-- | Entering a Dijkstra epoch has to seat a Leios committee. The pools register no BLS
-- key, so every seat is keyless, but the seats themselves are still recorded.
leiosCommittee :: IOManager -> [(Text, Text)] -> Assertion
leiosCommittee =
  withFullConfig hfConfigDir "dijkstraLeiosCommittee" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    epochs <- Api.fillEpochs interpreter mockServer 3
    assertBlockNoBackoff dbSync (length epochs)

    assertBackoff
      dbSync
      DB.queryLeiosCommitteeCount
      defaultDelays
      (> 0)
      (\n -> "Expected Leios committee seats, got " <> show n)

    assertEqQuery
      dbSync
      DB.queryLeiosCertCount
      0
      "The mock chain forges no endorser block, so there is no certificate"

-- | A chain that is in Dijkstra from the first block.
simplePayment :: IOManager -> [(Text, Text)] -> Assertion
simplePayment =
  withFullConfig genesisConfigDir "dijkstraSimplePayment" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500

    assertBlockNoBackoff dbSync 1

queryMinPoolMargin :: Word64 -> DB.DbM (Maybe Double)
queryMinPoolMargin epochNo = do
  mEpochParam <- DB.queryEpochParamWithEpochNo epochNo
  pure $ DB.epochParamMinPoolMargin =<< mEpochParam

-- | A deposit straight into an account, with no output of its own.
directDeposit :: IOManager -> [(Text, Text)] -> Assertion
directDeposit =
  withFullConfig genesisConfigDir "dijkstraDirectDeposit" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkDepositTx (UTxOIndex 0) (StakeIndex 0) 5_000 500

    assertBlockNoBackoff dbSync 2
    assertEqQuery dbSync DB.queryDirectDepositCount 1 "Expected one direct deposit"

-- | Guard credentials, the Dijkstra replacement for required signers.
guards :: IOManager -> [(Text, Text)] -> Assertion
guards =
  withFullConfig genesisConfigDir "dijkstraGuards" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkGuardTx (UTxOIndex 0) (UTxOIndex 1) [StakeIndex 0, StakeIndex 1] 10_000 500

    assertBlockNoBackoff dbSync 2
    assertEqQuery dbSync DB.queryTxGuardCount 2 "Expected two guard credentials"

-- | One balance assertion of each shape the ledger offers.
balanceIntervals :: IOManager -> [(Text, Text)] -> Assertion
balanceIntervals =
  withFullConfig genesisConfigDir "dijkstraBalanceIntervals" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkBalanceIntervalTx
          (UTxOIndex 0)
          (UTxOIndex 1)
          [ (StakeIndex 0, AccountBalanceExact (Coin 0))
          , (StakeIndex 1, AccountBalanceLowerBound (Inclusive (Coin 1)))
          , (StakeIndex 2, AccountBalanceUpperBound (Exclusive (Coin 1_000)))
          ,
            ( StakeIndex 3
            , AccountBalanceBothBounds (Inclusive (Coin 1)) (Exclusive (Coin 1_000))
            )
          ]
          10_000
          500

    assertBlockNoBackoff dbSync 2
    assertEqQuery
      dbSync
      DB.queryTxAccountBalanceIntervalCount
      4
      "Expected four balance assertions"

-- | A sub-transaction has to land as a tx row pointing at its parent.
subTransactions :: IOManager -> [(Text, Text)] -> Assertion
subTransactions =
  withFullConfig genesisConfigDir "dijkstraSubTransactions" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkSubTx (UTxOIndex 0) (UTxOIndex 1) 500

    assertBlockNoBackoff dbSync 1
    assertEqQuery dbSync DB.querySubTxCount 1 "Expected one sub-transaction"

-- | Every Dijkstra parameter the genesis sets has to reach @epoch_param@, not just the
-- one the fork test checks.
allParams :: IOManager -> [(Text, Text)] -> Assertion
allParams =
  withFullConfig genesisConfigDir "dijkstraAllParams" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    epochs <- Api.fillEpochs interpreter mockServer 2
    assertBlockNoBackoff dbSync (length epochs)

    assertEqQuery
      dbSync
      (queryDijkstraParams 1)
      ( Just
          ( Just 10
          , Just 0.75
          , Just 1_000
          , Just 4_000
          , Just 7_000
          , Just 260_000
          , Just 40_000
          , Just 10
          , Just 0
          )
      )
      "Unexpected Dijkstra parameters"

-- | The boundary writes the committee of the epoch being entered and a provisional
-- estimate for the one after it.
provisionalCommittee :: IOManager -> [(Text, Text)] -> Assertion
provisionalCommittee =
  withFullConfig genesisConfigDir "dijkstraProvisionalCommittee" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    epochs <- Api.fillEpochs interpreter mockServer 2
    assertBlockNoBackoff dbSync (length epochs)

    assertBackoff
      dbSync
      DB.queryLeiosCommitteeProvisionalCount
      defaultDelays
      (> 0)
      (\n -> "Expected provisional committee seats, got " <> show n)

-- | Rolling back past the blocks that wrote them has to clear the Dijkstra tables.
rollbackDijkstraTables :: IOManager -> [(Text, Text)] -> Assertion
rollbackDijkstraTables =
  withFullConfig genesisConfigDir "dijkstraRollbackTables" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    blk0 <- Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkDepositTx (UTxOIndex 0) (StakeIndex 0) 5_000 500
    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkGuardTx (UTxOIndex 1) (UTxOIndex 2) [StakeIndex 0] 10_000 500

    assertBlockNoBackoff dbSync 3
    assertEqQuery dbSync DB.queryDirectDepositCount 1 "Expected one direct deposit"
    assertEqQuery dbSync DB.queryTxGuardCount 1 "Expected one guard"

    -- rollbackTo forges one block of its own, so the tip is blk0 plus that block.
    rollbackBlocks <- Api.rollbackTo interpreter mockServer (blockPoint blk0)

    assertBlockNoBackoff dbSync (1 + length rollbackBlocks)
    assertEqQuery dbSync DB.queryDirectDepositCount 0 "Direct deposit survived the rollback"
    assertEqQuery dbSync DB.queryTxGuardCount 0 "Guard survived the rollback"

queryDijkstraParams ::
  Word64 ->
  DB.DbM
    ( Maybe
        ( Maybe Word64
        , Maybe Double
        , Maybe Word64
        , Maybe Word64
        , Maybe Word64
        , Maybe Word64
        , Maybe Word64
        , Maybe Word64
        , Maybe Double
        )
    )
queryDijkstraParams epochNo = do
  mEpochParam <- DB.queryEpochParamWithEpochNo epochNo
  pure $ flip fmap mEpochParam $ \ep ->
    ( DB.unDbWord64 <$> DB.epochParamLeiosCommitteeSize ep
    , DB.epochParamLeiosQuorumStakeThreshold ep
    , DB.unDbWord64 <$> DB.epochParamLeiosAnnouncementPeriodLength ep
    , DB.unDbWord64 <$> DB.epochParamLeiosVotePeriodLength ep
    , DB.unDbWord64 <$> DB.epochParamLeiosDiffusionPeriodLength ep
    , DB.unDbWord64 <$> DB.epochParamLeiosMaxEbTxsSize ep
    , DB.unDbWord64 <$> DB.epochParamLeiosMaxEbReferencesSize ep
    , DB.unDbWord64 <$> DB.epochParamPerasTargetCommitteeSize ep
    , DB.epochParamMinPoolMargin ep
    )

-- | Guards a sub-transaction requires of its enclosing transaction.
requiredGuards :: IOManager -> [(Text, Text)] -> Assertion
requiredGuards =
  withFullConfig genesisConfigDir "dijkstraRequiredGuards" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkRequiredGuardSubTx (UTxOIndex 0) (UTxOIndex 1) [StakeIndex 0] 500

    assertBlockNoBackoff dbSync 2
    assertEqQuery dbSync DB.queryTxRequiredGuardCount 1 "Expected one required guard"
    assertEqQuery dbSync DB.querySubTxCount 1 "Expected one sub-transaction"

-- | Balance assertions made at the start of the transaction carry the starting flag.
startingIntervals :: IOManager -> [(Text, Text)] -> Assertion
startingIntervals =
  withFullConfig genesisConfigDir "dijkstraStartingIntervals" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkStartingBalanceIntervalTx
          (UTxOIndex 0)
          (UTxOIndex 1)
          [(StakeIndex 0, AccountBalanceExact (Coin 0))]
          10_000
          500

    assertBlockNoBackoff dbSync 2
    assertEqQuery
      dbSync
      DB.queryStartingAccountBalanceIntervalCount
      1
      "Expected one starting balance assertion"

-- | A pool registration declaring a Leios BLS key records the key and its proof.
poolBlsKey :: IOManager -> [(Text, Text)] -> Assertion
poolBlsKey =
  withFullConfig genesisConfigDir "dijkstraPoolBlsKey" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $ Api.registerAllStakeCreds interpreter mockServer

    void $
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkPoolRegTx (UTxOIndex 0) (PoolIndexNew 0) (StakeIndex 0) 500

    assertBlockNoBackoff dbSync 2
    assertEqQuery dbSync DB.queryPoolUpdateBlsKeyCount 1 "Expected one pool BLS key"

-- | A block that announces an endorser block records the announcement.
ebAnnouncement :: IOManager -> [(Text, Text)] -> Assertion
ebAnnouncement =
  withFullConfig genesisConfigDir "dijkstraEbAnnouncement" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    void $
      Api.withDijkstraEbAndSubmit interpreter mockServer $ \st -> do
        rankingTx <- Dijkstra.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500 st
        ebTx <- Dijkstra.mkPaymentTx (UTxOIndex 2) (UTxOIndex 3) 10_000 500 st
        pure ([rankingTx], [ebTx])

    assertBlockNoBackoff dbSync 1
    assertBackoff
      dbSync
      DB.queryEbAnnouncementCount
      defaultDelays
      (> 0)
      (\n -> "Expected an endorser block announcement, got " <> show n)

-- | Rolling back past the announcing block clears the announcement.
--
-- A certifying block cannot be exercised here: the mock chain applies each forged block
-- with a plain reapply, and a block that certifies an endorser block can only be applied
-- after the endorser block itself, which the mock chain never holds.
ebAnnouncementRollback :: IOManager -> [(Text, Text)] -> Assertion
ebAnnouncementRollback =
  withFullConfig genesisConfigDir "dijkstraEbRollback" $ \interpreter mockServer dbSync -> do
    startDBSync dbSync

    blk0 <-
      Api.withDijkstraFindLeaderAndSubmitTx interpreter mockServer $
        Dijkstra.mkPaymentTx (UTxOIndex 0) (UTxOIndex 1) 10_000 500

    void $
      Api.withDijkstraEbAndSubmit interpreter mockServer $ \st -> do
        ebTx <- Dijkstra.mkPaymentTx (UTxOIndex 2) (UTxOIndex 3) 10_000 500 st
        pure ([], [ebTx])

    assertBlockNoBackoff dbSync 2
    assertEqQuery dbSync DB.queryEbAnnouncementCount 1 "Expected one announcement"

    rollbackBlocks <- Api.rollbackTo interpreter mockServer (blockPoint blk0)

    assertBlockNoBackoff dbSync (1 + length rollbackBlocks)
    assertEqQuery dbSync DB.queryEbAnnouncementCount 0 "Announcement survived the rollback"
