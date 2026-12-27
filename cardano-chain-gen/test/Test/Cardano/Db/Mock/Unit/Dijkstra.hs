{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Cardano.Db.Mock.Unit.Dijkstra (unitTests) where

import qualified Cardano.Db as DB
import Cardano.Mock.ChainSync.Server (IOManager (), addBlock)
import qualified Cardano.Mock.Forging.Tx.Conway as Conway
import qualified Cardano.Mock.Forging.Tx.Dijkstra as Dijkstra
import Cardano.Mock.Forging.Types (UTxOIndex (..))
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
