import Cardano.Mock.ChainSync.Server
import Cardano.Prelude (Text)
import Control.Monad (when, (>=>))
import Data.Maybe (isNothing)
import MigrationValidations (KnownMigration (..), knownMigrations)
import System.Directory (getCurrentDirectory)
import System.Environment (lookupEnv, setEnv)
import System.FilePath ((</>))
import qualified Test.Cardano.Db.Mock.Property.Property as Property
import qualified Test.Cardano.Db.Mock.Unit.Alonzo as Alonzo
import qualified Test.Cardano.Db.Mock.Unit.Babbage as Babbage
import qualified Test.Cardano.Db.Mock.Unit.Conway as Conway
import qualified Test.Cardano.Db.Mock.Unit.Dijkstra as Dijkstra
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Test.Tasty.Runners (NumThreads (..))
import Prelude

main :: IO ()
main = do
  -- If the env is not set, set it to default.
  mPgPassFile <- lookupEnv "PGPASSFILE"
  when (isNothing mPgPassFile) $ do
    currentDir <- getCurrentDirectory
    print currentDir
    setEnv "PGPASSFILE" (currentDir </> "test/testfiles/pgpass-testing")
  withIOManager $
    tests >=> defaultMain

tests :: IOManager -> IO TestTree
tests iom = do
  -- Tests share a single Postgres instance and DB, so they must run serially.
  -- tasty 1.5+ defaults to parallel execution; override that here.
  pure $
    localOption (NumThreads 1) $
      testGroup
        "cardano-chain-gen"
        [ Dijkstra.unitTests iom knownMigrationsPlain
        , Conway.unitTests iom knownMigrationsPlain
        , Babbage.unitTests iom knownMigrationsPlain
        , Alonzo.unitTests iom knownMigrationsPlain
        , testProperty "QSM" $ Property.prop_empty_blocks iom knownMigrationsPlain
        ]
  where
    knownMigrationsPlain :: [(Text, Text)]
    knownMigrationsPlain = (\x -> (hash x, filepath x)) <$> knownMigrations
