module Mybox.SpecHook where

import Data.Map qualified as Map
import System.Environment (unsetEnv)
import Test.Hspec qualified as Hspec

import Mybox.Display.None
import Mybox.Driver
import Mybox.Driver.Stats
import Mybox.Driver.Test
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Stores

hook :: Spec -> Hspec.Spec
hook spec = do
  -- uv tests might run in parallel; uv needs to use the default location
  -- for tool environments (inside $HOME) to avoid conflicts.
  runIO $ unsetEnv "UV_TOOL_DIR"
  runIO $ unsetEnv "UV_TOOL_BIN_DIR"
  statVar <- runIO $ runEff $ runConcurrent $ newMVar Map.empty
  driverLock <- runIO $ runEff $ runConcurrent $ newLockMap
  afterAll_ (runEff $ runConcurrent $ printStats statVar 20)
    $ aroundAll (\run -> runEff $ runConcurrent $ withTestTarget driverLock $ liftIO . run)
    $ parallel
    $ effSpec (dispatch statVar driverLock) spec

dispatch :: MVar DriverStats -> DriverLockMap -> TestTarget -> Eff BaseEff r -> Eff '[IOE] r
dispatch statVar driverLock target act =
  runConcurrent
    $ noDisplay
    $ runStores
    $ testDriver driverLock target
    $ driverStats statVar act
