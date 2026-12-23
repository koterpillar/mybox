module Mybox.Driver.Test (
  TestTarget,
  pureDriver,
  stubDriver,
  testDriver,
  withTestTarget,
) where

import Data.Text.Encoding qualified as Text
import Effectful.Dispatch.Dynamic

import Mybox.Driver.Class
import Mybox.Driver.IO
import Mybox.Driver.Ops
import Mybox.Driver.Test.Docker
import Mybox.Driver.Test.Host
import Mybox.Driver.Test.Lima
import Mybox.Prelude
import Mybox.Spec.Utils

pureDriver :: (Args -> Maybe Text) -> Eff (Driver : es) a -> Eff es a
pureDriver run = interpret_ $ \case
  DrvRun exitBehavior outputBehavior args ->
    pure
      $ rrSuccess exitBehavior outputBehavior
      $ requireJust ("pureDriver: unexpected command " <> show args)
      $ run args
  DrvLock _ -> error "pureDriver: locks not supported"

stubDriver :: Driver :> es => (Args -> Maybe Text) -> Eff es a -> Eff es a
stubDriver run = interpose_ $ \case
  DrvRun exitBehaviour outputBehaviour args -> case run args of
    Nothing -> send $ DrvRun exitBehaviour outputBehaviour args
    Just result -> pure $ rrSuccess exitBehaviour outputBehaviour result
  DrvLock key -> send $ DrvLock key

rrSuccess :: RunExit e -> RunOutput o -> Text -> RunResult e o
rrSuccess exitBehaviour outputBehaviour result = RunResult{..}
 where
  exit = case exitBehaviour of
    RunExitError -> ()
    RunExitReturn -> ExitSuccess
  output = case outputBehaviour of
    RunOutputShow -> ()
    RunOutputHide -> ()
    RunOutputReturn -> Text.encodeUtf8 result

data TestTarget
  = TestHost
  | TestDocker Text
  | TestLima LimaTestConfig

withTestTarget :: (Concurrent :> es, IOE :> es) => DriverLockMap -> (TestTarget -> Eff es a) -> Eff es a
withTestTarget driverLock act = localDriverWith driverLock $ do
  docker <- drvEnv "DOCKER_IMAGE"
  lima <- drvEnv "LIMA_TEMPLATE"
  case (docker, lima) of
    (Nothing, Nothing) -> raise $ act TestHost
    (Just image, Nothing) -> raise $ act $ TestDocker image
    (Nothing, Just template) -> withLima template (raise . act . TestLima)
    (Just _, Just _) -> error "Set only one of DOCKER_IMAGE and LIMA_TEMPLATE"

testDriver :: (Concurrent :> es, IOE :> es) => DriverLockMap -> TestTarget -> Eff (Driver : es) a -> Eff es a
testDriver driverLock = \case
  TestHost -> testHostDriver driverLock
  TestDocker image -> testDockerDriver driverLock image
  TestLima lima -> testLimaDriver driverLock lima
