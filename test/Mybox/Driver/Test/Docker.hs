module Mybox.Driver.Test.Docker (testDockerDriver) where

import Data.Text qualified as Text

import Mybox.Driver.Class
import Mybox.Driver.IO
import Mybox.Driver.Ops
import Mybox.Driver.Test.Common
import Mybox.Prelude
import Mybox.Spec.Utils

containerDriver :: Driver :> es => Text -> Eff es a -> Eff es a
containerDriver container = modifyLockKey container . modifyDriver transformArgs
 where
  transformArgs :: Args -> Args
  transformArgs ("sudo" :| args') = dockerExec "root" args'
  transformArgs args = dockerExec testUser $ toList args
  dockerExec :: Text -> [Text] -> Args
  dockerExec user args =
    "docker"
      :| [ "exec"
         , "--user"
         , user
         , "--interactive"
         , container
         ]
      <> args

-- | Build a tagged test image and reuse Docker's cached layers across tests,
-- including the APT downloads on Debian-based images. Each test gets a fresh
-- container, which is removed after the test.
testDockerDriver :: (Concurrent :> es, IOE :> es) => DriverLockMap -> Text -> Eff (Driver : es) a -> Eff es a
testDockerDriver driverLock baseImage act =
  localDriverWith driverLock $ do
    bracket mkContainer rmContainer $ \container ->
      containerDriver container act
 where
  mkImage :: (Concurrent :> es, Driver :> es) => Eff es Text
  mkImage =
    drvAtomic "mkImage" $
      drvTempDir $ \tempDir -> do
        drvWriteFile (tempDir </> "Dockerfile") $ dockerfile baseImage
        let image = dockerImagePrefix <> baseImage
        drvRun $ "docker" :| ["build", "--tag", image, tempDir.text]
        pure image
  mkContainer :: (Concurrent :> es, Driver :> es, IOE :> es) => Eff es Text
  mkContainer = do
    image <- mkImage
    containerName <- randomText "tests"
    githubToken <- requireGithubToken
    drvRunOutput $
      "docker"
        :| [ "run"
           , "--rm"
           , "--detach"
           , "--name"
           , containerName
           , "--env"
           , "GITHUB_TOKEN=" <> githubToken
           , "--volume"
           , ".:/mybox"
           , image
           , "sleep"
           , "86400000"
           ]
  rmContainer :: Driver :> es => Text -> Eff es ()
  rmContainer container = drvRunSilent $ "docker" :| ["rm", "--force", container]

dockerfile :: Text -> Text
dockerfile baseImage =
  Text.unlines
    [ "FROM " <> baseImage
    , -- required packages that are installed on desktop systems anyway
      "RUN if command -v apk >/dev/null; then apk add --no-cache curl shadow sudo; fi"
    , "RUN if command -v dnf >/dev/null; then dnf install --assumeyes curl sudo; fi"
    , "RUN if command -v apt >/dev/null; then apt update; apt install --yes curl sudo; fi"
    , "RUN useradd --create-home --password '' " <> testUser
    , "RUN mkdir /mybox"
    , "WORKDIR /mybox"
    , "ENV PATH=" <> localBin.text <> ":" <> linuxBrewBin.text <> ":$PATH"
    , -- download often-used apt packages to speed up tests
      "RUN if command -v apt >/dev/null; then apt install --yes --download-only " <> Text.unwords aptPackages <> "; fi"
    , "USER " <> testUser
    , -- populate dnf cache so each test doesn't have to do it
      "RUN command -v dnf >/dev/null && dnf check-update || true"
    ]

localBin :: Path Abs
localBin = pRoot </> "home" </> testUser </> ".local" </> "bin"

dockerImagePrefix :: Text
dockerImagePrefix = "mybox-test-"
