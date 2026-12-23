module Mybox.Driver.Test.Lima (LimaTestConfig, testLimaDriver, withLima) where

import Control.Exception.Safe qualified as Safe
import Effectful.Concurrent.QSemN
import Effectful.Dispatch.Dynamic

import Mybox.Driver.Class
import Mybox.Driver.IO
import Mybox.Driver.Ops
import Mybox.Driver.Test.Common
import Mybox.Prelude
import Mybox.Spec.Utils

newtype LimaInstance = LimaInstance {name :: Text}

data LimaTestConfig = LimaTestConfig
  { baseInstance :: LimaInstance
  , slots :: QSemN
  , githubToken :: Text
  , userId :: Text
  }

-- | Prepare one base VM and warm its APT cache for the suite. Each test that
-- runs a guest command gets a fresh clone, which is deleted after the test.
-- The prepared base is deleted at the end of the suite.
withLima :: (Concurrent :> es, Driver :> es, IOE :> es) => Text -> (LimaTestConfig -> Eff es a) -> Eff es a
withLima template act = do
  githubToken <- requireGithubToken
  slots <- newQSemN 2
  baseInstance <- LimaInstance <$> randomText "lima"
  withLimaInstance baseInstance $ do
    userId <- prepareLima baseInstance template
    act LimaTestConfig{..}

withLimaInstance :: Driver :> es => LimaInstance -> Eff es a -> Eff es a
withLimaInstance guest act = mask $ \restore -> do
  let delete = limaDelete guest
  result <- restore act `onException` void (drvRunOutputExit delete)
  drvRunSilent delete
  pure result

prepareLima :: Driver :> es => LimaInstance -> Text -> Eff es Text
prepareLima base template = do
  drvRunSilent $
    "limactl"
      :| [ "start"
         , "--yes"
         , "--name"
         , base.name
         , "--mount-none"
         , "--containerd=none"
         , "--cpus=2"
         , "--memory=2"
         , "--disk=16"
         , "template:" <> template
         ]
  drvRunSilent $ "limactl" :| ["copy", "--backend=scp", "--recursive", "test/fixtures", "bin/configure-ci-host", base.name <> ":/tmp/"]
  let asRoot args = limaShell "/" base $ "sudo" :| ["-n", "--"] <> toList args
      runRoot = drvRunSilent . asRoot
  runRoot ("mkdir" :| ["-p", "/mybox/test"])
  runRoot ("mv" :| ["/tmp/fixtures", "/mybox/test/fixtures"])
  runRoot ("useradd" :| ["--create-home", "--password", "", "--shell", "/bin/bash", testUser])
  modifyDriver asRoot $ drvWriteFile (mkPath @Abs "/etc/sudoers.d/mybox-tests") $ testUser <> " ALL=(ALL) NOPASSWD: ALL"
  runRoot ("loginctl" :| ["enable-linger", testUser])
  runRoot ("systemctl" :| ["disable", "--now", "apt-daily.timer", "apt-daily-upgrade.timer"])
  runRoot ("env" :| ["CI=true", "bash", "/tmp/configure-ci-host"])
  runRoot ("apt-get" :| ["install", "--yes", "curl", "dbus-user-session"])
  runRoot $ "apt" :| (["install", "--yes", "--download-only", "--reinstall"] <> aptPackages)
  userId <- drvRunOutput $ limaShell "/" base $ "id" :| ["-u", testUser]
  drvRunSilent $ "limactl" :| ["stop", base.name]
  pure userId

limaShell :: Text -> LimaInstance -> Args -> Args
limaShell workDir guest args =
  "limactl" :| ["shell", "--workdir", workDir, guest.name] <> toList args

limaDelete :: LimaInstance -> Args
limaDelete guest = "limactl" :| ["delete", "--force", guest.name]

limaArgs :: LimaTestConfig -> LimaInstance -> Args -> Args
limaArgs lima guest =
  limaShell "/mybox" guest . \case
    "sudo" :| args -> runAs "root" "/root" [] args
    args -> runAs testUser ("/home/" <> testUser) userEnv (toList args)
 where
  runtimeDir = "/run/user/" <> lima.userId
  userEnv = [("XDG_RUNTIME_DIR", runtimeDir), ("DBUS_SESSION_BUS_ADDRESS", "unix:path=" <> runtimeDir <> "/bus")]
  runAs user home vars args =
    "sudo" :| ["-nH", "-u", user, "--", "env", "GITHUB_TOKEN=" <> lima.githubToken, "PATH=" <> path home]
      <> map (\(key, value) -> key <> "=" <> value) vars
      <> args
  path home = home <> "/.local/bin:" <> linuxBrewBin.text <> ":/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"

testLimaDriver :: forall es a. (Concurrent :> es, IOE :> es) => DriverLockMap -> LimaTestConfig -> Eff (Driver : es) a -> Eff es a
testLimaDriver driverLock lima act = localDriverWith driverLock $ do
  guest <- LimaInstance <$> randomText "lima"
  bracket_ (waitQSemN lima.slots 1) (signalQSemN lima.slots 1) $ do
    started <- newMVar Nothing
    let delete = limaDelete guest
        start :: Eff (Driver : es) ()
        start = do
          drvRunSilent $ "limactl" :| ["clone", "--yes", "--start", lima.baseInstance.name, guest.name]
          drvRunSilent $ limaShell "/" guest $ "sudo" :| ["-n", "systemctl", "start", "user@" <> lima.userId <> ".service"]
        ensureStarted = do
          result <- modifyMVar started $ \case
            Just result -> pure (Just result, result)
            Nothing -> do
              result <- Safe.tryAny start `onException` void (drvRunOutputExit delete)
              pure (Just result, result)
          either throwIO pure result
        cleanup =
          readMVar started >>= \case
            Nothing -> pure ()
            Just (Left failure) -> void (drvRunOutputExit delete) >> throwIO failure
            Just (Right ()) -> drvRunSilent delete
    -- Pure examples do not need a VM. Cache startup failures so an example
    -- that expects a command to fail cannot accidentally pass on a boot error.
    flip finally cleanup
      $ modifyLockKey guest.name
      $ interpose_
        ( \case
            DrvRun e o args -> ensureStarted >> send (DrvRun e o $ limaArgs lima guest args)
            DrvLock key -> send $ DrvLock key
        )
        act
