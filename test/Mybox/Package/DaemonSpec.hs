module Mybox.Package.DaemonSpec where

import Data.Text qualified as Text

import Mybox.Driver
import Mybox.Package.Class
import Mybox.Package.Daemon
import Mybox.Package.Queue
import Mybox.Package.SpecBase
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Tracker

spec :: Spec
spec = do
  metaSpec
    @DaemonPackage
    [ (Nothing, "{\"daemon\": [\"echo\", \"hello\"]}")
    , (Just "single command", "{\"daemon\": \"true\"}")
    , (Just "with post", "{\"daemon\": [\"echo\", \"hello\"], \"post\": [\"echo done\"]}")
    , (Just "with name override", "{\"daemon\": [\"sleep\", \"3600\"], \"name\": \"my-sleep\"}")
    ]

  describe "name generation" $ do
    it "uses command for default name" $ do
      let pkg = mkDaemonPackage ("echo" :| ["hello", "world"])
      getName pkg `shouldBe` "echo hello world"

    it "uses name override when provided" $ do
      let pkg = (mkDaemonPackage ("sleep" :| ["60"])){nameOverride = Just "my-sleep"}
      getName pkg `shouldBe` "my-sleep"

  describe "daemon names" $ do
    let pkg = mkDaemonPackage $ "echo" :| ["multiple words", "привет мир", "/etc/passwd"]
    it "produces clean name" $ do
      daemonName pkg `shouldBe` "com.koterpillar.mybox.echo_multiple_words_привет_мир__etc_passwd"
    it "produces description" $ do
      daemonDescription pkg `shouldBe` "Mybox: echo 'multiple words' 'привет мир' /etc/passwd"

  describe "daemon version" $ do
    it "is Nothing if not installed" $ do
      let pkg = mkDaemonPackage ("sleep" :| ["3600"])
      (nullTracker $ runInstallQueue $ localVersion pkg) >>= (`shouldBe` Nothing)

  onlyIf "Daemon tests require a virtual system" virtualSystem $
    skipIf "Daemon tests cannot run in Docker" inDocker $
      packageSpecGen "test daemon" $ \psa -> do
        ps (mkDaemonPackage $ shellRaw "sleep 3600 && echo -e wake up")
          & checkInstalledCommandOutput
            ( case psa.os of
                Linux _ -> "systemctl" :| ["--user", "list-units"]
                MacOS -> "launchctl" :| ["list"]
            )
            "Mybox: /bin/sh -c 'sleep 3600"
          & cleanup
            ( case psa.os of
                Linux _ -> cleanupLinux
                MacOS -> cleanupMacOS
            )

cleanupLinux :: Driver :> es => Eff es ()
cleanupLinux = do
  local <- drvLocal False
  let serviceFile = local </> "share" </> "systemd" </> "user" </> "com.koterpillar.mybox.sleep_3600.service"
  drvRm serviceFile
  drvRun $ "systemctl" :| ["--user", "daemon-reload"]

cleanupMacOS :: Driver :> es => Eff es ()
cleanupMacOS = do
  daemons <- drvRunOutput $ "launchctl" :| ["list"]
  when ("Mybox" `Text.isInfixOf` daemons) $ do
    drvRun $ "launchctl" :| ["unload", "com.koterpillar.mybox.sleep_3600"]

  home <- drvHome
  let plistFile = home </> "Library" </> "LaunchAgents" </> "com.koterpillar.mybox.sleep_3600.plist"
  drvRm plistFile
