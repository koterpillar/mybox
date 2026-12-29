module Mybox.Installer.AptSpec where

import Mybox.Driver
import Mybox.Driver.Test
import Mybox.Installer.Apt
import Mybox.Installer.Class
import Mybox.Installer.SpecBase
import Mybox.Package.Queue
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Tracker
import Mybox.Version

spec :: Spec
spec = do
  withEff (nullTracker . runInstallQueue) $
    it "installs the selected version including its epoch and revision" $ do
      let respond ("id" :| ["-u"]) = Just "0"
          respond ("env" :| ["DEBIAN_FRONTEND=noninteractive", "apt", "install", "-y", "--allow-downgrades", "curl=1:8.14.1-2"]) = Just ""
          respond _ = Nothing
      pureDriver respond $ install_ apt "curl" (Just $ mkVersion "1:8.14.1-2")
  onlyIfOS "APT installer tests are only available on Debian-based systems" (\case Linux (Debian _) -> True; _ -> False) $
    installerSpec apt
