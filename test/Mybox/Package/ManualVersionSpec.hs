module Mybox.Package.ManualVersionSpec where

import Mybox.Aeson
import Mybox.Driver
import Mybox.Package.Class
import Mybox.Package.ManualVersion.Internal
import Mybox.Package.Queue
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Tracker

newtype DummyPackage = DummyPackage {name :: Text}
  deriving (Eq, Generic, Ord, Show)

instance FromJSON DummyPackage

instance ToJSON DummyPackage

instance PackageName DummyPackage where
  splitName = genericSplitName

dummyVersionFile :: Path Rel
dummyVersionFile = "dummy-package-version.txt"

installLogFile :: Path Rel
installLogFile = "dummy-package-install-log.txt"

instance Package DummyPackage where
  remoteVersions _ = do
    home <- drvHome
    let file = home <//> dummyVersionFile
    ifM (drvIsFile file) (pure . mkVersion <$> drvReadFile file) (pure [])
  localVersion = manualVersion
  install = manualVersionInstall $ \_ v -> do
    home <- drvHome
    drvWriteBinaryFile (home <//> installLogFile) $ encode v

setRemoteVersion :: Driver :> es => Text -> Eff es ()
setRemoteVersion v = do
  home <- drvHome
  drvWriteFile (home <//> dummyVersionFile) v

hasInstallLog :: Driver :> es => Eff es Bool
hasInstallLog = do
  home <- drvHome
  drvIsFile (home <//> installLogFile)

spec :: Spec
spec = do
  describe "Version" $
    jsonSpec @Version
      [ (Just "without release datetime", "{\"version\": \"test\"}")
      , (Just "with release datetime", "{\"version\": \"test\", \"releasedAt\": \"2025-09-16T07:08:09.123Z\"}")
      ]
  describe "DummyPackage" $ do
    it "has name" $ do
      let pkg = DummyPackage "dummy"
      pkg.name `shouldBe` "dummy"
    metaSpec @DummyPackage [(Nothing, "{\"name\": \"test\"}")]
  withEff (nullTracker . runInstallQueue) $ do
    let pkg = DummyPackage "dummy"
    it "is not reported installed initially" $ do
      setRemoteVersion "version1"
      localVersion pkg >>= (`shouldBe` Nothing)
    it "fails before installing or recording a package without a remote version" $ do
      ensureInstalled pkg `shouldThrow` errorCall "No remote version for dummy"
      hasInstallLog >>= (`shouldBe` False)
      localVersion pkg >>= (`shouldBe` Nothing)
    it "passes the selected version to the installer and records it with its release date" $ do
      let selected = Version "version1" (Just $ read "2025-09-16 07:08:09 UTC")
      setRemoteVersion "version2"
      install pkg selected
      home <- drvHome
      drvReadFile (home <//> installLogFile) >>= jsonDecode "installer version" >>= (`shouldBe` selected)
      vf <- versionFile pkg
      drvReadFile vf >>= jsonDecode "install record" >>= (`shouldBe` selected)
      localVersion pkg >>= (`shouldBe` Just "version1")
