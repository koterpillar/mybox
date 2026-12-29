module Mybox.Installer.Apt (apt) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text

import Mybox.Driver
import Mybox.Installer.Class
import Mybox.Prelude
import Mybox.Version

aptInstall :: Driver :> es => Text -> Maybe Version -> Eff es ()
aptInstall package selected = do
  sudo' <- mkSudo
  drvRunSilent
    $ sudo'
    $ env [("DEBIAN_FRONTEND", "noninteractive")]
    $ "apt" :| (["install", "-y"] <> target)
 where
  target = case selected of
    Nothing -> [package]
    Just v -> ["--allow-downgrades", package <> "=" <> v.version]

aptInstallURL :: Driver :> es => Text -> Eff es ()
aptInstallURL url = drvTempDownload url $ \path -> drvTempRename "package.deb" path $ \deb -> aptInstall deb.text Nothing

parseAptCacheOutput :: Text -> Maybe Text
parseAptCacheOutput output = listToMaybe $ do
  line <- Text.lines output
  toList $ Text.stripPrefix "Version: " line

aptInstalled :: Driver :> es => Text -> Eff es (Maybe Text)
aptInstalled package = do
  result <-
    drvRunOutputExit $
      "dpkg-query"
        :| [ "--showformat"
           , "${Version}"
           , "--show"
           , package
           ]
  pure $ if result.exit == ExitSuccess && not (Text.null result.output) then Just result.output else Nothing

aptLatest :: Driver :> es => Text -> Eff es Text
aptLatest package = do
  output <-
    drvRunOutput $
      "apt-cache"
        :| [ "show"
           , "--quiet"
           , "--no-all-versions"
           , package
           ]
  maybe (terror $ "Cannot determine version for: " <> package) pure $ parseAptCacheOutput output

aptPackageInfo :: Driver :> es => Maybe Text -> Eff es (Map Text PackageVersion)
aptPackageInfo Nothing = pure mempty
aptPackageInfo (Just package) = fmap (Map.singleton package) $ PackageVersion <$> aptInstalled package <*> aptLatest package

apt :: Installer
apt =
  Installer
    { storeKey = "apt"
    , install_ = aptInstall
    , installURL = aptInstallURL
    , upgrade_ = aptInstall
    , getPackageInfo = aptPackageInfo
    }
