module Mybox.Package.ManualVersion.Internal where

import Mybox.Aeson
import Mybox.Driver
import Mybox.Effects
import Mybox.Package.Class
import Mybox.Prelude
import Mybox.Tracker

versionFile :: (Driver :> es, PackageName p) => p -> Eff es (Path Abs)
versionFile p =
  fmap
    (\s -> s </> "versions" </> (pathname p <> ".json"))
    drvMyboxState

manualVersion :: (Driver :> es, PackageName p, ToJSON p, Tracker :> es) => p -> Eff es (Maybe Text)
manualVersion p = do
  vf <- versionFile p
  exists <- drvIsFile vf
  if not exists
    then pure Nothing
    else do
      trkAdd p vf
      fmap (.version) <$> jsonDecode @Version "install record" <$> drvReadFile vf

manualVersionInstall :: (App es, Package p) => (p -> Text -> Eff es ()) -> p -> Eff es ()
manualVersionInstall installAct p = do
  v <- requireRemoteVersion p
  installAct p v.version
  vf <- versionFile p
  drvWriteBinaryFile vf $ encode v
  trkAdd p vf
