module Mybox.Package.ManualVersion.Internal where

import Mybox.Aeson
import Mybox.Driver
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

manualVersionInstall :: (Driver :> es, PackageName p, ToJSON p, Tracker :> es) => (p -> Version -> Eff es ()) -> p -> Version -> Eff es ()
manualVersionInstall installAct p v = do
  installAct p v
  vf <- versionFile p
  drvWriteBinaryFile vf $ encode v
  trkAdd p vf
