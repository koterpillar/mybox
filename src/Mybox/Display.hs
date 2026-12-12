module Mybox.Display (
  runDisplay,
  displayLog,
  displayBanner,
  displayBannerWhile,
  AppDisplay,
  bannerPending,
  bannerChecking,
  bannerInstalling,
  bannerUnchanged,
  bannerModified,
  bannerFailed,
  MDisplay,
  displayWarning,
  displayVersion,
  displayDoc,
) where

import Data.Version
import System.IO (Handle)

import Mybox.Display.ANSI
import Mybox.Display.Class
import Mybox.Display.Data
import Mybox.Display.Print (Print)
import Mybox.Display.Print qualified as Print
import Mybox.Display.Simple
import Mybox.JSONCodec
import Mybox.Prelude

type AppDisplay = Display MDisplay

runDisplay :: (Concurrent :> es, IOE :> es) => Handle -> Eff (AppDisplay : es) r -> Eff es r
runDisplay h act = do
  isANSI <- supportsANSI h
  let run = if isANSI then runANSIDisplay else runSimpleDisplay
  Print.run h $ run $ inject @_ @(AppDisplay : Print : _) act

displayWarning :: AppDisplay :> es => Text -> Eff es ()
displayWarning = displayLog . MWarning

displayVersion :: AppDisplay :> es => Version -> Eff es ()
displayVersion = displayLog . MVersion

-- | Display documentation of a JSON value, e.g. the package definition format.
displayDoc :: AppDisplay :> es => ValueDoc -> Eff es ()
displayDoc = displayLog . MDoc
