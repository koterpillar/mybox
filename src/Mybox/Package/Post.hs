module Mybox.Package.Post (PackagePost, takePost, postToJSON, runPost, installWithPost) where

import Mybox.Aeson
import Mybox.Driver
import Mybox.Prelude
import Mybox.Version

type PackagePost p = HasField "post" p [Text]

takePost :: ObjectParser [Text]
takePost = takeCollapsedList "post"

postToJSON :: PackagePost p => p -> [Pair]
postToJSON p = ["post" .= p.post]

runPost :: (Driver :> es, PackagePost p) => p -> Eff es ()
runPost p = for_ p.post $ drvRun . shellRaw

installWithPost :: (Driver :> es, PackagePost p) => (p -> Version -> Eff es ()) -> p -> Version -> Eff es ()
installWithPost f p v = f p v >> runPost p
