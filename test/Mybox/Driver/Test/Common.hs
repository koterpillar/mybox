module Mybox.Driver.Test.Common (aptPackages, linuxBrewBin, requireGithubToken, testUser) where

import Mybox.Driver.Class
import Mybox.Driver.Ops
import Mybox.Prelude
import Mybox.Spec.Utils

requireGithubToken :: Driver :> es => Eff es Text
requireGithubToken = requireJust "GITHUB_TOKEN not set" <$> drvGithubToken

testUser :: Text
testUser = "regular_user"

linuxBrewBin :: Path Abs
linuxBrewBin = mkPath "/home/linuxbrew/.linuxbrew/bin"

aptPackages :: [Text]
aptPackages = ["git", "nodejs", "npm", "python3-pip", "python3-venv", "unzip", "xz-utils"]
