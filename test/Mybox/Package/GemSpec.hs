module Mybox.Package.GemSpec where

import Mybox.Package.Gem
import Mybox.Package.SpecBase
import Mybox.Prelude
import Mybox.SpecBase

spec :: Spec
spec = do
  metaSpec @GemPackage [(Nothing, "{\"gem\": \"rake\", \"post\": \"true\"}")]
  skipGenericLinux "Default installer is unavailable on generic Linux"
    $ packageSpec
    $ ps (mkGemPackage "rake")
      & checkInstalledCommandOutput ("rake" :| ["--version"]) "rake, version"
      & ignorePaths [".gem" </> "specs"]
