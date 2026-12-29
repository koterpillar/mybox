module Mybox.Package.Gem.Internal where

import Data.Text qualified as Text

import Mybox.Aeson
import Mybox.Driver
import Mybox.Effects
import Mybox.Installer.Brew
import Mybox.Package.Class
import Mybox.Package.ManualVersion
import Mybox.Package.Post
import Mybox.Package.Queue
import Mybox.Package.System
import Mybox.Prelude
import Mybox.Tracker

data GemPackage = GemPackage
  { name :: Text
  , post :: [Text]
  }
  deriving (Eq, Generic, Show)

mkGemPackage :: Text -> GemPackage
mkGemPackage name = GemPackage{name, post = []}

instance PackageName GemPackage where
  splitName = genericSplitName

instance FromJSON GemPackage where
  parseJSON = withObjectTotal "GemPackage" $ do
    name <- takeField "gem"
    post <- takePost
    pure GemPackage{..}

instance ToJSON GemPackage where
  toJSON p = object $ ["gem" .= p.name] <> postToJSON p

newtype GemVersion = GemVersion {version :: Text}
  deriving (Generic)

instance FromJSON GemVersion

supportsGemExec :: Driver :> es => Path Abs -> Eff es Bool
supportsGemExec exe =
  ifM
    (drvIsExecutable exe)
    ((== ExitSuccess) . (.exit) <$> drvRunOutputExit (exe.text :| ["exec", "--help"]))
    (pure False)

ensureGem :: App es => Eff es (Path Abs)
ensureGem = do
  existing <- drvExecutablePath "gem" >>= findM supportsGemExec . maybeToList
  fromMaybeOrM existing $
    drvOS >>= \case
      Linux (Debian _) -> do
        queueInstall $ mkSystemPackage "ruby-rubygems"
        pure $ mkPath "/usr/bin/gem"
      Linux Fedora -> do
        queueInstall $ mkSystemPackage "rubygems"
        pure $ mkPath "/usr/bin/gem"
      MacOS -> do
        queueInstall $ mkSystemPackage "ruby"
        (\prefix -> prefix </> "opt" </> "ruby" </> "bin" </> "gem") <$> homebrewDirectory
      Linux (Generic _) -> terror "The gem package type requires RubyGems with gem exec support on PATH"

viewVersion :: App es => GemPackage -> Eff es [Version]
viewVersion p = do
  gem <- ensureGem
  result <- drvRunOutput $ gem.text :| ["specification", "--remote", "--yaml", p.name, "version"]
  for [result | not (Text.null result)] $ \output ->
    mkVersion . (.version) <$> yamlDecode @GemVersion output

gemEnv :: Path Abs -> Args -> Args
gemEnv home = env [("GEM_HOME", home.text), ("GEM_PATH", home.text)]

gemInstall :: App es => GemPackage -> Version -> Eff es ()
gemInstall p Version{version} = do
  gem <- ensureGem
  state <- drvMyboxState
  let home = state </> "gems" </> pathname p </> version
      binDir = home </> "bin"
  drvRun
    $ gemEnv home
    $ gem.text
      :| [ "exec"
         , "gem"
         , "install"
         , "--no-document"
         , "--no-user-install"
         , "--wrappers"
         , "--no-format-executable"
         , "--install-dir"
         , home.text
         , "--bindir"
         , binDir.text
         , "--version"
         , version
         , p.name
         ]
  trkAdd p home
  result <-
    drvRunOutput $ gemEnv home $ gem.text :| ["specification", "--local", "--yaml", "--version", version, p.name, "executables"]
  executables <- yamlDecode @[Text] result
  local <- drvLocal False
  for_ executables $ \executable -> do
    when (Text.null executable || executable `elem` [".", ".."] || Text.any (`elem` ['/', '\0']) executable)
      $ terror
      $ "Invalid executable name for gem " <> p.name <> ": " <> executable
    let target = local </> "bin" </> executable
        command = gemEnv home $ (binDir </> executable).text :| ["_" <> version <> "_"]
        script =
          Text.unlines
            [ "#!/bin/sh"
            , "PATH=" <> shellQuote binDir.text <> ":" <> shellQuote gem.dirname.text <> ":$PATH"
            , "exec " <> shellJoin command <> " \"$@\""
            ]
    drvWriteFile target script
    drvMakeExecutable target
    trkAdd p target

instance Package GemPackage where
  localVersion = manualVersion
  remoteVersions = viewVersion
  install = installWithPost $ manualVersionInstall gemInstall
