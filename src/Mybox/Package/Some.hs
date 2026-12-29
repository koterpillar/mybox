module Mybox.Package.Some where

import Mybox.Aeson
import Mybox.Package.AgentSettings
import Mybox.Package.BrewRepo
import Mybox.Package.Class
import Mybox.Package.Clone
import Mybox.Package.Daemon
import Mybox.Package.Forge
import Mybox.Package.Gem
import Mybox.Package.Links
import Mybox.Package.NPM
import Mybox.Package.Python
import Mybox.Package.Shell
import Mybox.Package.Skill
import Mybox.Package.System
import Mybox.Package.URL
import Mybox.Package.YumRepo
import Mybox.Prelude

newtype SomePackage = SomePackage (forall r. (forall p. Package p => p -> r) -> r)

mkSomePackage :: Package p => p -> SomePackage
mkSomePackage p = SomePackage $ \f -> f p

mkSomePackageF :: (Functor f, Package p) => f p -> f SomePackage
mkSomePackageF = fmap mkSomePackage

instance Show SomePackage where
  show (SomePackage f) = "SomePackage " <> f show

instance FromJSON SomePackage where
  parseJSON v =
    foldr1
      jsonAlternative
      [ mkSomePackageF (parseJSON @AgentSettingsPackage v)
      , mkSomePackageF (parseJSON @BrewRepo v)
      , mkSomePackageF (parseJSON @ClonePackage v)
      , mkSomePackageF (parseJSON @DaemonPackage v)
      , mkSomePackageF (parseJSON @GemPackage v)
      , mkSomePackageF (parseJSON @LinksPackage v)
      , mkSomePackageF (parseJSON @NPMPackage v)
      , mkSomePackageF (parseJSON @PythonPackage v)
      , mkSomePackageF (parseJSON @ForgePackage v)
      , mkSomePackageF (parseJSON @ShellPackage v)
      , mkSomePackageF (parseJSON @SkillPackage v)
      , mkSomePackageF (parseJSON @SystemPackage v)
      , mkSomePackageF (parseJSON @URLPackage v)
      , mkSomePackageF (parseJSON @YumRepo v)
      ]

instance ToJSON SomePackage where
  toJSON (SomePackage f) = f toJSON
  toEncoding (SomePackage f) = f toEncoding

instance Eq SomePackage where
  (==) = (==) `on` toJSON

instance PackageName SomePackage where
  -- Existential `p` cannot escape the argument scope, pattern match on a
  -- boolean instead.
  splitName (SomePackage f) = (f (fst . splitName), rest)
   where
    rest = case f (isJust . snd . splitName) of
      False -> Nothing
      True -> Just $ SomePackage $ \g -> f $ g . fromJust . snd . splitName

instance Package SomePackage where
  remoteVersions (SomePackage f) = f remoteVersions
  remoteVersionSource (SomePackage f) = f remoteVersionSource
  localVersion (SomePackage f) = f localVersion
  install (SomePackage f) = f install
