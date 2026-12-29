module Mybox.Package.NPM.Internal where

import Data.Aeson.Key qualified as Key
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Mybox.Aeson
import Mybox.Driver
import Mybox.Effects
import Mybox.Package.Class
import Mybox.Package.ManualVersion
import Mybox.Package.Post
import Mybox.Package.Queue
import Mybox.Package.System
import Mybox.Prelude
import Mybox.Tracker

data NPMPackage = NPMPackage
  { name :: Text
  , post :: [Text]
  }
  deriving (Eq, Generic, Show)

mkNPMPackage :: Text -> NPMPackage
mkNPMPackage name = NPMPackage{name, post = []}

instance PackageName NPMPackage where
  splitName = genericSplitName

instance FromJSON NPMPackage where
  parseJSON = withObjectTotal "NPMPackage" $ do
    name <- takeField "npm"
    post <- takePost
    pure NPMPackage{..}

instance ToJSON NPMPackage where
  toJSON p = object $ ["npm" .= p.name] <> postToJSON p

prerequisites :: App es => Eff es ()
prerequisites = do
  packages <- flip fmap drvOS $ \case
    Linux (Debian _) -> ["nodejs", "npm"]
    Linux Fedora -> ["nodejs", "nodejs-npm"]
    Linux (Generic d) -> terror $ "Cannot install npm on generic Linux: " <> d
    MacOS -> ["node"]
  for_ packages $ \package ->
    queueInstall $ mkSystemPackage package

newtype NPMView = NPMView {versions :: [Version]}

instance FromJSON NPMView where
  parseJSON (String version) =
    pure $ NPMView [mkVersion version | not (Text.null version)]
  parseJSON (Object o) = do
    preferred <- o .:? "version"
    history <- o .:? "versions" .!= []
    timestamps <- o .:? "time" .!= mempty
    let candidates = do
          version <- maybeToList preferred
          guard $ not $ Text.null version
          -- npm returns its version list in ascending semver order.
          nubOrd $ version : reverse history
    versions <- for candidates $ \version -> do
      releasedAt <- timestamps .:? Key.fromText version
      pure Version{version, releasedAt}
    pure NPMView{versions}
  parseJSON _ = fail "Expected an object or a version string from npm view"

viewVersion :: App es => NPMPackage -> Eff es [Version]
viewVersion p = do
  prerequisites
  result <- drvRunOutput $ "npm" :| ["view", p.name, "version", "versions", "time", "--json"]
  if Text.null result
    then pure []
    else (.versions) <$> jsonDecode @NPMView "npm view" result

newtype PackageJsonBin = PackageJsonBin {bin :: Either () (Set Text)} deriving (Eq, Show)

instance FromJSON PackageJsonBin where
  parseJSON = withObject "PackageJsonBin" $ \obj -> do
    binEither :: Maybe (CollapsedEither Text (Map Text Text)) <- obj .:? "bin"
    let bin = case fmap getCollapsedEither binEither of
          Just (Left _) -> Left ()
          Just (Right bins) -> Right $ Map.keysSet bins
          Nothing -> Right mempty
    pure $ PackageJsonBin{bin}

binariesFromPackageJson :: NPMPackage -> PackageJsonBin -> Set Text
binariesFromPackageJson p packageJson =
  either (const $ Set.singleton $ Text.takeWhileEnd (/= '/') p.name) id packageJson.bin

npmInstall :: App es => NPMPackage -> Version -> Eff es ()
npmInstall p v = do
  prerequisites

  let packageSpec = p.name <> "@" <> v.version
      npmExec args = ("npm" :| ["exec", "--yes", "--package", packageSpec, "--"]) <> args

  -- Implicitly install the package
  drvRun $ npmExec ("true" :| [])

  -- Find the path where the binaries are installed
  npxPaths <- drvRunOutput $ npmExec $ shellRaw "echo $PATH"
  let npxBin' = find (elem "_npx" . (.segments)) $ map (mkPath @Abs) $ Text.splitOn ":" npxPaths

  case npxBin' of
    Nothing -> terror $ "Could not find npx path in " <> npxPaths
    Just npxBin -> do
      -- npxBin would be .../_npx/(hash)/node_modules/.bin, take the part up to
      -- and including the hash
      npxPath <- maybe (throwString "Cannot find npx path") pure $ pParent npxBin >>= pParent
      trkAdd p npxPath
      local <- drvLocal False
      let binDir = local </> "bin"
      drvMkdir binDir

      packageJsonText <- drvReadFile (npxPath </> "node_modules" <//> mkPath @Rel p.name </> "package.json")
      packageJson <- jsonDecode @PackageJsonBin "package.json" packageJsonText
      let binaries = binariesFromPackageJson p packageJson

      forM_ binaries $ \executable -> do
        let target = binDir </> executable
        let script =
              Text.unlines
                [ "#!/bin/sh"
                , "PATH=" <> shellQuote npxBin.text <> ":$PATH"
                , "exec \"" <> executable <> "\" \"$@\""
                ]
        drvWriteFile target script
        drvMakeExecutable target
        trkAdd p target

instance Package NPMPackage where
  localVersion = manualVersion
  remoteVersions = viewVersion
  install = installWithPost $ manualVersionInstall npmInstall
