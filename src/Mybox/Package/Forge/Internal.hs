module Mybox.Package.Forge.Internal where

import Conduit
import Control.Monad.Writer
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time.Clock

import Mybox.Aeson
import Mybox.Display
import Mybox.Driver
import Mybox.Filters
import Mybox.Package.Archive
import Mybox.Package.Class
import Mybox.Package.ManualVersion
import Mybox.Package.Post
import Mybox.Prelude

data ForgePackage = ForgePackage
  { repo :: Text
  , releaseFilter :: FilterFields
  , archive :: ArchiveFields
  , filters :: FilterFields
  , post :: [Text]
  }
  deriving (Eq, Generic, Show)

mkForgePackage :: Text -> ForgePackage
mkForgePackage repo =
  ForgePackage
    { repo = repo
    , releaseFilter = mempty
    , archive = emptyArchiveFields
    , filters = mempty
    , post = []
    }

instance PackageName ForgePackage where
  splitName = genericSplitName' @'[] @'["repo"]

instance FromJSON ForgePackage where
  parseJSON = withObjectTotal "ForgePackage" $ do
    repo <- takeField "repo"
    releaseFilter <- getStandaloneFilterFields <$> takeFieldMaybe "release"
    archive <- takeArchive
    filters <- takeFilter
    post <- takePost
    pure ForgePackage{..}

instance ToJSON ForgePackage where
  toJSON p =
    object $
      ["repo" .= p.repo]
        <> ["release" .= object (filterToJSON p.releaseFilter)]
        <> archiveToJSON p.archive
        <> filterToJSON p.filters
        <> postToJSON p

data APIEndpoint = APIEndpoint
  { baseUrl :: Text
  , authToken :: Maybe Text
  }

apiEndpoint :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Eff es APIEndpoint
apiEndpoint p = do
  let parts = Text.splitOn "/" p.repo
  case parts of
    [owner, repo] -> githubApiEndpoint owner repo
    [host, owner, repo] -> genericApiEndpoint host owner repo
    [scheme, "", host, owner, repo] -> genericApiEndpoint (scheme <> "//" <> host) owner repo
    _ -> error $ "Invalid repo format: " <> Text.unpack p.repo

genericApiEndpoint :: Driver :> es => Text -> Text -> Text -> Eff es APIEndpoint
genericApiEndpoint host owner repo = do
  -- https://codeberg.org/api/swagger
  -- https://gitea.com/api/swagger
  -- API is compatible with GitHub, but the prefix is different
  let authToken = Nothing
  let start = if Text.isInfixOf ":" host then host else "https://" <> host
  let baseUrl = start <> "/api/v1/repos/" <> owner <> "/" <> repo
  pure APIEndpoint{..}

githubApiEndpoint :: (AppDisplay :> es, Driver :> es) => Text -> Text -> Eff es APIEndpoint
githubApiEndpoint owner repo = do
  authToken <- drvGithubToken
  when (isNothing authToken)
    $ displayWarning
    $ "No GitHub token for "
      <> owner
      <> "/"
      <> repo
      <> ". Unauthenticated API requests may be rate limited. Set GITHUB_TOKEN or run gh auth login."
  let baseUrl = "https://api.github.com/repos/" <> owner <> "/" <> repo
  pure APIEndpoint{..}

api :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Text -> Eff es (Either (Int, Text) Text)
api p url = do
  endpoint <- apiEndpoint p
  let headers = case endpoint.authToken of
        Just t -> ["-H", "Authorization: token " <> t]
        Nothing -> []
  (status, result) <- drvHttpGetStatusArgs headers (endpoint.baseUrl <> url)
  pure $
    if status == 200
      then Right result
      else Left (status, result)

data ReleaseArtifact = ReleaseArtifact
  { name :: Text
  , browser_download_url :: Text
  }
  deriving (Generic, Show)

instance FromJSON ReleaseArtifact

data Release = Release
  { id :: Int
  , tag_name :: Text
  , prerelease :: Bool
  , published_at :: Maybe UTCTime
  , assets :: [ReleaseArtifact]
  }
  deriving (Generic, Show)

instance FromJSON Release

handleAPIError :: Either (Int, Text) a -> Eff es a
handleAPIError = \case
  Left (status, err) -> error $ "Releases API returned " <> show status <> ": " <> Text.unpack err
  Right output -> pure output

releases :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Eff es [Release]
releases p =
  api p "/releases"
    >>= handleAPIError
    >>= jsonDecode "Releases"

latestRelease :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Eff es (Maybe Release)
latestRelease p =
  api p "/releases/latest" >>= \case
    Left (404, _) -> pure Nothing
    r -> handleAPIError r >>= jsonDecode "Release"

releaseByVersion :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Version -> Eff es Release
releaseByVersion p version =
  api p ("/releases/" <> version.version)
    >>= handleAPIError
    >>= jsonDecode "Release"

wantRelease :: ForgePackage -> Release -> Bool
wantRelease p r =
  not r.prerelease
    -- Release filters check a single release rather than using 'choose' over
    -- the full list, so that the latest release can be checked on its own.
    && all ($ r.tag_name) (toFilters p.releaseFilter)

uniqueByC :: (Monad m, Ord key) => (a -> key) -> ConduitT a a m ()
uniqueByC keyOf = concatMapAccumC keepFirst Set.empty
 where
  keepFirst value seen =
    let key = keyOf value
     in (Set.insert key seen, [value | Set.notMember key seen])

releaseCandidates :: (AppDisplay :> es, Driver :> es) => ForgePackage -> ConduitT () Release (Eff es) ()
releaseCandidates p =
  source
    .| uniqueByC (.id)
    .| filterC (wantRelease p)
 where
  source = do
    lift (latestRelease p) >>= traverse_ yield
    lift (releases p) >>= yieldMany

environmentFilters :: Architecture -> OS -> [Text -> Bool]
environmentFilters arch os = execWriter $ do
  tell $ map excludes_ [".asc", ".sig", "sha256", "sha512", "sbom", ".yml"]
  tell $ map excludes_ [".deb", ".rpm", ".dmg", ".exe", ".appimage"]
  tell $ osFilters os
  tell $ architectureFilters arch
  case os of
    Linux (Generic "alpine") -> tell [includes_ "musl"]
    Linux _ -> do
      tell [includes_ "gnu"]
      tell [excludes_ "musl"]
    _ -> pure ()

ghFilters :: Driver :> es => ForgePackage -> Eff es [Text -> Bool]
ghFilters p = do
  arch <- drvArchitecture
  os <- drvOS
  pure $ toFilters p.filters <> environmentFilters arch os

artifact :: (AppDisplay :> es, Driver :> es) => ForgePackage -> Version -> Eff es ReleaseArtifact
artifact p v = do
  r <- releaseByVersion p v
  fs <- ghFilters p
  throwLeft $ choose_ (map (. (.name)) fs) r.assets

instance ArchivePackage ForgePackage where
  archiveUrl p v = (.browser_download_url) <$> artifact p v

instance Package ForgePackage where
  remoteVersionSource p = releaseCandidates p .| mapC toVersion
   where
    toVersion r = Version{version = Text.pack $ show r.id, releasedAt = r.published_at}
  localVersion = manualVersion
  install = manualVersionInstall $ installWithPost archiveInstall
