module Mybox.Package.ForgeSpec where

import Conduit
import Data.Text qualified as Text

import Mybox.Aeson
import Mybox.DesktopFile
import Mybox.Display
import Mybox.Display.SpecUtils
import Mybox.Driver
import Mybox.Driver.Test
import Mybox.Filters
import Mybox.Package.Archive
import Mybox.Package.Class
import Mybox.Package.Forge.Internal hiding (id)
import Mybox.Package.Queue
import Mybox.Package.Some
import Mybox.Package.SpecBase
import Mybox.Package.System
import Mybox.Prelude
import Mybox.Spec.Assertions
import Mybox.SpecBase
import Mybox.Tracker

-- | Assert that a desktop file exists with the given name and optional executable
assertDesktopFileExists ::
  (Driver :> es, IOE :> es) =>
  Bool -> Text -> Text -> Maybe Text -> Eff es ()
assertDesktopFileExists root fileName expectedName expectedExecutable = do
  local <- drvLocal root
  let desktopFilePath = local </> "share" </> "applications" </> (fileName <> ".desktop")
  desktopFile <- parseDesktopFile <$> drvReadFile desktopFilePath

  desktopFile.name `shouldBe` expectedName

  for_ expectedExecutable $ \exec -> do
    desktopFile.exec `shouldContainText` exec

  let iconsDir = local </> "share" </> "icons"
  for_ desktopFile.icon $ \iconName ->
    assertAnyFileExists ("Icon " <> iconName) iconsDir (iconPaths iconName)

pngResolutions :: [Text]
pngResolutions = do
  p :: Int <- [4 .. 8]
  let res :: Int = 2 ^ p
  let resStr = Text.pack $ show res
  pure $ resStr <> "x" <> resStr

iconPaths :: Text -> [Path Rel]
iconPaths name = do
  (base, ext) <- case Text.splitOn "." name of
    [base_, ext_] -> pure (base_, ext_)
    [base_] -> (base_,) <$> ["png", "svg"]
    _ -> terror $ "Unexpected icon name: " <> name
  size <- case ext of
    "png" -> pngResolutions
    "svg" -> ["scalable"]
    _ -> terror $ "Unexpected icon extension: " <> ext
  pure $ "hicolor" </> size </> "apps" </> (base <> "." <> ext)

libraryExists :: Text -> Driver :> es => Eff es Bool
libraryExists lib = do
  os <- drvOS
  case os of
    MacOS -> pure True
    Linux _ -> do
      libraries <- drvRunOutput $ "ldconfig" :| ["-p"]
      pure $ any (Text.isInfixOf lib) (Text.lines libraries)

neovimPackage :: Bool -> PackageSpecArgs -> PackageSpec ForgePackage
neovimPackage root psa =
  ps
    ( (mkForgePackage "neovim/neovim")
        { archive =
            emptyArchiveFields
              { binaries = ["nvim"]
              , apps = case psa.os of
                  Linux _ -> [desktopId]
                  _ -> []
              , root = root
              }
        }
    )
    & (if root then preinstallEnableSudo else id)
    & checkInstalled
      ( do
          let nvimCmd = if root then "/usr/local/bin/nvim" else "nvim"
          commandHasOutput (nvimCmd :| ["--version"]) "NVIM"
          case psa.os of
            Linux _ -> do
              assertDesktopFileExists root desktopId "Neovim" (Just "nvim")
            _ -> pure ()
      )
 where
  desktopId = "org.neovim.nvim"

spec :: Spec
spec = do
  metaSpec
    @ForgePackage
    [ (Nothing, "{\"repo\": \"example/example\"}")
    , (Nothing, "{\"repo\": \"example/example\", \"release\": {\"prefix\": [\"v\"], \"exclude\": [\"rc\"]}}")
    ]

  it "warns when no GitHub token is available" $ do
    let withoutToken args
          | args == shellRaw "echo $GITHUB_TOKEN" = Just ""
          | args == "gh" :| ["auth", "token"] = Just ""
          | otherwise = Nothing
    (endpoint, output) <-
      runSimpleDisplayPure @MDisplay $ pureDriver withoutToken $ apiEndpoint $ mkForgePackage "owner/repo"
    endpoint.authToken `shouldBe` Nothing
    output `shouldContain` "Warning: No GitHub token for owner/repo"

  packageSpecGen "neovim" $ neovimPackage False
  packageSpecGen "neovim with root" $ neovimPackage True

  onlyIfOS "Eza package only provides Linux binaries" (\case Linux _ -> True; _ -> False)
    $ packageSpec
    $ ps
      ( (mkForgePackage "eza-community/eza")
          { archive =
              emptyArchiveFields
                { binaries = ["eza"]
                }
          , filters =
              mempty
                { excludes = [".zip", "no_libgit"]
                }
          }
      )
      & checkInstalledCommandOutput ("eza" :| ["--version"]) "eza - A modern, maintained replacement for ls"

  skipGenericLinux "Java installer unavailable on generic Linux" $
    packageSpecGen "Ammonite" $ \psa ->
      ps
        ( (mkForgePackage "com-lihaoyi/Ammonite")
            { archive =
                emptyArchiveFields
                  { binaries = ["amm"]
                  , raw = Just "amm"
                  }
            , filters =
                mempty
                  { prefixes = ["3.6-"]
                  , suffixes = ["-bootstrap"]
                  }
            }
        )
        & ( case psa.os of
              Linux Fedora -> preinstallPackage $ mkSystemPackage "java-latest-openjdk"
              Linux (Debian _) -> preinstallPackage $ mkSystemPackage "default-jre"
              _ -> id
          )
        & checkInstalledCommandOutput ("amm" :| ["--version"]) "Ammonite REPL"

  packageSpec $
    ps
      ( (mkForgePackage "jqlang/jq")
          { archive =
              emptyArchiveFields
                { binaries = ["jq"]
                , raw = Just "jq"
                }
          }
      )
      & checkInstalledCommandOutput ("jq" :| ["--version"]) "jq-"

  -- the binary is packed into a tarball on its own, named after the platform
  packageSpec $
    ps
      ( (mkForgePackage "openai/codex")
          { archive =
              emptyArchiveFields
                { binaries = ["codex"]
                , raw = Just "codex"
                }
          , filters =
              mempty
                { prefixes = ["codex-"]
                , suffixes = [".tar.gz"]
                , excludes = ["app-server", "code-mode-host", "exec-server", "responses-api-proxy", "-package", "symbols", "-bazel"]
                }
          }
      )
      & checkInstalledCommandOutput ("codex" :| ["--version"]) "codex-cli"

  onlyIf "libgmp required to run hindent" (libraryExists "libgmp")
    $ packageSpec
    $ ps
      ( (mkForgePackage "koterpillar/hindent-build")
          { archive = emptyArchiveFields{binaries = ["hindent"], raw = Just "hindent"}
          }
      )
      & checkInstalledCommandOutput ("hindent" :| ["--help"]) "Reformat Haskell source code"

  onlyIf "FiraCode font installation tests require virtual system (Docker or CI)" virtualSystem
    $ skipGenericLinux "Default installer is unavailable on generic Linux"
    $ packageSpec
    $ ps
      ( (mkForgePackage "tonsky/FiraCode")
          { archive =
              emptyArchiveFields{fonts = ["FiraCode-Regular"]}
          }
      )
      & checkInstalledCommandOutput ("fc-list" :| ["FiraCode"]) "FiraCode-Regular"

  packageSpec $
    ps
      ( (mkForgePackage "codeberg.org/mergiraf/mergiraf")
          { archive = emptyArchiveFields{binaries = ["mergiraf"]}
          }
      )
      & checkInstalledCommandOutput ("mergiraf" :| ["--help"]) "A syntax-aware merge driver for Git"

  it "filters releases" $ do
    let keytar = (mkForgePackage "atom/node-keytar"){releaseFilter = mempty{excludes = ["7.9.0"]}}
    candidate <- runConduit $ releaseCandidates keytar .| headC
    fmap (.tag_name) candidate `shouldBe` Just "v7.8.0"

  withEff (nullTracker . runInstallQueue) $ do
    let pkg = (mkForgePackage "https://forge.example.com/owner/repo"){releaseFilter = mempty{excludes = ["skip"]}}
        releasesUrl = "https://forge.example.com/api/v1/repos/owner/repo/releases"
        assetUrl :: Int -> Text
        assetUrl releaseId = "https://forge.example.com/releases/" <> Text.pack (show releaseId) <> "/tool.tar.gz"
        releaseResponse :: Int -> Text -> Bool -> Maybe Text -> Value
        releaseResponse releaseId tag isPrerelease publishedAt =
          object
            [ "id" .= releaseId
            , "tag_name" .= tag
            , "prerelease" .= isPrerelease
            , "published_at" .= publishedAt
            , "assets" .= [object ["name" .= ("tool.tar.gz" :: Text), "browser_download_url" .= assetUrl releaseId]]
            ]
        respond :: Value -> [Value] -> Args -> Maybe Text
        respond latest history args
          | (releasesUrl <> "/latest") `elem` args = Just $ jsonEncode latest <> "\n200"
          | releasesUrl `elem` args = Just $ jsonEncode history <> "\n200"
          | otherwise = Nothing
        preferred = releaseResponse 42 "v1.0.0" False (Just "2025-09-16T07:08:09Z")
        other = releaseResponse 43 "v1.1.0" False (Just "2025-09-17T07:08:09Z")
        preview = releaseResponse 44 "v1.2.0-rc.1" True (Just "2025-09-18T07:08:09Z")
        excluded = releaseResponse 45 "v1.3.0-skip" False (Just "2025-09-19T07:08:09Z")
        undated = releaseResponse 41 "v0.9.0" False Nothing
        version42 = Version "42" (Just $ read "2025-09-16 07:08:09 UTC")
        version43 = Version "43" (Just $ read "2025-09-17 07:08:09 UTC")

    it "keeps the preferred release first and lists other matching releases with their dates" $ do
      versions <- stubDriver (respond preferred [excluded, preview, other, preferred, other, undated]) $ remoteVersions pkg
      versions `shouldBe` [version42, version43, mkVersion "41"]

    it "keeps the release-list order when the latest release is filtered out" $ do
      versions <- stubDriver (respond excluded [excluded, other, preferred]) $ remoteVersions pkg
      versions `shouldBe` [version43, version42]

    it "checks the preferred version without fetching history through SomePackage" $ do
      version <- stubDriver (respond preferred $ error "Unexpected release history request") $ requireRemoteVersion $ mkSomePackage pkg
      version `shouldBe` version42

    it "fetches an explicitly selected release by ID" $ do
      let respondById args
            | (releasesUrl <> "/43") `elem` args = Just $ jsonEncode other <> "\n200"
            | ("curl" :| _) <- args = error "Unexpected release lookup"
            | otherwise = Nothing
      url <- stubDriver respondById $ archiveUrl pkg version43
      url `shouldBe` assetUrl 43

    it "returns no remote version when there are no releases" $ do
      let nixos = mkForgePackage "NixOS/nixpkgs"
      remoteVersions nixos >>= (`shouldBe` [])

  it "skips prereleases" $ do
    let ha = mkForgePackage "home-assistant/core"
    let isStable rel = not $ Text.isInfixOf "b" rel.tag_name
    haReleases <- releases ha
    -- Exclude all stable releases _since_ last prerelease
    let latestStable = takeWhile isStable haReleases
    let haSkip = ha{releaseFilter = mempty{excludes = map (.tag_name) latestStable}}
    -- Should find the stable release _before_ last prerelease
    candidate <- runConduit $ releaseCandidates haSkip .| headC
    candidate `shouldSatisfy` any isStable

  it "fetches releases when full URL specified" $ do
    let giteaRunner = mkForgePackage "https://gitea.com/gitea/act_runner"
    candidate <- runConduit $ releaseCandidates giteaRunner .| headC
    candidate `shouldSatisfy` any (not . (.prerelease))

  it "errors on invalid repo format" $ do
    let invalid = mkForgePackage "invalid-repo-format"
    runConduit (releaseCandidates invalid .| headC)
      `shouldThrow` errorCall "Invalid repo format: invalid-repo-format"
