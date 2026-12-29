module Mybox.Package.ForgeSpec where

import Data.Text qualified as Text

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
    r <- release keytar
    fmap (.tag_name) r `shouldBe` Just "v7.8.0"

  withEff (nullTracker . runInstallQueue) $ do
    it "keeps the selected release's publication datetime" $ do
      let pkg = mkForgePackage "https://forge.example.com/owner/repo"
          respond args =
            "{\"id\":42,\"tag_name\":\"v1.0.0\",\"prerelease\":false,\"published_at\":\"2025-09-16T07:08:09Z\",\"assets\":[]}\n200"
              <$ guard ("https://forge.example.com/api/v1/repos/owner/repo/releases/latest" `elem` args)
      versions <- stubDriver respond $ remoteVersions pkg
      versions `shouldBe` [Version "42" (Just $ read "2025-09-16 07:08:09 UTC")]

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
    r <- release haSkip
    r `shouldSatisfy` any isStable

  it "fetches releases when full URL specified" $ do
    let giteaRunner = mkForgePackage "https://gitea.com/gitea/act_runner"
    release giteaRunner >>= (`shouldSatisfy` any (not . (.prerelease)))

  it "errors on invalid repo format" $ do
    let invalid = mkForgePackage "invalid-repo-format"
    release invalid `shouldThrow` errorCall "Invalid repo format: invalid-repo-format"
