module Mybox.Package.SkillSpec (spec) where

import Data.Set qualified as Set
import Data.Text qualified as Text

import Mybox.Driver
import Mybox.Package.Class
import Mybox.Package.Queue
import Mybox.Package.Skill.Internal
import Mybox.Package.SpecBase
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Tracker

skillIgnorePaths :: [Path Rel]
skillIgnorePaths =
  [ ".npm" </> "_cacache"
  , ".npm" </> "_logs"
  , ".npm" </> "_update-notifier-last-checked"
  , ".agents" </> ".skill-lock.json"
  ]

hasSkill :: (Driver :> es, IOE :> es) => Text -> Eff es ()
hasSkill = hasSkill' ".agents"

hasSkill' :: (Driver :> es, IOE :> es) => Text -> Text -> Eff es ()
hasSkill' agentDir name_ = do
  home <- drvHome
  drvIsFile (home </> agentDir </> "skills" </> name_ </> "SKILL.md") >>= (`shouldBe` True)

onlyHasSkills :: (Driver :> es, IOE :> es) => [Text] -> Eff es ()
onlyHasSkills expected = do
  home <- drvHome
  found <- drvFind (home </> ".agents" </> "skills") findOptions{maxDepth = Just 1}
  Set.fromList (concatMap (take 1 . reverse . (.segments)) (toList found))
    `shouldBe` Set.fromList expected

spec :: Spec
spec = do
  metaSpec
    @SkillPackage
    [ (Just "source only", "{\"skill\": \"test/test\"}")
    , (Just "selected skills", "{\"skill\": \"https://example.com/skills\", \"only\": [\"test\"]}")
    , (Just "agents", "{\"skill\": \"https://example.com/skills\", \"agents\": [\"claude-code\"]}")
    ]
  describe "indexUrl" $ do
    it "appends the well-known path" $
      indexUrl (mkSkillPackage "https://example.com/skill")
        `shouldBe` "https://example.com/skill/.well-known/skills/index.json"
    it "ignores a trailing slash" $
      indexUrl (mkSkillPackage "https://example.com/")
        `shouldBe` "https://example.com/.well-known/skills/index.json"
  describe "isLocalSource" $ do
    it "accepts absolute and relative paths" $
      map isLocalSource ["/a/b", "./a", "../a"] `shouldBe` [True, True, True]
    it "rejects repositories and URLs" $
      map isLocalSource ["a/b", "https://example.com/a"] `shouldBe` [False, False]
  describe "skillAddArgs" $ do
    it "passes the unprefixed Git URL to the installer" $ do
      let url = "ssh://git@bitbucket.org/workspace/repo.git"
      args <- skillAddArgs (mkSkillPackage ("git+" <> url))
      args `shouldBe` ("skills" :| ["add", url, "--skill", "*", "--agent", "universal", "--global", "--yes", "--copy"])
  describe "remote version" $ do
    withEff (nullTracker . runInstallQueue) $ do
      it "gets version for a well-known source" $ do
        version <- remoteVersions $ mkSkillPackage "https://developers.cloudflare.com"
        version `shouldSatisfy` any ((>= 10) . Text.length . (.version))
      it "hashes the contents of a local source, ignoring .git" $
        drvTempDir $ \dir -> do
          let pkg = mkSkillPackage dir.text
          drvWriteFile (dir </> "test" </> "SKILL.md") "one"
          v1 <- remoteVersions pkg
          drvWriteFile (dir </> ".git" </> "HEAD") "ref"
          remoteVersions pkg >>= (`shouldBe` v1)
          drvWriteFile (dir </> "test" </> "SKILL.md") "two"
          v2 <- remoteVersions pkg
          v2 `shouldSatisfy` (/= v1)
      it "fails for a well-known source without an index" $
        remoteVersions (mkSkillPackage "https://example.com") `shouldThrow` anyException
      skipGenericLinux "Default installer is unavailable on generic Linux" $ do
        it "gets version for a repository" $ do
          version <- remoteVersions $ mkSkillPackage "vercel-labs/skills"
          map (Text.length . (.version)) version `shouldBe` [40]
        it "fails for a non-existent repository" $
          remoteVersions (mkSkillPackage "vercel-labs/xxxxxxxxxxxx") `shouldThrow` anyException
  skipGenericLinux "Default installer is unavailable on generic Linux" $
    skipIfOS "Debian Node is too old" (\case Linux (Debian "debian") -> True; _ -> False) $ do
      packageSpec $
        ps (mkSkillPackage "DietrichGebert/ponytail")
          & ignorePaths skillIgnorePaths
          & checkInstalled (hasSkill "ponytail")
      packageSpec $
        ps (mkSkillPackage "git+https://github.com/vercel-labs/skills.git"){only = Just ["find-skills"]}
          & ignorePaths skillIgnorePaths
          & checkInstalled (hasSkill "find-skills" >> onlyHasSkills ["find-skills"])
      packageSpec $
        ps (mkSkillPackage "https://developers.cloudflare.com"){agents = ["claude-code"]}
          & ignorePaths skillIgnorePaths
          & checkInstalled (hasSkill "agents-sdk" >> hasSkill' ".claude" "agents-sdk")
      packageSpec $
        ps (mkSkillPackage "./test/fixtures/skills")
          & ignorePaths skillIgnorePaths
          & checkInstalled (hasSkill "local-test")
