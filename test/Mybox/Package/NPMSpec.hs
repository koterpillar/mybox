module Mybox.Package.NPMSpec where

import Data.Set qualified as Set

import Mybox.Aeson
import Mybox.Package.Class
import Mybox.Package.NPM.Internal
import Mybox.Package.Queue
import Mybox.Package.SpecBase
import Mybox.Prelude
import Mybox.Spec.Utils
import Mybox.SpecBase
import Mybox.Tracker

spec :: Spec
spec = do
  metaSpec
    @NPMPackage
    [(Nothing, "{\"npm\": \"test\"}")]
  describe "remote version" $ do
    withEff (nullTracker . runInstallQueue) $ do
      skipGenericLinux "Default installer is unavailable on generic Linux" $
        it "gets dated versions for an existing package" $ do
          let package = mkNPMPackage "express"
          versions <- remoteVersions package
          listToMaybe versions `shouldSatisfy` any (\v -> v.version >= "4.18.2" && isJust v.releasedAt)
          drop 1 versions `shouldSatisfy` any (isJust . (.releasedAt))
      it "fails for non-existent package" $ do
        let package = mkNPMPackage "xxxxxxxxxxxx"
        remoteVersions package `shouldThrow` anyException
  describe "npm view metadata" $ do
    it "keeps the selected version first and dates each version from its own metadata" $ do
      result <-
        jsonDecode @NPMView
          "npm view"
          "{\"version\":\"1.0.0\",\"versions\":[\"0.9.0\",\"1.0.0\",\"2.0.0-beta.1\"],\"time\":{\"1.0.0\":\"2025-09-16T07:08:09.123Z\",\"2.0.0-beta.1\":\"2025-09-17T07:08:09Z\",\"modified\":\"2025-10-01T00:00:00Z\"}}"
      result.versions
        `shouldBe` [ Version "1.0.0" (Just $ read "2025-09-16 07:08:09.123 UTC")
                   , Version "2.0.0-beta.1" (Just $ read "2025-09-17 07:08:09 UTC")
                   , mkVersion "0.9.0"
                   ]
    it "returns the version when its publication time is missing" $ do
      result <- jsonDecode @NPMView "npm view" "{\"version\":\"1.0.0\",\"time\":{\"modified\":\"2025-10-01T00:00:00Z\"}}"
      result.versions `shouldBe` [mkVersion "1.0.0"]
    it "accepts npm's single-field output when the time field is absent" $ do
      result <- jsonDecode @NPMView "npm view" "\"1.0.0\""
      result.versions `shouldBe` [mkVersion "1.0.0"]
  skipGenericLinux "Default installer is unavailable on generic Linux" $ do
    let npmPaths = [".npm" </> "_cacache", ".npm" </> "_logs", ".npm" </> "_update-notifier-last-checked"]
    packageSpec $
      ps (mkNPMPackage "express-generator")
        & checkInstalledCommandOutput
          ("express" :| ["--help"])
          "engine support"
        & ignorePaths npmPaths
    packageSpec $
      ps (mkNPMPackage "yarn-deduplicate")
        & checkInstalledCommandOutput
          ("yarn-deduplicate" :| ["--help"])
          "Usage: yarn-deduplicate"
        & ignorePaths npmPaths
    packageSpec $
      ps (mkNPMPackage "@kilocode/cli")
        & checkInstalledCommandOutput
          ("kilo" :| ["help"])
          "show token usage"
        & ignorePaths (npmPaths <> [".local" </> "share" </> "kilo", ".local" </> "state" </> "kilo"])
  describe "PackageJsonBin" $ do
    it "parses bin field" $ do
      let json = "{\"bin\": {\"foo\": \"bar\"}}"
      let resultE = jsonDecode "example" json
      resultE `shouldSatisfy` isRight
      let pkg = requireRight resultE
      pkg `shouldBe` PackageJsonBin (Right (Set.singleton "foo"))
    it "parses raw string" $ do
      let json = "{\"bin\": \"foo\"}"
      let resultE = jsonDecode "example" json
      resultE `shouldSatisfy` isRight
      let pkg = requireRight resultE
      pkg `shouldBe` PackageJsonBin (Left ())
    it "parses empty object" $ do
      let json = "{}"
      let resultE = jsonDecode "example" json
      resultE `shouldSatisfy` isRight
      let pkg = requireRight resultE
      pkg `shouldBe` PackageJsonBin (Right mempty)
  describe "binary naming" $ do
    let unscoped = mkNPMPackage "foo"
    let scoped = mkNPMPackage "@foo/bar"
    let singleBin = PackageJsonBin (Left ())
    let multiBin = PackageJsonBin (Right (Set.singleton "baz"))
    it "uses package name for non-scoped package when bin is raw string" $ do
      binariesFromPackageJson unscoped singleBin `shouldBe` Set.singleton "foo"
    it "uses package basename for scoped package when bin is raw string" $ do
      binariesFromPackageJson scoped singleBin `shouldBe` Set.singleton "bar"
    it "uses map keys when bin is object" $ do
      binariesFromPackageJson scoped multiBin `shouldBe` Set.singleton "baz"
