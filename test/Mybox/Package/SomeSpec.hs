module Mybox.Package.SomeSpec where

import Mybox.Aeson
import Mybox.Package.AgentSettings
import Mybox.Package.AgentSettings.Types
import Mybox.Package.Archive
import Mybox.Package.BrewRepo
import Mybox.Package.Class
import Mybox.Package.Clone
import Mybox.Package.Daemon
import Mybox.Package.Forge
import Mybox.Package.Links
import Mybox.Package.NPM
import Mybox.Package.Python
import Mybox.Package.Skill
import Mybox.Package.Some
import Mybox.Package.System
import Mybox.Package.URL
import Mybox.Package.YumRepo
import Mybox.Prelude
import Mybox.Spec.Utils
import Mybox.SpecBase

spec :: Spec
spec = do
  describe "FromJSON" $ do
    let roundtrip :: Package a => a -> Spec
        roundtrip pkg = it ("parses " <> show pkg <> " from JSON") $ do
          let pkgJson = jsonEncode pkg
          let some = jsonDecode @SomePackage "SomePackage" pkgJson
          some `shouldSatisfy` isRight
          some' <- either (error . show) pure some
          getName some' `shouldBe` getName pkg
          show some' `shouldBe` ("SomePackage " <> show pkg)
          let someJson = jsonEncode some'
          someJson `shouldBe` pkgJson
    let command = requireRight $ mkCommandRule Exact "make test"
    roundtrip $ (mkAgentSettingsPackage "tools" $ Claude :| []){settings = AgentSettings [] [] [command]}
    roundtrip $ mkBrewRepo "test/test"
    roundtrip $ mkClonePackage "ghc/ghc" $ mkPath "ghc"
    roundtrip $ mkDaemonPackage $ "test-daemon" :| []
    roundtrip $ mkLinksPackage (mkPath "src") (mkPath "dest")
    roundtrip $ mkNPMPackage "express"
    roundtrip $ mkPythonPackage "example"
    roundtrip $ mkForgePackage "test/repo"
    roundtrip $ (mkForgePackage "test/repo"){Mybox.Package.Forge.archive = emptyArchiveFields{raw = Just "raw"}}
    roundtrip $ mkSkillPackage "test/test"
    roundtrip $ (mkSkillPackage "https://example.com/skills"){only = Just ["test"]}
    roundtrip $ mkSystemPackage "ghc"
    roundtrip $ (mkSystemPackage "com.example.Test"){installer = Just Flatpak}
    roundtrip $ (mkSystemPackage "example"){installer = Just Brew}
    roundtrip $ mkURLPackage "https://example.com/package.tar.gz"
    roundtrip $ mkYumRepo "test" "https://example.com/repo"

  it "rejects boolean raw values on release and URL packages"
    $ for_
      [ "{\"repo\":\"test/repo\",\"raw\":true}"
      , "{\"url\":\"https://example.com/test\",\"raw\":true}"
      , "{\"repo\":\"test/repo\",\"raw\":false}"
      , "{\"url\":\"https://example.com/test\",\"raw\":false}"
      ]
    $ \config ->
      case eitherDecodeStrictText @SomePackage config of
        Left err -> err `shouldContain` "expected String, but encountered Boolean"
        Right pkg -> expectationFailure ("Accepted invalid config for " <> show pkg)

  describe "Eq" $ do
    it "packages with different types are not equal" $ do
      let pkg1 = mkSomePackage $ mkSystemPackage "test"
      let pkg2 = mkSomePackage $ mkBrewRepo "test/test"
      pkg1 `shouldSatisfy` (/= pkg2)

    it "packages of same type with different parameters are not equal" $ do
      let pkg1 = mkSomePackage $ mkSystemPackage "ghc"
      let pkg2 = mkSomePackage $ mkSystemPackage "cabal"
      pkg1 `shouldSatisfy` (/= pkg2)

    it "identical packages are equal" $ do
      let pkg1 = mkSomePackage $ mkSystemPackage "ghc"
      let pkg2 = mkSomePackage $ mkSystemPackage "ghc"
      pkg1 `shouldBe` pkg2

  describe "withoutName" $ do
    let ghc = (mkSystemPackage "ghc"){autoUpdates = False}
    it "returns Nothing for packages fully determined by name" $ do
      let pkg = mkSomePackage ghc
      splitName pkg `shouldBe` ("ghc", Nothing)

    it "returns Just package with empty name for packages not fully determined by name" $ do
      let pkg = mkSomePackage $ ghc{installer = Just Flatpak}
      let (name, rest) = splitName pkg
      name `shouldBe` "ghc"
      rest `shouldSatisfy` isJust
      let pkgWithoutName = fromJust rest
      getName pkgWithoutName `shouldBe` ""
