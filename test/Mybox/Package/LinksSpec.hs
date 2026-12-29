module Mybox.Package.LinksSpec where

import Mybox.Driver
import Mybox.Filters
import Mybox.Package.Class
import Mybox.Package.Links
import Mybox.Package.Queue
import Mybox.Package.SpecBase
import Mybox.Prelude
import Mybox.SpecBase
import Mybox.Tracker

data Test = Test
  { modifyPkg :: LinksPackage -> LinksPackage
  , modifyCmd :: Args -> Args
  , baseDir :: forall es. Driver :> es => Eff es (Path Abs)
  , expectedFiles :: [Path Rel]
  , content :: Text
  }

baseLinks :: Test -> PackageSpecArgs -> PackageSpec LinksPackage
baseLinks test psa =
  ps (test.modifyPkg $ mkLinksPackage (mkPath "test/fixtures/links") $ mkPath psa.directory.basename)
    & checkInstalled
      ( do
          base <- baseDir test
          commandHasOutput
            (test.modifyCmd $ "cat" :| [(base </> psa.directory.basename <//> file).text | file <- test.expectedFiles])
            test.content
      )

-- | Like 'baseLinks', but also asserts the destinations are real files
-- (copies) rather than symlinks. The symlink check honours 'modifyCmd' so it
-- runs under sudo for root installs.
copyLinks :: Test -> PackageSpecArgs -> PackageSpec LinksPackage
copyLinks test psa =
  baseLinks test psa
    & checkInstalled
      ( do
          base <- baseDir test
          let dest file = base </> psa.directory.basename <//> file
          commandHasOutput
            (test.modifyCmd $ "cat" :| [(dest file).text | file <- test.expectedFiles])
            test.content
          for_ test.expectedFiles $ \file ->
            modifyDriver test.modifyCmd (drvIsSymlink $ dest file) >>= (`shouldBe` False)
      )

defTest :: Test
defTest =
  Test
    { modifyPkg = id
    , modifyCmd = id
    , baseDir = drvHome
    , expectedFiles = ["myfile", mkPath "deep/space/nine/ncc-1701.txt"]
    , content = "Linked file\nEnterprise"
    }

spec :: Spec
spec = do
  metaSpec
    @LinksPackage
    [ (Nothing, "{\"links\": \"test/test\", \"destination\": \"test\"}")
    , (Just "shallow links method", "{\"links\": \"test/test\", \"destination\": \"test\", \"method\": \"shallow\"}")
    , (Just "all fields", "{\"links\": \"test/test\", \"destination\": \"test\", \"dot\": true, \"method\": \"copy\", \"include\": [\"foo\"], \"root\": true}")
    , (Just "with name override", "{\"links\": \"test/test\", \"destination\": \"test\", \"name\": \"my-links\"}")
    ]
  describe "name generation"
    $ it "uses name override when provided"
    $ getName ((mkLinksPackage (mkPath "src") (mkPath "dest")){nameOverride = Just "my-links"})
      `shouldBe` "my-links"
  describe "remote version" $
    withEff (nullTracker . runInstallQueue) $ do
      it "changes when a copied file's contents change" $
        drvTempDir $ \srcDir -> do
          let file = srcDir </> "file.txt"
          drvWriteFile file "before"
          let pkg = (mkLinksPackage (pWiden srcDir) (mkPath "dest")){method = LinksMethodCopy}
          before' <- remoteVersions pkg
          drvWriteFile file "after"
          after' <- remoteVersions pkg
          after' `shouldSatisfy` (/= before')
      it "is stable when a linked file's contents change" $
        drvTempDir $ \srcDir -> do
          let file = srcDir </> "file.txt"
          drvWriteFile file "before"
          let pkg = mkLinksPackage (pWiden srcDir) (mkPath "dest")
          before' <- remoteVersions pkg
          drvWriteFile file "after"
          after' <- remoteVersions pkg
          after' `shouldBe` before'
  packageSpecGen "links" $ baseLinks defTest
  packageSpecGen "shallow links" $ baseLinks $ defTest{modifyPkg = \p -> p{method = LinksMethodShallowLinks}}
  packageSpecGen "copy links" $ copyLinks defTest{modifyPkg = \p -> p{method = LinksMethodCopy}}
  packageSpecGen "dot links"
    $ baseLinks
    $ defTest
      { modifyPkg = \p -> p{dot = True}
      , expectedFiles = [".myfile", mkPath ".deep/space/nine/ncc-1701.txt"]
      }
  packageSpecGen "only links"
    $ baseLinks
    $ defTest
      { modifyPkg = \p -> p{filters = mempty{includes = ["myfile"]}}
      , expectedFiles = ["myfile"]
      , content = "Linked file"
      }
  onlyIf "Root tests pollute real /root and require a virtual system" virtualSystem $ do
    packageSpecGen "root links"
      $ baseLinks
      $ defTest
        { modifyPkg = \p -> p{root = True}
        , modifyCmd = sudo
        , baseDir = drvHome_ "root"
        }
    packageSpecGen "copy root links"
      $ copyLinks
      $ defTest
        { modifyPkg = \p -> p{method = LinksMethodCopy, root = True}
        , modifyCmd = sudo
        , baseDir = drvHome_ "root"
        }
