module Mybox.ExtractorSpec where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Archive.Zip qualified as Zip
import Codec.Compression.BZip qualified as BZip
import Codec.Compression.GZip qualified as GZip
import Codec.Compression.Lzma qualified as LZMA
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text

import Mybox.Driver
import Mybox.Effects
import Mybox.Extractor
import Mybox.Package.Queue
import Mybox.Prelude
import Mybox.Spec.Utils
import Mybox.SpecBase
import Mybox.Tracker

-- | Every entry's contents are its own path.
temporaryZip :: Driver :> es => [Text] -> (Path Abs -> Eff es a) -> Eff es a
temporaryZip paths act = drvTempDir $ \archiveDir -> do
  let addEntry path =
        Zip.addEntryToArchive $ Zip.toEntry (Text.unpack path) 0 $ LBS.fromStrict $ Text.encodeUtf8 path
  let archive = foldr addEntry Zip.emptyArchive paths

  let archiveFile = archiveDir </> "archive.zip"
  drvWriteBinaryFile archiveFile $ Zip.fromArchive archive

  act archiveFile

extractFileNames :: (Anchor a, App es) => Path a -> Eff es (Set (Path Rel))
extractFileNames archive = do
  extractor <- getExtractor archive.text
  drvTempDir $ \dir -> do
    void $ extract (Auto "standalone") extractor archive dir
    files <- drvFind dir findOptions{onlyFiles = True}
    pure $ Set.map (pRelativeTo_ dir) files

temporaryArchive :: Driver :> es => Text -> LBS.ByteString -> (Path Abs -> Eff es a) -> Eff es a
temporaryArchive extension contents act = drvTempDir $ \tempDir -> do
  let archive = tempDir </> ("myfile." <> extension)
  drvWriteBinaryFile archive contents
  act archive

compress ::
  Driver :> es =>
  (LBS.ByteString -> LBS.ByteString) ->
  Text ->
  Text ->
  (Path Abs -> Eff es a) ->
  Eff es a
compress fn extension contents =
  temporaryArchive extension $ fn $ LBS.fromStrict $ Text.encodeUtf8 contents

tarball :: [(Text, Text)] -> LBS.ByteString
tarball entries = foldMap entry entries <> Tar.writeTrailer
 where
  entry (name, contents) =
    Tar.writeEntry
      $ Tar.fileEntry (requireRight $ Tar.toTarPath False $ Text.unpack name)
      $ LBS.fromStrict
      $ Text.encodeUtf8 contents

tarExtension :: Maybe Text -> Text
tarExtension Nothing = "tar"
tarExtension (Just ext) = "tar." <> ext

spec :: Spec
spec =
  withEff (nullTracker . runInstallQueue) $ do
    describe "Extractor" $ do
      for_ [(id, Nothing), (GZip.compress, Just "gz"), (LZMA.compress, Just "xz"), (BZip.compress, Just "bz2")] $
        \(compressAction, maybeExtension) -> do
          let extension = tarExtension maybeExtension
          it ("decompresses " <> Text.unpack extension) $
            temporaryArchive extension (compressAction $ tarball [("myfile.txt", "contents")]) $ \archive -> do
              extractor <- getExtractor archive.text
              drvTempDir $ \dest -> do
                void $ extract (Auto "standalone") extractor archive dest
                extracted <- drvReadFile $ dest </> "myfile.txt"
                extracted `shouldBe` "contents"
      describe "extract" $ do
        it "unzips removing common prefix" $ do
          temporaryZip ["foo/bar", "foo/baz"] $ \archive -> do
            extractFileNames archive >>= (`shouldBe` Set.fromList ["bar", "baz"])
        it "stops upon multiple elements" $ do
          temporaryZip ["bar", "baz"] $ \archive -> do
            extractFileNames archive >>= (`shouldBe` Set.fromList ["bar", "baz"])
        it "stops when the only element is not a directory" $ do
          temporaryZip ["foo/bar"] $ \archive -> do
            extractFileNames archive >>= (`shouldBe` Set.fromList ["bar"])
        it "raises an error with too much nesting" $ do
          temporaryZip [Text.intercalate "/" $ replicate 100 "foo"] $ \archive -> do
            extractFileNames archive `shouldThrow` errorCallContains ["Too many nested directories:", "/foo/"]
      describe "getExtractor" $ do
        it "guesses extractor from a link" $ do
          extractor <- getExtractor "http://example.com/test.tar.gz"
          show extractor `shouldBe` "tar -z"
        it "guesses extractor from a link redirect" $ do
          extractor <- getExtractor "https://telegram.org/dl/desktop/linux"
          show extractor `shouldBe` "tar -J"
        it "guesses standalone compression from a link" $ do
          extractor <- getExtractor "http://example.com/test.gz"
          show extractor `shouldBe` "gunzip"
      describe "standalone files" $ do
        it "copies an uncompressed file to the default filename" $
          drvTempFile $ \archive -> do
            drvWriteFile archive "contents"
            extractor <- getExtractor ("file://" <> archive.text)
            drvTempDir $ \dest -> do
              extract (Auto "binary") extractor archive dest >>= (`shouldBe` Just (dest </> "binary"))
              drvReadFile (dest </> "binary") >>= (`shouldBe` "contents")
      for_ [(compress GZip.compress, "gz"), (compress LZMA.compress, "xz"), (compress BZip.compress, "bz2")] $
        \(compressAction, extension) ->
          it ("decompresses " <> Text.unpack extension) $
            compressAction extension "contents" $ \archive -> do
              extractor <- getExtractor archive.text
              drvTempDir $ \dest -> do
                void $ extract (Auto "binary") extractor archive dest
                extracted <- drvReadFile (dest </> "binary")
                extracted `shouldBe` "contents"
      for_ [(id, Nothing), (GZip.compress, Just "gz"), (LZMA.compress, Just "xz"), (BZip.compress, Just "bz2")] $
        \(compressAction, maybeExtension) -> do
          let extension = tarExtension maybeExtension
          it ("extracts the only file out of " <> Text.unpack extension) $
            temporaryArchive extension (compressAction $ tarball [("myfile.txt", "contents")]) $ \archive -> do
              extractor <- getExtractor archive.text
              drvTempDir $ \dest -> do
                void $ extract (SingleFile "binary") extractor archive dest
                extracted <- drvReadFile (dest </> "binary")
                extracted `shouldBe` "contents"
      it "extracts the only file out of zip" $
        temporaryZip ["foo/bar"] $ \archive -> do
          extractor <- getExtractor archive.text
          drvTempDir $ \dest -> do
            void $ extract (SingleFile "binary") extractor archive dest
            extracted <- drvReadFile (dest </> "binary")
            extracted `shouldBe` "foo/bar"
      it "refuses to extract a tarball with multiple files" $ do
        let contents = tarball [("myfile.txt", "contents"), ("otherfile.txt", "other")]
        temporaryArchive "tar.gz" (GZip.compress contents) $ \archive -> do
          extractor <- getExtractor archive.text
          drvTempDir $ \dest ->
            extract (SingleFile "binary") extractor archive dest
              `shouldThrow` errorCallContains ["Expected a single file in", "myfile.txt, otherfile.txt"]
