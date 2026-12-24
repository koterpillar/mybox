module Mybox.Extractor (
  Extractor,
  ExtractionMode (..),
  getExtractor,
  extract,
) where

import Data.Set qualified as Set
import Data.Text qualified as Text

import Mybox.Driver
import Mybox.Effects
import Mybox.Package.Queue
import Mybox.Package.System
import Mybox.Path
import Mybox.Prelude

type Unpack = forall es a. (Anchor a, App es) => Path a -> Path Abs -> Eff es ()

data Extractor
  = ArchiveExtractor Text Unpack
  | FileExtractor Text Unpack

instance Show Extractor where
  show (ArchiveExtractor description _) = Text.unpack description
  show (FileExtractor description _) = Text.unpack description

-- | Automatically extract archives or use the given filename for standalone
-- files. SingleFile also renames the sole file inside an archive.
data ExtractionMode = Auto Text | SingleFile Text

findContents :: Driver :> es => Path Abs -> Int -> Eff es (Path Abs, Set (Path Rel))
findContents sourceDir maxDepth = do
  if maxDepth < 0
    then terror $ "Too many nested directories: " <> sourceDir.text
    else do
      contents <- drvFind sourceDir (findOptions{maxDepth = Just 1})
      case Set.toList contents of
        [element] -> do
          isDir <- drvIsDir element
          if isDir
            then findContents element (pred maxDepth)
            else pure (sourceDir, Set.map (pRelativeTo_ sourceDir) contents)
        _ -> pure (sourceDir, Set.map (pRelativeTo_ sourceDir) contents)

withContents ::
  (Anchor a, App es) =>
  Unpack ->
  Path a ->
  (Path Abs -> Set (Path Rel) -> Eff es b) ->
  Eff es b
withContents unpack archive act = drvTempDir $ \tmpdir -> do
  unpack archive tmpdir
  (contentsDir, contents) <- findContents tmpdir 10
  act contentsDir contents

-- | Return the output path when extracting to a single named file.
extract :: (Anchor a, App es) => ExtractionMode -> Extractor -> Path a -> Path Abs -> Eff es (Maybe (Path Abs))
extract mode extractor archive directory = case extractor of
  ArchiveExtractor _ unpack ->
    withContents unpack archive $ \contentsDir contents ->
      case mode of
        Auto _ -> do
          for_ contents $ \element ->
            drvCopy (contentsDir <//> element) (directory <//> element)
          pure Nothing
        SingleFile _ ->
          case Set.toList contents of
            [element] -> writeFileTo (drvCopy $ contentsDir <//> element)
            elements ->
              terror $
                "Expected a single file in "
                  <> archive.text
                  <> ", got: "
                  <> Text.intercalate ", " (map (.text) elements)
  FileExtractor _ unpack -> writeFileTo (unpack archive)
 where
  filename = case mode of
    Auto fallback -> fallback
    SingleFile name -> name
  writeFileTo write = do
    drvMkdir directory
    let target = directory </> filename
    write target
    pure (Just target)

tar_ :: Maybe Text -> (forall es. App es => Eff es ()) -> Extractor
tar_ option ensure = ArchiveExtractor (Text.unwords $ "tar" : toList option) $ \archive targetDirectory -> do
  ensure
  tarCmd <- drvFindExecutable ["gtar", "tar"]
  drvRun $ tarCmd.text :| ["--extract", "--directory", targetDirectory.text] ++ toList option ++ ["--file", archive.text]

tar :: Extractor
tar = tar_ Nothing (pure ())

tarGz :: Extractor
tarGz = tar_ (Just "-z") (pure ())

tarBz2 :: Extractor
tarBz2 = tar_ (Just "-j") ensureBunzip2

tarXz :: Extractor
tarXz = tar_ (Just "-J") ensureXz

unzipE :: Extractor
unzipE = ArchiveExtractor "unzip" $ \archive targetDirectory -> do
  unlessExecutableExists "unzip" $ queueInstall (mkSystemPackage "unzip")
  drvRun $ "unzip" :| ["-o", "-qq", archive.text, "-d", targetDirectory.text]

guessExtractor :: Text -> Maybe Extractor
guessExtractor url
  | hasSuffix ".tar" = Just tar
  | hasSuffix ".tar.gz" || hasSuffix ".tgz" = Just tarGz
  | hasSuffix ".tar.bz2" = Just tarBz2
  | hasSuffix ".tar.xz" || hasSuffix ".txz" = Just tarXz
  | hasSuffix ".zip" = Just unzipE
  | hasSuffix ".gz" = Just gunzip
  | hasSuffix ".xz" = Just xz
  | hasSuffix ".bz2" = Just bunzip2
  | otherwise = Nothing
 where
  hasSuffix suffix = Text.isSuffixOf suffix url

getExtractor :: Driver :> es => Text -> Eff es Extractor
getExtractor url =
  guessExtractor url
    `fromMaybeOrM` (guessExtractor <$> drvRedirectLocation url)
    `fromMaybeOrMM` pure (FileExtractor "copy" drvCopy)

pipeCommand :: (Anchor a1, Anchor a2, App es) => Text -> Path a1 -> Path a2 -> Eff es ()
pipeCommand command archive target = do
  drvRun $ shellRaw $ command <> " < " <> shellQuote archive.text <> " > " <> shellQuote target.text

gunzip :: Extractor
gunzip = FileExtractor "gunzip" $ pipeCommand "gunzip"

ensureXz :: App es => Eff es ()
ensureXz = unlessExecutableExists "xzcat" $ do
  prerequisite <- flip fmap drvOS $ \case
    Linux Fedora -> "xz"
    Linux (Debian _) -> "xz-utils"
    Linux (Generic d) -> terror $ "Cannot install xz on generic Linux: " <> d
    MacOS -> "xz"
  queueInstall $ mkSystemPackage prerequisite

xz :: Extractor
xz = FileExtractor "xz" $ \archive target -> do
  ensureXz
  pipeCommand "xzcat" archive target

ensureBunzip2 :: App es => Eff es ()
ensureBunzip2 = unlessExecutableExists "bunzip2" $ do
  prerequisite <- flip fmap drvOS $ \case
    Linux Fedora -> Just "bzip2"
    Linux (Debian _) -> Just "bzip2"
    Linux (Generic d) -> terror $ "Cannot install bzip2 on generic Linux: " <> d
    MacOS -> Nothing
  forM_ prerequisite $ queueInstall . mkSystemPackage

bunzip2 :: Extractor
bunzip2 = FileExtractor "bunzip2" $ \archive target -> do
  ensureBunzip2
  pipeCommand "bunzip2" archive target
