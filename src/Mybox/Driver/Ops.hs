module Mybox.Driver.Ops where

import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum)
import Data.List (intercalate)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time.Format
import Data.Version (showVersion)

import Mybox.Driver.Class
import Mybox.Platform
import Mybox.Prelude
import Mybox.Utils
import Mybox.Version
import Paths_mybox qualified as Paths

data TestOp = IsExecutable | IsDirectory | IsSymlink | IsFile

drvTest :: (Anchor a, Driver :> es) => TestOp -> Path a -> Eff es Bool
drvTest op path = do
  let opStr = case op of
        IsExecutable -> "-x"
        IsDirectory -> "-d"
        IsSymlink -> "-L"
        IsFile -> "-f"
  code <- drvRunOk $ "test" :| [opStr, path.text]
  pure (code == ExitSuccess)

drvIsExecutable :: (Anchor a, Driver :> es) => Path a -> Eff es Bool
drvIsExecutable = drvTest IsExecutable

drvIsFile :: (Anchor a, Driver :> es) => Path a -> Eff es Bool
drvIsFile = drvTest IsFile

-- | Check if a path is a directory.
drvIsDir :: (Anchor a, Driver :> es) => Path a -> Eff es Bool
drvIsDir = drvTest IsDirectory

-- | Check if a path is a symbolic link.
drvIsSymlink :: (Anchor a, Driver :> es) => Path a -> Eff es Bool
drvIsSymlink = drvTest IsSymlink

-- | Get the absolute path of an executable in PATH.
drvExecutablePath :: Driver :> es => Text -> Eff es (Maybe (Path Abs))
drvExecutablePath exe = do
  result <- drvRunOutputExit $ shell $ "command" :| ["-v", exe]
  pure $
    if result.exit == ExitSuccess
      then Just $ mkPath result.output
      else Nothing

-- | Check if an executable exists in PATH.
drvExecutableExists :: Driver :> es => Text -> Eff es Bool
drvExecutableExists exe = isJust <$> drvExecutablePath exe

-- | Perform an action unless an executable exists in PATH.
unlessExecutableExists :: Driver :> es => Text -> Eff es () -> Eff es ()
unlessExecutableExists command act = drvExecutableExists command >>= (`unless` act)

-- | Find the first executable in PATH from a list of candidates.
drvFindExecutable :: Driver :> es => [Text] -> Eff es (Path Abs)
drvFindExecutable candidates = go candidates
 where
  go [] = terror $ "Neither of " <> Text.intercalate ", " candidates <> " found in PATH."
  go (exe : executables) = do
    result <- drvExecutablePath exe
    case result of
      Just path -> pure path
      Nothing -> go executables

-- | Get the current username.
drvUsername :: Driver :> es => Eff es Text
drvUsername = drvRunOutput $ "whoami" :| []

-- | Get the current working directory.
drvCurrentDir :: Driver :> es => Eff es (Path Abs)
drvCurrentDir = mkPath <$> drvRunOutput ("pwd" :| [])

-- | Get the home directory for the user.
drvHome :: Driver :> es => Eff es (Path Abs)
drvHome = drvHome_ ""

drvHome_ :: Driver :> es => Text -> Eff es (Path Abs)
drvHome_ user = fmap mkPath $ drvRunOutput $ shell $ "eval" :| ["echo", "~" <> user]

-- | Get the local directory for the user.
drvLocal :: Driver :> es => Bool -> Eff es (Path Abs)
drvLocal root =
  if root
    then pure $ pRoot </> "usr" </> "local"
    else fmap (</> ".local") drvHome

drvMyboxState :: Driver :> es => Eff es (Path Abs)
drvMyboxState = flip fmap (drvLocal False) $ \l -> l </> "share" </> "mybox"

drvMyboxPackages :: Driver :> es => Bool -> Eff es (Path Abs)
drvMyboxPackages root = flip fmap (drvLocal root) $ \l -> l </> "share" </> "mybox" </> "packages"

-- Location for a binary
drvLocalBin :: Driver :> es => Bool -> Text -> Eff es (Path Abs)
drvLocalBin root executable = flip fmap (drvLocal root) $ \l -> l </> "bin" </> executable

-- | Remove a file or directory.
drvRm :: (Anchor a, Driver :> es) => Path a -> Eff es ()
drvRm path = drvRun $ "rm" :| ["-r", "-f", path.text]

-- | Create directories recursively.
drvMkdir :: (Anchor a, Driver :> es) => Path a -> Eff es ()
drvMkdir path = unlessM (drvIsSymlink path) $ drvRun $ "mkdir" :| ["-p", path.text]

-- | Create a symbolic link from source to target.
drvLink :: (Anchor a1, Anchor a2, Driver :> es) => Path a1 -> Path a2 -> Eff es ()
drvLink source target = do
  drvMkdir target.dirname
  drvRm target
  drvRun $ "ln" :| ["-s", "-f", source.text, target.text]

-- | Copy a file or directory recursively
drvCopy :: (Anchor a1, Anchor a2, Driver :> es) => Path a1 -> Path a2 -> Eff es ()
drvCopy source target = do
  drvMkdir target.dirname
  drvRm target
  drvRun $ "cp" :| ["-R", "-f", source.text, target.text]

drvRealPath :: (Anchor a, Driver :> es) => Path a -> Eff es (Path Abs)
drvRealPath path = mkPath <$> drvRunOutput ("realpath" :| [path.text])

drvTemp_ :: Driver :> es => Bool -> Eff es (Path Abs)
drvTemp_ isDirectory = fmap mkPath $ drvRunOutput $ "mktemp" :| ["-d" | isDirectory]

drvTempFile :: Driver :> es => (Path Abs -> Eff es a) -> Eff es a
drvTempFile = bracket (drvTemp_ False) drvRm

drvTempDir :: Driver :> es => (Path Abs -> Eff es a) -> Eff es a
drvTempDir = bracket (drvTemp_ True) drvRm

drvReadFile :: (Anchor a, Driver :> es) => Path a -> Eff es Text
drvReadFile path = drvRunOutput $ "cat" :| [path.text]

drvReadBinaryFile :: (Anchor a, Driver :> es) => Path a -> Eff es ByteString
drvReadBinaryFile path = drvRunOutputBinary $ "cat" :| [path.text]

drvWriteFile :: (Anchor a, Driver :> es) => Path a -> Text -> Eff es ()
drvWriteFile path content = do
  drvMkdir path.dirname
  drvRm path
  drvRun $ shellRaw $ "echo " <> shellQuote content <> " > " <> shellQuote path.text

drvWriteBinaryFile :: (Anchor a, Driver :> es) => Path a -> LBS.ByteString -> Eff es ()
drvWriteBinaryFile path content = do
  drvMkdir path.dirname
  drvRm path
  let base64 = Text.decodeUtf8 $ Base64.encode $ LBS.toStrict content
  drvRun $ shellRaw $ "echo " <> shellQuote base64 <> " | base64 -d > " <> shellQuote path.text

-- | Create a missing file or update an existing one if its contents change.
drvModifyBinaryFile :: (Anchor a, Driver :> es) => Path a -> (Maybe ByteString -> ByteString) -> Eff es ()
drvModifyBinaryFile path modify = do
  original <- ifM (drvIsFile path) (Just <$> drvReadBinaryFile path) (pure Nothing)
  let updated = modify original
  unless (Just updated == original) $ drvWriteBinaryFile path (LBS.fromStrict updated)

drvMakeExecutable :: (Anchor a, Driver :> es) => Path a -> Eff es ()
drvMakeExecutable path = drvRun $ "chmod" :| ["+x", path.text]

data FindOptions = FindOptions
  { maxDepth :: Maybe Int
  , onlyFiles :: Bool
  , names :: Maybe [Text]
  }

findOptions :: FindOptions
findOptions = FindOptions{maxDepth = Nothing, onlyFiles = False, names = Nothing}

drvFind :: (Anchor a, Driver :> es) => Path a -> FindOptions -> Eff es (Set (Path a))
drvFind path fo = do
  let maybeArg :: Text -> Maybe [Text] -> [Text]
      maybeArg _ Nothing = []
      maybeArg arg (Just [v]) = [arg, v]
      maybeArg arg (Just vs) = ["("] <> intercalate ["-o"] [[arg, v] | v <- vs] <> [")"]
      isNul = (== '\0')
      args =
        [path.text, "-mindepth", "1"]
          ++ maybeArg "-maxdepth" (pure . Text.pack . show <$> fo.maxDepth)
          ++ maybeArg "-name" fo.names
          ++ maybeArg
            "-type"
            ( if fo.onlyFiles
                then Just ["f", "l"]
                else Nothing
            )
          ++ ["-print0"]
  o <- drvRunOutput $ "find" :| args
  if Text.null o
    then pure Set.empty
    else do
      let names = Text.split isNul $ Text.dropWhileEnd isNul o
      pure $ Set.fromList $ map mkPath names

drvEnv :: Driver :> es => Text -> Eff es (Maybe Text)
drvEnv name = do
  result <- drvRunOutputExit $ shellRaw $ "echo $" <> name
  pure $
    if result.exit == ExitSuccess && not (Text.null result.output)
      then Just result.output
      else Nothing

drvGithubToken :: Driver :> es => Eff es (Maybe Text)
drvGithubToken = drvEnv "GITHUB_TOKEN" `orMaybeM` (getGhAuth <$> drvRunOutputExit ("gh" :| ["auth", "token"]))
 where
  getGhAuth result
    | result.exit == ExitSuccess && not (Text.null result.output) = Just result.output
    | otherwise = Nothing

drvUrlEtag :: Driver :> es => Text -> Eff es Text
drvUrlEtag = drvUrlProperty "%header{etag}"

drvHttpGet :: Driver :> es => Text -> Eff es Text
drvHttpGet url =
  drvHttpGetStatus url >>= \case
    (200, result) -> pure result
    (status, err) -> terror $ "HTTP URL " <> url <> " returned " <> Text.pack (show status) <> ": " <> err

drvHttpGetStatus :: Driver :> es => Text -> Eff es (Int, Text)
drvHttpGetStatus = drvHttpGetStatusArgs []

drvHttpGetStatusArgs :: Driver :> es => [Text] -> Text -> Eff es (Int, Text)
drvHttpGetStatusArgs args url = do
  fullResult <- drvRunOutput $ curlNoFail ("--write-out" : "\n%{http_code}" : args) url
  let (result, status) = Text.breakOnEnd "\n" fullResult
  pure (read $ Text.unpack status, Text.dropEnd 1 result)

drvTempDownload :: Driver :> es => Text -> (Path Abs -> Eff es a) -> Eff es a
drvTempDownload url act = drvTempFile $ \path -> do
  drvRun $ curl ["-o", path.text] url
  act path

-- | Move a file to a temporary directory under a given name, for tools that
-- check file extensions.
drvTempRename :: Driver :> es => Text -> Path Abs -> (Path Abs -> Eff es a) -> Eff es a
drvTempRename name file act = drvTempDir $ \dir -> do
  let target = dir </> name
  drvRun $ "mv" :| [file.text, target.text]
  act target

drvRedirectLocation :: Driver :> es => Text -> Eff es Text
drvRedirectLocation = drvUrlProperty "%{url_effective}"

drvUrlProperty :: Driver :> es => Text -> Text -> Eff es Text
drvUrlProperty property url = fromMaybe "" . listToMaybe <$> drvUrlProperties [property] url

-- | Read single-line curl write-out properties in order, preserving empty values.
drvUrlProperties :: Driver :> es => [Text] -> Text -> Eff es [Text]
drvUrlProperties [] _ = pure []
drvUrlProperties properties url =
  map Text.strip . Text.splitOn "\n" . Text.decodeUtf8
    <$> drvRunOutputBinary (curl ["--head", "-o", "/dev/null", "--write-out", Text.intercalate "\n" properties] url)

drvUrlVersion :: Driver :> es => Text -> Eff es (Maybe Version)
drvUrlVersion url =
  drvUrlProperties ["%header{etag}", "%header{last-modified}"] url >>= \case
    [etag, lastModified] -> do
      let version = if Text.null etag then lastModified else etag
          releasedAt = parseTimeM True defaultTimeLocale rfc822DateFormat $ Text.unpack lastModified
      pure $ Version{version, releasedAt} <$ guard (not $ Text.null version)
    _ -> terror $ "Unexpected URL version response for " <> url

drvRepoBranchVersion ::
  Driver :> es =>
  -- | Repository
  Text ->
  -- | Branch
  Maybe Text ->
  Eff es (Maybe Version)
drvRepoBranchVersion repo_ branch_ = do
  let repo = stripPrefix_ "git+" repo_
  let branch = fromMaybe "HEAD" branch_
  output <- drvRunOutput $ "git" :| ["ls-remote", repo, branch]
  case Text.words output of
    [] -> pure Nothing
    [ref, _] -> pure $ Just $ mkVersion ref
    _ -> terror $ "Failed to parse git ls-remote output: " <> output

drvArchitecture :: Driver :> es => Eff es Architecture
drvArchitecture = drvRunOutput ("uname" :| ["-m"]) >>= either throwString pure . parseArchitecture

pOSRelease :: Path Abs
pOSRelease = pRoot </> "etc" </> "os-release"

drvOS :: Driver :> es => Eff es OS
drvOS = do
  osStr <- drvRunOutput ("uname" :| [])
  case osStr of
    "Linux" -> do
      distributionStr <- parseOsRelease <$> drvReadFile pOSRelease
      pure $ Linux $ case distributionStr of
        "debian" -> Debian "debian"
        "ubuntu" -> Debian "ubuntu"
        "fedora" -> Fedora
        _ -> Generic distributionStr
     where
      parseOsRelease :: Text -> Text
      parseOsRelease contents = fromMaybe (terror "Failed to parse /etc/os-release") $ listToMaybe $ do
        line <- Text.lines contents
        [k, v] <- pure $ Text.splitOn "=" line
        guard (k == "ID")
        pure $
          if Text.isPrefixOf "\"" v && Text.isSuffixOf "\"" v
            then Text.drop 1 $ Text.dropEnd 1 v
            else v
    "Darwin" -> pure MacOS
    _ -> terror $ "Unsupported OS: " <> osStr

drvHostname :: Driver :> es => Eff es Text
drvHostname = drvRunOutput $ "uname" :| ["-n"]

shellRaw :: Text -> Args
shellRaw args = "/bin/sh" :| ["-c", args]

shell :: Args -> Args
shell = shellRaw . shellJoin

shellJoin :: (Foldable f, Functor f) => f Text -> Text
shellJoin = Text.unwords . toList . fmap shellQuote

shellQuote :: Text -> Text
shellQuote t
  | Text.all safe t && not (Text.null t) = t
  | otherwise = q <> Text.intercalate "'\"'\"'" (Text.splitOn q t) <> q
 where
  q = "'"
  safe c = isAlphaNum c || elem c ['_', '-', '/', '.']

-- Markers after which a secret value follows in a rendered command line.
-- shortcut: the list is manual, add a marker when a new secret enters command arguments
secretMarkers :: [Text]
secretMarkers = ["GITHUB_TOKEN=", "Authorization: token "]

-- | Mask secret values, like the GitHub token, in a command line before it is
-- shown to the user. The value after a marker is masked up to the next space or
-- closing quote.
maskSecrets :: Text -> Text
maskSecrets text = foldl' maskMarker text secretMarkers
 where
  maskMarker t marker =
    case Text.breakOn marker t of
      (before, rest)
        | Just afterMarker <- Text.stripPrefix marker rest ->
            let (_, afterValue) = Text.break isArgEnd afterMarker
             in before <> marker <> "***" <> maskSecrets afterValue
        | otherwise -> t
  isArgEnd c = c == ' ' || c == '\''

mkSudo :: Driver :> es => Eff es (Args -> Args)
mkSudo = do
  isRoot <- (== "0") <$> drvRunOutput ("id" :| ["-u"])
  pure $ if isRoot then id else sudo

sudo :: Args -> Args
sudo args = "sudo" :| toList args

curl :: [Text] -> Text -> Args
curl args url = curlNoFail ("--fail" : args) url

curlNoFail :: [Text] -> Text -> Args
curlNoFail args url =
  "curl"
    :| [ "--silent"
       , "--show-error"
       , "--location"
       , "--retry"
       , "2"
       , "--user-agent"
       , curlUserAgent
       ]
    <> args
    <> [url]

curlUserAgent :: Text
curlUserAgent = "mybox/" <> Text.pack (showVersion Paths.version)

env :: [(Text, Text)] -> Args -> Args
env vars args = "env" :| map mkVar vars ++ toList args
 where
  mkVar (k, v) = k <> "=" <> v

-- | A hash of the names of files relative to a root directory and, optionally,
-- of their contents.
drvHashFiles :: Driver :> es => Bool -> Path Abs -> [Path Abs] -> Eff es Text
drvHashFiles withContents root files = do
  entries <- for files $ \f -> do
    chash <- if withContents then sha256 <$> drvReadBinaryFile f else pure ""
    pure $ (pRelativeTo_ root f).text <> "\0" <> chash
  pure $ sha256 $ Text.encodeUtf8 $ Text.unlines entries
