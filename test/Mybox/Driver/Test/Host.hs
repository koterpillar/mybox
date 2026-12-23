module Mybox.Driver.Test.Host (testHostDriver) where

import Data.Text qualified as Text

import Mybox.Driver.Class
import Mybox.Driver.IO
import Mybox.Driver.Ops
import Mybox.Driver.Test.Common
import Mybox.Platform
import Mybox.Prelude

getPath :: Driver :> es => Eff es [Path Abs]
getPath = fmap (maybe [] go) $ drvEnv "PATH"
 where
  go = map mkPath . Text.splitOn ":"

problematicPath :: Path Abs -> Bool
problematicPath p = Text.isSuffixOf "mise/shims" p.text -- mise config is not transplanted to the custom home directory and becomes untrusted

pathValue :: [Path Abs] -> Text
pathValue paths = Text.intercalate ":" $ map (.text) paths

testHostDriver :: (Concurrent :> es, IOE :> es) => DriverLockMap -> Eff (Driver : es) a -> Eff es a
testHostDriver driverLock act = localDriverWith driverLock $ do
  githubToken <- requireGithubToken
  originalHome <- drvHome
  originalPath <- getPath
  drvTempDir $ \home' -> do
    home <- drvRealPath home'
    let newLocalBin = home </> ".local" </> "bin"
    os <- drvOS
    let envOverrides =
          [ ("GITHUB_TOKEN", githubToken)
          , ("PATH", pathValue (newLocalBin : linuxBrewBin : filter (not . problematicPath) originalPath))
          , ("HOME", home.text)
          ]
    let linkToOriginalHome :: Driver :> es => Path Rel -> Eff es ()
        linkToOriginalHome path = do
          let op = originalHome <//> path
          let np = home <//> path
          drvMkdir op
          drvLink op np
    let linkedDirectories = case os of
          Linux _ -> [mkPath ".local/share/fonts", mkPath ".local/share/systemd/user"]
          MacOS -> [mkPath "Library/Fonts", mkPath "Library/LaunchAgents"]
    for_ linkedDirectories linkToOriginalHome
    -- `brew update` locks the whole run under a file descriptor lock, but
    -- `git fetch` it runs starts a `git maintenance` subprocess in background,
    -- which keeps the lock even after `brew update` completes.
    -- Thus a subsequent `brew update` fails with
    -- "Another `brew update` process is already running".
    -- Tests don't need `git maintenance` for their ephemeral environment, so
    -- we disable it.
    drvWriteFile (home </> ".gitconfig") "[maintenance]\nauto = false\n"
    modifyDriver (env envOverrides) act
