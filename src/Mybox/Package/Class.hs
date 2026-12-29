module Mybox.Package.Class (
  Package (..),
  Version (..),
  mkVersion,
  requireRemoteVersion,
  PackageName (..),
  getName,
  withoutName,
  genericSplitName,
  genericSplitName',
  pathname,
  isInstalled,
  ensureInstalled,
) where

import Conduit

import Mybox.Aeson
import Mybox.Display
import Mybox.Effects
import Mybox.Package.Hash
import Mybox.Package.Name
import Mybox.Prelude
import Mybox.Tracker
import Mybox.Version

class
  (FromJSON a, PackageName a, Show a, ToJSON a) =>
  Package a
  where
  -- | Candidate versions, with the default install choice first.
  remoteVersions :: App es => a -> Eff es [Version]
  remoteVersions pkg = runConduit $ remoteVersionSource pkg .| sinkList

  -- | Candidates in the same order, with lookups deferred where possible.
  remoteVersionSource :: App es => a -> ConduitT () Version (Eff es) ()
  remoteVersionSource pkg = lift (remoteVersions pkg) >>= yieldMany

  localVersion :: App es => a -> Eff es (Maybe Text)
  install :: App es => a -> Version -> Eff es ()

  {-# MINIMAL (remoteVersions | remoteVersionSource), localVersion, install #-}

requireRemoteVersion :: (App es, Package a) => a -> Eff es Version
requireRemoteVersion pkg =
  runConduit (remoteVersionSource pkg .| headC) >>= \case
    Just version -> pure version
    Nothing -> terror $ "No remote version for " <> getName pkg

isInstalled :: (App es, Package a) => a -> Eff es Bool
isInstalled = fmap fst . checkVersion

-- | Return whether the local installation matches the current package
-- definition and the first remote version, along with that version.
checkVersion :: (App es, Package a) => a -> Eff es (Bool, Version)
checkVersion pkg =
  liftA2
    (\local remote -> (local == Just remote.version, remote))
    (checkedLocalVersion pkg)
    (requireRemoteVersion pkg)

checkedLocalVersion :: (App es, Package a) => a -> Eff es (Maybe Text)
checkedLocalVersion pkg = do
  lh <- localHash pkg
  if lh == pkgHash pkg then localVersion pkg else pure Nothing

ensureInstalled :: (App es, Package a) => a -> Eff es ()
ensureInstalled pkg = trkTry pkg $
  flip withException (displayBanner . bannerFailed (getName pkg)) $ do
    (installed, selected) <- displayBannerWhile (bannerChecking $ getName pkg) $ checkVersion pkg
    if installed
      then do
        displayBanner $ bannerUnchanged $ getName pkg
        trkSkip pkg
      else do
        displayBannerWhile (bannerInstalling $ getName pkg) $ do
          install pkg selected
          writeHash pkg
        displayBanner $ bannerModified $ getName pkg
