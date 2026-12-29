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
  install :: App es => a -> Eff es ()

  {-# MINIMAL (remoteVersions | remoteVersionSource), localVersion, install #-}

requireRemoteVersion :: (App es, Package a) => a -> Eff es Version
requireRemoteVersion pkg =
  runConduit (remoteVersionSource pkg .| headC) >>= \case
    Just version -> pure version
    Nothing -> terror $ "No remote version for " <> getName pkg

isInstalled :: (App es, Package a) => a -> Eff es Bool
isInstalled pkg = do
  lh <- localHash pkg
  if lh /= pkgHash pkg
    then pure False
    else do
      lv <- localVersion pkg
      case lv of
        Nothing -> pure False
        Just lv' -> do
          rv <- requireRemoteVersion pkg
          pure $ lv' == rv.version

ensureInstalled :: (App es, Package a) => a -> Eff es ()
ensureInstalled pkg = trkTry pkg $
  flip withException (displayBanner . bannerFailed (getName pkg)) $ do
    installed <- displayBannerWhile (bannerChecking $ getName pkg) $ isInstalled pkg
    if installed
      then do
        displayBanner $ bannerUnchanged $ getName pkg
        trkSkip pkg
      else do
        displayBannerWhile (bannerInstalling $ getName pkg) $ do
          install pkg
          writeHash pkg
        displayBanner $ bannerModified $ getName pkg
