module Mybox.Package.Skill.Internal where

import Data.Set qualified as Set
import Data.Text qualified as Text

import Mybox.Aeson
import Mybox.Driver
import Mybox.Effects
import Mybox.JSONCodec
import Mybox.Package.Class
import Mybox.Package.ManualVersion
import Mybox.Package.NPM
import Mybox.Package.Queue
import Mybox.Package.System
import Mybox.Prelude
import Mybox.Tracker
import Mybox.Utils

-- | Agent skills installed with the @skills@ CLI.
data SkillPackage = SkillPackage
  { source :: Text
  -- ^ A GitHub shortcut (@owner/repo@), a @git+@ prefixed Git URL, a base
  -- URL publishing @.well-known/skills/index.json@, or a local directory.
  -- A local path starts with @/@, @./@, or @../@. Relative paths resolve
  -- against the current directory.
  , only :: Maybe [Text]
  -- ^ Skills to install, empty for all the source provides
  , agents :: [Text]
  -- ^ Agents to install the skills for, in addition to the universal
  -- directory.
  }
  deriving (Eq, Generic, Show)
  deriving (FromJSON, ToJSON) via ViaJSONCodec SkillPackage

mkSkillPackage :: Text -> SkillPackage
mkSkillPackage source = SkillPackage{source, only = Nothing, agents = []}

instance PackageName SkillPackage where
  splitName = genericSplitName' @'["skills"] @'["source"]

instance JSONCodec SkillPackage where
  jsonCodec =
    jsonCodecObject "SkillPackage" $
      field @"source" "skill" "owner/repo on GitHub, or a URL publishing .well-known/skills/index.json"
        :* fieldOptional @"only" "only" "Skills to install from the source; all of them by default"
        :* fieldDefault @"agents" "agents" "Agents to install the skills for, besides the universal directory"
        :* Nil

prerequisites :: App es => SkillPackage -> Eff es ()
prerequisites p = do
  queueInstall $ mkNPMPackage "skills"
  when (isJust (skillGitRepo p.source)) ensureGit

-- | A local directory is written as a path starting with @/@, @./@ or @../@.
isLocalSource :: Text -> Bool
isLocalSource s = any (`Text.isPrefixOf` s) ["/", "./", "../"]

skillGitRepo :: Text -> Maybe Text
skillGitRepo s
  | isLocalSource s = Nothing
  | Just url <- Text.stripPrefix "git+" s = Just url
  | isGithubShortcut s = Just (normalizeGitRepoUrl s)
  | otherwise = Nothing

localSourcePath :: Driver :> es => SkillPackage -> Eff es (Path Abs)
localSourcePath p = drvRealPath (mkPath p.source :: Path AnyAnchor)

-- | A version reflecting the contents of a local source, except @.git@.
skillLocalVersion :: Driver :> es => SkillPackage -> Eff es Text
skillLocalVersion p = do
  src <- localSourcePath p
  files <- drvFind src findOptions{onlyFiles = True}
  drvHashFiles True src $ filter ((".git" `notElem`) . (.segments) . pRelativeTo_ src) $ Set.toList files

indexUrl :: SkillPackage -> Text
indexUrl p =
  Text.dropWhileEnd (== '/') p.source <> "/.well-known/skills/index.json"

skillRemoteVersion :: App es => SkillPackage -> Eff es Text
skillRemoteVersion p
  | isLocalSource p.source = skillLocalVersion p
  | Just repo <- skillGitRepo p.source = do
      prerequisites p
      drvRepoBranchVersion repo Nothing
  | otherwise = drvUrlVersion $ indexUrl p

skillAddArgs :: Driver :> es => SkillPackage -> Eff es Args
skillAddArgs p = do
  source <-
    if isLocalSource p.source
      then (.text) <$> localSourcePath p
      else pure (stripPrefix_ "git+" p.source)
  pure $
    "skills"
      :| ["add", source]
      <> ("--skill" : (fromMaybe ["*"] p.only))
      <> ("--agent" : "universal" : p.agents)
      <> ["--global", "--yes", "--copy"]

installedPaths :: Text -> [Path Rel]
installedPaths = map mkPath . mapMaybe (Text.stripPrefix "~/") . Text.words

skillInstall :: App es => SkillPackage -> Eff es ()
skillInstall p = do
  prerequisites p
  output <- drvRunOutput =<< skillAddArgs p
  home <- drvHome
  for_ (installedPaths output) $ trkAdd p . (home <//>)

instance Package SkillPackage where
  localVersion = manualVersion
  remoteVersion = skillRemoteVersion
  install = manualVersionInstall skillInstall
