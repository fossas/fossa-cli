{-# LANGUAGE TemplateHaskell #-}

-- Strategy.Gradle provides dependency analysis for Gradle projects. It works by
-- looking for `build.gradle` files and shelling out to `gradle` using a bundled
-- Gradle init script (`jsondeps.gradle`). The init script does most of the
-- thinking, and the analyzer just invokes it and parses the JSON output.
--
-- If you're debugging this analyzer, you'll want to start by getting the output
-- of invoking the Gradle script. You should be able to find this output from
-- the replay logs of the analysis.
--
-- Useful links:
-- - Gradle subprojects: https://docs.gradle.org/current/userguide/multi_project_builds.html
-- - Gradle tasks: https://docs.gradle.org/current/userguide/tutorial_using_tasks.html
-- - Gradle init scripts: https://docs.gradle.org/current/userguide/init_scripts.html
module Strategy.Gradle (
  discover,
  GradleProject,
  runGradle,
  discoverVisitor,
  mkProject,

  -- * for testing
  parseProjects,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import App.Fossa.Config.Analyze (AnalysisTacticTypes (..), StrategyConfig (allowedGradleConfigs))
import App.Support (reportDefectWithDebugBundle)
import Control.Algebra (Has)
import Control.Effect.Diagnostics (
  Diagnostics,
  context,
  errCtx,
  errHelp,
  errSupport,
  fatalText,
  recover,
  warnOnErr,
  (<||>),
 )
import Control.Effect.Lift (Lift, sendIO)
import Control.Effect.Path (withSystemTempDir)
import Control.Effect.Reader (Reader, asks)
import Data.Aeson (ToJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.FileEmbed.Extra (embedFile')
import Data.Foldable (find, traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty, toSet)
import Data.String.Conversion (decodeUtf8, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import DepTypes (
  Dependency (..),
 )
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..))
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (WalkStep (..), fileName, findFileInAncestor, walkWithFilters')
import Effect.Exec (AllowErr (..), Command (..), Exec, execThrow)
import Effect.Logger (Logger, Pretty (pretty), logDebug, renderIt)
import Effect.ReadFS (ReadFS)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Path (Abs, Dir, File, Path, fromAbsDir)
import Strategy.Gradle.Common (
  ConfigName (..),
  getDebugMessages,
 )
import Strategy.Gradle.Errors (FailedGradleHelp (FailedGradleHelp), FailedToListProjects (FailedToListProjects), FailedToRunGradleAnalysis (FailedToRunGradleAnalysis), GradleWrapperFailed (GradleWrapperFailed))
import Strategy.Gradle.ResolutionApi qualified as ResolutionApi
import System.FilePath qualified as FilePath
import Text.Megaparsec (Parsec, eof, optional, parseMaybe, takeRest, takeWhileP, (<|>))
import Text.Megaparsec.Char (char, string)
import Types (BuildTarget (..), DependencyResults (..), DiscoveredProject (..), DiscoveredProjectType (GradleProjectType), FoundTargets (..), GraphBreadth (..))

-- | Run the init script on a set of subprojects. Note that this runs the
--  `:jsonDeps` task on every subproject in one command. This is helpful for
--  performance reasons, because Gradle has a slow startup on each invocation.
gradleJsonDepsCmdTargets :: FilePath -> Set BuildTarget -> Text -> Command
gradleJsonDepsCmdTargets initScriptFilepath targets baseCmd =
  Command
    { cmdName = baseCmd
    , cmdArgs = ["-I", toText initScriptFilepath] ++ map (\target -> unBuildTarget target <> ":jsonDeps") (Set.toList targets)
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

-- | Run the init script on a root project.
gradleJsonDepsCmd :: FilePath -> Text -> Command
gradleJsonDepsCmd initScriptFilepath baseCmd =
  Command
    { cmdName = baseCmd
    , cmdArgs = ["-I", toText initScriptFilepath, "jsonDeps"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

discover ::
  ( Has (Lift IO) sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Exec sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject GradleProject]
discover = simpleDiscover (findProjects Any) mkProject GradleProjectType

-- | Run a Gradle command in a specific working directory, while correctly trying
-- Gradle wrappers.
runGradle :: (Has ReadFS sig m, Has Exec sig m, Has Diagnostics sig m) => Path Abs Dir -> (Text -> Command) -> m BL.ByteString
runGradle dir cmd = gradleWrapper <||> gradleBinary
  where
    gradleBinary :: (Has ReadFS sig m, Has Exec sig m, Has Diagnostics sig m) => m BL.ByteString
    gradleBinary = execThrow dir (cmd "gradle")

    gradleWrapper :: (Has ReadFS sig m, Has Exec sig m, Has Diagnostics sig m) => m BL.ByteString
    gradleWrapper = warnOnErr GradleWrapperFailed $ (findFileInAncestor dir "gradlew" >>= execThrow dir . cmd . toText) <||> (findFileInAncestor dir "gradlew.bat" >>= execThrow dir . cmd . toText)

-- Search for a `build.gradle`. Each `build.gradle` is its own analysis target.
--
-- In the user documentation, we say that each Gradle subproject is its own
-- analysis target. This is morally true, but in our implementation we treat
-- each `build.gradle` as an analysis target.
--
-- This is to avoid invoking Gradle again for each subproject, which would be
-- slow (because of Gradle's startup time) and possibly wrong (because
-- subprojects need to resolve dependency constraints together).
findProjects :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => AnalysisTacticTypes -> Path Abs Dir -> m [GradleProject]
findProjects tactics = walkWithFilters' (discoverVisitor tactics)

discoverVisitor :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m) => AnalysisTacticTypes -> Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([GradleProject], WalkStep)
discoverVisitor tactics dir _ files = do
  case (gradleMarker files, tactics) of
    (Nothing, _) -> pure ([], WalkContinue)
    -- Listing subprojects runs Gradle, usually the scanned tree's own @gradlew@.
    -- Static-only analysis promises not to run third-party tools and cannot
    -- analyze Gradle projects anyway, so it reports the root project alone (as
    -- 'parseProjects' does for a build without subprojects) and runs nothing.
    (Just marker, StaticOnly) -> pure ([GradleProject dir marker (Set.singleton "")], WalkSkipAll)
    (Just marker, Any) -> do
      projectsStdout <-
        recover
          . warnOnErr (FailedToListProjects dir)
          . errHelp FailedGradleHelp
          . context ("Listing gradle projects at '" <> toText dir <> "'")
          $ runGradle dir gradleProjectsCmd

      case projectsStdout of
        -- Nearly all Gradle projects have a multi-module structure with a
        -- top-level root project, and subdirectories contain subprojects of
        -- the top-level root project.
        --
        -- If Gradle exits non-zero when invoked in the root project, it will
        -- almost certainly exit non-zero in subprojects, so there's no point
        -- in looking for subprojects in this subtree.
        Nothing -> pure ([], WalkSkipAll)
        Just result -> do
          let subprojects = parseProjects result

          let project =
                GradleProject
                  { gradleDir = dir
                  , gradleBuildFile = marker
                  , gradleProjects = subprojects
                  }

          pure ([project], WalkSkipAll)

data GradleProject = GradleProject
  { gradleDir :: Path Abs Dir
  , gradleBuildFile :: Path Abs File
  , gradleProjects :: Set Text
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON GradleProject

instance AnalyzeProject GradleProject where
  analyzeProject = getDeps
  analyzeProjectStaticOnly _ = const $ fatalText "Cannot analyze Gradle target statically"

-- | Gradle manifest names in marker preference order: the build script
-- before its @.kts@ variant, and the build script before the settings file.
-- Matching is by exact name, so backup and editor files (@build.gradle~@,
-- @settings.gradle.bak@) never make a directory a root. Shared by the
-- discovery walk and root detection.
gradleManifestNames :: [Text]
gradleManifestNames = buildManifestNames ++ settingsManifestNames

buildManifestNames :: [Text]
buildManifestNames = ["build.gradle", "build.gradle.kts"]

settingsManifestNames :: [Text]
settingsManifestNames = ["settings.gradle", "settings.gradle.kts"]

-- | The first manifest file present, in 'gradleManifestNames' preference
-- order, or 'Nothing' when the directory holds no Gradle manifest. Iterates
-- the name list rather than the file list, so the choice is deterministic
-- regardless of directory listing order. Shared by the discovery walk and
-- root detection, so both report the same marker for a directory.
gradleMarker :: [Path Abs File] -> Maybe (Path Abs File)
gradleMarker files =
  listToMaybe (mapMaybe (\n -> find ((n ==) . fileNameText) files) gradleManifestNames)

-- | Gradle root detection: inspects the listing directly — 'gradleMarker'
-- picks the marker — and lifts the pure body into the effectful capability
-- unchanged; nothing here executes anything.
--
-- Rules:
--
-- * a directory holding @build.gradle@(@.kts@) or @settings.gradle@(@.kts@)
--   is a root; the marker is the first manifest in 'gradleManifestNames'
--   preference order (build before its @.kts@ variant, build before
--   settings), so a directory holding several manifests still gets a
--   deterministic one;
-- * every root suppresses the subtree below its directory (the skip rule is
--   single-sourced in "Discovery.Roots"): nested Gradle manifests are not
--   reported, and subprojects are discovered dynamically inside the root;
-- * matching is by exact file name, so backup and editor files
--   (@build.gradle~@, @settings.gradle.bak@) never make a root.
instance HasProjectRoots GradleProject where
  projectRoots _ dir files = pure $ case gradleMarker files of
    Nothing -> []
    Just marker -> [ProjectRoot dir GradleProjectType marker]

fileNameText :: Path Abs File -> Text
fileNameText = toText . fileName

gradleProjectsCmd :: Text -> Command
gradleProjectsCmd baseCmd =
  Command
    { cmdName = baseCmd
    , cmdArgs = ["projects"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

-- | The analysis targets for the Gradle project in a directory: one per
-- subproject, plus the directory's own project, whose build file can declare
-- dependencies of its own.
--
-- The directory's own target is the empty string when it is the build's root,
-- because Gradle runs a task in the root project as ":task" instead of
-- ":subproject:task". When Gradle found the build's settings file in a parent
-- directory, the directory's own target is its project path (e.g. ":services").
--
-- When there are no subprojects, the only target is the empty string.
parseProjects :: BL.ByteString -> Set Text
parseProjects outBL =
  if Set.null subprojects
    then Set.singleton ""
    else Set.insert (fromMaybe "" ownProjectPath) subprojects
  where
    subprojects = Set.fromList $ mapMaybe parseSubproject outLines

    -- The report's header says which project the directory holds. 'Nothing'
    -- means it is the build's root. Gradle frames the header with lines of
    -- dashes, so a line the build script printed earlier is never taken for it.
    ownProjectPath = case listToMaybe (mapMaybe parseReportHeader framedLines) of
      Just (NonRootProjectHeader path) -> Just path
      _ -> Nothing

    framedLines = map snd $ filter (isDashes . fst) $ zip outLines (drop 1 outLines)
    isDashes line = let stripped = Text.strip line in not (Text.null stripped) && Text.all (== '-') stripped

    outText = decodeUtf8 $ BL.toStrict outBL
    outLines = Text.lines outText

-- | Parse a subproject line from the gradle output, e.g.,
--
-- >>> parseSubproject "+--- Project ':foo'"
-- Just ":foo"
--
-- >>> parseSubproject "    +--- Project ':foo'"
-- Just ":foo"
--
-- >>> parseSubproject "\\--- Project ':foo'"
-- Just ":foo"
--
-- >>> parseSubproject "|   +--- Project ':foo'"
-- Just ":foo"
--
-- >>> parseSubproject "anyprefix +--- Project ':foo'"
-- Just ":foo"
--
-- >>> parseSubproject "anything else"
-- Nothing
parseSubproject :: Text -> Maybe Text
parseSubproject line =
  case Text.breakOnEnd "--- Project '" (Text.strip line) of
    ("", _) -> Nothing -- no match
    (_, rest) -> Just $ Text.takeWhile (/= '\'') rest

-- | The header @gradle projects@ prints at the top of its report.
data ReportHeader
  = RootProjectHeader
  | NonRootProjectHeader Text
  deriving (Eq, Show)

-- | Parse a report header line. Gradle writes "Root project 'name'" for the
-- build's root and "Project ':path'" for any other project, optionally
-- followed by " - " and the project's description. A line with anything else
-- after the closing quote is not a header, e.g. a build script's own
-- "Project ':lib' configured", which Gradle prints before the report.
--
-- >>> parseReportHeader "Project ':services'"
-- Just (NonRootProjectHeader ":services")
--
-- >>> parseReportHeader "Project ':lib' configured"
-- Nothing
parseReportHeader :: Text -> Maybe ReportHeader
parseReportHeader = parseMaybe reportHeader . Text.strip
  where
    reportHeader :: Parsec Void Text ReportHeader
    reportHeader =
      ( (RootProjectHeader <$ (string "Root project " *> quotedName))
          <|> (NonRootProjectHeader <$> (string "Project " *> quotedName))
      )
        <* optional (string " - " *> takeRest)
        <* eof

    quotedName :: Parsec Void Text Text
    quotedName = char '\'' *> takeWhileP Nothing (/= '\'') <* char '\''

mkProject :: GradleProject -> DiscoveredProject GradleProject
mkProject project =
  DiscoveredProject
    { projectType = GradleProjectType
    , projectBuildTargets = maybe ProjectWithoutTargets FoundTargets $ nonEmpty $ Set.map BuildTarget $ gradleProjects project
    , projectPath = gradleDir project
    , projectData = project
    }

getDeps ::
  ( Has (Lift IO) sig m
  , Has Exec sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  , Has (Reader StrategyConfig) sig m
  ) =>
  FoundTargets ->
  GradleProject ->
  m DependencyResults
getDeps targets project = context "Gradle" $ do
  graph <- analyze targets (gradleDir project)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [gradleBuildFile project]
      }

-- See the release process to see how this script gets vendored.
initScript :: ByteString
initScript = $(embedFile' "scripts/jsondeps.gradle")

-- During analysis, we unpack the Gradle init script, run it, and parse the
-- output.
analyze ::
  ( Has (Lift IO) sig m
  , Has Exec sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  , Has (Reader StrategyConfig) sig m
  ) =>
  FoundTargets ->
  Path Abs Dir ->
  m (Graphing Dependency)
analyze foundTargets dir = withSystemTempDir "fossa-gradle" $ \tmpDir -> do
  let initScriptFilepath = fromAbsDir tmpDir FilePath.</> "jsondeps.gradle"
  context "Writing gradle script" $ sendIO (BS.writeFile initScriptFilepath initScript)

  let cmd :: Text -> Command
      cmd = case foundTargets of
        FoundTargets targets -> gradleJsonDepsCmdTargets initScriptFilepath (toSet targets)
        ProjectWithoutTargets -> gradleJsonDepsCmd initScriptFilepath

  stdout <- context "running gradle script" $ errCtx FailedToRunGradleAnalysis $ errHelp FailedGradleHelp $ errSupport (renderIt reportDefectWithDebugBundle) $ runGradle dir cmd

  onlyConfigurations <- do
    configs <- asks allowedGradleConfigs
    pure $ maybe Set.empty (Set.map ConfigName) configs

  let text = decodeUtf8 $ BL.toStrict stdout
  let resolvedProjects = ResolutionApi.parseResolutionApiJsonDeps text
  logDebug $ "Resolved projects: " <> pretty (show resolvedProjects)
  let graphFromResolutionApi = ResolutionApi.buildGraph resolvedProjects (onlyConfigurations)
  logDebug $ "Graph: " <> pretty (show graphFromResolutionApi)

  -- Log debug messages as seen in gradle script
  traverse_ (logDebug . pretty) (getDebugMessages text)

  context "Building dependency graph" $ pure graphFromResolutionApi
