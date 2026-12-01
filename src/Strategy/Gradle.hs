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
import App.Fossa.Config.Analyze (StrategyConfig (allowedGradleConfigs, gradleIncludeRootProject))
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
import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty, toSet)
import Data.String.Conversion (decodeUtf8, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  Dependency (..),
 )
import Discovery.Filters (AllFilters)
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
  , Has (Reader StrategyConfig) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject GradleProject]
discover = simpleDiscover findProjects mkProject GradleProjectType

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
findProjects :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m, Has (Reader StrategyConfig) sig m) => Path Abs Dir -> m [GradleProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m, Has (Reader StrategyConfig) sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([GradleProject], WalkStep)
discoverVisitor dir _ files = do
  let isProjectFile f =
        any
          (`isPrefixOf` fileName f)
          [ "build.gradle"
          , "settings.gradle"
          ]

  case find isProjectFile files of
    Nothing -> pure ([], WalkContinue)
    Just buildFile -> do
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
          includeRoot <- asks gradleIncludeRootProject
          let subprojects = parseProjects includeRoot result

          let project =
                GradleProject
                  { gradleDir = dir
                  , gradleBuildFile = buildFile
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

gradleProjectsCmd :: Text -> Command
gradleProjectsCmd baseCmd =
  Command
    { cmdName = baseCmd
    , cmdArgs = ["projects"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

-- | The analysis targets for the Gradle project in a directory: one per
-- subproject, plus the directory's own project.
--
-- When there are no subprojects, the only target is the empty string. Gradle
-- runs that as ":task", which is a task in the build's root project.
--
-- When there are subprojects, the directory's own project is a target only if
-- the first argument is 'True'. That argument comes from
-- @experimental.gradle.include-root-project@ in @.fossa.yml@:
--
-- > experimental:
-- >   gradle:
-- >     include-root-project: true
--
-- Without it, dependencies declared in that project's own build file are not
-- analyzed. Its target is the empty string when it is the build's root, and
-- its project path (e.g. ":services") when Gradle found the build's settings
-- file in a parent directory.
parseProjects :: Bool -> BL.ByteString -> Set Text
parseProjects includeOwnProject outBL =
  case (Set.null subprojects, includeOwnProject) of
    (True, _) -> Set.singleton ""
    (False, True) -> Set.insert (fromMaybe "" ownProjectPath) subprojects
    (False, False) -> subprojects
  where
    subprojects = Set.fromList $ mapMaybe parseSubproject outLines

    -- The first report header says which project the directory holds.
    -- 'Nothing' means it is the build's root.
    ownProjectPath = case listToMaybe (mapMaybe parseReportHeader outLines) of
      Just (NonRootProjectHeader path) -> Just path
      _ -> Nothing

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
parseReportHeader line =
  case (Text.stripPrefix "Root project '" stripped, Text.stripPrefix "Project '" stripped) of
    (Just rest, _) -> RootProjectHeader <$ quotedName rest
    (_, Just rest) -> NonRootProjectHeader <$> quotedName rest
    _ -> Nothing
  where
    stripped = Text.strip line

    -- The name up to the closing quote, if the quote ends the line or is
    -- followed by a description.
    quotedName :: Text -> Maybe Text
    quotedName rest =
      let (name, afterName) = Text.breakOn "'" rest
          suffix = Text.drop 1 afterName
       in if not (Text.null afterName) && (Text.null suffix || " - " `Text.isPrefixOf` suffix)
            then Just name
            else Nothing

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
