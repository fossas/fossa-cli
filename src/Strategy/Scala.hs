-- | The scala strategy leverages the machinery from maven-pom.
--
-- Sbt has a command to export pom files, with one caveat -- in multi-project
-- setups, parent/child relationships are not present in the generated poms.
--
-- The only non-trivial logic that exists in this strategy is adding edges
-- between poms in the maven "global closure", before building the individual
-- multi-project closures.
module Strategy.Scala (
  discover,
  findProjects,
  discoverVisitor,
  postDiscover,
  ScalaProject (..),
  analyzeWithPoms,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import App.Fossa.Config.Analyze (AnalysisTacticTypes (..))
import App.Types (Mode (..))
import Control.Carrier.Diagnostics (errDoc)
import Control.Effect.Diagnostics (Diagnostics, errCtx, errHelp, fatalText, fromMaybeText, recover, warnOnErr, (<||>))
import Control.Effect.Reader (Reader, ask)
import Control.Effect.Stack (context)
import Data.Aeson (KeyValue ((.=)), ToJSON (toJSON), object)
import Data.ByteString.Lazy (ByteString)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.String.Conversion (ConvertUtf8 (decodeUtf8), toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as TL
import Diag.Common (MissingDeepDeps (MissingDeepDeps))
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), manifestRoots)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue, WalkSkipAll),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Exec (
  Command (..),
  Exec,
  GetDepsEffs,
  Has,
  execThrow,
 )
import Effect.Logger (Logger, Pretty (pretty), logDebug, logWarn, viaShow)
import Effect.ReadFS (ReadFS, readContentsXML)
import GHC.Generics (Generic)
import Graphing (gmap, shrinkRoots)
import Path (
  Abs,
  Dir,
  File,
  Path,
  parent,
  parseAbsFile,
  toFilePath,
 )
import Strategy.Maven.Common (mavenDependencyToDependency, promoteFirstPartyToDirect)
import Strategy.Maven.Pom qualified as Pom
import Strategy.Maven.Pom.Closure (MavenProjectClosure, buildProjectClosures, closurePath, closureSubmodules)
import Strategy.Maven.Pom.PomFile (RawPom (rawPomArtifact, rawPomGroup, rawPomVersion))
import Strategy.Maven.Pom.Resolver (buildGlobalClosure)
import Strategy.Scala.Common (mkSbtCommand)
import Strategy.Scala.Errors (FailedToListProjects (FailedToListProjects), MaybeWithoutDependencyTreeTask (..), MissingFullDependencyPlugin (..), sbtDepsGraphPluginUrl, scalaFossaDocUrl)
import Strategy.Scala.Plugin (DependencyPluginsDetected (..), genTreeJson, hasDependencyPlugins)
import Strategy.Scala.SbtDependencyTree (SbtArtifact (SbtArtifact), analyze, sbtDepTreeCmd)
import Strategy.Scala.SbtDependencyTreeJson qualified as TreeJson
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (ScalaProjectType),
  GraphBreadth (Complete, Partial),
 )

discover ::
  ( Has Exec sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject ScalaProject]
discover = simpleDiscover findProjects' mkProject ScalaProjectType
  where
    findProjects' dir = concatMap toScalaProjects <$> (findProjects Any dir)

data ScalaProject = ScalaProject
  { rawSbtDepTree :: Maybe ByteString
  , unScalaProjectDepTreeJson :: Maybe (Path Abs File)
  , unScalaProject :: MavenProjectClosure
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ScalaProject where
  toJSON scalaProject =
    object
      [ "unScalaProject" .= unScalaProject scalaProject
      ]

instance AnalyzeProject ScalaProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = const $ fatalText "Cannot analyze scala project statically"

mkProject :: ScalaProject -> DiscoveredProject ScalaProject
mkProject (ScalaProject sbtBuildDir sbtTreeJson closure) =
  DiscoveredProject
    { projectType = ScalaProjectType
    , projectPath = parent $ closurePath closure
    , projectBuildTargets = mempty
    , projectData = ScalaProject sbtBuildDir sbtTreeJson closure
    }

getDeps :: (GetDepsEffs sig m, Has Logger sig m) => ScalaProject -> m DependencyResults
getDeps project = do
  mode <- ask
  case mode of
    Strict -> analyzeWithDepTreeJson project
    NonStrict ->
      warnOnErr MissingDeepDeps (analyzeWithDepTreeJson project <||> analyzeWithSbtDepTree project)
        <||> analyzeWithPoms project

pathToText :: Path ar fd -> Text
pathToText = toText . toFilePath

data SbtTargets = SbtTargets (Maybe ByteString) [Path Abs File] [MavenProjectClosure]

-- | Turn the accumulated per-directory 'SbtTargets' into discovered projects.
postDiscover :: Applicative m => Path Abs Dir -> [SbtTargets] -> m [DiscoveredProject ScalaProject]
postDiscover _ targets = pure (concatMap (map mkProject . toScalaProjects) targets)

-- | Flatten one 'SbtTargets' entry into its member 'ScalaProject's.
toScalaProjects :: SbtTargets -> [ScalaProject]
toScalaProjects (SbtTargets maybeSbtDepTree treeJsonPaths closure) =
  map (mkScalaProject (SbtTargets maybeSbtDepTree treeJsonPaths closure)) closure

mkScalaProject :: SbtTargets -> MavenProjectClosure -> ScalaProject
mkScalaProject (SbtTargets maybeSbtDepTree treeJsonPaths _) cls =
  ScalaProject maybeSbtDepTree (findRelevantDependencyTreeJson cls treeJsonPaths) cls

findRelevantDependencyTreeJson :: MavenProjectClosure -> [Path Abs File] -> Maybe (Path Abs File)
findRelevantDependencyTreeJson closure paths = do
  let clsPath = parent $ closurePath closure
  -- treeJson are written in /module/target/
  -- where as makePom may write in /module/target/scala-version/ or /module/target/
  --
  -- match closure to treeJson based common parent path /module/target/
  -- module can only have one pom closure, and one or none tree json file.
  let matchingPaths = filter (\p -> parent p == clsPath || parent p == parent clsPath) paths
  listToMaybe matchingPaths

findProjects ::
  ( Has Exec sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  , Has (Reader AllFilters) sig m
  ) =>
  AnalysisTacticTypes ->
  Path Abs Dir ->
  m [SbtTargets]
findProjects tactics = walkWithFilters' (discoverVisitor tactics)

-- | Root detection: the exact @build.sbt@ manifest. sbt has no aggregation
-- declaration analogous to Gradle's @settings.gradle@: every directory
-- holding a @build.sbt@ is a root in its own right, subject only to the
-- top-most skip rule.
instance HasProjectRoots ScalaProject where
  projectRoots _ dir files = pure (manifestRoots ScalaProjectType ["build.sbt"] dir files)

discoverVisitor ::
  ( Has Exec sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  ) =>
  AnalysisTacticTypes -> Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([SbtTargets], WalkStep)
discoverVisitor tactics dir _ files = do
  case (findFileNamed "build.sbt" files, tactics) of
    (Nothing, _) -> pure ([], WalkContinue)
    -- Discovering an sbt project means running sbt in the scanned tree.
    -- Static-only analysis promises not to run third-party tools and cannot
    -- analyze Scala projects anyway, so the project is skipped and nothing runs.
    (Just _, StaticOnly) -> do
      logWarn $ "Skipping sbt project at " <> pretty (pathToText dir) <> ": static-only analysis cannot analyze Scala projects"
      pure ([], WalkSkipAll)
    (Just _, Any) -> do
      projectsRes <-
        recover
          . warnOnErr (FailedToListProjects dir)
          . context ("Listing sbt projects at " <> pathToText dir)
          $ genPoms dir

      DependencyPluginsDetected{hasMiniDependencyTreePlugin, dependencyTreePlugin} <- hasDependencyPlugins dir
      case (projectsRes, hasMiniDependencyTreePlugin, dependencyTreePlugin) of
        (Nothing, _, _) -> pure ([], WalkSkipAll)
        (Just projects, False, Nothing) -> pure ([SbtTargets Nothing [] projects], WalkSkipAll)
        (Just projects, True, _) -> do
          -- project is using miniature dependency tree plugin,
          -- which is included by default with sbt 1.4+
          depTreeStdOut <-
            recover $
              context ("inferring dependencies") $
                errCtx MaybeWithoutDependencyTreeTaskCtx $
                  errHelp MaybeWithoutDependencyTreeTaskHelp $
                    errDoc sbtDepsGraphPluginUrl $
                      errDoc scalaFossaDocUrl $
                        execThrow dir sbtDepTreeCmd

          case (length projects > 1, depTreeStdOut) of
            -- not emitting warning or error, to avoid duplication from
            -- those in `analyze` step. further analysis warn/errors are
            -- included in analysis scan summary.
            (True, _) -> pure ([SbtTargets Nothing [] projects], WalkSkipAll)
            (_, Just _) -> pure ([SbtTargets depTreeStdOut [] projects], WalkSkipAll)
            (_, _) -> pure ([], WalkSkipAll)
        (Just projects, False, Just pluginKind) -> do
          -- project is explicitly configured to use dependency-tree-plugin.
          -- The casing of the dependencyBrowseTree task differs between the
          -- modern (sbt 1.4+) DependencyTreePlugin and the legacy
          -- net.virtualvoid sbt-dependency-graph plugin; pluginKind selects
          -- the right one. See TKT-15490 / ANE-2718.
          treeJSONs <- recover $ genTreeJson pluginKind dir
          pure ([SbtTargets Nothing (fromMaybe [] treeJSONs) projects], WalkSkipAll)

analyzeWithPoms :: (Has Diagnostics sig m) => ScalaProject -> m DependencyResults
analyzeWithPoms (ScalaProject _ _ closure) = context "Analyzing sbt dependencies with generated pom" $ do
  -- Pom.analyze' marks the project's own coordinate as the sole direct node.
  -- Promote first-party artifacts to direct, then shrink them to remove the
  -- project artifact and promote its declared dependencies to direct.
  let graph = shrinkRoots (promoteFirstPartyToDirect (closureSubmodules closure) (Pom.analyze' closure))
  pure $
    DependencyResults
      { dependencyGraph = gmap mavenDependencyToDependency graph
      , dependencyGraphBreadth = Partial
      , dependencyManifestFiles = [closurePath closure]
      }

analyzeWithDepTreeJson :: (Has ReadFS sig m, Has Diagnostics sig m) => ScalaProject -> m DependencyResults
analyzeWithDepTreeJson (ScalaProject _ treeJson closure) = context "Analyzing sbt dependencies using dependency tree JSON" $ do
  treeJson' <-
    errCtx MissingFullDependencyPluginCtx $
      errHelp MissingFullDependencyPluginHelp $
        errDoc sbtDepsGraphPluginUrl $
          errDoc scalaFossaDocUrl $
            fromMaybeText "Could not retrieve dependency tree JSON output from sbt" treeJson
  projectGraph <- TreeJson.analyze treeJson'
  pure $
    DependencyResults
      { dependencyGraph = projectGraph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [closurePath closure]
      }

analyzeWithSbtDepTree :: (Has Exec sig m, Has ReadFS sig m, Has Logger sig m, Has Diagnostics sig m) => ScalaProject -> m DependencyResults
analyzeWithSbtDepTree (ScalaProject maybeDepTree _ closure) = context "Analyzing sbt dependencies using dependencyTree" $ do
  projectArtifact <- pomSbtArtifact
  logDebug $ "identified artifact whose descendent to include when graphing: " <> viaShow projectArtifact

  projectGraph <- analyze maybeDepTree projectArtifact
  pure $
    DependencyResults
      { dependencyGraph = projectGraph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [closurePath closure]
      }
  where
    pomSbtArtifact :: (Has ReadFS sig m, Has Diagnostics sig m) => m SbtArtifact
    pomSbtArtifact = do
      let pomPath = closurePath closure
      maybeRawPom <- recover (readContentsXML @RawPom pomPath)
      groupId <- fromMaybeText ("Could not retrieve project group from generated pom file:" <> toText pomPath) (rawPomGroup =<< maybeRawPom)
      artifactId <- fromMaybeText ("Could not retrieve project artifact from generated pom file:" <> toText pomPath) (rawPomArtifact <$> maybeRawPom)
      version <- fromMaybeText ("Could not retrieve project version from generated pom file:" <> toText pomPath) (rawPomVersion =<< maybeRawPom)
      pure $ SbtArtifact groupId artifactId version

makePomCmd :: Command
makePomCmd = mkSbtCommand "makePom"

genPoms :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m [MavenProjectClosure]
genPoms projectDir = do
  stdoutBL <- context "Generating poms" $ execThrow projectDir makePomCmd

  -- stdout for "sbt makePom" looks something like:
  --
  -- > ...
  -- > [info] Wrote /absolute/path/to/pom.xml
  -- > [info] Wrote /absolute/path/to/other/pom.xml
  -- > ...
  let stdoutLText = decodeUtf8 stdoutBL
      stdout = TL.toStrict stdoutLText
      --
      stdoutLines :: [Text]
      stdoutLines = Text.lines stdout
      --
      pomLines :: [Text]
      pomLines = mapMaybe (Text.stripPrefix "[info] Wrote ") stdoutLines
      --
      pomLocations :: Maybe [Path Abs File]
      pomLocations = traverse (parseAbsFile . toString) pomLines

  case pomLocations of
    Nothing -> fatalText ("Could not parse pom paths from:\n" <> Text.unlines pomLines)
    Just [] -> fatalText "No sbt projects found"
    Just paths -> do
      globalClosure <- buildGlobalClosure paths

      buildProjectClosures projectDir globalClosure
