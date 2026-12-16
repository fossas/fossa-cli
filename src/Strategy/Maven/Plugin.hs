{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Strategy.Maven.Plugin (
  deriveVerboseGraphPaths,
  parseVerboseGraphs,
  withUnpackedPlugin,
  installPlugin,
  parseAggregateGraph,
  depGraphPlugin,
  depGraphPluginLegacy,
  Artifact (..),
  DepGraphPlugin (..),
  Edge (..),
  PluginOutput (..),
  DepGraph (..),
  DepGraphArtifact (..),
  DepGraphEdge (..),
  augmentWithDuplicateEdges,
  depGraphToPluginOutput,
  execPluginAggregate,
  execPluginVerboseGraph,
  mavenCmdCandidates,
) where

import Control.Algebra (Has)
import Control.Effect.Diagnostics (Diagnostics, ToDiagnostic (renderDiagnostic), recover, warn)
import Control.Effect.Exception (Lift)
import Control.Effect.Lift (sendIO)
import Control.Effect.Path (withSystemTempDir)
import Control.Monad (when)
import Data.Aeson (FromJSON, parseJSON, withObject, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.FileEmbed.Extra (embedFile')
import Data.Functor (void)
import Data.List (isInfixOf, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Traversable (for)
import DepTypes (DepType (MavenType))
import Discovery.Walk (WalkStep (WalkContinue), findFileInAncestor, findFileNamed, walk')
import Effect.Exec (
  AllowErr (Never),
  CandidateAnalysisCommands (..),
  CandidateCommandEffs,
  Command (..),
  Exec,
  execThrow,
  mkAnalysisCommand,
 )
import Effect.ReadFS (
  ReadFS,
  doesFileExist,
  readContentsJson,
 )
import Errata (Errata (..))
import Path (
  Abs,
  Dir,
  File,
  Path,
  Rel,
  filename,
  fromAbsDir,
  mkRelDir,
  mkRelFile,
  parent,
  parseAbsDir,
  parseRelDir,
  toFilePath,
  (</>),
 )
import Strategy.Maven.Pom.PomFile qualified as PomFile
import System.FilePath qualified as FP
import System.Info qualified as SysInfo

data DepGraphPlugin = DepGraphPlugin
  { group :: Text
  , artifact :: Text
  , version :: Text
  , jar :: ByteString
  }
  deriving (Eq, Ord, Show)

depGraphPlugin :: DepGraphPlugin
depGraphPlugin =
  DepGraphPlugin
    { group = "com.github.ferstl"
    , artifact = "depgraph-maven-plugin"
    , version = "4.0.1"
    , jar = $(embedFile' "scripts/depgraph-maven-plugin-4.0.1.jar")
    }

depGraphPluginLegacy :: DepGraphPlugin
depGraphPluginLegacy =
  DepGraphPlugin
    { group = "com.github.ferstl"
    , artifact = "depgraph-maven-plugin"
    , version = "3.3.0"
    , jar = $(embedFile' "scripts/depgraph-maven-plugin-3.3.0.jar")
    }

withUnpackedPlugin ::
  (Has (Lift IO) sig m) =>
  DepGraphPlugin ->
  (FP.FilePath -> m a) ->
  m a
withUnpackedPlugin plugin act =
  -- 'withSystemTempDir' removes the scratch directory on a best-effort basis
  -- (it ignores IO errors during cleanup). A previous hand-rolled
  -- 'bracket'/'removeDirRecur' cleanup would instead escalate any cleanup
  -- failure to a fatal, analysis-wide error -- e.g. when the OS temp reaper (or
  -- a race) removed the directory first, the run died with
  -- @An exception occurred: /tmp/fossa-maven-... removeDirectoryRecursive:getSymbolicLinkStatus: does not exist@.
  withSystemTempDir "fossa-maven" go
  where
    go tmpDir = do
      let pluginJarFilepath = fromAbsDir tmpDir FP.</> "plugin.jar"
      sendIO (BS.writeFile pluginJarFilepath $ jar plugin)

      act pluginJarFilepath

installPlugin :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> FP.FilePath -> DepGraphPlugin -> m ()
installPlugin dir path plugin = do
  cmd <- mavenInstallPluginCmd dir path plugin
  void $ execThrow dir cmd

execPlugin :: (Has Exec sig m, Has Diagnostics sig m) => (DepGraphPlugin -> Command) -> Path Abs Dir -> DepGraphPlugin -> m ()
execPlugin pluginToCmd dir plugin = void $ execThrow dir $ pluginToCmd plugin

execPluginAggregate :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> Path Abs Dir -> DepGraphPlugin -> m ()
execPluginAggregate dir outputdir plugin = do
  cmd <- mavenPluginDependenciesCmd dir outputdir plugin
  execPlugin (const cmd) dir plugin

execPluginVerboseGraph :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> DepGraphPlugin -> m ()
execPluginVerboseGraph dir plugin = do
  cmd <- mavenPluginVerboseGraphCmd dir plugin
  execPlugin (const cmd) dir plugin

-- | The plugin writes the graph file directly into '-DoutputDirectory'.
-- Pinned by 'Maven.PluginSpec.parseAggregateGraphSpec'.
outputFile :: Path Rel File
outputFile = $(mkRelFile "dependency-graph.json")

parseAggregateGraph :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m DepGraph
parseAggregateGraph outputdir = readContentsJson (outputdir </> outputFile)

-- The compile-time splice requires a literal, so this is the single source
-- of the verbose graph file name.
verboseGraphFile :: Path Rel File
verboseGraphFile = $(mkRelFile "fossa-depgraph-verbose.json")

-- | The bare file name of 'verboseGraphFile', for 'findFileNamed'.
verboseGraphFileName :: String
verboseGraphFileName = toFilePath (filename verboseGraphFile)

-- | Compute where 'execPluginVerboseGraph' should have written its output for
-- every module of a closure, or 'Nothing' if any module's build directory
-- cannot be derived.
--
-- The @graph@ goal is not an aggregator: it writes one verbose graph per
-- reactor module into that module's Maven build directory — its declared
-- '<build><directory>', or the default 'target/' under the module. Since the
-- closure already holds each module's pom and path, the expected locations
-- can be computed without walking the tree; callers fall back to a walk when
-- this returns 'Nothing' or an expected file is missing.
deriveVerboseGraphPaths :: Map PomFile.MavenCoordinate (Path Abs File, PomFile.Pom) -> Maybe [Path Abs File]
deriveVerboseGraphPaths = traverse expectedVerboseGraphPath . Map.elems

-- | The verbose graph path one closure module is expected to produce, or
-- 'Nothing' when it cannot be derived.
expectedVerboseGraphPath :: (Path Abs File, PomFile.Pom) -> Maybe (Path Abs File)
expectedVerboseGraphPath (pomPath, pom) = graphFile <$> outputDir
  where
    moduleDir :: Path Abs Dir
    moduleDir = parent pomPath

    defaultDir :: Path Abs Dir
    defaultDir = moduleDir </> $(mkRelDir "target")

    -- '<build>' entries are keyed by the pom's own coordinates and track only
    -- what *this* pom declares; a directory supplied through an inherited
    -- build or profile is not visible here. Such modules simply come up
    -- missing, which the absence-triggered walk fallback covers.
    declaredDir :: Maybe Text
    declaredDir =
      Map.lookup (PomFile.coordGroup cp, PomFile.coordArtifact cp) (PomFile.pomBuilds pom) >>= \build ->
        build >>= \buildData -> PomFile.pomBuildOutputDirectory buildData
      where
        cp = PomFile.pomCoord pom

    -- Maven resolves a relative '<directory>' against the module's basedir.
    dirFromText :: [Char] -> Maybe (Path Abs Dir)
    dirFromText text =
      if unresolvable text
        then Nothing
        else case parseRelDir text of
          Right rel -> pure (moduleDir </> rel)
          Left _err -> parseAbsDir text

    -- Our pom model keeps '${...}' properties unresolved, so a declared
    -- directory containing them cannot be located; report it rather than guess.
    unresolvable :: [Char] -> Bool
    unresolvable = isInfixOf "${"

    outputDir :: Maybe (Path Abs Dir)
    outputDir = case declaredDir of
      Nothing -> pure defaultDir
      Just text -> dirFromText (toString text)

    graphFile :: Path Abs Dir -> Path Abs File
    graphFile dir = dir </> verboseGraphFile

-- | Find and parse the per-module output of 'execPluginVerboseGraph'.
--
-- The @graph@ goal is not an aggregator: in a multi-module build it runs once
-- per reactor module and writes into each module's own build directory. The
-- expected locations are derived from the closure poms ('deriveVerboseGraphPaths');
-- only when derivation fails or an expected file is absent (Maven resolved a
-- build directory our raw pom model can't see — profiles, inherited builds —
-- or a module produced no output) do we fall back to walking the project tree.
--
-- The fallback walk deliberately ignores discovery filters: it collects
-- Fossa's own run artifacts for in-scope projects rather than discovering
-- customer targets, and the verbose files live under 'target/' directories,
-- which pom discovery skips by design.
--
-- If the walk finds no verbose graph files at all for a non-empty closure,
-- 'parseVerboseGraphs' warns ('NoVerboseGraphFiles') and returns an empty list,
-- so the duplicate-edge merge becomes a no-op and callers keep the aggregate
-- output as-is.
parseVerboseGraphs :: (Has ReadFS sig m, Has Diagnostics sig m) => Map PomFile.MavenCoordinate (Path Abs File, PomFile.Pom) -> Path Abs Dir -> m [DepGraph]
parseVerboseGraphs closurePoms dir = do
  case deriveVerboseGraphPaths closurePoms of
    Just candidates -> readDerivedCandidates (nub candidates)
    -- two modules may declare the same build directory; read each file once
    Nothing -> walkAndRead dir
  where
    -- If any expected file is missing, our model of Maven's output locations
    -- is incomplete: trust the filesystem instead.
    readDerivedCandidates :: (Has ReadFS sig m, Has Diagnostics sig m) => [Path Abs File] -> m [DepGraph]
    readDerivedCandidates paths = do
      allPresent <- and <$> for paths doesFileExist
      if allPresent
        then traverse readContentsJson paths
        else walkAndRead dir

    walkAndRead :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m [DepGraph]
    walkAndRead base = do
      outputs <- walk' (\_ _ files -> pure (maybeToList (findFileNamed verboseGraphFileName files), WalkContinue)) base
      -- a successful 'graph' run writes one file per reactor module; finding
      -- none for a non-empty closure means the recovery data is unusable.
      -- This is non-fatal by design: analysis proceeds on the aggregate output.
      when (null outputs && not (Map.null closurePoms)) $ warn NoVerboseGraphFiles
      traverse readContentsJson outputs

-- | Emitted by 'parseVerboseGraphs' when a successful plugin run left no
-- per-module verbose graph files behind.
data NoVerboseGraphFiles = NoVerboseGraphFiles

instance ToDiagnostic NoVerboseGraphFiles where
  renderDiagnostic NoVerboseGraphFiles = do
    let header =
          "The depgraph plugin's graph goal reported success but no per-module verbose graph files were found; duplicate-resolved dependency edges may be missing from the graph."
    Errata (Just header) [] Nothing

-- | Order-preserving de-duplication in O(n log n); 'nub' is quadratic and
-- recovered edges repeat for every reactor module that shares a dependency.
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      if x `Set.member` seen
        then go seen xs
        else x : go (Set.insert x seen) xs

-- | Convert the plugin's graph into a 'PluginOutput'.
--
-- The artifacts marked direct are the roots of the aggregate graph: the
-- reactor modules no other module depends on. Recovered duplicate edges do not
-- count against being a root, because Maven did not include them in the build.
depGraphToPluginOutput :: DepGraph -> PluginOutput
depGraphToPluginOutput DepGraph{graphArtifacts, graphEdges} =
  PluginOutput
    { outArtifacts = zipWith toArtifact [0 ..] graphArtifacts
    , outEdges = nubOrd (mapMaybe toEdge graphEdges)
    }
  where
    numericIds :: Map Text Int
    numericIds = Map.fromList (zip (map graphArtifactId graphArtifacts) [0 ..])

    includedTargets :: Set.Set Text
    includedTargets = Set.fromList . map graphEdgeTo $ filter ((== resolutionIncluded) . graphEdgeResolution) graphEdges

    toArtifact :: Int -> DepGraphArtifact -> Artifact
    toArtifact numericId DepGraphArtifact{..} =
      Artifact
        { artifactNumericId = numericId
        , artifactGroupId = graphArtifactGroupId
        , artifactArtifactId = graphArtifactArtifactId
        , artifactVersion = graphArtifactVersion
        , artifactScopes = graphArtifactScopes
        , artifactOptional = graphArtifactOptional
        , artifactIsDirect = not (graphArtifactId `Set.member` includedTargets)
        }

    toEdge :: DepGraphEdge -> Maybe Edge
    toEdge DepGraphEdge{graphEdgeFrom, graphEdgeTo} =
      Edge <$> Map.lookup graphEdgeFrom numericIds <*> Map.lookup graphEdgeTo numericIds

-- | Search for maven wrappers in the closest parent directory and if found use them as a candidate command.
mavenCmdCandidates :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m CandidateAnalysisCommands
mavenCmdCandidates dir =
  mvnWrapperPath >>= \case
    Just wrapper -> pure . mkCmd $ (toText wrapper) :| ["mvn"]
    Nothing -> pure . mkCmd $ NE.singleton "mvn"
  where
    runningWindows :: Bool
    runningWindows = SysInfo.os == "mingw32"
    mkCmd :: NonEmpty Text -> CandidateAnalysisCommands
    mkCmd cmds = CandidateAnalysisCommands cmds ["-v"] $ Just MavenType
    -- Unlike with the gradle wrapper, it's not _expected_ for maven projects to use the maven wrapper.
    -- Given that, don't warn on failure to find a wrapper; only warn if we find a wrapper and it fails to execute.
    mvnWrapperPath :: (Has ReadFS sig m, Has Diagnostics sig m) => m (Maybe (Path Abs File))
    mvnWrapperPath =
      recover $
        if runningWindows
          then findFileInAncestor dir "mvnw.bat"
          else findFileInAncestor dir "mvnw"

mavenInstallPluginCmd :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> FP.FilePath -> DepGraphPlugin -> m Command
mavenInstallPluginCmd workdir pluginFilePath plugin = do
  candidates <- mavenCmdCandidates workdir
  mkAnalysisCommand candidates workdir args Never
  where
    args =
      [ "org.apache.maven.plugins:maven-install-plugin:3.0.0-M1:install-file"
      , "-DgroupId=" <> group plugin
      , "-DartifactId=" <> artifact plugin
      , "-Dversion=" <> version plugin
      , "-Dpackaging=jar"
      , "-Dfile=" <> toText pluginFilePath
      ]

-- | The aggregate command is documented
--  [here.](https://ferstl.github.io/depgraph-maven-plugin/aggregate-mojo.html)
--  We set outputDirectory explicitly so that the file is written to a known spot even if the pom file
--  overrides the build directory (See FDN-82 for more details)
mavenPluginDependenciesCmd :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> Path Abs Dir -> DepGraphPlugin -> m Command
mavenPluginDependenciesCmd workdir outputdir plugin = do
  candidates <- mavenCmdCandidates workdir
  mkAnalysisCommand candidates workdir args Never
  where
    args =
      [ group plugin <> ":" <> artifact plugin <> ":" <> version plugin <> ":aggregate"
      , -- The text format has no artifact type or classifier, so it cannot tell a
        -- jar apart from the test-jar of the same package.
        "-DgraphFormat=json"
      , -- display deps that appear multiple times in different scopes as a single node
        "-DmergeScopes"
      , -- Don't omit edges for deps appearing in multiple places in the graph
        "-DreduceEdges=false"
      , "-DshowVersions=true"
      , "-DshowGroupIds=true"
      , -- Deps that are optional in the graph will be tagged optional in the cli's output
        -- this does not exclude them from sourceUnits.
        "-DshowOptional=true"
      , "-DoutputDirectory=" <> toText outputdir
      ]

-- | The @aggregate@ goal above cannot report edges Maven resolved away as
--  duplicates (it hardcodes @NodeResolution.INCLUDED@ and has no
--  @showDuplicates@ option), so a package shared by several parents appears
--  under only one of them. The non-aggregating
--  [graph goal](https://ferstl.github.io/depgraph-maven-plugin/graph-mojo.html)
--  with @showDuplicates@ reports those edges as @OMITTED_FOR_DUPLICATE@.
mavenPluginVerboseGraphCmd :: (CandidateCommandEffs sig m, Has ReadFS sig m) => Path Abs Dir -> DepGraphPlugin -> m Command
mavenPluginVerboseGraphCmd workdir plugin = do
  candidates <- mavenCmdCandidates workdir
  mkAnalysisCommand candidates workdir args Never
  where
    args =
      [ group plugin <> ":" <> artifact plugin <> ":" <> version plugin <> ":graph"
      , "-DgraphFormat=json"
      , -- match the node identity used by the aggregate command
        "-DmergeScopes"
      , -- request Maven's verbose graph so duplicate-resolved edges are reported
        "-DshowDuplicates=true"
      , "-DoutputFileName=" <> toText verboseGraphFileName
      ]

data PluginOutput = PluginOutput
  { outArtifacts :: [Artifact]
  , outEdges :: [Edge]
  }
  deriving (Eq, Ord, Show)

instance Semigroup PluginOutput where
  PluginOutput
    { outArtifacts = p1Arts
    , outEdges = p1Edges
    }
    <> PluginOutput
      { outArtifacts = p2Arts
      , outEdges = p2Edges
      } = PluginOutput (p1Arts <> p2Arts) (p1Edges <> p2Edges)

instance Monoid PluginOutput where
  mempty = PluginOutput [] []

data Artifact = Artifact
  { artifactNumericId :: Int
  , artifactGroupId :: Text
  , artifactArtifactId :: Text
  , artifactVersion :: Text
  , artifactScopes :: [Text]
  , artifactOptional :: Bool
  , artifactIsDirect :: Bool
  }
  deriving (Eq, Ord, Show)

data Edge = Edge
  { edgeFrom :: Int
  , edgeTo :: Int
  }
  deriving (Eq, Ord, Show)

-- | The depgraph plugin's JSON format, written by both the @aggregate@ and the
-- @graph@ goal. Edges join to artifacts via the string @id@ field; the numeric
-- ids use two unrelated counters and cannot be used.
data DepGraph = DepGraph
  { graphArtifacts :: [DepGraphArtifact]
  , graphEdges :: [DepGraphEdge]
  }
  deriving (Eq, Ord, Show)

instance FromJSON DepGraph where
  parseJSON = withObject "Dependency graph" $
    \o ->
      DepGraph
        <$> (o .:? "artifacts" .!= [])
        <*> (o .:? "dependencies" .!= [])

data DepGraphArtifact = DepGraphArtifact
  { graphArtifactId :: Text
  -- ^ @group:artifact:type[:classifier]@. Unlike the group, artifact and
  -- version, this tells a jar apart from the test-jar or classifier variant
  -- of the same package.
  , graphArtifactGroupId :: Text
  , graphArtifactArtifactId :: Text
  , graphArtifactVersion :: Text
  , graphArtifactScopes :: [Text]
  , graphArtifactOptional :: Bool
  }
  deriving (Eq, Ord, Show)

instance FromJSON DepGraphArtifact where
  parseJSON = withObject "Dependency graph artifact" $
    \o ->
      DepGraphArtifact
        <$> o .: "id"
        <*> o .: "groupId"
        <*> o .: "artifactId"
        <*> o .: "version"
        <*> (o .:? "scopes" .!= [])
        <*> (o .:? "optional" .!= False)

data DepGraphEdge = DepGraphEdge
  { graphEdgeFrom :: Text
  , graphEdgeTo :: Text
  , graphEdgeResolution :: Text
  }
  deriving (Eq, Ord, Show)

instance FromJSON DepGraphEdge where
  parseJSON = withObject "Dependency graph dependency" $
    \o ->
      DepGraphEdge
        <$> o .: "from"
        <*> o .: "to"
        <*> (o .:? "resolution" .!= resolutionIncluded)

resolutionIncluded :: Text
resolutionIncluded = "INCLUDED"

resolutionOmittedForDuplicate :: Text
resolutionOmittedForDuplicate = "OMITTED_FOR_DUPLICATE"

-- | Merge @OMITTED_FOR_DUPLICATE@ edges from the per-module verbose graphs
-- into the aggregate graph; both endpoints of a duplicate already exist there.
-- @OMITTED_FOR_CONFLICT@ edges point at a losing version the build does not
-- ship, so they are skipped.
augmentWithDuplicateEdges :: DepGraph -> [DepGraph] -> DepGraph
augmentWithDuplicateEdges aggregate verboseGraphs =
  aggregate{graphEdges = graphEdges aggregate <> nubOrd (concatMap duplicateEdges verboseGraphs)}
  where
    versionsById :: DepGraph -> Map Text Text
    versionsById = Map.fromList . map (\a -> (graphArtifactId a, graphArtifactVersion a)) . graphArtifacts

    aggregateVersions :: Map Text Text
    aggregateVersions = versionsById aggregate

    aggregateEdges :: Set.Set (Text, Text)
    aggregateEdges = Set.fromList . map endpoints $ graphEdges aggregate

    endpoints :: DepGraphEdge -> (Text, Text)
    endpoints DepGraphEdge{graphEdgeFrom, graphEdgeTo} = (graphEdgeFrom, graphEdgeTo)

    duplicateEdges :: DepGraph -> [DepGraphEdge]
    duplicateEdges verbose = filter isRecoverable (graphEdges verbose)
      where
        verboseVersions :: Map Text Text
        verboseVersions = versionsById verbose

        -- Artifact ids carry no version, and a module may resolve a different
        -- version of an artifact than the one the aggregate graph reports.
        inAggregate :: Text -> Bool
        inAggregate artifactId = case (Map.lookup artifactId verboseVersions, Map.lookup artifactId aggregateVersions) of
          (Just verboseVersion, Just aggregateVersion) -> verboseVersion == aggregateVersion
          _ -> False

        isRecoverable :: DepGraphEdge -> Bool
        isRecoverable e@DepGraphEdge{graphEdgeFrom, graphEdgeTo, graphEdgeResolution} =
          graphEdgeResolution == resolutionOmittedForDuplicate
            && graphEdgeFrom /= graphEdgeTo
            && inAggregate graphEdgeFrom
            && inAggregate graphEdgeTo
            && not (endpoints e `Set.member` aggregateEdges)
