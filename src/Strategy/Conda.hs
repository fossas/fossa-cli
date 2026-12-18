{-# LANGUAGE RecordWildCards #-}

module Strategy.Conda (
  discover,
  discoverVisitor,
  mkProject,
  CondaProject,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import App.Util (guardStrictMode)
import Control.Effect.Diagnostics (
  Diagnostics,
  Has,
  ToDiagnostic (..),
  fatalText,
  recover,
  warnOnErr,
 )
import Control.Effect.Reader (Reader, ask)
import Data.Aeson (ToJSON)
import Data.String.Conversion (toText)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), manifestRoots)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue, WalkSkipAll),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Exec (Exec, GetDepsEffs)
import Effect.Logger (Logger, logDebug, pretty)
import Effect.ReadFS (ReadFS)
import Errata (Errata (..))
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path)
import Strategy.Conda.CondaEnvCreate qualified as CondaEnvCreate
import Strategy.Conda.EnvironmentYml qualified as EnvironmentYml
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (CondaProjectType),
  GraphBreadth (Complete),
 )

data DynamicAnalysisFailed = DynamicAnalysisFailed

instance ToDiagnostic DynamicAnalysisFailed where
  renderDiagnostic DynamicAnalysisFailed =
    Errata (Just "Dynamic analysis via 'conda env create' failed") [] Nothing

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject CondaProject]
discover = simpleDiscover findProjects mkProject CondaProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [CondaProject]
findProjects = walkWithFilters' discoverVisitor

-- | Root detection: the exact @environment.yml@ manifest.
instance HasProjectRoots CondaProject where
  projectRoots _ dir files = pure (manifestRoots CondaProjectType ["environment.yml"] dir files)

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([CondaProject], WalkStep)
discoverVisitor dir _ files = do
  case findFileNamed "environment.yml" files of
    Nothing -> pure ([], WalkContinue)
    Just envYml -> do
      let project =
            CondaProject
              { condaDir = dir
              , condaEnvironmentYml = envYml
              }
      pure ([project], WalkSkipAll) -- Once we find an environment.yml file, skip the rest of the walk

data CondaProject = CondaProject
  { condaDir :: Path Abs Dir
  , condaEnvironmentYml :: Path Abs File
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON CondaProject

instance AnalyzeProject CondaProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = const $ fatalText "Cannot analyze Conda project statically."

mkProject :: CondaProject -> DiscoveredProject CondaProject
mkProject project =
  DiscoveredProject
    { projectType = CondaProjectType
    , projectBuildTargets = mempty
    , projectPath = condaDir project
    , projectData = project
    }

-- Prefer analyzeCondaEnvCreate over analyzeEnvironmentYml, results shoudln't be combined, it's either/or.
-- There might be a dep with a version spec in an environment.yml file: i.e. conda+foo$1.2.*, and perhaps
-- the same dep resolved to a known version in the users virtual environment: i.e. conda+'conda-forge':foo$1.2.4 (we get that from conda env create).
-- If we combined the results then we would include both of those deps in the result, which is not correct behavior.
getDeps :: (GetDepsEffs sig m, Has Logger sig m) => CondaProject -> m DependencyResults
getDeps project = do
  mode <- ask
  dynamicResult <- recover . warnOnErr DynamicAnalysisFailed $ analyzeCondaEnvCreate project
  case dynamicResult of
    Just result -> pure result
    Nothing -> do
      logDebug $ pretty $ "Dynamic analysis via 'conda env create' failed for project at " <> toText (condaDir project) <> ". Falling back to static analysis of environment.yml."
      guardStrictMode mode (analyzeEnvironmentYml project)

analyzeCondaEnvCreate :: (Has Exec sig m, Has Diagnostics sig m) => CondaProject -> m DependencyResults
analyzeCondaEnvCreate CondaProject{..} = do
  graph <- CondaEnvCreate.analyze condaDir condaEnvironmentYml
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [condaEnvironmentYml]
      }

analyzeEnvironmentYml :: (Has Exec sig m, Has ReadFS sig m, Has Diagnostics sig m) => CondaProject -> m DependencyResults
analyzeEnvironmentYml project = do
  (graph, breadth) <- EnvironmentYml.analyze . condaEnvironmentYml $ project
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = breadth
      , dependencyManifestFiles = [condaEnvironmentYml project]
      }
