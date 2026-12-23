-- | Fpm, the fortran package manager.
module Strategy.Fpm (
  discover,
  discoverVisitor,
  mkProject,
  FpmProject,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Reader (Reader)
import Data.Aeson (ToJSON)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), manifestRoots)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipSome), findFileNamed, walkWithFilters')
import Effect.ReadFS (Has, ReadFS)
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path)
import Strategy.Fortran.FpmToml (analyzeFpmToml)
import Types (DependencyResults (..), DiscoveredProject (..), DiscoveredProjectType (FpmProjectType), GraphBreadth (Partial))

discover ::
  ( Has ReadFS sig m
  , Has Diagnostics sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject FpmProject]
discover = simpleDiscover findProjects mkProject FpmProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [FpmProject]
findProjects = walkWithFilters' discoverVisitor

-- | Root detection: the exact @fpm.toml@ manifest.
instance HasProjectRoots FpmProject where
  projectRoots _ dir files = pure (manifestRoots FpmProjectType ["fpm.toml"] dir files)

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([FpmProject], WalkStep)
discoverVisitor dir _ files = do
  let fmpSpecFile = findFileNamed "fpm.toml" files
  case (fmpSpecFile) of
    Just fpmToml -> pure ([FpmProject fpmToml dir], WalkSkipSome ["build"])
    Nothing -> pure ([], WalkContinue)

data FpmProject = FpmProject
  { fpmSpec :: Path Abs File
  , fpmSpecDir :: Path Abs Dir
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON FpmProject

instance AnalyzeProject FpmProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

mkProject :: FpmProject -> DiscoveredProject FpmProject
mkProject project =
  DiscoveredProject
    { projectType = FpmProjectType
    , projectBuildTargets = mempty
    , projectPath = fpmSpecDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => FpmProject -> m DependencyResults
getDeps project = do
  graph <- analyzeFpmToml $ fpmSpec project
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Partial
      , dependencyManifestFiles = [fpmSpec project]
      }
