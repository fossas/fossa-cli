module Strategy.ApkDatabase (
  discoverVisitor,
  mkProject,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProject, analyzeProjectStaticOnly))
import Container.OsRelease (OsInfo)
import Control.Effect.Diagnostics (Diagnostics)
import Data.Aeson (ToJSON)
import Data.String.Conversion (toText)
import Data.Text qualified as Text
import Discovery.Walk (
  WalkStep (WalkContinue),
  findFileNamed,
 )
import Effect.ReadFS (Has, ReadFS)
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path)
import Strategy.AlpineLinux.Apk (analyze)
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (AlpineDatabaseProjectType),
 )

data AlpineDatabase = AlpineDatabase
  { dbDir :: Path Abs Dir
  , dbFile :: Path Abs File
  , osInfo :: OsInfo
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON AlpineDatabase

instance AnalyzeProject AlpineDatabase where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

-- | Per-directory collector for the shared discovery walk.
discoverVisitor ::
  Applicative m =>
  OsInfo ->
  Path Abs Dir ->
  [Path Abs Dir] ->
  [Path Abs File] ->
  m ([AlpineDatabase], WalkStep)
discoverVisitor osInfo dir _ files =
  case findFileNamed "installed" files of
    Nothing -> pure ([], WalkContinue)
    Just file ->
      if (Text.isInfixOf "apk/" $ toText file)
        then pure ([AlpineDatabase dir file osInfo], WalkContinue)
        else pure ([], WalkContinue)

mkProject :: AlpineDatabase -> DiscoveredProject AlpineDatabase
mkProject project =
  DiscoveredProject
    { projectType = AlpineDatabaseProjectType
    , projectBuildTargets = mempty
    , projectPath = dbDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => AlpineDatabase -> m DependencyResults
getDeps project = do
  (graph, graphBreadth) <- analyze (dbDir project) (dbFile project) (osInfo project)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = graphBreadth
      , dependencyManifestFiles = [dbFile project]
      }
