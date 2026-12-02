module Strategy.Buildroot (
  discover,
  discoverVisitor,
  findProjects,
  mkProject,
  getDeps,
  parseBuildrootRelease,
  BuildrootProject (..),
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Effect.Diagnostics (Diagnostics, Has, fatalText)
import Control.Effect.Reader (Reader)
import Data.Aeson (ToJSON)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Discovery.Filters (AllFilters)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue, WalkSkipAll),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Exec (Exec)
import Effect.ReadFS (ReadFS, readContentsBSLimit')
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path)
import Strategy.Buildroot.ShowInfo (BuildrootRelease (..))
import Strategy.Buildroot.ShowInfo qualified as ShowInfo
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (BuildrootProjectType),
  GraphBreadth (Complete),
 )

-- | A configured Buildroot build directory: either the Buildroot tree itself (in-tree build)
-- or an @O=@ output directory, which holds a generated @Makefile@ wrapper.
data BuildrootProject = BuildrootProject
  { buildrootDir :: Path Abs Dir
  , buildrootConfig :: Path Abs File
  , buildrootRelease :: Text
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON BuildrootProject

instance AnalyzeProject BuildrootProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = const $ fatalText "Cannot analyze Buildroot project statically."

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject BuildrootProject]
discover = simpleDiscover findProjects mkProject BuildrootProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [BuildrootProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: Has ReadFS sig m => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([BuildrootProject], WalkStep)
discoverVisitor dir _ files =
  case (findFileNamed ".config" files, findFileNamed "Makefile" files) of
    (Just config, Just _) -> do
      release <- readRelease config
      case release of
        Nothing -> pure ([], WalkContinue)
        Just releaseVersion -> do
          let project =
                BuildrootProject
                  { buildrootDir = dir
                  , buildrootConfig = config
                  , buildrootRelease = releaseVersion
                  }
          -- The build directory holds the extracted sources, host tools and the rootfs tree
          -- of every package, so nothing below it is part of the project itself.
          pure ([project], WalkSkipAll)
    _ -> pure ([], WalkContinue)

-- | Any Kconfig @.config@ starts with the same comment block; only Buildroot's names itself
-- there, which also rules out the kernel and U-Boot configs under the build directory.
-- The header is in the first few lines, so only the start of the file is read.
readRelease :: Has ReadFS sig m => Path Abs File -> m (Maybe Text)
readRelease config = do
  contents <- readContentsBSLimit' config 4096
  pure $ either (const Nothing) (parseBuildrootRelease . decodeUtf8With lenientDecode) contents

-- | Extracts @2025.02.18@ from a line of the form @# Buildroot 2025.02.18 Configuration@.
parseBuildrootRelease :: Text -> Maybe Text
parseBuildrootRelease = listToMaybe . mapMaybe fromHeader . take 5 . Text.lines
  where
    fromHeader :: Text -> Maybe Text
    fromHeader line = do
      release <- Text.stripSuffix " Configuration" =<< Text.stripPrefix "# Buildroot " (Text.strip line)
      if Text.null release then Nothing else Just release

mkProject :: BuildrootProject -> DiscoveredProject BuildrootProject
mkProject project =
  DiscoveredProject
    { projectType = BuildrootProjectType
    , projectBuildTargets = mempty
    , projectPath = buildrootDir project
    , projectData = project
    }

getDeps :: (Has Exec sig m, Has Diagnostics sig m) => BuildrootProject -> m DependencyResults
getDeps project = do
  graph <- ShowInfo.analyze (BuildrootRelease $ buildrootRelease project) (buildrootDir project)
  pure
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [buildrootConfig project]
      }
