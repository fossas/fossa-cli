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
import Control.Effect.Diagnostics (Diagnostics, Has, fatalText, warn)
import Control.Effect.Reader (Reader)
import Data.Aeson (ToJSON)
import Data.Either (fromRight)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..))
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue, WalkSkipAll),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Exec (Exec)
import Effect.ReadFS (ReadFS, ReadFSErr, readContentsBSLimit')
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

-- | Read the start of a Kconfig @.config@ and parse the Buildroot release
-- from its header, keeping the two non-release outcomes apart: 'Left' is a
-- read failure — uncertainty — and 'Right Nothing' a file that read fine and
-- is not a Buildroot config, a definite negative. 'readRelease' collapses
-- both to 'Nothing' for detection's fail-closed rule; the roots instance
-- needs the distinction (it fails open on uncertainty but refuses definite
-- negatives).
readConfigHeader :: Has ReadFS sig m => Path Abs File -> m (Either ReadFSErr (Maybe Text))
readConfigHeader config = do
  contents <- readContentsBSLimit' config 4096
  pure $ fmap (parseBuildrootRelease . decodeUtf8With lenientDecode) contents

-- | Any Kconfig @.config@ starts with the same comment block; only Buildroot's names itself
-- there, which also rules out the kernel and U-Boot configs under the build directory.
-- The header is in the first few lines, so only the start of the file is read.
readRelease :: Has ReadFS sig m => Path Abs File -> m (Maybe Text)
readRelease config = fromRight Nothing <$> readConfigHeader config

-- | Extracts @2025.02.18@ from a line of the form @# Buildroot 2025.02.18 Configuration@.
parseBuildrootRelease :: Text -> Maybe Text
parseBuildrootRelease = listToMaybe . mapMaybe fromHeader . take 5 . Text.lines
  where
    fromHeader :: Text -> Maybe Text
    fromHeader line = do
      release <- Text.stripSuffix " Configuration" =<< Text.stripPrefix "# Buildroot " (Text.strip line)
      if Text.null release then Nothing else Just release

-- | Root detection: the same file signals as discovery (a @.config@ plus a
-- @Makefile@ in one directory) plus the fail-closed header check, which
-- gates root EXISTENCE: a Buildroot header makes the directory a root; a
-- definite header mismatch (parsed fine, not a Buildroot config) refuses
-- it, exactly as discovery does — a kernel or U-Boot @.config@ is never
-- claimed. A READ failure fails open: the root is claimed with a
-- diagnostic. The two compose: no root at all on definite mismatch, a root
-- on uncertainty.
instance HasProjectRoots BuildrootProject where
  projectRoots _ dir files = case (findFileNamed ".config" files, findFileNamed "Makefile" files) of
    (Just config, Just _) -> do
      header <- readConfigHeader config
      case header of
        Left err -> do
          warn err
          pure [ProjectRoot dir BuildrootProjectType config]
        Right Nothing -> pure []
        Right (Just _) -> pure [ProjectRoot dir BuildrootProjectType config]
    _ -> pure []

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
