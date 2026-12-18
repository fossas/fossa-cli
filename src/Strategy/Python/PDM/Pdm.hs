module Strategy.Python.PDM.Pdm (
  discover,
  analyze,
  discoverVisitor,
  mkProject,
  PdmProject (..),
) where

import Control.Effect.Diagnostics (Diagnostics)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text, isPrefixOf)
import DepTypes (
  DepEnvironment (..),
  DepType (PipType, URLType, UnresolvedPathType),
  Dependency (..),
  VerConstraint,
 )
import Effect.ReadFS (Has, ReadFS, readContentsToml)
import Graphing (Graphing, directs)
import Path (Abs, Dir, File, Path)
import Strategy.Python.PDM.PdmLock (buildGraph)
import Strategy.Python.Poetry.PyProject (PyProject (..), PyProjectMetadata (..), PyProjectPdm (..), PyProjectTool (..))
import Strategy.Python.Util (Req (..), toConstraint)
import Text.URI qualified as URI

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Effect.Reader (Reader)
import Data.Aeson (ToJSON)
import Data.Maybe (isNothing)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), manifestRoots)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipSome), findFileNamed, walkWithFilters')
import GHC.Generics (Generic)
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (PdmProjectType),
  GraphBreadth (Complete, Partial),
 )

discover ::
  ( Has ReadFS sig m
  , Has Diagnostics sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject PdmProject]
discover = simpleDiscover findProjects mkProject PdmProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [PdmProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([PdmProject], WalkStep)
discoverVisitor dir _ files = do
  let pyprojectFile = findFileNamed "pyproject.toml" files
  let pdmlockFile = findFileNamed "pdm.lock" files

  -- TODO: The existence if a pyproject.toml should not be enough to conclude this is a PDM project.
  -- uv/poetry/pixi projects also use a pyproject.toml, and we don't want to incorrectly report them as PDM projects
  -- See https://fossa.atlassian.net/browse/ANE-2316
  let uvlockFile = findFileNamed "uv.lock" files
  let poetrylockFile = findFileNamed "poetry.lock" files
  let pixilockFile = findFileNamed "pixi.lock" files
  case (uvlockFile, poetrylockFile, pixilockFile) of
    (Nothing, Nothing, Nothing) -> case pyprojectFile of
      Just pyprojectToml -> pure ([PdmProject pyprojectToml pdmlockFile dir], WalkSkipSome [".venv"])
      Nothing -> pure ([], WalkContinue)
    _ -> pure ([], WalkContinue)

-- | Root detection: the exact @pyproject.toml@ manifest, filename-only and
-- coarse by design — no @tool.pdm@ content check here. Root existence is
-- filename-coarse; discovery does the fine work. Shared with Poetry: both
-- claim @pyproject.toml@, and the cross-strategy dedup collapses them to one
-- root.
instance HasProjectRoots PdmProject where
  projectRoots _ dir files = pure (manifestRoots PdmProjectType ["pyproject.toml"] dir files)

data PdmProject = PdmProject
  { pyproject :: Path Abs File
  , pdmlock :: Maybe (Path Abs File)
  , pdmDir :: Path Abs Dir
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON PdmProject

instance AnalyzeProject PdmProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

mkProject :: PdmProject -> DiscoveredProject PdmProject
mkProject project =
  DiscoveredProject
    { projectType = PdmProjectType
    , projectBuildTargets = mempty
    , projectPath = pdmDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => PdmProject -> m DependencyResults
getDeps project = do
  graph <- analyze (pyproject project) (pdmlock project)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = if isNothing (pdmlock project) then Partial else Complete
      , dependencyManifestFiles = [pyproject project]
      }

analyze ::
  ( Has ReadFS sig m
  , Has Diagnostics sig m
  ) =>
  Path Abs File ->
  Maybe (Path Abs File) ->
  m (Graphing Dependency)
analyze pyProjectToml pdmLockFile = do
  pyproject <- readContentsToml pyProjectToml

  -- According to PDM, optional dependencies are not
  -- prod dependencies, and they are not installed when,
  -- '--prod' flag is used with 'pdm install' command.
  -- https://github.com/pdm-project/pdm/pull/394/files
  --
  -- Moreover, by default, optional dependencies are not
  -- installed.
  let (prodReqs, optsReqs) = reqsFromPyProject pyproject
  let otherReqs = reqsFromPdmMetadata pyproject
  let devReqs = optsReqs <> otherReqs

  case pdmLockFile of
    Nothing ->
      pure . directs $
        (toDependency EnvProduction <$> prodReqs)
          ++ (toDependency EnvDevelopment <$> devReqs)
    Just pdmLockFile' -> do
      pdmLock <- readContentsToml pdmLockFile'
      pure $ buildGraph prodReqs devReqs pdmLock

toDependency :: DepEnvironment -> Req -> Dependency
toDependency env req =
  Dependency
    { dependencyType = reqDepType req
    , dependencyName = reqDepName req
    , dependencyVersion = reqDepVersion req
    , dependencyLocations = mempty
    , dependencyEnvironments = Set.singleton env
    , dependencyTags = mempty
    }

reqDepName :: Req -> Text
reqDepName (NameReq name _ _ _) = name
reqDepName (UrlReq name _ url _) =
  if "file://" `isPrefixOf` URI.render url
    then name
    else URI.render url

reqDepType :: Req -> DepType
reqDepType (NameReq{}) = PipType
reqDepType (UrlReq _ _ url _) =
  if "file://" `isPrefixOf` URI.render url
    then UnresolvedPathType
    else URLType

reqDepVersion :: Req -> Maybe VerConstraint
reqDepVersion (UrlReq{}) = Nothing
reqDepVersion (NameReq _ _ Nothing _) = Nothing
reqDepVersion (NameReq _ _ (Just ver) _) = Just . toConstraint $ ver

reqsFromPdmMetadata :: PyProject -> [Req]
reqsFromPdmMetadata pr = case pyprojectTool pr of
  Nothing -> mempty
  Just (PyProjectTool{pyprojectPdm}) -> case pyprojectPdm of
    Nothing -> mempty
    Just (PyProjectPdm{pdmDevDependencies}) -> case pdmDevDependencies of
      Nothing -> mempty
      Just reqs -> concat . Map.elems $ reqs

reqsFromPyProject :: PyProject -> ([Req], [Req])
reqsFromPyProject pr = case pyprojectProject pr of
  Nothing -> mempty
  Just p -> case (pyprojectDependencies p, pyprojectOptionalDependencies p) of
    (Nothing, Nothing) -> mempty
    (Just reqs, Nothing) -> (reqs, [])
    (Just reqs, Just optsReqs) -> (reqs, concat . Map.elems $ optsReqs)
    (Nothing, Just optsReqs) -> ([], concat . Map.elems $ optsReqs)
