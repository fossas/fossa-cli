module Strategy.Python.Setuptools (
  discover,
  findProjects,
  getDeps,
  getDepsStatically,
  mkProject,
  SetuptoolsProject (..),
  discoverVisitor,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Effect.Diagnostics (Diagnostics, context)
import Control.Effect.Diagnostics qualified as Diag
import Control.Effect.Reader (Reader)
import Data.Aeson (ToJSON)
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), manifestRoots)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue),
  fileName,
  findFileNamed,
  walkWithFilters',
 )
import Effect.Exec (Exec)
import Effect.ReadFS (Has, ReadFS)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Path (Abs, Dir, File, Path)
import Strategy.Python.Pip (PythonPackage, getPackages)
import Strategy.Python.ReqTxt qualified as ReqTxt
import Strategy.Python.SetupPy qualified as SetupPy
import Types (
  Dependency,
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (SetuptoolsProjectType),
  GraphBreadth (Partial),
 )

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject SetuptoolsProject]
discover = simpleDiscover findProjects mkProject SetuptoolsProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [SetuptoolsProject]
findProjects = walkWithFilters' discoverVisitor

-- | Root detection: the exact @setup.py@ manifest. @setup.cfg@ is a companion
-- config, never a discovery trigger on its own; the @requirements*.txt@ signal
-- is a suffix match left to a later wave.
instance HasProjectRoots SetuptoolsProject where
  projectRoots _ dir files = pure (manifestRoots SetuptoolsProjectType ["setup.py"] dir files)

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([SetuptoolsProject], WalkStep)
discoverVisitor dir _ files = do
  let reqTxtFiles =
        filter
          (\f -> "req" `isInfixOf` fileName f && ".txt" `isSuffixOf` fileName f)
          files

  let setupPyFile = findFileNamed "setup.py" files
  let setupCfgFile = findFileNamed "setup.cfg" files

  let project =
        SetuptoolsProject
          { setuptoolsReqTxt = reqTxtFiles
          , setuptoolsSetupPy = setupPyFile
          , setuptoolsSetupCfg = setupCfgFile
          , setuptoolsDir = dir
          }

  case (reqTxtFiles, setupPyFile) of
    ([], Nothing) -> pure ([], WalkContinue)
    _ -> pure ([project], WalkContinue)

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m, Has Exec sig m) => SetuptoolsProject -> m DependencyResults
getDeps project = do
  packages <- getPackages (setuptoolsDir project)
  graph <-
    context "Setuptools" $
      Diag.combineSuccessful @Text @Text
        "Analysis failed for all requirements.txt/setup.py in the project"
        "Failed to parse python file"
        (analyzers packages project)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Partial
      , dependencyManifestFiles = maybeToList (setuptoolsSetupPy project) ++ setuptoolsReqTxt project
      }

getDepsStatically :: (Has ReadFS sig m, Has Diagnostics sig m) => SetuptoolsProject -> m DependencyResults
getDepsStatically project = do
  graph <-
    context "Setuptools" $
      Diag.combineSuccessful @Text @Text
        "Analysis failed for all requirements.txt/setup.py in the project"
        "Failed to parse python file"
        (analyzers Nothing project)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Partial
      , dependencyManifestFiles = maybeToList (setuptoolsSetupPy project) ++ setuptoolsReqTxt project
      }

-- Projects are discovered when they have requirements.txt files OR a setup.py
-- (see 'findProjects'), so setup.py is only analyzed when it actually exists;
-- otherwise every requirements.txt-only project would warn about a missing
-- setup.py.
analyzers :: (Has ReadFS sig m, Has Diagnostics sig m) => Maybe ([PythonPackage]) -> SetuptoolsProject -> [m (Graphing Dependency)]
analyzers packages project =
  analyzeReqTxts packages project
    : maybeToList (analyzeSetupPy packages project <$> setuptoolsSetupPy project)

analyzeReqTxts :: (Has ReadFS sig m, Has Diagnostics sig m) => Maybe ([PythonPackage]) -> SetuptoolsProject -> m (Graphing Dependency)
analyzeReqTxts packages project = context "Analyzing requirements.txt files" $ do
  mconcat <$> traverse (ReqTxt.analyze' packages) (setuptoolsReqTxt project)

analyzeSetupPy :: (Has ReadFS sig m, Has Diagnostics sig m) => Maybe ([PythonPackage]) -> SetuptoolsProject -> Path Abs File -> m (Graphing Dependency)
analyzeSetupPy packages project setupPy = context "Analyzing setup.py" $ SetupPy.analyze' packages setupPy (setuptoolsSetupCfg project)

data SetuptoolsProject = SetuptoolsProject
  { setuptoolsReqTxt :: [Path Abs File]
  , setuptoolsSetupPy :: Maybe (Path Abs File)
  , setuptoolsSetupCfg :: Maybe (Path Abs File)
  , setuptoolsDir :: Path Abs Dir
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON SetuptoolsProject

instance AnalyzeProject SetuptoolsProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDepsStatically

mkProject :: SetuptoolsProject -> DiscoveredProject SetuptoolsProject
mkProject project =
  DiscoveredProject
    { projectType = SetuptoolsProjectType
    , projectBuildTargets = mempty
    , projectPath = setuptoolsDir project
    , projectData = project
    }
