{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskell #-}

module Strategy.Cargo (
  -- * Discovery and project model
  discover,
  discoverVisitor,
  findProjects,
  mkProject,
  CargoProject (..),
  getDeps,

  -- * Analysis
  analyze,

  -- * Cargo metadata types (re-exported for backward compatibility)
  CargoMetadata (..),
  Package (..),
  NodeDependency (..),
  NodeDepKind (..),
  PackageId (..),
  Resolve (..),
  ResolveNode (..),
  parsePkgId,

  -- * cargo metadata path (re-exported for backward compatibility)
  buildGraph,
  parseGitRepoUrl,
  extractGitCommitHash,
) where

import App.Fossa.Analyze.LicenseAnalyze (LicenseAnalyzeProject (licenseAnalyzeProject))
import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import App.Fossa.Config.Analyze (StrategyConfig (useGitBackedCargoLocators), UseGitBackedCargoLocators (..))
import Control.Effect.Diagnostics (Diagnostics, Has, context, errCtx, fatal, warn, (<||>))
import Control.Effect.Reader (Reader, ask)
import Control.Monad (unless)
import Data.Aeson.Types (ToJSON)
import Data.Functor (void)
import Data.Maybe (catMaybes, isJust)
import Data.String.Conversion (toText)
import Data.Text qualified as Text
import Diag.Diagnostic (renderDiagnostic)
import Discovery.Filters (AllFilters)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipAll), findFileNamed, walkWithFilters')
import Effect.Exec (Exec, execJson, execThrow)
import Effect.ReadFS (ReadFS, doesFileExist, readContentsToml)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Path (Abs, Dir, File, Path, mkRelFile, parent, parseRelFile, toFilePath, (</>))
import Strategy.Cargo.Lock (
  MissingCargoLockFile (..),
  StaticLockfileOutcome (..),
  UnparseableCargoLockFile (..),
  lockfileToDeps,
  readLockfile,
  staticLockfileOutcome,
 )
import Strategy.Cargo.MetadataCmd (
  FailedToGenLockFile (..),
  FailedToRetrieveCargoMetadata (..),
  buildGraph,
  cargoGenLockfileCmd,
  cargoMetadataCmd,
  extractGitCommitHash,
  parseGitRepoUrl,
 )
import Strategy.Cargo.Types (CargoMetadata (..), NodeDepKind (..), NodeDependency (..), Package (..), PackageId (..), Resolve (..), ResolveNode (..), parsePkgId)
import Toml.Schema qualified
import Types (Dependency (..), DependencyResults (..), DiscoveredProject (..), DiscoveredProjectType (CargoProjectType), GraphBreadth (Complete), License (License), LicenseResult (LicenseResult, licenseFile, licensesFound), LicenseType (LicenseFile, LicenseSPDX, UnknownType))

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject CargoProject]
discover = simpleDiscover findProjects mkProject CargoProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [CargoProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([CargoProject], WalkStep)
discoverVisitor dir _ files = do
  case findFileNamed "Cargo.toml" files of
    Nothing -> pure ([], WalkContinue)
    Just toml -> do
      let project =
            CargoProject
              { cargoToml = toml
              , cargoDir = dir
              }

      pure ([project], WalkSkipAll)

data CargoProject = CargoProject
  { cargoDir :: Path Abs Dir
  , cargoToml :: Path Abs File
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON CargoProject

instance AnalyzeProject CargoProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ project = do
    strategyCfg <- ask @StrategyConfig
    (graph, graphBreadth) <-
      analyzeViaLockfile (unUseGitBackedCargoLocators $ useGitBackedCargoLocators strategyCfg) project
    pure $
      DependencyResults
        { dependencyGraph = graph
        , dependencyGraphBreadth = graphBreadth
        , dependencyManifestFiles = [cargoToml project]
        }

data CargoPackage = CargoPackage
  { license :: Maybe Text.Text
  , cargoLicenseFile :: Maybe FilePath
  }
  deriving (Eq, Show)

instance Toml.Schema.FromValue CargoPackage where
  fromValue =
    Toml.Schema.parseTableFromValue $
      CargoPackage
        <$> Toml.Schema.optKey "license"
        <*> Toml.Schema.optKey "license-file"

newtype CargoToml = CargoToml
  {cargoPackage :: CargoPackage}
  deriving (Eq, Show)

instance Toml.Schema.FromValue CargoToml where
  fromValue =
    Toml.Schema.parseTableFromValue $
      CargoToml
        <$> Toml.Schema.reqKey "package"

instance LicenseAnalyzeProject CargoProject where
  licenseAnalyzeProject = analyzeLicenses . cargoToml

analyzeLicenses :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs File -> m [LicenseResult]
analyzeLicenses tomlPath = do
  pkg <- cargoPackage <$> readContentsToml tomlPath
  licensePathText <- maybe (pure Nothing) mkLicensePath (cargoLicenseFile pkg)

  -- The license-file field in Cargo.toml is relative to the dir of the
  -- Cargo.toml file. Generate an absolute path to license-file.
  let maybeLicense = license pkg
  let licenseCon = selectLicenseCon <$> maybeLicense
  pure
    [ LicenseResult
        { licenseFile = toFilePath tomlPath
        , licensesFound =
            catMaybes
              [ License <$> licenseCon <*> maybeLicense
              , License LicenseFile <$> licensePathText
              ]
        }
    ]
  where
    mkLicensePath path = case parseRelFile path of
      Just p -> pure . Just . toText $ parent tomlPath </> p
      Nothing ->
        warn ("Cannot parse 'license-file' value: " <> path)
          >> pure Nothing

    textElem c = isJust . Text.findIndex (== c)
    -- Old versions of Cargo allow '/' as a separator between SPDX values in
    -- 'license'. In that case 'license' can't be treated as a LicenseSPDX.
    selectLicenseCon licenseText =
      if textElem '/' licenseText
        then UnknownType
        else LicenseSPDX

mkProject :: CargoProject -> DiscoveredProject CargoProject
mkProject project =
  DiscoveredProject
    { projectType = CargoProjectType
    , projectBuildTargets = mempty
    , projectPath = cargoDir project
    , projectData = project
    }

getDeps :: (Has Exec sig m, Has Diagnostics sig m, Has ReadFS sig m, Has (Reader StrategyConfig) sig m) => CargoProject -> m DependencyResults
getDeps project = do
  strategyCfg <- ask @StrategyConfig
  (graph, graphBreadth) <- context "Cargo" . context "Dynamic analysis" $ analyze (unUseGitBackedCargoLocators $ useGitBackedCargoLocators strategyCfg) project
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = graphBreadth
      , dependencyManifestFiles = [cargoToml project]
      }

-- | Full (dynamic) analysis of a Cargo project: @cargo metadata@ first,
-- falling back to the static @Cargo.lock@ analyzer when metadata fails.
analyze ::
  ( Has Exec sig m
  , Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Bool ->
  CargoProject ->
  m (Graphing Dependency, GraphBreadth)
analyze emitGitBackedLocators project =
  analyzeViaMetadata emitGitBackedLocators project
    <||> analyzeViaLockfile emitGitBackedLocators project

-- | The @cargo metadata@-based analysis path. Generates a lockfile when one is
-- missing, then reads @cargo metadata@ JSON.
analyzeViaMetadata ::
  ( Has Exec sig m
  , Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Bool ->
  CargoProject ->
  m (Graphing Dependency, GraphBreadth)
analyzeViaMetadata emitGitBackedLocators (CargoProject manifestDir manifestFile) = do
  exists <- doesFileExist $ manifestDir </> $(mkRelFile "Cargo.lock")
  unless exists $
    void $
      context "Generating lockfile" $
        errCtx (FailedToGenLockFile manifestFile) $
          execThrow manifestDir cargoGenLockfileCmd
  meta <-
    errCtx (FailedToRetrieveCargoMetadata manifestFile) $
      execJson @CargoMetadata manifestDir cargoMetadataCmd
  graph <- context "Building dependency graph" $ pure (buildGraph emitGitBackedLocators meta)
  pure (graph, Complete)

-- | The static @Cargo.lock@ analysis path, shared by the dynamic fallback and
-- 'analyzeProjectStaticOnly'. A missing or unparseable lockfile is fatal.
analyzeViaLockfile ::
  ( Has ReadFS sig m
  , Has Diagnostics sig m
  ) =>
  Bool ->
  CargoProject ->
  m (Graphing Dependency, GraphBreadth)
analyzeViaLockfile emitGitBackedLocators project = do
  readRes <- readLockfile (cargoDir project)
  outcome <- either fatal pure readRes
  case staticLockfileOutcome outcome of
    StaticUseLockfile lock ->
      lockfileToDeps emitGitBackedLocators (cargoDir project) lock
    StaticMissingLockfile -> fatal (MissingCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock")))
    StaticUnparseableLockfile err -> fatal (UnparseableCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock"), renderDiagnostic err))
