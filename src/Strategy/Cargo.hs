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
import Control.Effect.Diagnostics (Diagnostics, Has, context, errCtx, errorBoundary, fatal, warn)
import Control.Effect.Reader (Reader, ask)
import Control.Monad (unless)
import Data.Aeson.Types (ToJSON)
import Data.Functor (void)
import Data.Maybe (catMaybes, isJust)
import Data.String.Conversion (toText)
import Data.Text qualified as Text
import Diag.Diagnostic (renderDiagnostic)
import Diag.Result (Result (Failure, Success), renderFailureWithoutWarnings)
import Discovery.Filters (AllFilters)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipAll), findFileNamed, walkWithFilters')
import Effect.Exec (Exec, execJson, execThrow)
import Effect.Logger (Pretty (pretty), renderIt)
import Effect.ReadFS (ReadFS, doesFileExist, readContentsToml)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Path (Abs, Dir, File, Path, mkRelFile, parent, parseRelFile, toFilePath, (</>))
import Strategy.Cargo.Lock (
  FailedToParseCargoLockFile (..),
  FailedToReadCargoLockFile (..),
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
  RegeneratedUnparseableLockFile (..),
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
    readRes <- readLockfile (cargoDir project)
    outcome <- either fatal pure readRes
    case staticLockfileOutcome outcome of
      StaticUseLockfile lock -> do
        (graph, graphBreadth) <- lockfileToDeps (unUseGitBackedCargoLocators $ useGitBackedCargoLocators strategyCfg) (cargoDir project) lock
        pure $
          DependencyResults
            { dependencyGraph = graph
            , dependencyGraphBreadth = graphBreadth
            , dependencyManifestFiles = [cargoToml project]
            }
      StaticMissingLockfile -> fatal (MissingCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock")))
      StaticUnparseableLockfile err -> fatal (UnparseableCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock"), renderDiagnostic err))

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

-- | Full (dynamic) analysis of a Cargo project (lockfile-first, falling back to @cargo metadata@).
analyze ::
  ( Has Exec sig m
  , Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Bool ->
  CargoProject ->
  m (Graphing Dependency, GraphBreadth)
analyze emitGitBackedLocators project = do
  lockParsed <- readLockfile (cargoDir project)
  case lockParsed of
    Left readErr ->
      warn (FailedToReadCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock"), renderDiagnostic readErr))
        >> analyzeViaMetadata emitGitBackedLocators project False
    Right Nothing -> analyzeViaMetadata emitGitBackedLocators project False
    Right (Just (Right lock)) -> lockfileToDeps emitGitBackedLocators (cargoDir project) lock
    Right (Just (Left err)) ->
      warn (FailedToParseCargoLockFile (cargoDir project </> $(mkRelFile "Cargo.lock"), renderDiagnostic err))
        >> analyzeViaMetadata emitGitBackedLocators project True

-- | The @cargo metadata@-based analysis path. When @corruptLock@ is set (the
-- local lockfile exists but our parser rejected it), a @cargo metadata@
-- failure regenerates the lock from the manifest and retries once --
-- regeneration is deliberately gated on cargo failing too, since a lockfile
-- our parser alone rejects may still be valid for cargo and must not be
-- rewritten.
analyzeViaMetadata ::
  ( Has Exec sig m
  , Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Bool ->
  CargoProject ->
  Bool ->
  m (Graphing Dependency, GraphBreadth)
analyzeViaMetadata emitGitBackedLocators (CargoProject manifestDir manifestFile) corruptLock = do
  exists <- doesFileExist $ manifestDir </> $(mkRelFile "Cargo.lock")
  unless exists $
    void $
      context "Generating lockfile" $
        errCtx (FailedToGenLockFile manifestFile) $
          execThrow manifestDir cargoGenLockfileCmd
  meta <- case corruptLock of
    False -> fetchMetadata
    True -> do
      -- errorBoundary (not recover) so the cargo metadata failure can be
      -- rendered into the regeneration warning; recover would turn it into an
      -- IgnoredErrGroup that renderSuccess filters out, masking the cause.
      attempted <- errorBoundary fetchMetadata
      case attempted of
        Success _ m -> pure m
        Failure _ errGroup ->
          context "Regenerating unparseable lockfile" $ do
            -- The Failure's own warning list is dropped: those warnings
            -- belong to the failed action. fetchMetadata emits none anyway.
            let reason = renderIt (renderFailureWithoutWarnings errGroup (pretty ("cargo metadata failed" :: Text.Text)))
            warn (RegeneratedUnparseableLockFile (manifestDir </> $(mkRelFile "Cargo.lock"), reason))
            void $ errCtx (FailedToGenLockFile manifestFile) $ execThrow manifestDir cargoGenLockfileCmd
            fetchMetadata
  graph <- context "Building dependency graph" $ pure (buildGraph emitGitBackedLocators meta)
  pure (graph, Complete)
  where
    fetchMetadata =
      errCtx (FailedToRetrieveCargoMetadata manifestFile) $
        execJson @CargoMetadata manifestDir cargoMetadataCmd
