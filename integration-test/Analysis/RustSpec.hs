{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Analysis.RustSpec (spec) where

import Analysis.FixtureExpectationUtils (
  expectProject,
  getDepResultsOf,
  withAnalysisOf,
 )
import Analysis.FixtureUtils (
  AnalysisTestFixture (..),
  FixtureArtifact (..),
  FixtureEnvironment (LocalEnvironment, NixEnv),
  getArtifact,
  performDiscoveryAndAnalyses,
 )
import App.Fossa.Analyze.Types (AnalyzeProject)
import App.Types (Mode (..))
import Control.Algebra (Has)
import Control.Effect.Lift (Lift, sendIO)
import Data.Maybe (isJust)
import Data.String.Conversion (toString)
import Discovery.Simple (cachedDiscover)
import Discovery.Walk (walkWithFilters')
import Path (Abs, Dir, File, Path, mkRelFile, reldir, toFilePath, (</>))
import Path.IO qualified as PIO
import Strategy.Cargo qualified as Cargo
import Test.Hspec (Spec, SpecWith, aroundAll, describe, it, shouldBe)
import Types (
  DependencyResults,
  DiscoveredProject,
  DiscoveredProjectType (..),
 )

rustEnv :: FixtureEnvironment
rustEnv = NixEnv ["rustc", "cargo"]

bat :: AnalysisTestFixture (Cargo.CargoProject)
bat =
  AnalysisTestFixture
    "bat"
    (\dir -> cachedDiscover CargoProjectType Cargo.mkProject dir (walkWithFilters' Cargo.discoverVisitor dir))
    LocalEnvironment
    Nothing
    $ FixtureArtifact
      "https://github.com/sharkdp/bat/archive/refs/tags/v0.18.3.tar.gz"
      [reldir|rust/bat/|]
      [reldir|bat-0.18.3//|]

fd :: AnalysisTestFixture (Cargo.CargoProject)
fd =
  AnalysisTestFixture
    "fd"
    (\dir -> cachedDiscover CargoProjectType Cargo.mkProject dir (walkWithFilters' Cargo.discoverVisitor dir))
    LocalEnvironment
    Nothing
    $ FixtureArtifact
      "https://github.com/sharkdp/fd/archive/refs/tags/v8.3.0.tar.gz"
      [reldir|rust/fd/|]
      [reldir|fd-8.3.0/|]

-- | Metadata is the default analysis; this removes @Cargo.lock@ so
-- @cargo generate-lockfile@ and @cargo metadata@ must run.
batMetadataMissingLock :: AnalysisTestFixture (Cargo.CargoProject)
batMetadataMissingLock =
  bat
    { testName = "bat (metadata default, missing Cargo.lock)"
    , environment = rustEnv
    }

lockfilePath :: Path Abs Dir -> Path Abs File
lockfilePath projectDir = projectDir </> $(mkRelFile "Cargo.lock")

-- | The assertions every fixture suite shares: the project is discovered and
-- produces dependency results.
fixtureExpectations :: SpecWith ([(DiscoveredProject Cargo.CargoProject, DependencyResults)], Path Abs Dir)
fixtureExpectations = do
  it "should find targets" $ \(result, projectDir) ->
    expectProject (CargoProjectType, projectDir) result
  it "should have some dependency results" $ \(result, projectDir) ->
    isJust (getDepResultsOf result (CargoProjectType, projectDir)) `shouldBe` True

-- | These fixtures run in 'LocalEnvironment': where @cargo@ is on PATH the
-- metadata default analyzes them, otherwise the Cargo.lock fallback does.
dynamicFixtureSuite :: AnalysisTestFixture (Cargo.CargoProject) -> Spec
dynamicFixtureSuite fixture =
  aroundAll (withAnalysisOf NonStrict fixture) $
    describe (toString $ testName fixture) fixtureExpectations

removeLockfile :: Path Abs File -> IO ()
removeLockfile = PIO.removeFile

-- | Run an analysis after removing the project's @Cargo.lock@, which exercises
-- the default @cargo generate-lockfile@ + @cargo metadata@ path and requires
-- the rust toolchain environment.
withAnalysisOfAfterLockfileRemoval ::
  (Has (Lift IO) sig m, AnalyzeProject a, MonadFail m) =>
  AnalysisTestFixture a ->
  (([(DiscoveredProject a, DependencyResults)], Path Abs Dir) -> m b) ->
  m ()
withAnalysisOfAfterLockfileRemoval testFixture runTest = do
  extractedDir <- getArtifact (artifact testFixture)
  let projectDir = extractedDir </> scopedDir (artifact testFixture)
  lockExists <- sendIO $ PIO.doesFileExist (lockfilePath projectDir)
  if lockExists
    then sendIO $ removeLockfile (lockfilePath projectDir)
    else fail $ "expected Cargo.lock in " <> toFilePath projectDir <> ", but it was not found"
  res <- performDiscoveryAndAnalyses extractedDir testFixture NonStrict
  _ <- runTest (res, projectDir)
  sendIO $ PIO.removeDirRecur extractedDir

metadataFixtureSuite :: AnalysisTestFixture (Cargo.CargoProject) -> Spec
metadataFixtureSuite fixture =
  aroundAll (withAnalysisOfAfterLockfileRemoval fixture) $
    describe (toString $ testName fixture) fixtureExpectations

spec :: Spec
spec = do
  dynamicFixtureSuite bat
  dynamicFixtureSuite fd
  metadataFixtureSuite batMetadataMissingLock

-- The dependency number can change as the dependency tree for following changes,
-- This is ramification of how `rust` builds are analyzed.
--
-- testSuiteDepResultSummary bat CargoProjectType (DependencyResultsSummary 146 29 268 1 Complete)
-- testSuiteDepResultSummary fd CargoProjectType (DependencyResultsSummary 74 25 145 1 Complete)
