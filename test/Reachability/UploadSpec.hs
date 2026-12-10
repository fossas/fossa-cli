{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Reachability.UploadSpec (spec) where

import App.Fossa.Analyze.Project (ProjectResult (..), PublishedGraph (PublishedGraph), RawGraph (RawGraph))
import App.Fossa.Analyze.Types (
  DiscoveredProjectIdentifier (..),
  DiscoveredProjectScan (..),
  SourceUnitReachabilityAttempt (..),
 )
import App.Fossa.Reachability.Types (ReachabilityConfig)
import App.Fossa.Reachability.Upload (
  analyzeForReachability,
  callGraphOf,
  dependenciesOf,
  onlyFoundUnits,
 )
import Control.Carrier.Reader (ReaderC, runReader)
import Data.Set qualified as Set
import Diag.Result (Result (Success))
import Path (
  Abs,
  Dir,
  Path,
  Rel,
  mkRelDir,
  (</>),
 )
import Path.IO qualified as PIO
import Srclib.Types (
  Locator (..),
  SourceUnit (..),
 )
import Test.Effect (it', shouldBe')
import Test.Fixtures qualified as Fixture
import Test.Hspec (Spec, describe, it, shouldBe)
import Types (DiscoveredProjectType (..), GraphBreadth (..))

spec :: Spec
spec = do
  dependenciesOfSpec
  callGraphOfSpec
  analyzeForReachabilitySpec

dependenciesOfSpec :: Spec
dependenciesOfSpec = describe "dependenciesOf" $
  it "should get dependencies" $ do
    let seen = Set.fromList $ dependenciesOf sourceUnit
    let expected =
          Set.fromList
            [ Locator "mvn" "com.github.seancfoley:ipaddress" (Just "5.4.0")
            , Locator "mvn" "com.github.spotbugs:spotbugs-annotations" (Just "4.8.3")
            , Locator "mvn" "org.apache.logging.log4j:log4j-core" (Just "2.22.1")
            ]
    expected `shouldBe` seen

run :: ReaderC ReachabilityConfig m a -> m a
run = runReader (mempty :: ReachabilityConfig)

callGraphOfSpec :: Spec
callGraphOfSpec = describe "callGraphOf" $ do
  it' "should return SkippedMissingDependencyAnalysis if project was skipped" $ do
    dir <- (</> sampleMavenProjectDir) <$> PIO.getCurrentDir
    let (dps, dpi) = skippedProject dir
    res <- run $ callGraphOf dps
    res `shouldBe'` (SourceUnitReachabilitySkippedMissingDependencyAnalysis dpi)

  it' "should return SkippedMissingDependencyAnalysis if project was skipped due to default filtering" $ do
    dir <- (</> sampleMavenProjectDir) <$> PIO.getCurrentDir
    let (dps, dpi) = skippedProjectByDefaultFilter dir
    res <- run $ callGraphOf dps
    res `shouldBe'` (SourceUnitReachabilitySkippedMissingDependencyAnalysis dpi)

  it' "should return SkippedPartialGraph if graph depth is partial" $ do
    dir <- (</> sampleMavenProjectDir) <$> PIO.getCurrentDir
    let (dps, dpi) = (mavenPartialScan dir)
    res <- run $ callGraphOf dps
    res `shouldBe'` SourceUnitReachabilitySkippedPartialGraph dpi

  it' "should return SkippedNotSupported for non-mvn or gradle project" $ do
    dir <- (</> sampleMavenProjectDir) <$> PIO.getCurrentDir
    let (dps, dpi) = (poetryCompleteScan dir)
    res <- run $ callGraphOf dps
    res `shouldBe'` (SourceUnitReachabilitySkippedNotSupported dpi)

analyzeForReachabilitySpec :: Spec
analyzeForReachabilitySpec =
  describe "analyzeForReachability" $
    it' "should return analyzed reachability unit" $ do
      dir <- (</> sampleMavenProjectDir) <$> PIO.getCurrentDir
      analyzed <-
        run $
          analyzeForReachability
            [ fst $ skippedProject dir
            , fst $ skippedProjectByDefaultFilter dir
            , fst $ mavenPartialScan dir
            , fst $ poetryCompleteScan dir
            ]
      (onlyFoundUnits analyzed) `shouldBe'` []

sourceUnit :: SourceUnit
sourceUnit = (head Fixture.sourceUnits){sourceUnitBuild = Just Fixture.sourceUnitBuildMaven}

sampleMavenProjectDir :: Path Rel Dir
sampleMavenProjectDir = $(mkRelDir "test/Reachability/testdata/maven-default/")

skippedProject :: Path Abs Dir -> (DiscoveredProjectScan, DiscoveredProjectIdentifier)
skippedProject dir =
  ( SkippedDueToProvidedFilter dpi
  , dpi
  )
  where
    dpi :: DiscoveredProjectIdentifier
    dpi = DiscoveredProjectIdentifier dir MavenProjectType

skippedProjectByDefaultFilter :: Path Abs Dir -> (DiscoveredProjectScan, DiscoveredProjectIdentifier)
skippedProjectByDefaultFilter dir =
  ( SkippedDueToDefaultFilter dpi
  , dpi
  )
  where
    dpi :: DiscoveredProjectIdentifier
    dpi = DiscoveredProjectIdentifier dir MavenProjectType

mavenPartialScan :: Path Abs Dir -> (DiscoveredProjectScan, DiscoveredProjectIdentifier)
mavenPartialScan dir = mkDiscoveredProjectScan MavenProjectType dir Partial

poetryCompleteScan :: Path Abs Dir -> (DiscoveredProjectScan, DiscoveredProjectIdentifier)
poetryCompleteScan dir = mkDiscoveredProjectScan PoetryProjectType dir Complete

mkDiscoveredProjectScan :: DiscoveredProjectType -> Path Abs Dir -> GraphBreadth -> (DiscoveredProjectScan, DiscoveredProjectIdentifier)
mkDiscoveredProjectScan projectType dir breadth =
  ( Scanned
      dpi
      ( Success
          []
          (ProjectResult projectType dir (RawGraph mempty) (PublishedGraph mempty) breadth mempty)
      )
  , dpi
  )
  where
    dpi :: DiscoveredProjectIdentifier
    dpi = DiscoveredProjectIdentifier dir projectType
