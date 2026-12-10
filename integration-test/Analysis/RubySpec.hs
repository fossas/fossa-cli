{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuasiQuotes #-}

module Analysis.RubySpec (spec) where

import Analysis.FixtureExpectationUtils
import Analysis.FixtureUtils
import App.Types (Mode (NonStrict))
import Discovery.Simple (cachedDiscover)
import Discovery.Walk (walkWithFilters')
import Path
import Strategy.Bundler qualified as Bundler
import Test.Hspec
import Types (DiscoveredProjectType (..), GraphBreadth (Complete))

rails :: AnalysisTestFixture (Bundler.BundlerProject)
rails =
  AnalysisTestFixture
    "rails"
    (\dir -> cachedDiscover BundlerProjectType Bundler.mkProject dir (walkWithFilters' Bundler.discoverVisitor dir))
    LocalEnvironment
    Nothing
    $ FixtureArtifact
      "https://github.com/rails/rails/archive/refs/tags/v6.1.4.tar.gz"
      [reldir|ruby/rails/|]
      [reldir|rails-6.1.4/|]

spec :: Spec
spec = do
  -- Bundler locks no spec for five of rails's DEPENDENCIES (the JRuby
  -- adapters, tzinfo-data and wdm, for platforms the lockfile doesn't list) or
  -- for railties's dependency on bundler, so none of them are reported.
  testSuiteDepResultSummary NonStrict rails BundlerProjectType (DependencyResultsSummary 200 65 292 1 Complete)
