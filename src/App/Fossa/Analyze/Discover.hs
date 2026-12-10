module App.Fossa.Analyze.Discover (
  discoverFuncs,
  discoverFuncsFor,
  DiscoverFunc (..),
) where

import App.Fossa.Analyze.Types (AnalyzeProject, DiscoverTaskEffs)
import App.Fossa.Config.Analyze (AnalysisTacticTypes (..))
import Control.Effect.Reader (Has, Reader)
import Data.Aeson qualified as Aeson
import Discovery.Filters (AllFilters)
import Discovery.Simple (cachedDiscover, cachedDiscoverWith)
import Discovery.Walk (WalkStep)
import Path (Abs, Dir, File, Path)
import Strategy.Buildroot qualified as Buildroot
import Strategy.Bundler qualified as Bundler
import Strategy.Cargo qualified as Cargo
import Strategy.Carthage qualified as Carthage
import Strategy.Cocoapods qualified as Cocoapods
import Strategy.Composer qualified as Composer
import Strategy.Conan qualified as Conan
import Strategy.Conda qualified as Conda
import Strategy.Fpm qualified as Fpm
import Strategy.Glide qualified as Glide
import Strategy.Go.GoBinary qualified as GoBinary
import Strategy.Godep qualified as Godep
import Strategy.Gomodules qualified as Gomodules
import Strategy.Googlesource.RepoManifest qualified as RepoManifest
import Strategy.Gradle qualified as Gradle
import Strategy.Haskell.Cabal qualified as Cabal
import Strategy.Haskell.Stack qualified as Stack
import Strategy.Leiningen qualified as Leiningen
import Strategy.Maven qualified as Maven
import Strategy.Mix qualified as Mix
import Strategy.Nim qualified as Nim
import Strategy.Node qualified as Node
import Strategy.NuGet qualified as NuGet
import Strategy.NuGet.Nuspec qualified as Nuspec
import Strategy.NuGet.PackagesConfig qualified as PackagesConfig
import Strategy.NuGet.Paket qualified as Paket
import Strategy.NuGet.ProjectJson qualified as ProjectJson
import Strategy.Perl qualified as Perl
import Strategy.Pixi qualified as Pixi
import Strategy.Pub qualified as Pub
import Strategy.Python.PDM.Pdm qualified as Pdm
import Strategy.Python.Pipenv qualified as Pipenv
import Strategy.Python.Poetry qualified as Poetry
import Strategy.Python.Setuptools qualified as Setuptools
import Strategy.Python.Uv qualified as Uv
import Strategy.R qualified as R
import Strategy.RPM qualified as RPM
import Strategy.Rebar3 qualified as Rebar3
import Strategy.Scala qualified as Scala
import Strategy.Skills qualified as Skills
import Strategy.SwiftPM qualified as SwiftPM
import Types (DiscoveredProject, DiscoveredProjectType (..))

-- | Every strategy's discovery with every tactic allowed, as @fossa
-- list-targets@ runs it.
discoverFuncs :: DiscoverTaskEffs sig m => [DiscoverFunc m]
discoverFuncs = discoverFuncsFor Any

-- | Every strategy's discovery under the given tactics. Discovery reads the
-- tree, except that Gradle and Scala run the build tool to list a project's
-- modules; under 'StaticOnly' they do not.
discoverFuncsFor :: DiscoverTaskEffs sig m => AnalysisTacticTypes -> [DiscoverFunc m]
discoverFuncsFor tactics =
  [ WalkedFunc
      BuildrootProjectType
      Buildroot.discoverVisitor
      (cachedDiscover BuildrootProjectType Buildroot.mkProject)
  , WalkedFunc
      BundlerProjectType
      Bundler.discoverVisitor
      (cachedDiscover BundlerProjectType Bundler.mkProject)
  , WalkedFunc
      CabalProjectType
      Cabal.discoverVisitor
      (cachedDiscover CabalProjectType Cabal.mkProject)
  , WalkedFunc
      CargoProjectType
      Cargo.discoverVisitor
      (cachedDiscover CargoProjectType Cargo.mkProject)
  , WalkedFunc
      CarthageProjectType
      Carthage.discoverVisitor
      (cachedDiscover CarthageProjectType Carthage.mkProject)
  , WalkedFunc
      CocoapodsProjectType
      Cocoapods.discoverVisitor
      (cachedDiscover CocoapodsProjectType Cocoapods.mkProject)
  , WalkedFunc
      ComposerProjectType
      Composer.discoverVisitor
      (cachedDiscover ComposerProjectType Composer.mkProject)
  , WalkedFunc
      ConanProjectType
      Conan.discoverVisitor
      (cachedDiscover ConanProjectType Conan.mkProject)
  , WalkedFunc
      CondaProjectType
      Conda.discoverVisitor
      (cachedDiscover CondaProjectType Conda.mkProject)
  , WalkedFunc
      FpmProjectType
      Fpm.discoverVisitor
      (cachedDiscover FpmProjectType Fpm.mkProject)
  , WalkedFunc
      GlideProjectType
      Glide.discoverVisitor
      (cachedDiscover GlideProjectType Glide.mkProject)
  , WalkedFunc
      GodepProjectType
      Godep.discoverVisitor
      (cachedDiscover GodepProjectType Godep.mkProject)
  , WalkedFunc
      GoBinaryProjectType
      GoBinary.discoverVisitor
      GoBinary.finalizeProjects
  , WalkedFunc
      GomodProjectType
      Gomodules.discoverVisitor
      (cachedDiscover GomodProjectType Gomodules.mkProject)
  , WalkedFunc
      GradleProjectType
      (Gradle.discoverVisitor tactics)
      (cachedDiscover GradleProjectType Gradle.mkProject)
  , WalkedFunc
      LeiningenProjectType
      Leiningen.discoverVisitor
      (cachedDiscover LeiningenProjectType Leiningen.mkProject)
  , WalkedFunc
      MavenProjectType
      Maven.discoverVisitor
      (cachedDiscoverWith MavenProjectType Maven.postDiscover)
  , WalkedFunc
      MixProjectType
      Mix.discoverVisitor
      (cachedDiscover MixProjectType Mix.mkProject)
  , WalkedFunc
      NimbleProjectType
      Nim.discoverVisitor
      (cachedDiscover NimbleProjectType Nim.mkProject)
  , WalkedFunc
      NpmProjectType
      Node.discoverVisitor
      Node.finalizeProjects
  , WalkedFunc
      NuGetProjectType
      NuGet.discoverVisitor
      (cachedDiscoverWith NuGetProjectType NuGet.postDiscover)
  , WalkedFunc
      NuspecProjectType
      Nuspec.discoverVisitor
      (cachedDiscover NuspecProjectType Nuspec.mkProject)
  , WalkedFunc
      PackagesConfigProjectType
      PackagesConfig.discoverVisitor
      (cachedDiscover PackagesConfigProjectType PackagesConfig.mkProject)
  , WalkedFunc
      PaketProjectType
      Paket.discoverVisitor
      (cachedDiscover PaketProjectType Paket.mkProject)
  , WalkedFunc
      PdmProjectType
      Pdm.discoverVisitor
      (cachedDiscover PdmProjectType Pdm.mkProject)
  , WalkedFunc
      PerlProjectType
      Perl.discoverVisitor
      (cachedDiscover PerlProjectType Perl.mkProject)
  , WalkedFunc
      PipenvProjectType
      Pipenv.discoverVisitor
      (cachedDiscover PipenvProjectType Pipenv.mkProject)
  , WalkedFunc
      PixiProjectType
      Pixi.discoverVisitor
      (cachedDiscover PixiProjectType Pixi.mkProject)
  , WalkedFunc
      PoetryProjectType
      Poetry.discoverVisitor
      (cachedDiscover PoetryProjectType Poetry.mkProject)
  , WalkedFunc
      ProjectJsonProjectType
      ProjectJson.discoverVisitor
      (cachedDiscover ProjectJsonProjectType ProjectJson.mkProject)
  , WalkedFunc
      PubProjectType
      Pub.discoverVisitor
      (cachedDiscover PubProjectType Pub.mkProject)
  , WalkedFunc
      RProjectType
      R.discoverVisitor
      (cachedDiscover RProjectType R.mkProject)
  , WalkedFunc
      RpmProjectType
      RPM.discoverVisitor
      (cachedDiscover RpmProjectType RPM.mkProject)
  , WalkedFunc
      Rebar3ProjectType
      Rebar3.discoverVisitor
      (cachedDiscover Rebar3ProjectType Rebar3.mkProject)
  , WalkedFunc
      RepoManifestProjectType
      RepoManifest.discoverVisitor
      (cachedDiscover RepoManifestProjectType RepoManifest.mkProject)
  , WalkedFunc
      ScalaProjectType
      (Scala.discoverVisitor tactics)
      (cachedDiscoverWith ScalaProjectType Scala.postDiscover)
  , WalkedFunc
      SetuptoolsProjectType
      Setuptools.discoverVisitor
      (cachedDiscover SetuptoolsProjectType Setuptools.mkProject)
  , WalkedFunc
      SkillsProjectType
      Skills.discoverVisitor
      (cachedDiscover SkillsProjectType Skills.mkProject)
  , WalkedFunc
      StackProjectType
      Stack.discoverVisitor
      (cachedDiscover StackProjectType Stack.mkProject)
  , WalkedFunc
      SwiftProjectType
      SwiftPM.swiftPackageVisitor
      (cachedDiscover SwiftProjectType SwiftPM.mkProject)
  , WalkedFunc
      SwiftProjectType
      SwiftPM.xcodeProjectVisitor
      (cachedDiscover SwiftProjectType SwiftPM.mkProject)
  , WalkedFunc
      UvProjectType
      Uv.discoverVisitor
      (cachedDiscover UvProjectType Uv.mkProject)
  ]

-- DiscoverFunc is a workaround for the lack of impredicative types.
--
-- @discoverFuncs@ is a heterogenous list of discover functions that produce
-- different types of projects we can analyze for dependencies.
--
-- This GADT allows us to say that we don't care about the specific type of
-- projects produced by a discover function; we only care that each project type
-- implements ToJSON and AnalyzeProject
--
-- With impredicative types, we could shift the @forall@ inside the list,
-- avoiding the need for this GADT
--
--     discoverFuncs ::
--       AnalyzeTaskEffs sig m =>
--       [forall a. (AnalyzeProject a, ToJSON a) =>
--          Path Abs Dir -> m [DiscoveredProject a]]
data DiscoverFunc m where
  -- | Strategy that has not (yet) been migrated to the shared walk: it
  -- discovers projects itself, starting from the given directory.
  DiscoverFunc ::
    ( AnalyzeProject a
    , Aeson.ToJSON a
    , Has (Reader AllFilters) sig m
    ) =>
    (Path Abs Dir -> m [DiscoveredProject a]) ->
    DiscoverFunc m
  -- | Strategy whose per-directory visitor is driven over the shared discovery
  -- walk ("Discovery.Walk.Stream.walkStream", fanned out to one consumer per
  -- strategy by "Discovery.Walk.Broadcast.withWalkBroadcast"), so the tree is
  -- traversed once for all strategies instead of once per strategy.  The given
  -- project type gates the consumer against the tool filters; the finalizer
  -- receives the strategy's discovery root and an action reading the raw
  -- projects the visitor collected during that walk, and turns them into
  -- 'DiscoveredProject's.
  WalkedFunc ::
    ( AnalyzeProject p
    , Aeson.ToJSON p
    ) =>
    DiscoveredProjectType ->
    -- | visitor, called once per directory by the shared walk
    (Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([raw], WalkStep)) ->
    -- | finalize the raw projects collected by the visitor, e.g. a batch
    -- phase over the whole collection (the discovery root is the directory
    -- discovery started from)
    (Path Abs Dir -> m [raw] -> m [DiscoveredProject p]) ->
    DiscoverFunc m
