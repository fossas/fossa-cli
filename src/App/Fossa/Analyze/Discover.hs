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
  [ walkedFunc BuildrootProjectType Buildroot.mkProject Buildroot.discoverVisitor
  , walkedFunc BundlerProjectType Bundler.mkProject Bundler.discoverVisitor
  , walkedFunc CabalProjectType Cabal.mkProject Cabal.discoverVisitor
  , walkedFunc CargoProjectType Cargo.mkProject Cargo.discoverVisitor
  , walkedFunc CarthageProjectType Carthage.mkProject Carthage.discoverVisitor
  , walkedFunc CocoapodsProjectType Cocoapods.mkProject Cocoapods.discoverVisitor
  , walkedFunc ComposerProjectType Composer.mkProject Composer.discoverVisitor
  , walkedFunc ConanProjectType Conan.mkProject Conan.discoverVisitor
  , walkedFunc CondaProjectType Conda.mkProject Conda.discoverVisitor
  , walkedFunc FpmProjectType Fpm.mkProject Fpm.discoverVisitor
  , walkedFunc GlideProjectType Glide.mkProject Glide.discoverVisitor
  , walkedFunc GodepProjectType Godep.mkProject Godep.discoverVisitor
  , WalkedFunc
      GoBinaryProjectType
      GoBinary.discoverVisitor
      GoBinary.finalizeProjects
  , walkedFunc GomodProjectType Gomodules.mkProject Gomodules.discoverVisitor
  , WalkedFunc
      GradleProjectType
      (Gradle.discoverVisitor tactics)
      (cachedDiscover GradleProjectType Gradle.mkProject)
  , walkedFunc LeiningenProjectType Leiningen.mkProject Leiningen.discoverVisitor
  , WalkedFunc
      MavenProjectType
      Maven.discoverVisitor
      (cachedDiscoverWith MavenProjectType Maven.postDiscover)
  , walkedFunc MixProjectType Mix.mkProject Mix.discoverVisitor
  , walkedFunc NimbleProjectType Nim.mkProject Nim.discoverVisitor
  , WalkedFunc
      NpmProjectType
      Node.discoverVisitor
      Node.finalizeProjects
  , WalkedFunc
      NuGetProjectType
      NuGet.discoverVisitor
      (cachedDiscoverWith NuGetProjectType NuGet.postDiscover)
  , walkedFunc NuspecProjectType Nuspec.mkProject Nuspec.discoverVisitor
  , walkedFunc PackagesConfigProjectType PackagesConfig.mkProject PackagesConfig.discoverVisitor
  , walkedFunc PaketProjectType Paket.mkProject Paket.discoverVisitor
  , walkedFunc PdmProjectType Pdm.mkProject Pdm.discoverVisitor
  , walkedFunc PerlProjectType Perl.mkProject Perl.discoverVisitor
  , walkedFunc PipenvProjectType Pipenv.mkProject Pipenv.discoverVisitor
  , walkedFunc PixiProjectType Pixi.mkProject Pixi.discoverVisitor
  , walkedFunc PoetryProjectType Poetry.mkProject Poetry.discoverVisitor
  , walkedFunc ProjectJsonProjectType ProjectJson.mkProject ProjectJson.discoverVisitor
  , walkedFunc PubProjectType Pub.mkProject Pub.discoverVisitor
  , walkedFunc RProjectType R.mkProject R.discoverVisitor
  , walkedFunc RpmProjectType RPM.mkProject RPM.discoverVisitor
  , walkedFunc Rebar3ProjectType Rebar3.mkProject Rebar3.discoverVisitor
  , walkedFunc RepoManifestProjectType RepoManifest.mkProject RepoManifest.discoverVisitor
  , WalkedFunc
      ScalaProjectType
      (Scala.discoverVisitor tactics)
      (cachedDiscoverWith ScalaProjectType Scala.postDiscover)
  , walkedFunc SetuptoolsProjectType Setuptools.mkProject Setuptools.discoverVisitor
  , walkedFunc StackProjectType Stack.mkProject Stack.discoverVisitor
  , walkedFunc SwiftProjectType SwiftPM.mkProject SwiftPM.swiftPackageVisitor
  , walkedFunc SwiftProjectType SwiftPM.mkProject SwiftPM.xcodeProjectVisitor
  , walkedFunc UvProjectType Uv.mkProject Uv.discoverVisitor
  ]

-- | The common 'WalkedFunc' shape: the strategy's visitor plus a
-- 'cachedDiscover'-based finalizer.  Most strategies use exactly this; the
-- ones needing a batch finalizer (Node's workspace graph) or a custom
-- conversion (Scala's postDiscover) construct 'WalkedFunc' directly.
walkedFunc ::
  ( AnalyzeProject p
  , Aeson.ToJSON p
  , DiscoverTaskEffs sig m
  ) =>
  DiscoveredProjectType ->
  -- | @mkProject@
  (p -> DiscoveredProject p) ->
  (Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([p], WalkStep)) ->
  DiscoverFunc m
walkedFunc projectType mkProject visitor =
  WalkedFunc projectType visitor (cachedDiscover projectType mkProject)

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
  -- | Strategy that does not use the shared walk: it discovers projects
  -- itself, starting from the given directory.  Only the container OS-deps
  -- entries (the Apk, Dpkg, BerkeleyDB, Sqlite and NDB sources in
  -- "App.Fossa.Container.Sources.Discovery") are still built this way.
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
