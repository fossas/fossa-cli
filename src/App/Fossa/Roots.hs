{-# LANGUAGE RecordWildCards #-}

-- | Hidden debugging/ops command: run multi-strategy project-root discovery
-- ("Discovery.Roots.Walk") over a directory and print the discovered roots
-- to stdout as a JSON array. No uploads, no API calls — telemetry is forced
-- off for this command (the Subcommand machinery would otherwise collect a
-- sink and emit its trackConfig event whenever an API key is in the
-- environment; see "App.Fossa.Config.Roots" 'GetCommonOpts') — no .fossa.yml
-- dependency, no filtering. Registered in the private lane of
-- "App.Fossa.Main", so it does not appear in @fossa --help@.
--
-- Performance: the walk runs one visitor per registered strategy
-- ('rootStrategies'; 32 today) per directory listing. Detection is
-- filename-gated: the only filesystem reads are the two that gate root
-- existence — Buildroot's @.config@ header check and RepoManifest's @.repo@
-- stat (one per directory) plus the @.repo/manifests@ listing it gates; every
-- other strategy answers from the listing alone. That cost is in the same
-- class as the analyze walk's, which already stats every directory
-- (getIdentifier).
--
-- Partial-walk limitation: the shared walk warns on stderr and skips a
-- subtree whose listing or identifier read fails, so the JSON alone does
-- not prove completeness — the same semantics as the analyze walk. A
-- completeness flag is future work.
module App.Fossa.Roots (
  rootsSubCommand,
  rootsToJson,
  rootStrategies,
) where

import App.Fossa.Config.Roots (
  RootsCliOpts,
  RootsConfig (..),
  mkSubCommand,
 )
import App.Fossa.Subcommand (EffStack, SubCommand)
import App.Types (BaseDir (..))
import Control.Algebra (Has)
import Control.Carrier.Reader (runReader)
import Control.Effect.Diagnostics (Diagnostics)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson.Extra (encodeJSONToText)
import Discovery.Filters (AllFilters)
import Discovery.Roots (ProjectRoot (..))
import Discovery.Roots.Walk (discoverRootsAll, rootVisitor)
import Discovery.Walk.Visitor (Visitor)
import Effect.Logger (logStdout)
import Effect.ReadFS (ReadFS)
import Path (toFilePath)
import Strategy.Buildroot (BuildrootProject)
import Strategy.Bundler (BundlerProject)
import Strategy.Cargo (CargoProject)
import Strategy.Carthage (CarthageProject)
import Strategy.Cocoapods (CocoapodsProject)
import Strategy.Composer (ComposerProject)
import Strategy.Conan (ConanProject)
import Strategy.Conda (CondaProject)
import Strategy.Fpm (FpmProject)
import Strategy.Gomodules (GomodulesProject)
import Strategy.Googlesource.RepoManifest (RepoManifestProject)
import Strategy.Gradle (GradleProject)
import Strategy.Haskell.Cabal (CabalProject)
import Strategy.Haskell.Stack (StackProject)
import Strategy.Leiningen (LeiningenProject)
import Strategy.Maven (MavenProject)
import Strategy.Mix (MixProject)
import Strategy.Nim (NimbleProject)
import Strategy.Node (NodeProject)
import Strategy.NuGet (NuGetProject)
import Strategy.Perl (PerlProject)
import Strategy.Pixi (PixiProject)
import Strategy.Pub (PubProject)
import Strategy.Python.PDM.Pdm (PdmProject)
import Strategy.Python.Pipenv (PipenvProject)
import Strategy.Python.Poetry (PoetryProject)
import Strategy.Python.Setuptools (SetuptoolsProject)
import Strategy.Python.Uv (UvProject)
import Strategy.R (RProject)
import Strategy.Rebar3 (RebarProject)
import Strategy.Scala (ScalaProject)
import Strategy.SwiftPM (SwiftProject)

rootsSubCommand :: SubCommand RootsCliOpts RootsConfig
rootsSubCommand = mkSubCommand rootsMain

rootsMain :: RootsConfig -> EffStack ()
rootsMain RootsConfig{..} = do
  -- The EffStack has no Reader carrier, so the filters are supplied here.
  -- This command deliberately applies no path filters ('mempty'; AllFilters
  -- is monoidal) — but the walk still prunes the default non-production
  -- paths (tests/, vendor/, node_modules/ and friends), the same prune the
  -- analyze walk applies: root discovery must stay fast. Roots inside
  -- pruned subtrees are therefore NOT reported; a no-prune option is
  -- future work if ops ever need vendored roots.
  roots <- runReader (mempty :: AllFilters) $ discoverRootsAll rootStrategies (unBaseDir baseDir)
  logStdout (encodeJSONToText (rootsToJson roots))

-- | Every strategy declaring roots detection ("Discovery.Roots"
-- 'HasProjectRoots'), as one 'Discovery.Walk.Visitor' each — the roots
-- counterpart of "App.Fossa.Analyze.Discover" 'discoverFuncsFor'. A
-- strategy without an instance is absent here and never emits roots: there
-- is no default rule. List order is the dedup winner order —
-- "Discovery.Roots" 'dedupRoots' collapses roots sharing a (directory,
-- marker) pair and the first strategy in this list wins; the order mirrors
-- discoverFuncsFor where strategies overlap (Pdm before Poetry: both claim
-- @pyproject.toml@).
--
-- Registered types deliberately WITHOUT roots: the remaining walk-registered
-- types are auxiliary package formats and legacy dependency tools, not build
-- units — Nuspec, PackagesConfig, Paket, ProjectJson, RPM, Glide, Godep,
-- GoBinary. (The non-walk-registered package-DB and scan-only types — apkdb,
-- berkeleydb, dpkgdb, sqlitedb, ndb, binary-deps, vsi, projectassetsjson,
-- packagereference — never had directory listings to inspect.) Adding an
-- instance to a strategy requires adding its visitor here too: the two
-- lists are hand-written in parallel, and an instance missing from this one
-- silently emits no roots.
rootStrategies ::
  forall sig m.
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  [Visitor [ProjectRoot] m]
rootStrategies =
  [ rootVisitor @BuildrootProject
  , rootVisitor @BundlerProject
  , rootVisitor @CabalProject
  , rootVisitor @CargoProject
  , rootVisitor @CarthageProject
  , rootVisitor @CocoapodsProject
  , rootVisitor @ComposerProject
  , rootVisitor @ConanProject
  , rootVisitor @CondaProject
  , rootVisitor @FpmProject
  , rootVisitor @GomodulesProject
  , rootVisitor @GradleProject
  , rootVisitor @LeiningenProject
  , rootVisitor @MavenProject
  , rootVisitor @MixProject
  , rootVisitor @NimbleProject
  , rootVisitor @NodeProject
  , rootVisitor @NuGetProject
  , rootVisitor @PdmProject
  , rootVisitor @PerlProject
  , rootVisitor @PipenvProject
  , rootVisitor @PixiProject
  , rootVisitor @PoetryProject
  , rootVisitor @PubProject
  , rootVisitor @RProject
  , rootVisitor @RebarProject
  , rootVisitor @RepoManifestProject
  , rootVisitor @ScalaProject
  , rootVisitor @SetuptoolsProject
  , rootVisitor @StackProject
  , rootVisitor @SwiftProject
  , rootVisitor @UvProject
  ]

-- | Pure encoder: the roots as a JSON array of objects with the root's
-- directory, the owning strategy's project type (its ToJSON renders e.g.
-- "gradle"), and the marker file. Paths are plain strings: there are no
-- ToJSON instances for 'Path'. Kept effect-free so it is testable without
-- running any effects.
rootsToJson :: [ProjectRoot] -> Value
rootsToJson = toJSON . map rootObject

rootObject :: ProjectRoot -> Value
rootObject ProjectRoot{..} =
  object
    [ "dir" .= toFilePath rootDir
    , "strategy" .= rootStrategy
    , "marker" .= toFilePath rootMarker
    ]
