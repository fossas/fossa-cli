{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Discovery of project roots: the directory that owns a build system.
--
-- A root is the unit a dynamic run would be handed, and the unit a hosted
-- build uses to decide whether spinning up a sandbox is worth it. Roots are
-- an internal, filesystem-level notion, upstream of the project layer: a root
-- yields N projects, discovered by the tool inside it. This is deliberately
-- unrelated to 'DiscoveredProject' and the strategy-level project types,
-- which are coordinate-graph notions.
--
-- 'HasProjectRoots' gives every strategy a root-detection capability with a
-- default that makes roots coincide with targets (one root per directory
-- holding the strategy's manifest). Multi-module strategies override it;
-- Gradle is the only override so far.
module Discovery.Roots (
  ProjectRoot (..),
  HasProjectRoots (..),
  manifestRoots,
  gradleRoots,
) where

import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Discovery.Walk (fileName)
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path, parent)
import Strategy.Gradle (GradleProject)

-- | A directory that owns a build system.
data ProjectRoot = ProjectRoot
  { rootDir :: Path Abs Dir
  -- | Identifier of the owning strategy, matching the 'ToText' rendering of
  -- the corresponding 'DiscoveredProjectType' (e.g. @"gradle"@).
  , rootStrategy :: Text
  -- | The file that made this directory a root: the manifest that declares
  -- the root (or, for an orphan, the build file with no declaring settings).
  , rootMarker :: Path Abs File
  -- | Gradle-specific notion: True when the directory has a
  -- @build.gradle@(@.kts@) but no @settings.gradle@(@.kts@) in itself or any
  -- ancestor up to the scan root. Other strategies leave it False. Orphan
  -- directories are still emitted as roots so callers don't silently drop
  -- builds.
  , rootIsOrphan :: Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | Root detection for a strategy, keyed by the strategy's raw discovered
-- project type (e.g. 'GradleProject').
--
-- NOTE: this is not yet reachable from the shared strategy interface
-- ("App.Fossa.Analyze.Discover" 'DiscoverFunc'): that is a GADT, not a class,
-- and carries no dictionary for @p@. Wiring roots into it is future work.
class HasProjectRoots p where
  -- | Identifier for the strategy, matching the 'ToText' rendering of the
  -- corresponding 'DiscoveredProjectType'. Takes a 'Proxy' so that @p@ is
  -- recoverable at call sites (TypeApplications: @rootStrategyId \@GradleProject proxy@).
  rootStrategyId :: Proxy p -> Text
  -- | File-name prefixes of this strategy's project manifests. Matched as
  -- prefixes, so @build.gradle@ also covers @build.gradle.kts@.
  rootManifestPrefixes :: Proxy p -> [String]
  -- | Roots within a scanned tree, given the scan root and the manifest
  -- files found beneath it. The default says: a directory containing one of
  -- the strategy's manifests is a root — roots == targets for every
  -- one-project-per-manifest strategy, for free.
  rootsIn :: Path Abs Dir -> [Path Abs File] -> [ProjectRoot]
  rootsIn scanRoot files =
    manifestRoots (rootStrategyId (Proxy :: Proxy p)) (rootManifestPrefixes (Proxy :: Proxy p)) scanRoot files

-- | The default root rule: one root per directory containing a file whose
-- name starts with one of @manifestPrefixes@, never orphan.
manifestRoots :: Text -> [String] -> Path Abs Dir -> [Path Abs File] -> [ProjectRoot]
manifestRoots strategy manifestPrefixes _scanRoot files =
  let matches = [(dir, f) | (dir, f) <- mapWithParent files, any (`isPrefixOf` fileName f) manifestPrefixes]
   in map (\(dir, f) -> ProjectRoot dir strategy f False) (Map.toList (firstPerDir matches))

-- | Gradle root detection. Pure: takes the scan root and the Gradle marker
-- files (@build.gradle@, @settings.gradle@, and their @.kts@ variants) found
-- beneath it, and returns the roots. Nothing here executes anything.
--
-- Rules:
--
-- * a directory containing @settings.gradle@(@.kts@) is a root, not orphan;
-- * a directory containing @build.gradle@(@.kts@) with no settings file in
--   itself or any ancestor up to the scan root is an orphan root;
-- * a @build.gradle@ under a directory that has an ancestor settings file is
--   not a root of its own (it is a subproject of that root).
gradleRoots :: Path Abs Dir -> [Path Abs File] -> [ProjectRoot]
gradleRoots scanRoot files =
  let markers = filter isGradleMarkerFile files
      settingsDirs = firstPerDir [(dir, f) | (dir, f) <- mapWithParent markers, isSettingsFile f]
      settingsDirSet = Map.keysSet settingsDirs
      buildDirs = firstPerDir [(dir, f) | (dir, f) <- mapWithParent markers, isBuildFile f, dir `Set.notMember` settingsDirSet]
      orphans = [(dir, f) | (dir, f) <- Map.toList buildDirs, not (any (`Set.member` settingsDirSet) (ancestorsUpTo scanRoot dir))]
   in map (\(dir, f) -> ProjectRoot dir gradleStrategyId f False) (Map.toList settingsDirs) ++ map (\(dir, f) -> ProjectRoot dir gradleStrategyId f True) orphans

instance HasProjectRoots GradleProject where
  rootStrategyId _ = gradleStrategyId
  rootManifestPrefixes _ = ["build.gradle", "settings.gradle"]
  rootsIn = gradleRoots

gradleStrategyId :: Text
gradleStrategyId = "gradle"

isGradleMarkerFile :: Path Abs File -> Bool
isGradleMarkerFile f = any (`isPrefixOf` fileName f) ["build.gradle", "settings.gradle"]

isBuildFile :: Path Abs File -> Bool
isBuildFile f = "build.gradle" `isPrefixOf` fileName f

isSettingsFile :: Path Abs File -> Bool
isSettingsFile f = "settings.gradle" `isPrefixOf` fileName f

-- | Pair each file with its parent directory.
mapWithParent :: [Path Abs File] -> [(Path Abs Dir, Path Abs File)]
mapWithParent = map (\f -> (parent f, f))

-- | Keep the first file per directory (e.g. a directory with both
-- @build.gradle@ and @build.gradle.kts@ counts once).
firstPerDir :: [(Path Abs Dir, Path Abs File)] -> Map.Map (Path Abs Dir) (Path Abs File)
firstPerDir = Map.fromListWith (\old _new -> old)

-- | @ancestorsUpTo scanRoot dir@ returns @dir@ itself plus each of its
-- ancestor directories up to and including @scanRoot@. Assumes @dir@ is at
-- or beneath @scanRoot@; terminates at the filesystem root otherwise.
ancestorsUpTo :: Path Abs Dir -> Path Abs Dir -> [Path Abs Dir]
ancestorsUpTo scanRoot dir
  | dir == scanRoot = [dir]
  | otherwise = case parent dir of
      p
        | p == dir -> [dir] -- reached the filesystem root without ever seeing scanRoot
        | otherwise -> dir : ancestorsUpTo scanRoot p