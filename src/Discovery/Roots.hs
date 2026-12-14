-- | Discovery of project roots: the directory that owns a build system.
--
-- A root is the unit a dynamic run would be handed, and the unit a hosted
-- build uses to decide whether spinning up a sandbox is worth it. Roots are
-- an internal, filesystem-level notion, upstream of the project layer: a root
-- yields N projects, discovered by the tool inside it. This is deliberately
-- unrelated to 'DiscoveredProject' and the strategy-level project types,
-- which are coordinate-graph notions.
--
-- 'HasProjectRoots' is a single capability with a default: roots coincide
-- with targets (one root per directory holding the strategy's manifest).
-- Multi-module strategies override the one method; Gradle is the only
-- override so far. The per-strategy identifier and manifest prefixes live in
-- the separate minimal class 'HasRootIdentity' (which 'projectRoots' requires),
-- not as methods of the capability, so the interface never privileges a single
-- strategy.
module Discovery.Roots (
  ProjectRoot (..),
  HasRootIdentity (..),
  HasProjectRoots (..),
  manifestRoots,
) where

import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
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

-- | Per-strategy root-detection metadata: the strategy's identifier and the
-- file-name prefixes of its manifests. Kept in their own class so that
-- 'HasProjectRoots' exposes exactly one method; its default requires this
-- class to recover the identifier and prefixes for @p@.
class HasRootIdentity p where
  -- | Identifier for the strategy, matching the 'ToText' rendering of the
  -- corresponding 'DiscoveredProjectType'. Takes a 'Proxy' so that @p@ is
  -- recoverable at call sites (TypeApplications: @rootStrategyId \@GradleProject proxy@).
  rootStrategyId :: Proxy p -> Text
  -- | File-name prefixes of this strategy's project manifests. Matched as
  -- prefixes, so @build.gradle@ also covers @build.gradle.kts@.
  rootManifestPrefixes :: Proxy p -> [Text]

-- | Root detection for a strategy, keyed by the strategy's raw discovered
-- project type (e.g. 'GradleProject'). One capability, one method.
--
-- NOTE: this is not yet reachable from the shared strategy interface
-- ("App.Fossa.Analyze.Discover" 'DiscoverFunc'): that is a GADT, not a class,
-- and carries no dictionary for @p@. Wiring roots into it is future work.
class HasProjectRoots p where
  -- | Directories that own a build system, from filesystem inspection only.
  -- @scanRoot@ bounds the walk; @ancestors@ are the ancestor directories of
  -- the walked directory as already known during a depth-first walk (an empty
  -- list means: derive them lexically from path prefixes bounded by @scanRoot@,
  -- never from the filesystem); @files@ are the marker files found beneath it.
  -- Implementations must never list directories or stat the filesystem here.
  projectRoots :: HasRootIdentity p => Proxy p -> Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> [ProjectRoot]
  projectRoots _ scanRoot ancestors files =
    manifestRoots (rootStrategyId (Proxy :: Proxy p)) (rootManifestPrefixes (Proxy :: Proxy p)) scanRoot ancestors files
  {-# MINIMAL #-}

-- | The default root rule: one root per directory containing a file whose
-- name starts with one of @manifestPrefixes@, never orphan.
manifestRoots :: Text -> [Text] -> Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> [ProjectRoot]
manifestRoots strategy manifestPrefixes _scanRoot _ancestors files =
  let matches =
        [ (dir, f)
        | (dir, f) <- mapWithParent files
        , let name = T.pack (fileName f)
        , any (\p -> p `T.isPrefixOf` name) manifestPrefixes
        ]
   in map (\(dir, f) -> ProjectRoot dir strategy f False) (Map.toList (firstPerDir matches))

instance HasRootIdentity GradleProject where
  rootStrategyId _ = gradleStrategyId
  rootManifestPrefixes _ = ["build.gradle", "settings.gradle"]

-- | Gradle root detection. Pure: takes the scan root, the known ancestors and
-- the Gradle marker files (@build.gradle@, @settings.gradle@, and their @.kts@
-- variants) found beneath it, and returns the roots. Nothing here executes
-- anything.
--
-- Rules:
--
-- * a directory containing @settings.gradle@(@.kts@) is a root, not orphan;
-- * a directory containing @build.gradle@(@.kts@) with no settings file in
--   itself or any ancestor up to the scan root is an orphan root;
-- * a @build.gradle@ under a directory that has an ancestor settings file is
--   not a root of its own (it is a subproject of that root).
instance HasProjectRoots GradleProject where
  projectRoots _ scanRoot ancestors files =
    let markers = filter isGradleMarkerFile files
        settingsDirs = firstPerDir [(dir, f) | (dir, f) <- mapWithParent markers, isSettingsFile f]
        settingsDirSet = Map.keysSet settingsDirs
        buildDirs = firstPerDir [(dir, f) | (dir, f) <- mapWithParent markers, isBuildFile f, dir `Set.notMember` settingsDirSet]
        orphans =
          [ (dir, f)
          | (dir, f) <- Map.toList buildDirs
          , not (any (`Set.member` settingsDirSet) (ancestorsFor scanRoot ancestors dir))
          ]
     in map (\(dir, f) -> ProjectRoot dir gradleStrategyId f False) (Map.toList settingsDirs)
        ++ map (\(dir, f) -> ProjectRoot dir gradleStrategyId f True) orphans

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

-- | Ancestor directories to consult for a build directory. Uses the
-- caller-supplied ancestor list when the walk already knows it (non-empty);
-- otherwise derives the lexical chain from @dir@ up to and including
-- @scanRoot@. Never lists directories and never stats the filesystem.
ancestorsFor :: Path Abs Dir -> [Path Abs Dir] -> Path Abs Dir -> [Path Abs Dir]
ancestorsFor scanRoot provided dir
  | null provided = ancestorsUpTo scanRoot dir
  | otherwise = provided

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