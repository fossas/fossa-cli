-- | Discovery of project roots: the directory that owns a build system.
--
-- A root is the unit a dynamic run would be handed, and the unit a hosted
-- build uses to decide whether spinning up a sandbox is worth it. Roots are
-- an internal, filesystem-level notion. Roots are upstream of the project
-- layer: a root yields N projects, discovered by the tool inside it. Each
-- root carries the owning strategy's project type ('rootStrategy') for
-- routing, but nothing here constructs or consumes 'DiscoveredProject'.
--
-- 'HasProjectRoots' is a single capability with a single effectful method:
-- each strategy inspects the listing of one directory directly and answers
-- which roots (if any) that directory holds. No shared rule interprets
-- strategy metadata; a simple exact-name strategy lifts the pure
-- 'manifestRoots' helper into its instance with 'pure'. Instances are
-- declared with the strategies themselves (see 'Strategy.Gradle'). A
-- strategy without an instance never emits roots — there is no default
-- rule; the multi-strategy walk ("Discovery.Roots.Walk" 'discoverRootsAll')
-- runs exactly the instances it is given.
--
-- 'projectRoots' is per-directory: it is given one directory and the files
-- directly in it, and answers which roots (if any) that directory holds. The
-- skip rule is single-sourced here: a walk driving this capability skips the
-- subtree below EVERY returned root — top-most only: once a directory yields
-- roots, that strategy stops participating below it, and nested
-- same-ecosystem manifests below a root are not reported. Enumeration below
-- a root belongs to the dynamic run inside the root. Simple strategies
-- answer from the listing alone; no strategy reads manifest CONTENT to
-- decide what a root is. The only reads left are detection reads that gate
-- root EXISTENCE — Buildroot's @.config@ header check and RepoManifest's
-- @.repo@ listing — a read failure fails open (the root is claimed plus a
-- diagnostic), a definite mismatch fails closed (the root is refused).
module Discovery.Roots (
  ProjectRoot (..),
  HasProjectRoots (..),
  manifestRoots,
  suffixManifests,
  dedupRoots,
) where

import Control.Algebra (Has)
import Control.Effect.Diagnostics (Diagnostics)
import Data.Foldable (find)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.String.Conversion (toText)
import Data.Text (Text, stripSuffix)
import Data.Text qualified as Text
import Discovery.Walk (fileName)
import Effect.ReadFS (ReadFS)
import GHC.Generics (Generic)
import Path (Abs, Dir, File, Path)
import Types (DiscoveredProjectType)

-- | A directory that owns a build system.
data ProjectRoot = ProjectRoot
  { rootDir :: Path Abs Dir
  , rootStrategy :: DiscoveredProjectType
  -- ^ The owning strategy's discovered project type, not its name: a Node
  -- root reports @NpmProjectType@ for an npm, pnpm, or yarn directory
  -- alike — which tool applies is the dynamic run's decision.
  , rootMarker :: Path Abs File
  -- ^ The file that made this directory a root: for a Gradle root the build
  -- script, or the settings file when the directory has no build script.
  }
  deriving (Eq, Ord, Show, Generic)

-- | Root detection for a strategy, keyed by the strategy's raw discovered
-- project type (e.g. 'GradleProject'). One capability, one method.
--
-- NOTE: roots ARE wired into the app — but not through the shared strategy
-- interface ("App.Fossa.Analyze.Discover" 'DiscoverFunc'): that is a GADT,
-- not a class, carries no dictionary for @p@, and stays untouched. The
-- wiring is the explicit rootStrategies list in "App.Fossa.Roots", one
-- visitor per strategy. Sync obligation: rootStrategies and
-- 'discoverFuncsFor' are parallel hand-written lists — a new instance
-- missing from rootStrategies silently emits no roots, and no type-level
-- guard exists (the GADT carries no dictionary to check).
class HasProjectRoots p where
  -- | The roots held by one directory, from the files directly in it. The
  -- strategy inspects the listing itself; a simple exact-name strategy lifts
  -- 'manifestRoots' with 'pure'. A few strategies read through ReadFS to
  -- gate root EXISTENCE — Buildroot's @.config@ header check and
  -- RepoManifest's @.repo@ listing are the detection reads; a peek at a
  -- directory entry the listing cannot show is fine too — but must not
  -- re-list the directory: the walk already produced this listing. A read
  -- failure on a detection read fails open: the root is claimed plus a
  -- diagnostic, never a skip on uncertainty. A walk supplies the files and
  -- skips below every returned root (see the module header).
  projectRoots ::
    (Has ReadFS sig m, Has Diagnostics sig m) =>
    Proxy p -> Path Abs Dir -> [Path Abs File] -> m [ProjectRoot]

-- | Exact-name root helper: the directory is a root exactly when it directly
-- holds a file whose name is exactly one of @manifestNames@. The marker is
-- the first name in @manifestNames@ the directory holds, so callers express
-- marker preference by list order. Every returned root suppresses the
-- subtree below its directory (see the module header). A simple strategy
-- lifts it into its 'HasProjectRoots' instance with 'pure'.
manifestRoots :: DiscoveredProjectType -> [Text] -> Path Abs Dir -> [Path Abs File] -> [ProjectRoot]
manifestRoots strategy manifestNames dir files =
  case listToMaybe (mapMaybe present manifestNames) of
    Nothing -> []
    Just marker -> [ProjectRoot dir strategy marker]
  where
    present name = find ((name ==) . fileNameText) files
    fileNameText f = toText (fileName f)

-- | Suffix-matched root helper: the directory is a root exactly when it
-- directly holds a file whose name ends with one of @manifestSuffixes@ AND
-- has a non-empty stem before the suffix — a file named exactly @.cabal@ is
-- not a Cabal package. The marker is the sorted-first file (by name) whose
-- name ends with the first suffix in @manifestSuffixes@ the directory holds,
-- so callers express marker preference by suffix order. Sorting rather than
-- listing order: the walk's listing is raw readdir and proven nondeterministic,
-- so among several same-suffix files the marker choice must not key off it.
-- Every returned root suppresses the subtree below its directory (see the
-- module header). A simple suffix strategy lifts it into its
-- 'HasProjectRoots' instance with 'pure'.
suffixManifests :: DiscoveredProjectType -> [Text] -> Path Abs Dir -> [Path Abs File] -> [ProjectRoot]
suffixManifests strategy manifestSuffixes dir files =
  case listToMaybe (mapMaybe present manifestSuffixes) of
    Nothing -> []
    Just marker -> [ProjectRoot dir strategy marker]
  where
    present suffix = listToMaybe . sortOn fileNameText . filter (hasStem suffix) $ files
    hasStem suffix = maybe False (not . Text.null) . stripSuffix suffix . fileNameText
    fileNameText f = toText (fileName f)

-- | Collapse roots sharing a (directory, marker) pair, keeping the first root
-- in input order for each pair. Input order is strategy priority, decided at
-- the future call site: the first strategy to claim a (directory, marker)
-- wins. Roots in the same directory with DIFFERENT markers are all kept — two
-- ecosystems' manifests in one directory must not hide each other (e.g. a
-- Poetry and a Pdm @pyproject.toml@ root share the marker and collapse, but a
-- @setup.py@ root beside them does not). This is the only cross-strategy
-- behavior in root discovery.
dedupRoots :: [ProjectRoot] -> [ProjectRoot]
dedupRoots = go Set.empty
  where
    go _ [] = []
    go seen (root : rest)
      | key `Set.member` seen = go seen rest
      | otherwise = root : go (Set.insert key seen) rest
      where
        key = (rootDir root, rootMarker root)
