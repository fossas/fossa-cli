-- | Streaming re-implementation of the directory walk in "Discovery.Walk":
-- instead of returning a strict list of every directory visited, 'walkStream'
-- is a 'Streaming.Prelude' producer that emits one 'DirListing' per directory
-- as the traversal reaches it.
--
-- The traversal order and pruning semantics are identical to 'walk' (with a
-- consumer that always 'Discovery.Walk.WalkContinue's) combined with the
-- global filter prune of 'walkWithFilters'':
--
--   * loop avoidance via directory identifiers ('Effect.ReadFS.getIdentifier'),
--   * a directory whose identifier cannot be obtained is skipped with a warning,
--   * a directory that cannot be listed is skipped with a warning,
--   * directories that fail 'Discovery.Filters.pathAllowed' (relative to the
--     root, or to the scan for an unpacked archive) are never descended into,
--     and the root itself is always visited.
--
-- The producer has no per-consumer control: 'Discovery.Walk.WalkStop' never
-- occurs and pruning is purely filter-based, applied once at the root.  A
-- per-visitor policy over this stream lives in "Discovery.Walk.Visitor".
module Discovery.Walk.Stream (
  -- * Directory listings
  DirListing (..),

  -- * Walking the filetree as a producer
  walkStream,
  walkStreamUnfiltered,
) where

import App.Util (FileAncestry, withPathPrefix)
import Control.Effect.Diagnostics (Diagnostics, recover, warn)
import Data.Set qualified as Set
import Data.String.Conversion (toText)
import Discovery.Filters (AllFilters, isDefaultNonProductionPath, pathAllowed)
import Effect.ReadFS
import Path
import Streaming (Of (..), Stream, lift)
import Streaming.Prelude qualified as S

-- | A single directory visit: the directory itself together with the raw
-- sub-directories and files reported by the filesystem for that directory.
data DirListing = DirListing
  { dlDir :: Path Abs Dir
  , dlSubdirs :: [Path Abs Dir]
  , dlFiles :: [Path Abs File]
  }
  deriving (Eq, Ord, Show)

-- | Walk the filetree rooted at @root@, emitting a 'DirListing' for every
-- directory the traversal visits, subject to the global 'AllFilters' prune.
-- When @root@ is an unpacked archive, @pathPrefix@ is the archive's path in the
-- scan, so filters match its directories by their path in the scan.
walkStream ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  AllFilters ->
  Maybe FileAncestry ->
  -- | prune the default non-production paths ('Discovery.Filters.isDefaultNonProductionPath'):
  -- sound for @fossa analyze@ because every project under such a path is
  -- discarded by the same predicate after discovery; commands that list without
  -- the default filters (e.g. @fossa list-targets@) must pass False.
  Bool ->
  Path Abs Dir ->
  Stream (Of DirListing) m ()
walkStream filters pathPrefix pruneNonProduction root = go Set.empty root
  where
    go traversed curdir = do
      mId <- lift (recover (getIdentifier curdir))
      case mId of
        Nothing -> do
          lift (warn $ "unable to get identifier for: " <> toText (toFilePath curdir))
          S.each []
        Just dirId ->
          if Set.member dirId traversed
            then S.each []
            else walktree (Set.insert dirId traversed) curdir

    -- Mirrors the WalkContinue case of 'walkWithFilters': disallowed
    -- sub-directories are pruned.
    walktree traversed' curdir = do
      listing <- lift (recover (listDir curdir))
      case listing of
        Nothing -> do
          lift (warn $ "skipping remaining files in: " <> toText (toFilePath curdir))
          S.each []
        Just (subdirs, files) -> do
          let dl = DirListing curdir subdirs files
              allowedSubdirs = filter isAllowed subdirs
          -- Yield this directory, then recurse into the allowed sub-directories
          -- in order, lazily glued together with '<>'.  A foldr (rather than
          -- 'concat') keeps the element type and the result type ('()') distinct.
          S.yield dl
            <> foldr (\sub acc -> (go traversed' sub) <> acc) (S.each []) allowedSubdirs

    isAllowed sub =
      case relativeToRoot sub of
        Just rel ->
          pathAllowed filters (withPathPrefix pathPrefix rel)
            && not (pruneNonProduction && isDefaultNonProductionPath root sub)
        Nothing -> True

    -- A container's 'IndexFileTree' lists paths relative to its synthetic root
    -- while @root@ is that sentinel, so 'stripProperPrefix' does not match;
    -- the listing is already root-relative, so try it as a relative path.  For
    -- an ordinary walk a subdirectory outside @root@ is absolute, which
    -- 'parseRelDir' rejects, preserving the old allow-on-broken-invariant rule.
    relativeToRoot sub =
      case stripProperPrefix root sub of
        Just rel -> Just rel
        Nothing -> parseRelDir (toFilePath sub)

-- | Like 'walkStream', but without applying any path filters.  Equivalent to
-- 'walkStream' with 'mempty' filters, which allows every directory.
walkStreamUnfiltered :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> Stream (Of DirListing) m ()
walkStreamUnfiltered = walkStream mempty Nothing False
