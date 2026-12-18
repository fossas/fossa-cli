{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Roots over the shared directory walk.
--
-- The strategy type @p@ is passed by type application at call sites
-- (@discoverRoots \@GradleProject dir@), so its class constraints leave it
-- unconstrained by the result type — hence 'AllowAmbiguousTypes', as in
-- "Effect.Logger".
--
-- "Discovery.Roots" is per-directory detection: the capability answers for
-- one directory from the files in its listing — except the two detection
-- reads that gate root existence (Buildroot's @.config@ header,
-- RepoManifest's @.repo@ listing), which read through ReadFS and fail open
-- (see "Discovery.Roots"). This module is its walk-facing counterpart:
-- 'rootVisitor' runs the detection over each listing the shared walk emits;
-- 'discoverRoots' drives one of them over "Discovery.Walk.Stream"'s
-- 'walkStream', and
-- 'discoverRootsAll' drives a list of them over one shared stream, collecting
-- and deduplicating the roots. The layout mirrors the "Discovery.Walk" +
-- "Discovery.Walk.Stream" + "Discovery.Walk.Visitor" precedent.
--
-- The skip rule single-sourced in the "Discovery.Roots" module header
-- becomes executable code here: a walk skips the subtree below EVERY
-- returned root — top-most only. 'rootVisitor' turns that into a
-- 'Discovery.Walk.WalkSkipAll' at any directory that yields roots; the
-- visitor driver ("Discovery.Walk.Visitor") then ignores every listing at
-- or below it, so nested same-ecosystem roots below a root are not
-- reported — per visitor under 'discoverRootsAll', so one strategy's
-- swallow never starves another's roots.
-- The walk itself is never pruned — only this visitor's participation
-- stops, exactly as the strategy visitors already driven over the shared
-- stream do.
module Discovery.Roots.Walk (
  rootVisitor,
  discoverRoots,
  discoverRootsAll,
) where

import Control.Algebra (Has)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Reader (Reader, ask)
import Data.List (sortOn)
import Data.Proxy (Proxy (..))
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..), dedupRoots)
import Discovery.Walk (WalkStep (..))
import Discovery.Walk.Stream (walkStream)
import Discovery.Walk.Visitor (Visitor, runVisitor, runVisitors)
import Effect.ReadFS (ReadFS)
import Path (Abs, Dir, Path)
import Streaming (Of, Stream)
import Streaming.Prelude qualified as S

-- | Per-directory roots collector for the shared walk. Effectful: runs the
-- strategy's 'projectRoots' over the listing's files. The skip rule from the
-- "Discovery.Roots" module header becomes executable code here: at any root
-- the visitor returns 'WalkSkipAll', and the visitor driver
-- ("Discovery.Walk.Visitor") then ignores every listing below the root —
-- the walk itself is never pruned, only this visitor's participation stops.
--
-- The skip decision is per-directory ('null' over the directory's roots):
-- exact while every projectRoots implementation returns at most one root
-- per directory, as every instance does today; a strategy returning
-- several roots per directory would need a finer-grained decision than a
-- single WalkStep per listing.
rootVisitor ::
  forall p sig m.
  (HasProjectRoots p, Has ReadFS sig m, Has Diagnostics sig m) =>
  Visitor [ProjectRoot] m
rootVisitor dir _subdirs files = do
  roots <- projectRoots (Proxy :: Proxy p) dir files
  let step = if null roots then WalkContinue else WalkSkipAll
  pure (roots, step)

-- | Run root detection over the shared walk and collect the roots.
-- Strategy via type application: discoverRoots @GradleProject dir.
-- Non-production paths ARE pruned (root search must stay fast; a caller
-- that needs them gets an option when it exists). The roots come back sorted
-- by (rootDir, rootMarker) ('sortRoots'): the walk yields listings in raw
-- readdir order, proven nondeterministic, so collection order alone varies
-- between filesystems and runs. The multi-strategy counterpart is
-- 'discoverRootsAll', which drives a list of rootVisitors over one shared
-- stream; "App.Fossa.Roots" holds the app-level list.
discoverRoots ::
  forall p sig m.
  (HasProjectRoots p, Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) =>
  Path Abs Dir ->
  m [ProjectRoot]
discoverRoots dir = do
  filters <- ask
  pairs <- drainYields (runVisitor (rootVisitor @p) (walkStream filters Nothing True dir))
  pure (sortRoots (concatMap snd pairs))

-- | Run root detection for every strategy in the list over ONE shared walk:
-- "Discovery.Walk.Visitor"'s 'runVisitors' keeps per-visitor state, so one
-- strategy's swallow stops only that strategy's participation
-- and never starves another's roots. Same filter/prune settings as
-- 'discoverRoots'; roots come back sorted by (rootDir, rootMarker)
-- ('sortRoots'). The list order is the dedup priority: the collected roots
-- go through 'Discovery.Roots.dedupRoots' — BEFORE the sort, which does not
-- touch dedup's strategy-priority semantics — so the first strategy to claim
-- a (directory, marker) pair wins. "App.Fossa.Roots" defines the app-level
-- list and its ordering rationale.
discoverRootsAll ::
  forall sig m.
  (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) =>
  [Visitor [ProjectRoot] m] ->
  Path Abs Dir ->
  m [ProjectRoot]
discoverRootsAll visitors dir = do
  filters <- ask
  -- Each yield holds one root list per visitor that ran at that directory,
  -- in list order; flatten across visitors and directories, then dedup.
  yielded <- drainYields (runVisitors visitors (walkStream filters Nothing True dir))
  pure (sortRoots (dedupRoots (concat (concatMap snd yielded))))

-- | Sort roots by (directory, marker) for deterministic output. The walk's
-- listings arrive in raw readdir order — proven nondeterministic — so the
-- collected order varies between filesystems and runs; sorting keys off the
-- root's own fields only. Dedup happens before this and is untouched.
sortRoots :: [ProjectRoot] -> [ProjectRoot]
sortRoots = sortOn (\root -> (rootDir root, rootMarker root))

-- | Drain the driver's @(dir, outputs)@ yields into a list. It yields one
-- pair per listing the visitor(s) ran at, even when the directory holds no
-- roots; 'concatMap' drops those empties. Mirrors the drain loops of
-- the test harness ("Discovery.Walk.StreamSpec",
-- "Discovery.Walk.VisitorSpec").
drainYields :: Monad m => Stream (Of (Path Abs Dir, o)) m () -> m [(Path Abs Dir, o)]
drainYields stream = do
  mnext <- S.uncons stream
  case mnext of
    Nothing -> pure []
    Just (pair, rest) -> (pair :) <$> drainYields rest
