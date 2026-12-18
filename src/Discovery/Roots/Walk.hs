{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Roots over the shared directory walk.
--
-- The strategy type @p@ is passed by type application at call sites
-- (@discoverRoots \@GradleProject dir@), so its class constraints leave it
-- unconstrained by the result type — hence 'AllowAmbiguousTypes', as in
-- "Effect.Logger".
--
-- "Discovery.Roots" is per-directory detection: the capability answers for
-- one directory's listing. This module is its walk-facing counterpart:
-- 'rootVisitor' runs the detection over each listing the shared walk emits,
-- and 'discoverRoots' drives it over "Discovery.Walk.Stream"'s
-- 'walkStream', collecting the roots. The layout mirrors the
-- "Discovery.Walk" + "Discovery.Walk.Stream" + "Discovery.Walk.Visitor"
-- precedent.
--
-- The skip rule single-sourced in the "Discovery.Roots" module header
-- becomes executable code here: a walk skips the subtree below EVERY
-- returned root — top-most only. 'rootVisitor' turns that into a
-- 'Discovery.Walk.WalkSkipAll' at any directory that yields roots; the
-- visitor driver ("Discovery.Walk.Visitor") then ignores every listing at
-- or below it, so nested same-ecosystem roots below a root are not
-- reported. The walk itself is never pruned — only this visitor's
-- participation stops, exactly as the strategy visitors already driven over
-- the shared stream do.
module Discovery.Roots.Walk (
  rootVisitor,
  discoverRoots,
) where

import Control.Algebra (Has)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Reader (Reader, ask)
import Data.Proxy (Proxy (..))
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..))
import Discovery.Walk (WalkStep (..))
import Discovery.Walk.Stream (walkStream)
import Discovery.Walk.Visitor (Visitor, runVisitor)
import Effect.ReadFS (ReadFS)
import Path (Abs, Dir, Path)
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
-- per directory, as the only current implementation does; a strategy
-- returning several roots per directory would need a finer-grained decision
-- than a single WalkStep per listing.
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
-- that needs them gets an option when it exists). Currently the only
-- registered strategy is Gradle; multi-strategy discovery is a
-- runVisitors/mapM of rootVisitors when a second instance lands.
discoverRoots ::
  forall p sig m.
  (HasProjectRoots p, Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) =>
  Path Abs Dir ->
  m [ProjectRoot]
discoverRoots dir = do
  filters <- ask
  pairs <- drain (runVisitor (rootVisitor @p) (walkStream filters Nothing True dir))
  pure (concatMap snd pairs)
  where
    -- Drain the driver's @(dir, roots)@ yields into a list. It yields one
    -- pair per listing the visitor ran at, even when the directory holds no
    -- roots; 'concatMap' drops those empties. Mirrors the drain loops of
    -- the test harness ("Discovery.Walk.StreamSpec",
    -- "Discovery.Walk.VisitorSpec").
    drain stream = do
      mnext <- S.uncons stream
      case mnext of
        Nothing -> pure []
        Just (pair, rest) -> (pair :) <$> drain rest