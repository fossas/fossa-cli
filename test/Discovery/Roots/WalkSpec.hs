{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.WalkSpec (
  spec,
) where

import Control.Algebra (Has)
import Control.Carrier.Reader (runReader)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Lift (sendIO)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.List (sort)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..), manifestRoots)
import Discovery.Roots.Walk (discoverRoots, rootVisitor)
import Discovery.Walk.Stream (DirListing (..))
import Discovery.Walk.Visitor (runVisitor)
import Effect.ReadFS (ReadFS)
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)
import Strategy.Gradle (GradleProject)
import Streaming (Of, Stream)
import Streaming.Prelude qualified as S
import Test.Effect
import Test.Fixtures (absDir)
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CargoProjectType, GradleProjectType))

-- | Stand-in single-manifest strategy, mirroring "Discovery.RootsSpec":
-- lifts the pure 'manifestRoots' helper into the effectful capability, and
-- exercises the top-most skip rule: a root suppresses the listings below it.
data FakeCrate = FakeCrate deriving (Eq, Ord, Show)

instance HasProjectRoots FakeCrate where
  projectRoots _ dir files = pure (manifestRoots CargoProjectType ["fake.crate"] dir files)

-- | Create an (empty) marker file, making parent directories as needed.
-- Mirrors "Discovery.RootsSpec".
mkMarker :: Path Abs Dir -> Path Rel File -> IO (Path Abs File)
mkMarker base rel = do
  let f = base </> rel
  createDirIfMissing True (parent f)
  BS.writeFile (toFilePath f) ""
  pure f

-- Synthetic directories for the visitor-level tests: 'DirListing' is a
-- plain record, so no filesystem is needed. The walk root is 'absDir', as
-- in "Discovery.Walk.VisitorSpec"'s state-machine tests: the driver keys
-- its dead-decision pruning off the first listing.
synRoot, synA, synASub, synADeep, synB, synX, synXMember :: Path Abs Dir
synRoot = absDir
synA = synRoot </> $(mkRelDir "a")
synASub = synA </> $(mkRelDir "sub")
synADeep = synASub </> $(mkRelDir "deep")
synB = synRoot </> $(mkRelDir "b")
synX = synRoot </> $(mkRelDir "x")
synXMember = synX </> $(mkRelDir "member")

-- | A synthetic listing: the directory, its sub-directories and its files.
-- The swallow decisions key off the listing's own sub-directories (see
-- "Discovery.Walk.Visitor"), so they must be present.
listing :: Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> DirListing
listing = DirListing

-- | Run the roots visitor over a synthetic DFS-ordered listing stream and
-- collect the @(dir, roots)@ yields it produced: one per listing it ran at,
-- swallowed listings producing none.
collectRoots ::
  forall p sig.
  (HasProjectRoots p, Has ReadFS sig EffectStack, Has Diagnostics sig EffectStack) =>
  [DirListing] ->
  EffectStack [(Path Abs Dir, [ProjectRoot])]
collectRoots listings =
  collectPairs (runVisitor (rootVisitor @p) (S.each listings))

-- | Drain the driver's @(dir, o)@ yields into a strict list; mirrors
-- "Discovery.Walk.VisitorSpec".
collectPairs :: Stream (Of (Path Abs Dir, o)) EffectStack () -> EffectStack [(Path Abs Dir, o)]
collectPairs str = do
  m <- S.uncons str
  case m of
    Just (a, rest) -> (a :) <$> collectPairs rest
    Nothing -> pure []

spec :: Spec
spec =
  describe "Discovery.Roots.Walk" $ do
    it' "a root swallows the listings below it" $ do
      entries <-
        collectRoots @GradleProject
          [ listing synA [synASub] [synA </> $(mkRelFile "settings.gradle"), synA </> $(mkRelFile "build.gradle")]
          , listing synASub [] [synASub </> $(mkRelFile "build.gradle")]
          , listing synB [] [synB </> $(mkRelFile "build.gradle")]
          ]
      -- /a emits exactly one root (marker build.gradle — the preference
      -- order beats the settings file); its subproject listing is swallowed
      -- (top-most only); the sibling branch survives (scope-based swallow,
      -- not a global flag).
      map fst entries `shouldBe'` [synA, synB]
      concatMap snd entries
        `shouldBe'` [ ProjectRoot synA GradleProjectType (synA </> $(mkRelFile "build.gradle"))
                    , ProjectRoot synB GradleProjectType (synB </> $(mkRelFile "build.gradle"))
                    ]

    it' "a nested same-ecosystem root below a root is not reported" $ do
      entries <-
        collectRoots @GradleProject
          [ listing synA [synASub] [synA </> $(mkRelFile "build.gradle")]
          , listing synASub [] [synASub </> $(mkRelFile "build.gradle")]
          ]
      -- The root at /a suppresses the subtree below it (top-most only), so
      -- the nested build below it is not reported.
      map fst entries `shouldBe'` [synA]
      concatMap snd entries
        `shouldBe'` [ProjectRoot synA GradleProjectType (synA </> $(mkRelFile "build.gradle"))]

    it' "a simple manifestRoots strategy suppresses below its root too" $ do
      entries <-
        collectRoots @FakeCrate
          [ listing synX [synXMember] [synX </> $(mkRelFile "fake.crate")]
          , listing synXMember [] [synXMember </> $(mkRelFile "fake.crate")]
          ]
      -- The skip rule is strategy-agnostic: any root suppresses the
      -- listings below it.
      map fst entries `shouldBe'` [synX]
      concatMap snd entries
        `shouldBe'` [ProjectRoot synX CargoProjectType (synX </> $(mkRelFile "fake.crate"))]

    it' "a swallow at a deeper directory leaves earlier and sibling listings alone" $ do
      entries <-
        collectRoots @GradleProject
          [ listing synA [synASub] [synA </> $(mkRelFile "README.md")]
          , listing synASub [synADeep] [synASub </> $(mkRelFile "settings.gradle")]
          , listing synADeep [] [synADeep </> $(mkRelFile "build.gradle")]
          , listing synB [] [synB </> $(mkRelFile "build.gradle")]
          ]
      -- Decisions affect only listings at or below their scope: /a (no
      -- manifest, before the swallow), /a/sub (the root itself) and /b
      -- (sibling branch) are all emitted; only /a/sub/deep is swallowed.
      map fst entries `shouldBe'` [synA, synASub, synB]
      concatMap snd entries
        `shouldBe'` [ ProjectRoot synASub GradleProjectType (synASub </> $(mkRelFile "settings.gradle"))
                    , ProjectRoot synB GradleProjectType (synB </> $(mkRelFile "build.gradle"))
                    ]

    it' "one root for a build with subprojects" $
      withTempDir "test-Discovery-RootsWalk-subprojects" $ \tmpDir -> do
        sendIO $
          traverse_
            (mkMarker tmpDir)
            [ $(mkRelFile "settings.gradle")
            , $(mkRelFile "build.gradle")
            , $(mkRelFile "sub/build.gradle")
            , $(mkRelFile "sub2/build.gradle")
            ]
        roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject tmpDir
        roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType (tmpDir </> $(mkRelFile "build.gradle"))]

    it' "a sibling standalone build is a second root" $
      withTempDir "test-Discovery-RootsWalk-sibling" $ \tmpDir -> do
        let app = tmpDir </> $(mkRelDir "app")
            other = tmpDir </> $(mkRelDir "other")
        sendIO $
          traverse_
            (mkMarker tmpDir)
            [ $(mkRelFile "app/settings.gradle")
            , $(mkRelFile "app/sub/build.gradle")
            , $(mkRelFile "other/build.gradle")
            ]
        roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject tmpDir
        -- The build tree at app/ swallows its own subproject, but the
        -- sibling standalone build at other/ lies outside that scope and is
        -- a second root. Readdir order makes the root order
        -- non-deterministic, so compare sorted.
        sort roots
          `shouldBe'` sort
            [ ProjectRoot app GradleProjectType (app </> $(mkRelFile "settings.gradle"))
            , ProjectRoot other GradleProjectType (other </> $(mkRelFile "build.gradle"))
            ]

    it' "a build nested under a root is ignored" $
      withTempDir "test-Discovery-RootsWalk-nested" $ \tmpDir -> do
        sendIO $
          traverse_
            (mkMarker tmpDir)
            [ $(mkRelFile "settings.gradle")
            , $(mkRelFile "sub/build.gradle")
            , $(mkRelFile "sub/deep/build.gradle")
            ]
        roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject tmpDir
        roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType (tmpDir </> $(mkRelFile "settings.gradle"))]

    it' "the marker prefers build.gradle over its .kts variant" $
      withTempDir "test-Discovery-RootsWalk-marker" $ \tmpDir -> do
        sendIO $
          traverse_
            (mkMarker tmpDir)
            [ $(mkRelFile "build.gradle")
            , $(mkRelFile "build.gradle.kts")
            ]
        roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject tmpDir
        roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType (tmpDir </> $(mkRelFile "build.gradle"))]