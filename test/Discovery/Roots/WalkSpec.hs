{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.WalkSpec (
  spec,
) where

import App.Fossa.Roots (rootStrategies)
import Control.Algebra (Has)
import Control.Carrier.Reader (runReader)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Lift (sendIO)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..), manifestRoots)
import Discovery.Roots.RootsUtil (mkFile)
import Discovery.Roots.Walk (discoverRoots, discoverRootsAll, rootVisitor)
import Discovery.Walk.Stream (DirListing (..))
import Discovery.Walk.Visitor (runVisitor)
import Effect.ReadFS (ReadFS)
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)
import Strategy.Buildroot (BuildrootProject)
import Strategy.Gradle (GradleProject)
import Streaming (Of, Stream)
import Streaming.Prelude qualified as S
import Test.Effect
import Test.Fixtures (absDir)
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (BuildrootProjectType, CargoProjectType, GradleProjectType, NpmProjectType, PdmProjectType, SetuptoolsProjectType))

-- | Stand-in single-manifest strategy, mirroring "Discovery.RootsSpec":
-- lifts the pure 'manifestRoots' helper into the effectful capability, and
-- exercises the top-most skip rule: a root suppresses the listings below
-- it.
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
      -- Every returned root suppresses below it: /a/sub's build.gradle is
      -- swallowed — the dynamic run inside /a enumerates it.
      map fst entries `shouldBe'` [synA]
      concatMap snd entries
        `shouldBe'` [ ProjectRoot synA GradleProjectType (synA </> $(mkRelFile "build.gradle"))
                    ]

    it' "a simple manifestRoots strategy suppresses below its root too" $ do
      entries <-
        collectRoots @FakeCrate
          [ listing synX [synXMember] [synX </> $(mkRelFile "fake.crate")]
          , listing synXMember [] [synXMember </> $(mkRelFile "fake.crate")]
          ]
      -- The skip rule is single-sourced in "Discovery.Roots": every root,
      -- from any strategy shape, suppresses the listings below it.
      map fst entries `shouldBe'` [synX]
      concatMap snd entries
        `shouldBe'` [ ProjectRoot synX CargoProjectType (synX </> $(mkRelFile "fake.crate"))
                    ]

    it' "a swallow at a deeper directory leaves earlier and sibling listings alone" $ do
      entries <-
        collectRoots @GradleProject
          [ listing synA [synASub] [synA </> $(mkRelFile "README.md")]
          , listing synASub [synADeep] [synASub </> $(mkRelFile "settings.gradle")]
          , listing synADeep [] [synADeep </> $(mkRelFile "build.gradle")]
          , listing synB [] [synB </> $(mkRelFile "build.gradle")]
          ]
      -- Decisions affect only listings at or below their scope: /a holds no
      -- manifest (its listing runs, yields no roots), /a/sub (the root
      -- itself) and /b (sibling branch) are all emitted; only /a/sub/deep
      -- is swallowed.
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
        -- Roots come back sorted by (dir, marker), so the exact order is
        -- contractual (readdir order is raw and nondeterministic).
        roots
          `shouldBe'` [ ProjectRoot app GradleProjectType (app </> $(mkRelFile "settings.gradle"))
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

    it' "roots come back sorted by (dir, marker), not readdir order" $
      withTempDir "test-Discovery-RootsWalk-sort" $ \tmpDir -> do
        sendIO $ do
          -- Created z-first: creation order is not sorted order, and the
          -- walk's listing order is raw readdir — only sorted output is
          -- contractual.
          _ <- mkMarker tmpDir $(mkRelFile "zeta/build.gradle")
          _ <- mkMarker tmpDir $(mkRelFile "alpha/build.gradle")
          pure ()
        roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject tmpDir
        let alpha = tmpDir </> $(mkRelDir "alpha")
            zeta = tmpDir </> $(mkRelDir "zeta")
        roots
          `shouldBe'` [ ProjectRoot alpha GradleProjectType (alpha </> $(mkRelFile "build.gradle"))
                      , ProjectRoot zeta GradleProjectType (zeta </> $(mkRelFile "build.gradle"))
                      ]

    -- The multi-strategy cases drive "App.Fossa.Roots"' rootStrategies over
    -- real fixture trees, pinning the app-level wiring (every strategy with
    -- an instance is in the list, in the dedup order the list documents).
    describe "discoverRootsAll" $ do
      it' "collects the roots of every strategy family in one tree" $
        withTempDir "test-Discovery-RootsWalk-all-strategies" $ \tmpDir -> do
          sendIO $ do
            _ <- mkMarker tmpDir $(mkRelFile "gradle-app/settings.gradle")
            _ <- mkMarker tmpDir $(mkRelFile "gradle-app/build.gradle")
            _ <- mkFile tmpDir $(mkRelFile "web/package.json") "{}"
            _ <- mkFile tmpDir $(mkRelFile "rust/Cargo.toml") ""
            pure ()
          roots <- runReader (mempty :: AllFilters) $ discoverRootsAll rootStrategies tmpDir
          -- Every visitor sees every listing: the Gradle root's
          -- swallow stops only Gradle's participation, and the sibling npm
          -- and Cargo roots are collected too. Roots come back sorted by
          -- (dir, marker), so the exact order is contractual.
          let gradleApp = tmpDir </> $(mkRelDir "gradle-app")
              web = tmpDir </> $(mkRelDir "web")
              rust = tmpDir </> $(mkRelDir "rust")
          roots
            `shouldBe'` [ ProjectRoot gradleApp GradleProjectType (gradleApp </> $(mkRelFile "build.gradle"))
                        , ProjectRoot rust CargoProjectType (rust </> $(mkRelFile "Cargo.toml"))
                        , ProjectRoot web NpmProjectType (web </> $(mkRelFile "package.json"))
                        ]

      it' "one strategy's root swallow does not starve another's roots" $
        withTempDir "test-Discovery-RootsWalk-skip-isolation" $ \tmpDir -> do
          sendIO $ do
            _ <- mkMarker tmpDir $(mkRelFile "gradle-root/settings.gradle")
            _ <- mkMarker tmpDir $(mkRelFile "gradle-root/build.gradle")
            _ <- mkFile tmpDir $(mkRelFile "gradle-root/sub/package.json") "{}"
            pure ()
          roots <- runReader (mempty :: AllFilters) $ discoverRootsAll rootStrategies tmpDir
          -- The Gradle root's swallow stops the Gradle visitor at
          -- gradle-root/ — but the per-visitor state means the Node visitor
          -- still sees gradle-root/sub/, and its package.json root is
          -- collected too (a single-strategy Gradle walk would miss it).
          -- Sorted by (dir, marker): gradle-root/ precedes its own sub.
          let gradleRoot = tmpDir </> $(mkRelDir "gradle-root")
              sub = gradleRoot </> $(mkRelDir "sub")
          roots
            `shouldBe'` [ ProjectRoot gradleRoot GradleProjectType (gradleRoot </> $(mkRelFile "build.gradle"))
                        , ProjectRoot sub NpmProjectType (sub </> $(mkRelFile "package.json"))
                        ]

      it' "dedups roots sharing a directory and marker, first in list order wins" $
        withTempDir "test-Discovery-RootsWalk-dedup" $ \tmpDir -> do
          sendIO $ do
            _ <- mkFile tmpDir $(mkRelFile "pyproject.toml") ""
            _ <- mkFile tmpDir $(mkRelFile "setup.py") ""
            pure ()
          roots <- runReader (mempty :: AllFilters) $ discoverRootsAll rootStrategies tmpDir
          -- Pdm and Poetry both claim the pyproject.toml marker: the one
          -- first in rootStrategies (Pdm, following discoverFuncsFor's
          -- order) wins — dedup runs before the sort and keeps its
          -- strategy-priority semantics. The setup.py root carries a
          -- different marker, so it survives; sorted output puts the
          -- pyproject.toml marker first (pyproject.toml < setup.py).
          roots
            `shouldBe'` [ ProjectRoot tmpDir PdmProjectType (tmpDir </> $(mkRelFile "pyproject.toml"))
                        , ProjectRoot tmpDir SetuptoolsProjectType (tmpDir </> $(mkRelFile "setup.py"))
                        ]

      it' "sorts by (dir, marker) after dedup: directory order, then marker order" $
        withTempDir "test-Discovery-RootsWalk-sort-all" $ \tmpDir -> do
          sendIO $ do
            -- Created z-first; alpha/ holds two roots in one directory.
            _ <- mkMarker tmpDir $(mkRelFile "zeta/build.gradle")
            _ <- mkFile tmpDir $(mkRelFile "alpha/Cargo.toml") ""
            _ <- mkFile tmpDir $(mkRelFile "alpha/package.json") "{}"
            pure ()
          roots <- runReader (mempty :: AllFilters) $ discoverRootsAll rootStrategies tmpDir
          -- Directories sort first (alpha < zeta); within one directory the
          -- markers sort (Cargo.toml < package.json).
          let alpha = tmpDir </> $(mkRelDir "alpha")
              zeta = tmpDir </> $(mkRelDir "zeta")
          roots
            `shouldBe'` [ ProjectRoot alpha CargoProjectType (alpha </> $(mkRelFile "Cargo.toml"))
                        , ProjectRoot alpha NpmProjectType (alpha </> $(mkRelFile "package.json"))
                        , ProjectRoot zeta GradleProjectType (zeta </> $(mkRelFile "build.gradle"))
                        ]

      it' "fails open at the walk level: a detection read failure still yields its root" $ do
        entries <-
          collectRoots @BuildrootProject
            [ listing synA [] [synA </> $(mkRelFile ".config"), synA </> $(mkRelFile "Makefile")]
            ]
        -- The listing names a .config that is not on disk: Buildroot's
        -- detection read fails, and the fail-open policy ("Discovery.Roots"
        -- header) claims the root with a diagnostic instead of dropping it.
        concatMap snd entries
          `shouldBe'` [ProjectRoot synA BuildrootProjectType (synA </> $(mkRelFile ".config"))]
