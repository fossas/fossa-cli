{-# LANGUAGE TemplateHaskell #-}

module Discovery.RootsSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.ByteString qualified as BS
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Path (Abs, Dir, File, Path, Rel, mkRelFile, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)
import Strategy.Gradle (GradleProject)
import Strategy.Python.PDM.Pdm (PdmProject)
import Strategy.Python.Poetry (PoetryProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CargoProjectType, GradleProjectType, PdmProjectType, PoetryProjectType))

-- | Stand-in single-manifest strategy: lifts the pure 'manifestRoots'
-- helper into the effectful capability, the way simple strategies do.
-- Only the manifest-name matching is under test, so any real project type
-- will do; Cargo is an arbitrary one.
data FakeCrate = FakeCrate deriving (Eq, Ord, Show)

instance HasProjectRoots FakeCrate where
  projectRoots _ dir files = pure (manifestRoots CargoProjectType ["fake.crate"] dir files)

-- | Create an (empty) marker file, making parent directories as needed.
mkMarker :: Path Abs Dir -> Path Rel File -> IO (Path Abs File)
mkMarker base rel = do
  let f = base </> rel
  createDirIfMissing True (parent f)
  BS.writeFile (toFilePath f) ""
  pure f

spec :: Spec
spec = describe "Discovery.Roots" $ do
  it' "settings.gradle alone yields one root marked by the settings file" $
    withTempDir "roots-settings-only" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType f]

  it' "settings.gradle.kts yields one root (the .kts prefix match)" $
    withTempDir "roots-settings-kts" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle.kts")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType f]

  it' "build.gradle without a settings file is a standalone root marked by the build file" $
    withTempDir "roots-standalone-build" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType f]

  it' "a build file with a settings file yields one root marked by the build file" $
    withTempDir "roots-build-and-settings" $ \tmpDir -> do
      b <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle")
      s <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [b, s]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType b]

  it' "a directory with no Gradle markers yields no roots" $
    withTempDir "roots-no-markers" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [f]
      roots `shouldBe'` []

  it' "the lifted manifestRoots helper makes manifest dirs roots and ignores other files" $
    withTempDir "roots-default-member" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "fake.crate")
      g <- sendIO $ mkMarker tmpDir $(mkRelFile "readme.txt")
      roots <- projectRoots (Proxy :: Proxy FakeCrate) tmpDir [f, g]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]
      noRoots <- projectRoots (Proxy :: Proxy FakeCrate) tmpDir [g]
      noRoots `shouldBe'` []

  it' "build.gradle.kts alone is a standalone root marked by the .kts build file" $
    withTempDir "roots-kts-standalone" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle.kts")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType f]

  it' "the marker is build.gradle whichever order the build variants are listed" $
    withTempDir "roots-both-builds" $ \tmpDir -> do
      b <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle")
      k <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle.kts")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [b, k]
      roots `shouldBe'` [ProjectRoot tmpDir GradleProjectType b]
      rootsKs <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [k, b]
      rootsKs `shouldBe'` [ProjectRoot tmpDir GradleProjectType b]

  it' "backup and editor files do not make a directory a root" $
    withTempDir "roots-backup-files" $ \tmpDir -> do
      b <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle~")
      s <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle.bak")
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir [b, s]
      roots `shouldBe'` []

  it' "near-match manifest names are not roots (exact-name matching)" $
    withTempDir "roots-default-near-match" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "fake.crate~")
      roots <- projectRoots (Proxy :: Proxy FakeCrate) tmpDir [f]
      roots `shouldBe'` []

  it' "an empty directory yields no roots" $
    withTempDir "roots-empty" $ \tmpDir -> do
      roots <- projectRoots (Proxy :: Proxy GradleProject) tmpDir []
      roots `shouldBe'` []

  it' "the lifted suffixManifests helper marks the first file matching a suffix" $
    withTempDir "roots-suffix-helper" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.crate")
      g <- sendIO $ mkMarker tmpDir $(mkRelFile "readme.txt")
      let roots = suffixManifests CargoProjectType [".crate"] tmpDir [f, g]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "suffixManifests prefers the first suffix in the list over a later one" $
    withTempDir "roots-suffix-preference" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.crate")
      g <- sendIO $ mkMarker tmpDir $(mkRelFile "bar.lock")
      let roots = suffixManifests CargoProjectType [".crate", ".lock"] tmpDir [f, g]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]
      let roots' = suffixManifests CargoProjectType [".lock", ".crate"] tmpDir [f, g]
      roots' `shouldBe'` [ProjectRoot tmpDir CargoProjectType g]

  it' "suffixManifests yields no roots when no suffix matches" $
    withTempDir "roots-suffix-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "readme.txt")
      suffixManifests CargoProjectType [".crate"] tmpDir [f] `shouldBe'` []

  it' "suffixManifests matches by name ending, so backup files do not match" $
    withTempDir "roots-suffix-backup" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.crate~")
      suffixManifests CargoProjectType [".crate"] tmpDir [f] `shouldBe'` []

  it' "suffixManifests rejects a file whose name is exactly the suffix (empty stem)" $
    withTempDir "roots-suffix-bare-extension" $ \tmpDir -> do
      -- The helper is strategy-agnostic: ".pom" stands in for any suffix.
      f <- sendIO $ mkMarker tmpDir $(mkRelFile ".pom")
      suffixManifests CargoProjectType [".pom"] tmpDir [f] `shouldBe'` []

  it' "suffixManifests picks the sorted-first marker among several same-suffix files" $
    withTempDir "roots-suffix-sorted-marker" $ \tmpDir -> do
      b <- sendIO $ mkMarker tmpDir $(mkRelFile "bmod.crate")
      a <- sendIO $ mkMarker tmpDir $(mkRelFile "amod.crate")
      -- The listing puts bmod.crate first; listing order is raw readdir and
      -- nondeterministic, so the marker choice sorts instead.
      let roots = suffixManifests CargoProjectType [".crate"] tmpDir [b, a]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType a]

  it' "dedupRoots collapses two roots sharing (directory, marker), keeping the first" $
    withTempDir "roots-dedup-same-marker" $ \tmpDir -> do
      m <- sendIO $ mkMarker tmpDir $(mkRelFile "manifest.toml")
      let first = ProjectRoot tmpDir CargoProjectType m
          second = ProjectRoot tmpDir GradleProjectType m
      dedupRoots [first, second] `shouldBe'` [first]
      dedupRoots [second, first] `shouldBe'` [second]

  it' "dedupRoots keeps roots in the same directory with different markers" $
    withTempDir "roots-dedup-diff-marker" $ \tmpDir -> do
      m1 <- sendIO $ mkMarker tmpDir $(mkRelFile "setup.py")
      m2 <- sendIO $ mkMarker tmpDir $(mkRelFile "manifest.toml")
      let a = ProjectRoot tmpDir CargoProjectType m1
          b = ProjectRoot tmpDir GradleProjectType m2
      dedupRoots [a, b] `shouldBe'` [a, b]
      dedupRoots [b, a] `shouldBe'` [b, a]

  it' "dedupRoots leaves roots in distinct directories alone" $
    withTempDir "roots-dedup-distinct" $ \tmpDir -> do
      m1 <- sendIO $ mkMarker tmpDir $(mkRelFile "one/manifest.toml")
      m2 <- sendIO $ mkMarker tmpDir $(mkRelFile "two/manifest.toml")
      let a = ProjectRoot (parent m1) CargoProjectType m1
          b = ProjectRoot (parent m2) GradleProjectType m2
      dedupRoots [a, b] `shouldBe'` [a, b]

  it' "Poetry and Pdm both claiming pyproject.toml collapse to one root" $
    withTempDir "roots-dedup-poetry-pdm" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pyproject.toml")
      poetry <- projectRoots (Proxy :: Proxy PoetryProject) tmpDir [f]
      pdm <- projectRoots (Proxy :: Proxy PdmProject) tmpDir [f]
      dedupRoots (poetry ++ pdm) `shouldBe'` poetry
